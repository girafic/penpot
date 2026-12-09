use std::collections::HashMap;
use std::collections::VecDeque;
use std::iter;

use crate::performance;
use crate::shapes;
use crate::shapes::Shape;
use crate::shapes::Type;
use crate::uuid::Uuid;

use crate::shapes::StructureEntry;
use crate::skia;

use std::cell::{OnceCell, RefCell};
use std::rc::Rc;

use crate::math;
use crate::math::bools as math_bools;
use crate::math::Matrix;

const SHAPES_POOL_ALLOC_MULTIPLIER: f32 = 1.3;

/// Where a shape is in the 3D spaces it is in, and the id of the top of its
/// chain (see `Shape::viewed_chain`).
type ViewedChain = (Option<math::tilt::M44>, Uuid);

/// A pool allocator for `Shape` objects that attempts to minimize memory reallocations.
///
/// `ShapesPoolImpl` pre-allocates a contiguous vector of `Shape` instances,
/// which can be reused and indexed efficiently. This design helps avoid
/// memory reallocation overhead by reserving enough space in advance.
///
/// # Memory Layout
///
/// Shapes are stored in a `Vec<Shape>`, which keeps the `Shape` instances
/// in a contiguous memory block.
///
/// # Index-based Design
///
/// All auxiliary HashMaps (modifiers, structure, scale_content, modified_shape_cache)
/// use `usize` indices instead of `&'a Uuid` references. This eliminates:
/// - Unsafe lifetime extensions
/// - The need for `rebuild_references()` after Vec reallocation
/// - Complex lifetime annotations
///
/// The `uuid_to_idx` HashMap maps `Uuid` (owned) to indices, avoiding lifetime issues.
///
pub struct ShapesPoolImpl {
    shapes: Vec<Shape>,
    counter: usize,

    /// Maps UUID to index in the shapes Vec. Uses owned Uuid, no lifetime needed.
    uuid_to_idx: HashMap<Uuid, usize>,

    /// Cache for modified shapes, keyed by index
    modified_shape_cache: HashMap<usize, OnceCell<Shape>>,
    /// Transform modifiers, keyed by index
    modifiers: HashMap<usize, skia::Matrix>,
    /// UUIDs of shapes that have an active transform modifier, kept in sync
    /// with `modifiers`. Stored explicitly so that `modifier_ids()` is O(K)
    /// (K = number of modified shapes) instead of O(N_shapes) — avoids
    /// building a full reverse-index HashMap on every call.
    modifier_uuids: Vec<Uuid>,
    /// Structure entries, keyed by index
    structure: HashMap<usize, Vec<StructureEntry>>,
    /// Scale content values, keyed by index
    scale_content: HashMap<usize, f32>,
    /// Whether a shape has ever tilted (see `math::tilt`): until then nothing
    /// needs to look for tilts.
    has_tilts: bool,
    /// The homographies the shapes are drawn through (see
    /// `Shape::tilt_matrix`), kept while a render runs (see `begin_tilts`).
    tilt_matrices: RefCell<Option<HashMap<Uuid, Option<skia::Matrix>>>>,
    /// Where the shapes are in the 3D spaces they are in and the top of
    /// their chains (see `Shape::viewed_chain`), kept as `tilt_matrices`.
    viewed_chains: RefCell<Option<HashMap<Uuid, ViewedChain>>>,
    /// The order each 3D space draws its layers in (see
    /// `render::sort_z_index_cut`) and the layers it was given, kept as
    /// `tilt_matrices`: a frame walks a space once a tile.
    space_orders: RefCell<Option<HashMap<Uuid, KeptOrder>>>,
}

/// An order kept for a 3D space: the layers it was given and their order.
type KeptOrder = (Rc<Vec<Uuid>>, SpaceOrder);

/// The layers of a 3D space in the order they draw, each with the cuts
/// that keep the part of it drawn there (see `math::tilt::Cut`).
pub type SpaceOrder = Rc<Vec<(Uuid, Vec<math::tilt::Cut>)>>;

// Type aliases - no longer need lifetimes!
pub type ShapesPool = ShapesPoolImpl;
pub type ShapesPoolRef<'a> = &'a ShapesPoolImpl;
pub type ShapesPoolMutRef<'a> = &'a mut ShapesPoolImpl;

impl ShapesPoolImpl {
    pub fn new() -> Self {
        ShapesPoolImpl {
            shapes: vec![],
            counter: 0,
            uuid_to_idx: HashMap::default(),

            modified_shape_cache: HashMap::default(),
            modifiers: HashMap::default(),
            modifier_uuids: Vec::new(),
            structure: HashMap::default(),
            scale_content: HashMap::default(),
            has_tilts: false,
            tilt_matrices: RefCell::new(None),
            viewed_chains: RefCell::new(None),
            space_orders: RefCell::new(None),
        }
    }

    /// Whether a shape may tilt (see `math::tilt`).
    pub fn has_tilts(&self) -> bool {
        self.has_tilts
    }

    pub fn mark_tilts(&mut self) {
        self.has_tilts = true;
    }

    /// Keeps the homographies of the shapes (see `Shape::tilt_matrix`) until
    /// `end_tilts`: a render asks each one for it several times (its
    /// extrect, those of the layers it is in, the walker), each a walk up to
    /// its board (9000 times a frame in the coffee aisle). Only while nothing
    /// changes the shapes. True when this call started it.
    pub fn begin_tilts(&self) -> bool {
        let mut tilts = self.tilt_matrices.borrow_mut();
        let started = tilts.is_none();
        if started {
            *tilts = Some(HashMap::default());
            *self.viewed_chains.borrow_mut() = Some(HashMap::default());
            *self.space_orders.borrow_mut() = Some(HashMap::default());
        }
        started
    }

    pub fn end_tilts(&self) {
        *self.tilt_matrices.borrow_mut() = None;
        *self.viewed_chains.borrow_mut() = None;
        *self.space_orders.borrow_mut() = None;
    }

    /// The order of the 3D space `id` kept since `begin_tilts` for the
    /// layers `layers` (see `keep_space_order`).
    pub fn kept_space_order(&self, id: &Uuid, layers: &[Uuid]) -> Option<SpaceOrder> {
        self.space_orders
            .borrow()
            .as_ref()?
            .get(id)
            .filter(|(given, _)| given.as_slice() == layers)
            .map(|(_, order)| order.clone())
    }

    pub fn keep_space_order(&self, id: Uuid, layers: Vec<Uuid>, order: SpaceOrder) {
        if let Some(orders) = self.space_orders.borrow_mut().as_mut() {
            orders.insert(id, (Rc::new(layers), order));
        }
    }

    /// The chain of `id` kept since `begin_tilts` (see `Shape::viewed_chain`):
    /// where it is in its 3D space and the id of the top of its chain.
    pub fn kept_chain(&self, id: &Uuid) -> Option<ViewedChain> {
        self.viewed_chains.borrow().as_ref()?.get(id).copied()
    }

    pub fn keep_chain(&self, id: Uuid, chain: ViewedChain) {
        if let Some(chains) = self.viewed_chains.borrow_mut().as_mut() {
            chains.insert(id, chain);
        }
    }

    /// The homography of `id` kept since `begin_tilts`: `Some(None)` for one
    /// that stays in the plane, `None` when none is kept.
    pub fn kept_tilt(&self, id: &Uuid) -> Option<Option<skia::Matrix>> {
        self.tilt_matrices.borrow().as_ref()?.get(id).copied()
    }

    pub fn keep_tilt(&self, id: Uuid, matrix: Option<skia::Matrix>) {
        if let Some(tilts) = self.tilt_matrices.borrow_mut().as_mut() {
            tilts.insert(id, matrix);
        }
    }

    /// The homography `shape` is drawn through for its own tilt and those of
    /// the groups and boards it is in (see `math::tilt`); `None` when
    /// nothing tilts it.
    pub fn tilt_projection(&self, shape: &Shape) -> Option<skia::Matrix> {
        if !self.has_tilts {
            return None;
        }
        let mut projection = shape.tilt_matrix(self);
        let mut parent_id = shape.parent_id;
        while let Some(id) = parent_id.filter(|id| !id.is_nil()) {
            let Some(parent) = self.get(&id) else {
                break;
            };
            if let Some(h) = parent.tilt_matrix(self) {
                projection = Some(match projection {
                    Some(p) => skia::Matrix::concat(&h, &p),
                    None => h,
                });
            }
            parent_id = parent.parent_id;
        }
        projection
    }

    /// Drops the extrect cache of the layers in `id` that leave the plane,
    /// or are in a 3D space, (and of the ancestors they grow): their board
    /// sees them from its vanishing point with its perspective, and a 3D
    /// space group takes them with its tilt and depth, so they show
    /// elsewhere when those change.
    pub fn invalidate_tilted_descendants(&mut self, id: &Uuid) {
        self.invalidate_seen_descendants(id, false);
    }

    /// Drops the extrect cache of the layers in `id` the camera of its board
    /// sees (see `invalidate_tilted_descendants`); with `all`, or while the
    /// camera of `id` moves (see `Shape::camera_view`), of all of them: the
    /// layers in the plane leave it as it moves.
    pub fn invalidate_seen_descendants(&mut self, id: &Uuid, all: bool) {
        if !self.has_tilts {
            return;
        }
        let Some(root) = self.uuid_to_idx.get(id).copied() else {
            return;
        };
        let shape = &self.shapes[root];
        let space = all || shape.preserve_3d || !shape.camera.is_rest();
        // the layers it holds as `Shape::all_children` finds them (through the
        // modified copies), by their index and that of the layer they are in:
        // with no list a level and no lookups by id but one a layer (a 3D
        // space of 3400 layers took 3 ms a push)
        let mut held: Vec<(usize, usize)> = Vec::new();
        let mut stack: Vec<(usize, usize)> = Vec::new();
        let children_of = |shape: &Shape, idx: usize, stack: &mut Vec<(usize, usize)>| {
            stack.extend(
                shape
                    .children_ids_iter(true)
                    .filter_map(|child| self.uuid_to_idx.get(child).map(|&i| (i, idx))),
            );
        };
        children_of(shape, root, &mut stack);
        while let Some((idx, parent)) = stack.pop() {
            // only a change of structure gives a modified copy other children
            let shape = if self.structure.contains_key(&idx) {
                self.get_at(idx)
            } else {
                &self.shapes[idx]
            };
            children_of(shape, idx, &mut stack);
            let seen = space || {
                let s = &self.shapes[idx];
                s.is_three_d()
                    || s.preserve_3d
                    || s.text_units.as_ref().is_some_and(|u| u.has_tilts())
                    || s.parent_id
                        .and_then(|p| self.get_raw(&p))
                        .is_some_and(|p| p.preserve_3d)
            };
            if seen {
                held.push((idx, parent));
            }
        }
        self.drop_extrects_of(held);
    }

    /// Drops the extrect cache of the layers whose homography takes how `id`
    /// lies in 3D (its tilt, its depth), or where its camera is when
    /// `camera` (see `Shape::viewed_chain`), and of the ancestors they grow:
    /// what it holds when it is a 3D space or the board of the camera, and
    /// what the 3D spaces among them hold, as deep as they go. Not what the
    /// others hold, flat in their planes, which stays where it is in them (a
    /// camera flight through the coffee aisle worked out the extrects of its
    /// 2300 texts and rects on the faces of the packs again each frame).
    pub fn invalidate_chain_descendants(&mut self, id: &Uuid, camera: bool) {
        if !self.has_tilts {
            return;
        }
        let Some(root) = self.uuid_to_idx.get(id).copied() else {
            return;
        };
        let pool: &Self = self;
        let passes = |idx: usize| pool.shapes[idx].is_space_node(pool);
        if !camera && !passes(root) {
            return;
        }
        let children_of = |idx: usize, stack: &mut Vec<(usize, usize)>| {
            // only a change of structure gives a modified copy other children
            let shape = if pool.structure.contains_key(&idx) {
                pool.get_at(idx)
            } else {
                &pool.shapes[idx]
            };
            stack.extend(
                shape
                    .children_ids_iter(true)
                    .filter_map(|child| pool.uuid_to_idx.get(child).map(|&i| (i, idx))),
            );
        };
        let mut held: Vec<(usize, usize)> = Vec::new();
        let mut stack: Vec<(usize, usize)> = Vec::new();
        children_of(root, &mut stack);
        while let Some((idx, parent)) = stack.pop() {
            held.push((idx, parent));
            if passes(idx) {
                children_of(idx, &mut stack);
            }
        }
        self.drop_extrects_of(held);
    }

    /// Drops the extrect cache of the layers `held` (by their index and that
    /// of the layer they were found in) and of the ancestors they grow.
    fn drop_extrects_of(&mut self, held: Vec<(usize, usize)>) {
        // each layer once, and the ancestors they grow once: a walk up stops
        // at one dropped before, whose ancestors went with it (a 3D space of
        // 3400 layers walked every layer's ancestors: 9 ms a push)
        let mut dropped = vec![false; self.shapes.len()];
        for (idx, parent) in held {
            if std::mem::replace(&mut dropped[idx], true) {
                continue;
            }
            self.drop_extrect_at(idx);
            let mut current = self.shapes[idx].parent_id;
            while let Some(parent_id) = current.filter(|id| !id.is_nil()) {
                // mostly the one it was found in, whose index is known
                let parent_idx = if self.shapes[parent].id == parent_id {
                    Some(parent)
                } else {
                    self.uuid_to_idx.get(&parent_id).copied()
                };
                let Some(parent_idx) = parent_idx else {
                    break;
                };
                if !self.shapes[parent_idx].extrect_depends_on_children()
                    || std::mem::replace(&mut dropped[parent_idx], true)
                {
                    break;
                }
                self.drop_extrect_at(parent_idx);
                current = self.shapes[parent_idx].parent_id;
            }
        }
    }

    /// Drops the extrect cache of the shape at `idx` and its modified copy.
    fn drop_extrect_at(&mut self, idx: usize) {
        self.shapes[idx].invalidate_extrect();
        if let Some(cell) = self.modified_shape_cache.get_mut(&idx) {
            *cell = OnceCell::new();
        }
    }

    pub fn initialize(&mut self, capacity: usize) {
        performance::begin_measure!("shapes_pool_initialize");
        self.counter = 0;
        self.uuid_to_idx = HashMap::with_capacity(capacity);

        let additional = capacity as i32 - self.shapes.len() as i32;
        if additional <= 0 {
            return;
        }

        // Reserve extra capacity to avoid future reallocations
        let target_capacity = (capacity as f32 * SHAPES_POOL_ALLOC_MULTIPLIER) as usize;
        self.shapes
            .reserve_exact(target_capacity.saturating_sub(self.shapes.len()));

        self.shapes
            .extend(iter::repeat_with(|| Shape::new(Uuid::nil())).take(additional as usize));
        performance::end_measure!("shapes_pool_initialize");
    }

    pub fn add_shape(&mut self, id: Uuid) -> &mut Shape {
        if self.counter >= self.shapes.len() {
            // We need more space
            let current_capacity = self.shapes.capacity();
            // Ensure we add at least 1 shape when the pool is empty
            let additional =
                ((self.shapes.len() as f32 * SHAPES_POOL_ALLOC_MULTIPLIER) as usize).max(1);
            let needed_capacity = self.shapes.len() + additional;

            if needed_capacity > current_capacity {
                // Reserve extra space to minimize future reallocations
                let extra_reserve = (needed_capacity as f32 * 0.5) as usize;
                self.shapes
                    .reserve(needed_capacity + extra_reserve - current_capacity);
            }

            self.shapes
                .extend(iter::repeat_with(|| Shape::new(Uuid::nil())).take(additional));
        }

        let idx = self.counter;
        let new_shape = &mut self.shapes[idx];
        new_shape.id = id;

        // Simply store the UUID -> index mapping. No unsafe lifetime tricks needed!
        self.uuid_to_idx.insert(id, idx);
        self.counter += 1;

        &mut self.shapes[idx]
    }
    // No longer needed! Index-based storage means no references to rebuild.
    // The old rebuild_references() function has been removed entirely.

    pub fn len(&self) -> usize {
        self.uuid_to_idx.len()
    }

    pub fn has(&self, id: &Uuid) -> bool {
        self.uuid_to_idx.contains_key(id)
    }

    /// Runs `render` with the fills of `id` removed when it hides them on
    /// export. Only the exported board applies the flag; nested boards keep
    /// their fills.
    pub fn with_export_root<T>(&mut self, id: &Uuid, render: impl FnOnce(&Self) -> T) -> T {
        let hide = self.get(id).is_some_and(|shape| shape.hide_fill_on_export);
        let fills = if hide {
            self.get_mut(id)
                .map(|shape| std::mem::take(&mut shape.fills))
        } else {
            None
        };
        let result = render(self);
        if let (Some(fills), Some(shape)) = (fills, self.get_mut(id)) {
            shape.fills = fills;
        }
        result
    }

    /// The shape `id` to change. The modified copy `get` serves of it is
    /// made from it, so it goes: the next `get` makes it from the change.
    /// (The view mode clears the fills of a board for its layer fixed when
    /// scrolling while an animation sets modifiers.)
    pub fn get_mut(&mut self, id: &Uuid) -> Option<&mut Shape> {
        let idx = *self.uuid_to_idx.get(id)?;
        // The caller may change the shape, so its modified copy goes stale.
        if let Some(cell) = self.modified_shape_cache.get_mut(&idx) {
            *cell = OnceCell::new();
        }
        Some(&mut self.shapes[idx])
    }

    /// Returns the current transform modifier matrix for the shape, if any.
    pub fn get_modifier(&self, id: &Uuid) -> Option<&skia::Matrix> {
        let idx = *self.uuid_to_idx.get(id)?;
        self.modifiers.get(&idx)
    }

    /// Modifier applied to `id`, including one inherited from an ancestor.
    pub fn get_layout_modifier(&self, id: &Uuid) -> Option<skia::Matrix> {
        if let Some(matrix) = self.get_modifier(id) {
            return Some(*matrix);
        }
        let idx = *self.uuid_to_idx.get(id)?;
        self.find_nearest_ancestor_modifier(idx)
    }

    /// Get a shape by UUID without applying modifiers/structure/scale-content.
    pub fn get_raw(&self, id: &Uuid) -> Option<&Shape> {
        let idx = *self.uuid_to_idx.get(id)?;
        Some(&self.shapes[idx])
    }

    /// Get a shape by UUID. Returns the modified shape if modifiers/structure
    /// are applied, otherwise returns the base shape.
    pub fn get(&self, id: &Uuid) -> Option<&Shape> {
        let idx = *self.uuid_to_idx.get(id)?;
        Some(self.get_at(idx))
    }

    /// `get` for the shape at `idx` of the pool.
    fn get_at(&self, idx: usize) -> &Shape {
        let shape = &self.shapes[idx];
        let modifier = self.modifiers.get(&idx);
        let restructured = self.structure.contains_key(&idx);
        let scaled = self.scale_content.contains_key(&idx);

        // Check if this shape needs modification (has modifiers, structure changes, or is a bool)
        let needs_modification = shape.is_bool() || modifier.is_some() || restructured || scaled;

        // left where it is by a modifier and nothing else (what the groups of
        // a camera rig hold, whose 3D setters come as modifiers too): the
        // shape as it is, the same as a copy (4500 layers copied a frame)
        let left = modifier.is_some_and(|m| m.is_identity())
            && !shape.is_bool()
            && !restructured
            && !scaled;

        if needs_modification && !left {
            // Check if we have a cached modified version
            if let Some(cell) = self.modified_shape_cache.get(&idx) {
                cell.get_or_init(|| {
                    // a text whose content scales keeps its layout at rest and
                    // scales as a whole: its font sizes are not changed and its
                    // box does not grow or shrink (see `apply_rigid_transform`)
                    let scaled = self.scale_content.contains_key(&idx);
                    let rigid_text = matches!(shape.shape_type, Type::Text(_)) && scaled;

                    // a layer scaled with its board has no modifier of its
                    // own: it follows the nearest ancestor's, as a layer that
                    // needs no modification does
                    let transform = self.modifiers.get(&idx).copied().or_else(|| {
                        if scaled {
                            self.find_nearest_ancestor_modifier(idx)
                        } else {
                            None
                        }
                    });

                    let mut modified_shape = if rigid_text {
                        let mut rigid = shape.clone();
                        // as `scale_content` does: it scales with its parent,
                        // whatever its constraints say
                        rigid.ignore_constraints = true;
                        if let Some(transform) = transform.as_ref() {
                            rigid.apply_rigid_transform(transform);
                        }
                        rigid
                    } else {
                        shape.transformed(transform.as_ref(), self.structure.get(&idx))
                    };

                    if self.to_update_bool(&modified_shape) {
                        math_bools::update_bool_to_path(&mut modified_shape, self);
                    }

                    if !rigid_text {
                        if let Some(scale) = self.scale_content.get(&idx) {
                            modified_shape.scale_content(*scale);
                        }
                    }
                    modified_shape
                })
            } else {
                shape
            }
        } else if left {
            shape
        } else {
            if let Some(cell) = self.modified_shape_cache.get(&idx) {
                return cell.get_or_init(|| {
                    if let Some(m) = self.find_nearest_ancestor_modifier(idx) {
                        shape.transformed(Some(&m), None)
                    } else {
                        shape.clone()
                    }
                });
            }
            shape
        }
    }

    // Given an id, returns the depth in the tree-shaped structure
    // of shapes.
    pub fn get_depth(&self, id: &Uuid) -> usize {
        if id == &Uuid::nil() {
            return 0;
        }

        let Some(idx) = self.uuid_to_idx.get(id) else {
            return 0;
        };

        let shape = &self.shapes[*idx];

        let Some(parent_id) = shape.parent_id else {
            return 0;
        };

        self.get_depth(&parent_id) + 1
    }

    #[allow(dead_code)]
    pub fn iter(&self) -> std::slice::Iter<'_, Shape> {
        self.shapes.iter()
    }

    #[allow(dead_code)]
    pub fn iter_mut(&mut self) -> std::slice::IterMut<'_, Shape> {
        self.shapes.iter_mut()
    }

    fn clean_shape_cache(&mut self) {
        self.modified_shape_cache.clear()
    }

    pub fn dependent_ancestor_ids<'a>(&'a self, id: &Uuid) -> impl Iterator<Item = Uuid> + 'a {
        let mut current = self
            .uuid_to_idx
            .get(id)
            .and_then(|idx| self.shapes[*idx].parent_id);

        std::iter::from_fn(move || {
            let parent_id = current.filter(|parent_id| !parent_id.is_nil())?;
            let parent_idx = self.uuid_to_idx.get(&parent_id).copied()?;
            let parent = &self.shapes[parent_idx];
            if !parent.extrect_depends_on_children() {
                return None;
            }
            current = parent.parent_id;
            Some(parent_id)
        })
    }

    /// Drops the extrect cache of every ancestor whose extrect is affected by this shape
    /// stopping at the first ancestor that clips.
    pub fn invalidate_ancestors_extrect(&mut self, id: &Uuid) {
        let mut current = self
            .uuid_to_idx
            .get(id)
            .and_then(|idx| self.shapes[*idx].parent_id);

        while let Some(parent_id) = current.filter(|parent_id| !parent_id.is_nil()) {
            let Some(parent_idx) = self.uuid_to_idx.get(&parent_id).copied() else {
                break;
            };
            if !self.shapes[parent_idx].extrect_depends_on_children() {
                break;
            }

            self.shapes[parent_idx].invalidate_extrect();
            // `get` returns a snapshot clone, we need to get mut
            // and replace the OnceCell to reset it.
            if let Some(cell) = self.modified_shape_cache.get_mut(&parent_idx) {
                *cell = OnceCell::new();
            }

            current = self.shapes[parent_idx].parent_id;
        }
    }

    pub fn set_modifiers(&mut self, modifiers: HashMap<Uuid, skia::Matrix>) {
        // the copies the modifiers before made are stale: a shape they moved
        // may have no entry now (what a group left where it is holds, see
        // `get_at`) and would show the copy of the move before. Its copy
        // goes; one this frame restructures or scales starts anew.
        let before: Vec<usize> = self.modifiers.keys().copied().collect();
        for idx in before {
            if self.structure.contains_key(&idx) || self.scale_content.contains_key(&idx) {
                self.modified_shape_cache.insert(idx, OnceCell::new());
            } else {
                self.modified_shape_cache.remove(&idx);
            }
        }

        let mut ids = Vec::<Uuid>::new();
        let mut modifiers_with_idx = HashMap::with_capacity(modifiers.len());

        for (uuid, matrix) in modifiers {
            if let Some(idx) = self.uuid_to_idx.get(&uuid).copied() {
                modifiers_with_idx.insert(idx, matrix);
                ids.push(uuid);
            }
        }

        // Expand every pure-move root modifier to the descendants without one.
        // When CLJS sends only root shapes (translation on drag), descendants
        // need the same matrix. Other matrices come from propagate-modifiers,
        // where a missing child means the child stays put (e.g. an auto-size
        // layout parent or a layout child that does not move).
        // Descendants are NOT pushed into `ids` / `modifier_uuids`: rebuild_modifier_tiles
        // runs for roots, and drops the non-clipping ancestors' extrects separately.
        let root_pairs: Vec<(usize, skia::Matrix)> = ids
            .iter()
            .filter_map(|uuid| {
                let idx = self.uuid_to_idx.get(uuid).copied()?;
                let matrix = modifiers_with_idx.get(&idx).copied()?;
                math::is_move_only_matrix(&matrix).then_some((idx, matrix))
            })
            .collect();

        for (root_idx, matrix) in root_pairs {
            // what an identity leaves where it is shows as it is (see
            // `get_at`): no entry for each layer it holds (the groups of a
            // camera rig, whose 3D setters come with identities, filled 3400
            // entries a frame), but for the bools, whose paths follow what
            // they hold
            let identity = matrix.is_identity();
            for descendant_idx in self.collect_inheriting_descendants(root_idx, &modifiers_with_idx)
            {
                if !identity || self.shapes[descendant_idx].is_bool() {
                    modifiers_with_idx.insert(descendant_idx, matrix);
                }
            }
        }

        self.modifiers = modifiers_with_idx;

        for &idx in self.modifiers.keys() {
            self.modified_shape_cache.insert(idx, OnceCell::new());
        }

        // Snapped translations arrive propagated to every descendant. Keep only the shapes
        // that move relative to their parent, so tiles are rebuilt per moved subtree.
        let roots: Vec<Uuid> = ids
            .into_iter()
            .filter(|uuid| !self.moves_with_parent(uuid))
            .collect();

        for uuid in shapes::all_with_ancestors(&roots, self, true) {
            if let Some(idx) = self.uuid_to_idx.get(&uuid).copied() {
                self.modified_shape_cache.insert(idx, OnceCell::new());
            }
        }

        // rebuild_modifier_tiles doesn't process every descendant individually.
        self.modifier_uuids = roots;
    }

    fn moves_with_parent(&self, id: &Uuid) -> bool {
        let Some(&idx) = self.uuid_to_idx.get(id) else {
            return false;
        };
        let Some(&parent_idx) = self.shapes[idx]
            .parent_id
            .as_ref()
            .and_then(|parent_id| self.uuid_to_idx.get(parent_id))
        else {
            return false;
        };
        self.modifiers
            .get(&parent_idx)
            .is_some_and(|parent| self.modifiers.get(&idx) == Some(parent))
    }

    pub fn set_structure(&mut self, structure: HashMap<Uuid, Vec<StructureEntry>>) {
        // Convert HashMap<Uuid, V> to HashMap<usize, V> using indices
        // Initialize the cache cells for affected shapes
        let mut structure_with_idx = HashMap::with_capacity(structure.len());
        let mut ids = Vec::<Uuid>::new();

        for (uuid, entries) in structure {
            if let Some(idx) = self.uuid_to_idx.get(&uuid).copied() {
                structure_with_idx.insert(idx, entries);
                ids.push(uuid);
            }
        }
        self.structure = structure_with_idx;

        let all_ids = shapes::all_with_ancestors(&ids, self, true);
        for uuid in all_ids {
            if let Some(idx) = self.uuid_to_idx.get(&uuid).copied() {
                self.modified_shape_cache.insert(idx, OnceCell::new());
            }
        }
    }

    /// Whether the content of `id` scales in the modifiers being applied
    /// (an animated scale or the scale tool, on it or on an ancestor).
    pub fn has_scale_content(&self, id: &Uuid) -> bool {
        self.uuid_to_idx
            .get(id)
            .is_some_and(|idx| self.scale_content.contains_key(idx))
    }

    pub fn set_scale_content(&mut self, scale_content: HashMap<Uuid, f32>) {
        // Convert HashMap<Uuid, V> to HashMap<usize, V> using indices
        // Initialize the cache cells for affected shapes
        let mut scale_content_with_idx = HashMap::with_capacity(scale_content.len());
        let mut ids = Vec::<Uuid>::new();

        for (uuid, value) in scale_content {
            if let Some(idx) = self.uuid_to_idx.get(&uuid).copied() {
                scale_content_with_idx.insert(idx, value);
                ids.push(uuid);
            }
        }
        self.scale_content = scale_content_with_idx;

        let all_ids = shapes::all_with_ancestors(&ids, self, true);
        for uuid in all_ids {
            if let Some(idx) = self.uuid_to_idx.get(&uuid).copied() {
                self.modified_shape_cache.insert(idx, OnceCell::new());
            }
        }
    }

    /// Clears transient per-frame state (modifiers, structure, scale_content)
    /// and returns the list of UUIDs that had a `modifier` applied at the
    /// moment of cleaning. The caller can use that list to re-sync the tile
    /// index / tile cache for those shapes: after cleaning their modifier is
    /// gone, but if we don't touch their tiles they keep pointing at the
    /// previous modified position and the tile texture cache may serve stale
    /// pixels.
    /// Drops the transform modifiers, keeping structure and scale-content
    /// entries, so the pool serves committed geometry again. Called before
    /// propagating a new set of transforms, which are relative to that
    /// geometry.
    pub fn clear_transform_modifiers(&mut self) {
        if self.modifiers.is_empty() {
            return;
        }

        self.clean_shape_cache();
        self.modifiers = HashMap::default();
        self.modifier_uuids.clear();
    }

    pub fn clean_all(&mut self) -> Vec<Uuid> {
        self.clean_shape_cache();

        // `modifier_uuids` is kept in sync with `modifiers` by `set_modifiers`,
        // so we can take it directly — no need to rebuild a reverse index.
        let modified_uuids = std::mem::take(&mut self.modifier_uuids);

        self.modifiers = HashMap::default();
        self.structure = HashMap::default();
        self.scale_content = HashMap::default();

        modified_uuids
    }

    /// UUIDs of all shapes that currently have a transform modifier.
    /// Used by the throttled drag path so per-rAF tile invalidation can
    /// be done once with the current modifier set instead of once per
    /// pointer move.
    ///
    /// Returns a reference to avoid allocation on every call — callers
    /// inside hot render loops should hold this reference rather than
    /// calling `modifier_ids()` repeatedly.
    pub fn modifier_ids(&self) -> &[Uuid] {
        &self.modifier_uuids
    }

    pub fn subtree(&self, id: &Uuid) -> ShapesPoolImpl {
        let Some(shape) = self.get(id) else {
            panic!("Subtree not found");
        };

        let mut shapes = vec![];
        let mut new_idx = 0;
        let mut uuid_to_idx = HashMap::default();

        for child_id in shape.all_children_iter(self, true, true) {
            let Some(child_shape) = self.get(&child_id) else {
                panic!("Not found");
            };
            shapes.push(child_shape.clone());
            uuid_to_idx.insert(child_id, new_idx);
            new_idx += 1;
        }

        ShapesPoolImpl {
            shapes,
            counter: new_idx,
            uuid_to_idx,
            modified_shape_cache: HashMap::default(),
            modifiers: HashMap::default(),
            modifier_uuids: Vec::new(),
            structure: HashMap::default(),
            scale_content: HashMap::default(),
            has_tilts: self.has_tilts,
            tilt_matrices: RefCell::new(None),
            viewed_chains: RefCell::new(None),
            space_orders: RefCell::new(None),
        }
    }

    /// Descendants of `idx` without a modifier of their own, stopping at the subtrees of
    /// those that have one: they inherit from their nearest ancestor with a modifier.
    fn collect_inheriting_descendants(
        &self,
        idx: usize,
        modifiers: &HashMap<usize, skia::Matrix>,
    ) -> Vec<usize> {
        let mut result = Vec::new();
        let mut queue: VecDeque<&Uuid> = VecDeque::new();
        let shape = &self.shapes[idx];
        for child_id in shape.children_ids_iter(true) {
            queue.push_back(child_id);
        }
        while let Some(child_id) = queue.pop_front() {
            if let Some(&child_idx) = self.uuid_to_idx.get(child_id) {
                if modifiers.contains_key(&child_idx) {
                    continue;
                }
                result.push(child_idx);
                let child_shape = &self.shapes[child_idx];
                for grandchild_id in child_shape.children_ids_iter(true) {
                    queue.push_back(grandchild_id);
                }
            }
        }
        result
    }

    fn find_nearest_ancestor_modifier(&self, idx: usize) -> Option<Matrix> {
        let mut current_idx = idx;
        loop {
            let shape = &self.shapes[current_idx];
            let parent_id = shape.parent_id?;
            if parent_id == Uuid::nil() {
                return None;
            }
            let &parent_idx = self.uuid_to_idx.get(&parent_id)?;
            if let Some(matrix) = self.modifiers.get(&parent_idx) {
                return Some(*matrix);
            }
            current_idx = parent_idx;
        }
    }

    fn to_update_bool(&self, shape: &Shape) -> bool {
        if !shape.is_bool() {
            return false;
        }

        let default = &Matrix::default();

        // Get parent modifier by index
        let parent_idx = self.uuid_to_idx.get(&shape.id);
        let parent_modifier = parent_idx
            .and_then(|idx| self.modifiers.get(idx))
            .unwrap_or(default);

        // Returns true if the transform of any child is different to the parent's
        shape.all_children_iter(self, true, false).any(|child_id| {
            let child_modifier = self
                .uuid_to_idx
                .get(&child_id)
                .and_then(|idx| self.modifiers.get(idx))
                .unwrap_or(default);
            !math::is_close_matrix(parent_modifier, child_modifier)
        })
    }
}

impl Default for ShapesPoolImpl {
    fn default() -> Self {
        Self::new()
    }
}

impl Clone for ShapesPoolImpl {
    fn clone(&self) -> Self {
        ShapesPoolImpl {
            shapes: self.shapes.clone(),
            counter: self.counter,
            uuid_to_idx: self.uuid_to_idx.clone(),
            // The modified_shape_cache is a derived/computed cache; reset it on clone
            // so it gets lazily rebuilt on demand rather than cloning OnceCell state.
            modified_shape_cache: HashMap::default(),
            modifiers: self.modifiers.clone(),
            modifier_uuids: self.modifier_uuids.clone(),
            structure: self.structure.clone(),
            scale_content: self.scale_content.clone(),
            has_tilts: self.has_tilts,
            tilt_matrices: RefCell::new(None),
            viewed_chains: RefCell::new(None),
            space_orders: RefCell::new(None),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::shapes::{Fill, Frame, Rect, SolidColor};

    #[test]
    fn a_change_shows_through_the_modified_copy() {
        let mut pool = ShapesPool::new();
        pool.initialize(2);
        let [board_id, rect_id] = [(); 2].map(|_| Uuid::new_v4());
        {
            let board = pool.add_shape(board_id);
            board.set_shape_type(Type::Frame(Frame::default()));
            board.set_selrect(0.0, 0.0, 400.0, 800.0);
            board.add_fill(Fill::Solid(SolidColor(skia::Color::WHITE)));
            board.children = vec![rect_id];
        }
        {
            let rect = pool.add_shape(rect_id);
            rect.set_shape_type(Type::Rect(Rect::default()));
            rect.set_selrect(20.0, 20.0, 120.0, 120.0);
            rect.set_parent(board_id);
        }
        // an animation moves the rect: the board is served as a copy
        pool.set_modifiers(HashMap::from([(rect_id, Matrix::translate((10.0, 0.0)))]));
        assert_eq!(pool.get(&board_id).expect("board").fills().count(), 1);

        pool.get_mut(&board_id).expect("board").clear_fills();
        assert_eq!(
            pool.get(&board_id).expect("board").fills().count(),
            0,
            "the copy made before the change goes"
        );
        assert_eq!(
            pool.get(&rect_id).expect("rect").selrect().left(),
            30.0,
            "the modifiers stay"
        );
    }

    #[test]
    fn a_group_left_where_it_is_and_what_it_holds_get_no_copies() {
        let mut pool = ShapesPool::new();
        pool.initialize(4);
        let [group_id, rect_id, bool_id, other_id] = [(); 4].map(|_| Uuid::new_v4());
        {
            let group = pool.add_shape(group_id);
            group.set_shape_type(Type::Group(Default::default()));
            group.set_selrect(20.0, 20.0, 120.0, 120.0);
            group.children = vec![rect_id, bool_id];
        }
        {
            let rect = pool.add_shape(rect_id);
            rect.set_shape_type(Type::Rect(Rect::default()));
            rect.set_selrect(20.0, 20.0, 120.0, 120.0);
            rect.set_parent(group_id);
        }
        {
            let bool_shape = pool.add_shape(bool_id);
            bool_shape.set_shape_type(Type::Bool(Default::default()));
            bool_shape.set_selrect(20.0, 20.0, 120.0, 120.0);
            bool_shape.set_parent(group_id);
        }
        pool.add_shape(other_id)
            .set_shape_type(Type::Rect(Rect::default()));

        // its 3D setters animate the group: its modifier changes nothing
        pool.set_modifiers(HashMap::from([(group_id, Matrix::new_identity())]));
        for id in [group_id, rect_id] {
            assert!(
                std::ptr::eq(
                    pool.get(&id).expect("shape"),
                    pool.get_raw(&id).expect("shape")
                ),
                "served as it is"
            );
        }
        assert!(
            pool.get_modifier(&rect_id).is_none(),
            "what the group holds needs no modifier of its own (3400 entries a frame)"
        );
        assert!(
            pool.get_modifier(&bool_id).is_some(),
            "but a bool, whose path follows what it holds"
        );

        // moved, it moves what it holds
        pool.set_modifiers(HashMap::from([(group_id, Matrix::translate((10.0, 0.0)))]));
        assert_eq!(pool.get(&rect_id).expect("rect").selrect().left(), 30.0);

        // and back where it is (a drag snapped back, a preview at rest), what
        // it holds is there again, not where the move before left its copy
        pool.set_modifiers(HashMap::from([(group_id, Matrix::new_identity())]));
        assert_eq!(pool.get(&rect_id).expect("rect").selrect().left(), 20.0);
        assert!(
            std::ptr::eq(
                pool.get(&rect_id).expect("rect"),
                pool.get_raw(&rect_id).expect("rect")
            ),
            "served as it is"
        );
    }

    #[test]
    fn a_render_keeps_the_homographies_until_it_ends() {
        let mut pool = ShapesPool::new();
        pool.initialize(2);
        let [board_id, rect_id] = [(); 2].map(|_| Uuid::new_v4());
        {
            let board = pool.add_shape(board_id);
            board.set_shape_type(Type::Frame(Frame::default()));
            board.set_selrect(0.0, 0.0, 400.0, 400.0);
            board.children = vec![rect_id];
        }
        {
            let rect = pool.add_shape(rect_id);
            rect.set_shape_type(Type::Rect(Rect::default()));
            rect.set_selrect(100.0, 100.0, 200.0, 200.0);
            rect.set_parent(board_id);
            rect.set_tilt(Some(math::tilt::Tilt::new(0.0, 40.0)), false);
        }
        pool.mark_tilts();

        assert!(pool.begin_tilts());
        assert!(!pool.begin_tilts(), "the first to begin ends it");
        let seen = pool.get(&rect_id).expect("rect").tilt_matrix(&pool);
        assert!(seen.is_some(), "it tilts");
        assert_eq!(pool.kept_tilt(&rect_id), Some(seen));
        pool.end_tilts();
        assert_eq!(pool.kept_tilt(&rect_id), None, "kept no longer");
    }

    #[test]
    fn get_mut_refreshes_the_modified_shape() {
        let mut pool = ShapesPool::new();
        pool.initialize(1);
        let id = Uuid::new_v4();
        pool.add_shape(id).set_opacity(1.0);

        pool.set_modifiers(HashMap::from([(id, skia::Matrix::translate((10.0, 0.0)))]));
        assert_eq!(pool.get(&id).expect("shape").opacity, 1.0);

        pool.get_mut(&id).expect("shape").set_opacity(0.5);
        assert_eq!(pool.get(&id).expect("shape").opacity, 0.5);
    }

    fn pool_with_parent_and_child() -> (ShapesPool, Uuid, Uuid) {
        let mut pool = ShapesPool::new();
        pool.initialize(2);
        let parent = Uuid::new_v4();
        let child = Uuid::new_v4();
        pool.add_shape(parent).add_child(child);
        pool.add_shape(child).set_parent(parent);
        (pool, parent, child)
    }

    #[test]
    fn with_export_root_hides_only_the_root_fills() {
        let (mut pool, parent, child) = pool_with_parent_and_child();
        let fills = vec![shapes::Fill::Solid(shapes::SolidColor(skia::Color::RED))];
        for id in [parent, child] {
            let shape = pool.get_mut(&id).expect("shape");
            shape.set_fills(fills.clone());
            shape.set_hide_fill_on_export(true);
        }

        pool.with_export_root(&parent, |tree| {
            assert!(tree.get(&parent).expect("parent").fills.is_empty());
            assert_eq!(tree.get(&child).expect("child").fills, fills);
        });

        assert_eq!(pool.get(&parent).expect("parent").fills, fills);
    }

    #[test]
    fn set_modifiers_passes_a_move_down_to_children() {
        let (mut pool, parent, child) = pool_with_parent_and_child();
        let translate = skia::Matrix::translate((10.0, 0.0));

        pool.set_modifiers(HashMap::from([(parent, translate)]));

        assert_eq!(pool.get_modifier(&child), Some(&translate));
    }

    #[test]
    fn set_modifiers_passes_a_move_down_to_bool_operands() {
        let (mut pool, parent, child) = pool_with_parent_and_child();
        pool.get_mut(&parent)
            .expect("parent")
            .set_shape_type(shapes::Type::Bool(shapes::Bool::default()));
        let translate = skia::Matrix::translate((10.0, 0.0));

        pool.set_modifiers(HashMap::from([(parent, translate)]));

        assert_eq!(pool.get_modifier(&child), Some(&translate));
    }

    #[test]
    fn set_modifiers_passes_a_move_down_to_the_mask() {
        let mut pool = ShapesPool::new();
        pool.initialize(3);
        let (group, mask, content) = (Uuid::new_v4(), Uuid::new_v4(), Uuid::new_v4());
        let shape = pool.add_shape(group);
        shape.set_shape_type(shapes::Type::Group(shapes::Group {
            masked: true,
            ..Default::default()
        }));
        shape.add_child(mask);
        shape.add_child(content);
        pool.add_shape(mask).set_parent(group);
        pool.add_shape(content).set_parent(group);
        let translate = skia::Matrix::translate((10.0, 0.0));

        pool.set_modifiers(HashMap::from([(group, translate)]));

        assert_eq!(pool.get_modifier(&mask), Some(&translate));
        assert_eq!(pool.get_modifier(&content), Some(&translate));
    }

    #[test]
    fn set_modifiers_keeps_a_resize_on_the_parent() {
        let (mut pool, parent, child) = pool_with_parent_and_child();

        pool.set_modifiers(HashMap::from([(parent, skia::Matrix::scale((1.0, 2.4)))]));

        assert_eq!(pool.get_modifier(&child), None);
    }
}
