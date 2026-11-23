mod debug;
mod fills;
pub mod filters;
mod fonts;
pub mod gpu_state;
pub mod grid_layout;
mod images;
mod options;
pub mod pdf;
pub mod planes;
pub mod raster;
mod resources;
mod scene;
mod shadows;
pub mod shape_renderer;
mod strokes;
mod surfaces;
pub mod svg;
pub mod text;
pub mod text_editor;
pub mod text_units;
mod ui;
mod vector;

use skia_safe::{self as skia, Matrix, RRect, Rect};
use std::borrow::Cow;
use std::collections::{HashMap, HashSet};
use std::rc::Rc;

use options::RenderOptions;
pub(crate) use strokes::per_side_stroke_outline;
pub use surfaces::{SurfaceId, Surfaces};

use crate::error::{Error, Result};
use crate::globals::get_text_editor_state;
use crate::math;
use crate::math::tilt;
use crate::shapes::{
    all_with_ancestors, modifier_changes_text_layout, radius_to_sigma, Blur, BlurType, Corners,
    Fill, MaskMode, Shadow, Shape, SolidColor, Stroke, StrokeKind, Type,
};
use crate::state::{ShapesPoolMutRef, ShapesPoolRef, SpaceOrder};
use crate::tiles::{self, PendingTiles, TileRect};
use crate::uuid::Uuid;
use crate::view::{self, Viewbox};
use crate::wapi;
use crate::{get_gpu_state, get_resources, performance};

pub use fonts::*;
pub use images::*;
pub(crate) use resources::RenderResources;

type ClipStack = Vec<(Rect, Option<Corners>, Matrix)>;

#[repr(u8)]
pub enum FrameType {
    None = 0,
    Partial = 1,
    Full = 2,
    /// Viewport tiles are presented; interest-ring work may still be pending.
    /// Frontend should keep requesting frames (like Partial) but may treat the
    /// Target as freshly composited (like Full) for overlays.
    ViewportReady = 3,
}

#[allow(dead_code)]
#[repr(u8)]
pub enum RenderFlag {
    None = 0,
    Partial = 1,
    /// Rebuilds the tile index without leaving fast mode.
    SyncTiles = 4,
}

#[derive(Debug)]
pub struct NodeRenderState {
    pub id: Uuid,
    // We use this bool to keep that we've traversed all the children inside this node.
    visited_children: bool,
    // This is used to clip the content of frames.
    clip_bounds: Option<ClipStack>,
    // This is a flag to indicate that we've already drawn the mask of a masked group.
    visited_mask: bool,
    // Set while we're drawing the mask shape of a masked group: how the
    // mask keeps what the group holds.
    mask: Option<MaskMode>,
    // True when this container was flattened (enter/exit skipped).
    flattened: bool,
}

/// The parts of a drop-shadow silhouette walk that stay the same at every
/// level. Only the clip stack changes as the walk descends.
#[derive(Clone, Copy)]
struct SilhouettePass<'a> {
    tree: ShapesPoolRef<'a>,
    scale: f32,
    extra_layer_blur: Option<Blur>,
    target_surface: SurfaceId,
}

/// Get simplified children of a container, flattening nested flattened containers
fn get_simplified_children<'a>(tree: ShapesPoolRef<'a>, shape: &'a Shape) -> Vec<Uuid> {
    let mut result = Vec::new();

    for child_id in shape.children_ids_iter(false) {
        if let Some(child) = tree.get(child_id) {
            if child.can_flatten() {
                // Child is flattened: recursively get its simplified children
                result.extend(get_simplified_children(tree, child));
            } else {
                // Child is not flattened: add it directly
                result.push(*child_id);
            }
        }
    }

    result
}

impl NodeRenderState {
    pub fn is_root(&self) -> bool {
        self.id.is_nil()
    }

    /// Calculates the clip bounds for child elements of a given shape.
    ///
    /// This function determines the clipping region that should be applied to child elements
    /// when rendering. It takes into account the element's selection rectangle, transform.
    ///
    /// # Parameters
    ///
    /// * `element` - The shape element for which to calculate clip bounds
    /// * `offset` - Optional offset (x, y) to adjust the bounds position. When provided,
    ///   the bounds are translated by the negative of this offset, effectively moving
    ///   the clipping region to compensate for coordinate system transformations.
    ///   This is useful for nested coordinate systems or when elements are grouped
    ///   and need relative positioning adjustments.
    fn append_clip(
        clip_stack: Option<ClipStack>,
        clip: (Rect, Option<Corners>, Matrix),
    ) -> Option<ClipStack> {
        match clip_stack {
            Some(mut stack) => {
                stack.push(clip);
                Some(stack)
            }
            None => Some(vec![clip]),
        }
    }

    pub fn get_children_clip_bounds(
        &self,
        element: &Shape,
        offset: Option<(f32, f32)>,
        clip_inset: Option<f32>,
        projection: Option<&Matrix>,
    ) -> Option<ClipStack> {
        if self.id.is_nil() {
            return self.clip_bounds.clone();
        }

        Self::append_child_clip(
            element,
            self.clip_bounds.clone(),
            offset,
            clip_inset,
            projection,
        )
    }

    /// Appends `element`'s own clip to `clip_bounds`, for walks that carry a
    /// bare [`ClipStack`] instead of a [`NodeRenderState`] (the drop-shadow
    /// silhouette recursion). Returns the stack untouched when `element` does
    /// not clip its content. `projection` is the tilt `element` is drawn
    /// through (see `RenderState::tilt_projection`): it clips in that plane.
    fn append_child_clip(
        element: &Shape,
        clip_bounds: Option<ClipStack>,
        offset: Option<(f32, f32)>,
        clip_inset: Option<f32>,
        projection: Option<&Matrix>,
    ) -> Option<ClipStack> {
        if !element.clip() {
            return clip_bounds;
        }

        let mut bounds = element.selrect();
        if let Some(offset) = offset {
            let x = bounds.x() - offset.0;
            let y = bounds.y() - offset.1;
            let width = bounds.width();
            let height = bounds.height();
            bounds.set_xywh(x, y, width, height);
        }
        let mut transform = element.transform;
        transform.post_translate(bounds.center());
        transform.pre_translate(-bounds.center());
        if let Some(projection) = projection {
            transform.post_concat(projection);
        }

        let corners = match &element.shape_type {
            Type::Rect(data) => data.corners,
            Type::Frame(data) => data.corners,
            _ => None,
        };

        if let Some(clip_inset) = clip_inset.filter(|&e| e > 0.0) {
            bounds.inset((clip_inset, clip_inset));
        }

        Self::append_clip(clip_bounds, (bounds, corners, transform))
    }

    /// Calculates the clip bounds for shadow rendering of a given shape.
    ///
    /// This function determines the clipping region that should be applied when rendering a
    /// shadow for a shape element. For frames, it uses the shadow bounds to clip nested
    /// shadows. For groups, it returns the existing clip bounds since groups should not
    /// constrain nested shadows based on their selection rectangle bounds.
    ///
    /// # Parameters
    ///
    /// * `element` - The shape element for which to calculate shadow clip bounds
    /// * `shadow` - The shadow configuration containing blur, offset, and other properties
    pub fn get_nested_shadow_clip_bounds(
        &self,
        element: &Shape,
        shadow: &Shadow,
        projection: Option<&Matrix>,
    ) -> Option<ClipStack> {
        if self.id.is_nil() {
            return self.clip_bounds.clone();
        }

        // Assert that the shape is either a Frame or Group
        assert!(
            matches!(element.shape_type, Type::Frame(_) | Type::Group(_)),
            "Shape must be a Frame or Group for nested shadow clip bounds calculation"
        );

        match &element.shape_type {
            Type::Frame(_) => {
                let mut bounds = element.get_selrect_shadow_bounds(shadow);
                let blur_inset = (shadow.blur * 2.).max(0.0);
                if blur_inset > 0.0 {
                    let max_inset_x = (bounds.width() * 0.5).max(0.0);
                    let max_inset_y = (bounds.height() * 0.5).max(0.0);
                    // Clamp the inset so we never shrink more than half of the width/height;
                    // otherwise the rect could end up inverted on small frames.
                    let inset_x = blur_inset.min(max_inset_x);
                    let inset_y = blur_inset.min(max_inset_y);
                    if inset_x > 0.0 || inset_y > 0.0 {
                        bounds.inset((inset_x, inset_y));
                    }
                }

                let mut transform = element.transform;
                transform.post_translate(element.center());
                transform.pre_translate(-element.center());
                if let Some(projection) = projection {
                    transform.post_concat(projection);
                }

                let corners = match &element.shape_type {
                    Type::Frame(data) => data.corners,
                    _ => None,
                };

                Self::append_clip(self.clip_bounds.clone(), (bounds, corners, transform))
            }
            _ => self.clip_bounds.clone(),
        }
    }
}

/// Represents the "focus mode" state used during rendering.
///
/// Focus mode allows selectively highlighting or isolating specific shapes (UUIDs)
/// during the render pass. It maintains a list of shapes to focus and tracks
/// whether the current rendering context is inside a focused element.
///
/// # Focus Propagation
/// If a shape is in focus, all its nested content
/// is also considered to be in focus for the duration of the render traversal. Focus
/// state propagates *downward* through the tree while rendering.
///
/// # Usage
/// - `set_shapes(...)` to activate focus mode for specific elements and their anidated content.
/// - `clear()` to disable focus mode.
/// - `reset()` should be called at the beginning of the render loop.
/// - `enter(...)` / `exit(...)` should be called when entering and leaving shape
///   render contexts.
/// - `is_active()` returns whether the current shape is being rendered in focus.
#[derive(Clone)]
pub struct FocusMode {
    shapes: Vec<Uuid>,
    depth: u32,
}

impl FocusMode {
    pub fn new() -> Self {
        FocusMode {
            shapes: Vec::new(),
            depth: 0,
        }
    }

    pub fn clear(&mut self) {
        self.shapes.clear();
        self.depth = 0;
    }

    pub fn set_shapes(&mut self, shapes: Vec<Uuid>) {
        self.shapes = shapes;
    }

    /// Returns `true` if the given shape ID should be focused.
    /// If the `shapes` list is empty, focus applies to all shapes.
    pub fn should_focus(&self, id: &Uuid) -> bool {
        self.shapes.is_empty() || self.shapes.contains(id)
    }

    pub fn enter(&mut self, id: &Uuid) {
        if self.should_focus(id) {
            self.depth += 1;
        }
    }

    pub fn exit(&mut self, id: &Uuid) {
        if self.should_focus(id) && self.depth > 0 {
            self.depth -= 1;
        }
    }

    pub fn is_active(&self) -> bool {
        self.depth > 0
    }

    pub fn reset(&mut self) {
        self.depth = 0;
    }
}

fn text_layout_cache_rotation_only(tree: ShapesPoolRef, shape: &Shape) -> bool {
    tree.get_raw(&shape.id)
        .zip(tree.get_layout_modifier(&shape.id))
        .is_some_and(|(base, modifier)| !modifier_changes_text_layout(base, &modifier))
}

/// `shape` with the distance the units of its text that turn in 3D are
/// seen from, as `distances` (the pass's `unit_distances`) holds it: what
/// every path that paints a text needs (see `Shape::text_unit_distance`).
fn with_unit_distance<'a>(
    distances: &HashMap<Uuid, Option<f32>>,
    shape: &'a Shape,
) -> Cow<'a, Shape> {
    match distances.get(&shape.id).copied().flatten() {
        Some(distance) if shape.text_unit_distance != Some(distance) => {
            let mut shape = shape.clone();
            shape.text_unit_distance = Some(distance);
            Cow::Owned(shape)
        }
        _ => Cow::Borrowed(shape),
    }
}

/*
 * Sort by z_index descending (higher z renders on top).
 * The sort is stable so if the values are equal the index for the children
 * has preference.
 * When changing this method check the benchmark
 */
fn sort_z_index(tree: ShapesPoolRef, element: &Shape, children_ids: Vec<Uuid>) -> Vec<Uuid> {
    let ids = layout_sorted(tree, element, children_ids);
    // the layers of a 3D space draw back to front, those of the 3D space
    // groups in it among them
    if tree.has_tilts() && element.three_d_space() {
        depth_sorted(tree, space_layers(tree, ids), false)
            .into_iter()
            .map(|(id, _)| id)
            .collect()
    } else {
        ids
    }
}

/// `sort_z_index` for the walk that draws: a layer of a 3D space that
/// another crosses draws in parts, each with the cuts that keep it (see
/// `split_crossings`), in their place among the others. The order of a 3D
/// space holds while a frame renders (see `ShapesPoolImpl::begin_tilts`):
/// the walk of each tile asks for it again.
fn sort_z_index_cut(tree: ShapesPoolRef, element: &Shape, children_ids: Vec<Uuid>) -> SpaceOrder {
    if !(tree.has_tilts() && element.three_d_space()) {
        let ids = layout_sorted(tree, element, children_ids);
        return Rc::new(ids.into_iter().map(|id| (id, Vec::new())).collect());
    }
    if let Some(order) = tree.kept_space_order(&element.id, &children_ids) {
        return order;
    }
    let ids = layout_sorted(tree, element, children_ids.clone());
    let order = Rc::new(depth_sorted(tree, space_layers(tree, ids), true));
    tree.keep_space_order(element.id, children_ids, order.clone());
    order
}

/// `children_ids` in the order of the layout of `element`, by their z-index.
fn layout_sorted(tree: ShapesPoolRef, element: &Shape, children_ids: Vec<Uuid>) -> Vec<Uuid> {
    if element.has_layout() {
        let mut ids = children_ids;

        if element.is_flex() && !element.is_flex_reverse() {
            ids.reverse();
        }
        ids.sort_by(|id1, id2| {
            let z1 = tree.get(id1).map(|s| s.z_index()).unwrap_or(0);
            let z2 = tree.get(id2).map(|s| s.z_index()).unwrap_or(0);
            z2.cmp(&z1)
        });
        ids
    } else {
        children_ids
    }
}

/// Whether the walk of a 3D space goes through `shape` to what it holds:
/// a 3D space group or a board that opens into the space (see
/// `Shape::is_space_node`) draws nothing of its own, so what it holds sorts
/// with the other layers of the space it is in, as CSS sorts the elements
/// of one 3D rendering context. Not one that is hidden, nor one whose fills
/// its layers take.
fn opens_into_space(tree: ShapesPoolRef, shape: &Shape) -> bool {
    shape.is_space_node(tree) && !shape.hidden && shape.fills.is_empty()
}

/// `ids` (front first), the layers of a 3D space, with each 3D space group
/// among them that opens into it (see `opens_into_space`) replaced by what
/// it holds, as deep as they go.
fn space_layers(tree: ShapesPoolRef, ids: Vec<Uuid>) -> Vec<Uuid> {
    if !ids.iter().any(|id| {
        tree.get(id)
            .is_some_and(|shape| opens_into_space(tree, shape))
    }) {
        return ids;
    }
    let mut layers = Vec::with_capacity(ids.len());
    for id in ids {
        match tree.get(&id) {
            Some(group) if opens_into_space(tree, group) => {
                layers.extend(space_layers(tree, group.children_ids(false)));
            }
            _ => layers.push(id),
        }
    }
    layers
}

/// A layer of a 3D space as `depth_sorted` orders it: how far its middle
/// comes towards the viewer, its corners in the space, where the viewer of
/// the space is (see `Shape::space_face`), the part of it that shows (see
/// `tilt::visible_corners`) and the box that part shows in (see
/// `tilt::screen_box`).
#[derive(Clone)]
struct SpaceLayer {
    id: Uuid,
    depth: f64,
    corners: [[f64; 3]; 4],
    /// Its corners before its tilts (its transform done), as `corners`
    /// are in the space: where a cut of it lies as it draws (see
    /// `tilt::plane_point`).
    flat: [[f64; 2]; 4],
    eye: [f64; 3],
    shown: Vec<[f64; 3]>,
    /// What shows of it on the board, within the board when it clips (see
    /// `tilt::screen_polygon`, `tilt::clip_polygon`).
    polygon: Vec<[f64; 2]>,
    bounds: [f64; 4],
    /// The cuts that keep this part of it, when a layer crossing it split
    /// it (see `split_crossings`): none for a whole layer.
    cuts: Vec<tilt::Cut>,
}

impl SpaceLayer {
    /// Whether this layer, the `index`th from the back, draws before
    /// `other`, the `other_index`th: it shows behind it (see
    /// `tilt::fronts`); in one plane they keep their order; crossing, the
    /// one whose middle comes less towards the viewer; `None` when they meet
    /// at an edge and cover nothing of each other.
    fn draws_before(&self, index: usize, other: &SpaceLayer, other_index: usize) -> Option<bool> {
        match tilt::fronts(
            &self.corners,
            &self.shown,
            &other.corners,
            &other.shown,
            self.eye,
        ) {
            (true, false) => Some(true),
            (false, true) => Some(false),
            // meeting at an edge, they cover nothing of each other
            (true, true) => None,
            _ if tilt::coplanar(&self.corners, &other.corners) => Some(index < other_index),
            _ => Some(match self.depth.partial_cmp(&other.depth) {
                Some(std::cmp::Ordering::Less) => true,
                Some(std::cmp::Ordering::Greater) => false,
                _ => index < other_index,
            }),
        }
    }

    /// Whether this layer and `other` cross each other in depth: neither
    /// lies all on one side of the plane of the other, nor in one plane.
    fn crosses(&self, other: &SpaceLayer) -> bool {
        tilt::fronts(
            &self.corners,
            &self.shown,
            &other.corners,
            &other.shown,
            self.eye,
        ) == (false, false)
            && !tilt::coplanar(&self.corners, &other.corners)
    }

    /// This layer in the parts the plane of `by` cuts it in, the one on
    /// the side of the viewer first, each with the cut that keeps it (a
    /// line of its plane as it draws, see `tilt::Cut`); `None` when the
    /// plane does not cut it, or the cut shows as a point.
    fn split(
        &self,
        by: &SpaceLayer,
        clip: Option<&[[f64; 2]; 4]>,
    ) -> Option<(SpaceLayer, SpaceLayer)> {
        let (front, back, chord) = tilt::split_by_plane(&by.corners, &self.shown, self.eye)?;
        let from = tilt::plane_point(&self.corners, &self.flat, chord[0])?;
        let to = tilt::plane_point(&self.corners, &self.flat, chord[1])?;
        if (to[0] - from[0]).hypot(to[1] - from[1]) < 1e-6 {
            return None;
        }
        let middle = |points: &[[f64; 3]]| {
            let n = points.len() as f64;
            points.iter().fold([0.0; 3], |m, p| {
                [m[0] + p[0] / n, m[1] + p[1] / n, m[2] + p[2] / n]
            })
        };
        let inside = tilt::plane_point(&self.corners, &self.flat, middle(&front))?;
        let cut = tilt::Cut { from, to };
        let cut = if cut.keeps(inside) {
            cut
        } else {
            cut.reversed()
        };
        let part = |shown: Vec<[f64; 3]>, cut: tilt::Cut| {
            let polygon = tilt::screen_polygon(&shown, self.eye);
            let polygon = match clip {
                Some(clip) => tilt::clip_polygon(&polygon, clip),
                None => polygon,
            };
            let mut cuts = self.cuts.clone();
            cuts.push(cut);
            SpaceLayer {
                depth: middle(&shown)[2],
                bounds: tilt::polygon_box(&polygon),
                polygon,
                shown,
                cuts,
                ..self.clone()
            }
        };
        Some((part(front, cut), part(back, cut.reversed())))
    }

    /// Whether what shows of this layer and of `other` cover each other: a
    /// pair whose boxes meet need not, and what lies outside the board, when
    /// it clips, does not show. Long layers near the viewer spread far off
    /// the board, and the orders of what covers nothing there went round in
    /// circles (a plank drawn over the packs on it).
    fn overlaps(&self, other: &SpaceLayer) -> bool {
        self.bounds[0] <= other.bounds[2]
            && other.bounds[0] <= self.bounds[2]
            && self.bounds[1] <= other.bounds[3]
            && other.bounds[1] <= self.bounds[3]
            && tilt::polygons_meet(&self.polygon, &other.polygon)
    }
}

/// `ids` (front first), the layers of a 3D space, front first as they
/// show. Only layers that cover each other on the screen (the boxes of
/// what shows of them meet, see `tilt::screen_box`; what lies behind the
/// viewer meets none) have to draw in an order: the one behind (see
/// `SpaceLayer::draws_before`) first. Those orders sort them
/// (Kahn's), the lowest in the layers first of those free to draw; where
/// they go round in a circle, the one of them furthest back draws first.
/// Only pairs whose boxes meet are compared (a sweep over the boxes from
/// the left), so a space of many layers sorts as well as one of a few.
/// With `split`, layers that cross each other draw in parts first (see
/// `split_crossings`), each with the cuts that keep it; else whole.
fn depth_sorted(tree: ShapesPoolRef, ids: Vec<Uuid>, split: bool) -> Vec<(Uuid, Vec<tilt::Cut>)> {
    // the box of the board that sees them, when it clips
    let clip = ids
        .first()
        .and_then(|id| tree.get(id))
        .and_then(|s| s.camera_board(tree))
        .filter(|board| board.clip_content)
        .map(|board| {
            let r = board.selrect;
            let transform = board.centered_transform();
            [
                (r.left, r.top),
                (r.right, r.top),
                (r.right, r.bottom),
                (r.left, r.bottom),
            ]
            .map(|(x, y)| {
                let p = transform.map_point(skia::Point::new(x, y));
                [p.x as f64, p.y as f64]
            })
        });
    let mut layers: Vec<SpaceLayer> = ids
        .iter()
        .rev()
        .filter_map(|id| {
            tree.get(id).map(|s| {
                let (corners, eye) = s.space_face(tree);
                let shown = tilt::visible_corners(&corners, eye);
                let polygon = tilt::screen_polygon(&shown, eye);
                let polygon = match &clip {
                    Some(clip) => tilt::clip_polygon(&polygon, clip),
                    None => polygon,
                };
                let (r, transform) = (s.selrect, s.centered_transform());
                let flat = [
                    (r.left, r.top),
                    (r.right, r.top),
                    (r.right, r.bottom),
                    (r.left, r.bottom),
                ]
                .map(|(x, y)| {
                    let p = transform.map_point(skia::Point::new(x, y));
                    [p.x as f64, p.y as f64]
                });
                SpaceLayer {
                    id: *id,
                    depth: s.depth(tree),
                    corners,
                    flat,
                    eye,
                    bounds: tilt::polygon_box(&polygon),
                    polygon,
                    shown,
                    cuts: Vec::new(),
                }
            })
        })
        .collect();
    if layers.len() != ids.len() {
        return ids.into_iter().map(|id| (id, Vec::new())).collect();
    }
    if split {
        split_crossings(&mut layers, clip.as_ref());
    }
    // back first
    let order = tilt::sorted_by_constraints(
        layers.len(),
        |i| layers[i].bounds,
        |i, j| layers[i].overlaps(&layers[j]),
        |i, j| layers[i].draws_before(i, &layers[j], j),
        |i| layers[i].depth,
    );
    order
        .into_iter()
        .rev()
        .map(|i| (layers[i].id, std::mem::take(&mut layers[i].cuts)))
        .collect()
}

/// How many parts the layers of a 3D space that cross each other may
/// split into, all of them: past it, the others draw whole.
const MAX_SPACE_PARTS: usize = 256;

/// `layers` with each two of them that cross each other in depth (see
/// `SpaceLayer::crosses`) split, so that neither shows whole in front of
/// the other: the one the other cuts the shorter way, in the part on the
/// side of the viewer of the plane of the other and the part behind it
/// (see `SpaceLayer::split`), which order then as any other two layers.
/// As browsers draw the elements of one 3D rendering context that cross:
/// two cards through each other, a stick through a wall. Only layers that
/// cover each other on the screen are tried, by a sweep over their boxes;
/// the parts of a layer try again with the parts of the other.
fn split_crossings(layers: &mut Vec<SpaceLayer>, clip: Option<&[[f64; 2]; 4]>) {
    let boxes: Vec<[f64; 4]> = layers.iter().map(|l| l.bounds).collect();
    let mut pairs = Vec::new();
    tilt::sweep_pairs(&boxes, |i, j| {
        if layers[i].overlaps(&layers[j]) && layers[i].crosses(&layers[j]) {
            pairs.push((i, j));
        }
    });
    // the parts of each layer, by its index
    let mut parts: Vec<Vec<usize>> = (0..layers.len()).map(|i| vec![i]).collect();
    let limit = layers.len() + MAX_SPACE_PARTS;
    for (a, b) in pairs {
        'parts: loop {
            for pa in parts[a].clone() {
                for pb in parts[b].clone() {
                    let (la, lb) = (&layers[pa], &layers[pb]);
                    if !(la.overlaps(lb) && la.crosses(lb)) {
                        continue;
                    }
                    // the one the other cuts the shorter way: a stick
                    // through a wall splits, not the wall
                    let a_cut = la.split(lb, clip);
                    let b_cut = lb.split(la, clip);
                    let chord = |parts: &Option<(SpaceLayer, SpaceLayer)>| {
                        parts.as_ref().map(|(front, _)| {
                            let cut = front.cuts.last().expect("a cut");
                            (cut.to[0] - cut.from[0]).hypot(cut.to[1] - cut.from[1])
                        })
                    };
                    let (cut, owner, split) = match (chord(&a_cut), chord(&b_cut)) {
                        (Some(x), Some(y)) if y < x => (pb, b, b_cut),
                        (Some(_), _) => (pa, a, a_cut),
                        (None, Some(_)) => (pb, b, b_cut),
                        (None, None) => continue,
                    };
                    let (front, back) = split.expect("a split");
                    layers[cut] = front;
                    layers.push(back);
                    parts[owner].push(layers.len() - 1);
                    if layers.len() >= limit {
                        return;
                    }
                    continue 'parts;
                }
            }
            break;
        }
    }
}

/// What shows of `shape`, drawn through `projection`, when it reaches the
/// viewer: its plane cut where it comes too near (see
/// `tilt::visible_polygon`), around it far enough for its strokes and
/// shadows, a path of the plane before the projection; `None` when it
/// shows whole. Drawn without it, what lies behind the viewer would show
/// turned over in front of it.
fn view_clip_path(shape: &Shape, projection: &Matrix) -> Option<skia::Path> {
    let r = shape.selrect;
    let transform = shape.centered_transform();
    let quad = |m: f32| {
        [
            (r.left - m, r.top - m),
            (r.right + m, r.top - m),
            (r.right + m, r.bottom + m),
            (r.left - m, r.bottom + m),
        ]
        .map(|(x, y)| transform.map_point(skia::Point::new(x, y)))
    };
    if !tilt::reaches_viewer_at(projection, &quad(0.0)) {
        return None;
    }
    let shown = tilt::visible_polygon(projection, &quad(r.width().max(r.height()) + 2000.0));
    (shown.len() >= 3).then(|| skia::Path::polygon(&shown, true, None, None))
}

/// How far a clip reaches past its edges, device px (see
/// `RenderState::apply_clip_stack_to_surfaces`). It clips hard (no
/// antialiasing): a pixel an edge crosses shows what is clipped in full or
/// not at all, and it does when the edge leaves at least 5 % of it inside,
/// so the antialiased edges of what is clipped stay. Half a pixel put the
/// centre of the pixel just outside an edge on a pixel border (a board at
/// x 0 at any zoom, every board at a zoom of 100 %) right on the clip, and
/// rounding decided whether a layer spilling over showed a row or a column
/// more there: the ceiling of the coffee aisle a row above its board, and,
/// as tiles and the passes of bands of them have their origins apart and
/// rounded apart, a column of a 3D pack past its left edge (x 0) by bands.
const CLIP_OUTSET_PX: f32 = 0.45;

/// `bounds`, the clip of a board in the space it draws at `scale`, out by
/// `CLIP_OUTSET_PX` device pixels each way, for a hard clip.
fn outset_clip(mut bounds: Rect, scale: f32) -> Rect {
    let outset = CLIP_OUTSET_PX / scale;
    bounds.outset((outset, outset));
    bounds
}

/// The clip of a board, `bounds` in the space `transform` draws, when its
/// tilt brings it to the viewer: what shows of its box (see
/// `tilt::visible_polygon`), its corners square, as a path of that space
/// (empty when none of it shows); `None` when it shows whole, and clips as
/// a rect. Through a perspective that reaches the viewer, a rect clips
/// nothing it should: what the board holds would not draw.
fn cut_clip_path(bounds: &Rect, transform: &Matrix) -> Option<skia::Path> {
    if !transform.has_perspective() {
        return None;
    }
    let corners = [
        skia::Point::new(bounds.left, bounds.top),
        skia::Point::new(bounds.right, bounds.top),
        skia::Point::new(bounds.right, bounds.bottom),
        skia::Point::new(bounds.left, bounds.bottom),
    ];
    if !tilt::reaches_viewer_at(transform, &corners) {
        return None;
    }
    let shown = tilt::visible_polygon(transform, &corners);
    Some(if shown.len() >= 3 {
        skia::Path::polygon(&shown, true, None, None)
    } else {
        skia::Path::new()
    })
}

/// Whether a layer `element` holds, as deep as they go, leaves its plane
/// (see `RenderState::holds_three_d`), kept in `cache` by the group.
fn holds_three_d(cache: &mut HashMap<Uuid, bool>, element: &Shape, tree: ShapesPoolRef) -> bool {
    if let Some(holds) = cache.get(&element.id) {
        return *holds;
    }
    let mut holds = false;
    for id in element.children_ids_iter(false) {
        let Some(child) = tree.get(id) else {
            continue;
        };
        if child.is_tilted()
            || child.translate_z.abs() > 1e-6
            || child.text_units.is_some()
            || holds_three_d(cache, child, tree)
        {
            holds = true;
            break;
        }
    }
    cache.insert(element.id, holds);
    holds
}

/// Children bottom to top, in the same order the GPU renderer paints them.
pub(crate) fn children_paint_order(tree: ShapesPoolRef, element: &Shape) -> Vec<Uuid> {
    let mut ids = sort_z_index(tree, element, element.children_ids(false));
    ids.reverse();
    ids
}

/// Whether this `render_shape_exit` pass closes the shape's focus scope. A
/// masked group keeps it open across the mask pass.
fn exit_closes_focus_scope(element: &Shape, visited_mask: bool) -> bool {
    visited_mask || !element.is_masked_group()
}

/// Whether this pass pops the nested fill/blur/shadow stacks, pushed once on
/// enter. The mask pass skips them.
fn exit_pops_nested_stacks(element: &Shape, visited_mask: bool) -> bool {
    !(visited_mask && element.is_masked_group())
}

/// Whether drawing `shape` changes the matrix of the canvas, which it must
/// then restore: a clip, an offset, a transform of its own, or the move a
/// modifier gives an SVG element (`svg_transform`, as its box only moves).
/// Left on the canvas, the move of an SVG element went on to every shape
/// drawn after it on that surface, as in the mask of a masked group.
fn shape_draw_needs_save(shape: &Shape, clipped: bool, offset: bool) -> bool {
    clipped || offset || !shape.transform.is_identity() || shape.svg_transform().is_some()
}

/// Whether this pass draws strokes over the children: all of them for a
/// clipped frame, only the inner one otherwise.
fn exit_draws_strokes_over_children(element: &Shape, visited_mask: bool) -> bool {
    !visited_mask
        && (element.clip()
            || (matches!(element.shape_type, Type::Frame(_)) && element.has_inner_stroke()))
}

/// Whether the exit pass (see `exit_draws_strokes_over_children`) has
/// strokes to draw: any where the shape clips, an inner one otherwise. Its
/// copy of the shape has no fills or shadows, so for a frame or a group
/// without those strokes it drew nothing, made and drawn all the same for
/// every clipped board and every group (they clip unless told). The copy of
/// another shape inherits the fills round it.
fn exit_has_strokes(element: &Shape) -> bool {
    if !matches!(element.shape_type, Type::Frame(_) | Type::Group(_)) {
        return true;
    }
    let is_open = element.is_open();
    element
        .strokes
        .iter()
        .any(|stroke| element.clip() || stroke.render_kind(is_open) == StrokeKind::Inner)
}

/// The layer blur a shape draws its fills and strokes with. None in fast
/// mode, nor for a clipped board with a layer blur, which blurs itself and
/// its content as one layer (`frame_has_blur`). Else its own: as it is with
/// `ignore_nested_blurs`, or as one with those of the groups round it
/// (`combined`), and as it is when that gives none.
fn drawn_layer_blur(
    own: Option<Blur>,
    frame_has_blur: bool,
    ignore_nested_blurs: bool,
    skip_effects: bool,
    combined: impl FnOnce(Option<Blur>) -> Option<Blur>,
) -> Option<Blur> {
    if skip_effects {
        None
    } else if ignore_nested_blurs {
        if frame_has_blur {
            None
        } else {
            own
        }
    } else if !frame_has_blur {
        combined(own).or(own)
    } else {
        None
    }
}

struct RenderStats {
    pub counts: HashMap<Uuid, i32>,
}

#[allow(dead_code)]
impl RenderStats {
    pub fn new() -> Self {
        Self {
            counts: HashMap::new(),
        }
    }

    fn count(&mut self, id: Uuid) -> i32 {
        let counter = self.counts.entry(id).or_insert(0);
        *counter += 1;
        *counter
    }

    fn clear(&mut self) {
        self.counts.clear();
    }

    #[allow(dead_code)]
    fn get(&self, id: &Uuid) -> Option<&i32> {
        self.counts.get(id)
    }

    fn print(&self) {
        let mut sum: i32 = 0;
        for (&id, &count) in self.counts.iter() {
            println!("{}: {}", id, count);
            sum += count;
        }
        println!("{}: {}", self.counts.len(), sum);
    }
}

pub(crate) struct RenderState {
    pub options: RenderOptions,
    stats: RenderStats,
    pub surfaces: Surfaces,
    pub viewbox: Viewbox,
    pub cached_viewbox: Viewbox,
    pub background_color: skia::Color,
    // Stack of nodes pending to be rendered.
    pending_nodes: Vec<NodeRenderState>,
    pub current_tile: Option<tiles::Tile>,
    pub render_area: Rect,
    // render_area expanded by surface margins — used for visibility checks so that
    // shapes in the margin zone are rendered (needed for background blur sampling).
    pub render_area_with_margins: Rect,
    pub tile_viewbox: tiles::TileViewbox,
    pub tiles: tiles::TileHashMap,
    pub pending_tiles: PendingTiles,
    // nested_fills maintains a stack of group  fills that apply to nested shapes
    // without their own fill definitions. This is necessary because in SVG, a group's `fill`
    // can affect its child elements if they don't specify one themselves. If the planned
    // migration to remove group-level fills is completed, this code should be removed.
    // Frames contained in groups must reset this nested_fills stack pushing a new empty vector.
    pub nested_fills: Vec<Vec<Fill>>,
    pub nested_blurs: Vec<Option<Blur>>, // FIXME: why is this an option?
    pub nested_shadows: Vec<Vec<Shadow>>,
    /// Cumulative [`Shape::masked_group_filter_reach`] of the masked groups
    /// being walked: their children cast into tiles they don't touch.
    masked_group_reach: Vec<f32>,
    pub show_grid: Option<Uuid>,
    pub focus_mode: FocusMode,
    /// Viewer-only whitelist for fixed-scroll layer passes.
    pub include_filter: Option<HashSet<Uuid>>,
    /// Frame id passed as `base_object` for viewer renders; always traversed.
    pub viewer_render_root: Option<Uuid>,
    /// While a frame of an animation the view mode plays renders (see
    /// `State::render_sync_shape_again`): a frame that changed most of the
    /// board renders in one pass (see `should_render_viewport_pass`).
    pub viewer_animation_frame: bool,
    pub touched_ids: HashSet<Uuid>,
    /// Pre-edit extrects for old∪new tile eviction (captured on first touch).
    touched_prev_extrects: HashMap<Uuid, Rect>,
    /// Temporary flag used for off-screen passes (drop-shadow masks, filter surfaces, etc.)
    /// where we must render shapes without inheriting ancestor layer blurs. Toggle it through
    /// `with_nested_blurs_suppressed` to ensure it's always restored.
    pub ignore_nested_blurs: bool,
    /// Preview render mode - when true, uses simplified rendering for progressive loading
    pub preview_mode: bool,
    pub export_context: Option<(Rect, f32)>,
    /// Cleared at the beginning of a render pass; set to true after we clear Cache the first
    /// time we are about to blit a tile into Cache for this pass.
    pub cache_cleared_this_render: bool,
    /// True if the current tile had shapes assigned to it when we
    /// started rendering it. Lets us distinguish a genuinely empty
    /// tile (skip composite, just clear) from a tile whose walker
    /// finished its work in a previous PAF and is now being resumed
    /// (must composite to present the work). Reset when current_tile
    /// changes.
    pub current_tile_had_shapes: bool,
    /// During interactive transforms we keep `Target` between rAFs. Seed the
    /// interactive backdrop exactly once per gesture (first rAF) so we don't
    /// repeatedly overwrite tiles that have already been updated.
    pub interactive_target_seeded: bool,
    /// When true, the next `start_render_loop` keeps the last presented `Target`
    /// pixels instead of clearing the canvas. Set after incremental shape updates
    /// (e.g. adding a rect) so the workspace stays visible while only affected
    /// tiles are re-rendered asynchronously.
    pub preserve_target_during_render: bool,
    /// Set when an interactive transform ends (`set_modifiers_end`): the next
    /// `start_render_loop`, which keeps its last frame on screen, still
    /// renders frame by frame (see `render_yields`).
    pub settling_transform: bool,
    /// The bands of a settle pass left for the next frames (see
    /// `render_settle_bands`).
    settle_bands: Option<SettleBands>,
    /// GPU crops from `Backbuffer` or tile atlas keyed by shape id. Filled on full-frame completion; during
    /// drag, entries for the moved top-level selection are ensured here
    pub backbuffer_crop_cache: HashMap<Uuid, InteractiveDragCrop>,
    /// Extrect of each moved shape at the previous interactive frame; reset per gesture.
    pub moving_extrects: HashMap<Uuid, Rect>,
    /// Whether we've already forced a GPU flush+submit before a tile-atlas
    /// snapshot this render. The first snapshot of a pass can otherwise capture
    /// a tile before its text glyph uploads complete (blank first/center tile).
    /// One explicit flush warms the submit path for the rest of the pass.
    pub tile_atlas_flushed: bool,
    /// Filter-surface snapshots for drop shadows, reused across tiles.
    drop_shadow_filter_cache: shadows::DropShadowFilterCache,
    /// The drop shadows of shapes that only move, reused across renders.
    moving_shadow_cache: shadows::MovingShadowCache,
    /// The tilts the shapes are drawn through this pass (see
    /// `tilt_projection`).
    tilt_projections: HashMap<Uuid, Option<Matrix>>,
    /// The distance of the viewer the units of the texts that turn in 3D
    /// are seen from this pass (see `Shape::unit_distance`), found with
    /// their tilts.
    unit_distances: HashMap<Uuid, Option<f32>>,
    /// Whether what a group holds leaves its plane, this pass (see
    /// `holds_three_d`).
    holds_three_d: HashMap<Uuid, bool>,
    /// How the light and the depth cues of their boards show the shapes this
    /// pass (see `Shape::scene_effects`), found with their tilts.
    scene: scene::SceneCache,
    /// The shape a render of one shape renders: the tilts of the layers it is
    /// in are left out.
    tilt_stop: Option<Uuid>,
    /// The flat layers of 3D spaces kept as images while modifiers play (see
    /// `draw_plane`).
    pub planes: planes::PlaneCache,
    /// The layer a render of one into an image renders flat: its tilts and
    /// those of the layers it is in left out, and no light (see
    /// `render_plane_image`).
    flat_plane: Option<Uuid>,
    /// Visible tiles were already presented this pass; interest-ring fill may
    /// still be running. Final Full should not re-present.
    pub viewport_presented: bool,
}

#[derive(Clone)]
pub struct InteractiveDragCrop {
    pub src_doc_bounds: Rect,
    pub src_selrect: Rect,
    /// Viewbox origin (doc-space) at capture time.
    pub capture_vb_left: f32,
    pub capture_vb_top: f32,
    /// Render scale at capture time: the crop is in pixels of that zoom.
    pub capture_scale: f32,
    /// Backbuffer pixel origin used for `snapshot_rect` (so we can do 1:1 blits).
    pub capture_src_left: i32,
    pub capture_src_top: i32,
    pub image: skia::Image,
}

/// Chooses a window inside the full workspace-pixel crop `[0, out_w) × [0, out_h)` with each side
/// at most `max_side_px` (**without scaling**): centered on the projection of
/// `viewport_doc ∩ src_doc_bounds`, or on the full crop if that intersection is empty.
/// `max_side_px` should match [`GpuState::max_texture_size`] (same budget as the atlas).
#[allow(clippy::too_many_arguments)]
fn drag_crop_snapshot_window_px(
    max_side_px: i32,
    out_w: i32,
    out_h: i32,
    viewport_doc: Rect,
    vb_left: f32,
    vb_top: f32,
    scale: f32,
    src_left_px: i32,
    src_top_px: i32,
    src_doc_bounds: Rect,
) -> (i32, i32, i32, i32) {
    let cap = max_side_px.max(1);
    if out_w <= cap && out_h <= cap {
        return (0, 0, out_w, out_h);
    }
    let win_w = out_w.min(cap);
    let win_h = out_h.min(cap);

    let mut vis = viewport_doc;
    let has_vis = vis.intersect(src_doc_bounds);
    let (cx, cy) = if !has_vis || vis.is_empty() {
        (out_w as f32 * 0.5, out_h as f32 * 0.5)
    } else {
        let lx0 = (vis.left - vb_left) * scale - src_left_px as f32;
        let ly0 = (vis.top - vb_top) * scale - src_top_px as f32;
        let lx1 = (vis.right - vb_left) * scale - src_left_px as f32;
        let ly1 = (vis.bottom - vb_top) * scale - src_top_px as f32;
        ((lx0 + lx1) * 0.5, (ly0 + ly1) * 0.5)
    };

    let mut ox = (cx - win_w as f32 * 0.5).round() as i32;
    let mut oy = (cy - win_h as f32 * 0.5).round() as i32;
    ox = ox.clamp(0, out_w - win_w);
    oy = oy.clamp(0, out_h - win_h);
    (ox, oy, win_w, win_h)
}

/// Whether a crop captured at render scale `captured` can be drawn at `scale`
/// pixel for pixel.
fn same_scale(captured: f32, scale: f32) -> bool {
    (captured - scale).abs() <= f32::EPSILON * scale.abs().max(1.0)
}

impl RenderState {
    /// Decide whether a top-level node can be served from `backbuffer_crop_cache` during an
    /// interactive transform (drag/resize/rotate).
    ///
    /// We only reuse cached pixels when it is safe and visually correct:
    /// - **Same zoom**: a crop is in pixels of the zoom it was captured at.
    /// - **Top-level only**: cache entries are built for direct children of the root.
    /// - **Moved node**: only allow cache reuse for *pure translations* (no scale/rotate/skew),
    ///   because other transforms would require resampling and can diverge from the live render.
    /// - **Other cached nodes**: if the moving bounds overlap this cached crop, invalidate it so
    ///   we don't show stale content while something moves over/inside it.
    fn should_use_cached_top_level_during_interactive(
        &mut self,
        node_id: Uuid,
        tree: ShapesPoolRef,
        moved_ids: &[Uuid],
        moved_bounds: Option<Rect>,
    ) -> bool {
        let Some(crop) = self.backbuffer_crop_cache.get(&node_id) else {
            return false;
        };
        // The crop is in pixels of the zoom it was captured at. Crops are only
        // captured on full-quality frames, so a zoom during a fast interactive
        // transform (e.g. a pinch while an animation plays) leaves them at the
        // old zoom: drawn now, the shape would show at another size and place.
        if !same_scale(crop.capture_scale, self.get_scale()) {
            return false;
        }
        let Some(raw) = tree.get_raw(&node_id) else {
            return false;
        };
        if raw.parent_id != Some(Uuid::nil()) {
            return false;
        }

        // If this top-level shape itself is being moved, always allow using its cached pixels.
        // BUT only for pure translations. For non-translation transforms (scale/rotate/skew),
        // cached pixels won't match the live result (and may require resampling), so render live.
        if moved_ids.contains(&node_id) {
            let Some(m) = tree.get_modifier(&node_id) else {
                return false;
            };
            // Only allow using the cached pixels for pure translations.
            // For non-translation transforms (scale/rotate/skew), cached pixels won't match.
            // If the transform is the identity means a reflow, we need to redraw as well.
            if math::identitish(m) || !math::is_move_only_matrix(m) {
                return false;
            }

            if !self.backbuffer_crop_cache.contains_key(&node_id) {
                return false;
            }

            // Additionally require this node to be safe to serve from a rectangular backbuffer
            // crop while moving; otherwise it must be rendered live (e.g. text, overflow frames).
            return tree
                .get(&node_id)
                .is_some_and(|s| s.is_safe_for_drag_crop_cache(tree));
        }

        match moved_bounds {
            // Something is actually moving/resizing. If the moving content overlaps this
            // cached crop, do not use the cached pixels for this frame. We intentionally
            // keep the cache entry: overlap is typically transient during drag, and once
            // the moving content leaves the area the crop becomes valid again (stationary
            // shape unchanged).
            Some(moved) => {
                let intersects = self
                    .backbuffer_crop_cache
                    .get(&node_id)
                    .is_some_and(|crop| moved.intersects(crop.src_doc_bounds));
                !intersects
            }

            // Interactive-transform mode is active but nothing is moving (no modifiers):
            // e.g. editing a text shape inside this board reflows its content without
            // changing geometry. The cached crop was captured before the edit, so blitting
            // it would paint stale pixels over the freshly rendered tiles. Render live.
            None => false,
        }
    }

    pub fn try_new(width: i32, height: i32) -> Result<RenderState> {
        // This needs to be done once per WebGL context.
        let sampling_options = get_resources().sampling_options;
        let max_dim = get_gpu_state().max_surface_size();
        let width = width.clamp(1, max_dim);
        let height = height.clamp(1, max_dim);

        let surfaces = Surfaces::try_new(
            (width, height),
            sampling_options,
            tiles::get_tile_dimensions(),
        )?;

        Self::assemble(width, height, surfaces)
    }

    fn assemble(width: i32, height: i32, surfaces: Surfaces) -> Result<RenderState> {
        let viewbox = Viewbox::new(width as f32, height as f32);
        let tiles = tiles::TileHashMap::new();
        let options = RenderOptions::default();

        Ok(Self {
            options,
            stats: RenderStats::new(),
            surfaces,
            viewbox,
            cached_viewbox: Viewbox::new(0., 0.),
            background_color: skia::Color::TRANSPARENT,
            pending_nodes: vec![],
            current_tile: None,
            render_area: Rect::new_empty(),
            render_area_with_margins: Rect::new_empty(),
            tiles,
            tile_viewbox: tiles::TileViewbox::new_with_interest(
                &viewbox,
                options.dpr_viewport_interest_area_threshold,
            ),
            pending_tiles: PendingTiles::new(),
            nested_fills: vec![],
            nested_blurs: vec![],
            nested_shadows: vec![],
            masked_group_reach: vec![],
            show_grid: None,
            focus_mode: FocusMode::new(),
            include_filter: None,
            viewer_render_root: None,
            viewer_animation_frame: false,
            touched_ids: HashSet::default(),
            touched_prev_extrects: HashMap::default(),
            ignore_nested_blurs: false,
            preview_mode: false,
            export_context: None,
            cache_cleared_this_render: false,
            current_tile_had_shapes: false,
            interactive_target_seeded: false,
            preserve_target_during_render: false,
            settling_transform: false,
            settle_bands: None,
            backbuffer_crop_cache: HashMap::default(),
            moving_extrects: HashMap::default(),
            tile_atlas_flushed: false,
            drop_shadow_filter_cache: shadows::DropShadowFilterCache::new(),
            moving_shadow_cache: shadows::MovingShadowCache::new(),
            tilt_projections: HashMap::default(),
            unit_distances: HashMap::default(),
            holds_three_d: HashMap::default(),
            scene: scene::SceneCache::default(),
            tilt_stop: None,
            planes: planes::PlaneCache::default(),
            flat_plane: None,
            viewport_presented: false,
        })
    }

    /// The homography of the page `shape` is drawn through for its own tilt
    /// and those of the groups and boards it is in (see `math::tilt`), worked
    /// out once a pass; `None` when nothing tilts it. A render of one shape
    /// (`tilt_stop`) leaves out the tilts of the layers it is in, the 3D
    /// space groups too.
    pub fn tilt_projection(&mut self, shape: &Shape, tree: ShapesPoolRef) -> Option<Matrix> {
        // the units of a text turn in 3D without any layer tilting
        if shape.text_units.is_some() && !self.unit_distances.contains_key(&shape.id) {
            self.unit_distances
                .insert(shape.id, shape.unit_distance(tree));
        }
        if !tree.has_tilts() {
            return None;
        }
        if let Some(projection) = self.tilt_projections.get(&shape.id) {
            return *projection;
        }
        // rendered flat into an image, which draws through its tilts
        if self.flat_plane == Some(shape.id) {
            self.tilt_projections.insert(shape.id, None);
            return None;
        }
        let parent = if self.tilt_stop == Some(shape.id) {
            None
        } else {
            shape
                .parent_id
                .filter(|id| !id.is_nil())
                .and_then(|id| tree.get(&id))
                .and_then(|parent| self.tilt_projection(parent, tree))
        };
        let own = if self.tilt_stop == Some(shape.id) {
            shape.model44().map(|m| {
                let (distance, vp) = shape.perspective_of(tree);
                tilt::seen(&m, distance, vp)
            })
        } else {
            shape.tilt_matrix(tree)
        };
        let projection = match (parent, own) {
            (Some(parent), Some(own)) => Some(Matrix::concat(&parent, &own)),
            (parent, own) => parent.or(own),
        };
        self.tilt_projections.insert(shape.id, projection);
        projection
    }

    /// `shape` as the light and the depth cues of its board show it (see
    /// `scene::SceneCache::scened`): one copy a pass; itself when nothing in
    /// its board leaves the plane.
    fn with_scene<'a>(&mut self, shape: &'a Shape, tree: ShapesPoolRef) -> scene::Scened<'a> {
        // an image of a flat layer takes its light when it draws
        if self.flat_plane.is_some() {
            return scene::Scened::Plain(shape);
        }
        self.scene.scened(shape, tree)
    }

    /// The tilt the walker found for the shape `id` this pass (see
    /// `tilt_projection`).
    fn cached_tilt_projection(&self, id: &Uuid) -> Option<Matrix> {
        self.tilt_projections.get(id).copied().flatten()
    }

    /// Clip the surfaces `surface_ids` to what shows of `shape` when its
    /// tilt brings it to the viewer (see `view_clip_path`), the matrix of
    /// their canvases as it was.
    fn apply_view_clip(&mut self, shape: &Shape, surface_ids: u32) {
        let Some(projection) = self.cached_tilt_projection(&shape.id) else {
            return;
        };
        let Some(path) = view_clip_path(shape, &projection) else {
            return;
        };
        let Some(inverse) = projection.invert() else {
            return;
        };
        self.surfaces.apply_mut(surface_ids, |s| {
            let canvas = s.canvas();
            canvas.concat(&projection);
            canvas.clip_path(&path, skia::ClipOp::Intersect, true);
            canvas.concat(&inverse);
        });
    }

    /// `clip_bounds` with what of the layer `id` of a 3D space its `cuts`
    /// keep (see `sort_z_index_cut`): each a half of the plane it draws in,
    /// through its tilts, the walk at `scale` (the clip outsets its rects
    /// by `CLIP_OUTSET_PX`: the two parts of a layer meet without a seam).
    fn with_cuts(
        &mut self,
        tree: ShapesPoolRef,
        id: &Uuid,
        cuts: &[tilt::Cut],
        clip_bounds: Option<ClipStack>,
        scale: f32,
    ) -> Option<ClipStack> {
        if cuts.is_empty() {
            return clip_bounds;
        }
        let Some(shape) = tree.get(id) else {
            return clip_bounds;
        };
        let projection = self.tilt_projection(shape, tree);
        let r = shape.selrect;
        // as far as what it draws reaches, its shadows and blur too
        let extent = 4.0 * r.width().max(r.height()) + 4000.0;
        let mut stack = clip_bounds.unwrap_or_default();
        for cut in cuts {
            let (bounds, local) = cut.half_plane(extent, CLIP_OUTSET_PX / scale);
            let transform = match projection {
                Some(projection) => Matrix::concat(&projection, &local),
                None => local,
            };
            stack.push((bounds, None, transform));
        }
        Some(stack)
    }

    /// The matrix `shape` is drawn through: its transform around its middle,
    /// then its tilts.
    fn shape_draw_matrix(&self, shape: &Shape) -> Matrix {
        let matrix = shape.centered_transform();
        match self.cached_tilt_projection(&shape.id) {
            Some(projection) => Matrix::concat(&projection, &matrix),
            None => matrix,
        }
    }

    /// `bounds` of `shape`, in the plane of the layers it is in, as they
    /// show through the tilts of those layers; `None` where they reach the
    /// viewer.
    fn tilted_bounds(&self, shape: &Shape, bounds: Rect) -> Option<Rect> {
        match shape
            .parent_id
            .and_then(|id| self.cached_tilt_projection(&id))
        {
            Some(projection) => tilt::project_rect(&projection, &bounds),
            None => Some(bounds),
        }
    }

    /// Combines every visible layer blur currently active (ancestors + shape)
    /// into a single equivalent blur. Layer blur radii compound by adding their
    /// variances (σ² = radius²), so we:
    ///   1. Convert each blur radius into variance via `blur_variance`.
    ///   2. Sum all variances.
    ///   3. Convert the total variance back to a radius with `blur_from_variance`.
    ///
    /// This keeps blur math consistent everywhere we need to merge blur sources.
    fn combined_layer_blur(&self, shape_blur: Option<Blur>) -> Option<Blur> {
        let mut total = 0.;

        for nested_blur in self.nested_blurs.iter().flatten() {
            total += Self::blur_variance(Some(*nested_blur));
        }

        total += Self::blur_variance(shape_blur);

        Self::blur_from_variance(total)
    }

    /// Returns the variance (radius²) for a visible layer blur, or zero if the
    /// blur is hidden/absent. Working in variance space lets us add multiple
    /// blur radii correctly.
    fn blur_variance(blur: Option<Blur>) -> f32 {
        match blur {
            Some(blur) if !blur.hidden && blur.blur_type == BlurType::LayerBlur => {
                blur.value.powi(2)
            }
            _ => 0.,
        }
    }

    /// Builds a blur from an accumulated variance value. If no variance was
    /// contributed, we return `None`; otherwise the equivalent single radius is
    /// `sqrt(total)`.
    fn blur_from_variance(total: f32) -> Option<Blur> {
        (total > 0.).then(|| Blur::new(BlurType::LayerBlur, false, total.sqrt()))
    }

    /// Convenience helper to merge two optional layer blurs using the same
    /// variance math as `combined_layer_blur`.
    fn combine_blur_values(base: Option<Blur>, extra: Option<Blur>) -> Option<Blur> {
        let total = Self::blur_variance(base) + Self::blur_variance(extra);
        Self::blur_from_variance(total)
    }

    fn frame_clip_layer_blur(shape: &Shape) -> Option<Blur> {
        shape.frame_clip_layer_blur()
    }

    /// Fill ∪ stroke-outset silhouette for background blur (GPU, vector, SVG).
    /// Dash/dot strokes are treated as solid so gaps still get a blurred backdrop.
    pub(crate) fn background_blur_clip_path(shape: &Shape, stroke_outset: f32) -> skia::Path {
        let base = match &shape.shape_type {
            Type::Rect(data) if data.corners.is_some() => {
                let rrect = RRect::new_rect_radii(shape.selrect, data.corners.as_ref().unwrap());
                skia::Path::rrect(rrect, None)
            }
            Type::Frame(data) if data.corners.is_some() => {
                let rrect = RRect::new_rect_radii(shape.selrect, data.corners.as_ref().unwrap());
                skia::Path::rrect(rrect, None)
            }
            Type::Rect(_) | Type::Frame(_) => skia::Path::rect(shape.selrect, None),
            Type::Circle => skia::Path::oval(shape.selrect, None),
            _ => shape
                .get_skia_path()
                .unwrap_or_else(|| skia::Path::rect(shape.selrect, None)),
        };

        Self::union_stroke_outset(base, stroke_outset)
    }

    /// Unions a centered stroke of width `2 * stroke_outset` into `base`.
    /// The inward half disappears in the union, leaving `stroke_outset` beyond
    /// the fill outline.
    pub(crate) fn union_stroke_outset(base: skia::Path, stroke_outset: f32) -> skia::Path {
        if stroke_outset <= 0.0 {
            return base;
        }
        let mut paint = skia::Paint::default();
        paint.set_style(skia::PaintStyle::Stroke);
        paint.set_stroke_width(stroke_outset * 2.0);

        let mut outline = skia::PathBuilder::new();
        if skia::path_utils::fill_path_with_paint(&base, &paint, &mut outline, None, None) {
            let outline = outline.detach();
            if let Some(united) = base.op(&outline, skia::PathOp::Union) {
                return united;
            }
        }
        base
    }

    /// Renders background blur effect directly to the given target surface.
    /// Must be called BEFORE any save_layer for the shape's own opacity/blend,
    /// so that the backdrop blur is independent of the shape's visual properties.
    fn render_background_blur(
        &mut self,
        shape: &Shape,
        clip_bounds: Option<&ClipStack>,
        target_surface: SurfaceId,
    ) {
        if self.options.is_fast_mode() {
            return;
        }
        if matches!(shape.shape_type, Type::SVGRaw(_)) {
            return;
        }
        let blur = match shape.visible_background_blur() {
            Some(blur) => blur,
            None => return,
        };

        let scale = self.get_scale();
        let scaled_sigma = radius_to_sigma(blur.value * scale);
        // Cap sigma so the blur kernel (≈3σ) stays within the tile margin.
        // This prevents visible seams at tile boundaries when zoomed in.
        // During export there's no tiling, so skip the cap.
        let sigma = if self.export_context.is_some() {
            scaled_sigma
        } else {
            let margin = self.surfaces.margins().width as f32;
            let max_sigma = margin / 3.0;
            scaled_sigma.min(max_sigma)
        };

        let blur_filter =
            match skia::image_filters::blur((sigma, sigma), skia::TileMode::Clamp, None, None) {
                Some(filter) => filter,
                None => return,
            };

        let translation = self
            .surfaces
            .get_render_context_translation(self.render_area, scale);

        let matrix = self.shape_draw_matrix(shape);

        self.surfaces.canvas(target_surface).save();

        if let Some(clips) = clip_bounds {
            let antialias = shape.should_use_antialias(scale, self.options.antialias_threshold);
            self.clip_target_surface_to_stack(clips, target_surface, scale, antialias);
        }

        // the mask of a text, its units turned as they are drawn
        let unit_shape = with_unit_distance(&self.unit_distances, shape);
        let canvas = self.surfaces.canvas(target_surface);

        // Current/Export have no render context transform (identity canvas).
        // Apply scale + translate + shape transform so the clip maps
        // from shape-local coords to device pixels correctly.
        canvas.scale((scale, scale));
        canvas.translate(translation);
        canvas.concat(&matrix);

        if matches!(shape.shape_type, Type::Text(_)) {
            // Outset the clip by the max outward stroke reach so the mask
            // (which includes stroke coverage) isn't cut off at the shape rect.
            let mut clip_rect = shape.selrect;
            let stroke_outset = Stroke::max_bounds_width(shape.visible_strokes(), false);
            if stroke_outset > 0.0 {
                clip_rect.outset((stroke_outset, stroke_outset));
            }
            canvas.clip_rect(clip_rect, skia::ClipOp::Intersect, true);
            // Blur in device space
            canvas.reset_matrix();

            // Save the layer rect to the shape's selection rect
            // so the blur is only applied inside the glyphs.
            let layer_rec = skia::canvas::SaveLayerRec::default()
                .backdrop(&blur_filter)
                .backdrop_tile_mode(skia::TileMode::Clamp);

            canvas.save_layer(&layer_rec);

            // Reset
            canvas.scale((scale, scale));
            canvas.translate(translation);
            canvas.concat(&matrix);

            // Keep the blurred backdrop only where the glyphs are
            let mut mask_paint = skia::Paint::default();
            mask_paint.set_blend_mode(skia::BlendMode::DstIn);
            let mask_layer_rec = skia::canvas::SaveLayerRec::default().paint(&mask_paint);
            canvas.save_layer(&mask_layer_rec);

            text::paint_text_mask(canvas, &unit_shape);

            // Restore the mask layer, then the blur layer,
            // then the shape transform
            canvas.restore();
            canvas.restore();
            canvas.restore();
            return;
        }

        // Clip to shape's path based on shape type. When the shape has
        // strokes that extend beyond the fill geometry (center/outer), the
        // clip is expanded with the stroke coverage so the backdrop is also
        // blurred under the stroke (visible when the stroke is translucent).
        let stroke_outset = Stroke::max_bounds_width(shape.visible_strokes(), shape.is_open());
        if stroke_outset > 0.0 {
            let clip_path = Self::background_blur_clip_path(shape, stroke_outset);
            canvas.clip_path(&clip_path, skia::ClipOp::Intersect, true);
        } else {
            match &shape.shape_type {
                Type::Rect(data) if data.corners.is_some() => {
                    let rrect =
                        RRect::new_rect_radii(shape.selrect, data.corners.as_ref().unwrap());
                    canvas.clip_rrect(rrect, skia::ClipOp::Intersect, true);
                }
                Type::Frame(data) if data.corners.is_some() => {
                    let rrect =
                        RRect::new_rect_radii(shape.selrect, data.corners.as_ref().unwrap());
                    canvas.clip_rrect(rrect, skia::ClipOp::Intersect, true);
                }
                Type::Rect(_) | Type::Frame(_) => {
                    canvas.clip_rect(shape.selrect, skia::ClipOp::Intersect, true);
                }
                Type::Circle => {
                    let mut pb = skia::PathBuilder::new();
                    pb.add_oval(shape.selrect, None, None);
                    canvas.clip_path(&pb.detach(), skia::ClipOp::Intersect, true);
                }
                _ => {
                    if let Some(path) = shape.get_skia_path() {
                        canvas.clip_path(&path, skia::ClipOp::Intersect, true);
                    } else {
                        canvas.clip_rect(shape.selrect, skia::ClipOp::Intersect, true);
                    }
                }
            }
        }

        // Reset matrix so the blur is applied in device space (sigma is already
        // scaled by the zoom). Clips survive reset_matrix (stored in device coords).
        canvas.reset_matrix();

        // Apply the blur as a backdrop filter on a save_layer. A backdrop filter
        // samples the *current device* contents (respecting the active clip),
        // which includes whatever has been drawn so far — including any in-flight
        // ancestor save_layer, such as a parent frame with opacity < 100% or a
        // non-default blend mode. This way the background blur reflects the actual
        // pixels behind the shape regardless of the layer stack. Src blend makes
        // the layer replace the clipped region with the blurred backdrop instead
        // of compositing over it (which would double-render the backdrop).
        let mut paint = skia::Paint::default();
        paint.set_blend_mode(skia::BlendMode::Src);
        let layer_rec = skia::canvas::SaveLayerRec::default()
            .backdrop(&blur_filter)
            .backdrop_tile_mode(skia::TileMode::Clamp)
            .paint(&paint);
        canvas.save_layer(&layer_rec);

        // Two restores are required, balancing two separate pushes:
        // 1. this restore pops the save_layer above; it is the step that composites
        //    the blurred-backdrop layer back onto the canvas (with the Src paint),
        //    so it is what actually produces the blurred output.
        // 2. the final restore pops the canvas.save() above, removing the shape clip
        //    and the scale/translate/transform so they don't leak into later drawing.
        canvas.restore();
        canvas.restore();
    }

    /// Runs `f` with `ignore_nested_blurs` temporarily forced to `true`.
    /// Certain off-screen passes (e.g. shadow masks) must render shapes without
    /// inheriting ancestor blur. This helper guarantees the flag is restored.
    fn with_nested_blurs_suppressed<F, R>(&mut self, f: F) -> Result<R>
    where
        F: FnOnce(&mut RenderState) -> Result<R>,
    {
        let previous = self.ignore_nested_blurs;
        self.ignore_nested_blurs = true;
        let result = f(self)?;
        self.ignore_nested_blurs = previous;
        Ok(result)
    }

    pub fn set_debug_flags(&mut self, debug: u32) -> Result<()> {
        self.options.flags = debug;
        self.surfaces
            .set_debug_visible(self.options.is_debug_visible())
    }

    pub fn set_dpr(&mut self, dpr: f32) -> Result<()> {
        // Only when this function returns true (it means the value
        // was properly changed) the rest of the functions is called.
        // Surface/viewbox pixel size is updated by `resize` after the
        // canvas backing store is set, so we do not resize here with a
        // stale CSS size (that desyncs Skia vs the GL framebuffer).
        if self.options.set_dpr(dpr) {
            self.viewbox.set_dpr(dpr);
            self.tile_viewbox
                .set_interest(self.options.dpr_viewport_interest_area_threshold);
            get_resources().fonts.set_scale_debug_font(dpr);
            self.surfaces.set_dpr(dpr);
        }
        Ok(())
    }

    pub fn ensure_tile_atlas_layout(&mut self) {
        self.surfaces
            .ensure_tile_atlas_layout(self.tile_viewbox.interest_rect.len().max(1) as usize);
    }

    pub fn set_background_color(&mut self, color: skia::Color) {
        if self.background_color == color {
            return;
        }
        self.background_color = color;
        // Tiles bake the background in; old atlas pixels would show on pan/zoom.
        self.surfaces.atlas.clear();
    }

    pub fn set_preview_mode(&mut self, enabled: bool) {
        self.preview_mode = enabled;
    }

    pub fn resize(&mut self, width: i32, height: i32) -> Result<()> {
        let gpu_state = get_gpu_state();
        let max_dim = gpu_state.max_surface_size();
        let css_w = (width as f32).max(1.0);
        let css_h = (height as f32).max(1.0);
        let dpr = view::clamp_dpr_for_surface(css_w, css_h, self.options.dpr, max_dim);
        let mut dpr_width = ((css_w * dpr).floor() as i32).clamp(1, max_dim);
        let mut dpr_height = ((css_h * dpr).floor() as i32).clamp(1, max_dim);
        // Prefer the real GL drawing buffer: wrap_backend_render_target
        // binds the default framebuffer, whose origin is bottom-left.
        if let Some((fb_w, fb_h)) = gpu_state.drawing_buffer_size() {
            dpr_width = fb_w.clamp(1, max_dim);
            dpr_height = fb_h.clamp(1, max_dim);
        }
        let effective_dpr = (dpr_width as f32 / css_w).min(dpr_height as f32 / css_h);
        if (effective_dpr - self.options.dpr).abs() > f32::EPSILON {
            self.set_dpr(effective_dpr)?;
        }
        self.surfaces.resize(dpr_width, dpr_height)?;
        self.viewbox.set_wh(css_w, css_h);
        self.tile_viewbox.update(&self.viewbox);
        self.ensure_tile_atlas_layout();

        Ok(())
    }

    pub fn flush_and_submit(&mut self) {
        self.surfaces.flush_and_submit(SurfaceId::Target);
    }

    /// Copy the clean (no UI overlay) Backbuffer to Target, draw UI/debug overlays
    /// on top of Target, then present. Backbuffer is left clean so it can be reused
    /// as-is across interactive-transform frames without stale overlay pixels.
    pub fn present_frame(&mut self, tree: ShapesPoolRef) {
        self.compose_frame(tree);
        self.surfaces.flush_and_submit(SurfaceId::Target);
    }

    /// Compose the frame on Target — the already-rendered Backbuffer plus the
    /// UI/debug overlays — *without* submitting it, so a caller can draw extra
    /// overlays into the same frame and present them atomically.
    ///
    /// Unlike `render_from_cache`, this reuses the Backbuffer as-is instead of
    /// rebuilding it from the document atlas, so the result is pixel-identical
    /// to the last full render at any zoom level.
    pub fn compose_frame(&mut self, tree: ShapesPoolRef) {
        // Viewer masked passes render a partial scene onto a transparent backbuffer.
        // SrcOver would keep pass-1 pixels wherever the backbuffer stays transparent.
        if self.viewer_masked_pass() {
            self.surfaces.clear_target(skia::Color::TRANSPARENT);
            self.surfaces.copy_backbuffer_to_target_replace();
        } else {
            self.surfaces
                .copy_backbuffer_to_target(self.background_color);
        }

        if self.options.is_debug_visible() {
            debug::render(self);
        }
        if !self.preview_mode {
            self.render_text_editor_overlay(tree);
            ui::render(self, tree);
        }
        debug::render_wasm_label(self);
    }

    /// Drawn on Target before the UI overlays (`ui::render`), so rulers and guides
    /// stay above the selection band
    fn render_text_editor_overlay(&mut self, tree: ShapesPoolRef) {
        let editor_state = get_text_editor_state();
        let Some(shape_id) = editor_state.active_shape_id else {
            return;
        };
        let Some(shape) = tree.get(&shape_id) else {
            return;
        };

        let viewbox = self.viewbox;
        let options = self.options;
        text_editor::render_overlay(
            self.surfaces.canvas(SurfaceId::Target),
            &viewbox,
            &options,
            editor_state,
            shape,
        );
    }

    /// Renders only the canvas background and the UI overlays (rulers/frame), without
    /// rebuilding or drawing any shape tiles. Used to show the viewport frame
    /// immediately before shape tiles are built (e.g., right after a DPR change).
    pub fn render_ui_only(&mut self, tree: ShapesPoolRef) {
        self.surfaces
            .canvas(SurfaceId::Target)
            .clear(self.background_color);
        ui::render(self, tree);
        self.flush_and_submit();
    }

    /// Blurs the Backbuffer into Target and draws the rulers sharp on top, for
    /// capturing an already-blurred page-transition snapshot. `blur_radius` is in
    /// CSS pixels, scaled by DPR to match the device-resolution capture.
    pub fn render_blurred_snapshot(&mut self, tree: ShapesPoolRef, blur_radius: f32) {
        let sigma = (blur_radius * self.options.dpr).max(0.0);
        self.surfaces
            .canvas(SurfaceId::Target)
            .clear(self.background_color);

        let mut paint = skia::Paint::default();
        if let Some(filter) = skia::image_filters::blur((sigma, sigma), None, None, None) {
            paint.set_image_filter(filter);
        }
        self.surfaces
            .draw_into(SurfaceId::Backbuffer, SurfaceId::Target, Some(&paint));
        ui::render(self, tree);
        self.surfaces.flush_and_submit(SurfaceId::Target);
    }

    pub fn reset_canvas(&mut self) {
        self.surfaces.reset(self.background_color);
        self.surfaces.clear_backbuffer(self.background_color);
        self.surfaces.clear_target(self.background_color);
    }

    /// Drop cached tile textures before a one-shot `render_sync_shape` render.
    pub fn prepare_sync_shape_render(&mut self) {
        self.surfaces.clear_tile_atlas();
        self.surfaces.invalidate_tile_cache();

        if self.viewer_masked_pass() {
            self.surfaces.clear_backbuffer(skia::Color::TRANSPARENT);
        }
    }

    /// NOTE:
    /// This is currently not being used, but it's set there for testing purposes on
    /// upcoming tasks
    pub fn render_loading_overlay(&mut self) {
        let canvas = self.surfaces.canvas(SurfaceId::Backbuffer);
        let skia::ISize { width, height } = canvas.base_layer_size();

        canvas.save();

        // Full-screen background rect
        let rect = skia::Rect::from_wh(width as f32, height as f32);
        let mut bg_paint = skia::Paint::default();
        bg_paint.set_color(self.background_color);
        bg_paint.set_style(skia::PaintStyle::Fill);
        canvas.draw_rect(rect, &bg_paint);

        // Centered "Loading…" text
        let mut text_paint = skia::Paint::default();
        text_paint.set_color(skia::Color::GRAY);
        text_paint.set_anti_alias(true);

        let font = get_resources().fonts.debug_font();
        // FIXME
        let text = "Loading…";
        let (text_width, _) = font.measure_str(text, None);
        let metrics = font.metrics();
        let text_height = metrics.1.cap_height;
        let x = (width as f32 - text_width) / 2.0;
        let y = (height as f32 + text_height) / 2.0;
        canvas.draw_str(text, skia::Point::new(x, y), font, &text_paint);

        canvas.restore();
        self.flush_and_submit();
    }

    pub fn apply_render_to_final_canvas(&mut self) -> Result<()> {
        // During interactive transforms we render tiles directly into Target; updating the cache
        // (snapshot -> atlas blit -> tiles.add) can force GPU stalls. Defer cache rebuild until
        // the interaction ends.
        if self.options.is_interactive_transform() {
            let tile_rect = self.get_current_aligned_tile_bounds()?;
            self.surfaces.draw_current_tile_into_backbuffer(
                &tile_rect,
                self.background_color,
                surfaces::DrawOnCache::No,
            );
            return Ok(());
        }

        // Viewer masked passes render a partial scene. Reusing the tile texture cache would
        // SrcOver-blend onto textures from the previous pass and leak pixels into the blob.
        if self.viewer_masked_pass() {
            // Use viewbox-aligned bounds (not grid-snapped) to match interactive-transform
            // compositing and avoid a visible offset vs the DOM canvas.
            let tile_rect = self.get_current_tile_bounds()?;
            self.surfaces.draw_current_tile_into_backbuffer(
                &tile_rect,
                self.background_color,
                surfaces::DrawOnCache::No,
            );
            return Ok(());
        }

        let fast_mode = self.options.is_fast_mode();
        // During pan/zoom (fast mode) tiles are rendered without shadows/blur.
        // Do not write them into the doc/tile atlases: render_from_cache overlays
        // HQ tile textures on the scaled doc-atlas backdrop, and shadowless tiles
        // would leave permanent holes until the post-gesture full render.
        if fast_mode {
            return Ok(());
        }
        // Decide *now* (at the first real cache blit) whether we need to clear Cache.
        // This avoids clearing Cache on renders that don't actually paint tiles (e.g. hover/UI),
        // while still preventing stale pixels from surviving across full-quality renders.
        if !self.cache_cleared_this_render {
            if self.options.is_debug_visible() {
                self.surfaces.clear_cache(self.background_color);
            }
            self.cache_cleared_this_render = true;
        }
        let tile_rect = self.get_current_aligned_tile_bounds()?;

        let current_tile = *self
            .current_tile
            .as_ref()
            .ok_or(Error::CriticalError("Current tile not found".to_string()))?;

        if self.tile_atlas_flushed {
            crate::get_gpu_state().context.flush_and_submit();
        }

        self.surfaces.draw_current_tile_into_tile_atlas(
            &self.tile_viewbox,
            &current_tile,
            &tile_rect,
            !self.options.is_debug_visible(),
            self.render_area,
            self.get_scale(),
            self.viewbox.area,
        );

        Ok(())
    }

    /// This function draws the "surface stack" into the specified "target" surface.
    pub fn draw_shape_surface_stack_into(&mut self, shape: Option<&Shape>, target: SurfaceId) {
        performance::begin_measure!("apply_drawing_to_render_canvas");

        let paint = skia::Paint::default();

        // Only draw surfaces that have content (dirty flag optimization)
        if self.surfaces.is_dirty(SurfaceId::TextDropShadows) {
            self.surfaces
                .draw_into(SurfaceId::TextDropShadows, target, Some(&paint));
        }

        if self.surfaces.is_dirty(SurfaceId::Fills) {
            self.surfaces
                .draw_into(SurfaceId::Fills, target, Some(&paint));
        }

        let mut render_overlay_below_strokes = false;
        if let Some(shape) = shape {
            render_overlay_below_strokes = shape.has_fills();
        }

        if render_overlay_below_strokes && self.surfaces.is_dirty(SurfaceId::InnerShadows) {
            self.surfaces
                .draw_into(SurfaceId::InnerShadows, target, Some(&paint));
        }

        if self.surfaces.is_dirty(SurfaceId::Strokes) {
            self.surfaces
                .draw_into(SurfaceId::Strokes, target, Some(&paint));
        }

        if !render_overlay_below_strokes && self.surfaces.is_dirty(SurfaceId::InnerShadows) {
            self.surfaces
                .draw_into(SurfaceId::InnerShadows, target, Some(&paint));
        }

        // Build mask of dirty surfaces that need clearing
        let mut dirty_surfaces_to_clear = 0u32;
        if self.surfaces.is_dirty(SurfaceId::Strokes) {
            dirty_surfaces_to_clear |= SurfaceId::Strokes as u32;
        }
        if self.surfaces.is_dirty(SurfaceId::Fills) {
            dirty_surfaces_to_clear |= SurfaceId::Fills as u32;
        }
        if self.surfaces.is_dirty(SurfaceId::InnerShadows) {
            dirty_surfaces_to_clear |= SurfaceId::InnerShadows as u32;
        }
        if self.surfaces.is_dirty(SurfaceId::TextDropShadows) {
            dirty_surfaces_to_clear |= SurfaceId::TextDropShadows as u32;
        }

        if dirty_surfaces_to_clear != 0 {
            self.surfaces.apply_mut(dirty_surfaces_to_clear, |s| {
                s.canvas().clear(skia::Color::TRANSPARENT);
            });
            // Clear dirty flags for surfaces we just cleared
            self.surfaces.clear_dirty(dirty_surfaces_to_clear);
        }
    }

    pub fn clear_focus_mode(&mut self) {
        self.focus_mode.clear();
    }

    pub fn set_focus_mode(&mut self, shapes: Vec<Uuid>) {
        self.focus_mode.set_shapes(shapes);
    }

    pub fn clear_include_filter(&mut self) {
        self.include_filter = None;
    }

    pub fn set_include_filter(&mut self, shapes: Vec<Uuid>) {
        self.include_filter = Some(shapes.into_iter().collect());
    }

    fn viewer_masked_pass(&self) -> bool {
        self.include_filter.is_some()
    }

    /// True when the shape or any descendant is whitelisted.
    pub fn shape_visible_in_include_filter(&self, shape_id: &Uuid, tree: ShapesPoolRef) -> bool {
        let Some(ref include) = self.include_filter else {
            return true;
        };
        if include.contains(shape_id) {
            return true;
        }
        let Some(shape) = tree.get(shape_id) else {
            return false;
        };
        shape
            .children_ids_iter(false)
            .any(|child_id| self.shape_visible_in_include_filter(child_id, tree))
    }

    /// When an include whitelist is active, only those ids are painted.
    fn shape_should_paint_for_viewer_layer(&self, shape_id: &Uuid) -> bool {
        match &self.include_filter {
            Some(include) => include.contains(shape_id),
            None => true,
        }
    }

    /// Viewer layer mask: traverse whitelisted subtrees; paint only listed ids.
    pub fn shape_visible_for_viewer_layer(&self, shape_id: &Uuid, tree: ShapesPoolRef) -> bool {
        if self.viewer_render_root.as_ref() == Some(shape_id) {
            return true;
        }
        self.shape_visible_in_include_filter(shape_id, tree)
    }

    fn get_inherited_drop_shadows(&self) -> Option<Vec<skia_safe::Paint>> {
        let scale = self.get_scale();
        let drop_shadows: Vec<&Shadow> = self
            .nested_shadows
            .iter()
            .flat_map(|shadows| shadows.iter())
            .filter(|shadow| {
                !shadow.hidden()
                    && shadow.style() == crate::shapes::ShadowStyle::Drop
                    && shadow.is_perceptible_at_scale(scale)
            })
            .collect();

        if drop_shadows.is_empty() {
            return None;
        }

        Some(
            drop_shadows
                .into_iter()
                .map(|shadow| {
                    let mut paint = skia_safe::Paint::default();
                    let filter = shadow.get_drop_shadow_filter();
                    paint.set_image_filter(filter);
                    paint
                })
                .collect(),
        )
    }

    /// Apply frame clip stack in document space on the given surface bitmask.
    /// Caller must already have those surfaces in doc transform (Fills-style
    /// scale + tile translation, or Current after the same). Hard (non-AA)
    /// clips avoid alpha seams on semi-transparent overflow.
    fn apply_clip_stack_to_surfaces(
        &mut self,
        clips: &ClipStack,
        surface_ids: u32,
        scale: f32,
        debug_fill_surface: Option<SurfaceId>,
    ) {
        for (mut bounds, corners, transform) in clips.iter() {
            self.surfaces.apply_mut(surface_ids, |s| {
                s.canvas().concat(transform);
            });

            // Outset the hard clip to include the edge pixels it would
            // otherwise cut off (see `CLIP_OUTSET_PX`).
            bounds = outset_clip(bounds, scale);

            // Hard clip edge (antialias = false) to avoid alpha seam when clipping
            // semi-transparent content larger than the frame.
            if let Some(cut) = cut_clip_path(&bounds, transform) {
                self.surfaces.apply_mut(surface_ids, |s| {
                    s.canvas().clip_path(&cut, skia::ClipOp::Intersect, false);
                });
            } else if let Some(corners) = corners {
                let rrect = RRect::new_rect_radii(bounds, corners);
                self.surfaces.apply_mut(surface_ids, |s| {
                    s.canvas().clip_rrect(rrect, skia::ClipOp::Intersect, false);
                });
            } else {
                self.surfaces.apply_mut(surface_ids, |s| {
                    s.canvas().clip_rect(bounds, skia::ClipOp::Intersect, false);
                });
            }

            // This renders a red line around clipped
            // shapes (frames).
            if self.options.is_debug_visible() {
                if let Some(fills_surface_id) = debug_fill_surface {
                    let mut paint = skia::Paint::default();
                    paint.set_style(skia::PaintStyle::Stroke);
                    paint.set_color(skia::Color::from_argb(255, 255, 0, 0));
                    paint.set_stroke_width(4.);
                    self.surfaces
                        .canvas(fills_surface_id)
                        .draw_rect(bounds, &paint);
                }
            }

            // Uncomment to debug the render_position_data
            // if let Type::Text(text_content) = &shape.shape_type {
            //     text::render_position_data(self, fills_surface_id, &shape, text_content);
            // }

            self.surfaces.apply_mut(surface_ids, |s| {
                s.canvas()
                    .concat(&transform.invert().unwrap_or(Matrix::default()));
            });
        }
    }

    #[allow(clippy::too_many_arguments)]
    pub fn render_shape(
        &mut self,
        shape: &Shape,
        clip_bounds: Option<ClipStack>,
        fills_surface_id: SurfaceId,
        strokes_surface_id: SurfaceId,
        innershadows_surface_id: SurfaceId,
        text_drop_shadows_surface_id: SurfaceId,
        apply_to_current_surface: bool,
        offset: Option<(f32, f32)>,
        parent_shadows: Option<Vec<skia_safe::Paint>>,
        outset: Option<f32>,
        target_surface: SurfaceId,
        text_layout_cache_rotation_only: bool,
    ) -> Result<()> {
        #[cfg(feature = "stats")]
        self.stats.count(shape.id);

        // how far the units of a text that turn in 3D are seen from: the
        // direct path and the layered one paint with it
        let unit_shape = with_unit_distance(&self.unit_distances, shape);
        let shape: &Shape = &unit_shape;

        let surface_ids = fills_surface_id as u32
            | strokes_surface_id as u32
            | innershadows_surface_id as u32
            | text_drop_shadows_surface_id as u32;

        let fast_mode = self.options.is_fast_mode();
        let skip_drop_shadows = self.should_skip_drop_shadows();
        // Skip anti-aliasing entirely during fast_mode (interactive
        // gestures + pan/zoom). AA edge sampling is per-pixel and adds
        // up across many shapes; reverts to full quality on commit.
        let antialias = !fast_mode
            && shape.should_use_antialias(self.get_scale(), self.options.antialias_threshold);
        let skip_effects = fast_mode;

        let has_nested_fills = self
            .nested_fills
            .last()
            .is_some_and(|fills| !fills.is_empty());
        let has_inherited_blur = !self.ignore_nested_blurs
            && self.nested_blurs.iter().flatten().any(|blur| {
                !blur.hidden && blur.blur_type == BlurType::LayerBlur && blur.value > 0.0
            });

        // Empty non-masked groups paint nothing here (children are separate walker
        // nodes). Skip the layered Fills/Strokes path entirely.
        if matches!(shape.shape_type, Type::Group(g) if !g.masked)
            && shape.fills.is_empty()
            && !shape.has_visible_strokes()
            && shape.shadows.is_empty()
            && shape.blur.is_none()
            && shape.background_blur.is_none()
            && !has_inherited_blur
            && parent_shadows.is_none()
        {
            return Ok(());
        }

        // Only perceptible shadows need the layered Fills/Strokes path. Use the
        // same footprint LOD as when painting drop and inner shadows.
        let scale = self.get_scale();
        let shadows_need_layered = !skip_drop_shadows
            && (shape
                .drop_shadows_visible()
                .any(|s| s.is_perceptible_at_scale_for(scale, shape.is_recursive()))
                || shape
                    .inner_shadows_visible()
                    .any(|s| s.is_perceptible_at_scale_for(scale, shape.is_recursive())));

        // Clip is allowed: we apply the same stack on Current after scale+translate.
        // Opacity < 1 with SrcOver is OK: render_shape_enter already opened a
        // save_layer on Current; painting fills/strokes into that layer matches
        // the layered path without Fills/Strokes blits.
        // Non-SrcOver blend, frame clip blur, and masked groups stay layered.
        // Stroke-only (fills_none) can go direct: empty fills are a no-op and
        // strokes paint into Current. Large files need mid-walk GPU drains so
        // release builds do not backlog a huge ops buffer in one Partial.
        //
        // Plain text (no strokes / effects) also paints into Current: span styles
        // live in Skia Paragraph TextStyles, so multi-style text is fine.
        // Text skips the nested_fills guard because fills are on spans, not
        // shape.fills. Strokes stay layered (masking needs save_layers).
        let is_direct_geometry = matches!(
            shape.shape_type,
            Type::Rect(_) | Type::Circle | Type::Path(_) | Type::Bool(_) | Type::Frame(_)
        ) && !(shape.fills.is_empty() && has_nested_fills);
        let is_direct_text =
            matches!(shape.shape_type, Type::Text(_)) && !shape.has_visible_strokes();
        let can_render_directly = apply_to_current_surface
            && offset.is_none()
            && parent_shadows.is_none()
            && shape.blend_mode().0 == skia::BlendMode::SrcOver
            && !shape.has_frame_clip_layer_blur()
            && !matches!(shape.shape_type, Type::Group(g) if g.masked)
            && shape.blur.is_none()
            && shape.background_blur.is_none()
            && !has_inherited_blur
            && !shadows_need_layered
            && (is_direct_geometry || is_direct_text)
            && target_surface != SurfaceId::Export;

        if can_render_directly {
            let translation = self
                .surfaces
                .get_render_context_translation(self.render_area, scale);

            self.surfaces.apply_mut(target_surface as u32, |s| {
                let canvas = s.canvas();
                canvas.save();
                canvas.scale((scale, scale));
                canvas.translate(translation);
            });

            if let Some(clips) = clip_bounds.as_ref() {
                self.apply_clip_stack_to_surfaces(clips, target_surface as u32, scale, None);
            }
            self.apply_view_clip(shape, target_surface as u32);

            let matrix = self.shape_draw_matrix(shape);
            if !matrix.is_identity() {
                self.surfaces.apply_mut(target_surface as u32, |s| {
                    s.canvas().concat(&matrix);
                });
            }

            if let Type::Text(stored_text_content) = &shape.shape_type {
                self.tile_atlas_flushed = true;

                if !text::try_paint_from_layout_cache(
                    Some(self),
                    None,
                    shape,
                    Some(target_surface),
                    text_layout_cache_rotation_only,
                )? {
                    let rebound_text_content =
                        stored_text_content.paint_content_for_selrect(shape.selrect());
                    let text_content = rebound_text_content.as_ref();
                    let mut paragraph_builders =
                        text_content.paragraph_builder_group_from_text(None);
                    text::render(
                        Some(self),
                        None,
                        shape,
                        &mut paragraph_builders,
                        Some(target_surface),
                        None,
                        None,
                        None,
                        None,
                    )?;
                }
            } else {
                fills::render(self, shape, &shape.fills, antialias, target_surface, None)?;

                // Clipped frames draw strokes in render_shape_exit over children.
                let skip_strokes = matches!(shape.shape_type, Type::Frame(_)) && shape.clip_content;
                if !skip_strokes {
                    // Pass strokes in natural order; stroke merging handles top-most ordering internally.
                    let visible_strokes: Vec<&Stroke> = shape.visible_strokes().collect();
                    strokes::render(
                        self,
                        shape,
                        &visible_strokes,
                        Some(target_surface),
                        antialias,
                        outset,
                    )?;
                }
            }

            self.surfaces.apply_mut(target_surface as u32, |s| {
                s.canvas().restore();
            });

            if self.options.is_debug_visible() {
                let shape_selrect_bounds = self.get_shape_selrect_bounds(shape);
                debug::render_debug_shape(self, Some(shape_selrect_bounds), None);
            }

            return Ok(());
        }

        // Only save canvas state if we have clipping or transforms
        // For simple shapes without clipping, skip expensive save/restore
        let projection = self.cached_tilt_projection(&shape.id);
        let needs_save = shape_draw_needs_save(shape, clip_bounds.is_some(), offset.is_some())
            || projection.is_some();

        if needs_save {
            self.surfaces.apply_mut(surface_ids, |s| {
                s.canvas().save();
            });
        }

        // set clipping
        if let Some(clips) = clip_bounds.as_ref() {
            let scale = self.get_scale();
            self.apply_clip_stack_to_surfaces(clips, surface_ids, scale, Some(fills_surface_id));
        }
        self.apply_view_clip(shape, surface_ids);

        // We don't want to change the value in the global state
        let mut shape: Cow<Shape> = Cow::Borrowed(shape);

        // Background blur is stored separately (shape.background_blur) and is
        // rendered before the save_layer in render_background_blur(), so here
        // shape.blur only ever holds a layer blur.

        // A copy only where the blur changes: most shapes have none
        let blur = drawn_layer_blur(
            shape.blur,
            Self::frame_clip_layer_blur(&shape).is_some(),
            self.ignore_nested_blurs,
            skip_effects,
            |own| self.combined_layer_blur(own),
        );
        if blur != shape.blur {
            shape.to_mut().set_blur(blur);
        }

        // For non-text, non-SVG shapes in the normal rendering path, apply blur
        // via a single save_layer on each render surface
        // Clip correctness is preserved
        let blur_sigma_for_layers: Option<f32> = if !skip_effects
            && apply_to_current_surface
            && fills_surface_id == SurfaceId::Fills
            && !matches!(shape.shape_type, Type::Text(_))
            && !matches!(shape.shape_type, Type::SVGRaw(_))
        {
            if let Some(blur) = shape.blur.filter(|b| !b.hidden) {
                shape.to_mut().set_blur(None);
                Some(blur.sigma())
            } else {
                None
            }
        } else {
            None
        };

        let center = shape.center();
        let mut matrix = shape.transform;
        matrix.post_translate(center);
        matrix.pre_translate(-center);

        // Apply the additional transformation matrix if exists
        if let Some(offset) = offset {
            matrix.pre_translate(offset);
        }

        // Then its tilts (see `tilt_projection`)
        if let Some(projection) = projection {
            matrix.post_concat(&projection);
        }

        match &shape.shape_type {
            Type::SVGRaw(sr) => {
                if let Some(svg_transform) = shape.svg_transform() {
                    matrix.pre_concat(&svg_transform);
                }

                self.surfaces
                    .canvas_and_mark_dirty(fills_surface_id)
                    .concat(&matrix);

                if let Some(svg) = shape.svg.as_ref() {
                    svg.render(self.surfaces.canvas_and_mark_dirty(fills_surface_id));
                } else {
                    let font_manager =
                        skia::FontMgr::from(get_resources().fonts.font_provider().clone());
                    let dom_result = skia::svg::Dom::from_str(&sr.content, font_manager);
                    match dom_result {
                        Ok(dom) => {
                            dom.render(self.surfaces.canvas_and_mark_dirty(fills_surface_id));
                            shape.to_mut().set_svg(dom);
                        }
                        Err(e) => {
                            eprintln!("Error parsing SVG. Error: {}", e);
                        }
                    }
                }
            }

            Type::Text(stored_text_content) => {
                self.tile_atlas_flushed = true;

                self.surfaces.apply_mut(surface_ids, |s| {
                    s.canvas().concat(&matrix);
                });

                // Plain fill (no strokes / parent shadows): reuse cached layout
                // paragraphs when valid. Skip builder rebuild + Skia layout.
                let can_use_layout_cache = !shape.has_visible_strokes()
                    && parent_shadows.is_none()
                    && (skip_effects
                        || (shape.blur.is_none()
                            && !shape
                                .drop_shadows_visible()
                                .any(|s| s.is_perceptible_at_scale(self.get_scale()))
                            && shape.inner_shadow_paints().is_empty()));
                if !(can_use_layout_cache
                    && text::try_paint_from_layout_cache(
                        Some(self),
                        None,
                        &shape,
                        Some(fills_surface_id),
                        text_layout_cache_rotation_only,
                    )?)
                {
                    let rebound_text_content =
                        stored_text_content.paint_content_for_selrect(shape.selrect());
                    let text_content = rebound_text_content.as_ref();
                    let count_inner_strokes = shape.count_visible_inner_strokes();
                    // Erode the main text fill by 1px when there are inner strokes, to avoid a visible seam at the glyph edge.
                    let text_fill_inset = (count_inner_strokes > 0).then(|| 1.0 / self.get_scale());
                    let text_stroke_blur_outset =
                        Stroke::max_bounds_width(shape.visible_strokes(), false);
                    let mut paragraph_builders =
                        text_content.paragraph_builder_group_from_text(None);
                    let stroke_kinds: Vec<StrokeKind> =
                        shape.visible_strokes().rev().map(|s| s.kind).collect();
                    let (mut stroke_paragraphs_list, stroke_opacities): (Vec<_>, Vec<_>) = shape
                        .visible_strokes()
                        .rev()
                        .map(|stroke| {
                            text::stroke_paragraph_builder_group_from_text(
                                text_content,
                                stroke,
                                &shape.selrect(),
                                None,
                            )
                        })
                        .unzip();
                    if skip_effects {
                        // Fast path: render fills and strokes only (skip shadows/blur).
                        text::render(
                            Some(self),
                            None,
                            &shape,
                            &mut paragraph_builders,
                            Some(fills_surface_id),
                            None,
                            None,
                            text_fill_inset,
                            None,
                        )?;

                        for (i, (stroke_paragraphs, layer_opacity)) in stroke_paragraphs_list
                            .iter_mut()
                            .zip(stroke_opacities.iter())
                            .enumerate()
                        {
                            if stroke_kinds[i] == StrokeKind::Inner {
                                let mut fill_builders =
                                    text_content.paragraph_builder_group_from_text(None);
                                text::render_inner_stroke(
                                    Some(self),
                                    None,
                                    &shape,
                                    stroke_paragraphs,
                                    &mut fill_builders,
                                    Some(strokes_surface_id),
                                    None,
                                    text_stroke_blur_outset,
                                    *layer_opacity,
                                )?;
                            } else if stroke_kinds[i] == StrokeKind::Outer {
                                text::render_outer_stroke(
                                    Some(self),
                                    None,
                                    &shape,
                                    stroke_paragraphs,
                                    Some(strokes_surface_id),
                                    None,
                                    text_stroke_blur_outset,
                                    *layer_opacity,
                                )?;
                            } else {
                                text::render_with_bounds_outset(
                                    Some(self),
                                    None,
                                    &shape,
                                    stroke_paragraphs,
                                    Some(strokes_surface_id),
                                    None,
                                    None,
                                    text_stroke_blur_outset,
                                    None,
                                    *layer_opacity,
                                )?;
                            }
                        }

                        if shape.has_visible_strokes() && text_content.has_non_ascii() {
                            let mut emoji_builders = text_content.paragraph_builder_group_opaque();
                            let mut deco_builders =
                                text_content.paragraph_builder_group_from_text(None);
                            text::render_emoji_overlay(
                                self,
                                &shape,
                                &mut emoji_builders,
                                &mut deco_builders,
                                strokes_surface_id,
                                None,
                            );
                        }
                    } else {
                        let shape_scale = self.get_scale();
                        let mut drop_shadows = if skip_drop_shadows {
                            Vec::new()
                        } else {
                            shape
                                .drop_shadows_visible()
                                .filter(|s| s.is_perceptible_at_scale(shape_scale))
                                .map(|shadow| {
                                    let mut paint = skia_safe::Paint::default();
                                    paint.set_image_filter(shadow.get_drop_shadow_filter());
                                    paint
                                })
                                .collect()
                        };

                        if !skip_drop_shadows {
                            if let Some(inherited_shadows) = self.get_inherited_drop_shadows() {
                                drop_shadows.extend(inherited_shadows);
                            }
                        }

                        let inner_shadows = shape.inner_shadow_paints();
                        let blur_filter = shape.image_filter(1.);
                        let mut paragraphs_with_shadows =
                            text_content.paragraph_builder_group_from_text(Some(true));
                        let (mut stroke_paragraphs_with_shadows_list, _shadow_opacities): (
                            Vec<_>,
                            Vec<_>,
                        ) = shape
                            .visible_strokes()
                            .rev()
                            .map(|stroke| {
                                text::stroke_paragraph_builder_group_from_text(
                                    text_content,
                                    stroke,
                                    &shape.selrect(),
                                    Some(true),
                                )
                            })
                            .unzip();

                        if let Some(parent_shadows) = parent_shadows {
                            if !skip_drop_shadows {
                                if !shape.has_visible_strokes() {
                                    for shadow in parent_shadows {
                                        text::render(
                                            Some(self),
                                            None,
                                            &shape,
                                            &mut paragraphs_with_shadows,
                                            text_drop_shadows_surface_id.into(),
                                            Some(&shadow),
                                            blur_filter.as_ref(),
                                            None,
                                            None,
                                        )?;
                                    }
                                } else {
                                    shadows::render_text_shadows(
                                        self,
                                        &shape,
                                        &mut paragraphs_with_shadows,
                                        &mut stroke_paragraphs_with_shadows_list,
                                        text_drop_shadows_surface_id.into(),
                                        &parent_shadows,
                                        &blur_filter,
                                        &stroke_kinds,
                                        text_content,
                                    )?;
                                }
                            }
                        } else {
                            // 1. Text drop shadows
                            if !shape.has_visible_strokes() {
                                for shadow in &drop_shadows {
                                    text::render(
                                        Some(self),
                                        None,
                                        &shape,
                                        &mut paragraphs_with_shadows,
                                        text_drop_shadows_surface_id.into(),
                                        Some(shadow),
                                        blur_filter.as_ref(),
                                        None,
                                        None,
                                    )?;
                                }
                            }

                            // 2. Text fills
                            text::render(
                                Some(self),
                                None,
                                &shape,
                                &mut paragraph_builders,
                                Some(fills_surface_id),
                                None,
                                blur_filter.as_ref(),
                                text_fill_inset,
                                None,
                            )?;

                            // 3. Stroke drop shadows
                            shadows::render_text_shadows(
                                self,
                                &shape,
                                &mut paragraphs_with_shadows,
                                &mut stroke_paragraphs_with_shadows_list,
                                text_drop_shadows_surface_id.into(),
                                &drop_shadows,
                                &blur_filter,
                                &stroke_kinds,
                                text_content,
                            )?;

                            // 4. Stroke fills
                            for (i, (stroke_paragraphs, layer_opacity)) in stroke_paragraphs_list
                                .iter_mut()
                                .zip(stroke_opacities.iter())
                                .enumerate()
                            {
                                if stroke_kinds[i] == StrokeKind::Inner {
                                    let mut fill_builders =
                                        text_content.paragraph_builder_group_from_text(None);
                                    text::render_inner_stroke(
                                        Some(self),
                                        None,
                                        &shape,
                                        stroke_paragraphs,
                                        &mut fill_builders,
                                        Some(strokes_surface_id),
                                        blur_filter.as_ref(),
                                        text_stroke_blur_outset,
                                        *layer_opacity,
                                    )?;
                                } else if stroke_kinds[i] == StrokeKind::Outer {
                                    text::render_outer_stroke(
                                        Some(self),
                                        None,
                                        &shape,
                                        stroke_paragraphs,
                                        Some(strokes_surface_id),
                                        blur_filter.as_ref(),
                                        text_stroke_blur_outset,
                                        *layer_opacity,
                                    )?;
                                } else {
                                    text::render_with_bounds_outset(
                                        Some(self),
                                        None,
                                        &shape,
                                        stroke_paragraphs,
                                        Some(strokes_surface_id),
                                        None,
                                        blur_filter.as_ref(),
                                        text_stroke_blur_outset,
                                        None,
                                        *layer_opacity,
                                    )?;
                                }
                            }

                            if shape.has_visible_strokes() && text_content.has_non_ascii() {
                                let mut emoji_builders =
                                    text_content.paragraph_builder_group_opaque();
                                let mut deco_builders =
                                    text_content.paragraph_builder_group_from_text(None);
                                text::render_emoji_overlay(
                                    self,
                                    &shape,
                                    &mut emoji_builders,
                                    &mut deco_builders,
                                    strokes_surface_id,
                                    blur_filter.as_ref(),
                                );
                            }

                            // 5. Stroke inner shadows
                            shadows::render_text_shadows(
                                self,
                                &shape,
                                &mut paragraphs_with_shadows,
                                &mut stroke_paragraphs_with_shadows_list,
                                Some(innershadows_surface_id),
                                &inner_shadows,
                                &blur_filter,
                                &stroke_kinds,
                                text_content,
                            )?;

                            // 6. Fill Inner shadows
                            if !shape.has_visible_strokes() {
                                for shadow in &inner_shadows {
                                    text::render(
                                        Some(self),
                                        None,
                                        &shape,
                                        &mut paragraphs_with_shadows,
                                        Some(innershadows_surface_id),
                                        Some(shadow),
                                        blur_filter.as_ref(),
                                        None,
                                        None,
                                    )?;
                                }
                            }
                        }
                    }
                } // end layout-cache miss fallback
            }
            _ => {
                // Wrap ALL fill/stroke/shadow rendering so a single GPU blur pass calls
                let blur_filter_for_layers: Option<skia::ImageFilter> = blur_sigma_for_layers
                    .and_then(|sigma| skia::image_filters::blur((sigma, sigma), None, None, None));
                // Skip stroke rendering for clipped frames - they are drawn in render_shape_exit
                // over the children. Drawing twice would cause incorrect opacity blending.
                let skip_strokes = matches!(shape.shape_type, Type::Frame(_)) && shape.clip_content;
                let (blur_strokes, blur_inner_shadows) =
                    blurred_surfaces(&shape, skip_strokes, skip_effects);
                let open_blur_layers = |surfaces: &mut Surfaces, filter: &skia::ImageFilter| {
                    let mut layer_paint = skia::Paint::default();
                    layer_paint.set_image_filter(filter.clone());
                    let layer_rec = skia::canvas::SaveLayerRec::default().paint(&layer_paint);
                    surfaces.canvas(fills_surface_id).save_layer(&layer_rec);
                    if blur_strokes {
                        surfaces.canvas(strokes_surface_id).save_layer(&layer_rec);
                    }
                    if blur_inner_shadows {
                        surfaces
                            .canvas(innershadows_surface_id)
                            .save_layer(&layer_rec);
                    }
                };
                open_shape_draw(
                    &matrix,
                    blur_filter_for_layers.as_ref(),
                    |step| match step {
                        DrawStep::BlurLayer(filter) => open_blur_layers(&mut self.surfaces, filter),
                        DrawStep::Matrix(matrix) => self.surfaces.apply_mut(surface_ids, |s| {
                            s.canvas().concat(matrix);
                        }),
                    },
                );

                let shape = &shape;

                if shape.inherits_fills() {
                    if let Some(fills_to_render) = self.nested_fills.last() {
                        let fills_to_render = fills_to_render.clone();
                        fills::render(
                            self,
                            shape,
                            &fills_to_render,
                            antialias,
                            fills_surface_id,
                            outset,
                        )?;
                    }
                } else {
                    fills::render(
                        self,
                        shape,
                        &shape.fills,
                        antialias,
                        fills_surface_id,
                        outset,
                    )?;
                }

                if !skip_strokes {
                    // Pass strokes in natural order; stroke merging handles top-most ordering internally.
                    let visible_strokes: Vec<&Stroke> = shape.visible_strokes().collect();
                    strokes::render(
                        self,
                        shape,
                        &visible_strokes,
                        Some(strokes_surface_id),
                        antialias,
                        outset,
                    )?;
                    if !skip_effects {
                        for stroke in &visible_strokes {
                            shadows::render_stroke_inner_shadows(
                                self,
                                shape,
                                stroke,
                                antialias,
                                innershadows_surface_id,
                            )?;
                        }
                    }
                }

                if !skip_effects {
                    shadows::render_fill_inner_shadows(
                        self,
                        shape,
                        antialias,
                        innershadows_surface_id,
                    );
                }

                if blur_filter_for_layers.is_some() {
                    if blur_inner_shadows {
                        self.surfaces.canvas(innershadows_surface_id).restore();
                    }
                    if blur_strokes {
                        self.surfaces.canvas(strokes_surface_id).restore();
                    }
                    self.surfaces.canvas(fills_surface_id).restore();
                }
            }
        };

        if self.options.is_debug_visible() {
            let shape_selrect_bounds = self.get_shape_selrect_bounds(&shape);
            debug::render_debug_shape(self, Some(shape_selrect_bounds), None);
        }

        if apply_to_current_surface {
            self.draw_shape_surface_stack_into(Some(&shape), target_surface);
        }

        // Only restore if we saved (optimization for simple shapes)
        if needs_save {
            self.surfaces.apply_mut(surface_ids, |s| {
                s.canvas().restore();
            });
        }
        Ok(())
    }

    pub fn update_render_context(&mut self, tile: tiles::Tile) {
        self.current_tile = Some(tile);
        let scale = self.get_scale();
        self.render_area = tiles::get_tile_rect(tile, scale);
        let margins = self.surfaces.margins();
        let margin_w = margins.width as f32 / scale;
        let margin_h = margins.height as f32 / scale;
        self.render_area_with_margins = skia::Rect::from_ltrb(
            self.render_area.left - margin_w,
            self.render_area.top - margin_h,
            self.render_area.right + margin_w,
            self.render_area.bottom + margin_h,
        );
        self.surfaces.update_render_context(self.render_area, scale);
    }

    fn rebuild_backbuffer_crop_cache(&mut self, tree: ShapesPoolRef) {
        self.backbuffer_crop_cache.clear();

        // Collect candidate shapes that are "recortable" and visible in the current viewport.

        // This is intentionally conservative; we only cache shapes that do not overlap with
        // ANY other candidate to guarantee the pixels under their bounds belong exclusively
        // to that shape in Backbuffer.
        let viewport = self.viewbox.area;
        let scale = self.get_scale();
        let mut candidates: Vec<(Uuid, Rect, Rect)> = Vec::new(); // (id, doc_bounds, selrect)

        let root_ids: Vec<Uuid> = match tree.get(&Uuid::nil()) {
            Some(root) => root.children_ids(false),
            None => Vec::new(),
        };

        for shape_id in root_ids {
            let Some(shape) = tree.get(&shape_id) else {
                continue;
            };
            if shape.hidden {
                continue;
            }

            let doc_bounds = self.get_cached_extrect(shape, tree, 1.0);
            if !doc_bounds.intersects(viewport) {
                continue;
            }

            // Also require selrect to be visible; used for drag delta placement.
            let selrect = shape.selrect();
            if !selrect.intersects(viewport) {
                continue;
            }

            candidates.push((shape.id, doc_bounds, selrect));
        }

        // Filter out any candidate that overlaps with any other candidate.
        // Sort by left edge so the inner loop can break early once no further
        // x-overlap is possible, reducing comparisons from O(N²) to O(N log N)
        // in typical layouts where shapes are spread out.
        candidates.sort_unstable_by(|a, b| {
            a.1.left
                .partial_cmp(&b.1.left)
                .unwrap_or(std::cmp::Ordering::Equal)
        });
        let n = candidates.len();
        let mut is_overlapping = vec![false; n];
        for i in 0..n {
            for j in (i + 1)..n {
                if candidates[j].1.left >= candidates[i].1.right {
                    break; // sorted: no further x-overlap possible for i
                }
                if is_overlapping[i] && is_overlapping[j] {
                    continue; // both already excluded, skip check
                }
                if candidates[i].1.intersects(candidates[j].1) {
                    is_overlapping[i] = true;
                    is_overlapping[j] = true;
                }
            }
        }
        let non_overlapping: Vec<(Uuid, Rect, Rect)> = candidates
            .iter()
            .zip(is_overlapping.iter())
            .filter_map(|((id, bounds, selrect), ov)| {
                if !ov {
                    Some((*id, *bounds, *selrect))
                } else {
                    None
                }
            })
            .collect();

        let vb_left = self.viewbox.area.left;
        let vb_top = self.viewbox.area.top;
        let (bb_w, bb_h) = self.surfaces.surface_size(SurfaceId::Backbuffer);
        let max_snap_px = get_gpu_state().max_texture_size();

        // Snapshot the atlas once for the whole pass so that all shapes sharing
        // the tile/atlas fallback path reuse the same GPU image rather than each
        // triggering a separate `image_snapshot` flush.
        let atlas_snap = self.surfaces.atlas.snapshot_for_drag_crop();

        // Scratch surface reused across all shapes that need the tile/atlas
        // fallback — avoids one WebGL texture allocation per shape.
        // Created lazily on first use and grown if a later shape needs more space.
        let mut scratch_surface: Option<skia::Surface> = None;

        for (id, doc_bounds, selrect) in non_overlapping {
            let left = ((doc_bounds.left - vb_left) * scale).floor() as i32;
            let top = ((doc_bounds.top - vb_top) * scale).floor() as i32;
            let right = ((doc_bounds.right - vb_left) * scale).ceil() as i32;
            let bottom = ((doc_bounds.bottom - vb_top) * scale).ceil() as i32;
            if right <= left || bottom <= top {
                continue;
            }
            let src_irect = skia::IRect::new(left, top, right, bottom);

            let src_doc_bounds = Rect::new(
                src_irect.left as f32 / scale + vb_left,
                src_irect.top as f32 / scale + vb_top,
                src_irect.right as f32 / scale + vb_left,
                src_irect.bottom as f32 / scale + vb_top,
            );

            let full_w = src_irect.width();
            let full_h = src_irect.height();
            let (win_ox, win_oy, win_w, win_h) = drag_crop_snapshot_window_px(
                max_snap_px,
                full_w,
                full_h,
                viewport,
                vb_left,
                vb_top,
                scale,
                src_irect.left,
                src_irect.top,
                src_doc_bounds,
            );
            let window_irect = skia::IRect::new(
                src_irect.left + win_ox,
                src_irect.top + win_oy,
                src_irect.left + win_ox + win_w,
                src_irect.top + win_oy + win_h,
            );

            let src_doc_window = Rect::new(
                window_irect.left as f32 / scale + vb_left,
                window_irect.top as f32 / scale + vb_top,
                window_irect.right as f32 / scale + vb_left,
                window_irect.bottom as f32 / scale + vb_top,
            );

            let in_backbuffer = window_irect.left >= 0
                && window_irect.top >= 0
                && window_irect.right <= bb_w
                && window_irect.bottom <= bb_h;

            let backbuffer_snap = if in_backbuffer {
                self.surfaces
                    .snapshot_rect(SurfaceId::Backbuffer, window_irect)
            } else {
                None
            };

            let image = if let Some(img) = backbuffer_snap {
                img
            } else {
                // Ensure the scratch surface is large enough for this window.
                // Grow (reallocate) only when necessary so that the common case
                // of similarly-sized shapes pays zero extra allocation cost.
                let needs_alloc = scratch_surface
                    .as_ref()
                    .is_none_or(|s| s.width() < win_w || s.height() < win_h);
                if needs_alloc {
                    scratch_surface = get_gpu_state()
                        .create_surface_with_isize(skia::ISize::new(win_w, win_h))
                        .ok();
                }
                let Some(scratch) = scratch_surface.as_mut() else {
                    continue;
                };
                let Some(img) = self.surfaces.try_snapshot_doc_rect_from_tiles_and_atlas(
                    scratch,
                    atlas_snap.as_ref(),
                    src_doc_window,
                    window_irect,
                    win_w,
                    win_h,
                    vb_left,
                    vb_top,
                    scale,
                ) else {
                    continue;
                };
                img
            };

            self.backbuffer_crop_cache.insert(
                id,
                InteractiveDragCrop {
                    src_doc_bounds: src_doc_window,
                    src_selrect: selrect,
                    capture_vb_left: vb_left,
                    capture_vb_top: vb_top,
                    capture_scale: scale,
                    capture_src_left: window_irect.left,
                    capture_src_top: window_irect.top,
                    image,
                },
            );
        }
    }

    pub fn render_from_cache(&mut self, shapes: ShapesPoolRef) {
        let _start = performance::begin_timed_log!("render_from_cache");
        performance::begin_measure!("render_from_cache");
        self.surfaces.draw_combined_atlas_to_backbuffer(
            &self.viewbox,
            &self.tile_viewbox,
            self.background_color,
        );
        self.present_frame(shapes);

        performance::end_measure!("render_from_cache");
        performance::end_timed_log!("render_from_cache", _start);
    }

    /// Render a preview of the shapes during loading.
    /// This rebuilds tiles for touched shapes and renders synchronously.
    pub fn render_preview(&mut self, tree: ShapesPoolRef, timestamp: i32) -> Result<()> {
        let _start = performance::begin_timed_log!("render_preview");
        performance::begin_measure!("render_preview");

        // Enable fast_mode during preview to skip expensive effects (blur, shadows).
        // Restore the previous state afterward so the final render is full quality.
        let current_fast_mode = self.options.is_fast_mode();
        self.options.set_fast_mode(true);

        // Skip tile rebuilding during preview - we'll do it at the end
        // Just rebuild tiles for touched shapes and render synchronously
        self.rebuild_touched_tiles(tree);

        // Use the sync render path
        self.start_render_loop(None, tree, timestamp, true)?;

        self.options.set_fast_mode(current_fast_mode);

        performance::end_measure!("render_preview");
        performance::end_timed_log!("render_preview", _start);

        Ok(())
    }

    /// Clears all the necessary vecs and hashmaps.
    /// Also garbage collects surfaces.
    fn clear(&mut self, tree: ShapesPoolRef) {
        #[cfg(feature = "stats")]
        self.stats.clear();

        self.surfaces.gc();

        // Clear nested state stacks to avoid residual fills/blurs from previous renders
        // being incorrectly applied to new frames
        self.reset_walk_state();
        if self.pending_nodes.capacity() < tree.len() {
            self.pending_nodes
                .reserve(tree.len() - self.pending_nodes.capacity());
        }

        // reorder by distance to the center.
        self.current_tile = None;
        self.drop_shadow_filter_cache.clear();
        self.viewport_presented = false;
    }

    /// Drop what a walk of the shape tree keeps until it drains: the shapes
    /// left to walk, the fills, blurs, shadows and mask reach the groups
    /// it is in pushed, and the depth of focus mode. A walk that stops
    /// for the frame keeps them to go on with; one that will not go on (a
    /// band of a settle pass dropped, see `render_settle_bands`) leaves
    /// them to whatever walks next, which would draw its root shapes with
    /// the fills or the blur of a group they are not in.
    fn reset_walk_state(&mut self) {
        self.pending_nodes.clear();
        self.nested_fills.clear();
        self.nested_blurs.clear();
        self.nested_shadows.clear();
        self.masked_group_reach.clear();
        self.focus_mode.reset();
    }

    /// Drop the bands of a settle pass left for the next frames (see
    /// `render_settle_bands`), with the surfaces they render on and what
    /// the walk of a band that stopped kept. Whatever frees those surfaces
    /// drops them too: a band that stopped goes on only on its surfaces,
    /// as it left them.
    pub fn drop_settle_bands(&mut self) {
        if self.settle_bands.take().is_some() {
            self.end_settle_bands();
        }
    }

    /// Start the render on its way again in the next frame, as frames
    /// render it, keeping its last frame on screen till then (see
    /// `render_yields`): tiles it lists to render, or rendered and put in
    /// the cache already, were invalidated outside an interactive
    /// transform (the modifiers of an animation that paused cleaned). It
    /// would go on with the tiles it listed and the bands it planned as
    /// they were, render none of those it rendered already again, and
    /// leave holes where the cache lost them. Nothing to do without a
    /// render on its way.
    pub fn restart_render_on_its_way(&mut self) {
        let on_its_way = self.settle_bands.is_some()
            || self.current_tile.is_some()
            || !self.pending_tiles.list.is_empty();
        if on_its_way {
            self.preserve_target_during_render = true;
            self.settling_transform = true;
        }
    }

    pub fn start_render_loop(
        &mut self,
        base_object: Option<&Uuid>,
        tree: ShapesPoolRef,
        timestamp: i32,
        sync_render: bool,
    ) -> Result<FrameType> {
        self.clear(tree);

        let _start = performance::begin_timed_log!("start_render_loop");
        let scale = self.get_scale();

        self.tile_viewbox.update(&self.viewbox);

        performance::begin_measure!("render");
        performance::begin_measure!("start_render_loop");

        // Compute and set document-space bounds (1 unit == 1 doc px @ 100% zoom)
        // to clamp atlas updates. This prevents zoom-out tiles from forcing atlas
        // growth far beyond real content.
        let doc_bounds = self.compute_document_bounds(base_object, tree);
        self.surfaces.atlas.set_doc_bounds(doc_bounds);

        self.cache_cleared_this_render = false;
        self.drop_settle_bands();
        let preserve_target = self.preserve_target_during_render;
        self.preserve_target_during_render = false;
        let settling = std::mem::take(&mut self.settling_transform);

        if preserve_target && self.options.is_fast_mode() {
            self.rebuild_tile_index(tree);
        }

        if self.options.is_interactive_transform() {
            // Keep `Target` as the previous frame and overwrite only the tiles
            // that changed. This avoids clearing + redrawing an atlas backdrop
            // every rAF during drag (a common source of GPU work/stalls).
            self.surfaces
                .reset_interactive_transform(self.background_color);
            if !self.interactive_target_seeded {
                // Seed from the last presented frame; this is stable even when
                // fast_mode skips cache updates and regardless of atlas coverage.
                self.interactive_target_seeded = true;
            }
        } else if preserve_target || self.zoom_changed() {
            // Shape updates or zoom-end: keep the last presented frame on screen
            // while tiles are re-rendered asynchronously. During zoom the
            // preview from render_from_cache stays visible until the full-
            // quality pass completes.
            self.surfaces
                .reset_interactive_transform(self.background_color);
            self.interactive_target_seeded = false;
        } else {
            self.reset_canvas();
            self.interactive_target_seeded = false;
            // Paint rulers/frame now so they survive the progressive frames
            // instead of blanking until the first full `present_frame`.
            // Skip on sync renders (thumbnails/exports)
            if !sync_render {
                ui::render(self, tree);
                self.flush_and_submit();
            }
        }

        let surface_ids = SurfaceId::Strokes as u32
            | SurfaceId::Fills as u32
            | SurfaceId::InnerShadows as u32
            | SurfaceId::TextDropShadows as u32;

        self.surfaces.apply_mut(surface_ids, |s| {
            s.canvas().scale((scale, scale));
        });

        if self.options.is_debug_visible() {
            self.surfaces.resize_cache_from_viewbox(
                &self.viewbox,
                &self.cached_viewbox,
                self.options.dpr_viewport_interest_area_threshold,
            )?;
        }

        // FIXME - review debug
        // debug::render_debug_tiles_for_viewbox(self);

        let _tile_start = performance::begin_timed_log!("tile_cache_update");

        performance::begin_measure!("tile_cache");
        let only_visible = self.options.is_interactive_transform();
        self.pending_tiles
            .update(&self.tile_viewbox, &self.surfaces, scale, only_visible);
        performance::end_measure!("tile_cache");

        performance::end_timed_log!("tile_cache_update", _tile_start);

        // A render that renews most of the view (the end of a drag, a zoom,
        // a page that opens): its visible tiles render in bands (see
        // `render_settle_bands`), which the tiled render then finds in the
        // cache.
        if self.should_render_settle_pass(base_object, sync_render) {
            self.settle_bands = self.plan_settle_bands();
        }

        if self.should_render_viewport_pass(base_object, sync_render) {
            if let Some(frame_type) = self.render_viewport_pass(base_object, tree, timestamp)? {
                performance::end_measure!("render");
                performance::end_measure!("start_render_loop");
                performance::end_timed_log!("start_render_loop", _start);
                return Ok(frame_type);
            }
        }

        self.draw_shape_surface_stack_into(None, SurfaceId::Current);

        #[allow(unused)]
        let mut frame_type = FrameType::None;
        if sync_render {
            frame_type = self.render_shape_tree_sync(base_object, tree, timestamp)?;
        } else {
            let allow_stop = render_yields(
                preserve_target,
                self.zoom_changed(),
                self.options.is_interactive_transform(),
                settling,
            );
            frame_type = self.continue_render_loop(base_object, tree, timestamp, allow_stop)?;

            // This is an option to debug frames.
            if self.options.capture_frames > 0 {
                self.options.capture_frames -= 1;
            }

            // Update cached_viewbox after visible tiles render
            // synchronously so that render_from_cache uses the correct
            // zoom ratio even if interest-area tiles are still rendering
            // asynchronously.  Without this, panning right after a zoom
            // would keep scaling the Cache surface by the old zoom ratio
            // (pixelated/wrong-scale tiles) because the async render
            // never completes — each pan frame cancels it.
            if self.cache_cleared_this_render {
                self.cached_viewbox = self.viewbox;
            }
        }

        performance::end_measure!("start_render_loop");
        performance::end_timed_log!("start_render_loop", _start);
        Ok(frame_type)
    }

    /// Whether this frame renders the visible area in one pass instead of by
    /// tiles (see `render_viewport_pass`): during an interactive transform
    /// (the animation preview playing, fast or in full quality, a drag), or a
    /// frame of an animation the view mode plays, that left at least half of
    /// the visible tiles to render again. Tiles draw each shape once per tile
    /// it touches, and blur and shadows over the margins of each, so when
    /// most of them change, as when a whole board animates, one pass does
    /// the same work only once; a drag that touches a tile or two keeps the
    /// tiles.
    fn should_render_viewport_pass(&self, base_object: Option<&Uuid>, sync_render: bool) -> bool {
        let uncached = self.pending_tiles.visible_uncached.len();
        viewport_pass_wanted(PassRequest {
            sync_render,
            base_object: base_object.is_some(),
            interactive: self.options.is_interactive_transform(),
            viewer_frame: self.viewer_animation_frame,
            masked: self.viewer_masked_pass(),
            filtered: self.include_filter.is_some(),
            visible: uncached + self.pending_tiles.visible_cached.len(),
            uncached,
            ..Default::default()
        })
    }

    /// Whether a render renders its visible tiles in bands (see
    /// `render_settle_bands`). As for `should_render_viewport_pass`, but
    /// only the tiles that hold shapes count: the others render nothing,
    /// cached or not.
    fn should_render_settle_pass(&self, base_object: Option<&Uuid>, sync_render: bool) -> bool {
        let holds_shapes = |tile: &&tiles::Tile| !self.tiles.is_empty_at(**tile);
        let uncached = self
            .pending_tiles
            .visible_uncached
            .iter()
            .filter(holds_shapes)
            .count();
        let shapes = self
            .pending_tiles
            .visible_uncached
            .iter()
            .map(|tile| self.tiles.count_at(*tile))
            .sum();
        let cached = self
            .pending_tiles
            .visible_cached
            .iter()
            .filter(holds_shapes)
            .count();
        let request = PassRequest {
            sync_render,
            base_object: base_object.is_some(),
            interactive: self.options.is_interactive_transform(),
            fast: self.options.is_fast_mode(),
            masked: self.viewer_masked_pass(),
            filtered: self.include_filter.is_some(),
            no_bands: !self.options.settle_bands(),
            visible: uncached + cached,
            uncached,
            shapes,
            ..Default::default()
        };
        // the shapes counted once only when the rest says yes: a set of
        // them all
        if !settle_pass_wanted(request) {
            return false;
        }
        let distinct = self.tiles.distinct_at(&self.pending_tiles.visible_uncached);
        settle_pass_wanted(PassRequest {
            distinct,
            ..request
        })
    }

    /// The bands of the visible tiles a render renews (those that hold
    /// shapes, see `render_settle_bands`), nil without any or when a row of
    /// them is too wide (see `settle_band_rows`).
    fn plan_settle_bands(&self) -> Option<SettleBands> {
        let tiles: Vec<tiles::Tile> = self
            .pending_tiles
            .visible_uncached
            .iter()
            .copied()
            .filter(|tile| !self.tiles.is_empty_at(*tile))
            .collect();
        let bounds = tile_bounds(&tiles)?;
        let band_rows = settle_band_rows(bounds, self.surfaces.margins())?;
        Some(SettleBands {
            tiles,
            bounds,
            band_rows,
            top: bounds.y1(),
            walk: None,
            scale: self.get_scale(),
            view: self.viewbox.area,
        })
    }

    /// Render the visible tiles that a render renews (see
    /// `plan_settle_bands`) in passes of bands of rows of them, every shape
    /// once a band, and put each tile in the cache, where the tiled render
    /// that follows finds it. Tile by tile, each shape renders once per
    /// tile it touches, with its blur and shadows over the margins of each:
    /// the coffee aisle took ~1.25 s to show in full quality once its
    /// animation preview paused, and now about half. The bands go on over
    /// frames, as far a frame as the budget of a render allows
    /// (`max_blocking_time_ms`): a band stops between two shapes as the
    /// walk of a tile does, and goes on in the next frame on its surfaces,
    /// kept as they were (a band of the coffee aisle took 300 to 600 ms,
    /// a frame that froze the workspace). Whether it stopped for the frame
    /// with some left; it drops what is left (the tiles then render one by
    /// one) when the view, the quality or an interactive transform came
    /// between frames, and starts the band it stopped in again when tiles
    /// were invalidated between frames (see `band_step`).
    fn render_settle_bands(
        &mut self,
        tree: ShapesPoolRef,
        timestamp: i32,
        allow_stop: bool,
    ) -> Result<bool> {
        let Some(mut plan) = self.settle_bands.take() else {
            return Ok(false);
        };
        let root_ids = tree.get(&Uuid::nil()).map(|root| root.children_ids(false));
        let same_view = plan.scale == self.get_scale() && plan.view == self.viewbox.area;
        let quiet = !self.options.is_fast_mode() && !self.options.is_interactive_transform();
        let epoch = self.surfaces.tiles_epoch();
        let step = band_step(
            plan.walk.as_ref().map(|walk| walk.epoch),
            epoch,
            same_view,
            quiet,
        );
        let width = plan.bounds.columns() * tiles::TILE_SIZE as i32;
        let height = plan.band_rows * tiles::TILE_SIZE as i32;
        // a band a frame stopped in goes on on its surfaces, which go with
        // the plan (see `drop_settle_bands`)
        let Some(root_ids) = root_ids.filter(|_| step != BandStep::Drop) else {
            self.end_settle_bands();
            return Ok(false);
        };
        if step == BandStep::Restart {
            // Its `Current` holds the layers and clips the walk opened, and
            // what it drew may show shapes where they no longer are: the
            // band starts again on new surfaces.
            plan.walk = None;
            self.end_settle_bands();
        }
        if !self.surfaces.begin_viewport_pass(width, height, true) {
            self.end_settle_bands();
            return Ok(false);
        }
        performance::begin_measure!("render_settle_bands");

        let saved_tile = self.current_tile.take();
        let mut rendered = Ok(());
        while plan.top <= plan.bounds.y2() {
            let band = tiles::TileRect(
                plan.bounds.x1(),
                plan.top,
                plan.bounds.x2(),
                (plan.top + plan.band_rows - 1).min(plan.bounds.y2()),
            );
            let walk = plan.walk.take().map(|walk| walk.nodes);
            match self.render_settle_band(
                tree,
                timestamp,
                &root_ids,
                band,
                &plan.tiles,
                walk,
                allow_stop,
            ) {
                Ok(true) => {}
                Ok(false) => {
                    plan.walk = Some(BandWalk {
                        nodes: std::mem::take(&mut self.pending_nodes),
                        epoch,
                    });
                    break;
                }
                Err(error) => {
                    rendered = Err(error);
                    break;
                }
            }
            plan.top += plan.band_rows;
            let over = performance::get_time() - timestamp > self.options.max_blocking_time_ms;
            if allow_stop && over {
                break;
            }
        }
        self.surfaces.end_viewport_pass();
        self.current_tile = saved_tile;
        self.pending_nodes.clear();
        performance::end_measure!("render_settle_bands");
        if let Err(error) = rendered {
            self.end_settle_bands();
            return Err(error);
        }
        if plan.top <= plan.bounds.y2() {
            self.settle_bands = Some(plan);
            return Ok(true);
        }
        // at rest: the surfaces go until the next transform needs them
        self.end_settle_bands();
        Ok(false)
    }

    /// `drop_settle_bands` for the plan `render_settle_bands` took.
    fn end_settle_bands(&mut self) {
        self.surfaces.release_viewport_pass();
        self.reset_walk_state();
    }

    /// Render the tiles of `band` in one pass (see `render_settle_bands`)
    /// and put those of `tiles` in the tile cache. With `allow_stop` the
    /// walk stops once the budget of the frame is spent: false, the
    /// shapes left to walk in `pending_nodes`, for the next frame to go on
    /// with them as its `walk` (the surfaces hold the band so far).
    #[allow(clippy::too_many_arguments)]
    fn render_settle_band(
        &mut self,
        tree: ShapesPoolRef,
        timestamp: i32,
        root_ids: &[Uuid],
        band: tiles::TileRect,
        tiles: &[tiles::Tile],
        walk: Option<Vec<NodeRenderState>>,
        allow_stop: bool,
    ) -> Result<bool> {
        let scale = self.get_scale();
        let first = tiles::get_tile_rect(tiles::Tile(band.x1(), band.y1()), scale);
        let last = tiles::get_tile_rect(tiles::Tile(band.x2(), band.y2()), scale);
        let area = skia::Rect::from_ltrb(first.left, first.top, last.right, last.bottom);
        let margins = self.surfaces.margins();
        let margin_w = margins.width as f32 / scale;
        let margin_h = margins.height as f32 / scale;
        self.render_area = area;
        self.render_area_with_margins = skia::Rect::from_ltrb(
            area.left - margin_w,
            area.top - margin_h,
            area.right + margin_w,
            area.bottom + margin_h,
        );
        if let Some(walk) = walk {
            self.pending_nodes = walk;
        } else {
            self.surfaces.update_render_context(area, scale);
            self.surfaces
                .canvas(SurfaceId::Current)
                .clear(self.background_color);
            self.tile_atlas_flushed = false;
            self.pending_nodes
                .extend(root_ids.iter().map(|id| NodeRenderState {
                    id: *id,
                    visited_children: false,
                    clip_bounds: None,
                    visited_mask: false,
                    mask: None,
                    flattened: false,
                }));
        }
        let (_, stopped) =
            self.render_shape_tree_partial_uncached(tree, timestamp, allow_stop, false)?;
        if stopped {
            return Ok(false);
        }

        // as `apply_render_to_final_canvas` puts a tile in the cache
        if !self.cache_cleared_this_render {
            if self.options.is_debug_visible() {
                self.surfaces.clear_cache(self.background_color);
            }
            self.cache_cleared_this_render = true;
        }
        if self.tile_atlas_flushed {
            crate::get_gpu_state().context.flush_and_submit();
        }
        let tile_size = tiles::TILE_SIZE as i32;
        for tile in tiles.iter().filter(|tile| band.contains(tile)) {
            let src = self.surfaces.pass_tile_rect((
                (tile.x() - band.x1()) * tile_size,
                (tile.y() - band.y1()) * tile_size,
            ));
            let tile_rect = self.get_aligned_tile_bounds(*tile);
            self.surfaces.draw_current_rect_into_tile_atlas(
                src,
                &self.tile_viewbox,
                tile,
                &tile_rect,
                !self.options.is_debug_visible(),
                tiles::get_tile_rect(*tile, scale),
                scale,
                self.viewbox.area,
            );
        }
        Ok(true)
    }

    /// Render the visible area in one pass, every shape once (the shapes of
    /// `base_object` only, when given), into viewport-sized stand-ins for
    /// the tile surfaces (see `Surfaces::begin_viewport_pass`), then present
    /// it. The tile cache is left as it is: the tiles this frame changed
    /// stay to render again, which the next tiled render does. Nil when the
    /// surfaces cannot be made; the frame then renders by tiles.
    fn render_viewport_pass(
        &mut self,
        base_object: Option<&Uuid>,
        tree: ShapesPoolRef,
        timestamp: i32,
    ) -> Result<Option<FrameType>> {
        let scale = self.get_scale();
        // where the tiles it stands in for put the visible area
        let area = tiles::pixel_aligned_area(self.viewbox.area, scale);
        let width = (area.width() * scale).ceil() as i32;
        let height = (area.height() * scale).ceil() as i32;
        let root_ids = if let Some(id) = base_object {
            vec![*id]
        } else {
            let Some(root) = tree.get(&Uuid::nil()) else {
                return Ok(None);
            };
            root.children_ids(false)
        };
        // Fast mode draws no shadows: their surfaces stay tile-sized.
        let shadows = !self.options.is_fast_mode();
        if width <= 0 || height <= 0 || !self.surfaces.begin_viewport_pass(width, height, shadows) {
            return Ok(None);
        }
        performance::begin_measure!("render_viewport_pass");

        let saved_tile = self.current_tile.take();
        let margins = self.surfaces.margins;
        let margin_w = margins.width as f32 / scale;
        let margin_h = margins.height as f32 / scale;
        self.render_area = area;
        self.render_area_with_margins = skia::Rect::from_ltrb(
            area.left - margin_w,
            area.top - margin_h,
            area.right + margin_w,
            area.bottom + margin_h,
        );
        self.surfaces.update_render_context(area, scale);
        self.surfaces
            .canvas(SurfaceId::Current)
            .clear(self.background_color);
        self.tile_atlas_flushed = false;
        self.pending_nodes
            .extend(root_ids.into_iter().map(|id| NodeRenderState {
                id,
                visited_children: false,
                clip_bounds: None,
                visited_mask: false,
                mask: None,
                flattened: false,
            }));

        self.viewer_render_root = base_object.copied();
        let rendered = self.render_shape_tree_partial_uncached(tree, timestamp, false, false);
        self.viewer_render_root = None;
        if rendered.is_ok() {
            // The pass covers the whole viewport: it replaces the backbuffer.
            self.surfaces
                .canvas(SurfaceId::Backbuffer)
                .clear(self.background_color);
            let viewport = skia::Rect::from_wh(width as f32, height as f32);
            self.surfaces.draw_current_tile_into_backbuffer(
                &viewport,
                self.background_color,
                self.options.draw_on_cache(),
            );
        }
        self.surfaces.end_viewport_pass();
        self.current_tile = saved_tile;
        self.pending_nodes.clear();
        rendered?;

        // A board of the view mode shows without the workspace overlays, as
        // in `render_shape_tree_sync`.
        let saved_preview_mode = self.preview_mode;
        self.preview_mode = saved_preview_mode || base_object.is_some();
        self.present_frame(tree);
        self.preview_mode = saved_preview_mode;
        performance::end_measure!("render_viewport_pass");
        Ok(Some(FrameType::Full))
    }

    fn compute_document_bounds(
        &mut self,
        base_object: Option<&Uuid>,
        tree: ShapesPoolRef,
    ) -> Option<skia::Rect> {
        let ids: Vec<Uuid> = if let Some(id) = base_object {
            vec![*id]
        } else {
            let root = tree.get(&Uuid::nil())?;
            root.children_ids(false)
        };

        let mut acc: Option<skia::Rect> = None;
        for id in ids.iter() {
            let Some(shape) = tree.get(id) else {
                continue;
            };
            let r = self.get_cached_extrect(shape, tree, 1.0);
            if r.is_empty() {
                continue;
            }
            acc = Some(if let Some(mut a) = acc {
                a.join(r);
                a
            } else {
                r
            });
        }
        acc
    }

    pub fn continue_render_loop(
        &mut self,
        base_object: Option<&Uuid>,
        tree: ShapesPoolRef,
        timestamp: i32,
        allow_stop: bool,
    ) -> Result<FrameType> {
        performance::begin_measure!("continue_render_loop");
        let timestamp = self.render_budget_start(timestamp);
        if self.render_settle_bands(tree, timestamp, allow_stop)? {
            Self::drain_partial_gpu_soft();
            performance::end_measure!("continue_render_loop");
            return Ok(FrameType::Partial);
        }
        let frame_type =
            self.render_shape_tree_partial(base_object, tree, timestamp, allow_stop)?;

        // Partial frames are not presented (only flushed), so composition
        // waits until the viewport is ready instead of drawing the tile atlas
        // (up to 4096²) on every rAF during async tile work.
        let should_compose = !self.options.is_interactive_transform()
            && matches!(frame_type, FrameType::Full | FrameType::ViewportReady)
            && !self.viewport_presented;

        if should_compose {
            // Fast mode skips the tile atlas; use the same doc-atlas + scale
            // overlays as render_from_cache instead of composing empty slots.
            if self.options.is_fast_mode() {
                self.surfaces.draw_combined_atlas_to_backbuffer(
                    &self.viewbox,
                    &self.tile_viewbox,
                    self.background_color,
                );
            } else {
                self.surfaces.draw_tile_atlas_to_backbuffer(
                    &self.viewbox,
                    &self.tile_viewbox,
                    self.background_color,
                );
            }
        }

        match frame_type {
            FrameType::None => {
                panic!("FrameType::None");
            }
            FrameType::Partial => {
                // Final soft drain for this yield (mid-walk also drains; see
                // `drain_partial_gpu_soft`). Full still submits via present_frame.
                Self::drain_partial_gpu_soft();
            }
            FrameType::ViewportReady => {
                // Visible tiles are done: present now so the user sees the
                // viewport without waiting for interest-ring pre-render.
                // Defer crop-cache rebuild to Full — it is expensive on large
                // HiDPI viewports and is not needed until the next drag.
                self.present_frame(tree);
                self.viewport_presented = true;
                wapi::notify_tiles_render_complete!();
                Self::drain_partial_gpu_soft();
            }
            FrameType::Full => {
                if !self.viewport_presented {
                    // A full-quality frame is now complete (no early viewport
                    // present). Rebuild crop cache and present.
                    if !self.options.is_fast_mode() && !self.options.is_interactive_transform() {
                        self.rebuild_backbuffer_crop_cache(tree);
                    }
                    self.present_frame(tree);
                    wapi::notify_tiles_render_complete!();
                } else if !self.options.is_fast_mode() && !self.options.is_interactive_transform() {
                    // Interest fill finished after ViewportReady. Backbuffer
                    // still holds the viewport compose; rebuild crop cache
                    // off the sharp-snap frame.
                    self.rebuild_backbuffer_crop_cache(tree);
                }
                performance::end_measure!("render");
            }
        }
        performance::end_measure!("continue_render_loop");
        Ok(frame_type)
    }

    pub fn render_shape_tree_sync(
        &mut self,
        base_object: Option<&Uuid>,
        tree: ShapesPoolRef,
        timestamp: i32,
    ) -> Result<FrameType> {
        let timestamp = self.render_budget_start(timestamp);
        self.render_shape_tree_partial(base_object, tree, timestamp, false)?;

        // Same composition as `continue_render_loop` for full frames: snapshot only the
        // drawable tile rect into the atlas (no blur-margin overlap), then blit once.
        if !self.viewer_masked_pass() {
            self.surfaces.draw_tile_atlas_to_backbuffer(
                &self.viewbox,
                &self.tile_viewbox,
                self.background_color,
            );
        }

        let saved_preview_mode = self.preview_mode;
        self.preview_mode = true;
        self.present_frame(tree);
        self.preview_mode = saved_preview_mode;
        Ok(FrameType::Full)
    }

    pub fn render_shape_pixels(
        &mut self,
        id: &Uuid,
        tree: ShapesPoolRef,
        scale: f32,
        timestamp: i32,
        format: raster::RasterFormat,
    ) -> Result<(Vec<u8>, i32, i32)> {
        let target_surface = SurfaceId::Export;

        // `render_shape_pixels` is used by the workspace to render thumbnails using the
        // same WASM renderer instance. It must not leak any state into the main
        // viewport renderer (tile cache, atlas, focus mode, render context, etc.).
        //
        // In particular, `update_render_context` clears and reconfigures multiple
        // render surfaces, and `render_area` drives atlas blits. If we don't restore
        // them, the workspace can temporarily show missing tiles until the next
        // interaction (e.g. zoom) forces a full context rebuild.
        let saved_focus_mode = self.focus_mode.clone();
        let saved_export_context = self.export_context;
        let saved_render_area = self.render_area;
        let saved_render_area_with_margins = self.render_area_with_margins;
        let saved_current_tile = self.current_tile;
        let saved_pending_nodes = std::mem::take(&mut self.pending_nodes);
        let saved_nested_fills = std::mem::take(&mut self.nested_fills);
        let saved_nested_blurs = std::mem::take(&mut self.nested_blurs);
        let saved_nested_shadows = std::mem::take(&mut self.nested_shadows);
        let saved_masked_group_reach = std::mem::take(&mut self.masked_group_reach);
        let saved_ignore_nested_blurs = self.ignore_nested_blurs;
        let saved_preview_mode = self.preview_mode;
        let saved_tilt_stop = self.tilt_stop.replace(*id);

        // Reset focus mode so all shapes in the export tree are rendered.
        // Without this, leftover focus_mode state from the workspace could
        // cause shapes (and their background blur) to be skipped.
        self.focus_mode.clear();

        self.surfaces
            .canvas(target_surface)
            .clear(format.clear_color());

        if tree.len() != 0 {
            let Some(shape) = tree.get(id) else {
                // FIXME
                return Ok((Vec::new(), 0, 0));
            };
            self.nested_fills.push(shape.inherited_fills(tree));
            let mut extrect = shape.extrect(tree, scale);
            self.export_context = Some((extrect, scale));
            let margins = self.surfaces.margins;
            extrect.offset((margins.width as f32 / scale, margins.height as f32 / scale));

            self.surfaces.resize_export_surface(scale, extrect);
            self.render_area = extrect;
            self.render_area_with_margins = extrect;
            self.surfaces.update_render_context(extrect, scale);

            // `resize_export_surface` swaps in a brand-new (zeroed, i.e.
            // transparent) surface whenever the dimensions change, discarding
            // the clear above — so an opaque backdrop has to be laid down again
            // here, after the resize.
            if let Some(background) = format.opaque_background() {
                self.surfaces.canvas(target_surface).clear(background);
            }

            self.pending_nodes.push(NodeRenderState {
                id: *id,
                visited_children: false,
                clip_bounds: None,
                visited_mask: false,
                mask: None,
                flattened: false,
            });
            self.render_shape_tree_partial_uncached(tree, timestamp, false, true)?;
        }

        // Clear export context so get_scale() returns to workspace zoom.
        self.export_context = None;

        self.surfaces.flush_and_submit(target_surface);

        let (data, width, height) = if format == raster::RasterFormat::Framebuffer {
            self.export_framebuffer(target_surface)
        } else {
            let image = self.surfaces.snapshot(target_surface);
            let data = format
                .image_bytes(&image, &mut get_gpu_state().context)
                .unwrap_or_else(|| panic!("{format:?} encode failed"));
            let skia::ISize { width, height } = image.dimensions();
            (data, width, height)
        };

        // Restore the workspace render state.
        self.focus_mode = saved_focus_mode;
        self.export_context = saved_export_context;
        self.render_area = saved_render_area;
        self.render_area_with_margins = saved_render_area_with_margins;
        self.current_tile = saved_current_tile;
        self.pending_nodes = saved_pending_nodes;
        self.nested_fills = saved_nested_fills;
        self.nested_blurs = saved_nested_blurs;
        self.nested_shadows = saved_nested_shadows;
        self.masked_group_reach = saved_masked_group_reach;
        self.ignore_nested_blurs = saved_ignore_nested_blurs;
        self.preview_mode = saved_preview_mode;
        self.tilt_stop = saved_tilt_stop;
        self.tilt_projections.clear();
        self.holds_three_d.clear();
        self.unit_distances.clear();
        self.scene.clear();

        // Restore render-surface transforms for the workspace context.
        // If we have a current tile, restore its tile render context; otherwise
        // fall back to restoring the previous render_area (may be empty).
        let workspace_scale = self.get_scale();
        if let Some(tile) = self.current_tile {
            self.update_render_context(tile);
        } else if !self.render_area.is_empty() {
            self.surfaces
                .update_render_context(self.render_area, workspace_scale);
        }

        Ok((data, width, height))
    }

    /// The framebuffer the picture of `target_surface` lies in, for the
    /// page to read itself (`RasterFormat::Framebuffer`): its GL name, 4
    /// bytes little-endian (0 without one), and the size of the surface.
    /// It holds its rows bottom first, premultiplied.
    fn export_framebuffer(&mut self, target_surface: SurfaceId) -> (Vec<u8>, i32, i32) {
        let surface = self.surfaces.get_mut(target_surface);
        let (width, height) = (surface.width(), surface.height());
        let fbo = skia::gpu::surfaces::get_backend_render_target(
            surface,
            skia::surface::BackendHandleAccess::FlushRead,
        )
        .and_then(|target| target.gl_framebuffer_info())
        .map_or(0, |info| info.fboid);
        (fbo.to_le_bytes().to_vec(), width, height)
    }

    /// Anchor the progressive render budget to wall-clock now when the
    /// caller-provided timestamp is unusable:
    /// - Frontend sometimes passes `0` (finalize-view / debounced zoom-end).
    /// - rAF may hand a timestamp that is already older than the budget when
    ///   the handler runs late. Using that stamp made `should_stop_rendering`
    ///   yield after a few nodes with ~0ms of real work.
    #[inline]
    fn render_budget_start(&self, timestamp: i32) -> i32 {
        let now = performance::get_time();
        if timestamp <= 0 {
            return now;
        }
        if now - timestamp > self.options.max_blocking_time_ms {
            return now;
        }
        timestamp
    }

    #[inline]
    pub fn should_stop_rendering(&self, iteration: i32, timestamp: i32) -> bool {
        if iteration % self.options.node_batch_threshold != 0 {
            return false;
        }
        if performance::get_time() - timestamp <= self.options.max_blocking_time_ms {
            return false;
        }

        // During interactive shape transforms we must complete every
        // visible tile in a single rAF so the user never sees tiles
        // popping in sequentially. Only yield once all visible work is
        // done and we are processing the interest-area pre-render.
        if self.options.is_interactive_transform() {
            if let Some(tile) = self.current_tile {
                if self.tile_viewbox.is_visible(&tile) {
                    return false;
                }
            }
        }

        true
    }

    /// Soft-drain GPU command buffers during progressive tile walks.
    /// Release packs far more cheap Current draws (e.g. fills_none paths) into
    /// one Partial than debug; flushing only at Partial end then stalls. Call
    /// periodically so each flush stays small. Full present still submits.
    #[inline]
    fn drain_partial_gpu_soft() {
        crate::get_gpu_state().context.flush(None);
    }

    /// Gating for the masked-group layer filter: its shadows follow the
    /// container drop-shadow rules, its blur follows fast mode.
    #[inline]
    pub(crate) fn masked_group_layer_skips(&self) -> (bool, bool) {
        (self.should_skip_drop_shadows(), self.options.is_fast_mode())
    }

    /// Skip all drop/inner shadows in fast mode, or when even a large design-space
    /// shadow would be subpixel. Otherwise filter per shadow via
    /// [`Shadow::is_perceptible_at_scale_for`] (stricter for recursive shapes).
    #[inline]
    pub(crate) fn should_skip_drop_shadows(&self) -> bool {
        if self.options.is_fast_mode() {
            return true;
        }
        let scale = self.get_scale();
        scale * crate::shapes::DROP_SHADOW_LARGE_DESIGN_PX
            < crate::shapes::DROP_SHADOW_MIN_DEVICE_PX
    }

    #[inline]
    /// Whether `element`, which shows through `projection`, draws as an
    /// image of it (see `draw_plane`): while modifiers play (a playback, a
    /// drag), a group of a 3D space that its own tilt, depth or camera takes
    /// out of the plane, not a 3D space itself, with nothing that needs the
    /// layers it holds (a mask, a blur, shadows, a background blur, a blend).
    fn plane_eligible(&self, element: &Shape, tree: ShapesPoolRef) -> bool {
        self.options.is_interactive_transform()
            && self.flat_plane.is_none()
            && !self.options.is_debug_visible()
            && matches!(element.shape_type, Type::Group(g) if !g.masked)
            && !element.children.is_empty()
            && !element.is_space_node(tree)
            && element.blur.is_none_or(|b| b.hidden || b.value <= 0.0)
            && element
                .background_blur
                .is_none_or(|b| b.hidden || b.value <= 0.0)
            && element.shadows.iter().all(|s| s.hidden())
            && element.blend_mode().0 == skia::BlendMode::SrcOver
            && element.opacity() > 0.0
            && element.tilt_matrix(tree).is_some()
    }

    /// Whether a layer `element` holds, as deep as they go, leaves its plane:
    /// one tilted, in depth, or a text whose units turn in 3D. An image of
    /// it would show them flat, their light and depth cues lost, and keep
    /// them as they were when they or the perspective of their board change
    /// (see `draw_plane`). Once a pass for each group.
    fn holds_three_d(&mut self, element: &Shape, tree: ShapesPoolRef) -> bool {
        holds_three_d(&mut self.holds_three_d, element, tree)
    }

    /// What the flat layer `element` shows in the page: what it holds, as
    /// it rests in its plane.
    fn plane_bounds(element: &Shape, tree: ShapesPoolRef, scale: f32) -> Option<Rect> {
        element
            .children_ids_iter(false)
            .filter_map(|id| tree.get(id))
            .map(|child| child.extrect(tree, scale))
            .reduce(|mut a, b| {
                a.join(b);
                a
            })
            .filter(|r| !r.is_empty())
    }

    /// Draws `element`, a flat layer of a 3D space (see `plane_eligible`),
    /// as an image of it through `projection`: rendered once flat at the
    /// scale its projection needs (again where it needs more), its light as
    /// a colour filter, one draw instead of a layer with all it holds (a
    /// render pass of the GPU and text laid out each). False when it draws
    /// as it is: not eligible, reaching the viewer, over the budget, or out
    /// of renders this frame.
    fn draw_plane(
        &mut self,
        element: &Shape,
        tree: ShapesPoolRef,
        projection: &Matrix,
        clip_bounds: Option<&ClipStack>,
        target_surface: SurfaceId,
    ) -> Result<bool> {
        if !self.plane_eligible(element, tree) || self.holds_three_d(element, tree) {
            return Ok(false);
        }
        let render_scale = self.get_scale();
        let Some(bounds) = Self::plane_bounds(element, tree, render_scale) else {
            return Ok(false);
        };
        let Some(needed) = planes::needed_scale(projection, &bounds, render_scale) else {
            return Ok(false);
        };
        let longest = bounds.width().max(bounds.height());
        let most = planes::MAX_SIDE / longest;
        let needed = needed.min(most);
        // its extrect can come out a little apart from render to render (the
        // pool keeps the first of the scales asked for); fast mode leaves out
        // the shadows and blurs of what it holds
        let fast = self.options.is_fast_mode();
        let fresh = self.planes.get(&element.id).is_some_and(|p| {
            planes::near(&p.bounds, &bounds) && p.scale >= needed * 0.9 && p.fast == fast
        });
        if !fresh {
            // rendered once the frame is presented (see
            // `render_pending_planes`); meanwhile the image it has, a little
            // blurred where it comes nearer, or what it holds as it is
            self.planes
                .ask(element.id, bounds, planes::stepped(needed).min(most));
            if !self.planes.get(&element.id).is_some_and(|p| p.fast == fast) {
                return Ok(false);
            }
        }
        self.planes.drawn(&element.id);
        let Some(plane) = self.planes.get(&element.id) else {
            return Ok(false);
        };
        let image = plane.image.clone();
        let dst = plane.bounds;
        // what it shows of its image: no more than it holds (the last column
        // and row of pixels hold the edge of what it shows, part of them or
        // nothing, and drawn next to another layer, a line showed between)
        let src = skia::Rect::from_wh(
            (dst.width() * plane.scale).min(image.width() as f32),
            (dst.height() * plane.scale).min(image.height() as f32),
        );
        // its light: its own, or the one it passes to what it holds
        let shade = element
            .scene_shade
            .or_else(|| self.scene.passed_of(&element.id))
            .unwrap_or(1.0);
        let mut paint = skia::Paint::default();
        // edges as those of the shapes it holds (see `render_shape`)
        paint.set_anti_alias(!self.options.is_fast_mode());
        paint.set_alpha_f(element.opacity());
        if (shade - 1.0).abs() > 1e-4 {
            let mut shaded = element.clone();
            shaded.scene_shade = Some(shade);
            paint.set_color_filter(scene_shade_filter(&shaded));
        }
        let translation = self
            .surfaces
            .get_render_context_translation(self.render_area, render_scale);
        self.surfaces.apply_mut(target_surface as u32, |s| {
            let canvas = s.canvas();
            canvas.save();
            canvas.scale((render_scale, render_scale));
            canvas.translate(translation);
        });
        if let Some(clips) = clip_bounds {
            self.apply_clip_stack_to_surfaces(clips, target_surface as u32, render_scale, None);
        }
        let sampling = skia::SamplingOptions::new(skia::FilterMode::Linear, skia::MipmapMode::None);
        let canvas = self.surfaces.canvas_and_mark_dirty(target_surface);
        canvas.concat(projection);
        canvas.draw_image_rect_with_sampling_options(
            &image,
            Some((&src, skia::canvas::SrcRectConstraint::Strict)),
            dst,
            sampling,
            &paint,
        );
        canvas.restore();
        Ok(true)
    }

    /// Renders the images of the flat layers the frame asked for (see
    /// `draw_plane`) once it is presented, each into a texture of its own,
    /// for the next frame to draw: rendered in the middle of the frame, each
    /// split its render pass on the GPU, which a GPU that renders by tiles
    /// (Apple's) stores and loads again whole each time (512 of them took
    /// the first frame of a playback of the coffee aisle 470 ms).
    pub fn render_pending_planes(&mut self, tree: ShapesPoolRef, timestamp: i32) -> Result<()> {
        let pending = self.planes.take_pending();
        if pending.is_empty() {
            return Ok(());
        }
        let fast = self.options.is_fast_mode();
        let frame = self.planes.frame;
        for planes::PendingPlane { id, bounds, scale } in pending {
            let pixels =
                ((bounds.width() * scale).ceil() * (bounds.height() * scale).ceil()) as f64;
            if !self.planes.make_room(&id, pixels) {
                continue;
            }
            if let Some(image) = self.render_plane_image(&id, tree, bounds, scale, timestamp)? {
                self.planes.insert(
                    id,
                    planes::Plane {
                        image,
                        bounds,
                        scale,
                        fast,
                        drawn: frame,
                    },
                );
            }
        }
        // for the GPU to work on them until the next frame
        get_gpu_state().context.flush_and_submit();
        Ok(())
    }

    /// `id` rendered flat into an image of `bounds` at `scale` (see
    /// `draw_plane`), as `render_shape_pixels` renders a shape: the render
    /// of the frame it is in goes on after it as it was.
    fn render_plane_image(
        &mut self,
        id: &Uuid,
        tree: ShapesPoolRef,
        bounds: Rect,
        scale: f32,
        timestamp: i32,
    ) -> Result<Option<skia::Image>> {
        let target_surface = SurfaceId::Export;
        let Some(shape) = tree.get(id) else {
            return Ok(None);
        };
        let saved_focus_mode = self.focus_mode.clone();
        let saved_export_context = self.export_context;
        let saved_render_area = self.render_area;
        let saved_render_area_with_margins = self.render_area_with_margins;
        let saved_current_tile = self.current_tile;
        let saved_pending_nodes = std::mem::take(&mut self.pending_nodes);
        let saved_nested_fills = std::mem::take(&mut self.nested_fills);
        let saved_nested_blurs = std::mem::take(&mut self.nested_blurs);
        let saved_nested_shadows = std::mem::take(&mut self.nested_shadows);
        let saved_masked_group_reach = std::mem::take(&mut self.masked_group_reach);
        let saved_ignore_nested_blurs = self.ignore_nested_blurs;
        let saved_preview_mode = self.preview_mode;
        let saved_tilt_projections = std::mem::take(&mut self.tilt_projections);
        let saved_unit_distances = std::mem::take(&mut self.unit_distances);
        let saved_scene = std::mem::take(&mut self.scene);
        self.flat_plane = Some(*id);
        self.focus_mode.clear();

        self.nested_fills.push(shape.inherited_fills(tree));
        let mut area = bounds;
        self.export_context = Some((area, scale));
        let margins = self.surfaces.margins;
        area.offset((margins.width as f32 / scale, margins.height as f32 / scale));
        self.surfaces.resize_export_surface(scale, area);
        self.surfaces
            .canvas(target_surface)
            .clear(skia::Color::TRANSPARENT);
        self.render_area = area;
        self.render_area_with_margins = area;
        self.surfaces.update_render_context(area, scale);
        self.pending_nodes.push(NodeRenderState {
            id: *id,
            visited_children: false,
            clip_bounds: None,
            visited_mask: false,
            mask: None,
            flattened: false,
        });
        let rendered = self.render_shape_tree_partial_uncached(tree, timestamp, false, true);
        self.export_context = None;
        let image = rendered
            .is_ok()
            .then(|| self.surfaces.snapshot(target_surface));

        self.flat_plane = None;
        self.focus_mode = saved_focus_mode;
        self.export_context = saved_export_context;
        self.render_area = saved_render_area;
        self.render_area_with_margins = saved_render_area_with_margins;
        self.current_tile = saved_current_tile;
        self.pending_nodes = saved_pending_nodes;
        self.nested_fills = saved_nested_fills;
        self.nested_blurs = saved_nested_blurs;
        self.nested_shadows = saved_nested_shadows;
        self.masked_group_reach = saved_masked_group_reach;
        self.ignore_nested_blurs = saved_ignore_nested_blurs;
        self.preview_mode = saved_preview_mode;
        self.tilt_projections = saved_tilt_projections;
        self.unit_distances = saved_unit_distances;
        self.scene = saved_scene;
        let workspace_scale = self.get_scale();
        if let Some(tile) = self.current_tile {
            self.update_render_context(tile);
        } else if !self.render_area.is_empty() {
            self.surfaces
                .update_render_context(self.render_area, workspace_scale);
        }
        rendered?;
        Ok(image)
    }

    fn clip_target_surface_to_stack(
        &mut self,
        clips: &ClipStack,
        target_surface: SurfaceId,
        scale: f32,
        antialias: bool,
    ) {
        let translation = self
            .surfaces
            .get_render_context_translation(self.render_area, scale);

        for (bounds, corners, transform) in clips.iter() {
            let mut total_matrix = Matrix::new_identity();
            if target_surface == SurfaceId::Export {
                let Some((export_rect, export_scale)) = self.export_context else {
                    continue;
                };
                total_matrix.pre_scale((export_scale, export_scale), None);
                total_matrix.pre_translate((-export_rect.x(), -export_rect.y()));
            } else {
                total_matrix.pre_scale((scale, scale), None);
                total_matrix.pre_translate((translation.0, translation.1));
            }
            total_matrix.pre_concat(transform);

            let canvas = self.surfaces.canvas(target_surface);
            canvas.concat(&total_matrix);
            if let Some(cut) = cut_clip_path(bounds, transform) {
                canvas.clip_path(&cut, skia::ClipOp::Intersect, antialias);
            } else if let Some(corners) = corners {
                let rrect = RRect::new_rect_radii(*bounds, corners);
                canvas.clip_rrect(rrect, skia::ClipOp::Intersect, antialias);
            } else {
                canvas.clip_rect(*bounds, skia::ClipOp::Intersect, antialias);
            }
            self.surfaces
                .canvas(target_surface)
                .concat(&total_matrix.invert().unwrap_or_default());
        }
    }

    pub fn render_shape_enter(
        &mut self,
        element: &Shape,
        mask: Option<MaskMode>,
        clip_bounds: Option<&ClipStack>,
        target_surface: SurfaceId,
    ) {
        // Masked groups needs two rendering passes, the first one rendering
        // the content and the second one rendering the mask so we need to do
        // an extra save_layer to keep all the masked group separate from
        // other already drawn elements.
        if let Type::Group(group) = element.shape_type {
            let fills = &element.fills;
            self.nested_fills.push(fills.to_vec());

            // A masked group's own shadows are applied to the masked result by
            // the layer filter below, so descendants must not inherit them.
            if group.masked {
                self.nested_shadows.push(Vec::new());
            } else {
                self.nested_shadows.push(element.shadows.to_vec());
            }

            if group.masked {
                let reach = self.masked_group_reach.last().copied().unwrap_or(0.0)
                    + element.masked_group_filter_reach();
                self.masked_group_reach.push(reach);

                // A masked group's blur and shadows are applied as a single
                // image filter over the whole masked result.
                let scale = self.get_scale();
                let (skip_shadows, skip_blur) = self.masked_group_layer_skips();
                let filter = element.masked_group_layer_filter(scale, skip_shadows, skip_blur);

                // Unconditional: `render_shape_exit` runs on a later walker pass
                // and restores this from the shape type alone. Gating it on the
                // filter would let fast mode or zoom change in between and leave
                // the save stack (and its clip) unbalanced.
                self.surfaces.canvas(target_surface).save();
                if filter.is_some() {
                    if let Some(clips) = clip_bounds {
                        let antialias = !self.options.is_fast_mode()
                            && element
                                .should_use_antialias(scale, self.options.antialias_threshold);
                        self.clip_target_surface_to_stack(clips, target_surface, scale, antialias);
                    }
                }

                let paint = masked_group_layer_paint(element, filter);
                let layer_rec = skia::canvas::SaveLayerRec::default().paint(&paint);
                self.surfaces.canvas(target_surface).save_layer(&layer_rec);
            }
        }

        if let Type::Frame(_) = element.shape_type {
            self.nested_fills.push(Vec::new());
        }

        // When we're rendering the mask shape we need to set a special blend mode
        // called 'destination-in' that keeps the drawn content within the mask,
        // or 'destination-out', out of it, by its brightness for a luma mask
        // (see `MaskMode::paint`).
        // @see https://skia.org/docs/user/api/skblendmode_overview/
        if let Some(mode) = mask {
            let mask_paint = mode.paint();
            let mask_rec = skia::canvas::SaveLayerRec::default().paint(&mask_paint);
            self.surfaces.canvas(target_surface).save_layer(&mask_rec);
        }

        // Only create save_layer if actually needed
        // For simple shapes with default opacity and blend mode, skip expensive save_layer
        // Groups with masks need a layer to properly handle the mask rendering
        let needs_layer = element.needs_layer();

        if needs_layer {
            let mut paint = shape_layer_paint(element);

            // Skip frame-level blur in fast mode (pan/zoom).
            if !self.options.is_fast_mode() {
                if let Some(frame_blur) = Self::frame_clip_layer_blur(element) {
                    let scale = self.get_scale();
                    let sigma = radius_to_sigma(frame_blur.value * scale);
                    if let Some(filter) =
                        skia::image_filters::blur((sigma, sigma), None, None, None)
                    {
                        paint.set_image_filter(filter);
                    }
                }
            }

            let layer_rec = skia::canvas::SaveLayerRec::default().paint(&paint);
            self.surfaces.canvas(target_surface).save_layer(&layer_rec);
        }
    }

    #[inline]
    pub fn render_shape_exit(
        &mut self,
        element: &Shape,
        visited_mask: bool,
        clip_bounds: Option<ClipStack>,
        target_surface: SurfaceId,
    ) -> Result<()> {
        if visited_mask {
            // Because masked groups needs two rendering passes (first drawing
            // the content and then drawing the mask), we need to do an
            // extra restore.
            if let Type::Group(group) = element.shape_type {
                if group.masked {
                    self.surfaces.canvas(target_surface).restore();
                }
            }
        } else {
            // !visited_mask
            // Pairs with the layer the walker opens for a plain group's inner
            // shadows, inside the group's own opacity layer closed below.
            close_group_inner_shadow_layer(self.surfaces.canvas(target_surface), element);

            if let Type::Group(group) = element.shape_type {
                // When we're dealing with masked groups we need to
                // do a separate extra step to draw the mask (the last
                // element of a masked group) and blend (using
                // the blend mode 'destination-in') the content
                // of the group and the mask.
                if group.masked {
                    self.masked_group_reach.pop();
                    self.pending_nodes.push(NodeRenderState {
                        id: element.id,
                        visited_children: true,
                        clip_bounds: None,
                        visited_mask: true,
                        mask: None,
                        flattened: false,
                    });
                    if let Some(&mask_id) = element.mask_id() {
                        self.pending_nodes.push(NodeRenderState {
                            id: mask_id,
                            visited_children: false,
                            clip_bounds: None,
                            visited_mask: false,
                            mask: Some(group.mask_mode),
                            flattened: false,
                        });
                    }
                }
            }
        }

        if exit_pops_nested_stacks(element, visited_mask) {
            match element.shape_type {
                Type::Frame(_) | Type::Group(_) => {
                    self.nested_fills.pop();
                    self.nested_blurs.pop();
                    self.nested_shadows.pop();
                }
                _ => {}
            }
        }

        // Skip when focus mode excludes this subtree (the focus scope closes after this,
        // so is_active() still reflects this element's focus state here).
        let needs_exit_strokes = self.focus_mode.is_active()
            && exit_draws_strokes_over_children(element, visited_mask)
            && exit_has_strokes(element);

        if needs_exit_strokes {
            let mut element_strokes: Cow<Shape> = Cow::Borrowed(element);
            element_strokes.to_mut().clear_fills();
            element_strokes.to_mut().clear_shadows();
            element_strokes.to_mut().clip_content = false;

            // For non-clipped frames, non-inner strokes were already rendered inline.
            if !element.clip() {
                let is_open = element.is_open();
                element_strokes
                    .to_mut()
                    .strokes
                    .retain(|s| s.render_kind(is_open) == StrokeKind::Inner);
            }

            // Frame blur is applied at the save_layer level - avoid double blur on the stroke paint
            if Self::frame_clip_layer_blur(element).is_some() {
                element_strokes.to_mut().set_blur(None);
            }
            self.render_shape(
                &element_strokes,
                clip_bounds,
                SurfaceId::Fills,
                SurfaceId::Strokes,
                SurfaceId::InnerShadows,
                SurfaceId::TextDropShadows,
                true,
                None,
                None,
                None,
                target_surface,
                false,
            )?;
        }

        // Only restore if we created a layer (optimization for simple shapes)
        // Groups with masks need restore to properly handle the mask rendering
        let needs_layer = element.needs_layer();

        if needs_layer {
            self.surfaces.canvas(target_surface).restore();
        }

        // Pairs with the unconditional `save()` `render_shape_enter` does for a
        // masked group. Keyed on the shape alone so it cannot disagree with the
        // enter side, which runs on an earlier walker pass.
        if visited_mask && element.is_masked_group() {
            self.surfaces.canvas(target_surface).restore();
        }

        if exit_closes_focus_scope(element, visited_mask) {
            self.focus_mode.exit(&element.id);
        }
        Ok(())
    }

    pub fn get_current_tile_bounds(&mut self) -> Result<Rect> {
        let tile = self
            .current_tile
            .ok_or(Error::CriticalError("Current tile not found".to_string()))?;
        let offset = self.viewbox.get_offset();
        Ok(tile.get_rect_with_offset(&offset))
    }

    pub fn get_rect_bounds(&mut self, rect: skia::Rect) -> Rect {
        let scale = self.get_scale();
        let offset_x = self.viewbox.area.left * scale;
        let offset_y = self.viewbox.area.top * scale;
        Rect::from_xywh(
            (rect.left * scale) - offset_x,
            (rect.top * scale) - offset_y,
            rect.width() * scale,
            rect.height() * scale,
        )
    }

    pub fn get_shape_selrect_bounds(&mut self, shape: &Shape) -> Rect {
        let rect = shape.selrect();
        self.get_rect_bounds(rect)
    }

    pub fn get_shape_extrect_bounds(&mut self, shape: &Shape, tree: ShapesPoolRef) -> Rect {
        let scale = self.get_scale();
        let rect = self.get_cached_extrect(shape, tree, scale);
        self.get_rect_bounds(rect)
    }

    pub fn get_aligned_tile_bounds(&mut self, tile: tiles::Tile) -> Rect {
        let scale = self.get_scale();
        let start_tile_x =
            (self.viewbox.area.left * scale / tiles::TILE_SIZE).floor() * tiles::TILE_SIZE;
        let start_tile_y =
            (self.viewbox.area.top * scale / tiles::TILE_SIZE).floor() * tiles::TILE_SIZE;
        Rect::from_xywh(
            (tile.x() as f32 * tiles::TILE_SIZE) - start_tile_x,
            (tile.y() as f32 * tiles::TILE_SIZE) - start_tile_y,
            tiles::TILE_SIZE,
            tiles::TILE_SIZE,
        )
    }

    // Returns the bounds of the current tile relative to the viewbox,
    // aligned to the nearest tile grid origin.
    //
    // Unlike `get_current_tile_bounds`, which calculates bounds using the exact
    // scaled offset of the viewbox, this method snaps the origin to the nearest
    // lower multiple of `TILE_SIZE`. This ensures the tile bounds are aligned
    // with the global tile grid, which is useful for rendering tiles in a
    /// consistent and predictable layout.
    pub fn get_current_aligned_tile_bounds(&mut self) -> Result<Rect> {
        Ok(self.get_aligned_tile_bounds(
            self.current_tile
                .ok_or(Error::CriticalError("Current tile not found".to_string()))?,
        ))
    }

    /// Renders descendant silhouettes into the current drop-shadow layer.
    #[allow(clippy::too_many_arguments)]
    fn render_drop_shadow_child_silhouettes(
        &mut self,
        element: &Shape,
        tree: ShapesPoolRef,
        shadow: &Shadow,
        scale: f32,
        inherited_layer_blur: Option<Blur>,
        node_render_state: &NodeRenderState,
        target_surface: SurfaceId,
    ) -> Result<()> {
        if matches!(element.shape_type, Type::Bool(_)) {
            return Ok(());
        }

        let shadow_children = if element.is_recursive() {
            get_simplified_children(tree, element)
        } else {
            Vec::new()
        };

        for shadow_shape_id in shadow_children.iter() {
            let Some(shadow_shape) = tree.get(shadow_shape_id) else {
                continue;
            };
            if shadow_shape.hidden {
                continue;
            }

            let nested_clip_bounds = node_render_state.get_nested_shadow_clip_bounds(
                element,
                shadow,
                self.cached_tilt_projection(&element.id).as_ref(),
            );
            self.tilt_projection(shadow_shape, tree);

            if !matches!(shadow_shape.shape_type, Type::Text(_)) {
                self.render_drop_black_shadow(
                    shadow_shape,
                    tree,
                    &shadow_shape.extrect(tree, scale),
                    shadow,
                    nested_clip_bounds,
                    scale,
                    inherited_layer_blur,
                    target_surface,
                    false,
                )?;
            } else {
                let paint = skia::Paint::default();
                let layer_rec = skia::canvas::SaveLayerRec::default().paint(&paint);
                self.surfaces
                    .canvas(SurfaceId::DropShadows)
                    .save_layer(&layer_rec);

                let mut transformed_shadow: Cow<Shadow> = Cow::Borrowed(shadow);
                transformed_shadow.to_mut().color = skia::Color::BLACK;
                transformed_shadow.to_mut().blur = transformed_shadow.blur;
                transformed_shadow.to_mut().spread = transformed_shadow.spread;

                let mut new_shadow_paint = skia::Paint::default();
                new_shadow_paint.set_image_filter(transformed_shadow.get_drop_shadow_filter());
                new_shadow_paint.set_blend_mode(skia::BlendMode::SrcOver);

                self.with_nested_blurs_suppressed(|state| {
                    state.render_shape(
                        shadow_shape,
                        nested_clip_bounds,
                        SurfaceId::DropShadows,
                        SurfaceId::DropShadows,
                        SurfaceId::DropShadows,
                        SurfaceId::DropShadows,
                        true,
                        None,
                        Some(vec![new_shadow_paint.clone()]),
                        None,
                        target_surface,
                        false,
                    )
                })?;
                self.surfaces.canvas(SurfaceId::DropShadows).restore();
            }
        }

        Ok(())
    }

    /// Renders the masked silhouette of a masked group into the current
    /// drop-shadow layer.
    ///
    /// The mask is applied to the flat silhouettes *before* the offset, blur and
    /// spread: blurring each child first and then cutting the result against an
    /// unshifted mask would trim the shadow along the wrong edge.
    fn render_masked_group_black_shadow(
        &mut self,
        shape: &Shape,
        shape_bounds: &Rect,
        shadow: &Shadow,
        clip_bounds: Option<ClipStack>,
        pass: SilhouettePass,
    ) -> Result<()> {
        let mut black_shadow: Cow<Shadow> = Cow::Borrowed(shadow);
        black_shadow.to_mut().color = skia::Color::BLACK;
        let Some(drop_filter) = black_shadow.get_drop_shadow_filter() else {
            return Ok(());
        };

        // Early cull, mirroring `render_drop_black_shadow`.
        let bounds = drop_filter.compute_fast_bounds(*shape_bounds);
        if !bounds.intersects(self.render_area_with_margins)
            && pass.target_surface != SurfaceId::Export
        {
            return Ok(());
        }

        // Size the layer to the silhouette plus everything the shadow reaches.
        // Left unbounded, Skia falls back to the clip — the tile-sized
        // `DropShadows` surface — and a wide blur gets cut at the tile edge.
        // The union keeps the source geometry inside the layer as well.
        let mut layer_bounds = bounds;
        layer_bounds.join(*shape_bounds);

        let mut shadow_paint = skia::Paint::default();
        shadow_paint.set_image_filter(drop_filter);
        let shadow_rec = skia::canvas::SaveLayerRec::default()
            .bounds(&layer_bounds)
            .paint(&shadow_paint);
        self.surfaces
            .canvas(SurfaceId::DropShadows)
            .save_layer(&shadow_rec);

        self.render_masked_group_silhouette(shape, clip_bounds, pass)?;

        self.surfaces.canvas(SurfaceId::DropShadows).restore();

        Ok(())
    }

    /// Draws the mask-trimmed silhouette of a masked group, flat black, on the
    /// drop-shadow surface.
    ///
    /// The mask is composited here rather than by the caller so the offset,
    /// blur and spread always land on the trimmed result: blurring the content
    /// first and then cutting it against an unshifted mask would trim the
    /// shadow along the wrong edge.
    fn render_masked_group_silhouette(
        &mut self,
        shape: &Shape,
        clip_bounds: Option<ClipStack>,
        pass: SilhouettePass,
    ) -> Result<()> {
        let Some(mask_shape) = shape.mask_id().and_then(|id| pass.tree.get(id)) else {
            return Ok(());
        };

        // `children_ids_iter` already excludes the mask for a masked group.
        let content_ids: Vec<Uuid> = shape.children_ids_iter(false).copied().collect();
        if content_ids.is_empty() || mask_shape.hidden {
            return Ok(());
        }

        // The masked group's children are clipped by the group itself before
        // anything below it applies.
        let projection = self.tilt_projection(shape, pass.tree);
        let children_clip_bounds =
            NodeRenderState::append_child_clip(shape, clip_bounds, None, None, projection.as_ref());

        for content_id in content_ids {
            let Some(content) = pass.tree.get(&content_id) else {
                continue;
            };
            if content.hidden {
                continue;
            }
            self.render_black_silhouette_subtree(content, children_clip_bounds.clone(), pass)?;
        }

        // The silhouette is black: a luma mask keeps it as an alpha one
        // would, where it is or is not.
        let inverted = shape.mask_mode().is_some_and(|mode| mode.inverted());
        let mut mask_paint = skia::Paint::default();
        mask_paint.set_blend_mode(if inverted {
            skia::BlendMode::DstOut
        } else {
            skia::BlendMode::DstIn
        });
        let mask_rec = skia::canvas::SaveLayerRec::default().paint(&mask_paint);
        self.surfaces
            .canvas(SurfaceId::DropShadows)
            .save_layer(&mask_rec);

        self.render_black_silhouette_subtree(mask_shape, children_clip_bounds, pass)?;

        self.surfaces.canvas(SurfaceId::DropShadows).restore();

        Ok(())
    }

    /// Draws `shape` and its descendants as a flat black silhouette on the
    /// drop-shadow surface: a shadow with no offset, blur or spread turns
    /// [`Self::render_drop_black_shadow`] into a plain silhouette pass.
    fn render_black_silhouette_subtree(
        &mut self,
        shape: &Shape,
        clip_bounds: Option<ClipStack>,
        pass: SilhouettePass,
    ) -> Result<()> {
        // Already the trimmed silhouette of its own subtree, and the caller's
        // layer carries the shadow — no second filter layer for a nested one.
        if shape.is_masked_group() {
            return self.render_masked_group_silhouette(shape, clip_bounds, pass);
        }

        let flat = Shadow::new(
            skia::Color::BLACK,
            0.0,
            0.0,
            (0.0, 0.0),
            crate::shapes::ShadowStyle::Drop,
            false,
        );

        self.tilt_projection(shape, pass.tree);
        self.render_drop_black_shadow(
            shape,
            pass.tree,
            &shape.extrect(pass.tree, pass.scale),
            &flat,
            clip_bounds.clone(),
            pass.scale,
            pass.extra_layer_blur,
            pass.target_surface,
            false,
        )?;

        if !shape.is_recursive() {
            return Ok(());
        }

        // Descendants of a clipping container are invisible outside it, so they
        // must not widen the silhouette either.
        let projection = self.tilt_projection(shape, pass.tree);
        let children_clip_bounds =
            NodeRenderState::append_child_clip(shape, clip_bounds, None, None, projection.as_ref());

        for child_id in get_simplified_children(pass.tree, shape) {
            let Some(child) = pass.tree.get(&child_id) else {
                continue;
            };
            if child.hidden {
                continue;
            }
            self.render_black_silhouette_subtree(child, children_clip_bounds.clone(), pass)?;
        }

        Ok(())
    }

    /// Renders a drop shadow effect for the given shape.
    ///
    /// Creates a black shadow by converting the original shadow color to black,
    /// scaling the blur radius, and rendering the shape with the shadow offset applied.
    /// `own_shadow`, the shadow of `shape` itself, which the caller composites
    /// under the clip of its containers: it may be the one kept from an earlier
    /// render (see `shadows::MovingShadowCache`). A silhouette of a shape in
    /// another one's shadow is cut by `clip_bounds` as it draws.
    #[allow(clippy::too_many_arguments)]
    fn render_drop_black_shadow(
        &mut self,
        shape: &Shape,
        tree: ShapesPoolRef,
        shape_bounds: &Rect,
        shadow: &Shadow,
        clip_bounds: Option<ClipStack>,
        scale: f32,
        extra_layer_blur: Option<Blur>,
        target_surface: SurfaceId,
        own_shadow: bool,
    ) -> Result<()> {
        // A group has no geometry of its own, so a masked group would
        // contribute nothing here. Draw its masked silhouette instead.
        if shape.is_masked_group() {
            let pass = SilhouettePass {
                tree,
                scale,
                extra_layer_blur,
                target_surface,
            };
            return self.render_masked_group_black_shadow(
                shape,
                shape_bounds,
                shadow,
                clip_bounds,
                pass,
            );
        }

        let mut transformed_shadow: Cow<Shadow> = Cow::Borrowed(shadow);
        transformed_shadow.to_mut().offset = (0.0, 0.0);
        transformed_shadow.to_mut().color = skia::Color::BLACK;

        let mut plain_shape = Cow::Borrowed(shape);
        let combined_blur =
            Self::combine_blur_values(self.combined_layer_blur(shape.blur), extra_layer_blur);
        let blur_filter = combined_blur.and_then(|blur| {
            let sigma = blur.sigma();
            skia::image_filters::blur((sigma, sigma), None, None, None)
        });

        let use_low_zoom_path = scale <= 1.0 && combined_blur.is_none();
        let mut transform_matrix = shape.transform;
        let center = shape.center();
        // Re-center the matrix so rotations/scales happen around the shape center,
        // matching how the shape itself is rendered.
        transform_matrix.post_translate(center);
        transform_matrix.pre_translate(-center);

        // Transform the local shadow offset into world coordinates so that rotations/scales
        // applied to the shape are respected when positioning the shadow.
        let mapped = transform_matrix.map_vector((shadow.offset.0, shadow.offset.1));
        let world_offset = (mapped.x, mapped.y);

        // The opacity of fills and strokes shouldn't affect the shadow,
        // so we paint everything black with the same opacity.
        let plain_shape_mut = plain_shape.to_mut();
        plain_shape_mut.clear_fills();
        if shape.has_fills() {
            plain_shape_mut.add_fill(Fill::Solid(SolidColor(skia::Color::BLACK)));
        }

        // Reuse existing strokes and only override their fill color.
        for stroke in plain_shape_mut.strokes.iter_mut() {
            stroke.fill = Fill::Solid(SolidColor(skia::Color::BLACK));
        }

        plain_shape_mut.clear_shadows();
        plain_shape_mut.blur = None;
        plain_shape_mut.background_blur = None;

        // Shadow rendering uses a single render_shape call with no render_shape_exit,
        // so strokes must be drawn here. Disable clip_content to avoid skip_strokes
        // (which defers strokes to render_shape_exit for clipped frames).
        plain_shape_mut.clip_content = false;

        let spread_outset = if shadow.spread > 0.0 && shape.spreads_through_strokes() {
            plain_shape_mut.apply_shadow_spread(shadow.spread);
            None
        } else {
            Some(shadow.spread)
        };

        let Some(drop_filter) = transformed_shadow.get_drop_shadow_filter() else {
            return Ok(());
        };

        let mut bounds = drop_filter.compute_fast_bounds(shape_bounds);
        // Account for the shadow offset so the temporary surface fully contains the shifted blur.
        bounds.offset(world_offset);
        // A shape in a tilted layer shows where that layer's tilt takes it
        let tilted = self.cached_tilt_projection(&shape.id).is_some();
        if tilted {
            match self.tilted_bounds(shape, bounds) {
                Some(tilted_bounds) => bounds = tilted_bounds,
                None => return Ok(()),
            }
        }
        // Early cull if the shadow bounds are outside the render area.
        if !bounds.intersects(self.render_area_with_margins) && target_surface != SurfaceId::Export
        {
            return Ok(());
        }

        // A negative spread erodes the silhouette before it blurs (see
        // `Shadow::spread_erode`); a positive one grows it geometrically.
        let spread_erode = transformed_shadow.spread_erode(None);

        // blur=0 at high zoom: draw directly on DropShadows with geometric spread (no filter
        // but the erosion of a negative spread).
        if scale > 1.0 && shadow.blur <= 0.0 {
            let drop_canvas = self.surfaces.canvas(SurfaceId::DropShadows);
            if let Some(erode) = &spread_erode {
                let mut erode_paint = skia::Paint::default();
                erode_paint.set_image_filter(erode.clone());
                drop_canvas.save_layer(&skia::canvas::SaveLayerRec::default().paint(&erode_paint));
            } else {
                drop_canvas.save();
            }
            //drop_canvas.scale((scale, scale));
            //drop_canvas.translate(translation);

            self.with_nested_blurs_suppressed(|state| {
                state.render_shape(
                    &plain_shape,
                    clip_bounds,
                    SurfaceId::DropShadows,
                    SurfaceId::DropShadows,
                    SurfaceId::DropShadows,
                    SurfaceId::DropShadows,
                    false,
                    Some(shadow.offset),
                    None,
                    spread_outset,
                    target_surface,
                    false,
                )
            })?;

            self.surfaces.canvas(SurfaceId::DropShadows).restore();
            return Ok(());
        }

        // Create filter with blur only (no offset, no positive spread - handled geometrically),
        // over the erosion of a negative spread
        let blur_only_filter = if transformed_shadow.blur > 0.0 {
            let sigma = radius_to_sigma(transformed_shadow.blur);
            skia::image_filters::blur((sigma, sigma), None, spread_erode.clone(), None)
        } else {
            spread_erode.clone()
        };

        let mut shadow_paint = skia::Paint::default();
        if let Some(blur_filter) = blur_only_filter {
            shadow_paint.set_image_filter(blur_filter);
        }
        shadow_paint.set_blend_mode(skia::BlendMode::SrcOver);

        let layer_rec = skia::canvas::SaveLayerRec::default().paint(&shadow_paint);

        // A rectangle or an ellipse blurs its shadow once and moves it with
        // itself across renders (see `shadows::MovingShadowCache`), as sharp
        // as the render draws: whole, the clip of its containers cuts it as
        // it composites.
        if own_shadow && !tilted && shadows::shadow_moves_with(shape) {
            let layer_blur_value = combined_blur.map(|b| b.value).unwrap_or(0.0);
            let key = shadows::MovingShadowKey::for_shape(shape, shadow, scale, layer_blur_value);
            let anchor = shadows::shadow_anchor(shape);
            if let Some(moved) = self.moving_shadow_cache.lookup(&key) {
                shadows::blit_moved_drop_shadow(
                    &mut self.surfaces,
                    moved,
                    blur_filter.clone(),
                    anchor,
                );
                return Ok(());
            }
            let filter_result = filters::render_into_filter_surface_at(
                self,
                bounds,
                scale,
                |state, temp_surface| {
                    state.surfaces.canvas(temp_surface).save_layer(&layer_rec);
                    state.with_nested_blurs_suppressed(|state| {
                        state.render_shape(
                            &plain_shape,
                            None,
                            temp_surface,
                            temp_surface,
                            temp_surface,
                            temp_surface,
                            false,
                            Some(shadow.offset), // Offset is geometric
                            None,
                            spread_outset,
                            target_surface,
                            false,
                        )
                    })?;
                    state.surfaces.canvas(temp_surface).restore();
                    Ok(())
                },
            )?;
            if let Some((mut surface, filter_scale)) = filter_result {
                let cached =
                    shadows::CachedDropShadowFilter::new(bounds, filter_scale, &mut surface);
                let moved = self.moving_shadow_cache.store(key, cached, anchor);
                shadows::blit_moved_drop_shadow(
                    &mut self.surfaces,
                    moved,
                    blur_filter.clone(),
                    anchor,
                );
                return Ok(());
            }
        }

        // Low zoom path: use blur filter but apply offset and spread geometrically
        if use_low_zoom_path {
            let drop_canvas = self.surfaces.canvas(SurfaceId::DropShadows);
            drop_canvas.save_layer(&layer_rec);
            //drop_canvas.scale((scale, scale));
            //drop_canvas.translate(translation);

            self.with_nested_blurs_suppressed(|state| {
                state.render_shape(
                    &plain_shape,
                    clip_bounds,
                    SurfaceId::DropShadows,
                    SurfaceId::DropShadows,
                    SurfaceId::DropShadows,
                    SurfaceId::DropShadows,
                    false,
                    Some(shadow.offset), // Offset is geometric
                    None,
                    spread_outset,
                    target_surface,
                    false,
                )
            })?;

            self.surfaces.canvas(SurfaceId::DropShadows).restore();
            return Ok(());
        }

        // High zoom with blur: use render_into_filter_surface to ensure blur has enough space
        // Apply spread geometrically to avoid dilate filter rounding issues
        let layer_blur_value = combined_blur.map(|b| b.value).unwrap_or(0.0);
        let cache_key = (clip_bounds.is_none() && !tilted).then(|| {
            shadows::DropShadowFilterCacheKey::for_shape(
                shape.id,
                shadow,
                scale,
                &shape.transform,
                layer_blur_value,
            )
        });

        if let Some(ref key) = cache_key {
            if let Some(cached) = self.drop_shadow_filter_cache.lookup(key) {
                shadows::blit_cached_drop_shadow_filter(
                    &mut self.surfaces,
                    cached,
                    blur_filter.clone(),
                );
                return Ok(());
            }
        }

        let blur_downscale_threshold: f32 = self.options.blur_downscale_threshold;
        let min_blur_downscale: f32 = 1.0 / blur_downscale_threshold;
        let blur_downscale = if shadow.blur > blur_downscale_threshold {
            (blur_downscale_threshold / shadow.blur).max(min_blur_downscale)
        } else {
            1.0
        };

        // High zoom with blur: use render_into_filter_surface to ensure blur has enough space
        // Apply spread geometrically to avoid dilate filter rounding issues
        let filter_result = filters::render_into_filter_surface(
            self,
            bounds,
            blur_downscale,
            |state, temp_surface| {
                let canvas = state.surfaces.canvas(temp_surface);
                canvas.save_layer(&layer_rec);

                state.with_nested_blurs_suppressed(|state| {
                    // Apply offset and spread geometrically
                    state.render_shape(
                        &plain_shape,
                        clip_bounds,
                        temp_surface,
                        temp_surface,
                        temp_surface,
                        temp_surface,
                        false,
                        Some(shadow.offset), // Offset is geometric
                        None,
                        spread_outset,
                        target_surface,
                        false,
                    )
                })?;

                state.surfaces.canvas(temp_surface).restore();
                Ok(())
            },
        )?;

        if let Some((mut surface, filter_scale)) = filter_result {
            let cached = shadows::CachedDropShadowFilter::new(bounds, filter_scale, &mut surface);
            shadows::blit_cached_drop_shadow_filter(
                &mut self.surfaces,
                &cached,
                blur_filter.clone(),
            );
            if let Some(key) = cache_key {
                self.drop_shadow_filter_cache.store(key, cached);
            }
        }

        Ok(())
    }

    /// Renders element drop shadows to DropShadows surface and composites to Current.
    /// Used for both normal shadow rendering and pre-layer rendering (frame_clip_layer_blur).
    ///
    /// The only writer of DropShadows: it finds the surface clear (as
    /// `Surfaces::update_render_context` leaves it before each walk) and
    /// leaves it clear, so the walker does not clear it after each shape.
    /// That clear switched the GPU between Current and DropShadows twice a
    /// shape, shadow or not: on a page of 3000 boards a zoom took 6 to 12
    /// times as long to show sharp.
    #[allow(clippy::too_many_arguments)]
    fn render_element_drop_shadows_and_composite(
        &mut self,
        element: &Shape,
        tree: ShapesPoolRef,
        extrect: &mut Option<Rect>,
        clip_bounds: Option<ClipStack>,
        scale: f32,
        node_render_state: &NodeRenderState,
        target_surface: SurfaceId,
    ) -> Result<()> {
        // Nothing to paint: no shadows, fast/overview skip, or all footprints
        // subpixel.
        if self.should_skip_drop_shadows()
            || !element
                .drop_shadows_visible()
                .any(|s| s.is_perceptible_at_scale_for(scale, element.is_recursive()))
        {
            return Ok(());
        }

        // A masked group's own shadows ride on its layer filter (see
        // `Shape::masked_group_layer_filter`). Compositing them here would
        // paint them inside the layer that the mask pass then erases.
        if element.is_masked_group() {
            return Ok(());
        }

        let element_extrect = extrect.get_or_insert_with(|| element.extrect(tree, scale));
        let inherited_layer_blur = match element.shape_type {
            Type::Frame(_) | Type::Group(_) => element.blur,
            _ => None,
        };

        let recursive = element.is_recursive();
        let use_direct_container_shadow = element.uses_direct_container_drop_shadow(tree)
            && self.cached_tilt_projection(&element.id).is_none();
        let mut rendered_any = false;
        for shadow in element.drop_shadows_visible() {
            if !shadow.is_perceptible_at_scale_for(scale, recursive) {
                continue;
            }
            rendered_any = true;
            let paint = skia::Paint::default();
            let layer_rec = skia::canvas::SaveLayerRec::default().paint(&paint);
            self.surfaces
                .canvas(SurfaceId::DropShadows)
                .save_layer(&layer_rec);

            // Fast path: frame geometry only (no child silhouettes).
            if use_direct_container_shadow {
                shadows::render_direct_frame_drop_shadow(
                    self,
                    element,
                    element_extrect,
                    shadow,
                    scale,
                )?;
            } else {
                self.render_drop_black_shadow(
                    element,
                    tree,
                    element_extrect,
                    shadow,
                    clip_bounds.clone(),
                    scale,
                    None,
                    target_surface,
                    true,
                )?;
                if !element.container_fill_covers_shadow_descendants(tree) {
                    self.render_drop_shadow_child_silhouettes(
                        element,
                        tree,
                        shadow,
                        scale,
                        inherited_layer_blur,
                        node_render_state,
                        target_surface,
                    )?;
                }
            }

            let mut paint = skia::Paint::default();
            paint.set_color(shadow.color);
            paint.set_blend_mode(skia::BlendMode::SrcIn);
            self.surfaces
                .canvas(SurfaceId::DropShadows)
                .draw_paint(&paint);

            self.surfaces.canvas(SurfaceId::DropShadows).restore();
        }

        if !rendered_any {
            return Ok(());
        }

        if let Some(clips) = clip_bounds.as_ref() {
            let antialias = !self.options.is_fast_mode()
                && element.should_use_antialias(scale, self.options.antialias_threshold);
            self.surfaces.canvas(target_surface).save();
            self.clip_target_surface_to_stack(clips, target_surface, scale, antialias);
            self.surfaces
                .draw_into(SurfaceId::DropShadows, target_surface, None);
            self.surfaces.canvas(target_surface).restore();
        } else {
            self.surfaces
                .draw_into(SurfaceId::DropShadows, target_surface, None);
        }

        self.surfaces
            .canvas(SurfaceId::DropShadows)
            .clear(skia::Color::TRANSPARENT);
        Ok(())
    }

    pub fn render_shape_tree_partial_uncached(
        &mut self,
        tree: ShapesPoolRef,
        timestamp: i32,
        allow_stop: bool,
        export: bool,
    ) -> Result<(bool, bool)> {
        let mut iteration = 0;
        let mut is_empty = true;

        let mut target_surface = SurfaceId::Current;
        if export {
            target_surface = SurfaceId::Export;
        }

        // The tilts are those of the shapes as they are now
        self.tilt_projections.clear();
        self.holds_three_d.clear();
        self.unit_distances.clear();
        self.scene.clear();

        // During interactive transforms we compute the union of the current bounds of all
        // modified shapes (doc-space @ 100% zoom, scale=1.0). This is used as a cheap overlap
        // guard to decide when cached top-level crops are unsafe to reuse (something is moving
        // over/inside them), without doing expensive ancestor walks per node.
        //
        // `modifier_ids` is pre-computed once here and reused throughout the loop to avoid
        // repeated allocations (formerly O(N_shapes) HashMap builds) per node.
        let modifier_ids = tree.modifier_ids();
        let moved_bounds = if self.options.is_interactive_transform() && !modifier_ids.is_empty() {
            let mut acc: Option<Rect> = None;
            for id in modifier_ids.iter() {
                // Current (post-modifier) bounds, with the halo of the blur
                // of their depth cues
                if let Some(s) = tree.get(id) {
                    let r = scene::indexed_extrect(s, tree, 1.0);
                    acc = Some(match acc {
                        None => r,
                        Some(mut prev) => {
                            prev.join(r);
                            prev
                        }
                    });
                }

                // Pre-modifier bounds: important so cached top-level crops that still contain the
                // shape at its original position are considered "unsafe" even after the shape
                // has moved away (e.g. dragging a child out of a clipped frame).
                if let Some(raw) = tree.get_raw(id) {
                    let r0 = scene::indexed_extrect(raw, tree, 1.0);
                    acc = Some(match acc {
                        None => r0,
                        Some(mut prev) => {
                            prev.join(r0);
                            prev
                        }
                    });
                }
            }
            acc
        } else {
            None
        };

        while let Some(node_render_state) = self.pending_nodes.pop() {
            let node_id = node_render_state.id;
            let visited_children = node_render_state.visited_children;
            let visited_mask = node_render_state.visited_mask;
            let mask = node_render_state.mask;
            let clip_bounds = node_render_state.clip_bounds.clone();

            is_empty = false;

            let Some(element) = tree.get(&node_id) else {
                // The shape isn't available yet (likely still streaming in from WASM).
                // Skip it for this pass; a subsequent render will pick it up once present.
                continue;
            };
            let scale = self.get_scale();
            let mut extrect: Option<Rect> = None;
            let projection = self.tilt_projection(element, tree);

            // If the shape is not in the tile set, then we add them: as the
            // pool holds it (see `scene::indexed_extrect`).
            if self.tiles.get_tiles_of(node_id).is_none() {
                self.add_shape_tiles(element, tree);
            }

            // the light and the depth cues of its board, when it is in 3D:
            // the same both times the walker passes it
            let scened = self.with_scene(element, tree);
            let element: &Shape = &scened;

            if visited_children {
                if !node_render_state.flattened {
                    self.render_shape_exit(element, visited_mask, clip_bounds, target_surface)?;
                }
                continue;
            }

            if !node_render_state.is_root() {
                let transformed_element: Cow<Shape> = Cow::Borrowed(element);

                // Aggressive early exit: check hidden first (fastest check)
                if transformed_element.hidden {
                    continue;
                }

                // Nor does a layer at opacity 0 draw anything (a group of
                // them blurred each of its layers to show none of them),
                // but a mask, which hides its group.
                if mask.is_none() && shows_nothing(&transformed_element) {
                    continue;
                }

                // A tilted layer that shows its back while it hides it, or
                // that is wholly behind the viewer, draws nothing of what it
                // holds; one that reaches the viewer shows cut there (see
                // `tilt::visible_polygon`; the GPU cuts what it draws).
                if let Some(projection) = projection.as_ref() {
                    if (element.backface_hidden && tilt::back_facing(projection))
                        || tilt::project_rect(projection, &element.bounds().to_rect()).is_none()
                    {
                        continue;
                    }
                }

                if !self.shape_visible_for_viewer_layer(&node_id, tree) {
                    continue;
                }

                // Ancestors needed to reach whitelisted descendants: traverse only.
                if self.include_filter.is_some()
                    && self.shape_visible_for_viewer_layer(&node_id, tree)
                    && !self.shape_should_paint_for_viewer_layer(&node_id)
                {
                    if element.is_recursive() {
                        let children_ids: Vec<_> =
                            element.children_ids_iter(false).copied().collect();
                        let children = sort_z_index_cut(tree, element, children_ids);
                        for (child_id, cuts) in children.iter() {
                            let clip_bounds =
                                self.with_cuts(tree, child_id, cuts, clip_bounds.clone(), scale);
                            self.pending_nodes.push(NodeRenderState {
                                id: *child_id,
                                visited_children: false,
                                clip_bounds,
                                visited_mask: false,
                                mask: None,
                                flattened: false,
                            });
                        }
                    }
                    continue;
                }

                // For frames and groups, we must use extrect because they can have nested content
                // that extends beyond their selrect. Using selrect for early exit would incorrectly
                // skip frames/groups that have nested content in the current tile.
                let is_container = matches!(
                    transformed_element.shape_type,
                    crate::shapes::Type::Frame(_) | crate::shapes::Type::Group(_)
                );

                let has_effects = transformed_element.has_effects_that_extend_bounds();
                let area = match self.masked_group_reach.last() {
                    Some(&reach) => self.render_area_with_margins.with_outset((reach, reach)),
                    None => self.render_area_with_margins,
                };

                // A tilted shape shows where its tilt takes it (its extrect),
                // and one in a tilted layer where that layer's tilt does.
                let is_visible = export
                    || mask.is_some()
                    || if is_container || has_effects || transformed_element.is_tilted() {
                        let element_extrect = *extrect
                            .get_or_insert_with(|| transformed_element.extrect(tree, scale));
                        self.tilted_bounds(element, element_extrect)
                            .is_some_and(|bounds| bounds.intersects(area))
                            && !transformed_element.visually_insignificant(scale, tree)
                    } else {
                        let selrect = transformed_element.selrect();
                        self.tilted_bounds(element, selrect)
                            .is_some_and(|bounds| bounds.intersects(area))
                            && !transformed_element.visually_insignificant(scale, tree)
                    };

                if self.options.is_debug_visible() {
                    let shape_extrect_bounds = self.get_shape_extrect_bounds(element, tree);
                    debug::render_debug_shape(self, None, Some(shape_extrect_bounds));
                }

                if !is_visible {
                    continue;
                }
            }

            // Interactive drag cache: if this node is cacheable during interactive transform,
            // draw it directly from Backbuffer crop on the current tile surface and skip
            // traversing/rendering the subtree.
            if self.options.is_interactive_transform() {
                let use_cached = self.should_use_cached_top_level_during_interactive(
                    node_id,
                    tree,
                    modifier_ids,
                    moved_bounds,
                );

                if use_cached {
                    if let Some(crop) = self.backbuffer_crop_cache.get(&node_id).cloned() {
                        self.surfaces.canvas(target_surface).save();
                        self.surfaces.canvas(target_surface).reset_matrix();

                        if let Some(clips) = clip_bounds.as_ref() {
                            let antialias = element
                                .should_use_antialias(scale, self.options.antialias_threshold);
                            self.clip_target_surface_to_stack(
                                clips,
                                target_surface,
                                scale,
                                antialias,
                            );
                        }

                        let crop_image = &crop.image;
                        let crop_src_selrect = crop.src_selrect;

                        let cur_selrect = tree.get(&node_id).map(|s| s.selrect());
                        let (dx, dy) = match cur_selrect {
                            Some(cur) => (
                                cur.left - crop_src_selrect.left,
                                cur.top - crop_src_selrect.top,
                            ),
                            None => (0.0, 0.0),
                        };
                        let translation = self
                            .surfaces
                            .get_render_context_translation(self.render_area, scale);

                        let canvas = self.surfaces.canvas(target_surface);
                        // If the crop includes shadows/blur (extrect pixels outside the fill/stroke
                        // silhouette), do NOT apply the silhouette clip or we'd cut those pixels.
                        let should_clip_crop = element.shadows.is_empty() && element.blur.is_none();
                        if should_clip_crop {
                            if let Some(clip_path) = element.drag_crop_clip_path() {
                                let mut doc_to_tile = Matrix::new_identity();
                                // Map document-space coordinates into tile pixels.
                                // Rendering surfaces apply: scale(scale) then translate(translation) in doc units.
                                // Equivalent point mapping: (doc + translation) * scale.
                                doc_to_tile.post_translate((translation.0, translation.1));
                                doc_to_tile.post_scale((scale, scale), None);
                                let clip_path = clip_path.make_transform(&doc_to_tile);
                                canvas.clip_path(&clip_path, skia::ClipOp::Intersect, true);
                            }
                        }
                        let doc_left =
                            crop.capture_vb_left + (crop.capture_src_left as f32 / scale) + dx;
                        let doc_top =
                            crop.capture_vb_top + (crop.capture_src_top as f32 / scale) + dy;

                        let x = (doc_left + translation.0) * scale;
                        let y = (doc_top + translation.1) * scale;
                        let bw = crop_image.width() as f32;
                        let bh = crop_image.height() as f32;
                        let dst = skia::Rect::from_xywh(x, y, bw, bh);
                        canvas.draw_image_rect(crop_image, None, dst, &skia::Paint::default());

                        canvas.restore();
                    }
                    continue;
                }
            }

            // a flat layer of a 3D space while modifiers play: an image of it
            // through its tilts, kept from frame to frame (see `draw_plane`)
            if !export && !node_render_state.is_root() {
                if let Some(projection) = projection {
                    if self.draw_plane(
                        element,
                        tree,
                        &projection,
                        clip_bounds.as_ref(),
                        target_surface,
                    )? {
                        continue;
                    }
                }
            }

            let can_flatten = element.can_flatten() && !self.focus_mode.should_focus(&element.id);

            // Skip render_shape_enter/exit for flattened containers
            // If a container was flattened, it doesn't affect children visually, so we skip
            // the expensive enter/exit operations and process children directly
            if !can_flatten {
                // Enter focus early so shadow_before_layer can run (it needs focus_mode.is_active())
                self.focus_mode.enter(&element.id);

                // For frames with layer blur, render shadow BEFORE the layer so it doesn't get
                // the layer blur (which would make it more diffused than without clipping)
                let shadow_before_layer = !node_render_state.is_root()
                    && self.focus_mode.is_active()
                    && !self.should_skip_drop_shadows()
                    && !matches!(element.shape_type, Type::Text(_))
                    && Self::frame_clip_layer_blur(element).is_some()
                    && element
                        .drop_shadows_visible()
                        .any(|s| s.is_perceptible_at_scale_for(scale, element.is_recursive()));

                if shadow_before_layer {
                    self.render_element_drop_shadows_and_composite(
                        element,
                        tree,
                        &mut extrect,
                        clip_bounds.clone(),
                        scale,
                        &node_render_state,
                        target_surface,
                    )?;
                }

                // Render background blur BEFORE save_layer so it modifies
                // the backdrop independently of the shape's opacity.
                if !node_render_state.is_root() && self.focus_mode.is_active() {
                    self.render_background_blur(element, clip_bounds.as_ref(), target_surface);
                }

                self.render_shape_enter(element, mask, clip_bounds.as_ref(), target_surface);
            }

            if !node_render_state.is_root() && self.focus_mode.is_active() {
                // Skip expensive drop shadows in fast mode and at overview zooms.
                let skip_shadows = self.should_skip_drop_shadows();

                // Skip shadow block when already rendered before the layer (frame_clip_layer_blur)
                let shadows_already_rendered = Self::frame_clip_layer_blur(element).is_some();

                // For text shapes, render drop shadow using text rendering logic
                if !skip_shadows
                    && !shadows_already_rendered
                    && !matches!(element.shape_type, Type::Text(_))
                {
                    self.render_element_drop_shadows_and_composite(
                        element,
                        tree,
                        &mut extrect,
                        clip_bounds.clone(),
                        scale,
                        &node_render_state,
                        target_surface,
                    )?;
                }

                // For frames without clip_content, inner strokes must render after children in
                // render_shape_exit so children don't paint over them. Strip them here.
                let element_for_inline: Cow<Shape> = if matches!(element.shape_type, Type::Frame(_))
                    && !element.clip_content
                    && element.has_inner_stroke()
                {
                    let is_open = element.is_open();
                    let mut modified = element.clone();
                    modified
                        .strokes
                        .retain(|s| s.render_kind(is_open) != StrokeKind::Inner);
                    Cow::Owned(modified)
                } else {
                    Cow::Borrowed(element)
                };

                let text_layout_cache_rotation_only = self.options.is_interactive_transform()
                    && text_layout_cache_rotation_only(tree, element);

                self.render_shape(
                    &element_for_inline,
                    clip_bounds.clone(),
                    SurfaceId::Fills,
                    SurfaceId::Strokes,
                    SurfaceId::InnerShadows,
                    SurfaceId::TextDropShadows,
                    true,
                    None,
                    None,
                    None,
                    target_surface,
                    text_layout_cache_rotation_only,
                )?;
            } else if visited_children {
                self.draw_shape_surface_stack_into(Some(element), target_surface);
            }

            // A plain group casts its inner shadows over everything it holds,
            // as the SVG renderer's group filter does, so its children are drawn
            // into a layer that adds them. Opened after the group's own drop
            // shadows to keep those out of it; `render_shape_exit` restores it.
            if !can_flatten {
                let (skip_shadows, _) = self.masked_group_layer_skips();
                open_group_inner_shadow_layer(
                    self.surfaces.canvas(target_surface),
                    element,
                    scale,
                    skip_shadows,
                );
            }

            // Skip nested state updates for flattened containers
            // Flattened containers don't affect children, so we don't need to track their state
            if !can_flatten {
                match element.shape_type {
                    Type::Frame(_) if Self::frame_clip_layer_blur(element).is_some() => {
                        self.nested_blurs.push(None);
                    }
                    Type::Group(_) if element.masked_group_layer_blur().is_some() => {
                        self.nested_blurs.push(None);
                    }
                    Type::Frame(_) | Type::Group(_) => {
                        self.nested_blurs.push(element.blur);
                    }
                    _ => {}
                }
            }

            // Set the node as visited_children before processing children
            self.pending_nodes.push(NodeRenderState {
                id: node_id,
                visited_children: true,
                clip_bounds: clip_bounds.clone(),
                visited_mask: false,
                mask,
                flattened: can_flatten,
            });

            if element.is_recursive() {
                // Shrink the child clip by ~1 device px when the frame has an inner stroke, same
                // epsilon as `fills::render` inset, so clipped overflow does not sit under the
                // stroke band drawn later in `render_shape_exit`.
                let clip_inset_for_children = (matches!(element.shape_type, Type::Frame(_))
                    && element.clip()
                    && element.has_inner_stroke_all_round())
                .then_some(1.0 / scale);
                let children_clip_bounds = node_render_state.get_children_clip_bounds(
                    element,
                    None,
                    clip_inset_for_children,
                    projection.as_ref(),
                );

                let children_ids: Vec<_> = if can_flatten {
                    // Container was flattened: get simplified children (which skip this level)
                    get_simplified_children(tree, element)
                } else {
                    // Container not flattened: use original children
                    element.children_ids_iter(false).copied().collect()
                };

                let children = sort_z_index_cut(tree, element, children_ids);

                for (child_id, cuts) in children.iter() {
                    let clip_bounds =
                        self.with_cuts(tree, child_id, cuts, children_clip_bounds.clone(), scale);
                    self.pending_nodes.push(NodeRenderState {
                        id: *child_id,
                        visited_children: false,
                        clip_bounds,
                        visited_mask: false,
                        mask: None,
                        flattened: false,
                    });
                }
            }

            // We try to avoid doing too many calls to get_time
            if allow_stop && self.should_stop_rendering(iteration, timestamp) {
                return Ok((is_empty, true));
            }
            // Keep GPU ops buffers bounded when many shapes paint cheaply to
            // Current (release packs far more per Partial than debug).
            let drain_every = self.options.partial_gpu_drain_every_n;
            if allow_stop && drain_every > 0 && iteration > 0 && iteration % drain_every == 0 {
                Self::drain_partial_gpu_soft();
            }
            iteration += 1;
        }

        Ok((is_empty, false))
    }

    pub fn render_shape_tree_partial(
        &mut self,
        base_object: Option<&Uuid>,
        tree: ShapesPoolRef,
        timestamp: i32,
        allow_stop: bool,
    ) -> Result<FrameType> {
        let mut should_stop = false;
        self.viewer_render_root = base_object.copied();
        let root_ids = {
            if let Some(shape_id) = base_object {
                vec![*shape_id]
            } else {
                let Some(root) = tree.get(&Uuid::nil()) else {
                    return Err(Error::CriticalError("Root shape not found".to_string()));
                };
                root.children_ids(false)
            }
        };

        // Whether Current holds nothing since it was last cleared: a tile that
        // draws nothing (cached, empty) leaves it so, and needs no clear after.
        let mut current_clean = false;

        while !should_stop {
            if let Some(current_tile) = self.current_tile {
                // NOTE: For now we don't need to cover the case where the tile
                // is not cached because everything will be handled from draw_atlas.
                // Viewer masked passes (include_filter) must not reuse cached tiles from
                // a previous pass; otherwise pass-1 pixels can leak into pass 2.
                if self.viewer_masked_pass()
                    || !self
                        .surfaces
                        .has_cached_tile_surface(current_tile, self.get_scale())
                {
                    performance::begin_measure!("render_shape_tree::uncached");
                    let (is_empty, early_return) = self
                        .render_shape_tree_partial_uncached(tree, timestamp, allow_stop, false)?;

                    #[cfg(target_arch = "wasm32")]
                    if self.options.capture_frames > 0 {
                        debug::console_debug_surface(self, SurfaceId::Backbuffer);
                    }

                    if early_return {
                        self.viewer_render_root = None;
                        return Ok(FrameType::Partial);
                    }
                    performance::end_measure!("render_shape_tree::uncached");

                    let tile_rect = self.get_current_tile_bounds()?;
                    // Composite if the walker did work in this PAF (`!is_empty`) OR
                    // the tile has unfinished work from a previous PAF
                    // (`current_tile_had_shapes` was set when we populated pending_nodes
                    // for this tile).
                    if !is_empty || self.current_tile_had_shapes {
                        current_clean = false;
                        if self.options.is_interactive_transform() {
                            // During drag, avoid snapshot-based caching. Draw Current directly
                            // into Target (and Cache, for the debug views) to reduce stalls,
                            // where the atlas and the one-pass render put the tile.
                            self.surfaces.draw_current_tile_into_backbuffer(
                                &tiles::tile_screen_rect(current_tile, self.viewbox.get_offset()),
                                self.background_color,
                                self.options.draw_on_cache(),
                            );
                        } else {
                            self.apply_render_to_final_canvas()?;
                        }

                        if self.options.is_debug_visible() {
                            debug::render_workspace_current_tile(
                                self,
                                "".to_string(),
                                current_tile,
                                tile_rect,
                            );
                        }
                    }
                } else if self.tiles.is_empty_at(current_tile) {
                    // Keep other-scale entries for mid-zoom overlays.
                    self.surfaces
                        .remove_cached_tile_surface_at(current_tile, self.get_scale());
                }
            }

            if !current_clean {
                self.surfaces
                    .canvas(SurfaceId::Current)
                    .clear(self.background_color);
                current_clean = true;
            }

            // If we finish processing every node rendering is complete
            // let's check if there are more pending nodes
            if let Some(next_tile) = self.pending_tiles.pop() {
                // Reset for the new tile. We'll flip it to true if the
                // tile has shapes, so a later "is_empty=true" reflects
                // a resumed-from-yield case rather than a genuinely
                // empty tile.
                self.current_tile_had_shapes = false;
                self.tile_atlas_flushed = false;
                // Every tile walks from the root shapes with depth zero. Only a
                // drained walk reaches here; an interrupted one returns Partial.
                self.focus_mode.reset();

                let viewer_masked_pass = self.viewer_masked_pass();
                let current_scale = self.get_scale();

                // Never skip based on cached surfaces during viewer masked passes.
                let cached = !viewer_masked_pass
                    && self
                        .surfaces
                        .has_cached_tile_surface(next_tile, current_scale);
                let ids = if cached {
                    None
                } else {
                    self.tiles.get_shapes_at(next_tile)
                };
                let Some(ids) = ids else {
                    // A cached or empty tile renders nothing. It becomes the
                    // current tile all the same, for the top of the loop to
                    // take it and not the one before (which it would
                    // composite again), but without the render context of
                    // a tile that renders (its surfaces cleared, their
                    // matrix set).
                    self.current_tile = Some(next_tile);
                    continue;
                };

                // Check if any shape on this tile has a background blur.
                // If so, we need ALL root shapes rendered (not just those
                // assigned to this tile) because the blur snapshots Current
                // which must contain the shapes behind it.
                let tile_has_bg_blur = ids.iter().any(|id| {
                    tree.get(id)
                        .is_some_and(|s| s.visible_background_blur().is_some())
                });

                // We only need first level shapes, in the same order as the parent node.
                //
                // During interactive transforms we may invalidate only the modified shapes
                // (to avoid massive ancestor eviction). However, we still composite full
                // tiles (we clear the tile rect before drawing Current), so we must render
                // all root shapes that can contribute to this tile; otherwise, unchanged
                // siblings inside the same tile would disappear.
                let mut valid_ids = Vec::with_capacity(ids.len());
                if self.options.is_interactive_transform() || tile_has_bg_blur {
                    valid_ids.extend(root_ids.iter().copied());
                } else {
                    for root_id in root_ids.iter() {
                        if ids.contains(root_id) {
                            valid_ids.push(*root_id);
                        }
                    }
                }

                self.update_render_context(next_tile);
                if !valid_ids.is_empty() {
                    self.current_tile_had_shapes = true;
                }

                self.pending_nodes
                    .extend(valid_ids.into_iter().map(|id| NodeRenderState {
                        id,
                        visited_children: false,
                        clip_bounds: None,
                        visited_mask: false,
                        mask: None,
                        flattened: false,
                    }));
            } else {
                // Visible tiles finished. Promote deferred interest-ring work
                // so pan/zoom pre-render still happens, but yield first when
                // allowed so continue_render_loop can present the viewport.
                if self.pending_tiles.promote_deferred_interest() {
                    if allow_stop {
                        should_stop = true;
                    }
                    // Sync path (allow_stop=false): keep looping on interest
                    // tiles in the same call without an early present.
                } else {
                    should_stop = true;
                }
            }
        }

        self.viewer_render_root = None;

        // Mark cache as valid for render_from_cache.
        // Only update for full-quality renders (non-fast mode).
        // An async render can complete while fast mode is active
        // (e.g. interest-area tiles finish during a pan gesture).
        // Those tiles lack effects (shadows, blur).  Updating
        // cached_viewbox here would make zoom_changed() return false,
        // so set_view_end would skip tile invalidation and the next
        // full render would reuse the low-quality tiles.
        if !self.options.is_fast_mode() {
            self.cached_viewbox = self.viewbox;
        }

        // Visible done with interest still queued and we yielded: present
        // viewport now, keep Partial-like rAFs for the ring.
        if allow_stop && !self.pending_tiles.list.is_empty() {
            return Ok(FrameType::ViewportReady);
        }

        Ok(FrameType::Full)
    }

    /*
     * Given a shape returns the TileRect with the range of tiles that the shape is in.
     * This is always limited to the interest area to optimize performance and prevent
     * processing unnecessary tiles outside the viewport. The interest area already
     * includes a margin (VIEWPORT_INTEREST_AREA_THRESHOLD) calculated via
     * get_tiles_for_viewbox_with_interest, ensuring smooth pan/zoom interactions.
     *
     * When the viewport changes (pan/zoom), the interest area is updated and shapes
     * are dynamically added to the tile index via the fallback mechanism in
     * render_shape_tree_partial_uncached, ensuring all shapes render correctly.
     */
    pub fn get_tiles_for_shape(&mut self, shape: &Shape, tree: ShapesPoolRef) -> TileRect {
        let scale = self.get_scale();
        // with the halo of the blur of its depth cues
        let extrect = scene::indexed_extrect(shape, tree, scale);
        let tile_size = tiles::get_tile_size(scale);
        let shape_tiles = tiles::get_tiles_for_rect(extrect, tile_size);
        let interest_rect = &self.tile_viewbox.interest_rect;
        // Calculate the intersection of shape_tiles with interest_rect
        // This returns only the tiles that are both in the shape and in the interest area
        let intersection_x1 = shape_tiles.x1().max(interest_rect.x1());
        let intersection_y1 = shape_tiles.y1().max(interest_rect.y1());
        let intersection_x2 = shape_tiles.x2().min(interest_rect.x2());
        let intersection_y2 = shape_tiles.y2().min(interest_rect.y2());

        // Return the intersection if valid (there is overlap), otherwise return empty rect
        if intersection_x1 <= intersection_x2 && intersection_y1 <= intersection_y2 {
            // Valid intersection: return the tiles that are in both shape_tiles and interest_rect
            TileRect(
                intersection_x1,
                intersection_y1,
                intersection_x2,
                intersection_y2,
            )
        } else {
            // No intersection: shape is completely outside interest area
            // The shape will be added dynamically via add_shape_tiles when it enters
            // the interest area during pan/zoom operations
            TileRect(0, 0, -1, -1)
        }
    }

    /*
     * Given a shape, check the indexes and update it's location in the tile set
     * returns the tiles that have changed in the process.
     */
    pub fn update_shape_tiles(
        &mut self,
        shape: &Shape,
        tree: ShapesPoolRef,
    ) -> HashSet<tiles::Tile> {
        let tile_rect = self.get_tiles_for_shape(shape, tree);

        // Collect old tiles to avoid borrow conflict with remove_shape_at
        let old_tiles: Vec<_> = self
            .tiles
            .get_tiles_of(shape.id)
            .map_or(Vec::new(), |t| t.iter().copied().collect());

        let mut result = HashSet::<tiles::Tile>::with_capacity(old_tiles.len());

        // When the shape has an active modifier (i.e. is being moved/resized),
        // clear its OLD doc-space extent from the atlas using the raw
        // (pre-modifier) shape.  The per-tile clearing done later via
        // `clear_tile_in_atlas` only covers tiles tracked in `atlas.tile_doc_rects`
        // at the current zoom level. However, the atlas may also contain stale
        // pixels from previous zoom levels (tiles are larger / smaller in doc
        // space at different zoom scales) that were never re-tracked after a zoom
        // change.  Clearing the full raw extrect here removes all such residual
        // content without growing the atlas.
        //
        // We intentionally skip this when there is NO modifier so that plain
        // zoom / pan tile-index rebuilds do NOT invalidate valid atlas content.
        // Once per gesture: later frames only move away from pixels already cleared.
        if tree.get_modifier(&shape.id).is_some() && !self.moving_extrects.contains_key(&shape.id) {
            if let Some(raw_shape) = tree.get_raw(&shape.id) {
                let old_extrect = raw_shape.extrect(tree, 1.0);
                self.surfaces
                    .atlas
                    .clear_doc_rect_in_atlas_clipped(old_extrect);
            }
        }

        // First, remove the shape from all tiles where it was previously located
        for tile in old_tiles {
            self.tiles.remove_shape_at(tile, shape.id);
            result.insert(tile);
        }

        // Then, add the shape to the new tiles
        for tile in tile_rect.iter(true) {
            self.tiles.add_shape_at(tile, shape.id);
            result.insert(tile);
        }

        result
    }

    /// Diffs the shape's tile set, leaving cached tiles alone. For callers where the
    /// index moves but painted content does not: pan/zoom.
    pub fn update_shape_tiles_incremental(
        &mut self,
        shape: &Shape,
        tree: ShapesPoolRef,
    ) -> Vec<tiles::Tile> {
        let tile_rect = self.get_tiles_for_shape(shape, tree);
        let old_tiles: HashSet<tiles::Tile> = self
            .tiles
            .get_tiles_of(shape.id)
            .map_or(HashSet::new(), |tiles| tiles.iter().copied().collect());

        let new_tiles: HashSet<tiles::Tile> = tile_rect.iter(true).collect();

        // Tiles where shape is being removed from index (left interest area)
        let removed: Vec<_> = old_tiles.difference(&new_tiles).copied().collect();
        // Tiles where shape is being added to index (entered interest area)
        let added: Vec<_> = new_tiles.difference(&old_tiles).copied().collect();

        // Update the index: remove from old tiles
        for tile in &removed {
            self.tiles.remove_shape_at(*tile, shape.id);
        }

        // Update the index: add to new tiles
        for tile in &added {
            self.tiles.add_shape_at(*tile, shape.id);
        }

        // Don't invalidate cache for pan/zoom - the tile content hasn't changed,
        // only the interest area moved. Tiles that were cached are still valid.
        // New tiles that entered the interest area will be rendered fresh since
        // they weren't in the cache anyway.
        Vec::new()
    }

    /*
     * Add the tiles for the shape to the index.
     * returns the tiles that have been updated
     */
    pub fn add_shape_tiles(&mut self, shape: &Shape, tree: ShapesPoolRef) -> Vec<tiles::Tile> {
        performance::begin_measure!("add_shape_tiles");
        let tiles: Vec<tiles::Tile> = self.get_tiles_for_shape(shape, tree).iter(true).collect();
        for tile in tiles.iter() {
            self.tiles.add_shape_at(*tile, shape.id);
        }
        performance::end_measure!("add_shape_tiles");
        tiles
    }

    pub fn remove_cached_tile(&mut self, tile: tiles::Tile) {
        self.surfaces.remove_cached_tile_surface(tile);
    }

    /// Rebuild the tile index (shape→tile mapping) for all top-level shapes.
    /// This does NOT invalidate the tile texture cache — existing HQ tiles
    /// survive across pan so `render_from_cache` keeps showing shadows/blur
    /// until the post-gesture full render replaces them.
    pub fn rebuild_tile_index(&mut self, tree: ShapesPoolRef) {
        let zoom_changed = self.zoom_changed();
        performance::begin_measure!("rebuild_tile_index");
        let mut nodes = Vec::<Uuid>::with_capacity(64);
        nodes.push(Uuid::nil());
        while let Some(shape_id) = nodes.pop() {
            if let Some(shape) = tree.get(&shape_id) {
                if shape_id != Uuid::nil() {
                    if zoom_changed {
                        let _ = self.update_shape_tiles(shape, tree);
                    } else {
                        let _ = self.update_shape_tiles_incremental(shape, tree);
                    }
                } else {
                    // We only need to rebuild tiles from the first level.
                    for child_id in shape.children_ids_iter(false) {
                        nodes.push(*child_id);
                    }
                }
            }
        }
        performance::end_measure!("rebuild_tile_index");
    }

    pub fn rebuild_tiles_shallow(&mut self, tree: ShapesPoolRef) {
        performance::begin_measure!("rebuild_tiles_shallow");

        self.rebuild_tile_index(tree);

        // Zoom changes world tile size: a partial cache update would mix scales in the
        // mosaic and glitch. Same zoom as last finished render (typical pan): drop only
        // tile textures and keep the cache canvas for render_from_cache.
        if self.zoom_changed() {
            self.surfaces.remove_cached_tiles(self.background_color);
        } else {
            self.surfaces.invalidate_tile_cache();
        }

        performance::end_measure!("rebuild_tiles_shallow");
    }

    pub fn rebuild_tiles_from(&mut self, tree: ShapesPoolRef, base_id: Option<&Uuid>) {
        performance::begin_measure!("rebuild_tiles");

        self.tiles.invalidate();

        let mut all_tiles = HashSet::<tiles::Tile>::new();
        let mut nodes = {
            if let Some(base_id) = base_id {
                vec![*base_id]
            } else {
                vec![Uuid::nil()]
            }
        };

        while let Some(shape_id) = nodes.pop() {
            if let Some(shape) = tree.get(&shape_id) {
                if shape_id != Uuid::nil() {
                    // We have invalidated the tiles so we only need to add the shape
                    all_tiles.extend(self.add_shape_tiles(shape, tree));
                }

                for child_id in shape.children_ids_iter(false) {
                    nodes.push(*child_id);
                }
            }
        }

        // Invalidate changed tiles - old content stays visible until new tiles render
        self.surfaces.remove_cached_tiles(self.background_color);
        for tile in all_tiles {
            self.remove_cached_tile(tile);
        }
        performance::end_measure!("rebuild_tiles");
    }

    /*
     * Rebuild the tiles for the shapes that have been modified from the
     * last time this was executed.
     */
    pub fn rebuild_touched_tiles(&mut self, tree: ShapesPoolRef) {
        performance::begin_measure!("rebuild_touched_tiles");

        let ids = std::mem::take(&mut self.touched_ids);
        let prev_extrects = std::mem::take(&mut self.touched_prev_extrects);
        // Pan release sets `preserve_target` in `set_view_end`; don't reset it
        // here when no shapes changed, or the next render clears the canvas.
        if !ids.is_empty() {
            self.preserve_target_during_render = true;
        }

        for shape_id in ids.iter() {
            if let Some(shape) = tree.get(shape_id) {
                if shape_id != &Uuid::nil() {
                    self.invalidate_shape_and_update_tiles(
                        shape,
                        tree,
                        prev_extrects.get(shape_id).copied(),
                    );
                }
            }
        }

        self.index_dependent_ancestors(&ids, tree);

        performance::end_measure!("rebuild_touched_tiles");
    }

    /// Re-indexes a set of shapes and evicts the cached tiles they dirty. Extrect caches
    /// are not dropped here: `State::touch_shape` and `rebuild_modifier_tiles` invalidate
    /// them at the source.
    pub fn update_tiles_shapes(&mut self, shape_ids: &[Uuid], tree: ShapesPoolRef) -> Result<()> {
        performance::begin_measure!("invalidate_and_update_tiles");
        for shape_id in shape_ids {
            if let Some(shape) = tree.get(shape_id) {
                self.invalidate_shape_and_update_tiles(shape, tree, None);
            }
        }
        performance::end_measure!("invalidate_and_update_tiles");
        Ok(())
    }

    /// old∪new∪indexed document coverage used to evict cached tiles after edits.
    fn dirty_doc_rect_for_shape(
        &mut self,
        shape: &Shape,
        tree: ShapesPoolRef,
        prev_extrect: Option<skia::Rect>,
    ) -> skia::Rect {
        let scale = self.get_scale();
        // with the halo of the blur of their depth cues, as the tiles hold it
        let new_extrect = scene::indexed_extrect(shape, tree, 1.0);
        let prev_extrect = prev_extrect.or_else(|| {
            tree.get_modifier(&shape.id).and_then(|_| {
                tree.get_raw(&shape.id)
                    .map(|raw| scene::indexed_extrect(raw, tree, 1.0))
            })
        });
        let indexed = self
            .tiles
            .get_tiles_of(shape.id)
            .into_iter()
            .flatten()
            .fold(skia::Rect::new_empty(), |acc, tile| {
                tiles::join_nonempty(acc, tiles::get_tile_rect(*tile, scale))
            });
        tiles::union_edit_dirty_rect(prev_extrect, new_extrect, indexed)
    }

    fn invalidate_shape_and_update_tiles(
        &mut self,
        shape: &Shape,
        tree: ShapesPoolRef,
        prev_extrect: Option<skia::Rect>,
    ) {
        let dirty = self.dirty_doc_rect_for_shape(shape, tree, prev_extrect);
        let _ = self.update_shape_tiles(shape, tree);
        self.surfaces.invalidate_cached_tiles_intersecting(dirty);
    }

    fn index_dependent_ancestors(&mut self, ids: &HashSet<Uuid>, tree: ShapesPoolRef) {
        if ids.is_empty() {
            return;
        }

        let mut seen = HashSet::<Uuid>::new();

        for id in ids.iter() {
            for ancestor_id in tree.dependent_ancestor_ids(id) {
                if ids.contains(&ancestor_id) || !seen.insert(ancestor_id) {
                    break;
                }
                let Some(shape) = tree.get(&ancestor_id) else {
                    continue;
                };
                // A hidden ancestor paints nothing, but its parent may
                if shape.hidden() {
                    continue;
                }
                let _ = self.update_shape_tiles_incremental(shape, tree);
            }
        }
    }

    pub fn rebuild_modifier_tiles(
        &mut self,
        tree: ShapesPoolMutRef<'_>,
        ids: &[Uuid],
    ) -> Result<()> {
        // `set_modifiers` runs per pointer move, this runs once per rAF, so the ancestor
        // caches are dropped here. Must precede any read of their tile coverage below.
        for id in ids {
            tree.invalidate_ancestors_extrect(id);
        }

        if self.options.is_interactive_transform() {
            self.update_moving_tiles(ids, tree);
        } else {
            let ancestors = all_with_ancestors(ids, tree, false);
            self.update_tiles_shapes(&ancestors, tree)?;
        }
        Ok(())
    }

    /// Evicts each moved shape's previous-frame ∪ current coverage. Tiles it left
    /// before the previous frame were already repainted without it.
    fn update_moving_tiles(&mut self, ids: &[Uuid], tree: ShapesPoolRef) {
        let mut next = HashMap::with_capacity(ids.len());
        for id in ids {
            let Some(shape) = tree.get(id) else {
                continue;
            };
            let prev_extrect = self.moving_extrects.get(id).copied();
            let extrect = self.get_cached_extrect(shape, tree, 1.0);
            // where it was the frame before, its tiles were done then: nothing
            // caches them again before the transform ends (a camera flight
            // left the 2300 layers on the faces of the packs where they lie
            // in their planes each frame)
            if prev_extrect != Some(extrect) {
                self.invalidate_shape_and_update_tiles(shape, tree, prev_extrect);
            }
            next.insert(*id, extrect);
        }
        // Shapes that stopped moving (e.g. flex siblings no longer reflowed) leave their
        // last position behind and return to one painted without them; dropping them also
        // restarts their coverage if they re-enter.
        let previous = std::mem::replace(&mut self.moving_extrects, next);
        for (id, rect) in previous {
            if !self.moving_extrects.contains_key(&id) {
                self.surfaces.invalidate_cached_tiles_intersecting(rect);
                if let Some(shape) = tree.get(&id) {
                    let extrect = self.get_cached_extrect(shape, tree, 1.0);
                    self.surfaces.invalidate_cached_tiles_intersecting(extrect);
                }
            }
        }
    }

    pub fn get_scale(&self) -> f32 {
        // During export, use the export scale instead of the workspace zoom.
        if let Some((_, export_scale)) = self.export_context {
            return export_scale;
        }
        self.viewbox.get_scale()
    }

    pub fn zoom_changed(&self) -> bool {
        (self.viewbox.zoom - self.cached_viewbox.zoom).abs() > f32::EPSILON
    }

    pub fn mark_touched(&mut self, uuid: Uuid) {
        self.mark_touched_with_prev(uuid, None);
    }

    pub fn mark_touched_with_prev(&mut self, uuid: Uuid, prev_extrect: Option<Rect>) {
        if self.touched_ids.insert(uuid) {
            if let Some(rect) = prev_extrect.filter(|r| !r.is_empty()) {
                self.touched_prev_extrects.insert(uuid, rect);
            }
        }
    }

    #[allow(dead_code)]
    pub fn clean_touched(&mut self) {
        self.touched_ids.clear();
        self.touched_prev_extrects.clear();
    }

    pub fn get_cached_extrect(&mut self, shape: &Shape, tree: ShapesPoolRef, scale: f32) -> Rect {
        shape.extrect(tree, scale)
    }

    pub fn set_view(&mut self, zoom: f32, x: f32, y: f32) {
        self.viewbox.set_all(zoom, x, y);
    }

    pub fn print_stats(&self) {
        self.stats.print();
    }

    pub fn prepare_context_loss_cleanup(&mut self) {
        // Drop cached GPU-backed snapshots before dropping the render state.
        self.backbuffer_crop_cache.clear();
        self.planes.clear();
        self.drop_settle_bands();
        self.surfaces.release_viewport_pass();
        self.surfaces.invalidate_tile_cache();
        // Mark context as abandoned so resource destructors avoid issuing
        // GL commands when the browser has already lost/restored the context.
        get_gpu_state().context.abandon();
    }

    pub fn free_gpu_resources(&mut self) {
        self.planes.clear();
        get_gpu_state().context.free_gpu_resources();
    }
}

/// Opens the layer a plain group's children are drawn into, whose filter
/// casts its inner shadows over them (see
/// `Shape::has_group_inner_shadow_layer`): a plain `save` when fast mode or
/// zoom skip the shadows (`skip_shadows`), so that
/// `close_group_inner_shadow_layer` pairs with it whatever they are by then.
/// Nothing for any other shape.
fn open_group_inner_shadow_layer(
    canvas: &skia::Canvas,
    element: &Shape,
    scale: f32,
    skip_shadows: bool,
) {
    if !element.has_group_inner_shadow_layer() {
        return;
    }
    if let Some(filter) = element.group_inner_shadow_layer_filter(scale, skip_shadows) {
        let mut paint = skia::Paint::default();
        paint.set_image_filter(filter);
        canvas.save_layer(&skia::canvas::SaveLayerRec::default().paint(&paint));
    } else {
        canvas.save();
    }
}

/// Closes the layer `open_group_inner_shadow_layer` opened for `element`.
fn close_group_inner_shadow_layer(canvas: &skia::Canvas, element: &Shape) {
    if element.has_group_inner_shadow_layer() {
        canvas.restore();
    }
}

/// Paint for the layer that wraps a masked group: its shadows and blur
/// (`filter`, see `Shape::masked_group_layer_filter`), then its opacity and
/// blend mode, in the order of the SVG renderer (filter, mask, opacity), so
/// a see-through group shows no shadow through what it holds and blends
/// with what lies under it.
fn masked_group_layer_paint(element: &Shape, filter: Option<skia::ImageFilter>) -> skia::Paint {
    let mut paint = skia::Paint::default();
    if let Some(filter) = filter {
        paint.set_image_filter(filter);
    }
    paint.set_alpha_f(element.opacity());
    paint.set_blend_mode(element.blend_mode().into());
    paint.set_color_filter(scene_shade_filter(element));
    paint
}

/// A step of opening the draw of a shape (see `open_shape_draw`).
enum DrawStep<'a> {
    BlurLayer(&'a skia::ImageFilter),
    Matrix(&'a Matrix),
}

/// Open the draw of a shape through `matrix`, blurred by `blur`, a step at
/// a time. Under the perspective of a tilt Skia sizes the layer of an image
/// filter from the space it is opened in, which a tilt towards edge-on
/// collapses: the layer drew nothing. A tilted shape blurs in the space of
/// the page, before its tilt; any other after its matrix.
fn open_shape_draw(
    matrix: &Matrix,
    blur: Option<&skia::ImageFilter>,
    mut step: impl FnMut(DrawStep),
) {
    let blur_before_matrix = matrix.has_perspective();
    if let Some(filter) = blur.filter(|_| blur_before_matrix) {
        step(DrawStep::BlurLayer(filter));
    }
    step(DrawStep::Matrix(matrix));
    if let Some(filter) = blur.filter(|_| !blur_before_matrix) {
        step(DrawStep::BlurLayer(filter));
    }
}

/// Whether a shape blurred by a layer draws on its strokes surface and on
/// its inner shadows surface, besides its fills (`skip_strokes`: a clipped
/// board draws its strokes over its children instead). Only the surfaces
/// it draws on get a blur layer: a layer blurs all of its area on restore,
/// drawn into or not.
fn blurred_surfaces(shape: &Shape, skip_strokes: bool, skip_effects: bool) -> (bool, bool) {
    (
        !skip_strokes && shape.has_visible_strokes(),
        !skip_effects && shape.inner_shadows_visible().next().is_some(),
    )
}

/// Whether a layer shows nothing, nor anything it holds: it is at opacity
/// 0 and has nothing that ignores its opacity, a background blur or the
/// shadows a clipped, blurred board draws before its layer opens.
fn shows_nothing(shape: &Shape) -> bool {
    shape.opacity() <= 0.0
        && shape.visible_background_blur().is_none()
        && !(shape.frame_clip_layer_blur().is_some()
            && shape.drop_shadows_visible().next().is_some())
}

/// Paint for the layer of a shape that needs one (see `Shape::needs_layer`):
/// its opacity and blend mode, but for a masked group, whose outer layer
/// applies them (see `masked_group_layer_paint`).
fn shape_layer_paint(element: &Shape) -> skia::Paint {
    let mut paint = skia::Paint::default();
    if !element.is_masked_group() {
        paint.set_blend_mode(element.blend_mode().into());
        paint.set_alpha_f(element.opacity());
        paint.set_color_filter(scene_shade_filter(element));
    }
    paint
}

/// The colour filter of the brightness the light of its board shows
/// `element` with (see `Shape::scene_shade`): its colours scaled, as CSS
/// `filter: brightness()` does.
fn scene_shade_filter(element: &Shape) -> Option<skia::ColorFilter> {
    element.scene_shade.map(|s| {
        skia::color_filters::matrix_row_major(
            &[
                s, 0.0, 0.0, 0.0, 0.0, //
                0.0, s, 0.0, 0.0, 0.0, //
                0.0, 0.0, s, 0.0, 0.0, //
                0.0, 0.0, 0.0, 1.0, 0.0,
            ],
            None,
        )
    })
}

/// What decides whether a frame renders the visible area in one pass (see
/// `RenderState::should_render_viewport_pass`).
#[derive(Clone, Copy, Debug, Default)]
struct PassRequest {
    sync_render: bool,
    /// Renders one board, as the view mode does.
    base_object: bool,
    /// An interactive transform runs: a drag, the animation preview.
    interactive: bool,
    /// A frame of an animation the view mode plays.
    viewer_frame: bool,
    /// A masked pass of the view mode.
    masked: bool,
    /// Only some shapes render.
    filtered: bool,
    /// Fast mode, without blur or shadows.
    fast: bool,
    /// A phone or a tablet, which renders no bands (see
    /// `RenderOptions::settle_bands`).
    no_bands: bool,
    visible: usize,
    uncached: usize,
    /// The shapes the index puts at the uncached tiles (see
    /// `SETTLE_SHAPES_PER_TILE`).
    shapes: usize,
    /// Those shapes, each once however many of the tiles it touches (see
    /// `SETTLE_MIN_SPREAD`); 0 not counted.
    distinct: usize,
}

/// Whether a render may stop between frames (see `start_render_loop`): it
/// does, except for a localized shape edit on a stable viewbox (e.g.
/// recoloring), which keeps the last frame on screen (`preserve_target`) and
/// renders in one frame. A render after a zoom or an interactive transform
/// (`settling`: the end of a drag or of an animation preview) keeps its last
/// frame too, which stands for the new one until it is ready, and yields:
/// a big scene renders its tiles in full quality over several frames.
fn render_yields(
    preserve_target: bool,
    zoom_changed: bool,
    interactive: bool,
    settling: bool,
) -> bool {
    !preserve_target || zoom_changed || interactive || settling
}

/// The workspace during an interactive transform (whatever the quality it
/// renders in), or the view mode playing an animation, when at least half
/// of the visible tiles are to render again.
fn viewport_pass_wanted(request: PassRequest) -> bool {
    let workspace = !request.sync_render && !request.base_object && request.interactive;
    let viewer = request.sync_render && request.base_object && request.viewer_frame;
    (workspace || viewer) && changes_most_tiles(request)
}

/// The workspace in full quality when at least half of the visible tiles
/// are to render again (see `RenderState::render_settle_bands`): at the end
/// of an interactive transform (a drag, the animation preview that rests),
/// after a zoom, when a page opens. Fast mode keeps no tiles, and a phone
/// or a tablet renders tile by tile.
fn settle_pass_wanted(request: PassRequest) -> bool {
    !request.sync_render
        && !request.base_object
        && !request.interactive
        && !request.fast
        && !request.no_bands
        && changes_most_tiles(request)
        && request.shapes <= SETTLE_SHAPES_PER_TILE * request.uncached
        && (request.distinct == 0
            || request.shapes as f32 >= SETTLE_MIN_SPREAD * request.distinct as f32)
}

/// How many of the uncached tiles a shape touches on average, at the
/// least, for a settle pass to render them in bands (see
/// `settle_pass_wanted`): a band draws a shape once where the tiles draw it
/// once each. The shapes a tile holds could not tell the coffee aisle
/// (~390 a tile at zoom to fit) from the page of 3000 boards at a zoom of
/// 3.3 % (~400), which bands made slower; their spread does. Measured
/// (zoom-settle, dpr 2): the coffee aisle 1.2 at zoom to fit, 1.3 to 1.5
/// as it opens, 5.4 at 100 %; the 3000 boards 1.02 to 1.04 at 3.3 to 6 %,
/// whose zooms there now show sharp in 181 and 74 ms, not 215 and 121; the
/// Playground 1.00 at zoom to fit, about as fast either way (115 to 219 ms
/// in runs of both).
const SETTLE_MIN_SPREAD: f32 = 1.1;

/// What a render does with the bands of a settle pass it planned (see
/// `RenderState::render_settle_bands`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum BandStep {
    /// A band starts, its surfaces cleared.
    Start,
    /// The band a frame stopped in goes on where it stopped.
    Resume,
    /// The band a frame stopped in starts again: tiles were invalidated
    /// since, and what it drew may show shapes where they no longer are.
    Restart,
    /// The bands left go: the tiles render one by one.
    Drop,
}

/// What a render does with the bands it planned: they go when the view or
/// its scale changed (`same_view` false), or when fast mode or an
/// interactive transform came between frames (`quiet` false). Else the
/// band a frame stopped in, at the `walk_epoch` of the tile cache, goes
/// on, unless the cache was invalidated since (`epoch` differs: the
/// modifiers of an animation that paused cleaned, a shape deleted), as
/// its tiles, not cached yet, are then cached as they were (review 11-23,
/// B-R1); or the next band starts.
fn band_step(walk_epoch: Option<u64>, epoch: u64, same_view: bool, quiet: bool) -> BandStep {
    match walk_epoch {
        _ if !(same_view && quiet) => BandStep::Drop,
        None => BandStep::Start,
        Some(walk_epoch) if walk_epoch == epoch => BandStep::Resume,
        Some(_) => BandStep::Restart,
    }
}

/// The most shapes the tiles of a settle pass hold on average (as the
/// index puts them, see `TileHashMap::count_at`). Where many shapes are
/// small, bands cost more than the tiles they replace, though they draw
/// each shape fewer times. Why is still open: not the surfaces of a
/// shape's fills and strokes (see `draw_shape_surface_stack_into`), as
/// most shapes draw straight into the render, and drawing and clearing
/// only a shape's bounds there gained nothing on the page of 3000
/// boards. Measured: the coffee aisle (~390 a tile) shows
/// sharp in about half the time by bands (a zoom 130 ms -> 65), the page of
/// 3000 boards (3500 to 5300 a tile) took 1.4 to 1.8 times as long to zoom
/// and froze 2 s once it opened.
const SETTLE_SHAPES_PER_TILE: usize = 1000;

/// The visible tiles a settle pass renders in bands (see
/// `RenderState::render_settle_bands`), and how far it got.
struct SettleBands {
    /// The tiles, those that hold shapes.
    tiles: Vec<tiles::Tile>,
    /// The smallest rect of tiles that holds them.
    bounds: tiles::TileRect,
    /// The rows of tiles of a band.
    band_rows: i32,
    /// The top row of the band that renders next.
    top: i32,
    /// What is left to walk of that band, when a frame stopped in it.
    walk: Option<BandWalk>,
    /// The scale and the view it renders.
    scale: f32,
    view: skia::Rect,
}

/// What a frame that stopped in a band of a settle pass leaves to the next
/// (see `RenderState::render_settle_bands`).
struct BandWalk {
    /// The shapes left to walk.
    nodes: Vec<NodeRenderState>,
    /// The epoch of the tile cache then (see `TileTextureCache::epoch`).
    epoch: u64,
}

fn changes_most_tiles(request: PassRequest) -> bool {
    !request.masked
        && !request.filtered
        && request.visible >= 2
        && request.uncached * 2 >= request.visible
}

/// The pixels of a band of a settle pass (see
/// `RenderState::render_settle_bands`), margins included, that more rows of
/// tiles may fill. Measured on the coffee aisle: at dpr 1 one band of 3 × 3
/// tiles took 290–350 ms, bands of 2 rows 490–610 ms; at dpr 2 bands of one
/// row of 5 tiles took 490–500 ms, bands of 3 rows 550–570 ms.
const SETTLE_BAND_PIXELS: i64 = 4 * 1024 * 1024;

/// The pixels of the widest band, of a single row of tiles, that a settle
/// pass renders: 15 tiles, an 8K view; the surfaces of a wider one would
/// take too much of the GPU's memory.
const SETTLE_ROW_MAX_PIXELS: i64 = 8 * 1024 * 1024;

/// The smallest rect of tiles that holds `tiles`, nil without any.
fn tile_bounds(tiles: &[tiles::Tile]) -> Option<tiles::TileRect> {
    let first = tiles.first()?;
    Some(tiles.iter().fold(
        tiles::TileRect(first.x(), first.y(), first.x(), first.y()),
        |rect, tile| {
            tiles::TileRect(
                rect.x1().min(tile.x()),
                rect.y1().min(tile.y()),
                rect.x2().max(tile.x()),
                rect.y2().max(tile.y()),
            )
        },
    ))
}

/// The rows of tiles of `bounds` that each band of a settle pass renders:
/// one, and more while they fit, with the `margins` round them, in
/// `SETTLE_BAND_PIXELS`, spread evenly over the bands. Nil when a row is
/// wider than `SETTLE_ROW_MAX_PIXELS` allows.
fn settle_band_rows(bounds: tiles::TileRect, margins: skia::ISize) -> Option<i32> {
    let tile = tiles::TILE_SIZE as i64;
    let width = bounds.columns() as i64 * tile + 2 * margins.width as i64;
    let margin = 2 * margins.height as i64;
    let rows = bounds.rows() as i64;
    if rows < 1 || width * (tile + margin) > SETTLE_ROW_MAX_PIXELS {
        return None;
    }
    let fit = ((SETTLE_BAND_PIXELS / width - margin) / tile).max(1);
    let bands = (rows + fit - 1) / fit;
    Some(((rows + bands - 1) / bands) as i32)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Four faces of the coffee aisle at 7 s of its camera walk (dumped from
    /// the CLJS sort): a plank, the front of a pack on it, the top of a pack
    /// of the shelf before, near the viewer, and that shelf's end. The top and
    /// the end spread far left off the board; their orders with the plank went
    /// round in a circle there, which drew the plank over the packs.
    #[test]
    fn what_covers_nothing_on_the_board_needs_no_order() {
        let eye = [640.0, 1560.0, 760.0];
        let faces: [(&str, [[f64; 3]; 4]); 4] = [
            (
                "plank",
                [
                    [297.597, 1715.000, 656.070],
                    [693.827, 1715.000, 280.414],
                    [726.852, 1715.000, 315.247],
                    [330.622, 1715.000, 690.904],
                ],
            ),
            (
                "front",
                [
                    [673.914, 1628.333, 364.059],
                    [717.455, 1628.333, 322.778],
                    [717.455, 1715.000, 322.778],
                    [673.914, 1715.000, 364.059],
                ],
            ),
            (
                "top",
                [
                    [255.667, 1628.333, 716.493],
                    [299.209, 1628.333, 675.212],
                    [321.225, 1628.333, 698.434],
                    [277.683, 1628.333, 739.715],
                ],
            ),
            (
                "upright",
                [
                    [330.622, 1453.000, 690.904],
                    [297.597, 1453.000, 656.070],
                    [297.597, 1981.000, 656.070],
                    [330.622, 1981.000, 690.904],
                ],
            ),
        ];
        let clip = [
            [0.0, 1200.0],
            [1280.0, 1200.0],
            [1280.0, 1920.0],
            [0.0, 1920.0],
        ];
        let layers: Vec<SpaceLayer> = faces
            .iter()
            .map(|(_, corners)| {
                let shown = tilt::visible_corners(corners, eye);
                let polygon = tilt::clip_polygon(&tilt::screen_polygon(&shown, eye), &clip);
                SpaceLayer {
                    id: Uuid::new_v4(),
                    depth: corners.iter().map(|c| c[2]).sum::<f64>() / 4.0,
                    corners: *corners,
                    flat: [[0.0; 2]; 4],
                    eye,
                    bounds: tilt::polygon_box(&polygon),
                    polygon,
                    shown,
                    cuts: Vec::new(),
                }
            })
            .collect();
        assert!(
            layers[0].overlaps(&layers[1]),
            "the plank and the front on it"
        );
        assert!(
            !layers[0].overlaps(&layers[2]),
            "the top meets the plank off the board only"
        );
        assert!(
            !layers[3].overlaps(&layers[0]),
            "the end lies off the board"
        );
        let order = tilt::sorted_by_constraints(
            layers.len(),
            |i| layers[i].bounds,
            |i, j| layers[i].overlaps(&layers[j]),
            |i, j| layers[i].draws_before(i, &layers[j], j),
            |i| layers[i].depth,
        );
        let at = |i| order.iter().position(|&k| k == i).expect("sorted");
        assert!(
            at(0) < at(1),
            "the plank draws before the pack on it: {order:?}"
        );
    }
    use crate::math::Point;
    use crate::shapes::{Frame, Group, Rect as RectType, Shadow, ShadowStyle};

    /// The red a 200×100 rect turned `ry` degrees about Y (seen from 700 px,
    /// as render_shape draws it) paints at its middle, blurred as
    /// `open_shape_draw` opens its draw.
    fn tilted_blur_pixel(ry: f32) -> skia::Color {
        let selrect = Rect::from_xywh(100.0, 150.0, 200.0, 100.0);
        let matrix = tilt::tilt_matrix(
            &selrect,
            &Matrix::new_identity(),
            &tilt::Tilt::new(0.0, ry),
            700.0,
            Point::new(200.0, 200.0),
        )
        .expect("tilted");
        assert!(matrix.has_perspective(), "a tilt has a perspective");
        let mut surface = skia::surfaces::raster_n32_premul((400, 400)).expect("surface");
        let canvas = surface.canvas();
        let blur = skia::image_filters::blur((1.5, 1.5), None, None, None).expect("blur");
        canvas.save();
        open_shape_draw(&matrix, Some(&blur), |step| match step {
            DrawStep::BlurLayer(filter) => {
                let mut layer = skia::Paint::default();
                layer.set_image_filter(filter.clone());
                canvas.save_layer(&skia::canvas::SaveLayerRec::default().paint(&layer));
            }
            DrawStep::Matrix(matrix) => {
                canvas.concat(matrix);
            }
        });
        let mut red = skia::Paint::default();
        red.set_color(skia::Color::RED);
        canvas.draw_rect(selrect, &red);
        canvas.restore();
        canvas.restore();
        let middle = tilt::project_point(&matrix, Point::new(200.0, 200.0)).expect("shows");
        let image = surface.image_snapshot();
        let pixmap = image.peek_pixels().expect("pixels");
        pixmap.get_color((middle.x as i32, middle.y as i32))
    }

    #[test]
    fn a_layer_that_passes_the_viewer_draws_only_what_is_in_front_of_it() {
        // a floor 4000 px long turned along the depth, its left end past a
        // viewer 700 px away
        let mut shape = Shape::new(Uuid::new_v4());
        shape.set_selrect(-1800.0, 150.0, 2200.0, 250.0);
        let selrect = shape.selrect;
        let projection = tilt::tilt_matrix(
            &selrect,
            &Matrix::new_identity(),
            &tilt::Tilt::new(0.0, 89.0),
            700.0,
            Point::new(200.0, 200.0),
        )
        .expect("tilted");
        let clip = view_clip_path(&shape, &projection).expect("it reaches the viewer");
        let mut surface = skia::surfaces::raster_n32_premul((400, 400)).expect("surface");
        let canvas = surface.canvas();
        canvas.save();
        canvas.concat(&projection);
        canvas.clip_path(&clip, skia::ClipOp::Intersect, false);
        let mut red = skia::Paint::default();
        red.set_color(skia::Color::RED);
        canvas.draw_rect(selrect, &red);
        canvas.restore();
        // where it shows: its part in front of the viewer, as it is seen
        let corners = [
            Point::new(selrect.left, selrect.top),
            Point::new(selrect.right, selrect.top),
            Point::new(selrect.right, selrect.bottom),
            Point::new(selrect.left, selrect.bottom),
        ];
        let shown: Vec<Point> = tilt::visible_polygon(&projection, &corners)
            .iter()
            .map(|p| tilt::project_point(&projection, *p).expect("shows"))
            .collect();
        let area = skia::Path::polygon(&shown, true, None, None);
        let image = surface.image_snapshot();
        let pixmap = image.peek_pixels().expect("pixels");
        let mut painted = 0;
        for y in 0..400 {
            for x in 0..400 {
                if pixmap.get_color((x, y)).a() == 0 {
                    continue;
                }
                painted += 1;
                let near = [(0.0, 0.0), (1.0, 0.0), (0.0, 1.0), (1.0, 1.0)]
                    .iter()
                    .any(|(dx, dy)| area.contains((x as f32 + dx, y as f32 + dy)));
                assert!(near, "painted at {x},{y}, where it does not show");
            }
        }
        assert!(painted > 0, "its far part shows");
        // a layer in front of the viewer needs no cut
        let mut small = Shape::new(Uuid::new_v4());
        small.set_selrect(100.0, 150.0, 300.0, 250.0);
        let whole = tilt::tilt_matrix(
            &small.selrect,
            &Matrix::new_identity(),
            &tilt::Tilt::new(0.0, 60.0),
            700.0,
            Point::new(200.0, 200.0),
        )
        .expect("tilted");
        assert!(view_clip_path(&small, &whole).is_none());
    }

    #[test]
    fn a_board_that_reaches_the_viewer_clips_to_what_shows_of_it() {
        let tilted = |selrect: &Rect, z: f32| {
            let m = tilt::model44(
                selrect,
                &Matrix::new_identity(),
                Some(&tilt::Tilt::new(0.0, 89.0)),
                z,
            )
            .expect("leaves the plane");
            tilt::seen(&m, 700.0, Point::new(200.0, 200.0))
        };
        let long = Rect::from_xywh(-1800.0, 150.0, 4000.0, 100.0);
        let cut = cut_clip_path(&long, &tilted(&long, 0.0)).expect("cut");
        assert!(!cut.is_empty(), "its far part clips what it holds");
        let small = Rect::from_xywh(100.0, 150.0, 200.0, 100.0);
        assert!(
            cut_clip_path(&small, &tilted(&small, 0.0)).is_none(),
            "a rect, in front of the viewer"
        );
        assert!(
            cut_clip_path(&small, &tilted(&small, 3000.0)).is_some_and(|p| p.is_empty()),
            "nothing, behind it"
        );
        assert!(cut_clip_path(&small, &Matrix::new_identity()).is_none());
    }

    #[test]
    fn a_tilted_shape_with_a_blur_draws_up_to_edge_on() {
        for ry in [30.0, 60.0, 80.0] {
            assert_eq!(tilted_blur_pixel(ry).r(), 255, "turned {ry}°, blurred");
        }
    }

    #[test]
    fn a_blurred_shape_blurs_only_the_surfaces_it_draws_on() {
        let mut shape = Shape::new(Uuid::new_v4());
        shape.set_selrect(0.0, 0.0, 100.0, 100.0);
        assert_eq!(
            blurred_surfaces(&shape, false, false),
            (false, false),
            "its fills"
        );

        shape.add_stroke(Stroke::new_center_stroke(
            4.0,
            crate::shapes::StrokeStyle::Solid,
            None,
            None,
            None,
            None,
        ));
        assert_eq!(
            blurred_surfaces(&shape, false, false),
            (true, false),
            "a stroke"
        );
        assert_eq!(
            blurred_surfaces(&shape, true, false),
            (false, false),
            "a clipped board draws its strokes later"
        );

        shape.add_shadow(Shadow::new(
            skia::Color::BLACK,
            4.0,
            0.0,
            (2.0, 2.0),
            ShadowStyle::Inner,
            false,
        ));
        assert_eq!(
            blurred_surfaces(&shape, false, false),
            (true, true),
            "an inner shadow"
        );
        assert_eq!(
            blurred_surfaces(&shape, false, true),
            (true, false),
            "fast mode draws no inner shadows"
        );
    }

    #[test]
    fn a_layer_at_opacity_0_shows_nothing_but_what_ignores_its_opacity() {
        use crate::shapes::{Blur, BlurType};
        let mut shape = Shape::new(Uuid::new_v4());
        shape.set_selrect(0.0, 0.0, 100.0, 100.0);
        assert!(!shows_nothing(&shape), "opaque");
        shape.set_opacity(0.01);
        assert!(!shows_nothing(&shape), "almost transparent");
        shape.set_opacity(0.0);
        assert!(shows_nothing(&shape), "transparent");

        shape.set_background_blur(Some(Blur::new(BlurType::BackgroundBlur, false, 8.0)));
        assert!(!shows_nothing(&shape), "its background blur");
        shape.set_background_blur(Some(Blur::new(BlurType::BackgroundBlur, true, 8.0)));
        assert!(shows_nothing(&shape), "a hidden background blur");

        shape.set_shape_type(Type::Frame(Frame::default()));
        shape.set_clip(true);
        shape.set_blur(Some(Blur::new(BlurType::LayerBlur, false, 4.0)));
        shape.add_shadow(Shadow::new(
            skia::Color::BLACK,
            4.0,
            0.0,
            (2.0, 2.0),
            ShadowStyle::Drop,
            false,
        ));
        assert!(
            !shows_nothing(&shape),
            "the shadows of a clipped, blurred board"
        );
        shape.set_clip(false);
        assert!(
            shows_nothing(&shape),
            "the shadows of a board that does not clip"
        );
    }

    #[test]
    fn a_flat_shape_blurs_after_its_matrix() {
        let mut steps = Vec::new();
        let blur = skia::image_filters::blur((1.5, 1.5), None, None, None).expect("blur");
        open_shape_draw(&Matrix::translate((10.0, 0.0)), Some(&blur), |step| {
            steps.push(matches!(step, DrawStep::Matrix(_)))
        });
        assert_eq!(steps, [true, false], "its matrix, then its blur");
    }

    #[test]
    fn a_moved_svg_element_restores_the_canvas() {
        let mut svg = Shape::new(Uuid::new_v4());
        svg.set_svg_raw_content("<svg xmlns=\"http://www.w3.org/2000/svg\"></svg>".to_string());
        svg.set_selrect(0.0, 0.0, 100.0, 100.0);
        assert!(
            !shape_draw_needs_save(&svg, false, false),
            "at rest it changes nothing"
        );

        svg.apply_transform(&Matrix::translate((40.0, 0.0)));
        assert!(svg.transform.is_identity(), "a move only moves its box");
        assert!(
            shape_draw_needs_save(&svg, false, false),
            "but its content moves on the canvas"
        );

        let mut rect = Shape::new(Uuid::new_v4());
        rect.set_shape_type(Type::Rect(RectType::default()));
        rect.set_selrect(0.0, 0.0, 100.0, 100.0);
        rect.apply_transform(&Matrix::translate((40.0, 0.0)));
        assert!(
            !shape_draw_needs_save(&rect, false, false),
            "a moved rect draws in place"
        );
    }

    /// A board, a 3D space group holding a platform at depth 0, a rim at 10
    /// and a 3D space group, the cube, whose lid is at 50: front first.
    fn platform_with_cube(cube_fill: bool) -> (crate::state::ShapesPool, Uuid, [Uuid; 4]) {
        use crate::state::ShapesPool;
        let mut pool = ShapesPool::new();
        pool.initialize(6);
        let [board_id, scene_id, platform_id, rim_id, cube_id, lid_id] =
            [(); 6].map(|_| Uuid::new_v4());
        {
            let board = pool.add_shape(board_id);
            board.set_shape_type(Type::Frame(Frame::default()));
            board.set_selrect(0.0, 0.0, 400.0, 400.0);
            board.children = vec![scene_id];
        }
        {
            let scene = pool.add_shape(scene_id);
            scene.set_shape_type(Type::Group(Group::default()));
            scene.set_selrect(0.0, 0.0, 400.0, 400.0);
            scene.set_parent(board_id);
            scene.set_depth(0.0, true);
            scene.children = vec![cube_id, rim_id, platform_id];
        }
        {
            let cube = pool.add_shape(cube_id);
            cube.set_shape_type(Type::Group(Group::default()));
            cube.set_selrect(150.0, 150.0, 250.0, 250.0);
            cube.set_parent(scene_id);
            cube.set_depth(0.0, true);
            if cube_fill {
                cube.set_fills(vec![crate::shapes::Fill::Solid(crate::shapes::SolidColor(
                    skia::Color::RED,
                ))]);
            }
            cube.children = vec![lid_id];
        }
        for (id, parent, rect, z) in [
            (platform_id, scene_id, (0.0, 0.0, 400.0, 400.0), 0.0),
            (rim_id, scene_id, (20.0, 20.0, 380.0, 380.0), 10.0),
            (lid_id, cube_id, (150.0, 150.0, 250.0, 250.0), 50.0),
        ] {
            let shape = pool.add_shape(id);
            shape.set_shape_type(Type::Rect(RectType::default()));
            shape.set_selrect(rect.0, rect.1, rect.2, rect.3);
            shape.set_parent(parent);
            shape.set_depth(z, false);
        }
        pool.mark_tilts();
        (pool, scene_id, [platform_id, rim_id, cube_id, lid_id])
    }

    #[test]
    fn every_path_that_paints_a_text_sees_its_units_from_the_board() {
        let shape = Shape::new(Uuid::new_v4());
        let mut distances = HashMap::new();
        assert!(matches!(
            with_unit_distance(&distances, &shape),
            Cow::Borrowed(_)
        ));
        distances.insert(shape.id, None);
        assert_eq!(
            with_unit_distance(&distances, &shape).text_unit_distance,
            None
        );
        distances.insert(shape.id, Some(800.0));
        let seen = with_unit_distance(&distances, &shape);
        assert_eq!(seen.text_unit_distance, Some(800.0));
        assert!(matches!(
            with_unit_distance(&distances, &seen),
            Cow::Borrowed(_)
        ));
    }

    /// A board with perspective holding a 3D space group of two cards of
    /// 200 × 100 at the same place, `a` turned about Y by `ry_a`, `b` by
    /// `ry_b`: front first as the layers panel has them, `b` on top.
    fn crossing_cards(ry_a: f32, ry_b: f32) -> (crate::state::ShapesPool, Uuid, [Uuid; 2]) {
        use crate::state::ShapesPool;
        let mut pool = ShapesPool::new();
        pool.initialize(4);
        let [board_id, scene_id, a_id, b_id] = [(); 4].map(|_| Uuid::new_v4());
        {
            let board = pool.add_shape(board_id);
            board.set_shape_type(Type::Frame(Frame::default()));
            board.set_selrect(0.0, 0.0, 400.0, 400.0);
            board.set_perspective(Some(800.0), (0.5, 0.5), false);
            board.children = vec![scene_id];
        }
        {
            let scene = pool.add_shape(scene_id);
            scene.set_shape_type(Type::Group(Group::default()));
            scene.set_selrect(100.0, 150.0, 300.0, 250.0);
            scene.set_parent(board_id);
            scene.set_depth(0.0, true);
            scene.children = vec![b_id, a_id];
        }
        for (id, ry) in [(a_id, ry_a), (b_id, ry_b)] {
            let card = pool.add_shape(id);
            card.set_shape_type(Type::Rect(RectType::default()));
            card.set_selrect(100.0, 150.0, 300.0, 250.0);
            card.set_parent(scene_id);
            card.set_tilt(Some(tilt::Tilt::new(0.0, ry)), false);
        }
        pool.mark_tilts();
        (pool, scene_id, [a_id, b_id])
    }

    #[test]
    fn cards_that_cross_draw_in_parts_on_each_side_of_the_other() {
        let (pool, scene_id, [a, b]) = crossing_cards(40.0, -40.0);
        let scene = pool.get(&scene_id).expect("scene");
        let parts = sort_z_index_cut(&pool, scene, scene.children_ids(false));
        assert_eq!(parts.len(), 3, "one of them in two parts: {parts:?}");
        let (split, whole) = if parts.iter().filter(|(id, _)| *id == a).count() == 2 {
            (a, b)
        } else {
            (b, a)
        };
        let ids: Vec<Uuid> = parts.iter().map(|(id, _)| *id).collect();
        assert_eq!(
            ids,
            vec![split, whole, split],
            "its part in front, the other, its part behind"
        );
        assert!(parts[1].1.is_empty(), "the other draws whole");
        let (front, back) = (&parts[0].1, &parts[2].1);
        assert_eq!((front.len(), back.len()), (1, 1));
        assert_eq!(front[0], back[0].reversed(), "the two sides of one line");
        // they cross along the middle of the cards, x 200 before their tilts
        for p in [front[0].from, front[0].to] {
            assert!((p[0] - 200.0).abs() < 1e-6, "{p:?}");
        }
        assert!(
            !sort_z_index(&pool, scene, scene.children_ids(false)).contains(&Uuid::nil()),
            "other walks see each layer once"
        );
        assert_eq!(
            sort_z_index(&pool, scene, scene.children_ids(false)).len(),
            2
        );
    }

    #[test]
    fn a_group_holding_a_layer_out_of_its_plane_draws_no_flat_image() {
        let (pool, scene_id, [a, _]) = crossing_cards(40.0, -40.0);
        let scene = pool.get(&scene_id).expect("scene");
        let mut cache = HashMap::new();
        assert!(
            holds_three_d(&mut cache, scene, &pool),
            "its cards turn in 3D"
        );
        assert!(
            !holds_three_d(&mut cache, pool.get(&a).expect("card"), &pool),
            "a card holds none"
        );
        assert_eq!(cache.get(&scene_id), Some(&true), "kept for the pass");
    }

    #[test]
    fn a_frame_keeps_the_order_of_a_3d_space_for_all_its_tiles() {
        let (pool, scene_id, _) = crossing_cards(40.0, -40.0);
        let scene = pool.get(&scene_id).expect("scene");
        let ids = scene.children_ids(false);
        assert!(pool.begin_tilts());
        let first = sort_z_index_cut(&pool, scene, ids.clone());
        assert!(
            Rc::ptr_eq(&first, &sort_z_index_cut(&pool, scene, ids.clone())),
            "kept"
        );
        let other: Vec<Uuid> = ids.iter().rev().copied().collect();
        assert!(
            !Rc::ptr_eq(&first, &sort_z_index_cut(&pool, scene, other)),
            "not for other layers"
        );
        pool.end_tilts();
        assert!(
            !Rc::ptr_eq(&first, &sort_z_index_cut(&pool, scene, ids)),
            "until the frame ends"
        );
    }

    #[test]
    fn cards_that_do_not_cross_draw_whole() {
        let (pool, scene_id, _) = crossing_cards(40.0, 40.0);
        let scene = pool.get(&scene_id).expect("scene");
        let parts = sort_z_index_cut(&pool, scene, scene.children_ids(false));
        assert_eq!(parts.len(), 2, "in one plane, in their order");
        assert!(parts.iter().all(|(_, cuts)| cuts.is_empty()));
    }

    #[test]
    fn the_layers_of_a_3d_space_group_in_a_3d_space_sort_with_its_layers() {
        let (pool, scene_id, [platform, rim, _, lid]) = platform_with_cube(false);
        let scene = pool.get(&scene_id).expect("scene");
        let ids = sort_z_index(&pool, scene, scene.children_ids(false));
        assert_eq!(ids, vec![lid, rim, platform], "the lid in front of the rim");
    }

    #[test]
    fn a_3d_space_group_whose_layers_take_its_fills_sorts_as_one() {
        let (pool, scene_id, [_, _, cube, _]) = platform_with_cube(true);
        let scene = pool.get(&scene_id).expect("scene");
        let ids = sort_z_index(&pool, scene, scene.children_ids(false));
        assert!(ids.contains(&cube));
    }

    fn shadowed_group(style: ShadowStyle) -> Shape {
        let mut group = Shape::new(Uuid::new_v4());
        group.set_shape_type(Type::Group(Group {
            masked: false,
            ..Default::default()
        }));
        group.set_selrect(0.0, 0.0, 100.0, 100.0);
        group.add_shadow(Shadow::new(
            skia::Color::BLACK,
            4.0,
            0.0,
            (8.0, 8.0),
            style,
            false,
        ));
        group
    }

    /// The walker opens the layer on one pass and closes it on a later one,
    /// between which fast mode or the zoom may change: the save stack must
    /// come back to where it was whatever they were at each.
    #[test]
    fn the_inner_shadow_layer_of_a_plain_group_is_balanced() {
        let group = shadowed_group(ShadowStyle::Inner);
        let mut surface = skia::surfaces::raster_n32_premul((100, 100)).expect("surface");
        let canvas = surface.canvas();
        let base = canvas.save_count();

        for (scale, skip_shadows) in [(1.0, false), (1.0, true), (0.05, false), (4.0, false)] {
            open_group_inner_shadow_layer(canvas, &group, scale, skip_shadows);
            assert_eq!(
                canvas.save_count(),
                base + 1,
                "a layer or a save at {scale}, {skip_shadows}"
            );
            close_group_inner_shadow_layer(canvas, &group);
            assert_eq!(canvas.save_count(), base, "back where it was");
        }
    }

    /// As the walker draws it: what the group holds in the inner layer, in
    /// the layer that casts its shadow.
    fn masked_group_pixel(group: &Shape) -> skia::Color {
        let mut surface = skia::surfaces::raster_n32_premul((100, 100)).expect("surface");
        let canvas = surface.canvas();
        let filter = group.masked_group_layer_filter(1.0, false, false);
        let outer = masked_group_layer_paint(group, filter);
        canvas.save_layer(&skia::canvas::SaveLayerRec::default().paint(&outer));
        let inner = shape_layer_paint(group);
        canvas.save_layer(&skia::canvas::SaveLayerRec::default().paint(&inner));
        let mut red = skia::Paint::default();
        red.set_color(skia::Color::RED);
        canvas.draw_rect(Rect::from_xywh(30.0, 30.0, 40.0, 40.0), &red);
        canvas.restore();
        canvas.restore();
        let image = surface.image_snapshot();
        let pixmap = image.peek_pixels().expect("pixels");
        pixmap.get_color((50, 50))
    }

    #[test]
    fn a_see_through_masked_group_shows_no_shadow_through_what_it_holds() {
        let mut group = shadowed_group(ShadowStyle::Drop);
        group.set_shape_type(Type::Group(Group {
            masked: true,
            ..Default::default()
        }));
        group.set_opacity(0.5);

        let pixel = masked_group_pixel(&group);
        assert!(
            (pixel.a() as i32 - 128).abs() <= 1,
            "as see-through as the group: {pixel:?}"
        );
        assert_eq!(
            (pixel.r(), pixel.g(), pixel.b()),
            (255, 0, 0),
            "red, not darkened by the shadow under it"
        );
    }

    #[test]
    fn no_inner_shadow_layer_for_other_shapes() {
        let mut surface = skia::surfaces::raster_n32_premul((100, 100)).expect("surface");
        let canvas = surface.canvas();
        let base = canvas.save_count();

        let mut masked = shadowed_group(ShadowStyle::Inner);
        masked.set_shape_type(Type::Group(Group {
            masked: true,
            ..Default::default()
        }));
        let mut rect = shadowed_group(ShadowStyle::Inner);
        rect.set_shape_type(Type::Rect(RectType::default()));

        for shape in [shadowed_group(ShadowStyle::Drop), masked, rect] {
            open_group_inner_shadow_layer(canvas, &shape, 1.0, false);
            assert_eq!(canvas.save_count(), base, "none for {:?}", shape.shape_type);
            close_group_inner_shadow_layer(canvas, &shape);
            assert_eq!(canvas.save_count(), base);
        }
    }

    fn frame(clip: bool) -> Shape {
        let mut shape = Shape::new(Uuid::new_v4());
        shape.set_shape_type(Type::Frame(Frame::default()));
        shape.set_selrect(10.0, 20.0, 110.0, 120.0);
        shape.clip_content = clip;
        shape
    }

    fn group(masked: bool) -> Shape {
        let mut shape = Shape::new(Uuid::new_v4());
        shape.set_shape_type(Type::Group(Group {
            masked,
            ..Default::default()
        }));
        shape.set_selrect(10.0, 20.0, 110.0, 120.0);
        shape
    }

    fn rect() -> Shape {
        let mut shape = Shape::new(Uuid::new_v4());
        shape.set_shape_type(Type::Rect(RectType::default()));
        shape.set_selrect(10.0, 20.0, 110.0, 120.0);
        shape
    }

    /// Both exit passes of a masked group, in walker order.
    fn exit_masked_group(focus: &mut FocusMode, group: &Shape) {
        for visited_mask in [false, true] {
            if exit_closes_focus_scope(group, visited_mask) {
                focus.exit(&group.id);
            }
        }
    }

    #[test]
    fn a_masked_group_closes_its_focus_scope_on_the_mask_pass_only() {
        let masked = group(true);

        assert!(!exit_closes_focus_scope(&masked, false));
        assert!(exit_closes_focus_scope(&masked, true));
    }

    #[test]
    fn every_other_shape_closes_its_focus_scope_on_its_single_exit() {
        for shape in [frame(true), frame(false), group(false), rect()] {
            assert!(
                exit_closes_focus_scope(&shape, false),
                "{:?} exits once and must close its scope there",
                shape.shape_type
            );
        }
    }

    /// The mask shape renders between the two exit passes, so it must still be
    /// inside the group's focus scope.
    #[test]
    fn a_masked_group_leaves_the_focus_depth_as_it_found_it() {
        let masked = group(true);
        let mut focus = FocusMode::new();

        focus.enter(&masked.id);
        if exit_closes_focus_scope(&masked, false) {
            focus.exit(&masked.id);
        }
        assert!(focus.is_active(), "the mask pass renders inside the group");

        if exit_closes_focus_scope(&masked, true) {
            focus.exit(&masked.id);
        }
        assert!(!focus.is_active());
    }

    /// GH-11805: a clipped frame paints its border on exit, gated on the focus
    /// depth, so a masked group sibling must not eat a level of it.
    #[test]
    fn a_frame_keeps_its_focus_scope_after_a_masked_group_sibling() {
        let board = frame(true);
        let first = (frame(true), group(true));
        let second = (frame(true), group(true));

        let mut focus = FocusMode::new();
        focus.enter(&board.id);

        for (container, masked) in [&first, &second] {
            focus.enter(&container.id);
            focus.enter(&masked.id);
            exit_masked_group(&mut focus, masked);

            assert!(
                focus.is_active(),
                "the frame must still be in focus to draw its border"
            );
            focus.exit(&container.id);
        }

        assert!(focus.is_active(), "the board is still open");
        focus.exit(&board.id);
        assert!(!focus.is_active());
    }

    /// The mask shape is an alpha silhouette and must not inherit the group's
    /// fills, so the content pass is the one that pops.
    #[test]
    fn a_masked_group_pops_the_nested_stacks_on_the_content_pass_only() {
        let masked = group(true);

        assert!(exit_pops_nested_stacks(&masked, false));
        assert!(!exit_pops_nested_stacks(&masked, true));
    }

    #[test]
    fn a_masked_group_leaves_the_nested_stacks_as_it_found_them() {
        let board = frame(true);
        let masked = group(true);
        let mut nested_fills: Vec<Vec<Fill>> = vec![];

        nested_fills.push(board.fills.to_vec());
        let depth_inside_the_board = nested_fills.len();

        nested_fills.push(masked.fills.to_vec());
        for visited_mask in [false, true] {
            if exit_pops_nested_stacks(&masked, visited_mask) {
                nested_fills.pop();
            }
        }

        assert_eq!(nested_fills.len(), depth_inside_the_board);
    }

    #[test]
    fn the_exit_pass_draws_only_the_strokes_it_has() {
        let stroked = |mut shape: Shape, inner: bool| {
            let style = crate::shapes::StrokeStyle::Solid;
            shape.add_stroke(if inner {
                Stroke::new_inner_stroke(4.0, style, None, None, None, None)
            } else {
                Stroke::new_outer_stroke(4.0, style, None, None, None, None)
            });
            shape
        };

        assert!(
            !exit_has_strokes(&frame(true)),
            "a clipped board without strokes"
        );
        assert!(!exit_has_strokes(&group(false)), "a group without strokes");
        assert!(
            exit_has_strokes(&stroked(frame(true), false)),
            "a clipped board's stroke"
        );
        assert!(
            exit_has_strokes(&stroked(frame(false), true)),
            "a board's inner stroke"
        );
        assert!(
            !exit_has_strokes(&stroked(frame(false), false)),
            "the outer stroke of a board that shows its overflow, drawn before"
        );
        assert!(exit_has_strokes(&rect()), "a shape that inherits fills");
    }

    #[test]
    fn a_shape_draws_with_a_blur_of_its_own_only_where_it_changes() {
        let blur = Blur::new(BlurType::LayerBlur, false, 4.0);
        let nested = Blur::new(BlurType::LayerBlur, false, 5.0);
        let hidden = Blur::new(BlurType::LayerBlur, true, 4.0);
        let not_combined = |_: Option<Blur>| -> Option<Blur> { unreachable!() };

        // fast mode: none, so a shape without one stays as it is (no copy)
        assert_eq!(
            drawn_layer_blur(None, false, false, true, not_combined),
            None
        );
        assert_eq!(
            drawn_layer_blur(Some(blur), false, false, true, not_combined),
            None
        );
        // the nested blurs round it
        assert_eq!(
            drawn_layer_blur(None, false, false, false, |_| Some(nested)),
            Some(nested)
        );
        assert_eq!(
            drawn_layer_blur(Some(hidden), false, false, false, |_| None),
            Some(hidden)
        );
        // a clipped board that blurs as a layer
        assert_eq!(
            drawn_layer_blur(Some(blur), true, false, false, not_combined),
            None
        );
        assert_eq!(
            drawn_layer_blur(Some(blur), true, true, false, not_combined),
            None
        );
        assert_eq!(
            drawn_layer_blur(Some(blur), false, true, false, not_combined),
            Some(blur)
        );
    }

    #[test]
    fn only_the_content_pass_draws_strokes_over_children() {
        let masked = group(true);

        assert!(exit_draws_strokes_over_children(&masked, false));
        assert!(!exit_draws_strokes_over_children(&masked, true));
    }

    #[test]
    fn a_drag_crop_is_drawn_only_at_the_zoom_it_was_captured_at() {
        assert!(same_scale(2.0, 2.0));
        assert!(same_scale(1.123_456_7, 1.123_456_7));
        assert!(!same_scale(2.0, 2.25));
        assert!(!same_scale(1.0, 1.001));
    }

    #[test]
    fn append_child_clip_leaves_the_stack_alone_for_a_non_clipping_shape() {
        let shape = frame(false);
        assert!(NodeRenderState::append_child_clip(&shape, None, None, None, None).is_none());

        let existing: ClipStack = vec![(
            Rect::from_ltrb(0.0, 0.0, 10.0, 10.0),
            None,
            Matrix::new_identity(),
        )];
        let stack = NodeRenderState::append_child_clip(&shape, Some(existing), None, None, None)
            .expect("the incoming stack is returned as-is");
        assert_eq!(stack.len(), 1);
    }

    #[test]
    fn append_child_clip_adds_the_selrect_of_a_clipping_shape() {
        let shape = frame(true);
        let stack = NodeRenderState::append_child_clip(&shape, None, None, None, None)
            .expect("a clipping shape starts a stack");

        assert_eq!(stack.len(), 1);
        assert_eq!(stack[0].0, shape.selrect());
    }

    #[test]
    fn append_child_clip_stacks_nested_clips() {
        let outer = frame(true);
        let mut inner = frame(true);
        inner.set_selrect(30.0, 40.0, 60.0, 70.0);

        let stack = NodeRenderState::append_child_clip(&outer, None, None, None, None);
        let stack = NodeRenderState::append_child_clip(&inner, stack, None, None, None)
            .expect("both clips are kept");

        assert_eq!(stack.len(), 2);
        assert_eq!(stack[0].0, outer.selrect());
        assert_eq!(stack[1].0, inner.selrect());
    }

    /// The silhouette recursion and the main walker must narrow the clip by the
    /// same rule, or a drop shadow stops matching the shape that casts it.
    #[test]
    fn append_child_clip_agrees_with_get_children_clip_bounds() {
        let mut masked = Shape::new(Uuid::new_v4());
        masked.set_shape_type(Type::Group(Group {
            masked: true,
            ..Default::default()
        }));
        masked.set_selrect(0.0, 0.0, 50.0, 50.0);

        for shape in [frame(true), frame(false), masked] {
            for clip_inset in [None, Some(2.0)] {
                let node = NodeRenderState {
                    id: Uuid::new_v4(),
                    visited_children: false,
                    clip_bounds: None,
                    visited_mask: false,
                    mask: None,
                    flattened: false,
                };

                let walker = node.get_children_clip_bounds(&shape, None, clip_inset, None);
                let silhouette =
                    NodeRenderState::append_child_clip(&shape, None, None, clip_inset, None);

                assert_eq!(
                    walker.as_ref().map(|s| s.len()),
                    silhouette.as_ref().map(|s| s.len())
                );
                assert_eq!(
                    walker.map(|s| s[0].0),
                    silhouette.map(|s| s[0].0),
                    "clip rect disagreement for {:?} inset {clip_inset:?}",
                    shape.shape_type
                );
            }
        }
    }

    #[test]
    fn append_child_clip_applies_the_inset() {
        let mut shape = Shape::new(Uuid::new_v4());
        shape.set_shape_type(Type::Rect(RectType::default()));
        shape.set_selrect(0.0, 0.0, 100.0, 100.0);
        shape.clip_content = true;

        let stack = NodeRenderState::append_child_clip(&shape, None, None, Some(2.0), None)
            .expect("a clipping shape starts a stack");

        assert_eq!(stack[0].0, Rect::from_ltrb(2.0, 2.0, 98.0, 98.0));
    }

    #[test]
    fn the_one_pass_render_takes_frames_that_change_most_tiles() {
        let playing = PassRequest {
            interactive: true,
            visible: 12,
            uncached: 9,
            ..Default::default()
        };
        let viewer = PassRequest {
            sync_render: true,
            base_object: true,
            viewer_frame: true,
            visible: 12,
            uncached: 12,
            ..Default::default()
        };
        // the preview plays in one pass in full quality as in fast mode: the
        // quality takes no part
        assert!(viewport_pass_wanted(playing));
        assert!(viewport_pass_wanted(viewer));
        assert!(viewport_pass_wanted(PassRequest {
            uncached: 6,
            ..playing
        }));

        let tiles = [
            (
                "a tile or two of a drag",
                PassRequest {
                    uncached: 5,
                    ..playing
                },
            ),
            (
                "a single visible tile",
                PassRequest {
                    visible: 1,
                    uncached: 1,
                    ..playing
                },
            ),
            (
                "a settled render",
                PassRequest {
                    interactive: false,
                    ..playing
                },
            ),
            (
                "a thumbnail or an export",
                PassRequest {
                    sync_render: true,
                    ..playing
                },
            ),
            (
                "a board without its animation playing",
                PassRequest {
                    viewer_frame: false,
                    ..viewer
                },
            ),
            (
                "a masked pass of the view mode",
                PassRequest {
                    masked: true,
                    ..viewer
                },
            ),
            (
                "some shapes only",
                PassRequest {
                    filtered: true,
                    ..playing
                },
            ),
        ];
        for (what, request) in tiles {
            assert!(!viewport_pass_wanted(request), "{what}");
        }
    }

    #[test]
    fn a_render_that_renews_most_tiles_renders_them_in_bands() {
        // the end of a drag, a zoom, a page that opens
        let renewing = PassRequest {
            visible: 12,
            uncached: 9,
            ..Default::default()
        };
        assert!(settle_pass_wanted(renewing));
        assert!(settle_pass_wanted(PassRequest {
            uncached: 6,
            ..renewing
        }));
        // as many shapes as the coffee aisle holds a tile, and more
        assert!(settle_pass_wanted(PassRequest {
            shapes: 9 * 1000,
            ..renewing
        }));
        // its shapes spread over its tiles, as at zoom to fit
        assert!(settle_pass_wanted(PassRequest {
            shapes: 6406,
            distinct: 5332,
            ..renewing
        }));
        // the shapes not counted yet
        assert!(settle_pass_wanted(PassRequest {
            shapes: 9 * 400,
            distinct: 0,
            ..renewing
        }));
        // a preview that plays keeps its own pass
        assert!(!viewport_pass_wanted(renewing));

        let tiles = [
            (
                "a tile or two of a drag",
                PassRequest {
                    uncached: 5,
                    ..renewing
                },
            ),
            (
                "a single tile",
                PassRequest {
                    visible: 1,
                    uncached: 1,
                    ..renewing
                },
            ),
            (
                "many small shapes, as 3000 boards",
                PassRequest {
                    shapes: 9 * 3500,
                    ..renewing
                },
            ),
            (
                "shapes each in a tile, as 3000 boards at 3.3 %",
                PassRequest {
                    shapes: 2691,
                    distinct: 2624,
                    ..renewing
                },
            ),
            (
                "a transform that runs",
                PassRequest {
                    interactive: true,
                    ..renewing
                },
            ),
            (
                "fast mode",
                PassRequest {
                    fast: true,
                    ..renewing
                },
            ),
            (
                "a phone or a tablet",
                PassRequest {
                    no_bands: true,
                    ..renewing
                },
            ),
            (
                "a thumbnail or an export",
                PassRequest {
                    sync_render: true,
                    ..renewing
                },
            ),
            (
                "a board of the view mode",
                PassRequest {
                    base_object: true,
                    ..renewing
                },
            ),
            (
                "some shapes only",
                PassRequest {
                    filtered: true,
                    ..renewing
                },
            ),
        ];
        for (what, request) in tiles {
            assert!(!settle_pass_wanted(request), "{what}");
        }
    }

    #[test]
    fn a_board_clips_a_pixel_by_how_much_of_it_lies_inside() {
        // a hard clip, as `apply_clip_stack_to_surfaces` makes it, of what
        // spills over the right edge of a board at `right`: whether the
        // column of pixels from x 10 to 11 shows
        let shows = |right: f32, scale: f32| {
            let mut surface = skia::surfaces::raster_n32_premul((20, 4)).expect("surface");
            let canvas = surface.canvas();
            canvas.clear(skia::Color::TRANSPARENT);
            canvas.scale((scale, scale));
            let board = Rect::from_ltrb(0.0, 0.0, right / scale, 4.0 / scale);
            canvas.clip_rect(outset_clip(board, scale), skia::ClipOp::Intersect, false);
            let mut paint = skia::Paint::default();
            paint.set_color(skia::Color::RED);
            canvas.draw_rect(Rect::from_ltrb(0.0, 0.0, 20.0 / scale, 4.0 / scale), &paint);
            let pixels = surface.peek_pixels().expect("pixels");
            (
                pixels.get_color((9, 1)) == skia::Color::RED,
                pixels.get_color((10, 1)) == skia::Color::RED,
            )
        };
        for scale in [1.0, 2.0, 0.5] {
            // its edge on a pixel border: the pixel past it stays out, as
            // bands and tiles round their origins apart (90c85aef7e)
            assert_eq!(
                shows(10.0, scale),
                (true, false),
                "on a border, scale {scale}"
            );
            // 6 % of the pixel inside: it shows
            assert_eq!(shows(10.06, scale), (true, true), "6 % in, scale {scale}");
            // 4 % inside: it does not
            assert_eq!(shows(10.04, scale), (true, false), "4 % in, scale {scale}");
        }
    }

    #[test]
    fn a_band_goes_on_only_as_it_was_planned() {
        let steps = [
            ("the first band", (None, 7, true, true), BandStep::Start),
            (
                "a band a frame stopped in",
                (Some(7), 7, true, true),
                BandStep::Resume,
            ),
            (
                "tiles invalidated since it stopped",
                (Some(6), 7, true, true),
                BandStep::Restart,
            ),
            (
                "a pan or a zoom since",
                (Some(7), 7, false, true),
                BandStep::Drop,
            ),
            (
                "a pan before a band started",
                (None, 7, false, true),
                BandStep::Drop,
            ),
            (
                "a transform or fast mode since",
                (Some(7), 7, true, false),
                BandStep::Drop,
            ),
            (
                "a transform and tiles invalidated since",
                (Some(6), 7, true, false),
                BandStep::Drop,
            ),
            (
                "fast mode before a band started",
                (None, 7, true, false),
                BandStep::Drop,
            ),
        ];
        for (what, (walk_epoch, epoch, same_view, quiet), step) in steps {
            assert_eq!(
                band_step(walk_epoch, epoch, same_view, quiet),
                step,
                "{what}"
            );
        }
    }

    #[test]
    fn a_settle_pass_goes_by_bands_that_fit_its_surface() {
        let margins = skia::ISize::new(256, 256);
        // a MacBook at dpr 2, 7 × 5 tiles: a band a row
        assert_eq!(
            settle_band_rows(tiles::TileRect(0, 0, 6, 4), margins),
            Some(1)
        );
        // a smaller view, 3 × 3 tiles: one band
        assert_eq!(
            settle_band_rows(tiles::TileRect(0, 0, 2, 2), margins),
            Some(3)
        );
        // 4 rows where 3 fit: two bands of 2, not 3 and 1
        assert_eq!(
            settle_band_rows(tiles::TileRect(0, 0, 2, 3), margins),
            Some(2)
        );
        // a few tiles: one band
        assert_eq!(
            settle_band_rows(tiles::TileRect(2, -1, 3, 0), margins),
            Some(2)
        );
        // a row of 15 tiles, an 8K view, still renders in one, one of 16 not
        assert_eq!(
            settle_band_rows(tiles::TileRect(0, 0, 14, 2), margins),
            Some(1)
        );
        assert_eq!(
            settle_band_rows(tiles::TileRect(0, 0, 15, 2), margins),
            None
        );
    }

    #[test]
    fn a_settle_pass_covers_the_tiles_it_renders() {
        assert_eq!(tile_bounds(&[]), None);
        assert_eq!(
            tile_bounds(&[tiles::Tile(3, -1), tiles::Tile(-2, 4), tiles::Tile(0, 0)]),
            Some(tiles::TileRect(-2, -1, 3, 4))
        );
    }

    #[test]
    fn the_render_after_a_transform_keeps_its_frame_and_yields() {
        // a localized edit on a stable view keeps the frame, in one frame
        assert!(!render_yields(true, false, false, false));
        // the end of a drag or of an animation preview: frame by frame
        assert!(render_yields(true, false, false, true));
        // a cleared canvas, a zoom, a transform that runs
        assert!(render_yields(false, false, false, false));
        assert!(render_yields(true, true, false, false));
        assert!(render_yields(true, false, true, false));
    }
}
