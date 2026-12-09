use skia_safe::{self as skia, textlayout::FontCollection, Path, Point};
use std::collections::HashMap;

mod shapes_pool;
mod text_editor;
mod ui;
pub use shapes_pool::{ShapesPool, ShapesPoolMutRef, ShapesPoolRef, SpaceOrder};
pub use text_editor::*;
pub use ui::RulerState;
pub use ui::UIState;

use crate::error::{Error, Result};
use crate::render::raster::RasterFormat;
use crate::render::FrameType;
use crate::shapes::{grid_layout::grid_cell_data, FontFamily, Shape};
use crate::uuid::Uuid;
use crate::{get_render_state, get_resources, has_render_state, tiles};

/// This struct holds the state of the Rust application between JS calls.
///
/// It is created by [init] and passed to the other exported functions.
/// Note that rust-skia data structures are not thread safe, so a state
/// must not be shared between different Web Workers.
pub(crate) struct State {
    pub current_id: Option<Uuid>,
    pub current_browser: u8,
    pub shapes: ShapesPool,
    pub saved_shapes: Option<ShapesPool>,
    /// True while the first bulk load of shapes is in progress.
    pub loading: bool,
    /// Progressive multi-page PDF export (begin / add-page / finish).
    pub pdf_export: Option<crate::render::pdf::PdfExportSession>,
    /// While a setter changes only how a shape lies in 3D (its tilt, depth,
    /// camera, light), which moves no layer in or out of another: the images
    /// of flat layers keep what they show (see `render::planes`), and the
    /// area a layer covered before is held by that of a layer it is in when
    /// that one was touched (see `touch_shape`).
    pub keep_planes: bool,
}

impl State {
    pub fn new() -> Self {
        Self {
            current_id: None,
            current_browser: 0,
            shapes: ShapesPool::new(),
            saved_shapes: None,
            loading: false,
            pdf_export: None,
            keep_planes: false,
        }
    }

    // Creates a new temporary shapes pool.
    // Will panic if a previous temporary pool exists.
    pub fn start_temp_objects(&mut self) -> Result<()> {
        if self.saved_shapes.is_some() {
            return Err(Error::CriticalError(
                "Tried to start a temp objects while the previous have not been restored"
                    .to_string(),
            ));
        }
        self.saved_shapes = Some(std::mem::take(&mut self.shapes));
        Ok(())
    }

    // Disposes of the temporary shapes pool restoring the normal pool
    // Will panic if a there is no temporary pool.
    pub fn end_temp_objects(&mut self) -> Result<()> {
        self.shapes = self.saved_shapes.take().ok_or(Error::CriticalError(
            "Tried to end temp objects but not content to be restored is present".to_string(),
        ))?;
        Ok(())
    }

    pub fn render_from_cache(&mut self) {
        get_render_state().render_from_cache(&self.shapes);
    }

    pub fn present_frame(&mut self) {
        get_render_state().present_frame(&self.shapes);
    }

    pub fn render_ui_only(&mut self) {
        get_render_state().render_ui_only(&self.shapes);
    }

    pub fn render_blurred_snapshot(&mut self, blur_radius: f32) {
        get_render_state().render_blurred_snapshot(&self.shapes, blur_radius);
    }

    pub fn render_sync(&mut self, timestamp: i32) -> Result<FrameType> {
        get_render_state().start_render_loop(None, &self.shapes, timestamp, true)
    }

    pub fn render_sync_shape(&mut self, id: &Uuid, timestamp: i32) -> Result<FrameType> {
        let render_state = get_render_state();
        render_state.prepare_sync_shape_render();
        render_state.start_render_loop(Some(id), &self.shapes, timestamp, true)
    }

    /// `render_sync_shape` keeping the tile cache: only the tiles
    /// invalidated since the last render draw again, or the board in one
    /// pass when that is most of them.
    pub fn render_sync_shape_again(&mut self, id: &Uuid, timestamp: i32) -> Result<FrameType> {
        let render_state = get_render_state();
        render_state.viewer_animation_frame = true;
        let frame = render_state.start_render_loop(Some(id), &self.shapes, timestamp, true);
        render_state.viewer_animation_frame = false;
        frame
    }

    pub fn render_shape_pixels(
        &mut self,
        id: &Uuid,
        scale: f32,
        timestamp: i32,
        format: RasterFormat,
        export: bool,
    ) -> Result<(Vec<u8>, i32, i32)> {
        let render = |tree: &ShapesPool| {
            get_render_state().render_shape_pixels(id, tree, scale, timestamp, format)
        };
        if export {
            self.shapes.with_export_root(id, render)
        } else {
            render(&self.shapes)
        }
    }

    pub fn render_shape_pdf(&mut self, id: &Uuid) -> Result<Vec<u8>> {
        crate::render::pdf::render_to_pdf(get_resources(), id, &mut self.shapes)
    }

    pub fn render_shapes_pdf(&mut self, ids: &[Uuid]) -> Result<Vec<u8>> {
        crate::render::pdf::render_to_pdf_multi(get_resources(), ids, &mut self.shapes)
    }

    pub fn pdf_export_begin(&mut self) -> Result<()> {
        crate::render::pdf::export_begin(&mut self.pdf_export)
    }

    pub fn pdf_export_add_page(&mut self, id: &Uuid) -> Result<()> {
        let session = &mut self.pdf_export;
        self.shapes.with_export_root(id, |tree| {
            crate::render::pdf::export_add_page(session, get_resources(), id, tree)
        })
    }

    pub fn pdf_export_finish(&mut self) -> Result<Vec<u8>> {
        crate::render::pdf::export_finish(&mut self.pdf_export, &self.shapes)
    }

    pub fn pdf_export_abort(&mut self) {
        crate::render::pdf::export_abort(&mut self.pdf_export)
    }

    pub fn render_shape_svg(&mut self, id: &Uuid, scale: f32) -> Result<Vec<u8>> {
        self.shapes.with_export_root(id, |tree| {
            crate::render::svg::render_to_svg(get_resources(), id, tree, scale)
        })
    }

    pub fn render_shapes_svg(&mut self, ids: &[Uuid], scale: f32) -> Result<Vec<u8>> {
        crate::render::svg::render_to_svg_multi(get_resources(), ids, &self.shapes, scale)
    }

    /// GPU-free counterpart of [`State::render_shape_pixels`]: encodes to
    /// `format` on a CPU raster surface, no GPU/WebGL.
    pub fn render_shape_raster(
        &mut self,
        id: &Uuid,
        scale: f32,
        format: RasterFormat,
    ) -> Result<(Vec<u8>, i32, i32)> {
        self.shapes.with_export_root(id, |tree| {
            crate::render::raster::render_to_raster(get_resources(), id, tree, scale, format)
        })
    }

    /// Distinct font families used by the (visible) subtree rooted at `id`, in
    /// first-seen order — the on-demand set the headless exporter provisions.
    pub fn fonts_used_by_shape(&self, id: &Uuid) -> Vec<FontFamily> {
        let Some(root) = self.shapes.get(id) else {
            return Vec::new();
        };

        let mut result: Vec<FontFamily> = Vec::new();
        for child_id in root.all_children_iter(&self.shapes, false, true) {
            if let Some(shape) = self.shapes.get(&child_id) {
                for family in shape.font_families() {
                    if !result.contains(&family) {
                        result.push(family);
                    }
                }
            }
        }
        result
    }

    pub fn start_render_loop(&mut self, timestamp: i32) -> Result<FrameType> {
        let render_state = get_render_state();
        // If zoom changed (e.g. interrupted zoom render followed by pan), the
        // tile index may be stale for the new viewport position. Rebuild the
        // index so shapes are mapped to the correct tiles. We use
        // rebuild_tile_index (NOT rebuild_tiles_shallow) to preserve the tile
        // texture cache — otherwise cached tiles with shadows/blur would be
        // cleared and re-rendered in fast mode without effects.
        if render_state.zoom_changed() {
            render_state.rebuild_tile_index(&self.shapes);
        }
        render_state.start_render_loop(None, &self.shapes, timestamp, false)
    }

    pub fn continue_render_loop(&mut self, timestamp: i32) -> Result<FrameType> {
        let allow_stop = true;
        get_render_state().continue_render_loop(None, &self.shapes, timestamp, allow_stop)
    }

    pub fn clear_focus_mode(&mut self) {
        get_render_state().clear_focus_mode();
    }

    pub fn set_focus_mode(&mut self, shapes: Vec<Uuid>) {
        get_render_state().set_focus_mode(shapes);
    }

    pub fn clear_include_filter(&mut self) {
        get_render_state().clear_include_filter();
    }

    pub fn set_include_filter(&mut self, shapes: Vec<Uuid>) {
        get_render_state().set_include_filter(shapes);
    }

    pub fn init_shapes_pool(&mut self, capacity: usize) {
        self.shapes.initialize(capacity);
    }

    pub fn use_shape(&mut self, id: Uuid) {
        if !self.shapes.has(&id) {
            self.shapes.add_shape(id);
        }
        self.current_id = Some(id);
    }

    pub fn has_shape(&mut self, id: Uuid) -> bool {
        self.shapes.has(&id)
    }

    pub fn delete_shape_children(&mut self, parent_id: Uuid, id: Uuid) {
        // We don't really do a self.shapes.remove so that redo/undo keep working
        let Some(shape) = self.shapes.get(&id) else {
            return;
        };

        // Only remove the children when is being deleted from the owner
        if shape.parent_id.is_none() || shape.parent_id == Some(parent_id) {
            // Tile invalidation only applies to the on-screen render state; the
            // headless export path has none, so skip it there.
            if has_render_state() {
                let render_state = get_render_state();
                // Do NOT use `get_tiles_for_shape` (interest-clipped). Evict by
                // document coverage so cached tiles outside the interest area
                // cannot keep pixels of the deleted shape.
                let indexed_tiles: Vec<tiles::Tile> = render_state
                    .tiles
                    .get_tiles_of(shape.id)
                    .map(|t| t.iter().copied().collect())
                    .unwrap_or_default();
                let scale = render_state.get_scale();
                let dirty = indexed_tiles
                    .iter()
                    .fold(shape.extrect(&self.shapes, 1.0), |acc, tile| {
                        tiles::join_nonempty(acc, tiles::get_tile_rect(*tile, scale))
                    });
                render_state
                    .surfaces
                    .invalidate_cached_tiles_intersecting(dirty);
                for tile in indexed_tiles {
                    render_state.tiles.remove_shape_at(tile, shape.id);
                }
            }

            if let Some(shape_to_delete) = self.shapes.get(&id) {
                let to_delete = shape_to_delete.all_children(&self.shapes, true, true);
                for shape_id in to_delete {
                    if let Some(shape_to_delete) = self.shapes.get_mut(&shape_id) {
                        shape_to_delete.set_deleted(true);
                    }
                    if has_render_state() && get_render_state().show_grid == Some(shape_id) {
                        get_render_state().show_grid = None;
                    }
                }
            }
        }
    }

    pub fn current_shape_mut(&mut self) -> Option<&mut Shape> {
        self.shapes.get_mut(&self.current_id?)
    }

    /// How the current shape is seen in 3D: whether it is a 3D space and
    /// whether it opens into the space it is in (see `Shape::three_d_space`,
    /// `Shape::is_space_node`); `None` while nothing leaves the plane. Its
    /// fills, strokes, clip, opacity, shadows, blur and blend decide them
    /// too, so a change of any can move all it holds in 3D (see
    /// `space_change_moves`).
    pub fn current_space_status(&self) -> Option<(bool, bool)> {
        if !self.shapes.has_tilts() {
            return None;
        }
        let shape = self.current_shape()?;
        Some((shape.three_d_space(), shape.is_space_node(&self.shapes)))
    }

    /// After a change of the current shape that was `before` in 3D (see
    /// `current_space_status`): when it opened or closed a 3D space, what
    /// it holds lies elsewhere, its extrects measured where it was.
    pub fn space_change_moves(&mut self, before: Option<(bool, bool)>) {
        if before.is_some() && self.current_space_status() != before {
            if let Some(id) = self.current_id {
                self.shapes.invalidate_seen_descendants(&id, true);
            }
        }
    }

    pub fn current_shape(&self) -> Option<&Shape> {
        self.shapes.get(&self.current_id?)
    }

    pub fn set_background_color(&mut self, color: skia::Color) {
        get_render_state().set_background_color(color);
    }

    pub fn set_browser(&mut self, browser: u8) {
        self.current_browser = browser;
    }

    /// Sets the parent for the current shape and updates the parent's extended rectangle
    ///
    /// When a shape is assigned a new parent, the parent's extended rectangle needs to be
    /// invalidated and recalculated to include the new child. This ensures that frames
    /// and groups properly encompass their children.
    pub fn set_parent_for_current_shape(&mut self, id: Uuid) {
        // Reparent preview during drag is handled by structure modifiers only.
        // Headless export has no render state and never runs interactive drags.
        let interactive =
            has_render_state() && get_render_state().options.is_interactive_transform();
        let Some(shape) = self.current_shape_mut() else {
            panic!("Invalid current shape")
        };
        if !takes_parent(interactive, shape.parent_id) {
            return;
        }

        // If the shape already has the same parent, do nothing
        if shape.parent_id == Some(id) {
            return;
        }

        shape.set_parent(id);

        // Note: We don't call parent.add_child() here because we are
        // asuming the parent is updating its children list via set_children() calls.
        // Calling add_child here would create duplicates.

        // Invalidate parent's extrect so it gets recalculated to include the new child
        if let Some(parent) = self.shapes.get_mut(&id) {
            parent.invalidate_extrect();
        }
    }

    pub fn rebuild_tiles_shallow(&mut self) {
        get_render_state().rebuild_tiles_shallow(&self.shapes);
    }

    pub fn rebuild_tiles(&mut self) {
        get_render_state().rebuild_tiles_from(&self.shapes, None);
    }

    pub fn rebuild_tiles_from(&mut self, base_id: Option<&Uuid>) {
        get_render_state().rebuild_tiles_from(&self.shapes, base_id);
    }

    pub fn rebuild_touched_tiles(&mut self) {
        get_render_state().rebuild_touched_tiles(&self.shapes);
    }

    pub fn render_preview(&mut self, timestamp: i32) {
        let _ = get_render_state().render_preview(&self.shapes, timestamp);
    }

    pub fn rebuild_modifier_tiles(&mut self, ids: &[Uuid]) -> Result<()> {
        get_render_state().rebuild_modifier_tiles(&mut self.shapes, ids)
    }

    pub fn font_collection(&self) -> &FontCollection {
        get_resources().fonts.font_collection()
    }

    pub fn get_grid_coords(&self, pos_x: f32, pos_y: f32) -> Option<(i32, i32)> {
        let shape = self.current_shape()?;
        let bounds = shape.bounds();
        let position = Point::new(pos_x, pos_y);

        let cells = grid_cell_data(shape, &self.shapes, true);

        for cell in cells {
            let points = &[
                cell.anchor,
                cell.anchor + bounds.hv(cell.width),
                cell.anchor + bounds.hv(cell.width) + bounds.vv(cell.height),
                cell.anchor + bounds.vv(cell.height),
            ];

            let polygon = Path::polygon(points, true, None, None);

            if polygon.contains(position) {
                return Some((cell.row as i32 + 1, cell.column as i32 + 1));
            }
        }

        None
    }

    pub fn set_modifiers(&mut self, modifiers: HashMap<Uuid, skia::Matrix>) {
        self.shapes.set_modifiers(modifiers);
    }

    /// Replace the current shape's children list (same semantics as `_set_children`).
    pub fn set_current_shape_children(&mut self, entries: Vec<Uuid>) -> Result<()> {
        let (parent_id, deleted) = {
            let Some(shape) = self.current_shape_mut() else {
                return Err(Error::RecoverableError(
                    "set_current_shape_children: no current shape".to_string(),
                ));
            };

            let id = shape.id;
            let (_, deleted) = shape.compute_children_differences(&entries);
            shape.children = entries.clone();
            (id, deleted)
        };

        for id in &entries {
            self.touch_shape(*id);
            if let Some(children_shape) = self.shapes.get_mut(id) {
                children_shape.set_deleted(false);
            }
        }

        for id in deleted {
            self.delete_shape_children(parent_id, id);
            self.touch_shape(id);
        }

        Ok(())
    }

    pub fn touch_current(&mut self) {
        if let Some(current_id) = self.current_id {
            self.touch_shape(current_id);
        }
    }

    pub fn touch_shape(&mut self, id: Uuid) {
        // what it shows changed: so did the images of the layers it is in
        if !self.keep_planes && has_render_state() {
            get_render_state().planes.drop_above(&id, &self.shapes);
        }
        self.shapes.invalidate_ancestors_extrect(&id);
        if self.loading || !has_render_state() {
            return;
        }
        // the area it covered before, none when it was touched since the tiles
        // were last rebuilt (the first area counts) or, from a 3D setter
        // (which moves no layer in or out), when a layer it is in was: that
        // area held it (a camera rig of nested 3D groups worked out a 3D
        // space of 3400 layers once more for each of its groups it turned)
        let render_state = get_render_state();
        let covered = touch_covered(
            &render_state.touched_ids,
            self.keep_planes,
            &id,
            &self.shapes,
        );
        let prev = if covered {
            None
        } else {
            let started = self.shapes.begin_tilts();
            let prev = self
                .shapes
                .get(&id)
                .map(|shape| shape.extrect(&self.shapes, 1.0));
            if started {
                self.shapes.end_tilts();
            }
            prev
        };
        render_state.mark_touched_with_prev(id, prev);
    }
}

/// Whether the area the shape `id` covered before its change is counted
/// already, of the `touched` ones since the tiles were last rebuilt (see
/// `State::touch_shape`): when it was touched itself (the first area
/// counts) or, from a 3D setter (`placement`, which moves no layer in or
/// out of another), when a layer it is in was, whose area held it.
fn touch_covered(
    touched: &std::collections::HashSet<Uuid>,
    placement: bool,
    id: &Uuid,
    tree: crate::state::ShapesPoolRef,
) -> bool {
    touched.contains(id)
        || (placement
            && std::iter::successors(tree.get(id).and_then(|s| s.parent_id), |id| {
                tree.get(id).and_then(|shape| shape.parent_id)
            })
            .take_while(|id| !id.is_nil())
            .any(|id| touched.contains(&id)))
}

/// Whether a shape whose parent is `current` takes the one the page gives
/// it (see `State::set_parent_for_current_shape`): always, but while an
/// interactive transform runs, when structure modifiers show where a drag
/// takes it; a shape with no parent yet takes its own all the same. A file
/// loading while the preview of an animation posed it gave none to the
/// shapes it uploaded after the preview began, which then showed outside
/// the layers they are in (the shelves of the coffee aisle facing the
/// viewer: their packs out of the 3D space).
fn takes_parent(interactive: bool, current: Option<Uuid>) -> bool {
    !interactive || current.is_none()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::shapes::{Fill, Frame, Group, Rect, SolidColor, Type};

    #[test]
    fn the_area_a_layer_covered_counts_once_a_layer_it_is_in_counted_it() {
        let mut pool = ShapesPool::new();
        pool.initialize(2);
        let [group_id, rect_id] = [(); 2].map(|_| Uuid::new_v4());
        pool.add_shape(group_id)
            .set_shape_type(Type::Group(Group::default()));
        pool.get_mut(&group_id).expect("group").children = vec![rect_id];
        let rect = pool.add_shape(rect_id);
        rect.set_shape_type(Type::Rect(Rect::default()));
        rect.set_parent(group_id);

        let group_touched = std::collections::HashSet::from([group_id]);
        assert!(
            touch_covered(&group_touched, true, &rect_id, &pool),
            "a 3D setter: the area of its group held it"
        );
        assert!(
            !touch_covered(&group_touched, false, &rect_id, &pool),
            "any other change: it may have moved out of it"
        );
        let rect_touched = std::collections::HashSet::from([rect_id]);
        assert!(
            touch_covered(&rect_touched, false, &rect_id, &pool),
            "the first area counts"
        );
        assert!(
            !touch_covered(&rect_touched, true, &group_id, &pool),
            "not the other way"
        );
    }

    #[test]
    fn a_fill_that_closes_a_board_open_in_a_3d_space_moves_what_it_holds() {
        let mut state = State::new();
        state.shapes.initialize(3);
        let [space_id, board_id, rect_id] = [(); 3].map(|_| Uuid::new_v4());
        {
            let space = state.shapes.add_shape(space_id);
            space.set_shape_type(Type::Group(Group::default()));
            space.set_selrect(0.0, 0.0, 400.0, 400.0);
            space.set_depth(0.0, true);
            space.children = vec![board_id];
        }
        {
            let board = state.shapes.add_shape(board_id);
            board.set_shape_type(Type::Frame(Frame::default()));
            board.set_selrect(100.0, 100.0, 300.0, 300.0);
            board.set_parent(space_id);
            board.set_clip(false);
            board.set_depth(0.0, true);
            board.children = vec![rect_id];
        }
        {
            let rect = state.shapes.add_shape(rect_id);
            rect.set_shape_type(Type::Rect(Rect::default()));
            rect.set_selrect(120.0, 120.0, 180.0, 180.0);
            rect.set_parent(board_id);
            rect.set_depth(40.0, false);
        }
        state.shapes.mark_tilts();
        state.current_id = Some(board_id);
        let before = state.current_space_status();
        assert_eq!(
            before,
            Some((true, true)),
            "a 3D space open into the group's"
        );
        let rect = state.shapes.get(&rect_id).expect("rect");
        let _ = rect.extrect(&state.shapes, 1.0);
        assert!(rect.extrect_cache.borrow().is_some());

        state
            .current_shape_mut()
            .expect("board")
            .set_fills(vec![Fill::Solid(SolidColor(skia::Color::WHITE))]);
        state.space_change_moves(before);
        assert_eq!(
            state.current_space_status(),
            Some((true, false)),
            "closed by its fill"
        );
        let rect = state.shapes.get(&rect_id).expect("rect");
        assert!(
            rect.extrect_cache.borrow().is_none(),
            "its layer lies elsewhere now"
        );
    }

    #[test]
    fn a_shape_with_no_parent_takes_one_while_a_transform_runs() {
        let parent = Uuid::new_v4();
        assert!(takes_parent(false, None));
        assert!(takes_parent(false, Some(parent)));
        assert!(
            takes_parent(true, None),
            "loaded while the preview of an animation poses"
        );
        assert!(
            !takes_parent(true, Some(parent)),
            "a drag shows where it takes it by structure modifiers"
        );
    }
}
