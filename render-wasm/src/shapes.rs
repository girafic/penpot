use skia_safe::{self as skia};

use indexmap::IndexSet;

use crate::uuid::Uuid;
use std::borrow::Cow;
use std::cell::{OnceCell, RefCell};
use std::collections::HashSet;
use std::iter::once;

mod blend;
mod blurs;
mod bools;
mod corners;
mod fills;
mod fonts;
mod frames;
mod groups;
mod layouts;
pub mod modifiers;
mod paths;
mod rects;
mod shadows;
mod shape_to_path;
mod stroke_paths;
mod strokes;
mod svg_attrs;
mod svgraw;
mod text;
pub mod text_paths;
mod text_presentation;
pub mod text_units;
mod transform;

pub use blend::*;
pub use blurs::{radius_to_sigma, Blur, BlurType};
pub use bools::*;
pub use corners::*;
pub use fills::*;
pub use fonts::*;
pub use frames::*;
pub use groups::*;
pub use layouts::*;
pub use modifiers::*;
pub use paths::*;
pub use rects::*;
pub use shadows::*;
pub use shape_to_path::*;
pub use stroke_paths::*;
pub use strokes::*;
pub use svg_attrs::*;
pub use svgraw::*;
pub use text::*;
pub use text_units::TextUnits;
pub use transform::*;

use crate::math::tilt::{self, Tilt};
use crate::math::{self, Bounds, Matrix, Point};

use crate::state::ShapesPoolRef;

const MIN_VISIBLE_SIZE: f32 = 2.0;
const MIN_STROKE_WIDTH: f32 = 0.001;

#[derive(Debug, Clone, PartialEq)]
pub enum Type {
    Frame(Frame),
    Group(Group),
    Bool(Bool),
    Rect(Rect),
    Path(Path),
    Text(TextContent),
    Circle, // FIXME: shouldn't this have a rect inside, like the Rect variant?
    SVGRaw(SVGRaw),
}

impl Type {
    pub fn corners(&self) -> Option<Corners> {
        match self {
            Type::Rect(Rect { corners, .. }) => *corners,
            Type::Frame(Frame { corners, .. }) => *corners,
            _ => None,
        }
    }

    pub fn set_corners(&mut self, corners: Corners) {
        match self {
            Type::Rect(data) => {
                data.corners = Some(corners);
            }
            Type::Frame(data) => {
                data.corners = Some(corners);
            }
            _ => {}
        }
    }

    pub fn clear_corners(&mut self) {
        match self {
            Type::Rect(data) => {
                data.corners = None;
            }
            Type::Frame(data) => {
                data.corners = None;
            }
            _ => {}
        }
    }

    pub fn path(&self) -> Option<&Path> {
        match self {
            Type::Path(path) => Some(path),
            Type::Bool(Bool { path, .. }) => Some(path),
            _ => None,
        }
    }

    pub fn path_mut(&mut self) -> Option<&mut Path> {
        match self {
            Type::Path(path) => Some(path),
            Type::Bool(Bool { path, .. }) => Some(path),
            _ => None,
        }
    }

    pub fn scale_content(&mut self, value: f32) {
        match self {
            Type::Rect(Rect {
                corners: Some(corners),
                ..
            }) => {
                corners::scale_corners(corners, value);
            }
            Type::Frame(Frame { corners, layout }) => {
                if let Some(corners) = corners {
                    corners::scale_corners(corners, value);
                }
                if let Some(layout) = layout {
                    layout.scale_content(value);
                }
            }
            Type::Text(TextContent { paragraphs, .. }) => {
                paragraphs.iter_mut().for_each(|p| p.scale_content(value));
            }
            _ => {}
        }
    }
}

#[derive(Debug, Clone, PartialEq, Copy)]
pub enum ConstraintH {
    Left,
    Right,
    LeftRight,
    Center,
    Scale,
}

#[derive(Debug, Clone, PartialEq, Copy)]
#[repr(u8)]
pub enum VerticalAlign {
    Top = 0,
    Center = 1,
    Bottom = 2,
}

#[derive(Debug, Clone, PartialEq, Copy)]
pub enum ConstraintV {
    Top,
    Bottom,
    TopBottom,
    Center,
    Scale,
}

pub type Color = skia::Color;

#[derive(Debug, Clone)]
pub struct Shape {
    pub id: Uuid,
    pub parent_id: Option<Uuid>,
    pub shape_type: Type,
    pub children: Vec<Uuid>,
    pub selrect: math::Rect,
    pub transform: Matrix,
    pub rotation: f32,
    pub constraint_h: Option<ConstraintH>,
    pub constraint_v: Option<ConstraintV>,
    pub clip_content: bool,
    pub fills: Vec<Fill>,
    pub strokes: Vec<Stroke>,
    pub blend_mode: BlendMode,
    pub vertical_align: VerticalAlign,
    pub blur: Option<Blur>,
    pub background_blur: Option<Blur>,
    pub opacity: f32,
    pub hidden: bool,
    pub hide_fill_on_export: bool,
    pub svg: Option<skia::svg::Dom>,
    pub svg_attrs: Option<SvgAttrs>,
    pub shadows: Vec<Shadow>,
    pub layout_item: Option<LayoutItem>,
    pub bounds: OnceCell<math::Bounds>,
    pub extrect_cache: RefCell<Option<math::Rect>>,
    pub svg_transform: Option<Matrix>,
    pub ignore_constraints: bool,
    deleted: bool,
    /// Fills from a cold-load batch, held until text content is uploaded and laid out.
    deferred_batch_fills: Option<Vec<Fill>>,
    /// Strokes from a cold-load batch, applied together with deferred fills.
    deferred_batch_strokes: Option<Vec<Stroke>>,
    // Path trim of the strokes (start, end, offset), see `Stroke::trim`.
    pub trim: Option<(f32, f32, f32)>,
    /// The units of a text that a split animation poses one by one, see
    /// `text_units`.
    pub text_units: Option<TextUnits>,
    /// The distance of the viewer the units of the text that turn in 3D
    /// are seen from, set by the render of a pass (see `unit_distance`);
    /// never stored.
    pub text_unit_distance: Option<f32>,
    /// The 3D rotation of the layer (Penpot Motion), see `math::tilt`.
    pub tilt: Option<Tilt>,
    /// Hide the layer while its back faces the viewer.
    pub backface_hidden: bool,
    /// How far, px, the layer comes towards the viewer, in the space of its
    /// parent (see `math::tilt`).
    pub translate_z: f32,
    /// Whether a group or board is a 3D space (see `three_d_space`).
    pub preserve_3d: bool,
    /// How far the viewer of the tilted layers of this board is, px; `None`
    /// is `math::tilt::DEFAULT_PERSPECTIVE`.
    pub perspective: Option<f32>,
    /// Where the vanishing point of the tilted layers of this board is,
    /// fractions of its box (its middle by default).
    pub perspective_origin: (f32, f32),
    /// Whether the tilted layers of this board are seen without
    /// perspective (see `math::tilt::ORTHOGRAPHIC_DISTANCE`).
    pub orthographic: bool,
    /// The light of the layers in 3D of this board and their depth cues
    /// (see `scene_effects`).
    pub scene: tilt::Scene,
    /// Where the camera of this board is and looks (see `camera_view`).
    pub camera: tilt::Camera,
    /// How much brighter the light of its board shows this layer, set by
    /// the render of a pass (see `with_scene_effects`); never stored.
    pub scene_shade: Option<f32>,
}

// Returns all ancestor shapes of this shape, traversing up the parent hierarchy
//
// This function walks up the parent chain starting from this shape's parent,
// collecting all ancestor IDs. It stops when it reaches a nil UUID or when
// an ancestor is hidden (unless include_hidden is true).
//
// # Arguments
// * `shapes` - The shapes pool containing all shapes
// * `include_hidden` - Whether to include hidden ancestors in the result
//
// # Returns
// A set of ancestor UUIDs in traversal order (closest ancestor first)
pub fn all_with_ancestors(
    shapes: &[Uuid],
    shapes_pool: ShapesPoolRef,
    include_hidden: bool,
) -> Vec<Uuid> {
    let mut pending = Vec::from_iter(shapes.iter());
    let mut result = Vec::new();
    let mut seen = HashSet::new();

    while !pending.is_empty() {
        let Some(current_id) = pending.pop() else {
            break;
        };

        if !seen.insert(*current_id) {
            continue;
        }

        result.push(*current_id);

        let Some(parent_id) = shapes_pool.get(current_id).and_then(|s| s.parent_id) else {
            continue;
        };

        if parent_id == Uuid::nil() {
            continue;
        }

        if seen.contains(&parent_id) {
            continue;
        }

        // Check if the ancestor is hidden
        let Some(parent) = shapes_pool.get(&parent_id) else {
            continue;
        };

        if !include_hidden && parent.hidden() {
            continue;
        }

        pending.push(&parent.id);
    }
    result
}

impl Shape {
    pub fn get_relative_point(
        point: &Point,
        view_matrix: &Matrix,
        shape_matrix: &Matrix,
    ) -> Option<Point> {
        let inv_view_matrix = view_matrix.invert()?;
        let inv_shape_matrix = shape_matrix.invert()?;
        let transform_matrix: Matrix = Matrix::concat(&inv_shape_matrix, &inv_view_matrix);
        let shape_relative_point = transform_matrix.map_point(*point);
        Some(shape_relative_point)
    }

    pub fn new(id: Uuid) -> Self {
        Self {
            id,
            parent_id: None,
            shape_type: Type::Rect(Rect::default()),
            children: Vec::new(),
            selrect: math::Rect::new_empty(),
            transform: Matrix::default(),
            rotation: 0.,
            constraint_h: None,
            constraint_v: None,
            clip_content: true,
            fills: Vec::with_capacity(1),
            strokes: Vec::with_capacity(1),
            blend_mode: BlendMode::default(),
            vertical_align: VerticalAlign::Top,
            opacity: 1.,
            hidden: false,
            hide_fill_on_export: false,
            blur: None,
            background_blur: None,
            svg: None,
            svg_attrs: None,
            shadows: Vec::with_capacity(1),
            layout_item: None,
            bounds: OnceCell::new(),
            extrect_cache: RefCell::new(None),
            svg_transform: None,
            ignore_constraints: false,
            deleted: false,
            deferred_batch_fills: None,
            deferred_batch_strokes: None,
            trim: None,
            text_units: None,
            text_unit_distance: None,
            tilt: None,
            backface_hidden: false,
            perspective: None,
            perspective_origin: (0.5, 0.5),
            orthographic: false,
            scene: tilt::Scene::default(),
            camera: tilt::Camera::default(),
            scene_shade: None,
            translate_z: 0.0,
            preserve_3d: false,
        }
    }

    pub fn scale_content(&mut self, value: f32) {
        self.ignore_constraints = true;
        self.shape_type.scale_content(value);
        self.strokes.iter_mut().for_each(|s| s.scale_content(value));

        self.shadows.iter_mut().for_each(|s| s.scale_content(value));

        if let Some(blur) = self.blur.as_mut() {
            blur.scale_content(value);
        }

        if let Some(background_blur) = self.background_blur.as_mut() {
            background_blur.scale_content(value);
        }

        self.layout_item
            .iter_mut()
            .for_each(|i| i.scale_content(value));
    }

    pub fn invalidate_bounds(&mut self) {
        self.bounds = OnceCell::new();
    }

    pub fn invalidate_extrect(&mut self) {
        *self.extrect_cache.borrow_mut() = None;
    }

    pub fn set_parent(&mut self, id: Uuid) {
        self.parent_id = Some(id);
    }

    pub fn set_shape_type(&mut self, shape_type: Type) {
        self.shape_type = shape_type;
        self.sync_text_fill_width();
    }

    /// Tells the text content whether its parent layout fills its width.
    fn sync_text_fill_width(&mut self) {
        let fill_width = self.is_layout_horizontal_fill();
        if let Type::Text(text) = &mut self.shape_type {
            text.set_fill_width(fill_width);
        }
    }

    #[allow(dead_code)]
    pub fn is_frame(&self) -> bool {
        matches!(self.shape_type, Type::Frame(_))
    }

    pub fn is_bool(&self) -> bool {
        matches!(self.shape_type, Type::Bool(_))
    }

    pub fn is_group_like(&self) -> bool {
        matches!(self.shape_type, Type::Group(_)) || matches!(self.shape_type, Type::Bool(_))
    }

    pub fn has_layout(&self) -> bool {
        matches!(
            self.shape_type,
            Type::Frame(Frame {
                layout: Some(_),
                ..
            })
        )
    }

    #[allow(dead_code)]
    pub fn is_flex(&self) -> bool {
        matches!(
            self.shape_type,
            Type::Frame(Frame {
                layout: Some(layouts::Layout::FlexLayout(_, _)),
                ..
            })
        )
    }

    pub fn is_flex_reverse(&self) -> bool {
        matches!(
            self.shape_type,
            Type::Frame(Frame {
                layout: Some(layouts::Layout::FlexLayout(
                    _,
                    FlexData {
                        direction: layouts::FlexDirection::RowReverse
                            | layouts::FlexDirection::ColumnReverse,
                        ..
                    }
                )),
                ..
            })
        )
    }

    pub fn set_selrect(&mut self, left: f32, top: f32, right: f32, bottom: f32) {
        self.invalidate_bounds();
        self.invalidate_extrect();
        self.selrect.set_ltrb(left, top, right, bottom);
        if let Type::Text(ref mut text) = self.shape_type {
            // `update_layout` syncs bounds via set_xywh before baking fill paints.
            text.update_layout(self.selrect);
        }
    }

    /// Mask the group with its bottom-most child, keeping what it holds
    /// as `mode` says, or not (`None`).
    pub fn set_masked(&mut self, mode: Option<MaskMode>) {
        if let Type::Group(data) = &mut self.shape_type {
            data.masked = mode.is_some();
            data.mask_mode = mode.unwrap_or_default();
        }
    }

    /// How the masked group keeps what it holds; `None` for any other shape.
    pub fn mask_mode(&self) -> Option<MaskMode> {
        match self.shape_type {
            Type::Group(Group {
                masked: true,
                mask_mode,
            }) => Some(mask_mode),
            _ => None,
        }
    }

    pub fn set_clip(&mut self, value: bool) {
        self.clip_content = value;
        self.invalidate_extrect();
    }

    pub fn set_rotation(&mut self, angle: f32) {
        self.rotation = angle;
        self.invalidate_extrect();
    }

    pub fn set_transform(&mut self, a: f32, b: f32, c: f32, d: f32, e: f32, f: f32) {
        self.transform = Matrix::new_all(a, c, e, b, d, f, 0.0, 0.0, 1.0);
        self.invalidate_extrect();
    }

    pub fn set_opacity(&mut self, opacity: f32) {
        self.opacity = opacity;
    }

    /// Draw the strokes only from `start` to `end` of the outline, moved
    /// along by `offset` (fractions of it). The whole outline is no trim.
    pub fn set_trim(&mut self, start: f32, end: f32, offset: f32) {
        self.trim = if start <= 0.0 && end >= 1.0 {
            None
        } else {
            Some((start, end, offset))
        };
    }

    /// Pose the units of the text one by one (see `text_units`); `None`
    /// draws it at rest. They can reach out of the text, so the extrect is
    /// worked out again.
    pub fn set_text_units(&mut self, units: Option<TextUnits>) {
        self.text_units = units;
        self.invalidate_extrect();
    }

    /// Tilt the layer out of the plane (see `math::tilt`); a flat tilt is
    /// none. Its extrect is that of the tilted layer.
    pub fn set_tilt(&mut self, tilt: Option<Tilt>, backface_hidden: bool) {
        self.tilt = tilt.filter(|t| !t.is_flat());
        self.backface_hidden = backface_hidden;
        self.invalidate_extrect();
    }

    /// How far the viewer of the tilted layers of this board is, px (`None`
    /// is the default), where their vanishing point is, fractions of its
    /// box, and whether they are seen without perspective.
    pub fn set_perspective(
        &mut self,
        distance: Option<f32>,
        origin: (f32, f32),
        orthographic: bool,
    ) {
        self.perspective = distance.filter(|d| *d > 0.0);
        self.perspective_origin = origin;
        self.orthographic = orthographic;
    }

    /// The light of the layers in 3D of this board and their depth cues.
    pub fn set_scene(&mut self, scene: tilt::Scene) {
        self.scene = scene;
    }

    /// Where the camera of this board is and looks.
    pub fn set_camera(&mut self, camera: tilt::Camera) {
        self.camera = camera;
    }

    /// Where the camera of this board takes the points of its space, `None`
    /// while it rests (see `tilt::camera_view`).
    pub fn camera_view(&self) -> Option<tilt::M44> {
        let distance =
            (!self.orthographic).then(|| self.perspective.unwrap_or(tilt::DEFAULT_PERSPECTIVE));
        tilt::camera_view(&self.camera, self.vanishing_point(), distance)
    }

    /// The vanishing point of the tilted layers of this board: the point at
    /// the fractions `perspective_origin` of its box, as it lies.
    pub fn vanishing_point(&self) -> Point {
        let (fx, fy) = self.perspective_origin;
        let point = Point::new(
            self.selrect.x() + self.selrect.width() * fx,
            self.selrect.y() + self.selrect.height() * fy,
        );
        self.centered_transform().map_point(point)
    }

    /// How far the layer comes towards the viewer (see `translate_z`), and
    /// whether it is a 3D space (see `three_d_space`). Its extrect is that
    /// of the layer as it shows.
    pub fn set_depth(&mut self, z: f32, preserve_3d: bool) {
        self.translate_z = z;
        self.preserve_3d = preserve_3d;
        self.invalidate_extrect();
    }

    pub fn is_tilted(&self) -> bool {
        self.tilt.is_some()
    }

    /// Whether the layer leaves the plane: it tilts or comes out of it.
    pub fn is_three_d(&self) -> bool {
        self.tilt.is_some() || self.translate_z.abs() > 1e-6
    }

    /// Whether this group or board is a 3D space: set `preserve_3d`, not
    /// clipping, with nothing that would flatten what it holds into its
    /// plane (an opacity, a blur, a shadow, a blend or a mask), as CSS
    /// flattens a `preserve-3d` element. What it holds draws back to front.
    pub fn three_d_space(&self) -> bool {
        self.preserve_3d
            && match &self.shape_type {
                Type::Group(_) => !self.is_masked_group(),
                Type::Frame(_) => !self.clip_content,
                _ => false,
            }
            && self.opacity >= 0.999
            && self.shadows.iter().all(|s| s.hidden())
            && self.blur.is_none_or(|b| b.hidden || b.value <= 0.0)
            && self.blend_mode() == BlendMode::default()
    }

    /// Whether this is a group that is a 3D space (see `three_d_space`): it
    /// draws nothing of its own, its tilt and depth go into those of what it
    /// holds.
    pub fn is_space_group(&self) -> bool {
        matches!(self.shape_type, Type::Group(_)) && self.three_d_space()
    }

    /// Whether this board opens into the 3D space it is in, as a 3D space
    /// group does (see `is_space_node`): a 3D space itself (so it clips
    /// nothing), with no fill or stroke of its own to draw, in a group or a
    /// board that is a 3D space. Such as the main of a component built as a
    /// 3D space, which is always a board: in the space of another it keeps
    /// its depth, seen by the camera of that space, not its own.
    pub fn is_open_board(&self, shapes_pool: ShapesPoolRef) -> bool {
        matches!(self.shape_type, Type::Frame(_))
            && self.three_d_space()
            && self.fills.is_empty()
            && self.strokes.is_empty()
            && self
                .parent_id
                .filter(|id| !id.is_nil())
                .and_then(|id| shapes_pool.get(&id))
                .is_some_and(|parent| parent.three_d_space())
    }

    /// Whether this layer passes its tilt and depth to what it holds in the
    /// 3D space it is in, drawing nothing of its own: a 3D space group (see
    /// `is_space_group`) or a board that opens into the space (see
    /// `is_open_board`).
    pub fn is_space_node(&self, shapes_pool: ShapesPoolRef) -> bool {
        self.is_space_group() || self.is_open_board(shapes_pool)
    }

    /// Where this layer takes the points of the page in space (see
    /// `math::tilt::model44`).
    pub fn model44(&self) -> Option<tilt::M44> {
        tilt::model44(
            &self.selrect,
            &self.centered_transform(),
            self.tilt.as_ref(),
            self.translate_z,
        )
    }

    /// The board whose camera sees `self`, the outermost of a space chain
    /// (see `viewed_chain`), when it moved: the board it is in right away.
    /// The layers of a group that is no 3D space are seen in its plane,
    /// flat, which the camera sees (see `gtl/camera-of`, common).
    fn camera_of<'a>(&self, shapes_pool: ShapesPoolRef<'a>) -> Option<&'a Shape> {
        self.parent_id
            .filter(|id| !id.is_nil())
            .and_then(|id| shapes_pool.get(&id))
            .filter(|parent| {
                matches!(parent.shape_type, Type::Frame(_)) && !parent.camera.is_rest()
            })
    }

    /// Where this layer and the 3D spaces it is in (see `is_space_node`)
    /// take the points of the page in space, seen by the camera of the
    /// board of the outermost of them after (see `camera_of`: a layer in
    /// the plane leaves it while the camera moves); `None` when all stay in
    /// the plane, and that outermost layer, the top of its chain. Kept while
    /// a render runs (see `ShapesPoolImpl::begin_tilts`), each worked out
    /// from that of the 3D space it is in: the faces of the packs of the
    /// coffee aisle walked up five spaces several times a frame each (the
    /// depth sort, the light, the homographies).
    pub fn viewed_chain<'a>(
        &'a self,
        shapes_pool: ShapesPoolRef<'a>,
    ) -> (Option<tilt::M44>, &'a Shape) {
        if let Some((m, top_id)) = shapes_pool.kept_chain(&self.id) {
            let top = if top_id == self.id {
                Some(self)
            } else {
                shapes_pool.get(&top_id)
            };
            if let Some(top) = top {
                return (m, top);
            }
        }
        let space = self
            .parent_id
            .filter(|id| !id.is_nil())
            .and_then(|id| shapes_pool.get(&id))
            .filter(|parent| parent.is_space_node(shapes_pool));
        let (m, top) = match space {
            // where its space is, then where it is in it
            Some(space) => {
                let (sm, top) = space.viewed_chain(shapes_pool);
                let m = match (sm, self.model44()) {
                    (Some(sm), Some(m)) => Some(tilt::mul44(&sm, &m)),
                    (sm, m) => sm.or(m),
                };
                (m, top)
            }
            // the top of its chain, seen by the camera of its board
            None => {
                let m = self.model44();
                match self.camera_of(shapes_pool).and_then(Shape::camera_view) {
                    Some(v) => (
                        Some(match m {
                            Some(m) => tilt::mul44(&v, &m),
                            None => v,
                        }),
                        self,
                    ),
                    None => (m, self),
                }
            }
        };
        shapes_pool.keep_chain(self.id, (m, top.id));
        (m, top)
    }

    /// The corners of this layer in the 3D space it is in (see
    /// `viewed_chain`), and where the viewer of that space is.
    pub fn space_face(&self, shapes_pool: ShapesPoolRef) -> ([[f64; 3]; 4], [f64; 3]) {
        let (m, top) = self.viewed_chain(shapes_pool);
        let (distance, vp) = top.perspective_of(shapes_pool);
        let transform = self.centered_transform();
        let r = self.selrect;
        let corners = [
            (r.left, r.top),
            (r.right, r.top),
            (r.right, r.bottom),
            (r.left, r.bottom),
        ]
        .map(|(x, y)| {
            let p = transform.map_point(Point::new(x, y));
            let q = [p.x as f64, p.y as f64, 0.0];
            match &m {
                Some(m) => tilt::apply44(m, q),
                None => q,
            }
        });
        (corners, [vp.x as f64, vp.y as f64, distance as f64])
    }

    /// How far the middle of this layer comes towards the viewer in the 3D
    /// space it is in, px: what draws it before or after the other layers
    /// of a 3D space.
    pub fn depth(&self, shapes_pool: ShapesPoolRef) -> f64 {
        let center = self.center();
        match self.viewed_chain(shapes_pool).0 {
            Some(m) => tilt::apply44(&m, [center.x as f64, center.y as f64, 0.0])[2],
            None => 0.0,
        }
    }

    /// The distance of the viewer and the vanishing point the tilt of this
    /// layer is seen with: those of its board (see `vanishing_point`), the
    /// default around its own middle at the root.
    pub fn perspective_of(&self, shapes_pool: ShapesPoolRef) -> (f32, Point) {
        match self.board(shapes_pool) {
            Some(board) => {
                let distance = if board.orthographic {
                    tilt::ORTHOGRAPHIC_DISTANCE
                } else {
                    board.perspective.unwrap_or(tilt::DEFAULT_PERSPECTIVE)
                };
                (distance, board.vanishing_point())
            }
            None => (tilt::DEFAULT_PERSPECTIVE, self.center()),
        }
    }

    /// The board this layer is seen from, `None` at the root of the page:
    /// the board it is in, but one that opens into a 3D space (see
    /// `is_open_board`), which the camera of that space sees through.
    fn board<'a>(&self, shapes_pool: ShapesPoolRef<'a>) -> Option<&'a Shape> {
        self.camera_board(shapes_pool)
    }

    /// The board this layer is seen from (see `board`).
    pub fn camera_board<'a>(&self, shapes_pool: ShapesPoolRef<'a>) -> Option<&'a Shape> {
        let mut parent_id = self.parent_id;
        while let Some(id) = parent_id.filter(|id| !id.is_nil()) {
            let parent = shapes_pool.get(&id)?;
            if matches!(parent.shape_type, Type::Frame(_)) && !parent.is_open_board(shapes_pool) {
                return Some(parent);
            }
            parent_id = parent.parent_id;
        }
        None
    }

    /// How the light and the depth cues of its board show this layer when
    /// it leaves the plane, it or a 3D space group it is in (see
    /// `viewed_chain`, `tilt::scene_effects`); `None` for a layer in the
    /// plane and for a 3D space, which draws nothing in a light of its own:
    /// its layers do.
    pub fn scene_effects(&self, shapes_pool: ShapesPoolRef) -> Option<tilt::SceneEffects> {
        if self.three_d_space() {
            return None;
        }
        let (m, top) = self.viewed_chain(shapes_pool);
        let m = m?;
        let board = top.board(shapes_pool)?;
        if board.scene.is_empty() {
            return None;
        }
        let (distance, vp) = top.perspective_of(shapes_pool);
        let turn = top
            .camera_of(shapes_pool)
            .map(|camera| camera.camera.turn44());
        tilt::scene_effects(
            &m,
            self.center(),
            [vp.x as f64, vp.y as f64, distance as f64],
            &board.scene,
            turn.as_ref(),
        )
    }

    /// Whether this layer can show a brightness in the colours of what it
    /// draws (see `shade_colors`), so that it needs no layer to show it: a
    /// rect, an ellipse, a path or a boolean whose fills and strokes are no
    /// images. A text keeps its paint in its laid out paragraphs, a board
    /// draws what it holds.
    pub fn takes_shade_in_colors(&self) -> bool {
        matches!(
            self.shape_type,
            Type::Rect(_) | Type::Circle | Type::Path(_) | Type::Bool(_)
        ) && self.fills.iter().all(Fill::takes_shade)
            && self.strokes.iter().all(|stroke| stroke.fill.takes_shade())
    }

    /// Whether this group can pass a brightness to what it holds, each
    /// showing it in its colours (see `takes_shade_in_colors`), instead of
    /// a layer of its own: a group with nothing of its own to draw, nor a
    /// mask, whose layers all take it, as deep as they go. The brightness of
    /// a group and those of what it holds in their colours show alike (it
    /// scales colours, which compositing keeps).
    pub fn passes_shade(&self, shapes_pool: ShapesPoolRef) -> bool {
        matches!(self.shape_type, Type::Group(Group { masked: false, .. }))
            && self.fills.is_empty()
            && self.strokes.is_empty()
            && self.shadows.iter().all(|shadow| shadow.hidden())
            && self.children_ids_iter(true).all(|id| {
                shapes_pool.get(id).is_some_and(|child| {
                    child.takes_shade_in_colors() || child.passes_shade(shapes_pool)
                })
            })
    }

    /// Its fills, strokes and shadows as a brightness of `shade` shows them
    /// (see `fills::shaded_color`).
    pub fn shade_colors(&mut self, shade: f32) {
        for fill in self.fills.iter_mut() {
            fill.shade(shade);
        }
        for stroke in self.strokes.iter_mut() {
            stroke.fill.shade(shade);
        }
        for shadow in self.shadows.iter_mut() {
            shadow.color = fills::shaded_color(shadow.color, shade);
        }
    }

    /// This layer as `effects` (see `scene_effects`) show it: its opacity
    /// faded, its blur that of the depth cues too (their variances add) and
    /// its brightness, which its layer paints (see `scene_shade`).
    pub fn with_scene_effects(&self, effects: &tilt::SceneEffects) -> Shape {
        let mut shape = self.clone();
        shape.opacity *= effects.fade;
        if effects.blur > 0.0 {
            let blur = match shape
                .blur
                .filter(|b| !b.hidden && b.blur_type == BlurType::LayerBlur)
            {
                Some(own) => own.value.hypot(effects.blur),
                None => effects.blur,
            };
            shape.set_blur(Some(Blur::new(BlurType::LayerBlur, false, blur)));
        }
        if effects.shade != 1.0 {
            shape.scene_shade = Some(effects.shade);
        }
        shape
    }

    /// The distance of the viewer the units of this text that turn in 3D
    /// are seen from (see `tilt::unit_matrix`): that of its board. `None`
    /// without such units.
    pub fn unit_distance(&self, shapes_pool: ShapesPoolRef) -> Option<f32> {
        if !self.text_units.as_ref().is_some_and(TextUnits::has_tilts) {
            return None;
        }
        Some(self.perspective_of(shapes_pool).0)
    }

    /// The homography of the page this layer is drawn through in the plane
    /// of the layer it is in: its tilt and depth and those of the 3D space
    /// groups and open boards it is in, seen from the board of the outermost
    /// (see `math::tilt`); `None` when it stays in the plane, and for a 3D
    /// space group or an open board (see `is_space_node`), which passes its
    /// own to what it holds.
    pub fn tilt_matrix(&self, shapes_pool: ShapesPoolRef) -> Option<Matrix> {
        if let Some(kept) = shapes_pool.kept_tilt(&self.id) {
            return kept;
        }
        let matrix = self.own_tilt_matrix(shapes_pool);
        shapes_pool.keep_tilt(self.id, matrix);
        matrix
    }

    /// The homography of `tilt_matrix`, worked out.
    fn own_tilt_matrix(&self, shapes_pool: ShapesPoolRef) -> Option<Matrix> {
        if self.is_space_node(shapes_pool) {
            return None;
        }
        let (m, top) = self.viewed_chain(shapes_pool);
        let (distance, vp) = top.perspective_of(shapes_pool);
        m.map(|m| tilt::seen(&m, distance, vp))
    }

    pub fn set_vertical_align(&mut self, align: VerticalAlign) {
        self.vertical_align = align;
    }

    pub fn vertical_align(&self) -> VerticalAlign {
        self.vertical_align
    }

    pub fn clear_constraints(&mut self) {
        self.constraint_h = None;
        self.constraint_v = None;
    }

    pub fn set_constraint_h(&mut self, constraint: Option<ConstraintH>) {
        self.constraint_h = constraint;
    }

    pub fn constraint_h(&self, default: ConstraintH) -> ConstraintH {
        self.constraint_h.unwrap_or(default)
    }

    pub fn set_constraint_v(&mut self, constraint: Option<ConstraintV>) {
        self.constraint_v = constraint;
    }

    pub fn constraint_v(&self, default: ConstraintV) -> ConstraintV {
        self.constraint_v.unwrap_or(default)
    }

    pub fn set_hidden(&mut self, value: bool) {
        self.hidden = value;
    }

    pub fn set_hide_fill_on_export(&mut self, value: bool) {
        self.hide_fill_on_export = value;
    }

    pub fn svg_transform(&self) -> Option<Matrix> {
        self.svg_transform
    }

    pub fn set_deleted(&mut self, value: bool) {
        self.deleted = value;
    }

    pub fn deleted(&self) -> bool {
        self.deleted
    }

    // FIXME: These arguments could be grouped or simplified
    #[allow(clippy::too_many_arguments)]
    pub fn set_flex_layout_child_data(
        &mut self,
        margin_top: f32,
        margin_right: f32,
        margin_bottom: f32,
        margin_left: f32,
        h_sizing: Sizing,
        v_sizing: Sizing,
        max_h: Option<f32>,
        min_h: Option<f32>,
        max_w: Option<f32>,
        min_w: Option<f32>,
        align_self: Option<AlignSelf>,
        is_absolute: bool,
        z_index: Option<i32>,
    ) {
        self.layout_item = Some(LayoutItem {
            margin_top,
            margin_right,
            margin_bottom,
            margin_left,
            h_sizing,
            v_sizing,
            max_h,
            min_h,
            max_w,
            min_w,
            is_absolute,
            z_index,
            align_self,
        });
        self.sync_text_fill_width();
    }

    pub fn clear_layout(&mut self) {
        self.layout_item = None;
        if let Type::Frame(data) = &mut self.shape_type {
            data.layout = None;
        }
        self.sync_text_fill_width();
    }

    // FIXME: These arguments could be grouped or simplified
    #[allow(clippy::too_many_arguments)]
    pub fn set_flex_layout_data(
        &mut self,
        direction: FlexDirection,
        row_gap: f32,
        column_gap: f32,
        align_items: AlignItems,
        align_content: AlignContent,
        justify_items: JustifyItems,
        justify_content: JustifyContent,
        wrap_type: WrapType,
        padding_top: f32,
        padding_right: f32,
        padding_bottom: f32,
        padding_left: f32,
    ) {
        if let Type::Frame(data) = &mut self.shape_type {
            let layout_data = LayoutData {
                align_items,
                align_content,
                justify_items,
                justify_content,
                padding_top,
                padding_right,
                padding_bottom,
                padding_left,
                row_gap,
                column_gap,
            };

            let flex_data = FlexData {
                direction,
                wrap_type,
            };

            data.layout = Some(Layout::FlexLayout(layout_data, flex_data));
        }
    }

    // FIXME: These argumoents could be grouped or simplified
    #[allow(clippy::too_many_arguments)]
    pub fn set_grid_layout_data(
        &mut self,
        direction: GridDirection,
        row_gap: f32,
        column_gap: f32,
        align_items: AlignItems,
        align_content: AlignContent,
        justify_items: JustifyItems,
        justify_content: JustifyContent,
        padding_top: f32,
        padding_right: f32,
        padding_bottom: f32,
        padding_left: f32,
    ) {
        if let Type::Frame(data) = &mut self.shape_type {
            if let Some(Layout::GridLayout(layout_data, grid_data)) = &mut data.layout {
                layout_data.align_items = align_items;
                layout_data.align_content = align_content;
                layout_data.justify_items = justify_items;
                layout_data.justify_content = justify_content;
                layout_data.padding_top = padding_top;
                layout_data.padding_right = padding_right;
                layout_data.padding_bottom = padding_bottom;
                layout_data.padding_left = padding_left;
                layout_data.row_gap = row_gap;
                layout_data.column_gap = column_gap;
                grid_data.direction = direction;
            } else {
                let layout_data = LayoutData {
                    align_items,
                    align_content,
                    justify_items,
                    justify_content,
                    padding_top,
                    padding_right,
                    padding_bottom,
                    padding_left,
                    row_gap,
                    column_gap,
                };
                let mut grid_data = GridData::default();
                grid_data.direction = direction;
                data.layout = Some(Layout::GridLayout(layout_data, grid_data));
            }
        }
    }

    pub fn set_grid_columns(&mut self, tracks: Vec<GridTrack>) {
        let Type::Frame(frame_data) = &mut self.shape_type else {
            return;
        };
        let Some(Layout::GridLayout(_, grid_data)) = &mut frame_data.layout else {
            return;
        };
        grid_data.columns = tracks;
    }

    pub fn set_grid_rows(&mut self, tracks: Vec<GridTrack>) {
        let Type::Frame(frame_data) = &mut self.shape_type else {
            return;
        };
        let Some(Layout::GridLayout(_, grid_data)) = &mut frame_data.layout else {
            return;
        };
        grid_data.rows = tracks;
    }

    pub fn set_grid_cells(&mut self, cells: Vec<GridCell>) {
        let Type::Frame(frame_data) = &mut self.shape_type else {
            return;
        };
        let Some(Layout::GridLayout(_, grid_data)) = &mut frame_data.layout else {
            return;
        };
        grid_data.cells = cells;
    }

    pub fn set_blur(&mut self, blur: Option<Blur>) {
        self.invalidate_extrect();
        self.blur = blur;
    }

    pub fn set_background_blur(&mut self, blur: Option<Blur>) {
        self.invalidate_extrect();
        self.background_blur = blur;
    }

    pub fn visible_background_blur(&self) -> Option<Blur> {
        self.background_blur.filter(|blur| !blur.hidden)
    }

    /// Visible layer blur (`!hidden`, `LayerBlur`, `value > 0`).
    pub fn visible_layer_blur(&self) -> Option<Blur> {
        self.blur.filter(|blur| {
            !blur.hidden && blur.blur_type == BlurType::LayerBlur && blur.value > 0.0
        })
    }

    #[cfg(test)]
    pub fn add_child(&mut self, id: Uuid) {
        self.children.push(id);
    }

    pub fn compute_children_differences(&mut self, children: &[Uuid]) -> (Vec<Uuid>, Vec<Uuid>) {
        let current_set: HashSet<Uuid> = self.children.iter().copied().collect();
        let new_set: HashSet<Uuid> = children.iter().copied().collect();

        let added: Vec<Uuid> = new_set.difference(&current_set).copied().collect();
        let removed: Vec<Uuid> = current_set.difference(&new_set).copied().collect();
        (added, removed)
    }

    #[allow(dead_code)]
    pub fn fills(&self) -> std::slice::Iter<'_, Fill> {
        self.fills.iter()
    }

    pub fn set_fills(&mut self, fills: Vec<Fill>) {
        self.deferred_batch_fills = None;
        self.fills = fills;
    }

    pub fn add_fill(&mut self, f: Fill) {
        self.fills.push(f);
    }

    /// For a text, paint its spans with `fills` in place of their own while
    /// an animation of its fills plays (see `TextContent::set_fills_override`);
    /// `None`, or no fills, paints them with their own again.
    pub fn set_text_fills_override(&mut self, fills: Option<Vec<Fill>>) {
        if let Type::Text(ref mut text) = self.shape_type {
            text.set_fills_override(fills.filter(|fills| !fills.is_empty()));
        }
    }

    pub fn clear_fills(&mut self) {
        self.fills.clear();
    }

    pub fn visible_strokes(&self) -> impl DoubleEndedIterator<Item = &Stroke> {
        self.strokes
            .iter()
            .filter(|stroke| stroke.max_width() > MIN_STROKE_WIDTH)
    }

    pub fn has_visible_strokes(&self) -> bool {
        self.strokes
            .iter()
            .any(|stroke| stroke.max_width() > MIN_STROKE_WIDTH)
    }

    pub fn add_stroke(&mut self, s: Stroke) {
        self.invalidate_extrect();
        self.strokes.push(s)
    }

    /// Whether a drop-shadow spread grows this shape through its strokes
    /// ([`Self::apply_shadow_spread`]) instead of a geometric fill outset.
    pub fn spreads_through_strokes(&self) -> bool {
        matches!(
            self.shape_type,
            Type::Path(_) | Type::Bool(_) | Type::Circle
        )
    }

    /// Offsets the shape outline by `spread` with the shape's own joins:
    /// every stroke widens by `spread` on each side and a black `2·spread`
    /// center stroke grows the fill.
    pub fn apply_shadow_spread(&mut self, spread: f32) {
        let is_open = self.is_open();
        for stroke in self.strokes.iter_mut() {
            stroke.grow_by_spread(spread, is_open);
        }
        let mut outline =
            Stroke::new_center_stroke(2.0 * spread, StrokeStyle::Solid, None, None, None, None);
        outline.fill = Fill::Solid(SolidColor(skia::Color::BLACK));
        self.add_stroke(outline);
    }

    pub fn set_last_stroke_widths(&mut self, widths: [f32; 4]) -> Result<(), String> {
        let stroke = self.strokes.last_mut().ok_or("Shape has no strokes")?;
        stroke.widths = Some(widths);
        self.invalidate_extrect();
        Ok(())
    }

    pub fn set_stroke_fill(&mut self, f: Fill) -> Result<(), String> {
        let stroke = self.strokes.last_mut().ok_or("Shape has no strokes")?;
        stroke.fill = f;
        Ok(())
    }

    pub fn clear_strokes(&mut self) {
        self.deferred_batch_strokes = None;
        self.invalidate_extrect();
        self.strokes.clear();
    }

    pub fn set_deferred_batch_fills(&mut self, fills: Vec<Fill>) {
        self.deferred_batch_fills = Some(fills);
    }

    pub fn set_deferred_batch_strokes(&mut self, strokes: Vec<Stroke>) {
        self.deferred_batch_strokes = Some(strokes);
    }

    /// Apply fill/stroke records that were parsed from a batch upload but held
    /// back until text content exists and has been laid out.
    pub fn apply_deferred_batch_paint(&mut self) {
        if let Some(fills) = self.deferred_batch_fills.take() {
            self.fills = fills;
        }
        if let Some(strokes) = self.deferred_batch_strokes.take() {
            self.strokes = strokes;
            self.invalidate_extrect();
        }
    }

    pub fn set_path_segments(&mut self, segments: Vec<Segment>) {
        match &mut self.shape_type {
            Type::Bool(Bool { bool_type, .. }) => {
                let path = match bool_type {
                    // Exclusion booleans are computed with even-odd semantics but
                    // PathData uploads do not carry the fill rule.
                    BoolType::Exclusion => Path::new(segments).with_even_odd(true),
                    _ => Path::new(segments),
                };
                self.shape_type = Type::Bool(Bool {
                    bool_type: *bool_type,
                    path,
                });
            }
            Type::Path(_) => {
                self.shape_type = Type::Path(Path::new(segments));
            }
            _ => {}
        };
        self.invalidate_bounds();
        self.invalidate_extrect();
    }

    pub fn update_svg_raw_content(&mut self, font_manager: skia::FontMgr) {
        match &self.shape_type {
            Type::SVGRaw(sr) => {
                let dom_result = skia::svg::Dom::from_str(&sr.content, font_manager);
                match dom_result {
                    Ok(dom) => {
                        self.set_svg(dom);
                    }
                    Err(e) => {
                        eprintln!("Error parsing SVG. Error: {}", e);
                    }
                }
            }
            _ => panic!("Updating SVG raw content on non SVG Raw shape"),
        }
    }

    pub fn set_svg_raw_content(&mut self, content: String) {
        self.shape_type = Type::SVGRaw(SVGRaw::from_content(content));
    }

    pub fn set_blend_mode(&mut self, mode: BlendMode) {
        self.blend_mode = mode;
    }

    pub fn set_bool_type(&mut self, bool_type: BoolType) {
        self.shape_type = match &self.shape_type {
            Type::Bool(Bool { path, .. }) => Type::Bool(Bool {
                bool_type,
                path: path.clone(),
            }),
            _ => Type::Bool(Bool {
                bool_type,
                path: Path::default(),
            }),
        };
    }

    pub fn set_corners(&mut self, raw_corners: (f32, f32, f32, f32)) {
        if let Some(corners) = make_corners(raw_corners) {
            self.shape_type.set_corners(corners);
        } else {
            self.shape_type.clear_corners();
        }
        self.invalidate_bounds();
        self.invalidate_extrect();
    }

    pub fn set_svg(&mut self, svg: skia::svg::Dom) {
        self.svg = Some(svg);
    }

    pub fn blend_mode(&self) -> BlendMode {
        self.blend_mode
    }

    pub fn opacity(&self) -> f32 {
        self.opacity
    }

    pub fn hidden(&self) -> bool {
        self.hidden
    }

    #[allow(dead_code)]
    pub fn width(&self) -> f32 {
        self.selrect.width()
    }

    pub fn extrect(&self, shapes_pool: ShapesPoolRef, scale: f32) -> math::Rect {
        self.calculate_extrect(shapes_pool, scale)
    }

    pub fn visually_insignificant(&self, scale: f32, shapes_pool: ShapesPoolRef) -> bool {
        let extrect = self.extrect(shapes_pool, scale);
        extrect.width() * scale < MIN_VISIBLE_SIZE && extrect.height() * scale < MIN_VISIBLE_SIZE
    }

    pub fn should_use_antialias(&self, scale: f32, threshold: f32) -> bool {
        self.selrect.width() * scale > threshold || self.selrect.height() * scale > threshold
    }

    pub fn calculate_bounds(&self, apply_transform: bool) -> Bounds {
        let mut bounds = Bounds::new(
            Point::new(self.selrect.x(), self.selrect.y()),
            Point::new(self.selrect.x() + self.selrect.width(), self.selrect.y()),
            Point::new(
                self.selrect.x() + self.selrect.width(),
                self.selrect.y() + self.selrect.height(),
            ),
            Point::new(self.selrect.x(), self.selrect.y() + self.selrect.height()),
        );

        // Apply this transformation only when self.transform
        // is not the identity matrix because if it is,
        // the result of applying this transformations would be
        // the same identity matrix.
        if apply_transform && !self.transform.is_identity() {
            let mut matrix = self.transform;
            let center = self.center();
            matrix.post_translate(center);
            matrix.pre_translate(-center);
            bounds.transform_mut(&matrix);
        }

        bounds
    }

    pub fn bounds(&self) -> Bounds {
        *self.bounds.get_or_init(|| self.calculate_bounds(true))
    }

    pub fn selrect(&self) -> math::Rect {
        self.selrect
    }

    pub fn get_text_content(&self) -> &TextContent {
        match &self.shape_type {
            crate::shapes::Type::Text(text_content) => text_content,
            _ => panic!("Shape is not of type Text"),
        }
    }

    /// Calculates the bounding rectangle for a selrect shape's shadow, taking into account
    /// stroke widths and shadow properties.
    ///
    /// This method computes the expanded bounds that would be needed to fully render
    /// the shadow effect for a shape. It considers:
    /// - The base bounds (selection rectangle)
    /// - Maximum stroke width across all strokes, accounting for stroke rendering kind
    /// - Shadow offset (x, y displacement)
    /// - Shadow blur radius (expands bounds outward)
    /// - Whether the shadow is hidden
    ///
    /// # Arguments
    /// * `shadow` - The shadow configuration containing offset, blur, and visibility
    ///
    /// # Returns
    /// A `math::Rect` representing the bounding rectangle that encompasses the shadow.
    /// Returns an empty rectangle if the shadow is hidden.
    pub fn get_selrect_shadow_bounds(&self, shadow: &Shadow) -> math::Rect {
        let base_bounds = self.selrect();
        let mut rect = skia::Rect::new_empty();

        let mut max_stroke: Option<f32> = None;
        for stroke in self.strokes.iter() {
            let width = match stroke.render_kind(false) {
                StrokeKind::Inner => -stroke.width / 2.,
                StrokeKind::Center => 0.,
                StrokeKind::Outer => stroke.width,
            };
            max_stroke = Some(max_stroke.unwrap_or(f32::MIN).max(width));
        }
        if !shadow.hidden() {
            let (x, y) = shadow.offset;
            let mut shadow_rect = base_bounds;
            shadow_rect.left += x;
            shadow_rect.right += x;
            shadow_rect.top += y;
            shadow_rect.bottom += y;

            shadow_rect.left -= shadow.blur;
            shadow_rect.top -= shadow.blur;
            shadow_rect.right += shadow.blur;
            shadow_rect.bottom += shadow.blur;

            if let Some(max_stroke) = max_stroke {
                shadow_rect.left -= max_stroke;
                shadow_rect.right += max_stroke;
                shadow_rect.top -= max_stroke;
                shadow_rect.bottom += max_stroke;
            }
            rect.join(shadow_rect);
        }
        rect
    }

    fn apply_stroke_bounds(&self, bounds: Bounds, stroke_width: f32) -> Bounds {
        let mut result = bounds.to_rect();
        if stroke_width > 0.0 {
            let mut expanded_rect = bounds.to_rect();
            expanded_rect.inset((-stroke_width, -stroke_width));
            result.join(expanded_rect);
        }

        let cap_margin = self.cap_bounds_margin();
        if cap_margin > 0.0 {
            let mut cap_rect = bounds.to_rect();
            cap_rect.inset((-cap_margin, -cap_margin));
            result.join(cap_rect);
        }

        Bounds::from_rect(&result)
    }

    fn apply_cap_bounds(&self, bounds: Bounds, cap_margin: f32) -> Bounds {
        let mut result = bounds.to_rect();
        if cap_margin > 0.0 {
            result.inset((-cap_margin, -cap_margin));
        }
        Bounds::from_rect(&result)
    }

    fn apply_shadow_bounds(&self, bounds: Bounds) -> Bounds {
        // A path spread is a mitered stroke (`apply_shadow_spread`): its tips
        // reach up to Skia's miter limit (4) half-widths from the vertex.
        const MITER_LIMIT: f32 = 4.0;
        let mitered = matches!(self.shape_type, Type::Path(_) | Type::Bool(_));
        let max_stroke = Stroke::max_bounds_width(self.strokes.iter(), self.is_open());

        let mut rect = bounds.to_rect();
        for shadow in self.drop_shadows_visible() {
            if let Some(filter) = shadow.get_drop_shadow_filter() {
                let mut source = rect;
                if mitered && shadow.spread > 0.0 {
                    let tip = (MITER_LIMIT - 1.0) * (max_stroke + shadow.spread);
                    source.outset((tip, tip));
                }
                rect.join(filter.compute_fast_bounds(source));
            }
        }
        Bounds::from_rect(&rect)
    }

    fn apply_blur_bounds(&self, bounds: Bounds) -> Bounds {
        let mut rect = bounds.to_rect();
        let image_filter = self.image_filter(1.);
        if let Some(image_filter) = image_filter {
            let blur_bounds = image_filter.compute_fast_bounds(rect);
            rect.join(blur_bounds);
        }
        Bounds::from_rect(&rect)
    }

    pub fn extrect_depends_on_children(&self) -> bool {
        match self.shape_type {
            Type::Group(Group { masked: true, .. }) => true,
            Type::Group(_) | Type::Frame(_) => !self.clip_content,
            _ => false,
        }
    }

    fn apply_children_bounds(
        &self,
        bounds: Bounds,
        shapes_pool: ShapesPoolRef,
        scale: f32,
    ) -> Bounds {
        let mut rect = bounds.to_rect();

        match self.shape_type {
            Type::Group(Group { masked: true, .. }) => {
                let mut mask_rect: Option<math::Rect> = None;
                let mut content_rect: Option<math::Rect> = None;

                for (index, child_id) in self.children.iter().enumerate() {
                    if let Some(child_shape) = shapes_pool.get(child_id) {
                        let child_extrect = child_shape.calculate_extrect(shapes_pool, scale);

                        if index == 0 {
                            mask_rect = Some(child_extrect);
                        } else {
                            match content_rect.as_mut() {
                                Some(r) => r.join(child_extrect),
                                None => content_rect = Some(child_extrect),
                            }
                        }
                    }
                }

                // A mask that keeps what is out of it can leave all of it.
                let inverted = self.mask_mode().is_some_and(|mode| mode.inverted());
                match (mask_rect, content_rect) {
                    (_, Some(content)) if inverted => {
                        rect.join(content);
                    }
                    (Some(mut mask), Some(content)) => {
                        if mask.intersect(content) {
                            rect.join(mask);
                        }
                    }
                    (Some(mask), None) | (None, Some(mask)) => {
                        rect.join(mask);
                    }
                    (None, None) => {}
                }
            }

            Type::Group(_) | Type::Frame(_) if !self.clip_content => {
                // For frames and groups, we must always calculate extrect for all children
                // to ensure accurate bounds that include nested content across all tiles.
                // Using selrect for children can cause frames to be incorrectly omitted from
                // tiles where they have nested content.
                for child_id in self.children_ids_iter(false) {
                    if let Some(child_shape) = shapes_pool.get(child_id) {
                        // Always calculate full extrect for children to ensure accurate bounds
                        let child_extrect = child_shape.calculate_extrect(shapes_pool, scale);
                        rect.join(child_extrect);
                    }
                }
            }

            _ => {}
        }

        Bounds::from_rect(&rect)
    }

    pub fn apply_children_blur(&self, bounds: Bounds, tree: ShapesPoolRef) -> Bounds {
        let mut rect = bounds.to_rect();
        let mut children_blur = 0.0;
        let mut current_parent_id = self.parent_id;

        while let Some(parent_id) = current_parent_id {
            if parent_id.is_nil() {
                break;
            }

            if let Some(parent) = tree.get(&parent_id) {
                match parent.shape_type {
                    Type::Frame(_) | Type::Group(_) => {
                        if let Some(blur) = parent.blur {
                            if !blur.hidden && blur.blur_type == BlurType::LayerBlur {
                                children_blur += blur.value;
                            }
                        }
                    }
                    _ => {}
                }

                current_parent_id = parent.parent_id;
            } else {
                break;
            }
        }

        let sigma = radius_to_sigma(children_blur);
        let blur = skia::image_filters::blur((sigma, sigma), None, None, None);
        if let Some(image_filter) = blur {
            let blur_bounds = image_filter.compute_fast_bounds(rect);
            rect.join(blur_bounds);
        }
        Bounds::from_rect(&rect)
    }

    pub fn calculate_extrect(&self, shapes_pool: ShapesPoolRef, scale: f32) -> math::Rect {
        // `scale` is forwarded to children but intentionally NOT part of the cache key.
        if let Some(cached_extrect) = *self.extrect_cache.borrow() {
            return cached_extrect;
        }

        let extrect = self.calculate_extrect_uncached(shapes_pool, scale);

        *self.extrect_cache.borrow_mut() = Some(extrect);
        extrect
    }

    pub(crate) fn own_extrect_bounds(&self, unit_distance: Option<f32>) -> Bounds {
        self.expand_own_bounds(self.own_base_bounds_seen(unit_distance), true)
    }

    /// Bounds for a headless export rooted at this shape.
    ///
    /// Frames keep the classic board-box crop of overflowing children, but
    /// still expand by their own strokes / drop shadows / layer blur so those
    /// effects are not clipped (parity with single-export `extrect` for the
    /// board itself). Other shapes use full [`Self::extrect`].
    pub fn export_root_bounds(&self, tree: ShapesPoolRef, scale: f32) -> math::Rect {
        if matches!(self.shape_type, Type::Frame(_)) {
            let mut bounds = self.own_extrect_bounds(None);
            if !self.transform.is_identity() {
                bounds.transform_mut(&self.centered_transform());
            }
            bounds.to_rect()
        } else {
            self.extrect(tree, scale)
        }
    }

    /// The shape's own geometry bounds, before stroke/shadow/blur margins.
    fn own_base_bounds(&self) -> Bounds {
        self.own_base_bounds_seen(None)
    }

    /// `own_base_bounds`, the units of a text that turn in 3D seen from
    /// `unit_distance` (else from the distance a render gave it, see
    /// `text_unit_distance`).
    fn own_base_bounds_seen(&self, unit_distance: Option<f32>) -> Bounds {
        let shape = self;
        let max_stroke = Stroke::max_bounds_width(shape.strokes.iter(), shape.is_open());

        match &shape.shape_type {
            Type::Path(_) | Type::Bool(_) => {
                if let Some(path) = shape.get_skia_path() {
                    let cap_margin = shape.cap_bounds_margin();
                    let rect = path
                        .compute_tight_bounds()
                        .with_outset((max_stroke, max_stroke));
                    self.apply_cap_bounds(Bounds::from_rect(&rect), cap_margin)
                } else {
                    shape.calculate_bounds(false)
                }
            }
            Type::Text(text_content) => {
                // FIXME: we need to recalculate the text bounds here because the shape's selrect
                let bounds = text_content.calculate_bounds(shape, false);
                match &shape.text_units {
                    Some(units) => {
                        let rect = bounds.to_rect();
                        let outset =
                            units.outset(&rect, unit_distance.or(shape.text_unit_distance));
                        Bounds::from_rect(&rect.with_outset((outset, outset)))
                    }
                    None => bounds,
                }
            }
            _ => shape.calculate_bounds(false),
        }
    }

    fn expand_own_bounds(&self, bounds: Bounds, include_shadows: bool) -> Bounds {
        let max_stroke = Stroke::max_bounds_width(self.strokes.iter(), self.is_open());
        let mut bounds = self.apply_stroke_bounds(bounds, max_stroke);
        if include_shadows {
            bounds = self.apply_shadow_bounds(bounds);
        }
        self.apply_blur_bounds(bounds)
    }

    /// `own_base_bounds` for layer purposes: a text is never tighter than its selrect.
    fn own_layer_base_bounds(&self) -> Bounds {
        let mut bounds = self.own_base_bounds();
        if matches!(self.shape_type, Type::Text(_)) {
            let mut rect = bounds.to_rect();
            rect.join(self.selrect);
            bounds = Bounds::from_rect(&rect);
        }
        bounds
    }

    /// Bound for a `SaveLayerRec` wrapping this shape's own drawing, in
    /// untransformed space (callers concatenate [`Self::centered_transform`]
    /// first). Includes shadow/blur margins, so it is also a valid input bound
    /// for a layer whose paint carries an image filter.
    pub fn layer_bounds(&self) -> math::Rect {
        self.expand_own_bounds(self.own_layer_base_bounds(), true)
            .to_rect()
    }

    /// Geometry, strokes and layer blur in world space, without this shape's own
    /// drop shadows: those belong to the shape, not to an ancestor's shadow mask.
    pub fn silhouette_rect(&self) -> math::Rect {
        let mut bounds = self.expand_own_bounds(self.own_layer_base_bounds(), false);
        if !self.transform.is_identity() {
            bounds.transform_mut(&self.centered_transform());
        }
        bounds.to_rect()
    }

    fn calculate_extrect_uncached(&self, shapes_pool: ShapesPoolRef, scale: f32) -> math::Rect {
        // Own outsets (strokes, shadows, blur) are local-space, so they expand before the
        // shape transform. Children extrects are already world-space: join them after it.
        let mut bounds = self.own_extrect_bounds(self.unit_distance(shapes_pool));

        if !self.transform.is_identity() {
            let mut matrix = self.transform;
            let center = self.center();
            matrix.post_translate(center);
            matrix.pre_translate(-center);
            bounds.transform_mut(&matrix);
        }

        bounds = self.apply_children_bounds(bounds, shapes_pool, scale);
        bounds = self.apply_children_blur(bounds, shapes_pool);

        // A tilted layer shows what it draws, and what it holds, tilted.
        let rect = bounds.to_rect();
        self.tilt_matrix(shapes_pool)
            .and_then(|h| tilt::project_rect(&h, &rect))
            .unwrap_or(rect)
    }

    pub fn left_top(&self) -> Point {
        Point::new(self.selrect.left, self.selrect.top)
    }

    pub fn center(&self) -> Point {
        self.selrect.center()
    }

    // TODO: This can be used in more places
    pub fn centered_transform(&self) -> Matrix {
        let center = self.center();
        let mut matrix = self.transform;
        matrix.post_translate(center);
        matrix.pre_translate(-center);
        matrix
    }

    pub fn clip(&self) -> bool {
        self.clip_content
    }

    pub fn cap_bounds_margin(&self) -> f32 {
        if !self.is_open() {
            return 0.0;
        }
        self.strokes
            .iter()
            .map(|stroke| stroke.cap_bounds_margin())
            .fold(0.0, f32::max)
    }

    pub fn has_cap_bounds(&self) -> bool {
        self.cap_bounds_margin() > 0.0
    }

    pub fn mask_id(&self) -> Option<Uuid> {
        self.is_masked_group()
            .then(|| self.children.first().copied())
            .flatten()
    }

    pub fn children_count(&self) -> usize {
        self.children_ids_iter(false).count()
    }

    pub fn children_ids(&self, include_hidden: bool) -> Vec<Uuid> {
        if include_hidden {
            return self.children.iter().rev().copied().collect();
        }

        if let Type::Bool(_) = self.shape_type {
            Vec::new()
        } else if let Type::Group(group) = self.shape_type {
            if group.masked {
                self.children
                    .iter()
                    .rev()
                    .take(self.children.len() - 1)
                    .copied()
                    .collect()
            } else {
                self.children.iter().rev().copied().collect()
            }
        } else {
            self.children.iter().rev().copied().collect()
        }
    }

    pub fn children_ids_iter(&self, include_hidden: bool) -> Box<dyn Iterator<Item = &Uuid> + '_> {
        if include_hidden {
            return Box::new(self.children.iter().rev());
        }

        if let Type::Bool(_) = self.shape_type {
            Box::new([].iter())
        } else if let Type::Group(group) = self.shape_type {
            if group.masked {
                Box::new(self.children.iter().rev().take(self.children.len() - 1))
            } else {
                Box::new(self.children.iter().rev())
            }
        } else {
            Box::new(self.children.iter().rev())
        }
    }

    /// Returns children in forward (non-reversed) order - useful for layout calculations
    pub fn children_ids_iter_forward(
        &self,
        include_hidden: bool,
    ) -> Box<dyn Iterator<Item = &Uuid> + '_> {
        if include_hidden {
            return Box::new(self.children.iter());
        }

        if let Type::Bool(_) = self.shape_type {
            Box::new([].iter())
        } else if let Type::Group(group) = self.shape_type {
            if group.masked {
                Box::new(self.children.iter().skip(1))
            } else {
                Box::new(self.children.iter())
            }
        } else {
            Box::new(self.children.iter())
        }
    }

    pub fn all_children(
        &self,
        shapes: ShapesPoolRef,
        include_hidden: bool,
        include_self: bool,
    ) -> Vec<Uuid> {
        let all_children = self.children_ids_iter(include_hidden).flat_map(|id| {
            shapes
                .get(id)
                .map(|s| s.all_children(shapes, include_hidden, true))
                .unwrap_or_default()
        });

        if include_self {
            once(self.id).chain(all_children).collect()
        } else {
            all_children.collect()
        }
    }

    pub fn all_children_iter<'a>(
        &'a self,
        shapes: ShapesPoolRef<'a>,
        include_hidden: bool,
        include_self: bool,
    ) -> Box<dyn Iterator<Item = Uuid> + 'a> {
        let all_children = self.children_ids_iter(include_hidden).flat_map(move |id| {
            if let Some(shape) = shapes.get(id) {
                shape.all_children_iter(shapes, include_hidden, true)
            } else {
                Box::new(std::iter::empty())
            }
        });

        if include_self {
            Box::new(once(self.id).chain(all_children))
        } else {
            Box::new(all_children)
        }
    }

    pub fn get_matrix(&self) -> Matrix {
        let mut matrix = Matrix::new_identity();
        matrix.post_translate(self.left_top());
        matrix.post_rotate(self.rotation, self.center());
        matrix
    }

    #[allow(dead_code)]
    pub fn get_concatenated_matrix(&self, shapes: ShapesPoolRef) -> Matrix {
        let mut matrix = Matrix::new_identity();
        let mut current_id = self.id;
        while let Some(parent_id) = shapes.get(&current_id).and_then(|s| s.parent_id) {
            if parent_id == Uuid::nil() {
                break;
            }

            if let Some(parent) = shapes.get(&parent_id) {
                matrix.pre_concat(&parent.get_matrix());
                current_id = parent_id;
            } else {
                // FIXME: This should panic! I've removed it temporarily until
                // we fix the problems with shapes without parents.
                // panic!("Parent can't be found");
                break;
            }
        }
        matrix
    }

    pub fn image_filter(&self, scale: f32) -> Option<skia::ImageFilter> {
        self.blur
            .filter(|blur| !blur.hidden)
            .and_then(|blur| match blur.blur_type {
                BlurType::LayerBlur => {
                    let sigma = radius_to_sigma(blur.value * scale);
                    skia::image_filters::blur((sigma, sigma), None, None, None)
                }
                BlurType::BackgroundBlur => None,
            })
    }

    /// Font families used by this shape (the text spans' families), or an
    /// empty vec for non-text shapes.
    pub fn font_families(&self) -> Vec<FontFamily> {
        match &self.shape_type {
            Type::Text(content) => content.font_families(),
            _ => Vec::new(),
        }
    }

    #[allow(dead_code)]
    pub fn mask_filter(&self, scale: f32) -> Option<skia::MaskFilter> {
        self.blur
            .filter(|blur| !blur.hidden)
            .and_then(|blur| match blur.blur_type {
                BlurType::LayerBlur => {
                    let sigma = radius_to_sigma(blur.value * scale);
                    skia::MaskFilter::blur(skia::BlurStyle::Normal, sigma, Some(true))
                }
                BlurType::BackgroundBlur => None,
            })
    }

    pub fn is_recursive(&self) -> bool {
        matches!(
            self.shape_type,
            Type::Frame(_) | Type::Group(_) | Type::Bool(_)
        )
    }

    pub fn is_open(&self) -> bool {
        matches!(&self.shape_type, Type::Path(p) if p.is_open())
    }

    pub fn add_shadow(&mut self, shadow: Shadow) {
        self.invalidate_extrect();
        self.shadows.push(shadow);
    }

    pub fn clear_shadows(&mut self) {
        self.invalidate_extrect();
        self.shadows.clear();
    }

    #[allow(dead_code)]
    pub fn drop_shadows(&self) -> impl DoubleEndedIterator<Item = &Shadow> {
        self.shadows
            .iter()
            .rev()
            .filter(|shadow| shadow.style() == ShadowStyle::Drop)
    }

    pub fn drop_shadows_visible(&self) -> impl DoubleEndedIterator<Item = &Shadow> {
        self.shadows
            .iter()
            .rev()
            .filter(|shadow| shadow.style() == ShadowStyle::Drop && !shadow.hidden())
    }

    pub fn clears_drop_shadow_underneath(&self) -> bool {
        !matches!(self.shape_type, Type::Text(_))
            && self.has_fills()
            && !self.fills.iter().any(Fill::is_opaque)
    }

    #[allow(dead_code)]
    pub fn inner_shadows(&self) -> impl DoubleEndedIterator<Item = &Shadow> {
        self.shadows
            .iter()
            .rev()
            .filter(|shadow| shadow.style() == ShadowStyle::Inner)
    }

    pub fn inner_shadows_visible(&self) -> impl DoubleEndedIterator<Item = &Shadow> {
        self.shadows
            .iter()
            .rev()
            .filter(|shadow| shadow.style() == ShadowStyle::Inner && !shadow.hidden())
    }

    pub fn to_path_transform(&self) -> Option<Matrix> {
        match self.shape_type {
            Type::Path(_) | Type::Bool(_) => {
                let center = self.center();
                let mut matrix = Matrix::new_identity();
                matrix.pre_translate(center);
                matrix.pre_concat(&self.transform.invert()?);
                matrix.pre_translate(-center);
                Some(matrix)
            }
            _ => None,
        }
    }

    pub fn add_paragraph(&mut self, paragraph: Paragraph) -> Result<(), String> {
        match self.shape_type {
            Type::Text(ref mut text) => {
                text.add_paragraph(paragraph);
                Ok(())
            }
            _ => Err("Shape is not a text".to_string()),
        }
    }

    pub fn clear_text(&mut self) {
        self.invalidate_extrect();
        if let Type::Text(old_text_content) = &self.shape_type {
            let new_text_content = TextContent::new(self.selrect, old_text_content.grow_type());
            self.shape_type = Type::Text(new_text_content);
            self.sync_text_fill_width();
        }
    }

    pub fn get_skia_path(&self) -> Option<skia::Path> {
        if let Some(path) = self.shape_type.path() {
            let mut skia_path = path.to_skia_path(self.svg_attrs.as_ref());
            if !math::identitish(&self.transform) {
                if let Some(path_transform) = self.to_path_transform() {
                    skia_path = skia_path.make_transform(&path_transform);
                }
            }
            Some(skia_path)
        } else {
            None
        }
    }

    /// Same `concat` applied around [`center`](Self::center) as in `render_shape` (non-text branch).
    fn shape_document_transform(&self) -> Matrix {
        let c = self.center();
        let mut m = self.transform;
        m.post_translate(c);
        m.pre_translate(-c);
        m
    }

    /// Fill silhouette only, document space (matches fill rendering).
    fn drag_crop_fill_clip_path_skia(&self) -> Option<skia::Path> {
        match &self.shape_type {
            Type::Rect(r) => {
                let p = Path::new(shape_to_path::rect_segments(self, r.corners));
                Some(p.to_skia_path(self.svg_attrs.as_ref()))
            }
            Type::Circle => {
                let p = Path::new(shape_to_path::circle_segments(self));
                Some(p.to_skia_path(self.svg_attrs.as_ref()))
            }
            Type::Path(_) | Type::Bool(_) => {
                let sk = self.get_skia_path()?;
                Some(sk.make_transform(&self.shape_document_transform()))
            }
            _ => None,
        }
    }

    /// Whether this shape may use the backbuffer crop fast path during interactive drag.
    ///
    /// Conservative: only effects and fills that match what we snapshot and clip in
    /// [`drag_crop_clip_path`](Self::drag_crop_clip_path). Text is never safe (glyph layout,
    /// no `drag_crop_clip_path`).
    pub fn is_safe_for_drag_crop_cache(&self, shapes_pool: ShapesPoolRef) -> bool {
        if matches!(self.shape_type, Type::Text(_)) {
            return false;
        }

        if matches!(self.shape_type, Type::Group(_)) {
            return false;
        }

        // If a frame shows overflow (clip_content=false) and its visible content exceeds the
        // frame bounds, a cached crop anchored to the frame can easily become incorrect while
        // moving (children can extend beyond selrect). Be conservative and render live.
        if matches!(self.shape_type, Type::Frame(_)) && !self.clip_content {
            let extrect = self.extrect(shapes_pool, 1.0);
            let sr = self.selrect;
            let exceeds = extrect.left < sr.left
                || extrect.top < sr.top
                || extrect.right > sr.right
                || extrect.bottom > sr.bottom;
            if exceeds {
                return false;
            }
        }

        !self.has_cap_bounds()
            && self.blur.is_none()
            && self.background_blur.is_none()
            && self.shadows.is_empty()
            && (self.opacity - 1.0).abs() <= 1e-4
            && self.blend_mode().0 == skia::BlendMode::SrcOver
    }

    /// Fill + visible strokes in **document space** for clipping interactive drag textures.
    ///
    /// The backbuffer crop uses an axis-aligned `extrect`; we clip the blit so backdrop pixels
    /// outside the real silhouette (fill and stroke regions) are not smeared. Strokes use
    /// [`stroke_to_path`](stroke_to_path) like the main renderer, then union with the fill path.
    pub fn drag_crop_clip_path(&self) -> Option<skia::Path> {
        let mut acc = self.drag_crop_fill_clip_path_skia()?;
        if !self.has_visible_strokes() {
            return Some(acc);
        }

        let shape_path = match &self.shape_type {
            Type::Rect(r) => Path::new(shape_to_path::rect_segments(self, r.corners)),
            Type::Circle => Path::new(shape_to_path::circle_segments(self)),
            Type::Path(_) | Type::Bool(_) => self.shape_type.path()?.clone(),
            _ => return Some(acc),
        };

        let path_transform = self.to_path_transform();

        for stroke in self.visible_strokes() {
            let Some(stroke_region) = stroke_to_path(
                stroke,
                &shape_path,
                path_transform.as_ref(),
                &self.selrect,
                self.svg_attrs.as_ref(),
                true,
            ) else {
                continue;
            };
            let sk = stroke_region.to_skia_path(self.svg_attrs.as_ref());
            acc = acc.op(&sk, skia::PathOp::Union).unwrap_or(acc);
        }

        Some(acc)
    }

    fn transform_selrect(&mut self, transform: &Matrix) {
        if math::is_move_only_matrix(transform) {
            let tx = transform.translate_x();
            let ty = transform.translate_y();
            // `self.transform` (rotation/scale around center) is unchanged by translation.
            self.selrect = math::Rect::from_xywh(
                self.selrect.left + tx,
                self.selrect.top + ty,
                self.selrect.width(),
                self.selrect.height(),
            );
            return;
        }

        let mut center = self.selrect.center();
        center = transform.map_point(center);

        let bounds = self.bounds().transform(transform);
        self.transform = bounds.transform_matrix().unwrap_or_default();

        let width = bounds.width();
        let height = bounds.height();

        let new_selrect = math::Rect::from_xywh(
            center.x - width / 2.0,
            center.y - height / 2.0,
            width,
            height,
        );
        self.selrect = new_selrect;
    }

    pub fn apply_transform(&mut self, transform: &Matrix) {
        self.transform_selrect(transform);

        // Outsets (strokes, shadows, blur, children) are translation-invariant,
        // so the cached extrect can be shifted instead of invalidated.
        // The bounds cache must always be invalidated so that callers such as
        // grid_cell_data get the updated position after a drag.
        if math::is_move_only_matrix(transform) {
            let tx = transform.translate_x();
            let ty = transform.translate_y();
            if let Some(rect) = self.extrect_cache.borrow_mut().as_mut() {
                *rect = math::Rect::from_xywh(
                    rect.left + tx,
                    rect.top + ty,
                    rect.width(),
                    rect.height(),
                );
            }
            self.invalidate_bounds();
        } else {
            self.invalidate_extrect();
            self.invalidate_bounds();
        }

        if let shape_type @ (Type::Path(_) | Type::Bool(_)) = &mut self.shape_type {
            if let Some(path) = shape_type.path_mut() {
                path.transform(transform);
            }
        } else if let Type::Text(text) = &mut self.shape_type {
            text.transform(transform);
        } else if let Type::SVGRaw(_) = &mut self.shape_type {
            self.svg_transform = Some(*transform);
        }
    }

    /// Applies `transform` as a whole: the shape keeps the size of its box
    /// and its content, and the scale, rotation or skew of `transform` go
    /// into `self.transform` around the moved center. A text whose content
    /// is scaled (an animation, the scale tool) so draws its layout at rest
    /// scaled as a whole, instead of growing or shrinking its box and laying
    /// the text out again at another size.
    pub fn apply_rigid_transform(&mut self, transform: &Matrix) {
        if math::is_move_only_matrix(transform) {
            self.apply_transform(transform);
            return;
        }

        let center = self.selrect.center();
        let moved = transform.map_point(center);
        let (dx, dy) = (moved.x - center.x, moved.y - center.y);

        let mut linear = *transform;
        linear.set_translate_x(0.0);
        linear.set_translate_y(0.0);
        self.transform = Matrix::concat(&linear, &self.transform);
        self.selrect = math::Rect::from_xywh(
            self.selrect.left + dx,
            self.selrect.top + dy,
            self.selrect.width(),
            self.selrect.height(),
        );
        self.invalidate_extrect();
        self.invalidate_bounds();

        if let Type::Text(text) = &mut self.shape_type {
            text.transform(&Matrix::translate((dx, dy)));
        }
    }

    pub fn apply_structure(&mut self, structure: &Vec<StructureEntry>) {
        let mut result = IndexSet::<Uuid>::from_iter(self.children.iter().copied());
        let mut to_remove = HashSet::<&Uuid>::new();

        for st in structure {
            match st.entry_type {
                StructureEntryType::AddChild => {
                    // Same as `d/insert-at-index`: the index counts the child
                    // at its old position.
                    let index = st.index as usize;
                    let index = match result.get_index_of(&st.id) {
                        Some(current) if current < index => usize::min(index - 1, result.len() - 1),
                        Some(_) => index,
                        None => usize::min(index, result.len()),
                    };
                    result.shift_insert(index, st.id);
                }
                StructureEntryType::RemoveChild => {
                    to_remove.insert(&st.id);
                }
                _ => {}
            }
        }

        self.children = result
            .iter()
            .filter(|id| !to_remove.contains(id))
            .copied()
            .collect();
    }

    pub fn transformed(
        &self,
        transform: Option<&Matrix>,
        structure: Option<&Vec<StructureEntry>>,
    ) -> Self {
        let mut shape: Cow<Shape> = Cow::Borrowed(self);
        if let Some(transform) = transform {
            shape.to_mut().apply_transform(transform);
        }
        if let Some(structure) = structure {
            shape.to_mut().apply_structure(structure);
        }

        shape.into_owned()
    }

    pub fn is_absolute(&self) -> bool {
        match &self.layout_item {
            Some(LayoutItem { is_absolute, .. }) => *is_absolute,
            _ => false,
        }
    }

    /// Whether flex layout places this shape: neither absolute nor hidden.
    pub fn is_in_flow(&self) -> bool {
        !self.is_absolute() && !self.hidden()
    }

    pub fn z_index(&self) -> i32 {
        match &self.layout_item {
            Some(LayoutItem {
                z_index: Some(z), ..
            }) => *z,
            _ => 0,
        }
    }

    #[allow(dead_code)]
    pub fn has_z_index(&self) -> bool {
        matches!(
            &self.layout_item,
            Some(LayoutItem {
                z_index: Some(_),
                ..
            })
        )
    }

    pub fn is_layout_vertical_auto(&self) -> bool {
        match &self.layout_item {
            Some(LayoutItem { v_sizing, .. }) => v_sizing == &Sizing::Auto,
            _ => false,
        }
    }

    pub fn is_layout_vertical_fill(&self) -> bool {
        match &self.layout_item {
            Some(LayoutItem { v_sizing, .. }) => v_sizing == &Sizing::Fill,
            _ => false,
        }
    }

    pub fn is_layout_horizontal_auto(&self) -> bool {
        match &self.layout_item {
            Some(LayoutItem { h_sizing, .. }) => h_sizing == &Sizing::Auto,
            _ => false,
        }
    }

    pub fn is_layout_horizontal_fill(&self) -> bool {
        match &self.layout_item {
            Some(LayoutItem { h_sizing, .. }) => h_sizing == &Sizing::Fill,
            _ => false,
        }
    }

    pub fn has_fills(&self) -> bool {
        !self.fills.is_empty()
    }

    pub fn has_only_image_fills(&self) -> bool {
        has_only_image_fills(&self.fills)
    }

    /// Whether this fill-less leaf paints its group's fills (SVG inheritance,
    /// broken by `fill="none"`).
    pub fn inherits_fills(&self) -> bool {
        self.fills.is_empty()
            && !matches!(self.shape_type, Type::Group(_) | Type::Frame(_))
            && !self.svg_attrs.as_ref().is_some_and(|attrs| attrs.fill_none)
    }

    /// Fills a fill-less child inherits when rendering starts at this shape:
    /// the nearest group's fills, or none past a frame (seeds `nested_fills`).
    pub fn inherited_fills(&self, shapes: ShapesPoolRef) -> Vec<Fill> {
        let mut parent_id = self.parent_id;
        while let Some(id) = parent_id {
            let Some(parent) = shapes.get(&id) else {
                break;
            };
            match parent.shape_type {
                Type::Group(_) => return parent.fills.clone(),
                Type::Frame(_) => break,
                _ => parent_id = parent.parent_id,
            }
        }
        Vec::new()
    }

    /// Determines if this frame or group can be flattened (doesn't affect children visually)
    /// A container can be flattened if it has no visual effects that affect its children
    /// and doesn't render its own content (no fills/strokes)
    pub fn can_flatten(&self) -> bool {
        // Only frames and groups can be flattened
        if !matches!(self.shape_type, Type::Frame(_) | Type::Group(_)) {
            return false;
        }

        // Cannot flatten if it has visual effects that affect children:

        if self.clip_content || self.is_three_d() || self.preserve_3d {
            return false;
        }

        if !self.transform.is_identity() {
            return false;
        }

        if self.opacity != 1.0 {
            return false;
        }

        if self.blend_mode() != BlendMode::default() {
            return false;
        }

        if self.blur.is_some() || self.background_blur.is_some() {
            return false;
        }

        if !self.shadows.is_empty() {
            return false;
        }

        if let Type::Group(group) = &self.shape_type {
            if group.masked {
                return false;
            }
        }

        if self.hidden {
            return false;
        }

        // If the container itself has fills/strokes, it renders something visible
        // We cannot flatten containers that render their own background/border
        // because they need to be rendered even if they don't affect children
        if self.has_fills() || self.has_visible_strokes() {
            return false;
        }

        true
    }

    /// Checks if this shape needs a layer for rendering due to visual effects
    /// (opacity < 1.0, non-default blend mode, or frame clip layer blur)
    pub fn needs_layer(&self) -> bool {
        self.opacity() < 1.0
            || self.scene_shade.is_some()
            || self.blend_mode().0 != skia::BlendMode::SrcOver
            || self.has_frame_clip_layer_blur()
            || (matches!(self.shape_type, Type::Group(g) if g.masked))
    }

    /// Checks if this frame has clip layer blur (affects children)
    /// A frame has clip layer blur if it clips content and has layer blur
    pub fn has_frame_clip_layer_blur(&self) -> bool {
        self.frame_clip_layer_blur().is_some()
    }

    /// Returns the frame clip layer blur if this frame has one
    /// A frame has clip layer blur if it clips content and has layer blur
    pub fn frame_clip_layer_blur(&self) -> Option<Blur> {
        use crate::shapes::BlurType;
        match self.shape_type {
            Type::Frame(_) if self.clip_content => self.blur.filter(|blur| {
                !blur.hidden && blur.blur_type == BlurType::LayerBlur && blur.value > 0.0
            }),
            _ => None,
        }
    }

    /// A group whose first child clips the rest of its content.
    pub fn is_masked_group(&self) -> bool {
        matches!(self.shape_type, Type::Group(Group { masked: true, .. }))
    }

    pub fn masked_group_layer_blur(&self) -> Option<Blur> {
        use crate::shapes::BlurType;
        match self.shape_type {
            Type::Group(Group { masked: true, .. }) => self.blur.filter(|blur| {
                !blur.hidden && blur.blur_type == BlurType::LayerBlur && blur.value > 0.0
            }),
            _ => None,
        }
    }

    /// How far this frame or group's effects carry its descendants' pixels
    /// past their own bounds, in document units: a group's widest drop shadow
    /// (a masked group's layer filter casts it, other groups' texts repeat
    /// it) plus the layer blur.
    pub fn children_reach(&self) -> f32 {
        let reach = |filter: Option<skia::ImageFilter>| {
            filter.map_or(0.0, |f| {
                let r = f.compute_fast_bounds(math::Rect::default());
                (-r.left).max(-r.top).max(r.right).max(r.bottom)
            })
        };
        let shadows = match self.shape_type {
            Type::Group(_) => self
                .drop_shadows_visible()
                .map(|shadow| reach(shadow.get_drop_shadow_filter()))
                .fold(0.0, f32::max),
            Type::Frame(_) => 0.0,
            _ => return 0.0,
        };
        let blur = self.visible_layer_blur().map_or(0.0, |blur| {
            let sigma = radius_to_sigma(blur.value);
            reach(skia::image_filters::blur((sigma, sigma), None, None, None))
        });
        shadows + blur
    }

    /// Shadows of the given style that a group's layer filter must carry,
    /// bottom-most first, already converted to device space.
    ///
    /// Containers use the stricter `is_perceptible_at_scale_for` floor: a
    /// shadow too small to see is not worth a filter pass.
    fn masked_group_layer_shadows(
        &self,
        scale: f32,
        style: ShadowStyle,
    ) -> impl Iterator<Item = Shadow> + '_ {
        self.shadows
            .iter()
            .rev()
            .filter(move |shadow| {
                shadow.style() == style
                    && !shadow.hidden()
                    && shadow.is_perceptible_at_scale_for(scale, true)
            })
            .map(move |shadow| {
                let mut scaled = *shadow;
                scaled.scale_to_device(scale);
                scaled
            })
    }

    /// Source graphic with every visible inner shadow of the masked group over
    /// it, for the CPU export renderer; `None` without inner shadows.
    pub fn masked_group_inner_shadow_filter(&self) -> Option<skia::ImageFilter> {
        if !self.is_masked_group() {
            return None;
        }

        let mut layers: Vec<Option<skia::ImageFilter>> = vec![None];
        for shadow in self.inner_shadows_visible() {
            layers.push(shadow.get_inner_shadow_filter());
        }

        if layers.len() > 1 {
            skia::image_filters::merge(layers, None)
        } else {
            None
        }
    }

    /// Image filter for the `save_layer` that wraps a masked group, i.e. for
    /// the result *after* the mask has been composited into it.
    ///
    /// Mirrors the filter chain the SVG renderer builds for a group
    /// (`app.common.geom.shapes.bounds/shape->filters`): drop shadows, then the
    /// source graphic, then inner shadows, with the layer blur over all of it.
    /// A drop shadow on a masked group is therefore derived from the real
    /// masked pixels instead of from the group's own (empty) geometry.
    ///
    /// The layer is opened on a canvas that still has an identity matrix, so
    /// every blur radius, spread and offset is pre-multiplied by `scale`.
    /// `skip_shadows` mirrors `should_skip_drop_shadows` and `skip_blur`
    /// mirrors fast mode.
    pub fn masked_group_layer_filter(
        &self,
        scale: f32,
        skip_shadows: bool,
        skip_blur: bool,
    ) -> Option<skia::ImageFilter> {
        if !self.is_masked_group() {
            return None;
        }

        // `merge` composites its inputs bottom-to-top and reads `None` as the
        // source graphic, which is exactly the SVG primitive order.
        let mut layers: Vec<Option<skia::ImageFilter>> = Vec::new();

        if !skip_shadows {
            for shadow in self.masked_group_layer_shadows(scale, ShadowStyle::Drop) {
                layers.push(shadow.get_layer_drop_shadow_filter());
            }
        }

        layers.push(None);

        if !skip_shadows {
            for shadow in self.masked_group_layer_shadows(scale, ShadowStyle::Inner) {
                layers.push(shadow.get_inner_shadow_filter());
            }
        }

        let mut filter = if layers.len() > 1 {
            skia::image_filters::merge(layers, None)
        } else {
            None
        };

        if !skip_blur {
            if let Some(blur) = self.masked_group_layer_blur() {
                // Scale the sigma, not the radius — see `Shadow::scale_to_device`.
                let sigma = radius_to_sigma(blur.value) * scale;
                // Keep the shadows if the blur filter cannot be built.
                if let Some(blurred) =
                    skia::image_filters::blur((sigma, sigma), None, filter.clone(), None)
                {
                    filter = Some(blurred);
                }
            }
        }

        filter
    }

    /// A plain group with a visible inner shadow. The SVG renderer casts it
    /// over everything the group holds, so the renderer draws the children
    /// into a layer filtered by [`Self::group_inner_shadow_layer_filter`].
    ///
    /// Keyed on the shape alone: the layer is opened and restored on
    /// different walker passes, between which fast mode or zoom can change.
    pub fn has_group_inner_shadow_layer(&self) -> bool {
        matches!(self.shape_type, Type::Group(Group { masked: false, .. }))
            && self.inner_shadows_visible().next().is_some()
    }

    /// Image filter for the layer that holds a plain group's children: the
    /// source graphic with the group's inner shadows over it, as in the
    /// masked-group filter, already in device space.
    pub fn group_inner_shadow_layer_filter(
        &self,
        scale: f32,
        skip_shadows: bool,
    ) -> Option<skia::ImageFilter> {
        if skip_shadows || !self.has_group_inner_shadow_layer() {
            return None;
        }

        let mut layers: Vec<Option<skia::ImageFilter>> = vec![None];
        for shadow in self.masked_group_layer_shadows(scale, ShadowStyle::Inner) {
            layers.push(shadow.get_inner_shadow_filter());
        }

        if layers.len() > 1 {
            skia::image_filters::merge(layers, None)
        } else {
            None
        }
    }

    /// Checks if this shape has visual effects that might extend its bounds beyond selrect
    /// Shapes with these effects require expensive extrect calculation for accurate visibility checks
    pub fn has_effects_that_extend_bounds(&self) -> bool {
        !self.shadows.is_empty()
            || self.blur.is_some()
            || !self.strokes.is_empty()
            || !self.transform.is_identity()
            || !math::is_close_to(self.rotation, 0.0)
            || matches!(self.shape_type, Type::Group(_) | Type::Frame(_))
            || matches!(self.shape_type, Type::Text(_))
    }

    pub fn count_visible_inner_strokes(&self) -> usize {
        self.visible_strokes()
            .filter(|s| s.kind == StrokeKind::Inner)
            .count()
    }

    /// True when the shape has at least one visible inner stroke (open paths render strokes as center).
    pub fn has_inner_stroke(&self) -> bool {
        let is_open = self.is_open();
        self.visible_strokes()
            .any(|s| s.render_kind(is_open) == StrokeKind::Inner)
    }

    /// Whether an inner stroke runs round all of its sides: what its fill and
    /// the clip of its children shrink under by a device pixel, so that no
    /// seam shows at the stroke (see `fills::render`). An inner stroke on some
    /// sides only, a border at the top, leaves the others bare: shrunk there,
    /// they would show a gap.
    pub fn has_inner_stroke_all_round(&self) -> bool {
        let is_open = self.is_open();
        self.visible_strokes().any(|s| {
            s.render_kind(is_open) == StrokeKind::Inner
                && s.widths
                    .is_none_or(|widths| widths.iter().all(|w| *w > MIN_STROKE_WIDTH))
        })
    }

    /// When true, the frame drop shadow can use the direct geometry path
    /// (`render_direct_frame_drop_shadow`) instead of filter surfaces and
    /// descendant silhouettes.
    ///
    /// Requires at least one fill; fill opacity does not matter because the fast
    /// path shadows the frame geometry as a solid mask. Image-only fills take the
    /// slow path so children over transparent image areas still cast.
    ///
    /// The fast path draws fill geometry only. On the slow path, visible strokes also
    /// contribute to the shadow silhouette, so frames with outer/center strokes can
    /// look slightly narrower here.
    pub fn uses_direct_container_drop_shadow(&self, tree: ShapesPoolRef) -> bool {
        if !self.is_filled_frame() {
            return false;
        }
        // Image fills can have alpha holes; the fast path would skip child silhouettes.
        if self.has_only_image_fills() {
            return false;
        }
        if self.blend_mode() != BlendMode::default() {
            return false;
        }
        if self.blur.is_some() || self.background_blur.is_some() {
            return false;
        }
        if self.has_frame_clip_layer_blur() {
            return false;
        }

        if self.clip_content {
            return !self.descendants_have_drop_shadows(tree)
                || self.opaque_box_hides_nested_shadows();
        }

        self.descendants_contained_for_frame_shadow(tree, self.selrect())
    }

    /// Whether the silhouettes of what a clipping board holds, which its drop
    /// shadows draw cut to its box moved by their offset and shrunk by their
    /// blur (see `NodeRenderState::get_nested_shadow_clip_bounds`), lie under
    /// the board, which covers them: an opaque fill at full opacity, no
    /// strokes, each shadow no further off than its blur. Then its own rect is
    /// all its shadows show.
    fn opaque_box_hides_nested_shadows(&self) -> bool {
        self.opacity >= 1.0
            && self.visible_strokes().next().is_none()
            && self
                .fills
                .iter()
                .any(|fill| matches!(fill, Fill::Solid(_)) && fill.opacity() >= 1.0)
            && self.drop_shadows_visible().all(|shadow| {
                shadow.offset.0.abs() <= shadow.blur && shadow.offset.1.abs() <= shadow.blur
            })
    }

    /// When true, the container's own fill shadow mask is enough and descendant
    /// silhouettes can be skipped (same geometry assumption as the direct path).
    /// Image-only fills never cover: PNG alpha can leave holes over children.
    pub fn container_fill_covers_shadow_descendants(&self, tree: ShapesPoolRef) -> bool {
        self.is_filled_frame()
            && !self.has_only_image_fills()
            && self.descendants_contained_for_frame_shadow(tree, self.selrect())
    }

    fn is_filled_frame(&self) -> bool {
        matches!(self.shape_type, Type::Frame(_)) && self.has_fills()
    }

    fn descendants_have_drop_shadows(&self, tree: ShapesPoolRef) -> bool {
        for child_id in self.children_ids_iter(false) {
            let Some(child) = tree.get(child_id) else {
                continue;
            };
            if child.hidden {
                continue;
            }
            if child.drop_shadows_visible().next().is_some() {
                return true;
            }
            if child.is_recursive() && child.descendants_have_drop_shadows(tree) {
                return true;
            }
        }
        false
    }

    fn descendants_contained_for_frame_shadow(
        &self,
        tree: ShapesPoolRef,
        bounds: math::Rect,
    ) -> bool {
        const MARGIN: f32 = 0.5;
        for child_id in self.children_ids_iter(false) {
            let Some(child) = tree.get(child_id) else {
                continue;
            };
            if child.hidden {
                continue;
            }
            if !rect_contains_with_margin(bounds, child.silhouette_rect(), MARGIN) {
                return false;
            }
            if child.is_recursive() && !child.descendants_contained_for_frame_shadow(tree, bounds) {
                return false;
            }
        }
        true
    }

    pub fn inner_shadow_paints(&self) -> Vec<skia_safe::Paint> {
        let inner_shadows: Vec<&Shadow> = self.inner_shadows_visible().collect();

        inner_shadows
            .into_iter()
            .map(|shadow| {
                let mut paint = skia_safe::Paint::default();
                let filter = shadow.get_inner_shadow_filter();
                paint.set_image_filter(filter);
                paint
            })
            .collect()
    }
}

#[inline]
fn rect_contains_with_margin(outer: math::Rect, inner: math::Rect, margin: f32) -> bool {
    inner.left >= outer.left - margin
        && inner.top >= outer.top - margin
        && inner.right <= outer.right + margin
        && inner.bottom <= outer.bottom + margin
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::state::ShapesPool;

    fn any_shape() -> Shape {
        Shape::new(Uuid::nil())
    }

    fn add_child(shape: &mut Shape, id: Uuid, index: u32) {
        shape.apply_structure(&vec![StructureEntry::new(
            StructureEntryType::AddChild,
            index,
            Uuid::nil(),
            id,
            0.0,
        )]);
    }

    #[test]
    fn add_child_index_counts_the_child_at_its_old_position() {
        let ids: Vec<Uuid> = (1..=4).map(|i| Uuid::from_u64_pair(0, i)).collect();
        let [a, b, c, d] = [ids[0], ids[1], ids[2], ids[3]];

        let cases = [
            (b, 4, vec![a, c, d, b]),
            (b, 3, vec![a, c, b, d]),
            (b, 2, vec![a, b, c, d]),
            (b, 1, vec![a, b, c, d]),
            (d, 0, vec![d, a, b, c]),
        ];

        for (id, index, expected) in cases {
            let mut shape = any_shape();
            shape.children = ids.clone();
            add_child(&mut shape, id, index);
            assert_eq!(shape.children, expected, "move {id} to {index}");
        }
    }

    #[test]
    fn add_child_inserts_a_new_child_at_the_end() {
        let ids: Vec<Uuid> = (1..=3).map(|i| Uuid::from_u64_pair(0, i)).collect();
        let new_id = Uuid::from_u64_pair(0, 9);

        let mut shape = any_shape();
        shape.children = ids.clone();
        add_child(&mut shape, new_id, 3);
        assert_eq!(shape.children, [ids, vec![new_id]].concat());
    }

    #[test]
    fn only_an_inner_stroke_all_round_shrinks_the_fill() {
        let inner = |widths: Option<[f32; 4]>| {
            let mut stroke =
                Stroke::new_inner_stroke(1.0, StrokeStyle::Solid, None, None, None, None);
            stroke.widths = widths;
            let mut shape = any_shape();
            shape.set_selrect(0.0, 0.0, 402.0, 86.0);
            shape.add_stroke(stroke);
            shape
        };

        assert!(inner(None).has_inner_stroke_all_round(), "uniform");
        assert!(
            inner(Some([1.0, 2.0, 1.0, 2.0])).has_inner_stroke_all_round(),
            "every side, unequal"
        );
        let border_top = inner(Some([1.0, 0.0, 0.0, 0.0]));
        assert!(
            border_top.has_inner_stroke(),
            "a border at the top is an inner stroke"
        );
        assert!(
            !border_top.has_inner_stroke_all_round(),
            "but leaves three sides bare"
        );
    }

    #[test]
    fn a_tiny_scale_far_from_the_origin_keeps_the_middle_of_the_box() {
        // a rect beating about its middle at y 40228: scaled by 1.0004, its
        // middle stays, though the matrix moves the origin by 16 px
        let mut shape = any_shape();
        shape.set_selrect(2397.0, 40158.0, 2537.0, 40298.0);
        let (cx, cy, s) = (2467.0_f32, 40228.0_f32, 1.0004_f32);
        let scale = Matrix::new_all(s, 0., cx * (1. - s), 0., s, cy * (1. - s), 0., 0., 1.);

        shape.apply_transform(&scale);

        let middle = shape.selrect.center();
        assert!(
            (middle.x - cx).abs() < 0.05 && (middle.y - cy).abs() < 0.05,
            "the middle stays at {cx}, {cy}, not {}, {}",
            middle.x,
            middle.y
        );
    }

    #[test]
    fn rigid_transform_keeps_the_box_and_scales_it_as_a_whole() {
        // the box first: a text lays itself out as its box is set, and the
        // test only checks the geometry
        let mut shape = any_shape();
        shape.set_selrect(10.0, 20.0, 110.0, 60.0);
        shape.set_shape_type(Type::Text(TextContent::new(
            math::Rect::from_xywh(10.0, 20.0, 100.0, 40.0),
            GrowType::AutoWidth,
        )));

        // scale Y to half around the top left corner, as a pivot of (0, 0)
        let mut transform = Matrix::scale((1.0, 0.5));
        transform.post_translate(Point::new(10.0, 20.0));
        transform.pre_translate(Point::new(-10.0, -20.0));
        let before = shape.bounds().transform(&transform);

        shape.apply_rigid_transform(&transform);

        // the box keeps its size, the scale goes into the transform
        assert!(math::is_close_to(shape.selrect.width(), 100.0));
        assert!(math::is_close_to(shape.selrect.height(), 40.0));
        assert!(math::is_close_to(shape.transform.scale_y(), 0.5));
        assert!(math::is_close_to(shape.transform.scale_x(), 1.0));
        // and the shape covers what the transform makes of it
        let after = shape.bounds();
        assert!(math::is_close_to(after.min_x(), before.min_x()));
        assert!(math::is_close_to(after.min_y(), before.min_y()));
        assert!(math::is_close_to(after.max_x(), before.max_x()));
        assert!(math::is_close_to(after.max_y(), before.max_y()));
        assert!(math::is_close_to(after.min_y(), 20.0));
        assert!(math::is_close_to(after.max_y(), 40.0));
    }

    #[test]
    fn the_vanishing_point_of_a_board_is_at_its_fractions_as_it_lies() {
        let mut board = any_shape();
        board.set_selrect(0.0, 0.0, 1200.0, 400.0);
        assert_eq!(board.vanishing_point(), Point::new(600.0, 200.0));

        board.set_perspective(None, (0.25, 0.75), false);
        assert_eq!(board.vanishing_point(), Point::new(300.0, 300.0));

        // turned a quarter around its middle, its top left corner lies at
        // the top right
        let mut quarter = any_shape();
        quarter.set_selrect(0.0, 0.0, 200.0, 100.0);
        quarter.set_transform(0.0, 1.0, -1.0, 0.0, 0.0, 0.0);
        quarter.set_perspective(Some(800.0), (0.0, 0.0), false);
        let vp = quarter.vanishing_point();
        assert!(math::is_close_to(vp.x, 150.0) && math::is_close_to(vp.y, -50.0));
    }

    /// A board seen from 800 px, a group turned 30° about Y holding a face
    /// 100 px forward and a face turned 90° on its right: a corner of a cube
    /// (the corners Chromium gives for it are in `geom_tilt_test.cljc`).
    fn cube_corner(preserve_3d: bool) -> (ShapesPool, Uuid, Uuid, Uuid) {
        let mut pool = ShapesPool::new();
        pool.initialize(4);
        let [board_id, group_id, front_id, right_id] = [(); 4].map(|_| Uuid::new_v4());
        {
            let board = pool.add_shape(board_id);
            board.set_shape_type(Type::Frame(Frame::default()));
            board.set_selrect(0.0, 0.0, 400.0, 400.0);
            board.set_perspective(Some(800.0), (0.5, 0.5), false);
            board.children = vec![group_id];
        }
        {
            let group = pool.add_shape(group_id);
            group.set_shape_type(Type::Group(Group::default()));
            group.set_selrect(100.0, 100.0, 400.0, 300.0);
            group.set_parent(board_id);
            group.set_tilt(Some(tilt::Tilt::new(0.0, 30.0)), false);
            group.set_depth(0.0, preserve_3d);
            group.children = vec![front_id, right_id];
        }
        {
            let front = pool.add_shape(front_id);
            front.set_shape_type(Type::Rect(Rect::default()));
            front.set_selrect(100.0, 100.0, 300.0, 300.0);
            front.set_parent(group_id);
            front.set_depth(100.0, false);
        }
        {
            let right = pool.add_shape(right_id);
            right.set_shape_type(Type::Rect(Rect::default()));
            right.set_selrect(200.0, 100.0, 400.0, 300.0);
            right.set_parent(group_id);
            right.set_tilt(Some(tilt::Tilt::new(0.0, 90.0)), false);
        }
        pool.mark_tilts();
        (pool, group_id, front_id, right_id)
    }

    fn projected_corners(pool: &ShapesPool, id: &Uuid) -> Vec<(f64, f64)> {
        let shape = pool.get(id).expect("shape");
        let h = pool.tilt_projection(shape).expect("leaves the plane");
        let r = shape.selrect;
        [
            (r.left, r.top),
            (r.right, r.top),
            (r.right, r.bottom),
            (r.left, r.bottom),
        ]
        .iter()
        .map(|&(x, y)| {
            let p = tilt::project_point(&h, Point::new(x, y)).expect("shows");
            (p.x as f64, p.y as f64)
        })
        .collect()
    }

    fn assert_close(expected: &[(f64, f64)], actual: &[(f64, f64)]) {
        for ((ex, ey), (ax, ay)) in expected.iter().zip(actual) {
            assert!(
                (ex - ax).abs() < 0.01 && (ey - ay).abs() < 0.01,
                "expected {expected:?}, got {actual:?}"
            );
        }
    }

    /// The corner of a cube of `cube_corner`, its group a board (as the main
    /// of a component always is) in a 3D space group, with a fill or not.
    fn cube_corner_in_a_board(filled: bool) -> (ShapesPool, Uuid, Uuid, Uuid) {
        let mut pool = ShapesPool::new();
        pool.initialize(5);
        let [board_id, scene_id, pack_id, front_id, right_id] = [(); 5].map(|_| Uuid::new_v4());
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
            scene.set_selrect(100.0, 100.0, 400.0, 300.0);
            scene.set_parent(board_id);
            scene.set_depth(0.0, true);
            scene.children = vec![pack_id];
        }
        {
            let pack = pool.add_shape(pack_id);
            pack.set_shape_type(Type::Frame(Frame::default()));
            pack.set_selrect(100.0, 100.0, 400.0, 300.0);
            pack.set_parent(scene_id);
            pack.set_clip(false);
            pack.set_tilt(Some(tilt::Tilt::new(0.0, 30.0)), false);
            pack.set_depth(0.0, true);
            if filled {
                pack.fills = vec![Fill::Solid(SolidColor(skia::Color::RED))];
            }
            pack.children = vec![front_id, right_id];
        }
        {
            let front = pool.add_shape(front_id);
            front.set_shape_type(Type::Rect(Rect::default()));
            front.set_selrect(100.0, 100.0, 300.0, 300.0);
            front.set_parent(pack_id);
            front.set_depth(100.0, false);
        }
        {
            let right = pool.add_shape(right_id);
            right.set_shape_type(Type::Rect(Rect::default()));
            right.set_selrect(200.0, 100.0, 400.0, 300.0);
            right.set_parent(pack_id);
            right.set_tilt(Some(tilt::Tilt::new(0.0, 90.0)), false);
        }
        pool.mark_tilts();
        (pool, pack_id, front_id, right_id)
    }

    #[test]
    fn a_board_in_a_3d_space_opens_into_it() {
        let (group_pool, _, group_front, group_right) = cube_corner(true);
        let (pool, pack_id, front_id, right_id) = cube_corner_in_a_board(false);
        let pack = pool.get(&pack_id).expect("pack");
        assert!(pack.is_open_board(&pool));
        assert!(
            pack.tilt_matrix(&pool).is_none(),
            "it passes its tilt to what it holds"
        );
        // seen by the camera of the space (800 px), as the group is
        assert_close(
            &projected_corners(&group_pool, &group_front),
            &projected_corners(&pool, &front_id),
        );
        assert_close(
            &projected_corners(&group_pool, &group_right),
            &projected_corners(&pool, &right_id),
        );
        // with a fill of its own to draw, it stays a camera of its own
        let (filled, pack_id, _, right_id) = cube_corner_in_a_board(true);
        assert!(!filled.get(&pack_id).expect("pack").is_open_board(&filled));
        let flat = projected_corners(&filled, &right_id);
        let open = projected_corners(&group_pool, &group_right);
        assert!(flat
            .iter()
            .zip(&open)
            .any(|((ax, ay), (bx, by))| (ax - bx).abs() > 1.0 || (ay - by).abs() > 1.0));
    }

    #[test]
    fn a_3d_space_keeps_the_depth_of_what_it_holds() {
        let (pool, group_id, front_id, right_id) = cube_corner(true);
        let group = pool.get(&group_id).expect("group");
        assert!(group.three_d_space());
        assert!(group.tilt_matrix(&pool).is_none());
        assert_close(
            &[
                (162.52640405506264, 74.68621813215825),
                (355.2565148451803, 91.65726539606239),
                (355.2565148451803, 308.34273460393763),
                (162.52640405506264, 325.3137818678418),
            ],
            &projected_corners(&pool, &front_id),
        );
        assert_close(
            &[
                (355.2565148451804, 91.65726539606241),
                (238.00013121617312, 112.24245605240561),
                (238.00013121617312, 287.7575439475945),
                (355.2565148451804, 308.3427346039377),
            ],
            &projected_corners(&pool, &right_id),
        );
        let depth = |id: &Uuid| pool.get(id).expect("face").depth(&pool);
        assert!((depth(&front_id) - 111.60254037844386).abs() < 1e-3);
        assert!((depth(&right_id) + 25.0).abs() < 1e-3);
    }

    #[test]
    fn parallel_layers_draw_by_their_planes() {
        // turned 32° the small moon, 34 px in front of the picture but off
        // its middle, is less deep by its middle: its plane tells
        let mut pool = ShapesPool::new();
        pool.initialize(4);
        let [board_id, group_id, picture_id, moon_id] = [(); 4].map(|_| Uuid::new_v4());
        {
            let board = pool.add_shape(board_id);
            board.set_shape_type(Type::Frame(Frame::default()));
            board.set_selrect(0.0, 0.0, 400.0, 400.0);
            board.set_perspective(Some(800.0), (0.5, 0.5), false);
            board.children = vec![group_id];
        }
        {
            let group = pool.add_shape(group_id);
            group.set_shape_type(Type::Group(Group::default()));
            group.set_selrect(100.0, 100.0, 300.0, 300.0);
            group.set_parent(board_id);
            group.set_tilt(Some(tilt::Tilt::new(0.0, 32.0)), false);
            group.set_depth(0.0, true);
            group.children = vec![moon_id, picture_id];
        }
        for (id, rect, z) in [
            (picture_id, (106.0, 140.0, 294.0, 260.0), 36.0),
            (moon_id, (238.0, 183.0, 272.0, 217.0), 70.0),
        ] {
            let shape = pool.add_shape(id);
            shape.set_shape_type(Type::Rect(Rect::default()));
            shape.set_selrect(rect.0, rect.1, rect.2, rect.3);
            shape.set_parent(group_id);
            shape.set_depth(z, false);
        }
        pool.mark_tilts();
        let get = |id: &Uuid| pool.get(id).expect("shape");
        assert!(get(&moon_id).depth(&pool) < get(&picture_id).depth(&pool));
        let (picture, eye) = get(&picture_id).space_face(&pool);
        let (moon, _) = get(&moon_id).space_face(&pool);
        assert_eq!(tilt::in_front(&picture, &moon, eye), Some(true));
        assert_eq!(tilt::in_front(&moon, &picture, eye), Some(false));
    }

    #[test]
    fn a_moving_space_drops_the_extrects_of_all_it_holds_once() {
        // board > space group > flat group > rect, and a rect beside the space
        let mut pool = ShapesPool::new();
        pool.initialize(5);
        let ids = [(); 5].map(|_| Uuid::new_v4());
        let [board_id, space_id, group_id, inner_id, beside_id] = ids;
        {
            let board = pool.add_shape(board_id);
            board.set_shape_type(Type::Frame(Frame::default()));
            board.set_selrect(0.0, 0.0, 400.0, 400.0);
            board.children = vec![space_id, beside_id];
        }
        for (id, parent, children) in [
            (space_id, board_id, vec![group_id]),
            (group_id, space_id, vec![inner_id]),
        ] {
            let group = pool.add_shape(id);
            group.set_shape_type(Type::Group(Group::default()));
            group.set_selrect(100.0, 100.0, 200.0, 200.0);
            group.set_parent(parent);
            group.children = children;
        }
        for (id, parent) in [(inner_id, group_id), (beside_id, board_id)] {
            let rect = pool.add_shape(id);
            rect.set_shape_type(Type::Rect(Rect::default()));
            rect.set_selrect(100.0, 100.0, 200.0, 200.0);
            rect.set_parent(parent);
        }
        pool.get_mut(&space_id)
            .expect("space")
            .set_depth(10.0, true);
        pool.mark_tilts();
        for id in &ids {
            let shape = pool.get(id).expect("shape");
            let _ = shape.extrect(&pool, 1.0);
        }
        let cached = |pool: &ShapesPool, id: &Uuid| {
            pool.get(id)
                .expect("shape")
                .extrect_cache
                .borrow()
                .is_some()
        };
        assert!(ids.iter().all(|id| cached(&pool, id)), "all cached");
        pool.invalidate_seen_descendants(&space_id, false);
        for id in [group_id, inner_id] {
            assert!(!cached(&pool, &id), "a layer of the space");
        }
        assert!(
            cached(&pool, &beside_id),
            "a layer beside the space keeps its extrect"
        );
    }

    #[test]
    fn a_moving_space_keeps_the_extrects_of_what_its_planes_hold() {
        // board > space > (face > text-like rect, inner space > rect), and a
        // rect beside the space: the shelf of an aisle and the faces of a pack
        let mut pool = ShapesPool::new();
        pool.initialize(7);
        let ids = [(); 7].map(|_| Uuid::new_v4());
        let [board_id, space_id, face_id, on_face_id, inner_space_id, in_inner_id, beside_id] = ids;
        {
            let board = pool.add_shape(board_id);
            board.set_shape_type(Type::Frame(Frame::default()));
            board.set_selrect(0.0, 0.0, 400.0, 400.0);
            board.children = vec![space_id, beside_id];
        }
        for (id, parent, children) in [
            (space_id, board_id, vec![face_id, inner_space_id]),
            (face_id, space_id, vec![on_face_id]),
            (inner_space_id, space_id, vec![in_inner_id]),
        ] {
            let group = pool.add_shape(id);
            group.set_shape_type(Type::Group(Group::default()));
            group.set_selrect(100.0, 100.0, 200.0, 200.0);
            group.set_parent(parent);
            group.children = children;
        }
        for (id, parent) in [
            (on_face_id, face_id),
            (in_inner_id, inner_space_id),
            (beside_id, board_id),
        ] {
            let rect = pool.add_shape(id);
            rect.set_shape_type(Type::Rect(Rect::default()));
            rect.set_selrect(120.0, 120.0, 180.0, 180.0);
            rect.set_parent(parent);
        }
        for id in [space_id, inner_space_id] {
            pool.get_mut(&id).expect("space").set_depth(10.0, true);
        }
        pool.get_mut(&face_id)
            .expect("face")
            .set_tilt(Some(tilt::Tilt::new(0.0, 30.0)), false);
        pool.mark_tilts();
        for id in &ids {
            let _ = pool.get(id).expect("shape").extrect(&pool, 1.0);
        }
        let cached =
            |pool: &ShapesPool, id: &Uuid| *pool.get(id).expect("shape").extrect_cache.borrow();
        let on_face = cached(&pool, &on_face_id).expect("cached");

        // the space comes nearer
        pool.get_mut(&space_id)
            .expect("space")
            .set_depth(200.0, true);
        pool.invalidate_chain_descendants(&space_id, false);
        for id in [face_id, inner_space_id, in_inner_id] {
            assert!(
                cached(&pool, &id).is_none(),
                "its homography takes the depth of the space"
            );
        }
        assert_eq!(
            cached(&pool, &on_face_id),
            Some(on_face),
            "what a face holds lies flat in its plane"
        );
        assert!(
            cached(&pool, &beside_id).is_some(),
            "a layer beside the space"
        );
        // and the extrect it keeps is the one worked out again
        pool.get_mut(&on_face_id)
            .expect("rect")
            .invalidate_extrect();
        let again = pool.get(&on_face_id).expect("rect").extrect(&pool, 1.0);
        assert_eq!(again, on_face);
    }

    #[test]
    fn a_moving_camera_keeps_the_extrects_of_what_flat_groups_hold() {
        let camera = tilt::Camera {
            z: -500.0,
            pan: 20.0,
            ..tilt::Camera::default()
        };
        let (mut pool, ids) = a_board_with_a_camera(camera);
        let [board_id, rect_id, group_id, inner_id] = ids;
        for id in &ids {
            let _ = pool.get(id).expect("shape").extrect(&pool, 1.0);
        }
        let cached = |pool: &ShapesPool, id: &Uuid| {
            pool.get(id)
                .expect("shape")
                .extrect_cache
                .borrow()
                .is_some()
        };
        pool.invalidate_chain_descendants(&board_id, true);
        assert!(!cached(&pool, &rect_id), "the rect in the board");
        assert!(!cached(&pool, &group_id), "the flat group");
        assert!(
            cached(&pool, &inner_id),
            "what a flat group holds shows in its plane"
        );
    }

    /// A board 0,0 of 400×400 with a camera, holding a rect and a flat group
    /// with a rect: `[pool, board, rect, group, inner]`.
    fn a_board_with_a_camera(camera: tilt::Camera) -> (ShapesPool, [Uuid; 4]) {
        let mut pool = ShapesPool::new();
        pool.initialize(4);
        let ids = [(); 4].map(|_| Uuid::new_v4());
        let [board_id, rect_id, group_id, inner_id] = ids;
        {
            let board = pool.add_shape(board_id);
            board.set_shape_type(Type::Frame(Frame::default()));
            board.set_selrect(0.0, 0.0, 400.0, 400.0);
            board.set_camera(camera);
            board.children = vec![rect_id, group_id];
        }
        {
            let group = pool.add_shape(group_id);
            group.set_shape_type(Type::Group(Group::default()));
            group.set_selrect(250.0, 250.0, 350.0, 350.0);
            group.set_parent(board_id);
            group.children = vec![inner_id];
        }
        for (id, parent, rect) in [
            (rect_id, board_id, (100.0, 100.0, 200.0, 200.0)),
            (inner_id, group_id, (250.0, 250.0, 350.0, 350.0)),
        ] {
            let shape = pool.add_shape(id);
            shape.set_shape_type(Type::Rect(Rect::default()));
            shape.set_selrect(rect.0, rect.1, rect.2, rect.3);
            shape.set_parent(parent);
        }
        pool.mark_tilts();
        (pool, ids)
    }

    #[test]
    fn a_moving_camera_sees_the_layers_in_the_plane() {
        let (pool, [_, rect_id, _, _]) = a_board_with_a_camera(tilt::Camera::default());
        let get = |id: &Uuid| pool.get(id).expect("shape");
        assert!(get(&rect_id).tilt_matrix(&pool).is_none(), "at rest");

        let camera = tilt::Camera {
            z: -500.0,
            pan: 20.0,
            ..tilt::Camera::default()
        };
        let (pool, [_, rect_id, group_id, inner_id]) = a_board_with_a_camera(camera);
        let get = |id: &Uuid| pool.get(id).expect("shape");
        assert!(
            get(&rect_id).tilt_matrix(&pool).is_some(),
            "the rect in the board"
        );
        assert!(
            get(&group_id).tilt_matrix(&pool).is_some(),
            "the flat group"
        );
        assert!(
            get(&inner_id).tilt_matrix(&pool).is_none(),
            "what a flat group holds shows in its plane"
        );
        // and through the group's: 500 px nearer, the board's middle stays, the rect grows
        let h = pool.tilt_projection(get(&inner_id)).expect("seen");
        let still = pool.tilt_projection(get(&group_id)).expect("seen");
        let p = Point::new(300.0, 300.0);
        assert_eq!(tilt::project_point(&h, p), tilt::project_point(&still, p));
        assert!(get(&rect_id).depth(&pool) > 0.0, "the camera came nearer");
    }

    #[test]
    fn an_orthographic_board_sees_without_perspective() {
        let mut pool = ShapesPool::new();
        pool.initialize(2);
        let [board_id, rect_id] = [(); 2].map(|_| Uuid::new_v4());
        {
            let board = pool.add_shape(board_id);
            board.set_shape_type(Type::Frame(Frame::default()));
            board.set_selrect(0.0, 0.0, 400.0, 400.0);
            board.set_perspective(None, (0.5, 0.5), true);
            board.children = vec![rect_id];
        }
        {
            let rect = pool.add_shape(rect_id);
            rect.set_shape_type(Type::Rect(Rect::default()));
            rect.set_selrect(100.0, 150.0, 300.0, 250.0);
            rect.set_parent(board_id);
            rect.set_tilt(Some(tilt::Tilt::new(0.0, 60.0)), false);
        }
        pool.mark_tilts();
        // a turn about Y narrows it, its edges stay as long
        let corners = projected_corners(&pool, &rect_id);
        let expected = [
            (150.0, 150.0),
            (250.0, 150.0),
            (250.0, 250.0),
            (150.0, 250.0),
        ];
        for ((ex, ey), (ax, ay)) in expected.iter().zip(&corners) {
            assert!(
                (ex - ax).abs() < 0.01 && (ey - ay).abs() < 0.01,
                "{corners:?}"
            );
        }
    }

    /// How a face looking at the viewer is lit from 30° above the plane, a
    /// fifth of the light all round (as in `geom_tilt_test.cljc`).
    const FLAT_LIT: f64 = 0.2 + 0.8 * 0.5;

    fn lit_from_the_right() -> tilt::Scene {
        tilt::Scene {
            light: Some(tilt::Light {
                angle: 90.0,
                height: 30.0,
                ambient: 0.2,
            }),
            ..tilt::Scene::default()
        }
    }

    /// A board of `scene` holding a rect at 100,150 of 200×100 tilted by
    /// `rotate_y` and `z` px towards the viewer: how the scene shows it.
    fn scene_of_a_rect(scene: tilt::Scene, rotate_y: f32, z: f32) -> Option<tilt::SceneEffects> {
        let mut pool = ShapesPool::new();
        pool.initialize(2);
        let [board_id, rect_id] = [(); 2].map(|_| Uuid::new_v4());
        {
            let board = pool.add_shape(board_id);
            board.set_shape_type(Type::Frame(Frame::default()));
            board.set_selrect(0.0, 0.0, 400.0, 400.0);
            board.set_scene(scene);
            board.children = vec![rect_id];
        }
        {
            let rect = pool.add_shape(rect_id);
            rect.set_shape_type(Type::Rect(Rect::default()));
            rect.set_selrect(100.0, 150.0, 300.0, 250.0);
            rect.set_parent(board_id);
            rect.set_tilt(Some(tilt::Tilt::new(0.0, rotate_y)), false);
            rect.set_depth(z, false);
        }
        pool.mark_tilts();
        pool.get(&rect_id).expect("rect").scene_effects(&pool)
    }

    #[test]
    fn a_light_shades_the_layers_in_3d() {
        let lit = |rotate_y, z| scene_of_a_rect(lit_from_the_right(), rotate_y, z);
        assert_eq!(lit(0.0, 0.0), None, "a layer in the plane");
        assert_eq!(
            lit(0.0, -50.0),
            None,
            "off the plane, looking at the viewer"
        );
        let towards = lit(30.0, 0.0).expect("shaded").shade as f64;
        let expected =
            (0.2 + 0.8 * (0.5 * 0.8660254037844386 + 0.8660254037844386 * 0.5)) / FLAT_LIT;
        assert!((towards - expected).abs() < 1e-5, "{towards}");
        let away = lit(-60.0, 0.0).expect("shaded").shade as f64;
        assert!((away - 0.2 / FLAT_LIT).abs() < 1e-5, "{away}");
        assert_eq!(lit(180.0, 0.0), None, "its back looks at the viewer");
        assert_eq!(
            scene_of_a_rect(tilt::Scene::default(), 30.0, 0.0),
            None,
            "a board with no light"
        );
    }

    #[test]
    fn a_3d_space_group_lights_what_it_holds() {
        let (mut pool, group_id, front_id, right_id) = cube_corner(true);
        let board_id = pool
            .get(&group_id)
            .and_then(|g| g.parent_id)
            .expect("board");
        pool.get_mut(&board_id)
            .expect("board")
            .set_scene(lit_from_the_right());
        assert_eq!(
            pool.get(&group_id).expect("group").scene_effects(&pool),
            None
        );
        let front = pool
            .get(&front_id)
            .expect("front")
            .scene_effects(&pool)
            .expect("lit");
        let expected = (0.2 + 0.8 * 0.8660254037844386) / FLAT_LIT;
        assert!((front.shade as f64 - expected).abs() < 1e-5, "{front:?}");
        let right = pool
            .get(&right_id)
            .expect("right")
            .scene_effects(&pool)
            .expect("lit");
        assert!(
            (right.shade as f64 - 0.2 / FLAT_LIT).abs() < 1e-5,
            "{right:?}"
        );
    }

    #[test]
    fn depth_cues_fade_and_blur_the_layers_in_3d() {
        let cues = |fade, blur, focus| tilt::Scene {
            light: None,
            fade,
            blur,
            focus,
        };
        let half = scene_of_a_rect(cues(0.5, 0.0, 0.0), 0.0, -1000.0).expect("faded");
        assert!((half.fade - 0.5).abs() < 1e-6 && half.shade == 1.0 && half.blur == 0.0);
        assert_eq!(
            scene_of_a_rect(cues(0.5, 0.0, 0.0), 0.0, 200.0),
            None,
            "in front"
        );
        let behind_focus = scene_of_a_rect(cues(0.5, 0.0, 150.0), 0.0, -850.0).expect("faded");
        assert!((behind_focus.fade - 0.5).abs() < 1e-6, "behind its focus");
        let blurred = scene_of_a_rect(cues(0.0, 2.0, 0.0), 0.0, -250.0).expect("blurred");
        assert!((blurred.blur - 5.0).abs() < 1e-5 && blurred.fade == 1.0);
        let off_focus = scene_of_a_rect(cues(0.0, 2.0, -50.0), 0.0, 150.0).expect("blurred");
        assert!((off_focus.blur - 4.0).abs() < 1e-5);
        assert_eq!(
            scene_of_a_rect(cues(0.0, 2.0, -250.0), 0.0, -250.0),
            None,
            "at its focus"
        );
        let far = scene_of_a_rect(cues(0.0, 100.0, 0.0), 0.0, -5000.0).expect("blurred");
        assert_eq!(far.blur as f64, tilt::MAX_DEPTH_BLUR, "up to a limit");
    }

    #[test]
    fn scene_effects_fade_blur_and_shade_the_layer() {
        let mut shape = any_shape();
        shape.set_opacity(0.8);
        shape.set_blur(Some(Blur::new(BlurType::LayerBlur, false, 3.0)));
        let shown = shape.with_scene_effects(&tilt::SceneEffects {
            shade: 1.5,
            fade: 0.5,
            blur: 4.0,
        });
        assert!((shown.opacity() - 0.4).abs() < 1e-6);
        assert_eq!(shown.blur.map(|b| b.value), Some(5.0), "the variances add");
        assert_eq!(shown.scene_shade, Some(1.5));
        assert!(shown.needs_layer());
    }

    #[test]
    fn a_group_that_is_no_3d_space_flattens_what_it_holds() {
        let (pool, group_id, front_id, _) = cube_corner(false);
        assert!(!pool.get(&group_id).expect("group").three_d_space());
        let flat = projected_corners(&pool, &front_id);
        assert!((flat[0].0 - 162.52640405506264).abs() > 1.0);
    }

    #[test]
    fn rigid_transform_of_a_move_only_moves() {
        let mut shape = any_shape();
        shape.set_selrect(0.0, 0.0, 10.0, 10.0);
        shape.apply_rigid_transform(&Matrix::translate((5.0, 7.0)));
        assert!(math::is_close_to(shape.selrect.left, 5.0));
        assert!(math::is_close_to(shape.selrect.top, 7.0));
        assert!(shape.transform.is_identity());
    }

    #[test]
    fn add_fill_pushes_a_new_fill() {
        let mut shape = any_shape();
        assert_eq!(shape.fills.len(), 0);

        shape.add_fill(Fill::Solid(SolidColor(Color::TRANSPARENT)));
        assert_eq!(
            shape.fills.first(),
            Some(&Fill::Solid(SolidColor(Color::TRANSPARENT)))
        )
    }

    #[test]
    fn layer_blur_and_background_blur_can_coexist() {
        let mut shape = any_shape();

        let layer_blur = Blur::new(BlurType::LayerBlur, false, 4.0);
        let background_blur = Blur::new(BlurType::BackgroundBlur, false, 8.0);

        shape.set_blur(Some(layer_blur));
        shape.set_background_blur(Some(background_blur));

        assert_eq!(shape.blur, Some(layer_blur));
        assert_eq!(shape.background_blur, Some(background_blur));
        assert_eq!(shape.visible_background_blur(), Some(background_blur));

        // Clearing one type must not affect the other.
        shape.set_blur(None);
        assert_eq!(shape.blur, None);
        assert_eq!(shape.background_blur, Some(background_blur));

        shape.set_blur(Some(layer_blur));
        shape.set_background_blur(None);
        assert_eq!(shape.blur, Some(layer_blur));
        assert_eq!(shape.background_blur, None);
    }

    #[test]
    fn hidden_background_blur_is_not_visible() {
        let mut shape = any_shape();
        shape.set_background_blur(Some(Blur::new(BlurType::BackgroundBlur, true, 8.0)));
        assert_eq!(shape.visible_background_blur(), None);
    }

    /// Cases mirrored from Penpot MCP board `layer-blur-cases` (file "blur"):
    /// leaf-visible-blur, leaf-hidden-blur, leaf-zero-blur, leaf-background-blur,
    /// group-with-blur.
    #[test]
    fn visible_layer_blur_requires_non_hidden_positive_layer_blur() {
        let mut shape = any_shape();

        // leaf-visible-blur / group-with-blur
        let visible = Blur::new(BlurType::LayerBlur, false, 10.0);
        shape.set_blur(Some(visible));
        assert_eq!(shape.visible_layer_blur(), Some(visible));

        let group_blur = Blur::new(BlurType::LayerBlur, false, 6.0);
        shape.set_blur(Some(group_blur));
        assert_eq!(shape.visible_layer_blur(), Some(group_blur));

        // leaf-hidden-blur
        shape.set_blur(Some(Blur::new(BlurType::LayerBlur, true, 10.0)));
        assert_eq!(shape.visible_layer_blur(), None);

        // leaf-zero-blur
        shape.set_blur(Some(Blur::new(BlurType::LayerBlur, false, 0.0)));
        assert_eq!(shape.visible_layer_blur(), None);

        // no blur
        shape.set_blur(None);
        assert_eq!(shape.visible_layer_blur(), None);
    }

    #[test]
    fn visible_layer_blur_ignores_background_blur() {
        let mut shape = any_shape();
        // leaf-background-blur: Plugin API uses `backgroundBlur`, not `blur`.
        shape.set_background_blur(Some(Blur::new(BlurType::BackgroundBlur, false, 8.0)));
        assert_eq!(shape.visible_layer_blur(), None);
        assert_eq!(
            shape.visible_background_blur(),
            Some(Blur::new(BlurType::BackgroundBlur, false, 8.0))
        );

        let layer = Blur::new(BlurType::LayerBlur, false, 4.0);
        shape.set_blur(Some(layer));
        assert_eq!(shape.visible_layer_blur(), Some(layer));
    }

    #[test]
    fn test_set_corners() {
        let mut shape = any_shape();
        shape.set_corners((10.0, 20.0, 30.0, 40.0));
        if let Type::Rect(Rect { corners, .. }) = shape.shape_type {
            assert_eq!(
                corners,
                Some([
                    Point { x: 10.0, y: 10.0 },
                    Point { x: 20.0, y: 20.0 },
                    Point { x: 30.0, y: 30.0 },
                    Point { x: 40.0, y: 40.0 }
                ])
            );
        } else {
            unreachable!();
        }

        shape.set_corners((0.0, 0.0, 0.0, 0.0));
        if let Type::Rect(Rect { corners, .. }) = shape.shape_type {
            assert_eq!(corners, None);
        } else {
            unreachable!();
        }
    }

    #[test]
    fn test_set_masked() {
        let mut shape = any_shape();
        shape.set_shape_type(Type::Group(Group {
            masked: false,
            ..Default::default()
        }));
        shape.set_masked(Some(MaskMode::Alpha));

        if let Type::Group(Group { masked, .. }) = shape.shape_type {
            assert!(masked);
        } else {
            unreachable!()
        }
    }

    #[test]
    fn children_reach_covers_a_visible_layer_blur_or_group_drop_shadow() {
        let shape_of = |shape_type| {
            let mut shape = any_shape();
            shape.set_shape_type(shape_type);
            shape
        };
        let group = |masked| {
            shape_of(Type::Group(Group {
                masked,
                ..Default::default()
            }))
        };
        let frame = |clip| {
            let mut shape = shape_of(Type::Frame(Frame::default()));
            shape.clip_content = clip;
            shape
        };
        let rect = || shape_of(Type::Rect(Rect::default()));
        let blur = |hidden| Some(Blur::new(BlurType::LayerBlur, hidden, 10.0));
        // (shape, layer blur, drop shadow, reaches)
        let cases = [
            (group(false), None, false, false),
            (group(false), blur(false), false, true),
            (frame(false), blur(false), false, true),
            (frame(true), blur(false), false, true),
            (group(false), blur(true), false, false),
            (group(false), None, true, true),
            // A board's shadow is cast by the board, not repeated by children.
            (frame(false), None, true, false),
            // A masked group applies both through its layer filter.
            (group(true), blur(false), true, true),
            // Only containers have descendants to carry.
            (rect(), blur(false), true, false),
        ];
        for (i, (mut shape, blur, has_shadow, reaches)) in cases.into_iter().enumerate() {
            shape.set_blur(blur);
            if has_shadow {
                shape.add_shadow(drop_shadow(4.0, 0.0, (30.0, 0.0)));
            }
            assert_eq!(shape.children_reach() > 0.0, reaches, "case {i}");
        }

        // A shadow reaches past its offset.
        let mut shadowed = group(false);
        shadowed.add_shadow(drop_shadow(4.0, 0.0, (30.0, 0.0)));
        assert!(shadowed.children_reach() > 30.0);
    }

    fn masked_group_with(shadows: Vec<Shadow>, blur: Option<Blur>) -> Shape {
        let mut shape = any_shape();
        shape.set_shape_type(Type::Group(Group {
            masked: true,
            ..Default::default()
        }));
        shape.set_selrect(0.0, 0.0, 100.0, 100.0);
        for shadow in shadows {
            shape.add_shadow(shadow);
        }
        shape.set_blur(blur);
        shape
    }

    fn drop_shadow(blur: f32, spread: f32, offset: (f32, f32)) -> Shadow {
        Shadow::new(
            skia::Color::BLACK,
            blur,
            spread,
            offset,
            ShadowStyle::Drop,
            false,
        )
    }

    fn inner_shadow(blur: f32, offset: (f32, f32)) -> Shadow {
        Shadow::new(
            skia::Color::BLACK,
            blur,
            0.0,
            offset,
            ShadowStyle::Inner,
            false,
        )
    }

    fn hidden_drop_shadow(blur: f32, offset: (f32, f32)) -> Shadow {
        Shadow::new(
            skia::Color::BLACK,
            blur,
            0.0,
            offset,
            ShadowStyle::Drop,
            true,
        )
    }

    fn unit_rect() -> math::Rect {
        math::Rect::from_ltrb(0.0, 0.0, 100.0, 100.0)
    }

    #[test]
    fn masked_group_inner_shadow_filter_needs_an_inner_shadow() {
        let drop_only = masked_group_with(vec![drop_shadow(4.0, 0.0, (10.0, 10.0))], None);
        assert!(drop_only.masked_group_inner_shadow_filter().is_none());

        let inner = masked_group_with(vec![inner_shadow(4.0, (10.0, 10.0))], None);
        assert!(inner.masked_group_inner_shadow_filter().is_some());

        let mut unmasked = inner.clone();
        unmasked.set_masked(None);
        assert!(unmasked.masked_group_inner_shadow_filter().is_none());
    }

    #[test]
    fn masked_group_inner_shadow_filter_keeps_imperceptible_shadows() {
        // Too small for the workspace filter at 1x, but export draws it.
        let shape = masked_group_with(vec![inner_shadow(1.0, (0.0, 0.0))], None);

        assert!(shape.masked_group_layer_filter(1.0, false, false).is_none());
        assert!(shape.masked_group_inner_shadow_filter().is_some());
    }

    #[test]
    fn masked_group_layer_filter_is_none_without_effects() {
        let shape = masked_group_with(vec![], None);
        assert!(shape.masked_group_layer_filter(1.0, false, false).is_none());
    }

    #[test]
    fn masked_group_layer_filter_ignores_unmasked_groups() {
        let mut shape = masked_group_with(vec![drop_shadow(4.0, 0.0, (10.0, 0.0))], None);
        shape.set_shape_type(Type::Group(Group {
            masked: false,
            ..Default::default()
        }));

        assert!(shape.masked_group_layer_filter(1.0, false, false).is_none());
    }

    #[test]
    fn masked_group_layer_filter_ignores_hidden_shadows() {
        let shape = masked_group_with(vec![hidden_drop_shadow(4.0, (10.0, 0.0))], None);
        assert!(shape.masked_group_layer_filter(1.0, false, false).is_none());
    }

    #[test]
    fn masked_group_layer_filter_extends_bounds_towards_the_drop_shadow() {
        let shape = masked_group_with(vec![drop_shadow(4.0, 0.0, (20.0, 10.0))], None);

        let filter = shape
            .masked_group_layer_filter(1.0, false, false)
            .expect("drop shadow should produce a filter");
        let bounds = filter.compute_fast_bounds(unit_rect());

        assert!(bounds.right > unit_rect().right + 20.0);
        assert!(bounds.bottom > unit_rect().bottom + 10.0);
        // The source graphic is kept, so the rect never shrinks.
        assert!(bounds.left <= unit_rect().left);
        assert!(bounds.top <= unit_rect().top);
    }

    #[test]
    fn masked_group_layer_filter_includes_inner_shadows() {
        let shape = masked_group_with(vec![inner_shadow(4.0, (20.0, 10.0))], None);

        assert!(shape.masked_group_layer_filter(1.0, false, false).is_some());

        // Inner shadows are shadows too: `skip_shadows` drops them.
        assert!(shape.masked_group_layer_filter(1.0, true, false).is_none());
    }

    #[test]
    fn masked_group_layer_filter_scales_shadows_to_device_space() {
        // No blur, so the reach is the offset alone and doubling the scale
        // must double it exactly.
        let shape = masked_group_with(vec![drop_shadow(0.0, 0.0, (20.0, 0.0))], None);

        let at_1x = shape
            .masked_group_layer_filter(1.0, false, false)
            .expect("filter at 1x")
            .compute_fast_bounds(unit_rect());
        let at_2x = shape
            .masked_group_layer_filter(2.0, false, false)
            .expect("filter at 2x")
            .compute_fast_bounds(unit_rect());

        let reach_1x = at_1x.right - unit_rect().right;
        let reach_2x = at_2x.right - unit_rect().right;

        assert!((reach_1x - 20.0).abs() < 0.001);
        assert!((reach_2x - 40.0).abs() < 0.001);
    }

    #[test]
    fn masked_group_layer_filter_honours_skip_flags() {
        let shape = masked_group_with(
            vec![drop_shadow(4.0, 0.0, (20.0, 0.0))],
            Some(Blur::new(BlurType::LayerBlur, false, 8.0)),
        );

        let without_shadows = shape
            .masked_group_layer_filter(1.0, true, false)
            .expect("blur still produces a filter");
        let bounds = without_shadows.compute_fast_bounds(unit_rect());
        // Blur grows the rect symmetrically; the shadow offset would not.
        assert!(
            (bounds.right - unit_rect().right - (bounds.left - unit_rect().left).abs()).abs()
                < 0.001
        );

        assert!(shape.masked_group_layer_filter(1.0, false, true).is_some());
        assert!(shape.masked_group_layer_filter(1.0, true, true).is_none());
    }

    #[test]
    fn masked_group_layer_filter_preserves_blur_only_behaviour() {
        let shape = masked_group_with(vec![], Some(Blur::new(BlurType::LayerBlur, false, 8.0)));

        let filter = shape
            .masked_group_layer_filter(1.0, false, false)
            .expect("layer blur should produce a filter");
        let bounds = filter.compute_fast_bounds(unit_rect());

        let sigma = radius_to_sigma(8.0);
        let expected = skia::image_filters::blur((sigma, sigma), None, None, None)
            .expect("reference blur")
            .compute_fast_bounds(unit_rect());

        assert!((bounds.left - expected.left).abs() < 0.001);
        assert!((bounds.right - expected.right).abs() < 0.001);
    }

    #[test]
    fn masked_group_layer_filter_drops_imperceptible_shadows() {
        // A container shadow needs a 4 device px footprint to be worth drawing.
        let shape = masked_group_with(vec![drop_shadow(8.0, 0.0, (0.0, 0.0))], None);

        assert!(shape.masked_group_layer_filter(1.0, false, false).is_some());
        assert!(shape.masked_group_layer_filter(0.1, false, false).is_none());
    }

    #[test]
    fn a_plain_group_layers_its_inner_shadows() {
        let mut shape = masked_group_with(vec![inner_shadow(4.0, (8.0, 8.0))], None);
        shape.set_shape_type(Type::Group(Group {
            masked: false,
            ..Default::default()
        }));

        assert!(shape.has_group_inner_shadow_layer());
        assert!(shape.group_inner_shadow_layer_filter(1.0, false).is_some());
        // Fast mode drops the filter, but the layer stays for the exit pass.
        assert!(shape.group_inner_shadow_layer_filter(1.0, true).is_none());
        assert!(shape.has_group_inner_shadow_layer());

        // An inner shadow stays inside the content: the source graphic
        // bounds the result.
        let bounds = shape
            .group_inner_shadow_layer_filter(1.0, false)
            .expect("inner shadow filter")
            .compute_fast_bounds(unit_rect());
        assert!(bounds.left <= unit_rect().left);
        assert!(bounds.right >= unit_rect().right);
    }

    #[test]
    fn only_a_plain_group_with_a_visible_inner_shadow_gets_the_layer() {
        let mut drops = masked_group_with(vec![drop_shadow(4.0, 0.0, (8.0, 8.0))], None);
        drops.set_shape_type(Type::Group(Group {
            masked: false,
            ..Default::default()
        }));
        assert!(!drops.has_group_inner_shadow_layer());

        let mut hidden = masked_group_with(
            vec![Shadow::new(
                skia::Color::BLACK,
                4.0,
                0.0,
                (8.0, 8.0),
                ShadowStyle::Inner,
                true,
            )],
            None,
        );
        hidden.set_shape_type(Type::Group(Group {
            masked: false,
            ..Default::default()
        }));
        assert!(!hidden.has_group_inner_shadow_layer());

        // A masked group carries its inner shadows in its own layer filter.
        let masked = masked_group_with(vec![inner_shadow(4.0, (8.0, 8.0))], None);
        assert!(!masked.has_group_inner_shadow_layer());
        assert!(masked.group_inner_shadow_layer_filter(1.0, false).is_none());

        let mut rect = masked_group_with(vec![inner_shadow(4.0, (8.0, 8.0))], None);
        rect.set_shape_type(Type::Rect(Rect::default()));
        assert!(!rect.has_group_inner_shadow_layer());
    }

    #[test]
    fn masked_group_splits_its_mask_from_its_content() {
        // The masked-group shadow silhouette relies on this split: the mask is
        // the first child, and iterating the children yields only the content.
        let mut group = any_shape();
        group.set_shape_type(Type::Group(Group {
            masked: true,
            ..Default::default()
        }));

        let mask_id = Uuid::new_v4();
        let content_a = Uuid::new_v4();
        let content_b = Uuid::new_v4();
        group.children = vec![mask_id, content_a, content_b];

        assert_eq!(group.mask_id(), Some(mask_id));

        let content: Vec<Uuid> = group.children_ids_iter(false).copied().collect();
        assert_eq!(content.len(), 2);
        assert!(content.contains(&content_a));
        assert!(content.contains(&content_b));
        assert!(!content.contains(&mask_id));
    }

    #[test]
    fn masked_group_extrect_grows_with_a_drop_shadow() {
        let mut pool = ShapesPool::new();
        pool.initialize(3);

        let group_id = Uuid::new_v4();
        let mask_id = Uuid::new_v4();
        let content_id = Uuid::new_v4();

        {
            let group = pool.add_shape(group_id);
            group.set_shape_type(Type::Group(Group {
                masked: true,
                ..Default::default()
            }));
            group.set_selrect(0.0, 0.0, 50.0, 50.0);
            group.children = vec![mask_id, content_id];
            group.add_shadow(drop_shadow(4.0, 0.0, (20.0, 20.0)));
        }

        {
            let mask = pool.add_shape(mask_id);
            mask.set_shape_type(Type::Rect(Rect::default()));
            mask.set_selrect(0.0, 0.0, 50.0, 50.0);
            mask.set_parent(group_id);
        }

        {
            let content = pool.add_shape(content_id);
            content.set_shape_type(Type::Rect(Rect::default()));
            content.set_selrect(0.0, 0.0, 50.0, 50.0);
            content.set_parent(group_id);
        }

        let group = pool.get(&group_id).expect("group should exist");
        let extrect = group.calculate_extrect(&pool, 1.0);

        assert!(extrect.right > 50.0 + 20.0);
        assert!(extrect.bottom > 50.0 + 20.0);
    }

    /// Inner shadows are drawn inside the shape; they must not inflate export
    /// size (WebGL PNG surface uses `extrect`). Regression for #12386.
    #[test]
    fn leaf_extrect_ignores_inner_shadow_offset() {
        let mut pool = ShapesPool::new();
        pool.initialize(1);

        let shape_id = Uuid::new_v4();
        {
            let shape = pool.add_shape(shape_id);
            shape.set_shape_type(Type::Rect(Rect::default()));
            shape.set_selrect(0.0, 0.0, 200.0, 200.0);
            shape.add_shadow(inner_shadow(0.0, (0.0, 1.0)));
        }

        let shape = pool.get(&shape_id).expect("shape should exist");
        let baseline = {
            let mut no_shadow = shape.clone();
            no_shadow.clear_shadows();
            no_shadow.calculate_extrect(&pool, 1.0)
        };
        let extrect = shape.calculate_extrect(&pool, 1.0);

        assert_eq!(extrect.height(), baseline.height());
        assert_eq!(extrect.width(), baseline.width());
        assert_eq!(extrect.height(), 200.0);
        assert_eq!(extrect.width(), 200.0);
    }

    #[test]
    fn test_apply_transform() {
        let mut shape = Shape::new(Uuid::new_v4());
        shape.set_shape_type(Type::Rect(Rect::default()));
        shape.set_selrect(0.0, 10.0, 10.0, 0.0);
        shape.apply_transform(&Matrix::scale((2.0, 2.0)));

        assert_eq!(shape.selrect().width(), 20.0);
        assert_eq!(shape.selrect().height(), 20.0);
    }

    #[test]
    fn masked_group_extrect_matches_mask_intersection() {
        let mut pool = ShapesPool::new();
        pool.initialize(3);

        let group_id = Uuid::new_v4();
        let mask_id = Uuid::new_v4();
        let content_id = Uuid::new_v4();

        {
            let group = pool.add_shape(group_id);
            group.set_shape_type(Type::Group(Group {
                masked: true,
                ..Default::default()
            }));
            group.children = vec![mask_id, content_id];
        }

        {
            let mask = pool.add_shape(mask_id);
            mask.set_shape_type(Type::Rect(Rect::default()));
            mask.set_selrect(0.0, 0.0, 50.0, 50.0);
            mask.set_parent(group_id);
        }

        {
            let content = pool.add_shape(content_id);
            content.set_shape_type(Type::Rect(Rect::default()));
            content.set_selrect(-10.0, -10.0, 110.0, 110.0);
            content.set_parent(group_id);
        }

        let group = pool.get(&group_id).expect("group should exist");
        let extrect = group.calculate_extrect(&pool, 1.0);

        assert_eq!(extrect.left, 0.0);
        assert_eq!(extrect.top, 0.0);
        assert_eq!(extrect.right, 50.0);
        assert_eq!(extrect.bottom, 50.0);
    }

    fn frame_with_fill_and_child(fill: Fill, opacity: f32) -> (ShapesPool, Uuid) {
        let mut pool = ShapesPool::new();
        pool.initialize(2);

        let frame_id = Uuid::new_v4();
        let child_id = Uuid::new_v4();

        {
            let frame = pool.add_shape(frame_id);
            frame.set_shape_type(Type::Frame(Frame::default()));
            frame.set_selrect(0.0, 0.0, 200.0, 100.0);
            frame.add_fill(fill);
            frame.opacity = opacity;
            frame.children = vec![child_id];
        }

        {
            let child = pool.add_shape(child_id);
            child.set_shape_type(Type::Rect(Rect::default()));
            child.set_selrect(10.0, 10.0, 180.0, 80.0);
            child.set_parent(frame_id);
        }

        (pool, frame_id)
    }

    #[test]
    fn frame_with_solid_fill_uses_direct_container_drop_shadow() {
        for (fill, opacity) in [
            (Fill::Solid(SolidColor(skia::Color::WHITE)), 1.0),
            (
                Fill::Solid(SolidColor(skia::Color::from_argb(128, 255, 255, 255))),
                0.5,
            ),
        ] {
            let (pool, frame_id) = frame_with_fill_and_child(fill, opacity);
            let frame = pool.get(&frame_id).expect("frame");
            assert!(frame.uses_direct_container_drop_shadow(&pool));
        }
    }

    #[test]
    fn frame_with_image_fill_rejects_direct_container_drop_shadow() {
        let (pool, frame_id) = frame_with_fill_and_child(
            Fill::Image(ImageFill::new(Uuid::new_v4(), 255, 64, 64, true)),
            1.0,
        );
        let frame = pool.get(&frame_id).expect("frame");
        assert!(!frame.uses_direct_container_drop_shadow(&pool));
        assert!(!frame.container_fill_covers_shadow_descendants(&pool));
    }

    #[test]
    fn clipped_frame_with_child_drop_shadow_rejects_direct_path() {
        // see-through: the silhouette of the child shows through it
        let (mut pool, frame_id) = frame_with_fill_and_child(
            Fill::Solid(SolidColor(skia::Color::from_argb(128, 255, 255, 255))),
            1.0,
        );
        let child_id = pool.get(&frame_id).expect("frame").children[0];

        {
            let child = pool.get_mut(&child_id).expect("child");
            child.add_shadow(Shadow::new(
                skia::Color::BLACK,
                4.0,
                0.0,
                (0.0, 4.0),
                ShadowStyle::Drop,
                false,
            ));
        }

        let frame = pool.get(&frame_id).expect("frame");
        assert!(!frame.uses_direct_container_drop_shadow(&pool));
    }

    #[test]
    fn an_opaque_clipped_frame_hides_the_shadows_of_what_it_holds() {
        let shadow = |offset: (f32, f32)| {
            Shadow::new(
                skia::Color::BLACK,
                22.0,
                0.0,
                offset,
                ShadowStyle::Drop,
                false,
            )
        };
        let direct = |change: &dyn Fn(&mut Shape)| {
            let (mut pool, frame_id) =
                frame_with_fill_and_child(Fill::Solid(SolidColor(skia::Color::WHITE)), 1.0);
            let child_id = pool.get(&frame_id).expect("frame").children[0];
            pool.get_mut(&child_id)
                .expect("child")
                .add_shadow(shadow((0.0, 8.0)));
            {
                let frame = pool.get_mut(&frame_id).expect("frame");
                frame.set_clip(true);
                frame.add_shadow(shadow((0.0, 10.0)));
                change(frame);
            }
            pool.get(&frame_id)
                .expect("frame")
                .uses_direct_container_drop_shadow(&pool)
        };
        assert!(direct(&|_| {}), "a card over a child with a shadow");
        assert!(
            !direct(&|frame| frame.opacity = 0.5),
            "but not when the child shows through it"
        );
        assert!(
            !direct(&|frame| frame.add_shadow(shadow((0.0, 30.0)))),
            "nor with a shadow further off than its blur"
        );
        assert!(
            !direct(&|frame| frame.add_stroke(Stroke::new_center_stroke(
                4.0,
                StrokeStyle::Solid,
                None,
                None,
                None,
                None
            ))),
            "nor with strokes, which widen its box"
        );
    }

    #[test]
    fn clipped_frame_ignores_outside_child_extrect_for_direct_path() {
        let mut pool = ShapesPool::new();
        pool.initialize(2);

        let frame_id = Uuid::new_v4();
        let child_id = Uuid::new_v4();

        {
            let frame = pool.add_shape(frame_id);
            frame.set_shape_type(Type::Frame(Frame::default()));
            frame.set_selrect(0.0, 0.0, 200.0, 100.0);
            frame.add_fill(Fill::Solid(SolidColor(skia::Color::WHITE)));
            frame.set_clip(true);
            frame.children = vec![child_id];
        }

        {
            let child = pool.add_shape(child_id);
            child.set_shape_type(Type::Rect(Rect::default()));
            child.set_selrect(-50.0, -50.0, 250.0, 150.0);
            child.set_parent(frame_id);
        }

        let frame = pool.get(&frame_id).expect("frame");
        assert!(frame.uses_direct_container_drop_shadow(&pool));
    }

    #[test]
    fn overflow_frame_with_outside_child_rejects_direct_path() {
        let mut pool = ShapesPool::new();
        pool.initialize(2);

        let frame_id = Uuid::new_v4();
        let child_id = Uuid::new_v4();

        {
            let frame = pool.add_shape(frame_id);
            frame.set_shape_type(Type::Frame(Frame::default()));
            frame.set_selrect(0.0, 0.0, 200.0, 100.0);
            frame.add_fill(Fill::Solid(SolidColor(skia::Color::WHITE)));
            frame.set_clip(false);
            frame.children = vec![child_id];
        }

        {
            let child = pool.add_shape(child_id);
            child.set_shape_type(Type::Rect(Rect::default()));
            child.set_selrect(-50.0, -50.0, 250.0, 150.0);
            child.set_parent(frame_id);
        }

        let frame = pool.get(&frame_id).expect("frame");
        assert!(!frame.uses_direct_container_drop_shadow(&pool));
        assert!(!frame.container_fill_covers_shadow_descendants(&pool));
    }

    #[test]
    fn filled_group_does_not_cover_shadow_descendants() {
        let (mut pool, group_id) =
            frame_with_fill_and_child(Fill::Solid(SolidColor(skia::Color::BLACK)), 1.0);
        pool.get_mut(&group_id)
            .expect("group")
            .set_shape_type(Type::Group(Group {
                masked: false,
                ..Default::default()
            }));
        let group = pool.get(&group_id).expect("group");
        assert!(!group.container_fill_covers_shadow_descendants(&pool));
    }

    #[test]
    fn frame_with_contained_child_covers_shadow_descendants() {
        let (pool, frame_id) =
            frame_with_fill_and_child(Fill::Solid(SolidColor(skia::Color::WHITE)), 1.0);
        let frame = pool.get(&frame_id).expect("frame");
        assert!(frame.container_fill_covers_shadow_descendants(&pool));
    }

    #[test]
    fn unclipped_frame_with_contained_shadowed_child_covers_descendants() {
        let (mut pool, frame_id) =
            frame_with_fill_and_child(Fill::Solid(SolidColor(skia::Color::WHITE)), 1.0);
        let child_id = pool.get(&frame_id).expect("frame").children[0];
        pool.get_mut(&frame_id).expect("frame").set_clip(false);

        {
            let child = pool.get_mut(&child_id).expect("child");
            // Shadow reaches past the frame; the geometry stays inside.
            child.add_shadow(Shadow::new(
                skia::Color::BLACK,
                20.0,
                0.0,
                (0.0, 20.0),
                ShadowStyle::Drop,
                false,
            ));
        }

        let frame = pool.get(&frame_id).expect("frame");
        assert!(frame.container_fill_covers_shadow_descendants(&pool));
        assert!(frame.uses_direct_container_drop_shadow(&pool));
    }

    #[test]
    fn rotated_frame_with_contained_child_uses_direct_container_drop_shadow() {
        let (mut pool, frame_id) =
            frame_with_fill_and_child(Fill::Solid(SolidColor(skia::Color::WHITE)), 1.0);

        {
            let frame = pool.get_mut(&frame_id).expect("frame");
            // 45° rotation around the shape center (100, 50).
            let angle = std::f32::consts::FRAC_PI_4;
            frame.set_transform(
                angle.cos(),
                angle.sin(),
                -angle.sin(),
                angle.cos(),
                0.0,
                0.0,
            );
        }

        let frame = pool.get(&frame_id).expect("frame");
        assert!(frame.uses_direct_container_drop_shadow(&pool));
    }
}
