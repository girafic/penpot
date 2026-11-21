//! The flat layers of 3D spaces, kept as images while a playback or a drag
//! moves them (see `RenderState::draw_plane`): a group that its own tilt,
//! depth or camera takes out of the plane renders once flat into an image
//! and then draws as one image a frame through its homography, as browsers
//! composite the layers of 3D CSS. A lit 3D space drew each of them as a
//! layer of its own with all it holds, text laid out anew, a render pass of
//! the GPU each (the coffee aisle: some 2000 a frame). The images stay from
//! one playback to the next while the preview poses the shapes, until what
//! they show changes (see `State::touch_shape`) or nothing is posed any more:
//! rendering them again is a texture of the GPU each (the first frames of a
//! playback of the coffee aisle took a second).

use skia_safe as skia;
use std::collections::{HashMap, HashSet};

use crate::math::tilt;
use crate::state::ShapesPoolRef;
use crate::uuid::Uuid;

/// The longest side of an image, px: as big as the extra surfaces of a tile
/// that the render into it uses, which then keep their size.
pub const MAX_SIDE: f32 = 1024.0;

/// How many pixels the images may hold together (96 MB).
const BUDGET_PIXELS: f64 = 24.0 * 1024.0 * 1024.0;

/// How many images a frame asks for at most (see `PlaneCache::ask`): the
/// others draw as they are, until a later frame asks for them.
pub const RENDERS_PER_FRAME: usize = 512;

pub struct Plane {
    pub image: skia::Image,
    /// What it shows, flat, in the page.
    pub bounds: skia::Rect,
    /// Its pixels a px of the page.
    pub scale: f32,
    /// Whether it was rendered in fast mode, without the shadows and blurs
    /// of what it holds.
    pub fast: bool,
    /// The frame it drew last (see `PlaneCache::frame`).
    pub drawn: u64,
}

/// An image a frame asked for (see `PlaneCache::ask`).
pub struct PendingPlane {
    pub id: Uuid,
    /// What it shows, flat, in the page.
    pub bounds: skia::Rect,
    /// Its pixels a px of the page.
    pub scale: f32,
}

pub struct PlaneCache {
    planes: HashMap<Uuid, Plane>,
    pixels: f64,
    /// How many pixels the images may hold together.
    budget: f64,
    /// How many images this frame may still ask for.
    pub renders_left: usize,
    /// The frames rendered, to tell the images drawn last from the others.
    pub frame: u64,
    /// The images this frame asked for, the first first, and their layers.
    pending: Vec<PendingPlane>,
    asked: HashSet<Uuid>,
}

impl Default for PlaneCache {
    fn default() -> Self {
        Self {
            planes: HashMap::new(),
            pixels: 0.0,
            budget: BUDGET_PIXELS,
            renders_left: 0,
            frame: 0,
            pending: Vec::new(),
            asked: HashSet::new(),
        }
    }
}

impl PlaneCache {
    pub fn get(&self, id: &Uuid) -> Option<&Plane> {
        self.planes.get(id)
    }

    /// Starts a frame: some new images, the ones drawn least lately first to
    /// go (see `make_room`).
    pub fn start_frame(&mut self) {
        self.frame += 1;
        self.renders_left = RENDERS_PER_FRAME;
    }

    /// Asks for the image of `id`, of `bounds` at `scale`, rendered once
    /// this frame is presented (see `RenderState::render_pending_planes`):
    /// once a layer, as many a frame as `RENDERS_PER_FRAME`.
    pub fn ask(&mut self, id: Uuid, bounds: skia::Rect, scale: f32) {
        if self.renders_left == 0 || !self.asked.insert(id) {
            return;
        }
        self.renders_left -= 1;
        self.pending.push(PendingPlane { id, bounds, scale });
    }

    /// The images asked for this frame, the first first.
    pub fn take_pending(&mut self) -> Vec<PendingPlane> {
        self.asked.clear();
        std::mem::take(&mut self.pending)
    }

    /// Marks the image of `id` drawn this frame.
    pub fn drawn(&mut self, id: &Uuid) {
        let frame = self.frame;
        if let Some(plane) = self.planes.get_mut(id) {
            plane.drawn = frame;
        }
    }

    /// Whether an image of `pixels` fits the budget, in place of the one of
    /// `id` if there is one, after the images drawn in neither this frame nor
    /// the one before go, those drawn least lately first (behind the viewer,
    /// off the screen).
    pub fn make_room(&mut self, id: &Uuid, pixels: f64) -> bool {
        let freed = self.planes.get(id).map_or(0.0, |p| pixels_of(&p.image));
        if self.pixels - freed + pixels <= self.budget {
            return true;
        }
        let mut stale: Vec<(u64, Uuid)> = self
            .planes
            .iter()
            // not those of the frame before, which this one may still draw
            .filter(|(key, plane)| plane.drawn + 1 < self.frame && *key != id)
            .map(|(key, plane)| (plane.drawn, *key))
            .collect();
        stale.sort_unstable_by_key(|(drawn, _)| *drawn);
        for (_, key) in stale {
            self.remove(&key);
            if self.pixels - freed + pixels <= self.budget {
                return true;
            }
        }
        false
    }

    pub fn insert(&mut self, id: Uuid, plane: Plane) {
        self.remove(&id);
        self.pixels += pixels_of(&plane.image);
        self.planes.insert(id, plane);
    }

    pub fn remove(&mut self, id: &Uuid) {
        if let Some(plane) = self.planes.remove(id) {
            self.pixels -= pixels_of(&plane.image);
        }
    }

    /// Drops the images of `id` and of the layers it is in: what one of
    /// them shows changed.
    pub fn drop_above(&mut self, id: &Uuid, tree: ShapesPoolRef) {
        if self.planes.is_empty() {
            return;
        }
        let mut current = Some(*id);
        while let Some(id) = current.filter(|id| !id.is_nil()) {
            self.remove(&id);
            current = tree.get(&id).and_then(|shape| shape.parent_id);
        }
    }

    /// Starts a frame (see `start_frame`) that `posed` shows posed (a
    /// playback, a drag) or at rest: some new images, none of what the
    /// modifiers of `moved` move inside, and none at all at rest (the
    /// preview of an animation ended, what they show changed meanwhile).
    pub fn start_posed_frame(&mut self, posed: bool, moved: &[Uuid], tree: ShapesPoolRef) {
        if !posed {
            self.clear();
        }
        self.start_frame();
        for id in moved {
            self.drop_above(id, tree);
        }
    }

    pub fn clear(&mut self) {
        self.planes.clear();
        self.pixels = 0.0;
        self.pending.clear();
        self.asked.clear();
    }

    #[cfg(test)]
    fn with_budget(budget: f64) -> Self {
        Self {
            budget,
            ..Self::default()
        }
    }

    /// How many pixels the images hold.
    #[cfg(test)]
    fn pixels(&self) -> f64 {
        self.pixels
    }
}

fn pixels_of(image: &skia::Image) -> f64 {
    image.width() as f64 * image.height() as f64
}

/// The pixels a px of the page an image of `bounds` needs to show sharp
/// through `projection` at `render_scale`: the most a side of it grows on
/// the screen. `None` when it reaches the viewer (it draws cut, as it is).
pub fn needed_scale(
    projection: &skia::Matrix,
    bounds: &skia::Rect,
    render_scale: f32,
) -> Option<f32> {
    let corners = [
        (bounds.left, bounds.top),
        (bounds.right, bounds.top),
        (bounds.right, bounds.bottom),
        (bounds.left, bounds.bottom),
    ]
    .map(|(x, y)| tilt::project_point(projection, skia::Point::new(x, y)));
    let [Some(a), Some(b), Some(c), Some(d)] = corners else {
        return None;
    };
    let (w, h) = (bounds.width().max(1e-3), bounds.height().max(1e-3));
    let grow = [(a, b, w), (d, c, w), (a, d, h), (b, c, h)]
        .iter()
        .map(|(p, q, len)| (*q - *p).length() / len)
        .fold(0.0_f32, f32::max);
    // no more pixels than twice those it covers on the screen: a layer near
    // the viewer seen edge-on grows long and thin
    let area = |p: &[skia::Point]| {
        let mut sum = 0.0;
        for i in 0..p.len() {
            let (u, v) = (p[i], p[(i + 1) % p.len()]);
            sum += u.x * v.y - v.x * u.y;
        }
        sum.abs() / 2.0
    };
    let shown = area(&[a, b, c, d]);
    let covered = (2.0 * shown / (w * h)).sqrt();
    Some(grow.min(covered.max(grow / 8.0)) * render_scale)
}

/// Whether `a` and `b` lie within half a px of the page of each other.
pub fn near(a: &skia::Rect, b: &skia::Rect) -> bool {
    (a.left - b.left).abs() <= 0.5
        && (a.top - b.top).abs() <= 0.5
        && (a.right - b.right).abs() <= 0.5
        && (a.bottom - b.bottom).abs() <= 0.5
}

/// `scale` up to the next step of √2, so that a scale that grows a little
/// renders no new image.
pub fn stepped(scale: f32) -> f32 {
    let steps = (scale.max(1e-3).log2() * 2.0).ceil();
    2.0_f32.powf(steps / 2.0)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_plane_needs_the_scale_its_nearest_side_shows_at() {
        let bounds = skia::Rect::from_xywh(0.0, 0.0, 100.0, 50.0);
        let flat = skia::Matrix::new_identity();
        assert_eq!(needed_scale(&flat, &bounds, 2.0), Some(2.0));
        let near = skia::Matrix::scale((3.0, 3.0));
        assert_eq!(needed_scale(&near, &bounds, 1.0), Some(3.0));
        let tilted = tilt::tilt_matrix(
            &bounds,
            &skia::Matrix::default(),
            &tilt::Tilt::new(0.0, 60.0),
            300.0,
            skia::Point::new(50.0, 25.0),
        )
        .expect("tilted");
        let scale = needed_scale(&tilted, &bounds, 1.0).expect("shows");
        assert!(scale > 1.0, "its near side grows: {scale}");
    }

    /// A board holding a group holding a rect, and a rect beside it.
    fn nested() -> (crate::state::ShapesPool, [Uuid; 4]) {
        use crate::shapes::{Frame, Group, Rect, Type};
        let mut pool = crate::state::ShapesPool::new();
        pool.initialize(4);
        let ids = [(); 4].map(|_| Uuid::new_v4());
        let [board_id, group_id, rect_id, other_id] = ids;
        {
            let board = pool.add_shape(board_id);
            board.set_shape_type(Type::Frame(Frame::default()));
            board.children = vec![group_id, other_id];
        }
        {
            let group = pool.add_shape(group_id);
            group.set_shape_type(Type::Group(Group::default()));
            group.set_parent(board_id);
            group.children = vec![rect_id];
        }
        for (id, parent) in [(rect_id, group_id), (other_id, board_id)] {
            let rect = pool.add_shape(id);
            rect.set_shape_type(Type::Rect(Rect::default()));
            rect.set_parent(parent);
        }
        (pool, ids)
    }

    #[test]
    fn a_change_drops_the_images_of_the_layers_it_is_in() {
        let (pool, [_, group_id, rect_id, other_id]) = nested();
        let mut cache = PlaneCache::default();
        cache.insert(group_id, plane(8));
        cache.insert(other_id, plane(8));
        cache.drop_above(&rect_id, &pool);
        assert!(cache.get(&group_id).is_none(), "the group shows the rect");
        assert!(cache.get(&other_id).is_some(), "the layer beside it stays");
        assert_eq!(cache.pixels, 64.0);
    }

    #[test]
    fn a_frame_at_rest_keeps_no_image_and_a_posed_one_those_not_moved() {
        let (pool, [_, group_id, rect_id, other_id]) = nested();
        let mut cache = PlaneCache::default();
        cache.insert(group_id, plane(8));
        cache.insert(other_id, plane(8));
        cache.start_posed_frame(true, &[rect_id], &pool);
        assert!(
            cache.get(&group_id).is_none(),
            "a modifier moves the rect in it"
        );
        assert!(
            cache.get(&other_id).is_some(),
            "the rest stays between frames"
        );
        cache.start_posed_frame(false, &[], &pool);
        assert!(cache.get(&other_id).is_none(), "none at rest");
        assert_eq!(cache.pixels, 0.0);
    }

    fn plane(side: i32) -> Plane {
        let image = skia::surfaces::raster_n32_premul((side, side))
            .expect("a surface")
            .image_snapshot();
        Plane {
            image,
            bounds: skia::Rect::from_wh(side as f32, side as f32),
            scale: 1.0,
            fast: true,
            drawn: 0,
        }
    }

    #[test]
    fn room_for_an_image_comes_from_those_drawn_least_lately() {
        let mut cache = PlaneCache::with_budget(300.0);
        let [a, b, c, d, e, f] = [(); 6].map(|_| Uuid::new_v4());
        // frames 1 to 3 draw a, b and c: the budget is full
        for id in [a, b, c] {
            cache.start_frame();
            assert!(cache.make_room(&id, 100.0));
            cache.insert(id, plane(10));
            cache.drawn(&id);
        }
        assert_eq!(cache.pixels(), 300.0);

        // frame 4: a goes, b stays (enough room), c drew the frame before
        cache.start_frame();
        assert!(cache.make_room(&d, 100.0));
        assert!(cache.get(&a).is_none());
        assert!(cache.get(&b).is_some() && cache.get(&c).is_some());
        cache.insert(d, plane(10));
        cache.drawn(&d);

        // frame 5: an image as big as two takes the room of b and c
        cache.start_frame();
        assert!(cache.make_room(&e, 200.0));
        assert!(cache.get(&b).is_none() && cache.get(&c).is_none());
        assert!(cache.get(&d).is_some());
        cache.insert(e, plane(14));
        cache.drawn(&e);

        // frame 6: e drew the frame before and stays: no room for f
        cache.start_frame();
        assert!(!cache.make_room(&f, 300.0));
        assert!(cache.get(&d).is_none(), "d went, all the same");
        assert!(cache.get(&e).is_some());
        assert_eq!(cache.pixels(), 196.0);
    }

    #[test]
    fn an_image_in_place_of_its_old_one_needs_only_the_difference() {
        let mut cache = PlaneCache::with_budget(250.0);
        let id = Uuid::new_v4();
        cache.start_frame();
        cache.insert(id, plane(10));
        cache.start_frame();
        cache.start_frame();
        assert!(cache.make_room(&id, 250.0), "its own 100 px count as free");
        cache.insert(id, plane(15));
        assert_eq!(cache.pixels(), 225.0);
    }

    #[test]
    fn a_frame_asks_for_each_image_once_and_as_many_as_it_may() {
        let mut cache = PlaneCache::default();
        let [a, b] = [(); 2].map(|_| Uuid::new_v4());
        let bounds = skia::Rect::from_wh(10.0, 10.0);
        cache.start_frame();
        cache.ask(a, bounds, 1.0);
        // the walk passes a layer once a tile it is in
        cache.ask(a, bounds, 2.0);
        cache.ask(b, bounds, 1.0);
        let pending = cache.take_pending();
        assert_eq!(pending.iter().map(|p| p.id).collect::<Vec<_>>(), vec![a, b]);
        assert_eq!(pending[0].scale, 1.0, "the first ask counts");
        assert_eq!(cache.renders_left, RENDERS_PER_FRAME - 2);

        // the next frame may ask again, up to the limit
        cache.start_frame();
        cache.ask(a, bounds, 1.0);
        for _ in 0..RENDERS_PER_FRAME + 5 {
            cache.ask(Uuid::new_v4(), bounds, 1.0);
        }
        assert_eq!(cache.take_pending().len(), RENDERS_PER_FRAME);
        assert!(cache.take_pending().is_empty());
    }

    #[test]
    fn a_scale_steps_by_the_root_of_two() {
        assert_eq!(stepped(1.0), 1.0);
        assert!((stepped(1.1) - 2.0_f32.sqrt()).abs() < 1e-5);
        assert!((stepped(1.5) - 2.0).abs() < 1e-5);
    }
}
