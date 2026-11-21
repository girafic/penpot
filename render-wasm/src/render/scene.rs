//! How the light and the depth cues of their boards show the layers in 3D
//! a pass draws (see `Shape::scene_effects`), and how far the blur of their
//! depth cues reaches, for the tiles that hold them.

use skia_safe::{self as skia, Rect};
use std::collections::HashMap;
use std::ops::Deref;
use std::rc::Rc;

use crate::math::tilt;
use crate::shapes::{radius_to_sigma, Shape};
use crate::state::ShapesPoolRef;
use crate::uuid::Uuid;

/// A shape as the walker draws it: itself, or as the light and the depth
/// cues of its board show it, shared by every visit of a pass.
pub enum Scened<'a> {
    Plain(&'a Shape),
    Lit(Rc<Shape>),
}

impl Deref for Scened<'_> {
    type Target = Shape;

    fn deref(&self) -> &Shape {
        match self {
            Scened::Plain(shape) => shape,
            Scened::Lit(shape) => shape,
        }
    }
}

/// The scene of the shapes of a pass: their effects and the shapes as they
/// show them, worked out once a pass, cleared when it starts anew.
#[derive(Default)]
pub struct SceneCache {
    effects: HashMap<Uuid, Option<tilt::SceneEffects>>,
    shapes: HashMap<Uuid, Rc<Shape>>,
    /// The brightness each group passed to what it holds (see
    /// `Shape::passes_shade`).
    passed: HashMap<Uuid, f32>,
}

impl SceneCache {
    pub fn clear(&mut self) {
        self.effects.clear();
        self.shapes.clear();
        self.passed.clear();
    }

    /// The brightness the group `id` passed to what it holds this pass (see
    /// `Shape::passes_shade`).
    pub fn passed_of(&self, id: &Uuid) -> Option<f32> {
        self.passed.get(id).copied()
    }

    /// `shape` as the light and the depth cues of its board show it (see
    /// `Shape::with_scene_effects`): one copy a pass, which every visit
    /// shares; itself when nothing in the page leaves the plane or nothing
    /// shows it anew.
    pub fn scened<'a>(&mut self, shape: &'a Shape, tree: ShapesPoolRef) -> Scened<'a> {
        if !tree.has_tilts() {
            return Scened::Plain(shape);
        }
        if let Some(lit) = self.shapes.get(&shape.id) {
            return Scened::Lit(Rc::clone(lit));
        }
        let effects = *self
            .effects
            .entry(shape.id)
            .or_insert_with(|| shape.scene_effects(tree));
        // the brightness a group it is in passed it: the walker passes the
        // group first, but a pass that starts again within the group (a
        // tile going on after a pause, a thumbnail rendered in between, each
        // clearing the cache) finds the group passed already
        let passed = match shape.parent_id.filter(|id| !id.is_nil()) {
            Some(id) => match self.passed.get(&id) {
                Some(shade) => Some(*shade),
                None => match tree.get(&id) {
                    Some(parent) if parent.passes_shade(tree) => {
                        let _ = self.scened(parent, tree);
                        self.passed.get(&id).copied()
                    }
                    _ => None,
                },
            },
            None => None,
        };
        if effects.is_none() && passed.is_none() {
            return Scened::Plain(shape);
        }
        let mut lit = match effects {
            Some(effects) => shape.with_scene_effects(&effects),
            None => shape.clone(),
        };
        // Its brightness goes into the colours of what it draws where it
        // can, a group passing it to what it holds: a layer for it was a
        // render pass of the GPU each (some 2000 a frame in the coffee
        // aisle, 60 ms).
        let shade = lit.scene_shade.take().unwrap_or(1.0) * passed.unwrap_or(1.0);
        if (shade - 1.0).abs() > 1e-4 {
            if lit.passes_shade(tree) {
                self.passed.insert(shape.id, shade);
            } else if lit.takes_shade_in_colors() {
                lit.shade_colors(shade);
            } else {
                lit.scene_shade = Some(shade);
            }
        }
        let lit = Rc::new(lit);
        self.shapes.insert(shape.id, Rc::clone(&lit));
        Scened::Lit(lit)
    }
}

/// The extrect of `shape` the tiles index it by: with the halo of the blur
/// of its depth cues, which it draws in the space of the page (see
/// `Shape::scene_effects`). Of a shape as the pool holds it, before a pass
/// lights it (see `SceneCache::scened`), which would carry that blur already.
pub fn indexed_extrect(shape: &Shape, tree: ShapesPoolRef, scale: f32) -> Rect {
    let extrect = shape.extrect(tree, scale);
    if !tree.has_tilts() {
        return extrect;
    }
    match shape.scene_effects(tree) {
        Some(effects) if effects.blur > 0.0 => {
            let sigma = radius_to_sigma(effects.blur * scale);
            skia::image_filters::blur((sigma, sigma), None, None, None)
                .map(|blur| blur.compute_fast_bounds(extrect))
                .unwrap_or(extrect)
        }
        _ => extrect,
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::shapes::{Frame, Rect as RectType, Type};
    use crate::state::ShapesPool;
    use skia_safe::Contains;

    /// A board blurring what is far back, holding a rect 500 px back.
    fn deep_rect() -> (ShapesPool, Uuid) {
        let mut pool = ShapesPool::new();
        pool.initialize(2);
        let [board_id, rect_id] = [(); 2].map(|_| Uuid::new_v4());
        {
            let board = pool.add_shape(board_id);
            board.set_shape_type(Type::Frame(Frame::default()));
            board.set_selrect(0.0, 0.0, 400.0, 400.0);
            board.set_scene(tilt::Scene {
                blur: 2.0,
                ..tilt::Scene::default()
            });
            board.children = vec![rect_id];
        }
        {
            let rect = pool.add_shape(rect_id);
            rect.set_shape_type(Type::Rect(RectType::default()));
            rect.set_selrect(100.0, 150.0, 300.0, 250.0);
            rect.set_parent(board_id);
            rect.set_depth(-500.0, false);
        }
        pool.mark_tilts();
        (pool, rect_id)
    }

    /// A lit board holding a group tilted 40° with two rects (a board in
    /// place of the second one with `board`, which draws what it holds):
    /// `[pool, group, a, b]`.
    fn lit_group(board: bool) -> (ShapesPool, [Uuid; 3]) {
        use crate::shapes::{Fill, Group, SolidColor};
        let mut pool = ShapesPool::new();
        pool.initialize(4);
        let [board_id, group_id, a_id, b_id] = [(); 4].map(|_| Uuid::new_v4());
        {
            let board = pool.add_shape(board_id);
            board.set_shape_type(Type::Frame(Frame::default()));
            board.set_selrect(0.0, 0.0, 400.0, 400.0);
            board.set_scene(tilt::Scene {
                light: Some(tilt::Light {
                    angle: 90.0,
                    height: 30.0,
                    ambient: 0.2,
                }),
                ..tilt::Scene::default()
            });
            board.children = vec![group_id];
        }
        {
            let group = pool.add_shape(group_id);
            group.set_shape_type(Type::Group(Group::default()));
            group.set_selrect(100.0, 100.0, 300.0, 300.0);
            group.set_parent(board_id);
            group.set_tilt(Some(tilt::Tilt::new(0.0, 40.0)), false);
            group.children = vec![a_id, b_id];
        }
        for (id, is_board) in [(a_id, false), (b_id, board)] {
            let shape = pool.add_shape(id);
            shape.set_shape_type(if is_board {
                Type::Frame(Frame::default())
            } else {
                Type::Rect(RectType::default())
            });
            shape.set_selrect(100.0, 100.0, 300.0, 200.0);
            shape.set_parent(group_id);
            shape.add_fill(Fill::Solid(SolidColor(skia::Color::from_rgb(200, 100, 50))));
        }
        pool.mark_tilts();
        (pool, [group_id, a_id, b_id])
    }

    #[test]
    fn a_lit_group_passes_its_brightness_to_the_colours_of_what_it_holds() {
        let (pool, [group_id, a_id, b_id]) = lit_group(false);
        let mut cache = SceneCache::default();
        let group = cache.scened(pool.get(&group_id).expect("group"), &pool);
        assert_eq!(group.scene_shade, None, "no layer for the group");
        let a = cache.scened(pool.get(&a_id).expect("a"), &pool);
        let b = cache.scened(pool.get(&b_id).expect("b"), &pool);
        for shape in [&a, &b] {
            assert_eq!(shape.scene_shade, None, "no layer for a rect");
            assert!(
                shape.fills[0] != pool.get(&a_id).expect("a").fills[0],
                "its colour shows the light"
            );
        }
        assert_eq!(a.fills, b.fills, "both alike");
    }

    #[test]
    fn what_a_lit_group_holds_shows_its_light_however_a_pass_starts() {
        let (pool, [group_id, a_id, _]) = lit_group(false);
        let mut walked = SceneCache::default();
        let _ = walked.scened(pool.get(&group_id).expect("group"), &pool);
        let a = walked.scened(pool.get(&a_id).expect("a"), &pool);
        // a pass that goes on within the group (a tile after a pause): the
        // cache cleared, the group not passed again
        let mut resumed = SceneCache::default();
        let again = resumed.scened(pool.get(&a_id).expect("a"), &pool);
        assert_eq!(again.fills, a.fills, "lit as the walk lit it");
        assert!(again.fills[0] != pool.get(&a_id).expect("a").fills[0]);
    }

    #[test]
    fn a_lit_group_with_a_board_keeps_its_layer() {
        let (pool, [group_id, a_id, _]) = lit_group(true);
        let mut cache = SceneCache::default();
        let group = cache.scened(pool.get(&group_id).expect("group"), &pool);
        assert!(group.scene_shade.is_some(), "a layer shows the board lit");
        let a = cache.scened(pool.get(&a_id).expect("a"), &pool);
        assert_eq!(
            a.fills,
            pool.get(&a_id).expect("a").fills,
            "the layer lights it"
        );
    }

    #[test]
    fn a_pass_shows_a_layer_lit_once() {
        let (pool, rect_id) = deep_rect();
        let rect = pool.get(&rect_id).expect("rect");
        let mut cache = SceneCache::default();
        let first = cache.scened(rect, &pool);
        let again = cache.scened(rect, &pool);
        match (&first, &again) {
            (Scened::Lit(a), Scened::Lit(b)) => assert!(Rc::ptr_eq(a, b), "the same copy"),
            _ => panic!("its depth cues show it anew"),
        }
        assert!(
            first.blur.is_some_and(|b| b.value > 0.0),
            "blurred far back"
        );
        cache.clear();
        let anew = cache.scened(rect, &pool);
        match (&first, &anew) {
            (Scened::Lit(a), Scened::Lit(b)) => {
                assert!(!Rc::ptr_eq(a, b), "a new pass, a new copy")
            }
            _ => panic!("still shown anew"),
        }
    }

    #[test]
    fn the_tiles_of_a_layer_hold_the_blur_of_its_depth_cues() {
        let (pool, rect_id) = deep_rect();
        let rect = pool.get(&rect_id).expect("rect");
        let plain = rect.extrect(&pool, 1.0);
        let indexed = indexed_extrect(rect, &pool, 1.0);
        assert!(
            indexed.contains(plain) && indexed.width() > plain.width() + 1.0,
            "{indexed:?}"
        );
        let copy = rect.clone();
        assert_eq!(
            indexed_extrect(&copy, &pool, 1.0),
            indexed,
            "any shape given, as a raw one before its modifiers"
        );
    }
}
