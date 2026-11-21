//! The 3D rotation of layers (Penpot Motion): a layer tilts about its own
//! X and Y axes, seen with the perspective of its board.
//!
//! The same sums as `app.common.geom.tilt` (common), checked against the
//! same corners Chromium's `DOMMatrix` gives for the CSS
//! `perspective(d) rotate(r) rotateX(a) rotateY(b)`: the tilt turns the
//! layer in its own axes, before its turn in the plane, the top edge going
//! back for a positive X, the right edge for a positive Y; a point `z`
//! towards the viewer shows at `vp + (p - vp) * d / (d - z)`, `vp` the
//! vanishing point of the board (its middle unless it is moved, as CSS
//! `perspective-origin`).
//!
//! A layer also comes `translate_z` px towards the viewer, in the space of
//! its parent.
//!
//! The tilt of a layer is a homography of the page (a 3×3 `Matrix` with a
//! perspective row), drawn after the layer's own transform. The layers in a
//! tilted group or board are drawn through its homography too, after their
//! own: each tilted layer flattens what it holds, as CSS does without
//! `preserve-3d`. A group that is a 3D space does not: its tilt and depth go
//! into those of what it holds (`model44`), seen once (`seen`), and the
//! layers of a 3D space draw back to front.
//!
//! A board can light the layers in it that leave the plane and give them
//! depth cues (`Scene`, `scene_effects`): its light shades each by how its
//! face turns to it, its depth cues fade those behind their focus and blur
//! those off it.

use super::{Matrix, Point, Rect};

/// The distance of the viewer, px, of a board with no perspective of its own.
pub const DEFAULT_PERSPECTIVE: f32 = 1000.0;

/// How far the viewer of the tilted layers of an orthographic board is, px:
/// far enough to see them without perspective, and finite, so that the
/// planes of the depth sort stay numbers.
pub const ORTHOGRAPHIC_DISTANCE: f32 = 1e7;

/// The least depth factor a point shows at: a point nearer the viewer (or
/// behind) does not show.
const MIN_W: f64 = 0.01;

/// The tilt of a layer, degrees, and the pivot it turns around: its origin
/// at rest (fractions of its box, the middle without one); while an
/// animation plays it, the fractions of its box of its pivot and the tilt it
/// rests at about its origin (see `lift`).
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Tilt {
    pub rotate_x: f32,
    pub rotate_y: f32,
    pub pivot: (f32, f32),
    pub rest: (f32, f32),
    pub origin: (f32, f32),
}

impl Tilt {
    /// A tilt around the middle of the box.
    #[cfg(test)]
    pub fn new(rotate_x: f32, rotate_y: f32) -> Self {
        Self {
            rotate_x,
            rotate_y,
            pivot: (0.5, 0.5),
            rest: (rotate_x, rotate_y),
            origin: (0.5, 0.5),
        }
    }

    /// Whether it turns the layer out of the plane at all.
    pub fn is_flat(&self) -> bool {
        self.rotate_x.abs() < 1e-6 && self.rotate_y.abs() < 1e-6
    }
}

/// A matrix of space, by rows, turning column vectors `[x y z 1]`.
pub type M44 = [f64; 16];

pub fn mul44(a: &M44, b: &M44) -> M44 {
    let mut out = [0.0; 16];
    for r in 0..4 {
        for c in 0..4 {
            out[r * 4 + c] = (0..4).map(|k| a[r * 4 + k] * b[k * 4 + c]).sum();
        }
    }
    out
}

fn translate44(x: f64, y: f64, z: f64) -> M44 {
    [
        1.0, 0.0, 0.0, x, //
        0.0, 1.0, 0.0, y, //
        0.0, 0.0, 1.0, z, //
        0.0, 0.0, 0.0, 1.0,
    ]
}

fn rotate_x44(deg: f64) -> M44 {
    let (s, c) = deg.to_radians().sin_cos();
    [
        1.0, 0.0, 0.0, 0.0, //
        0.0, c, -s, 0.0, //
        0.0, s, c, 0.0, //
        0.0, 0.0, 0.0, 1.0,
    ]
}

fn rotate_y44(deg: f64) -> M44 {
    let (s, c) = deg.to_radians().sin_cos();
    [
        c, 0.0, s, 0.0, //
        0.0, 1.0, 0.0, 0.0, //
        -s, 0.0, c, 0.0, //
        0.0, 0.0, 0.0, 1.0,
    ]
}

fn perspective44(d: f64) -> M44 {
    [
        1.0,
        0.0,
        0.0,
        0.0,
        0.0,
        1.0,
        0.0,
        0.0,
        0.0,
        0.0,
        1.0,
        0.0,
        0.0,
        0.0,
        -1.0 / d,
        1.0,
    ]
}

/// The plane matrix `m` (affine) in space: depth stays.
fn matrix44(m: &Matrix) -> M44 {
    [
        m.scale_x() as f64,
        m.skew_x() as f64,
        0.0,
        m.translate_x() as f64,
        m.skew_y() as f64,
        m.scale_y() as f64,
        0.0,
        m.translate_y() as f64,
        0.0,
        0.0,
        1.0,
        0.0,
        0.0,
        0.0,
        0.0,
        1.0,
    ]
}

pub fn apply44(m: &M44, [x, y, z]: [f64; 3]) -> [f64; 3] {
    [
        m[0] * x + m[1] * y + m[2] * z + m[3],
        m[4] * x + m[5] * y + m[6] * z + m[7],
        m[8] * x + m[9] * y + m[10] * z + m[11],
    ]
}

/// `m` around the point `[x y z]`.
fn about44(m: &M44, [x, y, z]: [f64; 3]) -> M44 {
    mul44(&translate44(x, y, z), &mul44(m, &translate44(-x, -y, -z)))
}

/// The homography `m` makes of the plane `z = 0`: its rows and columns of
/// x, y and w.
fn restrict(m: &M44) -> Matrix {
    Matrix::new_all(
        m[0] as f32,
        m[1] as f32,
        m[3] as f32,
        m[4] as f32,
        m[5] as f32,
        m[7] as f32,
        m[12] as f32,
        m[13] as f32,
        m[15] as f32,
    )
}

fn rotation44(rx: f64, ry: f64) -> M44 {
    mul44(&rotate_x44(rx), &rotate_y44(ry))
}

fn box_point(selrect: &Rect, fx: f64, fy: f64) -> [f64; 3] {
    [
        selrect.left as f64 + selrect.width() as f64 * fx,
        selrect.top as f64 + selrect.height() as f64 * fy,
        0.0,
    ]
}

/// How far the point at the fractions `fx`, `fy` of `selrect` moves,
/// `[dx dy dz]` (dz towards the viewer), when the box tilts by `rest`
/// around its `origin` (fractions of the box): the place an animation turns
/// it from, around that point, so that its values at rest show it as it
/// rests.
pub fn lift(selrect: &Rect, fx: f32, fy: f32, rest: (f32, f32), origin: (f32, f32)) -> [f64; 3] {
    let o = box_point(selrect, fx as f64, fy as f64);
    let about = box_point(selrect, origin.0 as f64, origin.1 as f64);
    let moved = apply44(
        &about44(&rotation44(rest.0 as f64, rest.1 as f64), about),
        o,
    );
    [moved[0] - o[0], moved[1] - o[1], moved[2] - o[2]]
}

/// The tilt in the space of the box `selrect` (see `Tilt`).
fn tilt44(selrect: &Rect, tilt: &Tilt) -> M44 {
    let rotation = rotation44(tilt.rotate_x as f64, tilt.rotate_y as f64);
    let (fx, fy) = tilt.pivot;
    let o = box_point(selrect, fx as f64, fy as f64);
    let [dx, dy, dz] = lift(selrect, fx, fy, tilt.rest, tilt.origin);
    mul44(
        &translate44(o[0] + dx, o[1] + dy, dz),
        &mul44(&rotation, &translate44(-o[0], -o[1], 0.0)),
    )
}

/// Where a layer with the box `selrect`, drawn through `transform` (its
/// transform around its middle), takes the points of the page in space:
/// its `tilt` (in its own axes) and then its depth `z` (towards the
/// viewer). `None` when it stays in the plane.
pub fn model44(selrect: &Rect, transform: &Matrix, tilt: Option<&Tilt>, z: f32) -> Option<M44> {
    let tilt = tilt.filter(|t| !t.is_flat());
    if tilt.is_none() && z.abs() < 1e-6 {
        return None;
    }
    let lifted = translate44(0.0, 0.0, z as f64);
    Some(match tilt {
        Some(tilt) => {
            let inverse = transform.invert().unwrap_or_default();
            [
                matrix44(transform),
                tilt44(selrect, tilt),
                matrix44(&inverse),
            ]
            .iter()
            .fold(lifted, |acc, m| mul44(&acc, m))
        }
        None => lifted,
    })
}

/// The homography of the page the points of `m` show at, seen from
/// `distance` px with the vanishing point `vp`.
pub fn seen(m: &M44, distance: f32, vp: Point) -> Matrix {
    let camera = about44(
        &perspective44(distance.max(1.0) as f64),
        [vp.x as f64, vp.y as f64, 0.0],
    );
    restrict(&mul44(&camera, m))
}

/// The homography of the page a layer with the box `selrect`, drawn
/// through `transform` (its transform around its middle), is drawn
/// through for `tilt`, seen from `distance` px with the vanishing point
/// `vp`. `None` for a flat tilt.
#[cfg(test)]
pub fn tilt_matrix(
    selrect: &Rect,
    transform: &Matrix,
    tilt: &Tilt,
    distance: f32,
    vp: Point,
) -> Option<Matrix> {
    model44(selrect, transform, Some(tilt), 0.0).map(|m| seen(&m, distance, vp))
}

/// How far, px, a corner can be off a plane and count as in it.
const PLANE_TOLERANCE: f64 = 0.01;

fn sub3(a: [f64; 3], b: [f64; 3]) -> [f64; 3] {
    [a[0] - b[0], a[1] - b[1], a[2] - b[2]]
}

fn dot3(a: [f64; 3], b: [f64; 3]) -> f64 {
    a[0] * b[0] + a[1] * b[1] + a[2] * b[2]
}

fn cross3(a: [f64; 3], b: [f64; 3]) -> [f64; 3] {
    [
        a[1] * b[2] - a[2] * b[1],
        a[2] * b[0] - a[0] * b[2],
        a[0] * b[1] - a[1] * b[0],
    ]
}

/// The light of the layers in 3D of a board: where it comes from, degrees
/// round the view, clockwise from its top, and degrees above the plane,
/// and the share of it that comes from all round (see `shade`).
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Light {
    pub angle: f32,
    pub height: f32,
    pub ambient: f32,
}

/// The light of the layers in 3D of a board and their depth cues: the
/// share of their opacity gone each 1000 px behind `focus` (`fade`, see
/// `fade_share`), the px of blur each 100 px off it (`blur`, see
/// `focus_blur`); `focus` px towards the viewer.
#[derive(Debug, Clone, Copy, PartialEq, Default)]
pub struct Scene {
    pub light: Option<Light>,
    pub fade: f32,
    pub blur: f32,
    pub focus: f32,
}

impl Scene {
    /// Whether the board neither lights nor cues its layers.
    pub fn is_empty(&self) -> bool {
        self.light.is_none() && self.fade <= 0.0 && self.blur <= 0.0
    }
}

/// How the light and the depth cues of its board show a layer in 3D (see
/// `scene_effects`): its brightness, the share of its opacity it keeps and
/// its blur, px.
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct SceneEffects {
    pub shade: f32,
    pub fade: f32,
    pub blur: f32,
}

/// The most a light brightens a layer by.
const MAX_SHADE: f64 = 3.0;

/// The most blur the depth cues of a board give a layer, px.
pub const MAX_DEPTH_BLUR: f64 = 100.0;

/// The normal, of length 1, of the plane the affine `m` takes the page to,
/// on the side of `eye` from `c`, a point of it: the side that shows.
fn facing_normal(m: &M44, c: [f64; 3], eye: [f64; 3]) -> Option<[f64; 3]> {
    let o = apply44(m, [0.0, 0.0, 0.0]);
    let n = cross3(
        sub3(apply44(m, [1.0, 0.0, 0.0]), o),
        sub3(apply44(m, [0.0, 1.0, 0.0]), o),
    );
    let len = dot3(n, n).sqrt();
    if len <= 1e-9 {
        return None;
    }
    let n = [n[0] / len, n[1] / len, n[2] / len];
    Some(if dot3(n, sub3(eye, c)) < 0.0 {
        [-n[0], -n[1], -n[2]]
    } else {
        n
    })
}

/// Where `light` comes from, a vector of length 1 (z towards the viewer).
pub fn light_direction(light: &Light) -> [f64; 3] {
    let a = (light.angle as f64).to_radians();
    let h = (light.height as f64).to_radians();
    [a.sin() * h.cos(), -a.cos() * h.cos(), h.sin()]
}

/// How much brighter `light` shows a face with the normal `n` (of length 1)
/// than one that looks at the viewer: diffuse light, its ambient share of it
/// from all round. A face that looks at the viewer keeps its colours (1).
/// With `turn`, the turn of a camera (see `Camera::turn44`), the light stays
/// in the scene as the camera turns: `n` is seen from the camera, the light
/// too.
pub fn shade(light: &Light, n: [f64; 3], turn: Option<&M44>) -> f64 {
    let ambient = (light.ambient as f64).clamp(0.0, 1.0);
    let l0 = light_direction(light);
    let l = turn.map_or(l0, |t| apply44(t, l0));
    let lit = |cos: f64| ambient + (1.0 - ambient) * cos.max(0.0);
    (lit(dot3(n, l)) / lit(l0[2]).max(0.05)).clamp(0.0, MAX_SHADE)
}

/// Where the camera of a board is and where it looks, from where it rests
/// (see `camera_view`): its offset, px, in the axes of the board (x to the
/// right, y down, z towards the viewer: a negative `z` goes into the scene),
/// and its turn, degrees: `pan` to the right, `tilt` up, `roll` clockwise.
#[derive(Debug, Clone, Copy, PartialEq, Default)]
pub struct Camera {
    pub x: f32,
    pub y: f32,
    pub z: f32,
    pub pan: f32,
    pub tilt: f32,
    pub roll: f32,
}

impl Camera {
    /// Whether the camera is where it rests.
    pub fn is_rest(&self) -> bool {
        [self.x, self.y, self.z, self.pan, self.tilt, self.roll]
            .iter()
            .all(|v| v.abs() <= 1e-6)
    }

    /// How the camera turns what it sees: its turn undone, no move (see
    /// `gtl/camera-turn44`, common).
    pub fn turn44(&self) -> M44 {
        mul44(
            &rotate_z44(-(self.roll as f64)),
            &mul44(&rotate_x44(self.tilt as f64), &rotate_y44(self.pan as f64)),
        )
    }
}

/// Where `camera` takes the points of the space of its board, `None` while
/// it rests: the scene as the viewer, back where the camera rests, sees it
/// from where the camera is and looks. It turns around its own place, the
/// viewer of the board at the vanishing point `vp`, `distance` px away (an
/// orthographic board, `None`, around its vanishing point). The same sums
/// as `gtl/camera-view` (common).
pub fn camera_view(camera: &Camera, vp: Point, distance: Option<f32>) -> Option<M44> {
    if camera.is_rest() {
        return None;
    }
    let (vx, vy) = (vp.x as f64, vp.y as f64);
    let d = distance.map_or(0.0, |d| d as f64);
    Some(mul44(
        &translate44(vx, vy, d),
        &mul44(
            &camera.turn44(),
            &translate44(
                -(vx + camera.x as f64),
                -(vy + camera.y as f64),
                -(d + camera.z as f64),
            ),
        ),
    ))
}

/// The share of its opacity a layer `z` px off the plane (towards the
/// viewer) keeps: `fade` (0 to 1) of it gone each 1000 px behind `focus`
/// (px, towards the viewer), none in front.
pub fn fade_share(fade: f64, focus: f64, z: f64) -> f64 {
    if z >= focus || fade <= 0.0 {
        1.0
    } else {
        (1.0 - fade.min(1.0)).powf((focus - z) / 1000.0)
    }
}

/// The blur, px, of a layer `z` px off the plane: `blur` px each 100 px off
/// `focus`, up to `MAX_DEPTH_BLUR`.
pub fn focus_blur(blur: f64, focus: f64, z: f64) -> f64 {
    (blur.max(0.0) * (z - focus).abs() / 100.0).min(MAX_DEPTH_BLUR)
}

/// How `scene` shows a layer whose middle `center` the 3D space it is in
/// takes where `m` does, seen from `eye`: those of its brightness, opacity
/// and blur that change; `None` for none. `turn` is that of the camera that
/// sees it (see `shade`). The same sums as `gtl/scene-effects` (common).
pub fn scene_effects(
    m: &M44,
    center: Point,
    eye: [f64; 3],
    scene: &Scene,
    turn: Option<&M44>,
) -> Option<SceneEffects> {
    let c = apply44(m, [center.x as f64, center.y as f64, 0.0]);
    let z = c[2];
    let shade = scene
        .light
        .and_then(|light| facing_normal(m, c, eye).map(|n| shade(&light, n, turn)))
        .unwrap_or(1.0);
    let fade = fade_share(scene.fade as f64, scene.focus as f64, z);
    let blur = focus_blur(scene.blur as f64, scene.focus as f64, z);
    let effects = SceneEffects {
        shade: if (shade - 1.0).abs() > 1e-4 {
            shade as f32
        } else {
            1.0
        },
        fade: if fade < 0.9999 { fade as f32 } else { 1.0 },
        blur: if blur > 0.01 { blur as f32 } else { 0.0 },
    };
    (effects.shade != 1.0 || effects.fade != 1.0 || effects.blur != 0.0).then_some(effects)
}

/// How far `points` are from the plane of the layer with the `corners`,
/// px, positive on the side of `eye`; `None` for a layer with no area.
fn eye_sides(corners: &[[f64; 3]; 4], points: &[[f64; 3]], eye: [f64; 3]) -> Option<Vec<f64>> {
    let c0 = corners[0];
    let n = cross3(sub3(corners[1], c0), sub3(corners[3], c0));
    let len = dot3(n, n).sqrt();
    if len <= 1e-9 {
        return None;
    }
    let side = |p: &[f64; 3]| dot3(n, sub3(*p, c0)) / len;
    let e = side(&eye);
    if e.abs() < 1e-9 {
        return None;
    }
    Some(
        points
            .iter()
            .map(|p| if e > 0.0 { side(p) } else { -side(p) })
            .collect(),
    )
}

/// A cut of a layer of a 3D space that another crosses (see
/// `split_by_plane`): the part of its plane, before its projection (as the
/// layer draws there, its transform done), on the left of the line from
/// `from` to `to` (`cross(to - from, p - from) >= 0`).
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Cut {
    pub from: [f64; 2],
    pub to: [f64; 2],
}

impl Cut {
    /// The same line, keeping the other side.
    pub fn reversed(&self) -> Cut {
        Cut {
            from: self.to,
            to: self.from,
        }
    }

    /// Whether `p` lies on the side the cut keeps.
    pub fn keeps(&self, p: [f64; 2]) -> bool {
        let (d, q) = (
            [self.to[0] - self.from[0], self.to[1] - self.from[1]],
            [p[0] - self.from[0], p[1] - self.from[1]],
        );
        d[0] * q[1] - d[1] * q[0] >= 0.0
    }

    /// What the cut keeps as a rect and the matrix that takes it to the
    /// plane: `extent` px along the line each way from the middle of the
    /// cut and as far to its side, the rect starting `inset` px off the
    /// line (a clip outsets its rect, see `apply_clip_stack_to_surfaces`).
    pub fn half_plane(&self, extent: f32, inset: f32) -> (Rect, Matrix) {
        let (dx, dy) = (self.to[0] - self.from[0], self.to[1] - self.from[1]);
        let len = dx.hypot(dy).max(1e-9);
        let (dx, dy) = ((dx / len) as f32, (dy / len) as f32);
        let (mx, my) = (
            ((self.from[0] + self.to[0]) / 2.0) as f32,
            ((self.from[1] + self.to[1]) / 2.0) as f32,
        );
        // x across the line, into the side it keeps; y along it
        let matrix = Matrix::new_all(-dy, dx, mx, dx, dy, my, 0.0, 0.0, 1.0);
        (Rect::from_ltrb(inset, -extent, extent, extent), matrix)
    }
}

/// The parts of the convex polygon `points` (of a layer of a 3D space) on
/// the side of the plane of the layer with the corners `plane` that the
/// viewer at `eye` is on and behind it, and the two points where its edges
/// cross the plane; `None` when it does not cross it (all on one side, or
/// as near the plane as `PLANE_TOLERANCE`).
#[allow(clippy::type_complexity)]
pub fn split_by_plane(
    plane: &[[f64; 3]; 4],
    points: &[[f64; 3]],
    eye: [f64; 3],
) -> Option<(Vec<[f64; 3]>, Vec<[f64; 3]>, [[f64; 3]; 2])> {
    let sides = eye_sides(plane, points, eye)?;
    if !(sides.iter().any(|v| *v > PLANE_TOLERANCE) && sides.iter().any(|v| *v < -PLANE_TOLERANCE))
    {
        return None;
    }
    let n = points.len();
    let (mut front, mut back, mut chord) = (Vec::new(), Vec::new(), Vec::new());
    for i in 0..n {
        let (p, q) = (points[i], points[(i + 1) % n]);
        let (sp, sq) = (sides[i], sides[(i + 1) % n]);
        if sp >= 0.0 {
            front.push(p);
        }
        if sp <= 0.0 {
            back.push(p);
        }
        if sp == 0.0 {
            chord.push(p);
        } else if (sp > 0.0 && sq < 0.0) || (sp < 0.0 && sq > 0.0) {
            let t = sp / (sp - sq);
            let x = [
                p[0] + (q[0] - p[0]) * t,
                p[1] + (q[1] - p[1]) * t,
                p[2] + (q[2] - p[2]) * t,
            ];
            front.push(x);
            back.push(x);
            chord.push(x);
        }
    }
    (chord.len() == 2 && front.len() >= 3 && back.len() >= 3)
        .then(|| (front, back, [chord[0], chord[1]]))
}

/// Where the point `p` of the plane of the layer with the corners
/// `corners` (in its 3D space) lies in the layer before its tilts: its
/// corners there `flat`, as `corners[k]` is `flat[k]` moved into the space
/// (the corners of a parallelogram, the move being affine). `None` for a
/// layer with no area.
pub fn plane_point(corners: &[[f64; 3]; 4], flat: &[[f64; 2]; 4], p: [f64; 3]) -> Option<[f64; 2]> {
    let (e1, e2, d) = (
        sub3(corners[1], corners[0]),
        sub3(corners[3], corners[0]),
        sub3(p, corners[0]),
    );
    let (a, b, c) = (dot3(e1, e1), dot3(e1, e2), dot3(e2, e2));
    let det = a * c - b * b;
    if det.abs() <= 1e-12 * a.max(c).max(1.0) {
        return None;
    }
    let (r1, r2) = (dot3(e1, d), dot3(e2, d));
    let (u, v) = ((c * r1 - b * r2) / det, (a * r2 - b * r1) / det);
    Some([
        flat[0][0] + u * (flat[1][0] - flat[0][0]) + v * (flat[3][0] - flat[0][0]),
        flat[0][1] + u * (flat[1][1] - flat[0][1]) + v * (flat[3][1] - flat[0][1]),
    ])
}

/// Whether the layers with the corners `a` and `b` lie in one plane.
pub fn coplanar(a: &[[f64; 3]; 4], b: &[[f64; 3]; 4]) -> bool {
    let c0 = a[0];
    let n = cross3(sub3(a[1], c0), sub3(a[3], c0));
    let len = dot3(n, n).sqrt();
    len > 1e-9
        && b.iter()
            .all(|p| (dot3(n, sub3(*p, c0)) / len).abs() < PLANE_TOLERANCE)
}

/// Whether the layer with the corners `b` shows in front of the one with
/// the corners `a`, seen from `eye`: `Some(true)` when `b` is all on the side
/// of the plane of `a` the viewer is on, or `a` all behind the plane of `b`;
/// `Some(false)` the other way round; `None` when they cross or lie in one
/// plane.
#[cfg(test)]
pub fn in_front(a: &[[f64; 3]; 4], b: &[[f64; 3]; 4], eye: [f64; 3]) -> Option<bool> {
    in_front_shown(a, a, b, b, eye)
}

/// Which of the layers with the corners `a` and `b` shows in front of the
/// other by their planes, of the parts that show (`a_shown`, `b_shown`, see
/// `visible_corners`), seen from `eye`: `(b in front, a in front)`. Both
/// for two that meet at an edge, a corner that turns to the viewer or away
/// (the front and the lid of a box): they cover nothing of each other.
pub fn fronts(
    a: &[[f64; 3]; 4],
    a_shown: &[[f64; 3]],
    b: &[[f64; 3]; 4],
    b_shown: &[[f64; 3]],
    eye: [f64; 3],
) -> (bool, bool) {
    let on_eye_side = |sides: &Option<Vec<f64>>| {
        sides.as_ref().is_some_and(|s| {
            s.iter().all(|v| *v > -PLANE_TOLERANCE) && s.iter().any(|v| *v > PLANE_TOLERANCE)
        })
    };
    let behind = |sides: &Option<Vec<f64>>| {
        sides.as_ref().is_some_and(|s| {
            s.iter().all(|v| *v < PLANE_TOLERANCE) && s.iter().any(|v| *v < -PLANE_TOLERANCE)
        })
    };
    let b_to_a = eye_sides(a, b_shown, eye);
    let a_to_b = eye_sides(b, a_shown, eye);
    (
        on_eye_side(&b_to_a) || behind(&a_to_b),
        behind(&b_to_a) || on_eye_side(&a_to_b),
    )
}

/// Whether the layer with the corners `b` shows in front of the one with
/// the parts that show (see `fronts`): `None` when their planes cross, lie
/// in one or meet at an edge.
#[cfg(test)]
pub fn in_front_shown(
    a: &[[f64; 3]; 4],
    a_shown: &[[f64; 3]],
    b: &[[f64; 3]; 4],
    b_shown: &[[f64; 3]],
    eye: [f64; 3],
) -> Option<bool> {
    match fronts(a, a_shown, b, b_shown, eye) {
        (true, false) => Some(true),
        (false, true) => Some(false),
        _ => None,
    }
}

fn get9(h: &Matrix) -> [f64; 9] {
    let mut v = [0.0f32; 9];
    h.get_9(&mut v);
    v.map(|x| x as f64)
}

/// `point` through the homography `h`, `None` where it reaches the viewer.
pub fn project_point(h: &Matrix, point: Point) -> Option<Point> {
    let m = get9(h);
    let (x, y) = (point.x as f64, point.y as f64);
    let w = m[6] * x + m[7] * y + m[8];
    if w <= MIN_W {
        return None;
    }
    Some(Point::new(
        ((m[0] * x + m[1] * y + m[2]) / w) as f32,
        ((m[3] * x + m[4] * y + m[5]) / w) as f32,
    ))
}

/// The depth factor `visible_polygon` cuts a layer at: a little nearer the
/// plane than `MIN_W`, so that every point it keeps projects.
const CLIP_W: f64 = MIN_W * 2.0;

/// The part of the convex polygon `points`, in the plane `h` maps, that
/// shows: where `h` keeps it in front of the viewer, cut along the line
/// where it comes too near (w is linear in the plane, so that line is
/// straight), as a camera cuts what passes it; empty when none of it shows.
pub fn visible_polygon(h: &Matrix, points: &[Point]) -> Vec<Point> {
    let m = get9(h);
    let w = |p: &Point| m[6] * p.x as f64 + m[7] * p.y as f64 + m[8] - CLIP_W;
    if points.iter().all(|p| w(p) > 0.0) {
        return points.to_vec();
    }
    let mut out = Vec::with_capacity(points.len() + 1);
    for (i, a) in points.iter().enumerate() {
        let b = &points[(i + 1) % points.len()];
        let (wa, wb) = (w(a), w(b));
        if wa > 0.0 {
            out.push(*a);
        }
        if (wa > 0.0) != (wb > 0.0) {
            let t = (wa / (wa - wb)) as f32;
            out.push(Point::new(a.x + (b.x - a.x) * t, a.y + (b.y - a.y) * t));
        }
    }
    out
}

/// The box around `rect` as `h` shows it: of the part that shows when it
/// reaches the viewer (see `visible_polygon`); `None` when none of it does.
pub fn project_rect(h: &Matrix, rect: &Rect) -> Option<Rect> {
    let corners = [
        Point::new(rect.left, rect.top),
        Point::new(rect.right, rect.top),
        Point::new(rect.right, rect.bottom),
        Point::new(rect.left, rect.bottom),
    ];
    let shown = visible_polygon(h, &corners);
    if shown.is_empty() {
        return None;
    }
    let mut out = Rect::new(f32::MAX, f32::MAX, f32::MIN, f32::MIN);
    for corner in shown {
        let p = project_point(h, corner)?;
        out.left = out.left.min(p.x);
        out.top = out.top.min(p.y);
        out.right = out.right.max(p.x);
        out.bottom = out.bottom.max(p.y);
    }
    Some(out)
}

/// Whether one of `points` comes too near the viewer through `h`: a layer
/// with those corners shows cut (see `visible_polygon`).
pub fn reaches_viewer_at(h: &Matrix, points: &[Point]) -> bool {
    let m = get9(h);
    points
        .iter()
        .any(|p| m[6] * p.x as f64 + m[7] * p.y as f64 + m[8] <= CLIP_W)
}

/// Whether a corner of `rect` comes too near the viewer through `h` (see
/// `reaches_viewer_at`).
#[cfg(test)]
pub fn reaches_viewer(h: &Matrix, rect: &Rect) -> bool {
    reaches_viewer_at(
        h,
        &[
            Point::new(rect.left, rect.top),
            Point::new(rect.right, rect.top),
            Point::new(rect.right, rect.bottom),
            Point::new(rect.left, rect.bottom),
        ],
    )
}

/// The part of the layer with the corners `corners` of a 3D space that
/// shows, seen from `eye` (`[x, y, distance]` of the viewer): its corners
/// cut where they come too near the viewer (as `visible_polygon` cuts its
/// plane), empty when it lies behind the viewer.
pub fn visible_corners(corners: &[[f64; 3]; 4], eye: [f64; 3]) -> Vec<[f64; 3]> {
    let d = eye[2];
    let w = |p: &[f64; 3]| 1.0 - p[2] / d - CLIP_W;
    if corners.iter().all(|p| w(p) > 0.0) {
        return corners.to_vec();
    }
    let mut out = Vec::with_capacity(5);
    for (i, a) in corners.iter().enumerate() {
        let b = &corners[(i + 1) % corners.len()];
        let (wa, wb) = (w(a), w(b));
        if wa > 0.0 {
            out.push(*a);
        }
        if (wa > 0.0) != (wb > 0.0) {
            let t = wa / (wa - wb);
            out.push([
                a[0] + (b[0] - a[0]) * t,
                a[1] + (b[1] - a[1]) * t,
                a[2] + (b[2] - a[2]) * t,
            ]);
        }
    }
    out
}

/// The box, on the board, the points `points` of a 3D space show in (the
/// part of a layer that shows, see `visible_corners`), seen from `eye`
/// (`[x, y, distance]` of the viewer): `[left, top, right, bottom]`; empty
/// (inverted, meeting none) without points. The sort takes the box of what
/// shows of the layer on the board instead (see `screen_polygon`).
#[cfg(test)]
pub fn screen_box(points: &[[f64; 3]], eye: [f64; 3]) -> [f64; 4] {
    let [vx, vy, d] = eye;
    let mut out = [f64::MAX, f64::MAX, f64::MIN, f64::MIN];
    for [x, y, z] in points {
        let w = (1.0 - z / d).max(CLIP_W);
        let (sx, sy) = (vx + (x - vx) / w, vy + (y - vy) / w);
        out = [
            out[0].min(sx),
            out[1].min(sy),
            out[2].max(sx),
            out[3].max(sy),
        ];
    }
    out
}

/// Where the points `points` of a 3D space show on the board, seen from `eye`
/// (as `screen_box` takes them): the part of a layer that shows (see
/// `visible_corners`) as a polygon of the board, convex as the layer is.
pub fn screen_polygon(points: &[[f64; 3]], eye: [f64; 3]) -> Vec<[f64; 2]> {
    let [vx, vy, d] = eye;
    points
        .iter()
        .map(|[x, y, z]| {
            let w = (1.0 - z / d).max(CLIP_W);
            [vx + (x - vx) / w, vy + (y - vy) / w]
        })
        .collect()
}

/// The part of the convex polygon `polygon` inside the convex polygon
/// `clip` (Sutherland–Hodgman), as convex: empty when none of it is.
pub fn clip_polygon(polygon: &[[f64; 2]], clip: &[[f64; 2]]) -> Vec<[f64; 2]> {
    let n = clip.len();
    let orientation: f64 = (0..n)
        .map(|i| {
            let (a, b) = (clip[i], clip[(i + 1) % n]);
            a[0] * b[1] - b[0] * a[1]
        })
        .sum();
    let sign = if orientation < 0.0 { -1.0 } else { 1.0 };
    let mut out = polygon.to_vec();
    for i in 0..n {
        if out.is_empty() {
            break;
        }
        let (a, b) = (clip[i], clip[(i + 1) % n]);
        let side =
            |p: [f64; 2]| sign * ((b[0] - a[0]) * (p[1] - a[1]) - (b[1] - a[1]) * (p[0] - a[0]));
        let input = std::mem::take(&mut out);
        for k in 0..input.len() {
            let (p, q) = (input[k], input[(k + 1) % input.len()]);
            let (sp, sq) = (side(p), side(q));
            if sq >= 0.0 {
                if sp < 0.0 {
                    let t = sp / (sp - sq);
                    out.push([p[0] + t * (q[0] - p[0]), p[1] + t * (q[1] - p[1])]);
                }
                out.push(q);
            } else if sp >= 0.0 {
                let t = sp / (sp - sq);
                out.push([p[0] + t * (q[0] - p[0]), p[1] + t * (q[1] - p[1])]);
            }
        }
    }
    out
}

/// The box of `polygon`, `[left, top, right, bottom]`; empty (inverted,
/// meeting none) without points.
pub fn polygon_box(polygon: &[[f64; 2]]) -> [f64; 4] {
    polygon
        .iter()
        .fold([f64::MAX, f64::MAX, f64::MIN, f64::MIN], |b, p| {
            [
                b[0].min(p[0]),
                b[1].min(p[1]),
                b[2].max(p[0]),
                b[3].max(p[1]),
            ]
        })
}

/// How far, px, two layers have to cover each other on the screen to need
/// an order: layers that only touch need none.
const COVER_TOLERANCE: f64 = 0.1;

/// Whether an edge of `edges_of` parts the polygons `a` and `b`.
fn parts(edges_of: &[[f64; 2]], a: &[[f64; 2]], b: &[[f64; 2]]) -> bool {
    let n = edges_of.len();
    (0..n).any(|i| {
        let (p, q) = (edges_of[i], edges_of[(i + 1) % n]);
        let (nx, ny) = (q[1] - p[1], p[0] - q[0]);
        let len = nx.hypot(ny);
        if len <= 1e-9 {
            return false;
        }
        let range = |pts: &[[f64; 2]]| {
            pts.iter().fold((f64::MAX, f64::MIN), |(lo, hi), p| {
                let v = (nx * p[0] + ny * p[1]) / len;
                (lo.min(v), hi.max(v))
            })
        };
        let ((alo, ahi), (blo, bhi)) = (range(a), range(b));
        ahi <= blo + COVER_TOLERANCE || bhi <= alo + COVER_TOLERANCE
    })
}

/// Whether the convex polygons `a` and `b` of the board cover each other
/// (by more than `COVER_TOLERANCE`): no edge of either parts them.
pub fn polygons_meet(a: &[[f64; 2]], b: &[[f64; 2]]) -> bool {
    a.len() >= 3 && b.len() >= 3 && !parts(a, a, b) && !parts(b, a, b)
}

/// Each two of `boxes` (`[left, top, right, bottom]`) whose spans across
/// meet, as `f(i, j)`: a sweep from the left, so that many boxes apart
/// cost little.
pub fn sweep_pairs(boxes: &[[f64; 4]], mut f: impl FnMut(usize, usize)) {
    use std::cmp::Ordering;
    let mut by_left: Vec<usize> = (0..boxes.len()).collect();
    by_left.sort_by(|a, b| {
        boxes[*a][0]
            .partial_cmp(&boxes[*b][0])
            .unwrap_or(Ordering::Equal)
    });
    for (k, &i) in by_left.iter().enumerate() {
        let right = boxes[i][2];
        for &j in &by_left[k + 1..] {
            if boxes[j][0] > right {
                break;
            }
            f(i, j);
        }
    }
}

/// The `n` layers of a 3D space, by their indices from the back, in the
/// order they draw, back first: of each two whose boxes (`bounds`) meet and
/// that cover each other (`overlaps`), the one `before` says first (`None`:
/// they need none); the others need no order. Those orders sort them (Kahn's), the lowest index
/// first of those free to draw, so that layers that need none keep theirs.
/// Where the orders go round in a circle (a strongly connected part, see
/// `circles`), its layers draw together, furthest back first (`depth`, then
/// the lowest index): every order between layers in no circle together
/// holds. Only pairs whose boxes meet are compared: a sweep over the boxes
/// from the left.
pub fn sorted_by_constraints(
    n: usize,
    bounds: impl Fn(usize) -> [f64; 4],
    overlaps: impl Fn(usize, usize) -> bool,
    before: impl Fn(usize, usize) -> Option<bool>,
    depth: impl Fn(usize) -> f64,
) -> Vec<usize> {
    use std::cmp::{Ordering, Reverse};
    use std::collections::BinaryHeap;

    let boxes: Vec<[f64; 4]> = (0..n).map(&bounds).collect();
    let mut after: Vec<Vec<usize>> = vec![Vec::new(); n];
    sweep_pairs(&boxes, |i, j| {
        if !overlaps(i, j) {
            return;
        }
        match before(i, j) {
            Some(true) => after[i].push(j),
            Some(false) => after[j].push(i),
            None => {}
        }
    });
    // the circles of orders: layers that each wait for the others
    let (comp_of, mut comps) = circles(&after);
    let mut comp_after: Vec<Vec<usize>> = vec![Vec::new(); comps.len()];
    let mut comp_incoming = vec![0usize; comps.len()];
    for (a, next) in after.iter().enumerate() {
        for &b in next {
            let (ca, cb) = (comp_of[a], comp_of[b]);
            if ca != cb {
                comp_after[ca].push(cb);
                comp_incoming[cb] += 1;
            }
        }
    }
    // in a circle, furthest back first
    for comp in comps.iter_mut() {
        comp.sort_by(|a, b| {
            depth(*a)
                .partial_cmp(&depth(*b))
                .unwrap_or(Ordering::Equal)
                .then(a.cmp(b))
        });
    }
    let lowest: Vec<usize> = comps
        .iter()
        .map(|c| *c.iter().min().expect("a layer"))
        .collect();
    let mut ready: BinaryHeap<Reverse<(usize, usize)>> = (0..comps.len())
        .filter(|c| comp_incoming[*c] == 0)
        .map(|c| Reverse((lowest[c], c)))
        .collect();
    let mut order = Vec::with_capacity(n);
    while let Some(Reverse((_, c))) = ready.pop() {
        order.extend_from_slice(&comps[c]);
        for &d in &comp_after[c] {
            comp_incoming[d] -= 1;
            if comp_incoming[d] == 0 {
                ready.push(Reverse((lowest[d], d)));
            }
        }
    }
    order
}

/// The strongly connected parts of the graph `after` (the nodes each node
/// comes before): `(part of each node, the nodes of each part)`, by
/// Kosaraju's two walks, without recursion.
fn circles(after: &[Vec<usize>]) -> (Vec<usize>, Vec<Vec<usize>>) {
    let n = after.len();
    // the nodes by the time their walk ends
    let mut finished = Vec::with_capacity(n);
    let mut seen = vec![false; n];
    for start in 0..n {
        if seen[start] {
            continue;
        }
        seen[start] = true;
        let mut stack = vec![(start, 0usize)];
        while let Some((node, next)) = stack.pop() {
            if next < after[node].len() {
                stack.push((node, next + 1));
                let child = after[node][next];
                if !seen[child] {
                    seen[child] = true;
                    stack.push((child, 0));
                }
            } else {
                finished.push(node);
            }
        }
    }
    let mut before: Vec<Vec<usize>> = vec![Vec::new(); n];
    for (a, next) in after.iter().enumerate() {
        for &b in next {
            before[b].push(a);
        }
    }
    let mut comp_of = vec![usize::MAX; n];
    let mut comps: Vec<Vec<usize>> = Vec::new();
    for &start in finished.iter().rev() {
        if comp_of[start] != usize::MAX {
            continue;
        }
        let c = comps.len();
        let mut comp = Vec::new();
        let mut stack = vec![start];
        comp_of[start] = c;
        while let Some(node) = stack.pop() {
            comp.push(node);
            for &prev in &before[node] {
                if comp_of[prev] == usize::MAX {
                    comp_of[prev] = c;
                    stack.push(prev);
                }
            }
        }
        comps.push(comp);
    }
    (comp_of, comps)
}

/// Whether a layer drawn through `h` shows its back: `h` turns it over. A
/// flip in the plane is no back.
pub fn back_facing(h: &Matrix) -> bool {
    let [a, b, c, d, e, f, g, hh, i] = get9(h);
    a * (e * i - f * hh) - b * (d * i - f * g) + c * (d * hh - e * g) < 0.0
}

fn rotate_z44(deg: f64) -> M44 {
    let (s, c) = deg.to_radians().sin_cos();
    [
        c, -s, 0.0, 0.0, //
        s, c, 0.0, 0.0, //
        0.0, 0.0, 1.0, 0.0, //
        0.0, 0.0, 0.0, 1.0,
    ]
}

fn scale44(x: f64, y: f64) -> M44 {
    [
        x, 0.0, 0.0, 0.0, //
        0.0, y, 0.0, 0.0, //
        0.0, 0.0, 1.0, 0.0, //
        0.0, 0.0, 0.0, 1.0,
    ]
}

/// The matrix a unit of a text is drawn through after the text (Penpot
/// Motion, see `shapes::text_units`), its box centred at `center`: moved
/// by `offset`, turned by `rotation` degrees and in 3D by `tilt` (degrees
/// about X and Y) and scaled by `scale`, seen from `distance` px in front
/// of its centre. As CSS draws a unit, `perspective() translate() rotate()
/// rotateX() rotateY() scale()` about its centre, flat in the plane of the
/// text: CSS can not see the units, nested in the text, with the vanishing
/// point of the board.
pub fn unit_matrix(
    center: Point,
    offset: (f32, f32),
    rotation: f32,
    tilt: (f32, f32),
    scale: (f32, f32),
    distance: f32,
) -> Matrix {
    let (cx, cy) = (center.x as f64, center.y as f64);
    let local = [
        translate44(offset.0 as f64, offset.1 as f64, 0.0),
        rotate_z44(rotation as f64),
        rotation44(tilt.0 as f64, tilt.1 as f64),
        scale44(scale.0 as f64, scale.1 as f64),
    ]
    .iter()
    .fold(perspective44(distance.max(1.0) as f64), |acc, m| {
        mul44(&acc, m)
    });
    restrict(&about44(&local, [cx, cy, 0.0]))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn close3(a: [f64; 3], b: [f64; 3]) -> bool {
        (0..3).all(|i| (a[i] - b[i]).abs() < 1e-6)
    }

    fn camera(x: f32, y: f32, z: f32, pan: f32, tilt: f32, roll: f32) -> Camera {
        Camera {
            x,
            y,
            z,
            pan,
            tilt,
            roll,
        }
    }

    /// The corners of a card of 200 × 100 at (100, 150) in the space of a
    /// viewer at 800 px, turned about Y by `ry` around its middle (the
    /// corners `tilt_matrix` takes it to, without the projection).
    fn card(ry: f64) -> [[f64; 3]; 4] {
        let (c, s) = (ry.to_radians().cos(), ry.to_radians().sin());
        [
            [100.0, 150.0],
            [300.0, 150.0],
            [300.0, 250.0],
            [100.0, 250.0],
        ]
        .map(|[x, y]| {
            let dx = x - 200.0;
            [200.0 + dx * c, y, dx * s]
        })
    }

    const FLAT_CARD: [[f64; 2]; 4] = [
        [100.0, 150.0],
        [300.0, 150.0],
        [300.0, 250.0],
        [100.0, 250.0],
    ];

    #[test]
    fn a_plane_cuts_a_card_that_crosses_it_where_they_meet() {
        let eye = [200.0, 200.0, 800.0];
        let (a, b) = (card(40.0), card(-40.0));
        let (front, back, chord) = split_by_plane(&a, &b, eye).expect("they cross");
        for p in chord {
            assert!(
                (p[0] - 200.0).abs() < 1e-9 && p[2].abs() < 1e-9,
                "on both: {p:?}"
            );
        }
        let sides = |points: &[[f64; 3]]| eye_sides(&a, points, eye).expect("a plane");
        assert!(sides(&front).iter().all(|v| *v >= -1e-9), "in front of a");
        assert!(sides(&back).iter().all(|v| *v <= 1e-9), "behind a");
        assert!(
            split_by_plane(&a, &card(40.0), eye).is_none(),
            "nor one in its plane"
        );
        let apart = card(-40.0).map(|[x, y, z]| [x, y, z + 400.0]);
        assert!(
            split_by_plane(&a, &apart, eye).is_none(),
            "nor one all in front"
        );
    }

    #[test]
    fn a_point_of_a_turned_card_lies_where_it_was_before_its_tilt() {
        let corners = card(-35.0);
        for k in 0..4 {
            let p = plane_point(&corners, &FLAT_CARD, corners[k]).expect("a card");
            assert!((p[0] - FLAT_CARD[k][0]).abs() < 1e-9 && (p[1] - FLAT_CARD[k][1]).abs() < 1e-9);
        }
        let middle = [200.0, 200.0, 0.0];
        let p = plane_point(&corners, &FLAT_CARD, middle).expect("a card");
        assert!((p[0] - 200.0).abs() < 1e-9 && (p[1] - 200.0).abs() < 1e-9);
        assert!(
            plane_point(&[[0.0; 3]; 4], &FLAT_CARD, middle).is_none(),
            "no area"
        );
    }

    #[test]
    fn a_cut_keeps_one_side_of_its_line_as_a_rect() {
        let cut = Cut {
            from: [200.0, 100.0],
            to: [200.0, 300.0],
        };
        assert!(cut.keeps([150.0, 200.0]) != cut.keeps([250.0, 200.0]));
        assert!(cut.keeps([200.0, 500.0]), "the line itself");
        let (rect, matrix) = cut.half_plane(1000.0, 0.5);
        let inside = matrix.map_point((rect.center_x(), rect.center_y()));
        assert!(cut.keeps([inside.x as f64, inside.y as f64]));
        assert!(!cut.reversed().keeps([inside.x as f64, inside.y as f64]));
        let edge = matrix.map_point((rect.left, 0.0));
        assert!(
            ((edge.x - 200.0).abs() - 0.5).abs() < 1e-4,
            "half a pixel in: {edge:?}"
        );
    }

    #[test]
    fn polygons_cover_each_other_or_not() {
        let square = |x: f64, y: f64| [[x, y], [x + 10.0, y], [x + 10.0, y + 10.0], [x, y + 10.0]];
        assert!(polygons_meet(&square(0.0, 0.0), &square(5.0, 5.0)));
        assert!(
            !polygons_meet(&square(0.0, 0.0), &square(10.0, 0.0)),
            "touching"
        );
        assert!(!polygons_meet(&square(0.0, 0.0), &square(20.0, 0.0)));
        // their boxes meet, a diagonal parts them
        let a = [[0.0, 0.0], [10.0, 0.0], [0.0, 10.0]];
        let b = [[10.0, 2.0], [10.0, 10.0], [2.0, 10.0]];
        assert!(!polygons_meet(&a, &b));
        assert!(!polygons_meet(&a, &[]), "nothing shows");
    }

    #[test]
    fn a_polygon_clips_to_a_box() {
        let clip = [[0.0, 0.0], [10.0, 0.0], [10.0, 10.0], [0.0, 10.0]];
        let inside = clip_polygon(&[[-5.0, 2.0], [5.0, 2.0], [5.0, 8.0], [-5.0, 8.0]], &clip);
        assert_eq!(polygon_box(&inside), [0.0, 2.0, 5.0, 8.0]);
        assert!(clip_polygon(&[[20.0, 0.0], [30.0, 0.0], [30.0, 5.0]], &clip).is_empty());
        // either way round
        let turned: Vec<[f64; 2]> = clip.iter().rev().copied().collect();
        assert_eq!(
            polygon_box(&clip_polygon(
                &[[-5.0, 2.0], [5.0, 2.0], [5.0, 8.0]],
                &turned
            )),
            [0.0, 2.0, 5.0, 8.0]
        );
    }

    #[test]
    fn a_camera_at_rest_sees_nothing_else() {
        let vp = Point::new(640.0, 360.0);
        assert_eq!(camera_view(&Camera::default(), vp, Some(760.0)), None);
        assert!(camera_view(&camera(0.0, 0.0, -1.0, 0.0, 0.0, 0.0), vp, Some(760.0)).is_some());
    }

    #[test]
    fn a_camera_walks_and_turns_around_the_viewer() {
        // as the two nested 3D groups of the aisle demo did: W(p) = Ry(pan) (p + (0, 0, s) - e) + e
        let (vp, d, s, pan) = (Point::new(640.0, 360.0), 760.0, 1000.0, -55.0);
        let v = camera_view(
            &camera(0.0, 0.0, -s as f32, pan as f32, 0.0, 0.0),
            vp,
            Some(d as f32),
        )
        .expect("moves");
        let e = [640.0, 360.0, d];
        for p in [
            [100.0, 200.0, 0.0],
            [377.0, 300.0, -424.0],
            [900.0, 781.0, 50.0],
        ] {
            let q = sub3([p[0], p[1], p[2] + s], e);
            let r = apply44(&rotate_y44(pan), q);
            let rig = [r[0] + e[0], r[1] + e[1], r[2] + e[2]];
            assert!(
                close3(apply44(&v, p), rig),
                "{:?} vs {rig:?}",
                apply44(&v, p)
            );
        }
    }

    #[test]
    fn a_camera_moves_pans_tilts_and_rolls_as_named() {
        let (vp, d) = (Point::new(500.0, 400.0), 1000.0_f64);
        let seen = |c: Camera, p: [f64; 3]| {
            apply44(&camera_view(&c, vp, Some(d as f32)).expect("moves"), p)
        };
        // moved 100 px right, the scene shows 100 px to the left
        assert!(close3(
            seen(camera(100.0, 0.0, 0.0, 0.0, 0.0, 0.0), [500.0, 400.0, 0.0]),
            [400.0, 400.0, 0.0]
        ));
        // 500 px in (z towards the viewer), the plane comes 500 px nearer
        assert!(close3(
            seen(camera(0.0, 0.0, -500.0, 0.0, 0.0, 0.0), [500.0, 400.0, 0.0]),
            [500.0, 400.0, 500.0]
        ));
        // turned right by 90°, what was to the right of the viewer is ahead of it
        let right = seen(camera(0.0, 0.0, 0.0, 90.0, 0.0, 0.0), [600.0, 400.0, d]);
        assert!(close3(right, [500.0, 400.0, d - 100.0]), "{right:?}");
        // tilted up by 90°, what was above the viewer (y up is negative) is ahead
        let up = seen(camera(0.0, 0.0, 0.0, 0.0, 90.0, 0.0), [500.0, 300.0, d]);
        assert!(close3(up, [500.0, 400.0, d - 100.0]), "{up:?}");
        // rolled clockwise by 90°, what was to the right shows above
        let rolled = seen(camera(0.0, 0.0, 0.0, 0.0, 0.0, 90.0), [600.0, 400.0, 0.0]);
        assert!(close3(rolled, [500.0, 300.0, 0.0]), "{rolled:?}");
    }

    #[test]
    fn an_orthographic_camera_turns_around_its_vanishing_point() {
        let vp = Point::new(500.0, 400.0);
        let v = camera_view(&camera(0.0, 0.0, 0.0, 90.0, 0.0, 0.0), vp, None).expect("moves");
        assert!(close3(
            apply44(&v, [500.0, 400.0, 0.0]),
            [500.0, 400.0, 0.0]
        ));
        assert!(close3(
            apply44(&v, [600.0, 400.0, 0.0]),
            [500.0, 400.0, -100.0]
        ));
    }

    #[test]
    fn the_light_stays_in_the_scene_as_the_camera_turns() {
        let light = Light {
            angle: 0.0,
            height: 25.0,
            ambient: 0.6,
        };
        let turn = camera(0.0, 0.0, 0.0, -55.0, 10.0, 5.0).turn44();
        for n in [[1.0, 0.0, 0.0], [0.0, -1.0, 0.0], [0.0, 0.0, 1.0]] {
            let still = shade(&light, n, None);
            let turned = shade(&light, apply44(&turn, n), Some(&turn));
            assert!((still - turned).abs() < 1e-9, "{n:?}: {still} vs {turned}");
        }
    }

    // The corners Chromium's DOMMatrix gives for the same CSS (the same
    // literals are in `common_tests/geom_tilt_test.cljc`).

    fn corners(h: &Matrix, x: f32, y: f32, w: f32, hh: f32) -> Vec<(f32, f32)> {
        [(x, y), (x + w, y), (x + w, y + hh), (x, y + hh)]
            .iter()
            .map(|&(px, py)| {
                let p = project_point(h, Point::new(px, py)).expect("shows");
                (p.x, p.y)
            })
            .collect()
    }

    fn assert_corners(expected: &[(f64, f64)], actual: &[(f32, f32)]) {
        for ((ex, ey), (ax, ay)) in expected.iter().zip(actual) {
            assert!(
                (*ex - *ax as f64).abs() < 0.01 && (*ey - *ay as f64).abs() < 0.01,
                "expected {expected:?}, got {actual:?}"
            );
        }
    }

    fn rect_tilt(rx: f32, ry: f32) -> Matrix {
        let selrect = Rect::from_xywh(100.0, 150.0, 200.0, 100.0);
        tilt_matrix(
            &selrect,
            &Matrix::default(),
            &Tilt::new(rx, ry),
            1000.0,
            Point::new(200.0, 200.0),
        )
        .unwrap()
    }

    #[test]
    fn a_flat_tilt_draws_nothing_else() {
        let selrect = Rect::from_xywh(0.0, 0.0, 10.0, 10.0);
        assert!(tilt_matrix(
            &selrect,
            &Matrix::default(),
            &Tilt::new(0.0, 0.0),
            1000.0,
            Point::new(0.0, 0.0)
        )
        .is_none());
    }

    #[test]
    fn a_tilt_shows_as_css_draws_it() {
        assert_corners(
            &[
                (145.2593178650658, 145.25931786506578),
                (246.014985371363, 153.98501462863697),
                (246.014985371363, 246.01498537136305),
                (145.2593178650658, 254.74068213493425),
            ],
            &corners(&rect_tilt(0.0, 60.0), 100.0, 150.0, 200.0, 100.0),
        );
        assert_corners(
            &[
                (102.43902439024389, 157.75485835197856),
                (297.56097560975604, 157.75485835197856),
                (302.56410256410254, 244.41155916843272),
                (97.43589743589743, 244.41155916843272),
            ],
            &corners(&rect_tilt(30.0, 0.0), 100.0, 150.0, 200.0, 100.0),
        );
        assert_corners(
            &[
                (114.9553614615924, 130.8534770133438),
                (276.48481601970104, 174.44708427275793),
                (279.007907225437, 264.2382890559766),
                (111.82436407334525, 229.4587175766942),
            ],
            &corners(&rect_tilt(20.0, 35.0), 100.0, 150.0, 200.0, 100.0),
        );
    }

    #[test]
    fn the_tilt_turns_in_the_axes_of_a_turned_layer() {
        let selrect = Rect::from_xywh(100.0, 150.0, 200.0, 100.0);
        let mut turn = Matrix::rotate_deg(30.0);
        turn.post_translate((200.0, 200.0));
        turn.pre_translate((-200.0, -200.0));
        let h = tilt_matrix(
            &selrect,
            &turn,
            &Tilt::new(45.0, 0.0),
            1000.0,
            Point::new(200.0, 200.0),
        )
        .unwrap();
        // the corners of the turned box, through its tilt
        let mut pts = [
            Point::new(100.0, 150.0),
            Point::new(300.0, 150.0),
            Point::new(300.0, 250.0),
            Point::new(100.0, 250.0),
        ];
        turn.map_points_inplace(&mut pts);
        let actual: Vec<(f32, f32)> = pts
            .iter()
            .map(|p| {
                let q = project_point(&h, *p).unwrap();
                (q.x, q.y)
            })
            .collect();
        assert_corners(
            &[
                (133.42877730132543, 122.13434485397467),
                (300.7192467881137, 218.71954244503078),
                (271.4510468358039, 283.5733872265198),
                (91.89780016361794, 179.90827192646196),
            ],
            &actual,
        );
    }

    #[test]
    fn a_door_turns_around_its_hinge() {
        let selrect = Rect::from_xywh(100.0, 150.0, 200.0, 100.0);
        let tilt = Tilt {
            rotate_x: 0.0,
            rotate_y: 50.0,
            pivot: (0.0, 0.5),
            rest: (0.0, 0.0),
            origin: (0.5, 0.5),
        };
        let h = tilt_matrix(
            &selrect,
            &Matrix::default(),
            &tilt,
            1000.0,
            Point::new(200.0, 200.0),
        )
        .unwrap();
        assert_corners(
            &[
                (100.0, 150.0),
                (224.7635291567927, 156.64272059187087),
                (224.7635291567927, 243.35727940812916),
                (100.0, 250.0),
            ],
            &corners(&h, 100.0, 150.0, 200.0, 100.0),
        );
    }

    #[test]
    fn at_its_rest_values_a_layer_shows_as_it_rests_whatever_its_pivot() {
        let selrect = Rect::from_xywh(100.0, 150.0, 200.0, 100.0);
        let rest = [
            (108.83943118058538, 147.3684210526316),
            (282.47860988423224, 152.38095238095238),
            (282.47860988423224, 247.61904761904762),
            (108.83943118058538, 252.63157894736844),
        ];
        for pivot in [(0.5, 0.5), (0.0, 0.5), (1.0, 0.0)] {
            let tilt = Tilt {
                rotate_x: 0.0,
                rotate_y: 30.0,
                pivot,
                rest: (0.0, 30.0),
                origin: (0.5, 0.5),
            };
            let h = tilt_matrix(
                &selrect,
                &Matrix::default(),
                &tilt,
                1000.0,
                Point::new(200.0, 200.0),
            )
            .unwrap();
            assert_corners(&rest, &corners(&h, 100.0, 150.0, 200.0, 100.0));
        }
    }

    #[test]
    fn a_layer_tilts_about_its_origin() {
        let selrect = Rect::from_xywh(100.0, 150.0, 200.0, 100.0);
        let door = [
            (100.0, 150.0),
            (224.7635291567927, 156.64272059187087),
            (224.7635291567927, 243.35727940812916),
            (100.0, 250.0),
        ];
        // at rest about its hinge, and played about any pivot from there
        for pivot in [(0.0, 0.5), (0.5, 0.5), (1.0, 0.0)] {
            let tilt = Tilt {
                rotate_x: 0.0,
                rotate_y: 50.0,
                pivot,
                rest: (0.0, 50.0),
                origin: (0.0, 0.5),
            };
            let h = tilt_matrix(
                &selrect,
                &Matrix::default(),
                &tilt,
                1000.0,
                Point::new(200.0, 200.0),
            )
            .unwrap();
            assert_corners(&door, &corners(&h, 100.0, 150.0, 200.0, 100.0));
        }
    }

    #[test]
    fn a_tilted_group_tilts_what_it_holds() {
        let group = tilt_matrix(
            &Rect::from_xywh(50.0, 50.0, 300.0, 300.0),
            &Matrix::default(),
            &Tilt::new(20.0, 0.0),
            1000.0,
            Point::new(200.0, 200.0),
        )
        .unwrap();
        let own = rect_tilt(0.0, 40.0);
        let h = Matrix::concat(&group, &own);
        assert_corners(
            &[
                (119.60258629812793, 150.68898608655059),
                (270.8395390492815, 156.55122055748268),
                (273.1532388209567, 244.86786590785678),
                (116.60923452951954, 251.14695867725789),
            ],
            &corners(&h, 100.0, 150.0, 200.0, 100.0),
        );
    }

    #[test]
    fn back_faces() {
        let at_vp = |ry: f32| {
            let selrect = Rect::from_xywh(150.0, 150.0, 100.0, 100.0);
            back_facing(
                &tilt_matrix(
                    &selrect,
                    &Matrix::default(),
                    &Tilt::new(0.0, ry),
                    1000.0,
                    Point::new(200.0, 200.0),
                )
                .unwrap(),
            )
        };
        assert!(!at_vp(89.0));
        assert!(at_vp(91.0));

        // 500 px right of the vanishing point it turns over before 65
        let off = |ry: f32| {
            let selrect = Rect::from_xywh(1050.0, 150.0, 100.0, 100.0);
            back_facing(
                &tilt_matrix(
                    &selrect,
                    &Matrix::default(),
                    &Tilt::new(0.0, ry),
                    1000.0,
                    Point::new(600.0, 200.0),
                )
                .unwrap(),
            )
        };
        assert!(!off(60.0));
        assert!(off(65.0));
    }

    #[test]
    fn the_vanishing_point_moves_the_projection() {
        // `perspective-origin: 25% 75%` of a board 1200 x 400
        let selrect = Rect::from_xywh(1050.0, 150.0, 100.0, 100.0);
        let h = tilt_matrix(
            &selrect,
            &Matrix::default(),
            &Tilt::new(0.0, 70.0),
            1000.0,
            Point::new(300.0, 300.0),
        )
        .unwrap();
        assert_corners(
            &[
                (1121.4967127838604, 142.60484679950116),
                (1080.4326662896508, 156.7314213093065),
                (1080.4326662896508, 252.24380710310214),
                (1121.4967127838604, 247.53494893316704),
            ],
            &corners(&h, 1050.0, 150.0, 100.0, 100.0),
        );
    }

    #[test]
    fn planes_tell_which_layer_is_in_front() {
        let at = |z: f64| {
            [
                [0.0, 0.0, z],
                [10.0, 0.0, z],
                [10.0, 10.0, z],
                [0.0, 10.0, z],
            ]
        };
        let eye = [5.0, 5.0, 1000.0];
        assert_eq!(in_front(&at(0.0), &at(10.0), eye), Some(true));
        assert_eq!(in_front(&at(10.0), &at(0.0), eye), Some(false));
        assert_eq!(in_front(&at(0.0), &at(0.0), eye), None);
        assert!(coplanar(&at(0.0), &at(0.0)));
        assert!(!coplanar(&at(0.0), &at(10.0)));
    }

    #[test]
    fn a_layer_that_reaches_the_viewer_shows_what_is_in_front_of_it() {
        // a floor turned away along the depth, as long as its near end
        // passes the viewer: cut there, as a camera cuts it
        let selrect = Rect::from_xywh(-1800.0, 150.0, 4000.0, 100.0);
        let h = tilt_matrix(
            &selrect,
            &Matrix::default(),
            &Tilt::new(0.0, 89.0),
            1000.0,
            Point::new(200.0, 200.0),
        )
        .unwrap();
        assert!(reaches_viewer(&h, &selrect));
        let shown = project_rect(&h, &selrect).expect("its far part shows");
        assert!(shown.right > 200.0, "it runs off to the side it comes from");
        let corners = [
            Point::new(selrect.left, selrect.top),
            Point::new(selrect.right, selrect.top),
            Point::new(selrect.right, selrect.bottom),
            Point::new(selrect.left, selrect.bottom),
        ];
        let cut = visible_polygon(&h, &corners);
        assert_eq!(cut.len(), 4, "cut along one line");
        assert!(
            cut.iter().all(|p| project_point(&h, *p).is_some()),
            "all of it projects"
        );
    }

    #[test]
    fn a_layer_wholly_behind_the_viewer_does_not_show() {
        // moved 3000 px towards a viewer 1000 px away
        let selrect = Rect::from_xywh(100.0, 150.0, 200.0, 100.0);
        let m = model44(&selrect, &Matrix::default(), None, 3000.0).expect("moves");
        let h = seen(&m, 1000.0, Point::new(200.0, 200.0));
        assert!(project_rect(&h, &selrect).is_none());
    }

    #[test]
    fn what_shows_of_a_layer_past_the_viewer_is_cut_there() {
        let eye = [0.0, 0.0, 1000.0];
        // from 500 to 1500 px towards a viewer 1000 px away
        let across = [
            [0.0, 0.0, 500.0],
            [10.0, 0.0, 1500.0],
            [10.0, 10.0, 1500.0],
            [0.0, 10.0, 500.0],
        ];
        let shown = visible_corners(&across, eye);
        assert_eq!(shown.len(), 4);
        assert!(shown.iter().all(|p| p[2] < 1000.0 * (1.0 - CLIP_W) + 1e-6));
        let behind = across.map(|[x, y, _]| [x, y, 2000.0]);
        assert!(visible_corners(&behind, eye).is_empty());
        let box_ = screen_box(&[], eye);
        assert!(box_[0] > box_[2], "nothing shows: a box that meets none");
    }

    #[test]
    fn a_layer_behind_the_viewer_orders_nothing_in_front_of_it() {
        // a wall in front, at 100, and a card behind the viewer but over it
        // on the screen were it drawn: what does not show meets nothing
        let eye = [5.0, 5.0, 1000.0];
        let wall = [
            [0.0, 0.0, 100.0],
            [10.0, 0.0, 100.0],
            [10.0, 10.0, 100.0],
            [0.0, 10.0, 100.0],
        ];
        let card = wall.map(|[x, y, _]| [x, y, 1200.0]);
        assert_eq!(in_front(&wall, &card, eye), None, "the viewer between them");
        assert!(visible_corners(&card, eye).is_empty());
        let boxes = [
            screen_box(&visible_corners(&wall, eye), eye),
            screen_box(&visible_corners(&card, eye), eye),
        ];
        let meet =
            |a: [f64; 4], b: [f64; 4]| a[0] <= b[2] && b[0] <= a[2] && a[1] <= b[3] && b[1] <= a[3];
        assert!(!meet(boxes[0], boxes[1]), "so no order between them");
    }

    #[test]
    fn the_box_a_layer_shows_in_is_seen_from_the_viewer() {
        let flat = [
            [0.0, 0.0, 0.0],
            [10.0, 0.0, 0.0],
            [10.0, 10.0, 0.0],
            [0.0, 10.0, 0.0],
        ];
        assert_eq!(
            screen_box(&flat, [5.0, 5.0, 1000.0]),
            [0.0, 0.0, 10.0, 10.0]
        );
        // half way to the viewer, twice as large about the vanishing point
        let near = flat.map(|[x, y, _]| [x, y, 500.0]);
        assert_eq!(
            screen_box(&near, [5.0, 5.0, 1000.0]),
            [-5.0, -5.0, 15.0, 15.0]
        );
        // past it, only what shows of it (see `visible_corners`): nothing
        let past = flat.map(|[x, y, _]| [x, y, 1500.0]);
        let shown = screen_box(
            &visible_corners(&past, [5.0, 5.0, 1000.0]),
            [5.0, 5.0, 1000.0],
        );
        assert!(shown[0] > shown[2]);
    }

    fn sorted(
        boxes: &[[f64; 4]],
        before: impl Fn(usize, usize) -> bool,
        depth: &[f64],
    ) -> Vec<usize> {
        let before = |i, j| Some(before(i, j));
        let meet =
            |a: [f64; 4], b: [f64; 4]| a[0] <= b[2] && b[0] <= a[2] && a[1] <= b[3] && b[1] <= a[3];
        sorted_by_constraints(
            boxes.len(),
            |i| boxes[i],
            |i, j| meet(boxes[i], boxes[j]),
            before,
            |i| depth[i],
        )
    }

    #[test]
    fn layers_that_cover_each_other_draw_the_one_behind_first() {
        let all = [0.0, 0.0, 10.0, 10.0];
        // 0 in front of 1 in front of 2
        let before = |i: usize, j: usize| i > j;
        assert_eq!(sorted(&[all, all, all], before, &[0.0; 3]), vec![2, 1, 0]);
        // nothing to order: as they are
        assert_eq!(
            sorted(&[all, all, all], |i, j| i < j, &[0.0; 3]),
            vec![0, 1, 2]
        );
    }

    #[test]
    fn layers_apart_keep_their_order_whatever_their_planes_say() {
        // 0 and 2 apart, both over 1: only those pairs are ordered
        let boxes = [
            [0.0, 0.0, 10.0, 10.0],
            [5.0, 0.0, 25.0, 10.0],
            [20.0, 0.0, 30.0, 10.0],
        ];
        let before = |i: usize, j: usize| match (i, j) {
            (1, _) => true,
            (_, 1) => false,
            // a plane test that would put 2 first, which needs no say
            _ => i > j,
        };
        assert_eq!(sorted(&boxes, before, &[0.0; 3]), vec![1, 0, 2]);
    }

    #[test]
    fn a_circle_of_layers_draws_the_one_furthest_back_first() {
        let all = [0.0, 0.0, 10.0, 10.0];
        // 0 before 1, 1 before 2, 2 before 0
        let before = |i: usize, j: usize| (i + 1) % 3 == j;
        assert_eq!(
            sorted(&[all, all, all], before, &[5.0, -3.0, 1.0]),
            vec![1, 2, 0]
        );
    }

    #[test]
    fn every_order_between_layers_in_no_circle_together_holds() {
        // random orders among 40 layers that all cover each other, some of
        // them in circles: each order between two layers that are not in a
        // circle together holds
        let n = 40;
        let mut seed: u64 = 7;
        let mut rand = || {
            seed = seed
                .wrapping_mul(6364136223846793005)
                .wrapping_add(1442695040888963407);
            (seed >> 33) as usize
        };
        for _ in 0..50 {
            let mut edges = vec![vec![false; n]; n];
            for _ in 0..80 {
                let (a, b) = (rand() % n, rand() % n);
                if a != b && !edges[b][a] {
                    edges[a][b] = true;
                }
            }
            let before = |i: usize, j: usize| {
                if edges[i][j] {
                    true
                } else if edges[j][i] {
                    false
                } else {
                    i < j
                }
            };
            let order = sorted(&vec![[0.0, 0.0, 10.0, 10.0]; n], before, &vec![0.0; n]);
            let mut at = vec![0; n];
            for (k, i) in order.iter().enumerate() {
                at[*i] = k;
            }
            // reaches: by the orders compared (every pair covers each other)
            let next = |i: usize, j: usize| i != j && before(i, j);
            let mut reach: Vec<Vec<bool>> = (0..n)
                .map(|i| (0..n).map(|j| next(i, j)).collect())
                .collect();
            for k in 0..n {
                for i in 0..n {
                    for j in 0..n {
                        if reach[i][k] && reach[k][j] {
                            reach[i][j] = true;
                        }
                    }
                }
            }
            for i in 0..n {
                for j in 0..n {
                    if next(i, j) && !reach[j][i] {
                        assert!(at[i] < at[j], "{i} before {j}: {order:?}");
                    }
                }
            }
        }
    }

    #[test]
    fn faces_that_meet_at_an_edge_need_no_order() {
        // the front of a box and its lid, seen from above: each lies on the
        // side of the plane of the other the viewer is not on, or is
        let eye = [5.0, -500.0, 1000.0];
        let front = [
            [0.0, 0.0, 10.0],
            [10.0, 0.0, 10.0],
            [10.0, 10.0, 10.0],
            [0.0, 10.0, 10.0],
        ];
        let lid = [
            [0.0, 0.0, 10.0],
            [10.0, 0.0, 10.0],
            [10.0, 0.0, 0.0],
            [0.0, 0.0, 0.0],
        ];
        assert_eq!(fronts(&front, &front, &lid, &lid, eye), (true, true));
        assert_eq!(in_front_shown(&front, &front, &lid, &lid, eye), None);
    }

    #[test]
    fn an_order_out_of_a_circle_holds() {
        let all = [0.0, 0.0, 10.0, 10.0];
        // 3 is behind 0, 1 and 2, which go round: 0 before 1, 1 before 2,
        // 2 before 0; less far back by its middle, 3 must still draw first
        let before = |i: usize, j: usize| match (i, j) {
            (3, _) => true,
            (_, 3) => false,
            _ => (i + 1) % 3 == j,
        };
        let order = sorted(&[all, all, all, all], before, &[0.0, 0.0, 0.0, 9.0]);
        assert_eq!(order[0], 3, "{order:?}");
    }

    #[test]
    fn a_layer_in_front_of_the_viewer_shows_whole() {
        let selrect = Rect::from_xywh(100.0, 150.0, 200.0, 100.0);
        let h = rect_tilt(0.0, 60.0);
        assert!(!reaches_viewer(&h, &selrect));
        let corners = [
            Point::new(100.0, 150.0),
            Point::new(300.0, 150.0),
            Point::new(300.0, 250.0),
            Point::new(100.0, 250.0),
        ];
        assert_eq!(visible_polygon(&h, &corners), corners.to_vec());
    }

    fn corners_f64(h: &Matrix, x: f32, y: f32, w: f32, hh: f32) -> Vec<(f64, f64)> {
        corners(h, x, y, w, hh)
            .into_iter()
            .map(|(px, py)| (px as f64, py as f64))
            .collect()
    }

    #[test]
    fn a_unit_turned_in_3d_shows_as_a_layer_of_its_box_seen_from_its_middle() {
        // the box of the rect of `rect_tilt`, whose vanishing point is its middle
        let center = Point::new(200.0, 200.0);
        for (rx, ry) in [(0.0, 60.0), (45.0, 0.0), (30.0, -50.0)] {
            let unit = unit_matrix(center, (0.0, 0.0), 0.0, (rx, ry), (1.0, 1.0), 1000.0);
            assert_corners(
                &corners_f64(&rect_tilt(rx, ry), 100.0, 150.0, 200.0, 100.0),
                &corners(&unit, 100.0, 150.0, 200.0, 100.0),
            );
        }
    }

    #[test]
    fn a_unit_with_no_3d_turn_poses_as_in_the_plane() {
        let unit = unit_matrix(
            Point::new(50.0, 20.0),
            (5.0, -3.0),
            45.0,
            (0.0, 0.0),
            (2.0, 0.5),
            800.0,
        );
        let mut flat = Matrix::translate((55.0, 17.0));
        flat.pre_rotate(45.0, None);
        flat.pre_scale((2.0, 0.5), None);
        flat.pre_translate((-50.0, -20.0));
        assert_corners(
            &corners_f64(&flat, 40.0, 10.0, 20.0, 20.0),
            &corners(&unit, 40.0, 10.0, 20.0, 20.0),
        );
    }
}
