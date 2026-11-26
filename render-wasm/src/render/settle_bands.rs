//! The bands of a settle pass (see `RenderState::render_settle_bands`):
//! the tiles a render renews, rendered in passes of bands of rows of them,
//! every shape once a band, and put in the cache.

use std::collections::HashSet;

use skia_safe as skia;

use super::{
    changes_most_tiles, performance, tiles, NodeRenderState, PassRequest, RenderState,
    ShapesPoolRef,
};
use crate::error::Result;
use crate::uuid::Uuid;

impl RenderState {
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

    /// Whether a render renders its visible tiles in bands (see
    /// `render_settle_bands`). As for `should_render_viewport_pass`, but
    /// only the tiles that hold shapes count: the others render nothing,
    /// cached or not.
    pub(super) fn should_render_settle_pass(
        &self,
        base_object: Option<&Uuid>,
        sync_render: bool,
        tree: ShapesPoolRef,
    ) -> bool {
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
        // the root shapes counted once only when the rest says yes: a set
        // of them all
        settle_pass_wanted(request) && {
            let roots: HashSet<Uuid> = tree
                .get(&Uuid::nil())
                .map(|root| root.children_ids_iter(false).copied().collect())
                .unwrap_or_default();
            let (sum, distinct) = self
                .tiles
                .root_spread(&self.pending_tiles.visible_uncached, &roots);
            spreads_over_tiles(sum, distinct)
        }
    }

    /// The bands of the visible tiles a render renews (those that hold
    /// shapes, see `render_settle_bands`), nil without any or when a row of
    /// them is too wide (see `settle_band_rows`).
    pub(super) fn plan_settle_bands(&self) -> Option<SettleBands> {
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
    /// between frames (see `band_step`). Tiles invalidated between frames
    /// start the whole render again, its bands planned anew (see
    /// `RenderState::render_restarts`).
    pub(super) fn render_settle_bands(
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
        let step = band_step(plan.walk.is_some(), same_view, quiet);
        let width = plan.bounds.columns() * tiles::TILE_SIZE as i32;
        let height = plan.band_rows * tiles::TILE_SIZE as i32;
        // a band a frame stopped in goes on on its surfaces, which go with
        // the plan (see `drop_settle_bands`)
        let Some(root_ids) = root_ids.filter(|_| step != BandStep::Drop) else {
            self.end_settle_bands();
            return Ok(false);
        };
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
            let walk = plan.walk.take();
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
                    plan.walk = Some(std::mem::take(&mut self.pending_nodes));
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
        self.set_render_area(area, scale);
        if let Some(walk) = walk {
            self.pending_nodes = walk;
        } else {
            self.start_pass_walk(area, scale, root_ids.iter().copied());
        }
        let (_, stopped) =
            self.render_shape_tree_partial_uncached(tree, timestamp, allow_stop, false)?;
        if stopped {
            return Ok(false);
        }

        self.prepare_cache_insert();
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
}

/// Whether the root shapes at the uncached tiles a settle pass renders,
/// `sum` over the tiles and `distinct` once each (see
/// `TileHashMap::root_spread`), touch enough tiles each for bands (see
/// `SETTLE_MIN_SPREAD_PERCENT`); not without any.
fn spreads_over_tiles(sum: usize, distinct: usize) -> bool {
    distinct > 0 && sum * 100 >= distinct * SETTLE_MIN_SPREAD_PERCENT
}

/// How many of the uncached tiles a root shape touches on average, in
/// percent, at the least, for a settle pass to render them in bands (see
/// `spreads_over_tiles`): a band draws a root once, with all it holds, where
/// the tiles draw it once each. The shapes a tile holds could not tell the
/// coffee aisle (~390 a tile at zoom to fit) from the page of 3000 boards at
/// a zoom of 3.3 % (~400), which bands made slower; their spread does. The
/// roots only: a root holding many small shapes spreads as it does, and
/// bands drew such pages faster as they opened, at zoom to fit and at 3.3
/// and 6 %. At 100 % the measures part: bands lost 16 and 20 ms on the
/// coffee aisle at dpr 2 and on the grouped 3000 boards at dpr 1, more than
/// the noise, were within it on those boards at dpr 2 and on the aisle at
/// dpr 1, and won on the coffee prototype at both. Why they lose there is
/// not known; a least number of uncached tiles for bands is one guess (not
/// tried).
/// Measured (zoom-settle, release, the medians of 3 to 5 runs, ms until the
/// view shows sharp; runs of one path differ by up to 15 %):
/// - the coffee aisle at dpr 2 as it opens, at zoom to fit, at 100 % and
///   back (spread 2.2, 1.33, 6.0, 1.33): 290, 65, 64, 42 by bands, not 380,
///   69, 48, 54; at dpr 1 (1.33, 1.11, 2.0, 1.11): 212, 60, 71, 54, not
///   242, 54, 76, 46, at 1.11 without bands either way;
/// - the coffee prototype, 8 boards holding ~700 shapes, at zoom to fit,
///   100 % and back (1.75, 2.5, 1.75): 54, 27, 14 by bands at dpr 2, not
///   96, 42, 19, and 19, 8, 10 at dpr 1, not 43, 20, 15;
/// - the 3000 boards in one plain group, which the index holds alone at all
///   the tiles (16 at 3.3 % at dpr 2): a tile walks all the boards, a band
///   once. At 3.3 and 6 %: 352 and 102 by bands at dpr 2, not 414 and 134,
///   329 and 115 at dpr 1, not 380 and 148; at 100 % 30 at dpr 2, not 26,
///   and 80 at dpr 1, not 60. Its boards counted in its place (tried for a
///   review) spread 1.07 and 1.10 at 3.3 and 6 %, so no bands there: 501
///   and 150;
/// - the 3000 boards spread 1.07 and 1.10 at 3.3 and 6 %: 252 and 43
///   without bands; the Playground 1.02 at zoom to fit.
const SETTLE_MIN_SPREAD_PERCENT: usize = 120;

/// What a render does with the bands of a settle pass it planned (see
/// `RenderState::render_settle_bands`).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum BandStep {
    /// A band starts, its surfaces cleared.
    Start,
    /// The band a frame stopped in goes on where it stopped.
    Resume,
    /// The bands left go: the tiles render one by one.
    Drop,
}

/// What a render does with the bands it planned: they go when the view or
/// its scale changed (`same_view` false), or when fast mode or an
/// interactive transform came between frames (`quiet` false). Else the
/// band a frame stopped in (`walking`) goes on, or the next band starts.
/// Tiles invalidated between frames start the whole render again (see
/// `RenderState::render_restarts`), which plans its bands anew.
fn band_step(walking: bool, same_view: bool, quiet: bool) -> BandStep {
    if !(same_view && quiet) {
        BandStep::Drop
    } else if walking {
        BandStep::Resume
    } else {
        BandStep::Start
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
pub(super) struct SettleBands {
    /// The tiles, those that hold shapes.
    tiles: Vec<tiles::Tile>,
    /// The smallest rect of tiles that holds them.
    bounds: tiles::TileRect,
    /// The rows of tiles of a band.
    band_rows: i32,
    /// The top row of the band that renders next.
    top: i32,
    /// The shapes left to walk of that band, when a frame stopped in it.
    walk: Option<Vec<NodeRenderState>>,
    /// The scale and the view it renders.
    scale: f32,
    view: skia::Rect,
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
    use super::super::viewport_pass_wanted;
    use super::*;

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
    fn bands_go_where_the_root_shapes_spread_over_the_tiles() {
        let rows = [
            ("each root in 1.2 tiles", (120, 100), true),
            ("just below", (119, 100), false),
            ("the coffee aisle at zoom to fit, dpr 2", (12, 9), true),
            ("the coffee aisle at zoom to fit, dpr 1", (10, 9), false),
            ("the coffee prototype at zoom to fit, dpr 1", (14, 8), true),
            ("the 3000 boards in one group at 3.3 %", (16, 1), true),
            ("the 3000 boards at 3.3 %", (804, 749), false),
            ("the 3000 boards at 6 %", (276, 252), false),
            ("each root in its tile", (100, 100), false),
            ("no root at them", (0, 0), false),
        ];
        for (what, (sum, distinct), bands) in rows {
            assert_eq!(spreads_over_tiles(sum, distinct), bands, "{what}");
        }
    }

    #[test]
    fn a_band_goes_on_only_as_it_was_planned() {
        let steps = [
            ("the first band", (false, true, true), BandStep::Start),
            (
                "a band a frame stopped in",
                (true, true, true),
                BandStep::Resume,
            ),
            ("a pan or a zoom since", (true, false, true), BandStep::Drop),
            (
                "a pan before a band started",
                (false, false, true),
                BandStep::Drop,
            ),
            (
                "a transform or fast mode since",
                (true, true, false),
                BandStep::Drop,
            ),
            (
                "fast mode before a band started",
                (false, true, false),
                BandStep::Drop,
            ),
        ];
        for (what, (walking, same_view, quiet), step) in steps {
            assert_eq!(band_step(walking, same_view, quiet), step, "{what}");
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
}
