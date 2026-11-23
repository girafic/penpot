use super::surfaces::DrawOnCache;

// Render options flags
const DEBUG_VISIBLE: u32 = 0x01;
const PROFILE_REBUILD_TILES: u32 = 0x02;
const TEXT_EDITOR_V3: u32 = 0x04;
const SHOW_WASM_INFO: u32 = 0x08;
/// Set by the frontend on a phone or a tablet (see
/// `RenderOptions::settle_bands`).
const NO_SETTLE_BANDS: u32 = 0x10;

// Render performance options
// This is the extra area used for tile rendering (tiles beyond viewport).
// Higher values pre-render more tiles, reducing empty squares during pan but using more memory.
const VIEWPORT_INTEREST_AREA_THRESHOLD: i32 = 1;
const MIN_DPR_VIEWPORT_INTEREST_AREA_THRESHOLD: i32 = 2;
const MAX_BLOCKING_TIME_MS: i32 = 32;
const NODE_BATCH_THRESHOLD: i32 = 3;
/// Soft-drain GPU every N walker nodes on progressive Partials. Keeps ops
/// buffers bounded when many shapes paint cheaply to Current (release packs
/// far more per budget than debug).
const PARTIAL_GPU_DRAIN_EVERY_N: i32 = 64;
const BLUR_DOWNSCALE_THRESHOLD: f32 = 8.0;
const ANTIALIAS_THRESHOLD: f32 = 7.0;
#[derive(Debug, Copy, Clone, PartialEq)]
pub struct RenderOptions {
    pub flags: u32,
    pub dpr: f32,
    fast_mode: bool,
    /// Active while the user is interacting with a shape (drag, resize,
    /// rotate). Implies `fast_mode` semantics for expensive effects but
    /// keeps per-frame flushing enabled (unlike pan/zoom, where
    /// `render_from_cache` drives target presentation).
    interactive_transform: bool,
    /// Interactive transforms render in full quality (effects,
    /// antialiasing) instead of in fast mode: the animation preview plays
    /// so when the user asks for it (see `set_modifiers_full_quality`).
    transform_full_quality: bool,
    /// Minimum on-screen size (CSS px at 1:1 zoom) above which vector antialiasing is enabled.
    pub antialias_threshold: f32,
    pub viewport_interest_area_threshold: i32,
    pub dpr_viewport_interest_area_threshold: i32,
    pub max_blocking_time_ms: i32,
    pub node_batch_threshold: i32,
    /// Soft-flush GPU every N nodes during progressive tile walks (see
    /// [`PARTIAL_GPU_DRAIN_EVERY_N`]).
    pub partial_gpu_drain_every_n: i32,
    pub blur_downscale_threshold: f32,
    pub capture_frames: i32,
}

impl Default for RenderOptions {
    fn default() -> Self {
        Self {
            flags: 0,
            dpr: 1.0,
            fast_mode: false,
            interactive_transform: false,
            transform_full_quality: false,
            antialias_threshold: ANTIALIAS_THRESHOLD,
            viewport_interest_area_threshold: VIEWPORT_INTEREST_AREA_THRESHOLD,
            dpr_viewport_interest_area_threshold: VIEWPORT_INTEREST_AREA_THRESHOLD,
            max_blocking_time_ms: MAX_BLOCKING_TIME_MS,
            node_batch_threshold: NODE_BATCH_THRESHOLD,
            partial_gpu_drain_every_n: PARTIAL_GPU_DRAIN_EVERY_N,
            blur_downscale_threshold: BLUR_DOWNSCALE_THRESHOLD,
            capture_frames: 0,
        }
    }
}

impl RenderOptions {
    pub fn is_debug_visible(&self) -> bool {
        self.flags & DEBUG_VISIBLE == DEBUG_VISIBLE
    }

    /// Whether a render that draws straight into the backbuffer (a tile while
    /// a transform is on, the one-pass render of the viewport) draws into
    /// Cache too: only the debug views read it.
    pub fn draw_on_cache(&self) -> DrawOnCache {
        if self.is_debug_visible() {
            DrawOnCache::Yes
        } else {
            DrawOnCache::No
        }
    }

    pub fn is_profile_rebuild_tiles(&self) -> bool {
        self.flags & PROFILE_REBUILD_TILES == PROFILE_REBUILD_TILES
    }

    /// Use fast mode to enable / disable expensive operations
    pub fn is_fast_mode(&self) -> bool {
        self.fast_mode
    }

    pub fn set_fast_mode(&mut self, enabled: bool) {
        self.fast_mode = enabled;
    }

    #[cfg(target_arch = "wasm32")]
    pub fn set_capture_frames(&mut self, capture_frames: i32) {
        self.capture_frames = capture_frames;
    }

    /// Updates the dpr viewport interest area threshold.
    /// This function is updated when the dpr or the
    /// viewport_interest_area_threshold is changed
    fn update_dpr_viewport_interest_area_threshold(&mut self) {
        // TODO: this will likely need to change once we have the tile atlas in place
        self.dpr_viewport_interest_area_threshold =
            ((self.dpr * self.viewport_interest_area_threshold as f32).ceil() as i32)
                .min(MIN_DPR_VIEWPORT_INTEREST_AREA_THRESHOLD);
    }

    /// Sets the devicePixelRatio.
    pub fn set_dpr(&mut self, value: f32) -> bool {
        if value > 0.0 && self.dpr != value {
            self.dpr = value;
            self.update_dpr_viewport_interest_area_threshold();
            return true;
        }
        false
    }

    /// Interactive transform is ON while the user is dragging, resizing
    /// or rotating a shape. Callers use it to keep per-frame flushing
    /// enabled and to render visible tiles in a single frame so tiles
    /// never appear sequentially or flicker during the gesture.
    pub fn is_interactive_transform(&self) -> bool {
        self.interactive_transform
    }

    pub fn set_interactive_transform(&mut self, enabled: bool) {
        self.interactive_transform = enabled;
    }

    pub fn set_transform_full_quality(&mut self, enabled: bool) {
        self.transform_full_quality = enabled;
    }

    /// The fast mode an interactive transform renders in: on, unless it
    /// was asked for full quality.
    pub fn transform_fast_mode(&self) -> bool {
        !self.transform_full_quality
    }

    pub fn is_text_editor_v3(&self) -> bool {
        self.flags & TEXT_EDITOR_V3 == TEXT_EDITOR_V3
    }

    pub fn show_wasm_info(&self) -> bool {
        self.flags & SHOW_WASM_INFO == SHOW_WASM_INFO
    }

    /// How long a frame may render before it stops for the next one, ms
    /// (positive only; `MAX_BLOCKING_TIME_MS` otherwise): the frontend gives
    /// a phone or a tablet a shorter budget (see `set_max_blocking_time_ms`
    /// in `main`). The budget counts the time of the CPU only, and on an
    /// iPad a frame of 32 ms of it took up to 320 ms.
    pub fn set_max_blocking_time_ms(&mut self, ms: i32) {
        if ms > 0 {
            self.max_blocking_time_ms = ms;
        }
    }

    /// Whether a render that renews most of the view renders it in bands
    /// (see `RenderState::render_settle_bands`): not on a phone or a
    /// tablet, which the frontend tells. Bands stop in the budget of a
    /// frame as tiles do, yet on an iPad the longest frames of a zoom of
    /// the coffee aisle to 100 % took 85 to 278 ms with them, 53 to 110 ms
    /// tile by tile (those right after the file opened were shorter with
    /// them, a zoom to fit took as long).
    pub fn settle_bands(&self) -> bool {
        self.flags & NO_SETTLE_BANDS == 0
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn only_the_debug_views_draw_into_the_cache() {
        let mut options = RenderOptions::default();
        assert_eq!(options.draw_on_cache(), DrawOnCache::No);
        options.flags = DEBUG_VISIBLE;
        assert_eq!(options.draw_on_cache(), DrawOnCache::Yes);
    }

    #[test]
    fn a_frame_takes_the_budget_it_is_given() {
        let mut options = RenderOptions::default();
        assert_eq!(options.max_blocking_time_ms, 32);
        options.set_max_blocking_time_ms(12);
        assert_eq!(options.max_blocking_time_ms, 12);
        options.set_max_blocking_time_ms(0);
        options.set_max_blocking_time_ms(-5);
        assert_eq!(options.max_blocking_time_ms, 12, "none or less");
    }

    #[test]
    fn a_phone_or_a_tablet_renders_no_bands() {
        let mut options = RenderOptions::default();
        assert!(options.settle_bands());
        options.flags = DEBUG_VISIBLE | NO_SETTLE_BANDS;
        assert!(!options.settle_bands());
    }
}
