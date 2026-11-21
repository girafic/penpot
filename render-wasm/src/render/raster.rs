use skia_safe as skia;

use crate::error::{Error, Result};
use crate::state::ShapesPoolRef;
use crate::uuid::Uuid;
use macros::ToJs;

use super::vector;
use super::RenderResources;

/// Half the default 2 GiB emscripten heap (a 16384² RGBA surface), leaving
/// room for the encoded copies and the scene. Estimated, not measured.
const MAX_RASTER_BYTES: i64 = 1 << 30;
/// PNG stores each side in 31 bits; the memory budget limits it first.
const MAX_PNG_SIDE: i32 = i32::MAX;
/// libjpeg-turbo's `JPEG_MAX_DIMENSION`, below the 16-bit JPEG header limit.
const MAX_JPEG_SIDE: i32 = 65500;
/// libwebp's `WEBP_MAX_DIMENSION`: WebP stores each side in 14 bits.
const MAX_WEBP_SIDE: i32 = 16383;

/// Encoded output format for [`render_to_raster`] and `render_shape_pixels`.
/// `ToJs` publishes the discriminants to `api/shared.js`, so the CLJS side
/// reads them from here instead of hardcoding the codes. `Rgba` is no
/// encoding: the pixels as they are (see [`RasterFormat::image_bytes`]),
/// for a caller that wants pixels (the frames of a video) and would decode
/// whatever it got. `Framebuffer` reads nothing: the picture stays on the
/// GPU, in the framebuffer `render_shape_pixels` names, for the page to
/// read without waiting for the GPU to draw it (the frames of an export,
/// the next drawn while one is encoded).
#[repr(u8)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, ToJs)]
pub enum RasterFormat {
    Png = 0,
    Jpeg = 1,
    Webp = 2,
    Rgba = 3,
    Framebuffer = 4,
}

impl RasterFormat {
    /// Maps the wire code sent by the CLJS hosts.
    pub fn from_u32(value: u32) -> Result<Self> {
        match value {
            0 => Ok(Self::Png),
            1 => Ok(Self::Jpeg),
            2 => Ok(Self::Webp),
            3 => Ok(Self::Rgba),
            4 => Ok(Self::Framebuffer),
            _ => Err(Error::CriticalError(format!(
                "Unknown raster format: {value}"
            ))),
        }
    }

    /// The encoder of this format; `None` for `Rgba` and `Framebuffer`,
    /// which encode nothing.
    pub fn encoded(self) -> Option<skia::EncodedImageFormat> {
        match self {
            Self::Png => Some(skia::EncodedImageFormat::PNG),
            Self::Jpeg => Some(skia::EncodedImageFormat::JPEG),
            Self::Webp => Some(skia::EncodedImageFormat::WEBP),
            Self::Rgba | Self::Framebuffer => None,
        }
    }

    /// The bytes of `image` in this format: encoded, or, `Rgba`, its pixels
    /// row by row, RGBA, 8 bits a channel, not premultiplied (as a browser
    /// gives the pixels of a decoded PNG). `context` reads a GPU image.
    pub fn image_bytes<'a>(
        self,
        image: &skia::Image,
        context: impl Into<Option<&'a mut skia::gpu::DirectContext>>,
    ) -> Option<Vec<u8>> {
        match self.encoded() {
            Some(encoder) => image
                .encode(context, encoder, self.quality())
                .map(|data| data.as_bytes().to_vec()),
            None => {
                let skia::ISize { width, height } = image.dimensions();
                let info = skia::ImageInfo::new(
                    (width, height),
                    skia::ColorType::RGBA8888,
                    skia::AlphaType::Unpremul,
                    None,
                );
                let row_bytes = width.max(0) as usize * 4;
                let mut pixels = vec![0u8; row_bytes * height.max(0) as usize];
                image
                    .read_pixels_with_context(
                        context,
                        &info,
                        &mut pixels,
                        row_bytes,
                        (0, 0),
                        skia::image::CachingHint::Disallow,
                    )
                    .then_some(pixels)
            }
        }
    }

    /// Encoder quality. Mirrors the Playwright backend (`bitmap.cljs`): jpeg
    /// screenshots default to 95, webp is converted with `-quality 100`.
    /// Ignored by the PNG encoder.
    pub fn quality(self) -> u32 {
        match self {
            Self::Jpeg => 95,
            _ => 100,
        }
    }

    /// Opaque backdrop this format requires, or `None` when it keeps alpha.
    /// JPEG has no alpha channel, so transparent regions must be flattened onto
    /// white — Playwright ignores `omitBackground` for jpeg and does the same.
    /// PNG/WEBP keep transparency.
    pub fn opaque_background(self) -> Option<skia::Color> {
        match self {
            Self::Jpeg => Some(skia::Color::WHITE),
            _ => None,
        }
    }

    /// Colour to clear a fresh export surface with.
    pub fn clear_color(self) -> skia::Color {
        self.opaque_background().unwrap_or(skia::Color::TRANSPARENT)
    }

    pub fn fits_raster(self, width: i32, height: i32) -> bool {
        let max_side = match self {
            Self::Png | Self::Rgba | Self::Framebuffer => MAX_PNG_SIDE,
            Self::Jpeg => MAX_JPEG_SIDE,
            Self::Webp => MAX_WEBP_SIDE,
        };
        width <= max_side
            && height <= max_side
            && width as i64 * height as i64 * 4 <= MAX_RASTER_BYTES
    }
}

/// Renders a shape tree to encoded image bytes on a CPU raster surface (no
/// GPU/WebGL). Returns `(encoded_bytes, width_px, height_px)`.
pub fn render_to_raster(
    shared: &mut RenderResources,
    id: &Uuid,
    tree: ShapesPoolRef,
    scale: f32,
    format: RasterFormat,
) -> Result<(Vec<u8>, i32, i32)> {
    let Some(shape) = tree.get(id) else {
        return Ok((Vec::new(), 0, 0));
    };
    // Boards crop overflowing children (classic board box) but keep their own
    // strokes/shadows/blur. Other shapes use full extrect.
    let bounds = shape.export_root_bounds(tree, scale);

    let width = (bounds.width() * scale).ceil() as i32;
    let height = (bounds.height() * scale).ceil() as i32;
    if width <= 0 || height <= 0 {
        return Ok((Vec::new(), 0, 0));
    }

    let mut surface = skia::surfaces::raster_n32_premul((width, height)).ok_or_else(|| {
        Error::CriticalError("Failed to create raster export surface".to_string())
    })?;

    {
        let canvas = surface.canvas();
        canvas.clear(format.clear_color());
        canvas.scale((scale, scale));
        canvas.translate((-bounds.left(), -bounds.top()));
        vector::render_tree(shared, canvas, id, tree, scale, bounds)?;
    }

    let data = format
        .image_bytes(&surface.image_snapshot(), None)
        .ok_or_else(|| Error::CriticalError(format!("{format:?} encode failed")))?;

    Ok((data, width, height))
}

#[cfg(test)]
mod tests {
    use super::RasterFormat;

    /// The page reads a framebuffer itself: no code of it encodes nor reads
    /// back, and it fits as the pixels do.
    #[test]
    fn a_framebuffer_is_read_by_the_page() {
        let format = RasterFormat::from_u32(4).expect("a format");
        assert_eq!(format, RasterFormat::Framebuffer);
        assert!(format.encoded().is_none());
        assert_eq!(
            format.fits_raster(4096, 4096),
            RasterFormat::Rgba.fits_raster(4096, 4096)
        );
        assert!(RasterFormat::from_u32(5).is_err());
    }
}
