//! Full-film display transforms over row stores. Blur radii are fractions of the assembled film width.
use crate::offline_film::Rows;
use editor_document::kinds::OfflineOutput;
use editor_document::objects::root::Film;

const LUMA: [f32; 3] = [0.2126, 0.7152, 0.0722];

struct FloatRows<const N: usize> {
    rows: Rows,
    bytes: Vec<u8>,
}

impl<const N: usize> FloatRows<N> {
    fn new(path: &str, width: usize, height: usize) -> Result<Self, String> {
        Ok(Self {
            rows: Rows::with_stride(path, width as i64, height as i64, N * 4)?,
            bytes: vec![0; width * N * 4],
        })
    }

    fn from(rows: Rows) -> Self {
        let (width, _) = rows.size();
        Self { rows, bytes: vec![0; width * N * 4] }
    }

    fn read(&mut self, y: usize, pixels: &mut [[f32; N]]) -> Result<(), String> {
        self.rows.read_row(y, &mut self.bytes).map_err(|error| error.to_string())?;
        for (value, word) in pixels.iter_mut().flatten().zip(self.bytes.chunks_exact(4)) {
            *value = f32::from_le_bytes(word.try_into().unwrap());
        }
        Ok(())
    }

    fn write(&mut self, y: usize, pixels: &[[f32; N]]) -> Result<(), String> {
        for (value, word) in pixels.iter().flatten().zip(self.bytes.chunks_exact_mut(4)) {
            word.copy_from_slice(&value.to_le_bytes());
        }
        self.rows.put(0, y as i64, pixels.len() as i64, &self.bytes)
    }
}

fn blur(path: &str, mut input: FloatRows<3>, radius: usize) -> Result<FloatRows<3>, String> {
    let (width, height) = input.rows.size();
    let mut scratch = FloatRows::new(path, width, height)?;
    let mut row = vec![[0.; 3]; width];
    let mut other = row.clone();
    let mut sum = row.clone();
    let scale = 1. / (2 * radius + 1) as f32;
    for _ in 0..3 {
        for y in 0..height {
            input.read(y, &mut row)?;
            crate::film_grade::blur(&row, &mut other, width, 1, 1, width, radius);
            scratch.write(y, &other)?;
        }
        scratch.read(0, &mut row)?;
        for (total, &pixel) in sum.iter_mut().zip(&row) {
            *total = pixel.map(|channel| channel * radius as f32);
        }
        for y in 0..=radius {
            scratch.read(y.min(height - 1), &mut row)?;
            for (total, pixel) in sum.iter_mut().flatten().zip(row.iter().flatten()) {
                *total += *pixel;
            }
        }
        for y in 0..height {
            for (channel, &total) in other.iter_mut().flatten().zip(sum.iter().flatten()) {
                *channel = (total * scale).max(0.);
            }
            input.write(y, &other)?;
            if y + 1 < height {
                scratch.read(y.saturating_sub(radius), &mut row)?;
                scratch.read((y + radius + 1).min(height - 1), &mut other)?;
                for ((total, &a), &b) in sum.iter_mut().flatten().zip(row.iter().flatten()).zip(other.iter().flatten()) {
                    *total += b - a;
                }
            }
        }
    }
    Ok(input)
}

fn linear(c: f32) -> f32 {
    if c <= 0.04045 { c / 12.92 } else { ((c + 0.055) / 1.055).powf(2.4) }
}

fn srgb(c: f32) -> f32 {
    if c <= 0.0031308 { 12.92 * c } else { 1.055 * c.powf(1. / 2.4) - 0.055 }
}

fn luma(rgb: &[f32]) -> f32 {
    rgb.iter().zip(LUMA).map(|(channel, weight)| channel * weight).sum()
}

fn deep(path: &str, mut input: FloatRows<4>, clarity: f32) -> Result<FloatRows<4>, String> {
    let (width, height) = input.rows.size();
    let mut row = vec![[0.; 4]; width];
    let mut highlights = vec![[0.; 3]; width];
    let mut glow = FloatRows::new(path, width, height)?;
    let exposure = 2f32.powf(0.45);
    for y in 0..height {
        input.read(y, &mut row)?;
        for (pixel, highlight) in row.iter_mut().zip(&mut highlights) {
            for channel in &mut pixel[..3] { *channel = linear(*channel) * exposure; }
            let grey = luma(&pixel[..3]);
            for (channel, glow) in pixel[..3].iter_mut().zip(highlight) {
                *channel = (grey + 1.45 * (*channel - grey)).max(0.);
                *glow = (*channel - 0.35).clamp(0., 1.);
            }
        }
        input.write(y, &row)?;
        glow.write(y, &highlights)?;
    }
    let mut glow = blur(path, glow, (0.01 * width as f64).floor().max(1.) as usize)?;
    for y in 0..height {
        input.read(y, &mut row)?;
        glow.read(y, &mut highlights)?;
        let dy = 2. * y as f32 / height as f32 - 1.;
        for (x, (pixel, highlight)) in row.iter_mut().zip(&highlights).enumerate() {
            let dx = 2. * x as f32 / width as f32 - 1.;
            let vignette = 1. - 0.4 * (0.5 * (dx * dx + dy * dy)).clamp(0., 1.).powf(1.5);
            for (channel, glow) in pixel[..3].iter_mut().zip(highlight) {
                let c = *channel + 0.15 * glow;
                let shoulder = c * (1. + 0.25 * c) / (1. + c);
                *channel = srgb((shoulder.powf(1.2) * vignette).clamp(0., 1.));
            }
        }
        input.write(y, &row)?;
    }
    if clarity > 0. {
        for y in 0..height {
            input.read(y, &mut row)?;
            for (pixel, high) in row.iter().zip(&mut highlights) { high.copy_from_slice(&pixel[..3]); }
            glow.write(y, &highlights)?;
        }
        let mut smooth = blur(path, glow, (0.008 * width as f64).floor().max(2.) as usize)?;
        for y in 0..height {
            input.read(y, &mut row)?;
            smooth.read(y, &mut highlights)?;
            for (pixel, soft) in row.iter_mut().zip(&highlights) {
                for (channel, base) in pixel[..3].iter_mut().zip(soft) {
                    let delta = *channel - base;
                    if delta.abs() >= 2. / 255. {
                        *channel = (*channel + clarity * delta).clamp(0., 1.);
                    }
                }
            }
            input.write(y, &row)?;
        }
    }
    Ok(input)
}

fn scene_effects(path: &str, mut input: FloatRows<4>, film: Film) -> Result<FloatRows<4>, String> {
    if !crate::film_grade::enabled(film) {
        return Ok(input);
    }
    let (width, height) = input.rows.size();
    let mut row = vec![[0.; 4]; width];
    let mut highlights = vec![[0.; 3]; width];
    let mut glow = if film.bloom > 0. {
        let mut mask = FloatRows::new(path, width, height)?;
        for y in 0..height {
            input.read(y, &mut row)?;
            for (pixel, highlight) in row.iter().zip(&mut highlights) {
                for (channel, value) in highlight.iter_mut().zip(&pixel[..3]) {
                    *channel = (*value - film.bloom_threshold as f32).max(0.);
                }
            }
            mask.write(y, &highlights)?;
        }
        Some(blur(path, mask, (film.bloom_sigma * width as f64).round().max(1.) as usize)?)
    } else {
        None
    };
    for y in 0..height {
        input.read(y, &mut row)?;
        if let Some(glow) = &mut glow {
            glow.read(y, &mut highlights)?;
        }
        for (x, (pixel, highlight)) in row.iter_mut().zip(&highlights).enumerate() {
            let grain = crate::film_grade::grain_delta(y * width + x, film.grain) as f32 / 255.;
            for (channel, glow) in pixel[..3].iter_mut().zip(highlight) {
                *channel = (*channel + film.bloom as f32 * glow + grain).clamp(0., 1.);
            }
        }
        input.write(y, &row)?;
    }
    Ok(input)
}

/// Save the requested display precision after all full-frame effects.
pub(crate) fn publish(path: &str, display: Rows, film: Film, settings: OfflineOutput, proof_crop: Option<[i64; 4]>) -> Result<(), String> {
    let (width, height) = display.size();
    let display = scene_effects(path, FloatRows::from(display), film)?;
    let mut display = if settings.deep_view { deep(path, display, settings.clarity as f32 * 0.01)? } else { display };
    let stride = if settings.png16 { 8 } else { 4 };
    let mut encoded = vec![0; width * stride];
    let mut row = vec![[0.; 4]; width];
    let mut output = Rows::with_stride(path, width as i64, height as i64, stride)?;
    let mut jpeg = Vec::new();
    if settings.jpeg_quality > 0 {
        jpeg.try_reserve_exact(width * height * 4).map_err(|error| format!("Reserve JPEG pixels: {error}"))?;
    }
    for y in 0..height {
        display.read(y, &mut row)?;
        if settings.png16 {
            for (channel, word) in row.iter().flatten().zip(encoded.chunks_exact_mut(2)) {
                let value = (channel.clamp(0., 1.) * 65535.).round() as u16;
                word.copy_from_slice(&value.to_be_bytes());
            }
        } else {
            for (channel, byte) in row.iter().flatten().zip(&mut encoded) {
                *byte = (channel.clamp(0., 1.) * 255.).round() as u8;
            }
        }
        output.put(0, y as i64, width as i64, &encoded)?;
        if settings.jpeg_quality > 0 {
            for [r, g, b, coverage] in &row {
                let rgb = [*r, *g, *b].map(|channel| {
                    let channel = channel.clamp(0., 1.);
                    let against_black = if *coverage >= 1. {
                        channel
                    } else {
                        srgb(linear(channel) * coverage.clamp(0., 1.))
                    };
                    (against_black * 255.).round() as u8
                });
                jpeg.extend_from_slice(&[rgb[0], rgb[1], rgb[2], 255]);
            }
        }
    }
    // Keep the display PNG beside companion files even if the caller named one of them.
    let actual = std::path::Path::new(path);
    let suffix = actual.extension().and_then(|ext| ext.to_str()).unwrap_or_default();
    if (settings.exr.is_some() && suffix.eq_ignore_ascii_case("exr"))
        || (settings.jpeg_quality > 0 && suffix.eq_ignore_ascii_case("jpg")) {
        output.save_png(&actual.with_extension("png").to_string_lossy())?;
    } else {
        output.save_png(path)?;
    }
    if let Some(crop) = proof_crop { output.save_proof_crop(path, crop)?; }
    if settings.jpeg_quality > 0 {
        let path = std::path::Path::new(path).with_extension("jpg");
        runtime_resources::save_jpeg(&path.to_string_lossy(), width as u32, height as u32, jpeg, settings.jpeg_quality as i32)?;
    }
    Ok(())
}

/// Publish premultiplied beauty and the selected first-surface channels in one linear file.
pub(crate) fn publish_exr(path: &str, linear: Rows, aovs: Option<Rows>, storage: editor_document::kinds::OfflineExr) -> Result<(), String> {
    use runtime_resources::exr::{Channel, PixelType};

    let (width, height) = linear.size();
    let mut linear = FloatRows::<4>::from(linear);
    let mut aovs = aovs.map(FloatRows::<7>::from);
    let path = std::path::Path::new(path).with_extension("exr");
    let storage = match storage {
        editor_document::kinds::OfflineExr::Half => PixelType::Half,
        editor_document::kinds::OfflineExr::Float => PixelType::Float,
    };
    let mut channels: Vec<_> = ["R", "G", "B", "A"].into_iter().map(|name| Channel { name, storage }).collect();
    if aovs.is_some() {
        channels.extend(["albedo.R", "albedo.G", "albedo.B", "Z", "normal.X", "normal.Y", "normal.Z"]
            .map(|name| Channel { name, storage: if name == "Z" { PixelType::Float } else { storage } }));
    }
    let mut beauty = vec![[0.; 4]; width];
    let mut geometry = vec![[0.; 7]; width];
    let mut y = 0;
    runtime_resources::exr::write_rows(&path.to_string_lossy(), width as u32, height as u32, &channels, |out| {
        linear.read(y, &mut beauty).map_err(std::io::Error::other)?;
        if let Some(aovs) = &mut aovs {
            aovs.read(y, &mut geometry).map_err(std::io::Error::other)?;
            for ((color, g), into) in beauty.iter().zip(&geometry).zip(out.chunks_exact_mut(11)) {
                into[..4].copy_from_slice(color);
                into[4..].copy_from_slice(g);
            }
        } else {
            for (color, into) in beauty.iter().zip(out.chunks_exact_mut(4)) {
                into.copy_from_slice(color);
            }
        }
        y += 1;
        Ok(())
    })
}
