//! A scanline OpenEXR writer. Each row is stored in channel order without compression.
use crate::write_atomic;
use std::io::{self, BufWriter, Write};

#[derive(Clone, Copy, PartialEq, Eq)]
pub enum PixelType {
    Half,
    Float,
}

impl PixelType {
    fn bytes(self) -> usize {
        match self { Self::Half => 2, Self::Float => 4 }
    }
}

pub struct Channel<'a> {
    pub name: &'a str,
    pub storage: PixelType,
}

/// Write interleaved scene-linear rows in the supplied channel order.
pub fn write_rows(
    output: &str,
    width: u32,
    height: u32,
    channels: &[Channel<'_>],
    read: impl FnMut(&mut [f32]) -> io::Result<()>,
) -> Result<(), String> {
    let read = std::cell::RefCell::new(read);
    write_atomic(output, &|temporary| {
        let file = std::fs::File::create(temporary).map_err(|error| error.to_string())?;
        let mut file = BufWriter::new(file);
        encode_rows(&mut file, width, height, channels, |row| (read.borrow_mut())(row))
            .and_then(|_| file.flush()).map_err(|error| error.to_string())
    })
}

fn attribute(header: &mut Vec<u8>, name: &str, kind: &str, bytes: &[u8]) {
    header.extend_from_slice(name.as_bytes());
    header.push(0);
    header.extend_from_slice(kind.as_bytes());
    header.push(0);
    header.extend_from_slice(&(bytes.len() as i32).to_le_bytes());
    header.extend_from_slice(bytes);
}

fn encode_rows(
    mut file: impl Write,
    width: u32,
    height: u32,
    channels: &[Channel<'_>],
    mut read: impl FnMut(&mut [f32]) -> io::Result<()>,
) -> io::Result<()> {
    let invalid = |message| io::Error::new(io::ErrorKind::InvalidInput, message);
    let extent = |value| i32::try_from(value).ok().filter(|n| *n > 0);
    let (Some(w), Some(h)) = (extent(width), extent(height)) else {
        return Err(invalid("Invalid OpenEXR dimensions."));
    };
    if channels.is_empty() || channels.iter().any(|c| c.name.is_empty() || c.name.len() > 31 || c.name.as_bytes().contains(&0)) {
        return Err(invalid("Invalid OpenEXR channels."));
    }
    let mut order: Vec<_> = (0..channels.len()).collect();
    order.sort_unstable_by_key(|&index| channels[index].name);
    if order.windows(2).any(|p| channels[p[0]].name == channels[p[1]].name) {
        return Err(invalid("Duplicate OpenEXR channel."));
    }
    let bytes_per_pixel = channels.iter().map(|channel| channel.storage.bytes()).sum::<usize>();
    let row_bytes = (w as usize).checked_mul(bytes_per_pixel).and_then(|n| i32::try_from(n).ok())
        .ok_or_else(|| invalid("OpenEXR scanline is too wide."))?;

    let mut header = Vec::new();
    header.extend_from_slice(&20000630u32.to_le_bytes());
    header.extend_from_slice(&2u32.to_le_bytes());
    let mut list = Vec::new();
    for &index in &order {
        let channel = &channels[index];
        list.extend_from_slice(channel.name.as_bytes());
        list.push(0);
        let kind: i32 = if channel.storage == PixelType::Half { 1 } else { 2 };
        list.extend_from_slice(&kind.to_le_bytes());
        list.extend_from_slice(&[0; 4]);
        list.extend_from_slice(&1i32.to_le_bytes());
        list.extend_from_slice(&1i32.to_le_bytes());
    }
    list.push(0);
    attribute(&mut header, "channels", "chlist", &list);
    attribute(&mut header, "compression", "compression", &[0]);
    let window = [0i32, 0, w - 1, h - 1].map(i32::to_le_bytes).concat();
    attribute(&mut header, "dataWindow", "box2i", &window);
    attribute(&mut header, "displayWindow", "box2i", &window);
    attribute(&mut header, "lineOrder", "lineOrder", &[0]);
    attribute(&mut header, "pixelAspectRatio", "float", &1f32.to_le_bytes());
    attribute(&mut header, "screenWindowCenter", "v2f", &[0; 8]);
    attribute(&mut header, "screenWindowWidth", "float", &1f32.to_le_bytes());
    let chromaticities = [0.64f32, 0.33, 0.30, 0.60, 0.15, 0.06, 0.3127, 0.3290].map(f32::to_le_bytes).concat();
    attribute(&mut header, "chromaticities", "chromaticities", &chromaticities);
    header.push(0);
    let first = header.len() as u64 + 8 * u64::from(height);
    let block_bytes = 8 + row_bytes as u64;
    file.write_all(&header)?;
    for row in 0..height {
        file.write_all(&(first + u64::from(row) * block_bytes).to_le_bytes())?;
    }

    let mut row = vec![0.; w as usize * channels.len()];
    let mut encoded = Vec::with_capacity(row_bytes as usize);
    for y in 0..h {
        read(&mut row)?;
        encoded.clear();
        for &channel in &order {
            let pixels = row[channel..].iter().step_by(channels.len());
            match channels[channel].storage {
                PixelType::Half => {
                    for &value in pixels { encoded.extend_from_slice(&half(value).to_le_bytes()); }
                }
                PixelType::Float => {
                    for &value in pixels { encoded.extend_from_slice(&value.to_le_bytes()); }
                }
            }
        }
        file.write_all(&y.to_le_bytes())?;
        file.write_all(&row_bytes.to_le_bytes())?;
        file.write_all(&encoded)?;
    }
    Ok(())
}

fn half(value: f32) -> u16 {
    let bits = value.to_bits();
    let sign = ((bits >> 16) & 0x8000) as u16;
    let exponent = ((bits >> 23) & 0xff) as i32;
    let fraction = bits & 0x7f_ffff;
    if exponent == 255 {
        return sign | if fraction == 0 { 0x7c00 } else { 0x7e00 };
    }
    let exponent = exponent - 112;
    if exponent < -10 {
        return sign;
    }
    let rounded = |word: u32, shift| {
        let half = 1u32 << (shift - 1);
        ((word + half - 1 + ((word >> shift) & 1)) >> shift) as u16
    };
    if exponent <= 0 {
        return sign | rounded(0x80_0000 | fraction, 14 - exponent);
    }
    if exponent >= 31 {
        return sign | 0x7c00;
    }
    sign | (((exponent as u16) << 10) + rounded(fraction, 13))
}
