//! Device backing for x-fast volume grids. OGPU resources stay on the creating thread.
use crate::run::{gpu, one_pass};
use flow_syntax::value;
use ogpu_core::backend::{self as b, BlitEncoder, Buffer, Device, Queue, Texture};
use ogpu_core::types::{self, BufferDescriptor, BufferUsage, Extent, Memory, Origin, TextureDescriptor, TextureFormat, TextureUsage};
use rays_diagnostic::Diagnostic;

fn bounds() -> Diagnostic {
    value::fail("E_VOLUME", "Volume grid dimensions, format or data exceed native storage bounds.")
}

/// One mip of RGBA volume data. Keep the owner alive until all copies and draws complete.
pub struct VolumeTexture {
    texture: Texture,
    extent: Extent,
    row: i64,
    image: i64,
    bytes: i64,
}

impl VolumeTexture {
    pub fn create(device: &Device, [width, height, depth]: [i64; 3], format: TextureFormat) -> Result<Self, Diagnostic> {
        if [width, height, depth].iter().any(|&n| n <= 0)
            || !matches!(format, TextureFormat::Rgba16Float | TextureFormat::Rgba32Float)
        {
            return Err(bounds());
        }
        let row = width.checked_mul(types::texel_bytes(format)).and_then(|n| n.checked_add(255)).ok_or_else(bounds)? & !255;
        let image = row.checked_mul(height).ok_or_else(bounds)?;
        let bytes = image.checked_mul(depth).ok_or_else(bounds)?;
        let texture = gpu(b::create_texture(device, TextureDescriptor {
            label: Some("Flow volume grid".into()), width, height,
            // ponytail: ordinary OGPU creation infers the kind from depth. Repeat a single
            // slice until the public constructor can specify Texture3d for depth one.
            depth: depth.max(2),
            mip_levels: 1, sample_count: 1, format,
            usage: vec![TextureUsage::TextureBinding, TextureUsage::TextureCopyDst],
        }))?;
        Ok(Self { texture, extent: Extent { width, height, depth }, row, image, bytes })
    }

    pub fn texture(&self) -> &Texture { &self.texture }

    /// Bytes per row, slice and full source buffer. Rows are aligned to 256 bytes for OGPU.
    pub fn copy_layout(&self) -> (i64, i64, i64) { (self.row, self.image, self.bytes) }

    /// Copy an already packed resident RGBA buffer. Keep the source alive until submission completes.
    /// A caller can encode this after a compute pass and sample the texture in a later pass.
    pub fn encode_copy(&self, encoder: &BlitEncoder, source: &Buffer) -> Result<(), Diagnostic> {
        gpu(b::buffer_to_texture(encoder, source, None, self.row, self.image, &self.texture, None, None, self.extent.clone()))?;
        if self.extent.depth == 1 {
            gpu(b::buffer_to_texture(encoder, source, None, self.row, self.image, &self.texture,
                None, Some(Origin { x: 0, y: 0, z: 1 }), self.extent.clone()))?;
        }
        Ok(())
    }

    /// Upload one to four channels per cell in x-fast order. Missing channels are zero.
    /// The caller orders this after any previous draw reading this texture.
    pub fn upload(&self, device: &Device, queue: &Queue, channels: usize, values: &[f64]) -> Result<(), Diagnostic> {
        let format = b::texture_descriptor(&self.texture).format;
        let channel_bytes = types::texel_bytes(format) as usize / 4;
        let (width, height, depth) = (self.extent.width as usize, self.extent.height as usize, self.extent.depth as usize);
        let bytes = usize::try_from(self.bytes).map_err(|_| bounds())?;
        if !(1..=4).contains(&channels) || width.checked_mul(height).and_then(|n| n.checked_mul(depth))
            .and_then(|cells| cells.checked_mul(channels)) != Some(values.len())
            || self.bytes > b::capabilities(device).limits.max_buffer_size
        {
            return Err(bounds());
        }
        let limit = if format == TextureFormat::Rgba16Float { 65504.0 } else { f32::MAX as f64 };
        if values.iter().any(|v| !v.is_finite() || v.abs() > limit) { return Err(bounds()); }
        // ponytail: uploads of CPU grids use a temporary staging buffer. Reuse a staging ring
        // if profiles show that repeated CPU uploads dominate the volume frame.
        let mut staging = Vec::new();
        staging.try_reserve_exact(bytes).map_err(|_| bounds())?;
        staging.resize(bytes, 0);
        for (i, cell) in values.chunks_exact(channels).enumerate() {
            let offset = (i / width) * self.row as usize + (i % width) * 4 * channel_bytes;
            for (c, &v) in cell.iter().enumerate() {
                let offset = offset + c * channel_bytes;
                if format == TextureFormat::Rgba16Float {
                    staging[offset..offset + 2].copy_from_slice(&(types::half_of_float(v) as u16).to_le_bytes());
                } else {
                    staging[offset..offset + 4].copy_from_slice(&(v as f32).to_le_bytes());
                }
            }
        }
        let upload = gpu(b::create_buffer(device, BufferDescriptor {
            label: Some("Flow volume upload".into()), size: self.bytes, usage: vec![BufferUsage::CopySrc],
        }, Some(Memory::Shared)))?;
        let written = gpu(b::write_buffer(&upload, 0, &staging)).and_then(|()| one_pass(queue, &|commands| {
            let blit = gpu(b::blit_encoder(commands))?;
            let copied = self.encode_copy(&blit, &upload);
            copied.and(gpu(b::end_blit(&blit)))
        }));
        written.and(gpu(b::destroy_buffer(&upload)))
    }
}

impl Drop for VolumeTexture {
    fn drop(&mut self) { let _ = b::destroy_texture(&self.texture); }
}

/// Include these Lisp declarations when compiling a kernel over packed half grids.
pub const PACKED_HALF_RAYS: &str = include_str!("../../flow_shader/packed_half.rays");

/// IEEE binary16 samples packed in x-fast order. Word i contains samples 2i (low 16 bits)
/// and 2i+1 (high 16 bits). The odd tail's high lane is zero after a host upload.
/// Keep the owner alive until all dispatches using its buffer complete.
pub struct PackedHalfGrid {
    buffer: Buffer,
    samples: i64,
}

impl PackedHalfGrid {
    /// Storage for a device writer of packed pairs. The writer owns initialization.
    pub fn create(device: &Device, samples: i64) -> Result<Self, Diagnostic> {
        if samples <= 0 { return Err(bounds()); }
        let size = (samples / 2 + samples % 2).checked_mul(4).ok_or_else(bounds)?;
        let buffer = gpu(b::create_buffer(device, BufferDescriptor {
            label: Some("Flow packed half grid".into()), size,
            usage: vec![BufferUsage::Storage, BufferUsage::CopySrc, BufferUsage::CopyDst],
        }, Some(Memory::Shared)))?;
        Ok(Self { buffer, samples })
    }

    pub fn upload(device: &Device, values: &[f64]) -> Result<Self, Diagnostic> {
        if values.iter().any(|v| !v.is_finite() || v.abs() > 65504.0) { return Err(bounds()); }
        let samples = i64::try_from(values.len()).map_err(|_| bounds())?;
        let grid = Self::create(device, samples)?;
        let mut bytes = Vec::new();
        let len = usize::try_from(b::buffer_size(grid.buffer())).map_err(|_| bounds())?;
        bytes.try_reserve_exact(len).map_err(|_| bounds())?;
        for &value in values {
            bytes.extend_from_slice(&(types::half_of_float(value) as u16).to_le_bytes());
        }
        bytes.resize(len, 0);
        gpu(b::write_buffer(grid.buffer(), 0, &bytes))?;
        Ok(grid)
    }

    pub fn buffer(&self) -> &Buffer { &self.buffer }
    pub fn sample_count(&self) -> i64 { self.samples }
}

impl Drop for PackedHalfGrid {
    fn drop(&mut self) { let _ = b::destroy_buffer(&self.buffer); }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn mock_packed_half_storage() {
        let (driver, control) = ogpu_mock::backend_mock::create();
        let device = b::create_device(driver).unwrap();
        let values = [1.0, -0.5, 2.0f64.powi(-24), -0.0, 65504.0];
        let grid = PackedHalfGrid::upload(&device, &values).unwrap();
        assert_eq!(grid.sample_count(), 5);
        assert_eq!(b::buffer_size(grid.buffer()), 12);
        let actual = b::read_buffer(grid.buffer(), 0, 12).unwrap();
        let words = actual.chunks_exact(4).map(|w| u32::from_le_bytes(w.try_into().unwrap()));
        assert!(words.eq([0xb8003c00, 0x80000001, 0x00007bff]));
        assert!(PackedHalfGrid::upload(&device, &[65505.0]).is_err());
        assert!(PackedHalfGrid::upload(&device, &[]).is_err());
        drop(grid);
        b::destroy_device(&device).unwrap();
        assert_eq!(ogpu_mock::backend_mock::live_counts(&control), (0, 0, 0, 0, 0));
    }

    #[test]
    fn mock_volume_blit_and_upload() {
        let (driver, control) = ogpu_mock::backend_mock::create();
        let device = b::create_device(driver).unwrap();
        let queue = b::create_queue(&device).unwrap();
        assert!(VolumeTexture::create(&device, [0, 2, 2], TextureFormat::Rgba16Float).is_err());
        let wide = VolumeTexture::create(&device, [2, 2, 2], TextureFormat::Rgba32Float).unwrap();
        let (row, image, bytes) = wide.copy_layout();
        assert_eq!((row, image, bytes), (256, 512, 1024));
        assert_eq!(b::texture_descriptor(wide.texture()).depth, 2);
        let source = b::create_buffer(&device, BufferDescriptor {
            label: None, size: bytes, usage: vec![BufferUsage::Storage, BufferUsage::CopySrc],
        }, Some(Memory::Shared)).unwrap();
        let row0: Vec<u8> = (0..32).collect();
        let row1: Vec<u8> = (32..64).collect();
        b::write_buffer(&source, 0, &row0).unwrap();
        b::write_buffer(&source, row, &row1).unwrap();
        b::write_buffer(&source, image, &row1).unwrap();
        one_pass(&queue, &|commands| {
            let blit = b::blit_encoder(commands).unwrap();
            wide.encode_copy(&blit, &source).unwrap();
            b::end_blit(&blit).unwrap();
            Ok(())
        }).unwrap();
        assert_eq!(b::read_texture(wide.texture(), 32).unwrap(), [row0, row1].concat());
        b::destroy_buffer(&source).unwrap();
        drop(wide);

        let half = VolumeTexture::create(&device, [2, 1, 1], TextureFormat::Rgba16Float).unwrap();
        assert_eq!(b::texture_descriptor(half.texture()).depth, 2);
        assert!(half.upload(&device, &queue, 1, &[1.0, f64::INFINITY]).is_err());
        assert!(half.upload(&device, &queue, 1, &[1.0]).is_err());
        half.upload(&device, &queue, 3, &[1.0, -0.5, 0.25, 2.0, -0.0, 0.0]).unwrap();
        let expected = [0x3c00u16, 0xb800, 0x3400, 0, 0x4000, 0x8000, 0, 0];
        assert_eq!(b::read_texture(half.texture(), 16).unwrap(), expected.into_iter().flat_map(u16::to_le_bytes).collect::<Vec<_>>());
        drop(half);
        b::destroy_queue(&queue).unwrap();
        b::destroy_device(&device).unwrap();
        assert_eq!(ogpu_mock::backend_mock::live_counts(&control), (0, 0, 0, 0, 0));
    }
}
