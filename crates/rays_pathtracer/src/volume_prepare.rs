use crate::frame_data::{buffer, gpu_err, put_f32, put_u32};
use crate::volume::SceneVolume;
use ogpu_core::backend::{self as b, Buffer, Device, Library, Pipeline, Queue, Sampler, Texture};
use ogpu_core::shader::{self, Binding, BindingKind, EntryPoint, Stage};
use ogpu_core::types::{AddressMode, BufferUsage, Extent, Memory, MipFilter, SamplerDescriptor, SamplerFilter, TextureDescriptor, TextureFormat, TextureUsage};

pub(crate) const DENSITY_TEXTURE_BINDING: i64 = 29;

pub(crate) struct SampledDensity {
    pub texture: Texture,
    pub sampler: Sampler,
}

impl SampledDensity {
    pub fn from_buffer(device: &Device, queue: &Queue, size: [usize; 3], density: &Buffer) -> Result<Self, String> {
        Self::make(device, size, |texture, extent| {
            let commands = b::begin_commands(queue)?;
            let result = (|| {
                let blit = b::blit_encoder(&commands)?;
                let row = extent.width * 4;
                let copied = b::buffer_to_texture(&blit, density, Some(0), row, row * extent.height,
                    texture, Some(0), None, extent);
                copied.and(b::end_blit(&blit))?;
                let receipt = b::commit(&commands)?;
                b::complete_through(queue, receipt.epoch)
            })();
            if result.is_err() { let _ = b::abandon(&commands); }
            result
        })
    }

    pub fn from_host(device: &Device, queue: &Queue, size: [usize; 3], density: &[f64]) -> Result<Self, String> {
        let bytes: Vec<_> = density.iter().flat_map(|&rho| (rho as f32).to_le_bytes()).collect();
        let staging = buffer(Memory::Shared, vec![BufferUsage::CopySrc], device, "pathtracer density upload", bytes.len() as i64)?;
        let result = b::write_buffer(&staging, 0, &bytes).map_err(gpu_err)
            .and_then(|_| Self::from_buffer(device, queue, size, &staging));
        let _ = b::destroy_buffer(&staging);
        result
    }

    fn make(device: &Device, size: [usize; 3], upload: impl FnOnce(&Texture, Extent) -> Result<(), ogpu_core::error::Error>) -> Result<Self, String> {
        let [width, height, depth] = size.map(|n| n as i64);
        let texture = b::create_volume_texture(device, TextureDescriptor {
            label: Some("pathtracer sampled density".into()), width, height, depth,
            mip_levels: 1, sample_count: 1, format: TextureFormat::R32Float,
            usage: vec![TextureUsage::TextureBinding, TextureUsage::TextureCopyDst],
        }).map_err(gpu_err)?;
        let sampler = upload(&texture, Extent { width, height, depth }).and_then(|_| b::create_sampler(device, SamplerDescriptor {
            label: Some("pathtracer trilinear density sampler".into()),
            min_filter: SamplerFilter::Linear, mag_filter: SamplerFilter::Linear, mip_filter: MipFilter::NoMip,
            address_u: AddressMode::ClampToEdge, address_v: AddressMode::ClampToEdge,
            lod_min: 0., lod_max: 0., max_anisotropy: 1,
        }));
        match sampler {
            Ok(sampler) => Ok(Self { texture, sampler }),
            Err(error) => { let _ = b::destroy_texture(&texture); Err(gpu_err(error)) }
        }
    }
}

impl Drop for SampledDensity {
    fn drop(&mut self) {
        let _ = b::destroy_sampler(&self.sampler);
        let _ = b::destroy_texture(&self.texture);
    }
}

const GROUP: i64 = 64;
const ROW: i64 = flow_shader::emit::NATIVE_ROW_THREADS;

/// One compute pass over a volume's bricks, one lane a brick: buffers 0-2 are storage, 3 the parameters.
pub(crate) struct Prepare {
    library: Library,
    pipeline: Pipeline,
}

impl Prepare {
    /// Scaled (or prefiltered) density and its brick majorants.
    pub fn new(device: &Device) -> Result<Self, String> {
        Self::compile(device, "volume_prepare", include_bytes!("volume_prepare.metal"), include_bytes!("volume_prepare.spv"))
    }

    /// The binary16 dye table (`volume::Dye::table`) and its brick bounds, from a resident vec3 dye grid.
    pub fn dye(device: &Device) -> Result<Self, String> {
        Self::compile(device, "dye_prepare", include_bytes!("dye_prepare.metal"), include_bytes!("dye_prepare.spv"))
    }

    fn compile(device: &Device, entry: &str, metal: &[u8], spirv: &[u8]) -> Result<Self, String> {
        let backend = ogpu_core::impl_::backend().map_err(gpu_err)?;
        let bytes = match backend.as_str() {
            "metal" => metal,
            "vulkan" => spirv,
            _ => return Err(format!("Resident volume preparation is unavailable on {backend}")),
        };
        let bindings: Vec<_> = (0..=3).map(|binding| Binding {
            group: 0,
            binding,
            kind: if binding == 3 { BindingKind::UniformBuffer } else { BindingKind::StorageBuffer },
            visibility: vec![Stage::Compute],
        }).collect();
        let shader = shader::create(shader::Descriptor {
            backend,
            label: Some(format!("pathtracer-{entry}")),
            bytes: bytes.to_vec(),
            entry_points: vec![EntryPoint { name: entry.into(), stage: Stage::Compute }],
            bindings: bindings.clone(),
        }).map_err(gpu_err)?;
        let library = b::create_library(device, &shader).map_err(gpu_err)?;
        match b::create_compute_pipeline_from(&library, entry, None, &bindings) {
            Ok(pipeline) => Ok(Self { library, pipeline }),
            Err(error) => {
                let _ = b::destroy_library(&library);
                Err(gpu_err(error))
            }
        }
    }

    pub fn prepare(&self, device: &Device, queue: &Queue, volume: &SceneVolume, density: &Buffer) -> Result<(Buffer, Buffer), String> {
        let medium = &volume.description;
        medium.validate_medium()?;
        if !(volume.density_scale >= 0. && (volume.density_scale as f32).is_finite()) {
            return Err("path tracer volume density scale must be finite and nonnegative".into());
        }
        if let Some(temperature) = &medium.temperature
            && (!temperature.emission.iter().all(|&v| v >= 0. && (v as f32).is_finite())
                || !(temperature.threshold.unwrap_or(0.) as f32).is_finite())
        {
            return Err("path tracer volume needs finite temperature coefficients".into());
        }
        let cells = cells(medium.resolution)?;
        if b::buffer_size(density) < cells * 4 {
            return Err("path tracer resident density is smaller than the volume".into());
        }
        let mut params = [0; 32];
        put_f32(&mut params, 16, volume.density_scale);
        put_f32(&mut params, 20, medium.look.density_floor);
        put_f32(&mut params, 24, medium.look.density_gamma);
        let halo = medium.density_halo() as f64;
        put_f32(&mut params, 28, if medium.look.prefilter_density { -halo } else { halo });
        self.run(device, queue, medium.resolution, density, ("pathtracer-resident-density", cells * 4), &mut params)
    }

    /// `absorption[i]` is dye i's RGB absorption with the density scale applied.
    pub fn prepare_dye(&self, device: &Device, queue: &Queue, resolution: [usize; 3], absorption: [[f64; 3]; 3], dye: &Buffer) -> Result<(Buffer, Buffer), String> {
        if absorption.iter().flatten().any(|&c| !(c >= 0. && (c as f32).is_finite())) {
            return Err("path tracer dye absorption must be finite and nonnegative".into());
        }
        let cells = cells(resolution)?;
        if b::buffer_size(dye) < cells * 12 {
            return Err("path tracer resident dye is smaller than the volume".into());
        }
        let mut params = [0; 64];
        for (i, rgb) in absorption.iter().enumerate() {
            for (c, &value) in rgb.iter().enumerate() {
                put_f32(&mut params, 16 + 16 * i + 4 * c, value);
            }
        }
        // three binary16 values a cell, in whole words
        self.run(device, queue, resolution, dye, ("pathtracer-dye", (cells * 6 + 3) / 4 * 4), &mut params)
    }

    /// Fills the shape words of `params` and returns the per-cell output and the brick bounds.
    fn run(&self, device: &Device, queue: &Queue, resolution: [usize; 3], input: &Buffer, (label, size): (&str, i64), params: &mut [u8]) -> Result<(Buffer, Buffer), String> {
        let bricks = resolution.map(|n| n.div_ceil(8)).into_iter().product::<usize>() as i64;
        let cells = buffer(Memory::DeviceLocal, vec![BufferUsage::Storage, BufferUsage::CopySrc], device, label, size)?;
        let bounds = match buffer(Memory::DeviceLocal, vec![BufferUsage::Storage], device, "pathtracer-resident-majorants", bricks * 4) {
            Ok(buffer) => buffer,
            Err(error) => {
                let _ = b::destroy_buffer(&cells);
                return Err(error);
            }
        };
        let (width, height) = if bricks <= 65_535 * GROUP { (bricks, 1) } else { (ROW, (bricks + ROW - 1) / ROW) };
        for (i, n) in resolution.into_iter().enumerate() {
            put_u32(params, 4 * i, n as i64);
        }
        put_u32(params, 12, width);
        let result = (|| {
            let commands = b::begin_commands(queue)?;
            let submit = (|| {
                let encoder = b::compute_encoder(&commands)?;
                let encoded = (|| {
                    b::set_pipeline(&encoder, &self.pipeline)?;
                    b::set_buffer(&encoder, 0, input)?;
                    b::set_buffer(&encoder, 1, &cells)?;
                    b::set_buffer(&encoder, 2, &bounds)?;
                    b::set_bytes(&encoder, 3, params)?;
                    b::dispatch_threads(&encoder, (width, height, 1), (GROUP, 1, 1))
                })();
                encoded.and(b::end_compute(&encoder))?;
                b::commit(&commands)
            })();
            match submit {
                Ok(receipt) => b::complete_through(queue, receipt.epoch),
                Err(error) => {
                    let _ = b::abandon(&commands);
                    Err(error)
                }
            }
        })();
        if let Err(error) = result {
            let _ = b::destroy_buffer(&cells);
            let _ = b::destroy_buffer(&bounds);
            return Err(gpu_err(error));
        }
        Ok((cells, bounds))
    }
}

fn cells(resolution: [usize; 3]) -> Result<i64, String> {
    Ok(resolution.into_iter().try_fold(1usize, usize::checked_mul)
        .filter(|&n| n > 0 && n <= i32::MAX as usize)
        .ok_or("invalid path tracer volume resolution")? as i64)
}

impl Drop for Prepare {
    fn drop(&mut self) {
        let _ = b::destroy_pipeline(&self.pipeline);
        let _ = b::destroy_library(&self.library);
    }
}
