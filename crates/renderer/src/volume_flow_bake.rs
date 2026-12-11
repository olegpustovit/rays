//! A device-side bake shared by the raster and path-traced volume grids.

use ogpu_core::backend::{self as b, Buffer, Device, Library, Pipeline, Queue};
use ogpu_core::error::{self, Error, ErrorKind};
use ogpu_core::shader::{self, Binding, BindingKind, EntryPoint, Stage};
use ogpu_core::types::{BufferDescriptor, BufferUsage, Memory};
use scene_core::volume::{self, Medium, Volume};

const ENTRY: &str = "volume_flow_bake";
const GROUP: i64 = 128;

#[derive(Clone)]
pub struct Input {
    volume: Volume,
    medium: Medium,
}

impl Input {
    pub fn new(volume: &Volume, medium: Medium) -> Option<Self> {
        (volume::flow_map(volume).is_some() && medium.flow_strength != 0.
            && medium.flow_frequency != 0. && medium.density_scale != 0.)
            .then(|| Self { volume: volume.clone(), medium })
    }

    pub fn key(&self) -> [u64; 7] {
        let m = &self.medium;
        [m.flow_strength, m.flow_frequency, m.flow_phase.rem_euclid(1.), m.density_scale,
            m.look.density_floor, m.look.density_gamma, f64::from(m.emission.scale > 0.)].map(f64::to_bits)
    }

    pub fn stationary(&self) -> bool {
        volume::flow_map(&self.volume).unwrap().iter().all(|&x| x == 0.)
    }

    pub fn has_temperature(&self) -> bool {
        volume::has_temperature(&self.volume) || self.medium.emission.scale > 0.
    }
}

pub struct BakedGrid {
    pub density: Buffer,
    pub temperature: Option<Buffer>,
}

impl Drop for BakedGrid {
    fn drop(&mut self) {
        let _ = b::destroy_buffer(&self.density);
        if let Some(temperature) = &self.temperature {
            let _ = b::destroy_buffer(temperature);
        }
    }
}

struct Upload(Option<Buffer>);

impl Drop for Upload {
    fn drop(&mut self) {
        if let Some(buffer) = &self.0 {
            let _ = b::destroy_buffer(buffer);
        }
    }
}

fn allocate(device: &Device, label: &str, size: i64, memory: Memory) -> Result<Buffer, Error> {
    b::create_buffer(device, BufferDescriptor {
        label: Some(label.into()), size, usage: vec![BufferUsage::Storage],
    }, Some(memory))
}

fn upload(device: &Device, label: &str, values: impl ExactSizeIterator<Item = f64>) -> Result<Upload, Error> {
    let mut bytes = Vec::new();
    bytes.try_reserve_exact(values.len() * 4)
        .map_err(|_| error::make(ENTRY, ErrorKind::Capacity, "cannot allocate flow bake upload"))?;
    for value in values {
        if !(value as f32).is_finite() {
            return Err(invalid("flow bake values must fit in float32"));
        }
        bytes.extend_from_slice(&(value as f32).to_le_bytes());
    }
    let buffer = Upload(Some(allocate(device, label, bytes.len() as i64, Memory::Shared)?));
    b::write_buffer(buffer.0.as_ref().unwrap(), 0, &bytes)?;
    Ok(buffer)
}

fn invalid(message: &str) -> Error {
    error::make(ENTRY, ErrorKind::InvalidArgument, message)
}

pub struct Bake {
    library: Library,
    pipeline: Pipeline,
}

impl Bake {
    pub fn new(device: &Device) -> Result<Self, Error> {
        let backend = ogpu_core::impl_::backend()?;
        let bytes = match backend.as_str() {
            "metal" => include_bytes!("volume_flow_bake.metal").as_slice(),
            "vulkan" => include_bytes!("volume_flow_bake.spv").as_slice(),
            _ => return Err(error::make(ENTRY, ErrorKind::Unsupported, "flow bake needs Metal or Vulkan")),
        };
        let bindings: Vec<_> = (0..=3).map(|binding| Binding {
            group: 0,
            binding,
            kind: if binding == 3 { BindingKind::UniformBuffer } else { BindingKind::StorageBuffer },
            visibility: vec![Stage::Compute],
        }).collect();
        let shader = shader::create(shader::Descriptor {
            backend,
            label: Some(ENTRY.into()),
            bytes: bytes.to_vec(),
            entry_points: vec![EntryPoint { name: ENTRY.into(), stage: Stage::Compute }],
            bindings: bindings.clone(),
        })?;
        let library = b::create_library(device, &shader)?;
        match b::create_compute_pipeline_from(&library, ENTRY, None, &bindings) {
            Ok(pipeline) => Ok(Self { library, pipeline }),
            Err(error) => {
                let _ = b::destroy_library(&library);
                Err(error)
            }
        }
    }

    pub fn run(&self, device: &Device, queue: &Queue, input: &Input) -> Result<BakedGrid, Error> {
        let v = &input.volume;
        let m = input.medium;
        let shape = volume::resolution(v);
        let cells = shape.into_iter().try_fold(1i64, i64::checked_mul)
            .filter(|&n| n > 0 && n <= i64::from(i32::MAX) / 3)
            .ok_or_else(|| invalid("flow bake density resolution exceeds packed grid limits"))?;
        let size = volume::size(v);
        let frequency = m.flow_frequency;
        let raw = volume::density(v);
        let offsets = volume::flow_map(v).unwrap();
        let safe_frequency = |x: f64| ((x * frequency) as f32).abs() <= f32::MAX / 16.;
        if !(0. ..=1.).contains(&m.flow_strength) || !(frequency >= 0. && (frequency as f32).is_finite())
            || !m.flow_phase.is_finite() || !(m.density_scale >= 0. && (m.density_scale as f32).is_finite())
            || ![size.x, size.y, size.z].into_iter().all(|v| (v as f32).is_finite() && v as f32 > 0. && safe_frequency(v))
            || !offsets.iter().copied().all(safe_frequency)
        {
            return Err(invalid("flow bake needs finite size, offsets and detail settings"));
        }
        let look = volume::look(m.look).map_err(|message| invalid(&message))?;
        if !(look.density_floor as f32).is_finite() || look.density_gamma as f32 == 0. {
            return Err(invalid("flow bake density remap must fit in float32"));
        }
        let max_raw = raw.iter().copied().fold(0., f64::max) * m.density_scale;
        let sigma = m.absorption.x.max(m.absorption.y).max(m.absorption.z)
            + m.scattering.x.max(m.scattering.y).max(m.scattering.z);
        let bound = look.remap(max_raw) * (1. + m.flow_strength) * sigma.max(1.);
        if !(max_raw as f32).is_finite() || !((bound * (1. + 128. * f32::EPSILON as f64)) as f32).is_finite() {
            return Err(invalid("flow bake density or extinction exceeds float32"));
        }
        let density = upload(device, "flow-bake-density-input", raw.iter().copied())?;
        let offsets = upload(device, "flow-bake-offsets", offsets.iter().copied())?;
        let mut baked = BakedGrid {
            density: allocate(device, "flow-baked-density", cells * 4, Memory::DeviceLocal)?,
            temperature: None,
        };
        let width = cells.min(1 << 20);
        let height = (cells + width - 1) / width;
        let mut params = [0; 64];
        for (i, n) in shape.into_iter().chain([width]).enumerate() {
            params[i * 4..i * 4 + 4].copy_from_slice(&(n as u32).to_le_bytes());
        }
        let values = [size.x, size.y, size.z, frequency, m.flow_phase.rem_euclid(1.),
            m.flow_strength, m.density_scale, look.density_floor, look.density_gamma];
        for (slot, value) in params[16..].chunks_exact_mut(4).zip(values) {
            slot.copy_from_slice(&(value as f32).to_le_bytes());
        }
        let commands = b::begin_commands(queue)?;
        let submit = (|| {
            let encoder = b::compute_encoder(&commands)?;
            let encoded = (|| {
                b::set_pipeline(&encoder, &self.pipeline)?;
                b::set_buffer(&encoder, 0, density.0.as_ref().unwrap())?;
                b::set_buffer(&encoder, 1, offsets.0.as_ref().unwrap())?;
                b::set_buffer(&encoder, 2, &baked.density)?;
                b::set_bytes(&encoder, 3, &params)?;
                b::dispatch_threads(&encoder, (width, height, 1), (GROUP, 1, 1))
            })();
            encoded.and(b::end_compute(&encoder))?;
            b::commit(&commands)
        })();
        match submit {
            Ok(receipt) => crate::scene_execution::complete_raster_pass(queue, receipt, ENTRY)?,
            Err(error) => {
                let _ = b::abandon(&commands);
                return Err(error);
            }
        }
        // Emission without an explicit temperature retains the original scaled density as heat.
        baked.temperature = match volume::temperature(v) {
            Some(temperature) => Some(upload(device, "flow-bake-temperature", temperature.iter().copied())?),
            None if m.emission.scale > 0. => Some(upload(device, "flow-bake-heat", raw.iter().map(|d| d.max(0.) * m.density_scale))?),
            None => None,
        }.and_then(|mut upload| upload.0.take());
        Ok(baked)
    }
}

impl Drop for Bake {
    fn drop(&mut self) {
        let _ = b::destroy_pipeline(&self.pipeline);
        let _ = b::destroy_library(&self.library);
    }
}
