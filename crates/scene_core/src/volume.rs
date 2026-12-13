//! Volumetric scene objects, medium parameters, 3D Rgba16Float texture packing, and the CPU
//! reference ray marcher and light-volume evaluator (proposal section 6.3, specification/volume.md).
use crate::{camera, light};
use rays_math::{color, mat4, vec3};
use std::f64::consts::PI;
use std::sync::{Arc, OnceLock};

/// Maximum lights evaluated per volume draw and light-volume dispatch.
/// ponytail: 16 lights fit in the 1792-byte volume uniform block; raise or move to a separate
/// light buffer when scenes need more than 16 volumetric lights.
pub const MAX_VOLUME_LIGHTS: usize = 16;

pub const DEFAULT_STEPS: i64 = 64;
pub const DEFAULT_LIGHT_STEPS: i64 = 32;
pub const MAX_STEPS: i64 = 512;
pub const MAX_LIGHT_STEPS: i64 = 256;

/// Transmittance cutoff in every channel for early ray termination (proposal section 6.3).
pub const TRANSMITTANCE_CUTOFF: f64 = 0.01;

/// Temperature-driven volume emission: `color * scale * max(0, temperature - threshold)`.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Emission {
    pub color: vec3::T,
    pub scale: f64,
    pub threshold: f64,
}

/// How temperature colours emission: `Constant` is `color * scale * heat`; `Blackbody` is
/// `color * scale * blackbody(heat * kelvin)`, with heat = max(0, temperature - threshold).
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Ramp {
    #[default]
    Constant,
    Blackbody,
}

/// Look controls of `scene/volume` on top of the physical medium. `Look::default()` is the
/// renderers' behaviour before these existed, bit for bit (every renderer branches on it).
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Look {
    /// Smooth cubic B-spline density reconstruction for path tracing.
    pub cubic_density: bool,
    /// A one-cell binomial density filter before path-traced interpolation.
    pub prefilter_density: bool,
    /// Density remap per sample on the scaled density: `max(0, rho - floor)^gamma`.
    pub density_floor: f64,
    pub density_gamma: f64,
    pub ramp: Ramp,
    /// Kelvin per unit of heat for `Ramp::Blackbody`.
    pub kelvin: f64,
    /// Dual-lobe phase `(1 - mix) HG(phase_g) + mix HG(phase_back)`; mix 0 is one lobe.
    pub phase_back: f64,
    pub phase_mix: f64,
    /// Multiple-scattering octaves (Wrenninge 2013): octave i scales scattering, extinction toward
    /// the light and both lobes' eccentricity by `octave_falloff^i`. 1 is single scattering.
    pub octaves: i64,
    pub octave_falloff: f64,
    /// The raster light bake's cells per axis at most (`light_resolution_max`).
    pub light_resolution: i64,
}

pub const MAX_OCTAVES: i64 = 8;
pub const MAX_LIGHT_RESOLUTION: i64 = 256;

impl Default for Look {
    fn default() -> Look {
        Look {
            cubic_density: false,
            prefilter_density: false,
            density_floor: 0.0,
            density_gamma: 1.0,
            ramp: Ramp::Constant,
            kelvin: 1000.0,
            phase_back: 0.0,
            phase_mix: 0.0,
            octaves: 1,
            octave_falloff: 0.5,
            light_resolution: LIGHT_RESOLUTION_MAX,
        }
    }
}

impl Look {
    /// Whether the density remap is not the identity.
    pub fn remaps(&self) -> bool {
        self.density_floor != 0.0 || self.density_gamma != 1.0
    }

    /// The remapped density of a scaled, nonnegative sample (the identity when `!remaps()`).
    pub fn remap(&self, rho: f64) -> f64 {
        if self.remaps() { (rho - self.density_floor).max(0.0).powf(self.density_gamma) } else { rho }
    }

    /// The phase function at `cos_theta` with both lobes' eccentricity scaled by `k`.
    pub fn phase(&self, cos_theta: f64, g: f64, k: f64) -> f64 {
        if self.phase_mix > 0.0 {
            (1.0 - self.phase_mix) * henyey_greenstein(cos_theta, g * k) + self.phase_mix * henyey_greenstein(cos_theta, self.phase_back * k)
        } else {
            henyey_greenstein(cos_theta, g * k)
        }
    }
}

/// Validate a look's ranges.
pub fn look(l: Look) -> Result<Look, String> {
    let fin = |x: f64| x.is_finite();
    if !fin(l.density_floor) || l.density_floor < 0.0 || !fin(l.density_gamma) || l.density_gamma <= 0.0 || l.density_gamma > 16.0 {
        return Err("Volume.look: density_floor must be >= 0 and density_gamma in (0, 16]".to_owned());
    }
    if !fin(l.kelvin) || l.kelvin < 0.0 || l.kelvin > 100_000.0 {
        return Err("Volume.look: emission_kelvin must be in [0, 100000]".to_owned());
    }
    if !fin(l.phase_back) || l.phase_back <= -1.0 || l.phase_back >= 1.0 || !fin(l.phase_mix) || !(0.0..=1.0).contains(&l.phase_mix) {
        return Err("Volume.look: phase_back must be in (-1, 1) and phase_mix in [0, 1]".to_owned());
    }
    if !(1..=MAX_OCTAVES).contains(&l.octaves) || !fin(l.octave_falloff) || !(0.0..=1.0).contains(&l.octave_falloff) {
        return Err(format!("Volume.look: scatter_octaves must be in 1..={MAX_OCTAVES} and octave_falloff in [0, 1]"));
    }
    if !(2..=MAX_LIGHT_RESOLUTION).contains(&l.light_resolution) {
        return Err(format!("Volume.look: light_resolution must be in 2..={MAX_LIGHT_RESOLUTION}"));
    }
    Ok(l)
}

/// Planck's law sampled at 630, 532 and 465 nm (constants: second radiation constant over each
/// wavelength, in kelvin), relative to the red sample and white-balanced so 6500 K is [1 1 1].
pub const BLACKBODY_C: [f64; 3] = [22837.730158730159, 27044.680451127821, 30941.440860215054];
pub const BLACKBODY_A: [f64; 2] = [1.9381797505019653, 3.5550513109028068];

/// Linear RGB blackbody emission at `kelvin`: the white-balanced Planck chromaticity times
/// `(K / 1000)^4` (Stefan-Boltzmann, 1 at 1000 K). Deep red near 1000 K, orange at 2000 K,
/// yellow-white at 4000 K. Zero at K <= 0. `volume.rays` and `volume_transport.rays` mirror it.
pub fn blackbody(kelvin: f64) -> vec3::T {
    if kelvin <= 0.0 {
        return vec3::zero();
    }
    let k = kelvin.clamp(1.0, 100_000.0);
    let [cr, cg, cb] = BLACKBODY_C;
    let red = 1.0 - (-cr / k).exp();
    let channel = |a: f64, c: f64| a * ((cr - c) / k).exp() * red / (1.0 - (-c / k).exp());
    let intensity = (kelvin * 0.001).powi(4);
    vec3::create(intensity, intensity * channel(BLACKBODY_A[0], cg), intensity * channel(BLACKBODY_A[1], cb))
}

/// Physical medium parameters for `scene/volume`.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Medium {
    pub absorption: vec3::T,
    pub scattering: vec3::T,
    pub spectral: bool,
    pub flow_strength: f64,
    pub flow_frequency: f64,
    pub flow_phase: f64,
    pub flow_per_sample: bool,
    pub phase_g: f64,
    pub emission: Emission,
    pub density_scale: f64,
    pub steps: i64,
    pub light_steps: i64,
    pub look: Look,
    /// Linear RGB absorption per unit concentration of each channel of the volume's vec3 `dye` grid.
    /// Any nonzero entry makes the path tracer add the dyes' per-voxel absorption to `absorption` * density.
    pub dye_absorption: [vec3::T; 3],
}

/// The emitted radiance per unit length of a sample at `heat` = max(0, temperature - threshold).
pub fn emitted(medium: &Medium, heat: f64) -> vec3::T {
    match medium.look.ramp {
        Ramp::Constant => vec3::scale(medium.emission.color, heat * medium.emission.scale),
        Ramp::Blackbody => mul3(medium.emission.color, vec3::scale(blackbody(heat * medium.look.kelvin), medium.emission.scale)),
    }
}

/// Density (and temperature) a device holds, from a resident solver step. `read` copies them to
/// the host (once, on first CPU use); `buffers`, on the thread that owns the device, gives the
/// native storage a renderer fills its volume texture from (`renderer`'s own handle type).
pub trait DeviceVolume: Send + Sync {
    fn has_temperature(&self) -> bool;
    fn read(&self) -> Result<(Arc<Vec<f64>>, Option<Arc<Vec<f64>>>), String>;
    fn buffers(&self) -> Option<Box<dyn std::any::Any>>;
    /// Whether the device also holds a vec3 dye grid, its host copy (read on first use, for CPU
    /// consumers) and, on the device thread, its native storage (three floats a cell), like `buffers`.
    fn has_dye(&self) -> bool { false }
    fn read_dye(&self) -> Result<Arc<Vec<f64>>, String> { Err("this device volume has no dye grid".into()) }
    fn dye_buffer(&self) -> Option<Box<dyn std::any::Any>> { None }
}

struct VolumeData {
    resolution: [i64; 3],
    origin: vec3::T,
    size: vec3::T,
    /// given at creation, or read once from `device` on first CPU use (empty if that read failed)
    host: OnceLock<(Arc<Vec<f64>>, Option<Arc<Vec<f64>>>)>,
    device: Option<Arc<dyn DeviceVolume>>,
    flow_map: Option<Arc<Vec<f64>>>,
    /// three values per cell, given at creation or read once from `device` (empty if that read failed)
    dye: OnceLock<Option<Arc<Vec<f64>>>>,
}

impl VolumeData {
    fn host(&self) -> &(Arc<Vec<f64>>, Option<Arc<Vec<f64>>>) {
        self.host.get_or_init(|| match self.device.as_ref().map(|d| d.read()) {
            Some(Ok(read)) => read,
            _ => (Arc::new(Vec::new()), None),
        })
    }
}

/// Immutable 3D grid payload for `scene/volume`. Shares grid storage by `Arc` with cooked SOP
/// volumes (cell (i, j, k) at `i + nx * (j + ny * k)`, x fastest, cell centres at
/// `origin + ([i, j, k] + 0.5) * size / resolution`).
#[derive(Clone)]
pub struct Volume(Arc<VolumeData>);

/// Result of marching one camera ray through a volume box.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct MarchResult {
    /// Premultiplied in-scattered and emitted radiance accumulated along the ray.
    pub radiance: vec3::T,
    /// Per-channel transmittance through the volume segment.
    pub transmittance: vec3::T,
}

fn non_neg_vec3(v: vec3::T) -> bool {
    v.x.is_finite() && v.y.is_finite() && v.z.is_finite() && v.x >= 0.0 && v.y >= 0.0 && v.z >= 0.0
}

fn finite_vec3(v: vec3::T) -> bool {
    v.x.is_finite() && v.y.is_finite() && v.z.is_finite()
}

pub fn no_emission() -> Emission {
    Emission { color: vec3::zero(), scale: 0.0, threshold: 0.0 }
}

pub fn emission(color: vec3::T, scale: f64, threshold: f64) -> Result<Emission, String> {
    if !non_neg_vec3(color) {
        return Err("Volume.emission: color must be finite and non-negative".to_owned());
    }
    if !scale.is_finite() || scale < 0.0 {
        return Err("Volume.emission: scale must be finite and non-negative".to_owned());
    }
    if !threshold.is_finite() {
        return Err("Volume.emission: threshold must be finite".to_owned());
    }
    Ok(Emission { color, scale, threshold })
}

pub fn default_medium() -> Medium {
    Medium {
        absorption: vec3::zero(),
        scattering: vec3::create(1.0, 1.0, 1.0),
        spectral: false,
        flow_strength: 0.,
        flow_frequency: 100.,
        flow_phase: 0.,
        flow_per_sample: false,
        phase_g: 0.0,
        emission: no_emission(),
        density_scale: 1.0,
        steps: DEFAULT_STEPS,
        light_steps: DEFAULT_LIGHT_STEPS,
        look: Look::default(),
        dye_absorption: [vec3::zero(); 3],
    }
}

pub fn medium(
    absorption: Option<vec3::T>,
    scattering: Option<vec3::T>,
    phase_g: Option<f64>,
    emission_: Option<Emission>,
    density_scale: Option<f64>,
    steps: Option<i64>,
    light_steps: Option<i64>,
) -> Result<Medium, String> {
    let absorption = absorption.unwrap_or_else(vec3::zero);
    let scattering = scattering.unwrap_or_else(|| vec3::create(1.0, 1.0, 1.0));
    let phase_g = phase_g.unwrap_or(0.0);
    let emission_ = emission_.unwrap_or_else(no_emission);
    let density_scale = density_scale.unwrap_or(1.0);
    let steps = steps.unwrap_or(DEFAULT_STEPS);
    let light_steps = light_steps.unwrap_or(DEFAULT_LIGHT_STEPS);
    if !non_neg_vec3(absorption) {
        return Err("Volume.medium: absorption must be finite and non-negative".to_owned());
    }
    if !non_neg_vec3(scattering) {
        return Err("Volume.medium: scattering must be finite and non-negative".to_owned());
    }
    if !phase_g.is_finite() || phase_g <= -1.0 || phase_g >= 1.0 {
        return Err("Volume.medium: phase_g must be in (-1, 1)".to_owned());
    }
    if !non_neg_vec3(emission_.color) || !emission_.scale.is_finite() || emission_.scale < 0.0 || !emission_.threshold.is_finite() {
        return Err("Volume.medium: emission parameters are invalid".to_owned());
    }
    if !density_scale.is_finite() || density_scale < 0.0 {
        return Err("Volume.medium: density_scale must be finite and non-negative".to_owned());
    }
    if !(1..=MAX_STEPS).contains(&steps) {
        return Err(format!("Volume.medium: steps must be in 1..={MAX_STEPS}"));
    }
    if !(1..=MAX_LIGHT_STEPS).contains(&light_steps) {
        return Err(format!("Volume.medium: light_steps must be in 1..={MAX_LIGHT_STEPS}"));
    }
    Ok(Medium { absorption, scattering, spectral: false, flow_strength: 0., flow_frequency: 100., flow_phase: 0., flow_per_sample: false, phase_g, emission: emission_, density_scale, steps, light_steps, look: Look::default(), dye_absorption: [vec3::zero(); 3] })
}

pub fn smoke(scattering: f64, absorption: f64, phase_g: f64) -> Result<Medium, String> {
    medium(
        Some(vec3::create(absorption, absorption, absorption)),
        Some(vec3::create(scattering, scattering, scattering)),
        Some(phase_g),
        None,
        None,
        None,
        None,
    )
}

pub fn ink(absorption: vec3::T, scattering: f64) -> Result<Medium, String> {
    medium(
        Some(absorption),
        Some(vec3::create(scattering, scattering, scattering)),
        Some(0.0),
        None,
        None,
        None,
        None,
    )
}

pub fn create(
    resolution: [i64; 3],
    origin: vec3::T,
    size: vec3::T,
    density: Arc<Vec<f64>>,
    temperature: Option<Arc<Vec<f64>>>,
) -> Result<Volume, String> {
    create_with_flow_map(resolution, origin, size, density, temperature, None, None)
}

pub fn create_with_flow_map(
    resolution: [i64; 3],
    origin: vec3::T,
    size: vec3::T,
    density: Arc<Vec<f64>>,
    temperature: Option<Arc<Vec<f64>>>,
    flow_map: Option<Arc<Vec<f64>>>,
    dye: Option<Arc<Vec<f64>>>,
) -> Result<Volume, String> {
    if resolution.iter().any(|&n| n <= 0) {
        return Err("Volume.create: resolution must be positive on every axis".to_owned());
    }
    let cells = resolution
        .iter()
        .try_fold(1usize, |acc, &n| usize::try_from(n).ok().and_then(|u| acc.checked_mul(u)))
        .ok_or_else(|| "Volume.create: resolution overflows cell count".to_owned())?;
    if !finite_vec3(origin) || !finite_vec3(size) || size.x <= 0.0 || size.y <= 0.0 || size.z <= 0.0 {
        return Err("Volume.create: origin must be finite and size finite and positive".to_owned());
    }
    if density.len() != cells {
        return Err("Volume.create: density length must equal nx * ny * nz".to_owned());
    }
    if !density.iter().all(|v| v.is_finite()) {
        return Err("Volume.create: density values must be finite".to_owned());
    }
    if let Some(temp) = &temperature {
        if temp.len() != cells {
            return Err("Volume.create: temperature length must equal nx * ny * nz".to_owned());
        }
        if !temp.iter().all(|v| v.is_finite()) {
            return Err("Volume.create: temperature values must be finite".to_owned());
        }
    }
    if let Some(flow) = &flow_map
        && (cells.checked_mul(3) != Some(flow.len()) || flow.iter().any(|&v| !(v as f32).is_finite()))
    {
        return Err("Volume.create: flow_map must have three finite float32 values per cell".to_owned());
    }
    if let Some(dye) = &dye
        && (cells.checked_mul(3) != Some(dye.len()) || dye.iter().any(|v| !v.is_finite()))
    {
        return Err("Volume.create: dye must have three finite values per cell".to_owned());
    }
    Ok(Volume(Arc::new(VolumeData { resolution, origin, size, host: OnceLock::from((density, temperature)), device: None, flow_map, dye: OnceLock::from(dye) })))
}

/// A volume whose grids a device holds: shape and identity need no read; `density` and
/// `temperature` read them once.
pub fn create_device(resolution: [i64; 3], origin: vec3::T, size: vec3::T, device: Arc<dyn DeviceVolume>) -> Result<Volume, String> {
    if resolution.iter().any(|&n| n <= 0) {
        return Err("Volume.create: resolution must be positive on every axis".to_owned());
    }
    if !finite_vec3(origin) || !finite_vec3(size) || size.x <= 0.0 || size.y <= 0.0 || size.z <= 0.0 {
        return Err("Volume.create: origin must be finite and size finite and positive".to_owned());
    }
    Ok(Volume(Arc::new(VolumeData { resolution, origin, size, host: OnceLock::new(), device: Some(device), flow_map: None, dye: OnceLock::new() })))
}

/// The device storage of a volume not yet read to the host.
pub fn device(v: &Volume) -> Option<&Arc<dyn DeviceVolume>> {
    v.0.device.as_ref().filter(|_| v.0.host.get().is_none())
}

/// Whether the volume has a temperature grid, without reading a device volume.
pub fn has_temperature(v: &Volume) -> bool {
    match (v.0.host.get(), &v.0.device) {
        (Some((_, t)), _) => t.is_some(),
        (None, Some(d)) => d.has_temperature(),
        (None, None) => false,
    }
}

pub fn resolution(v: &Volume) -> [i64; 3] {
    v.0.resolution
}

pub fn origin(v: &Volume) -> vec3::T {
    v.0.origin
}

pub fn size(v: &Volume) -> vec3::T {
    v.0.size
}

pub fn cells(v: &Volume) -> usize {
    (v.0.resolution[0] * v.0.resolution[1] * v.0.resolution[2]) as usize
}

pub fn density(v: &Volume) -> &Arc<Vec<f64>> {
    &v.0.host().0
}

pub fn temperature(v: &Volume) -> Option<&Arc<Vec<f64>>> {
    v.0.host().1.as_ref()
}

/// Whether the volume has a vec3 dye grid, without reading a device volume.
pub fn has_dye(v: &Volume) -> bool {
    match (v.0.dye.get(), &v.0.device) {
        (Some(d), _) => d.is_some(),
        (None, Some(d)) => d.has_dye(),
        (None, None) => false,
    }
}

/// The vec3 dye grid, three values per cell; a device volume's is read once (empty if that read failed).
pub fn dye(v: &Volume) -> Option<&Arc<Vec<f64>>> {
    v.0.dye.get_or_init(|| v.0.device.as_ref().filter(|d| d.has_dye()).map(|d| d.read_dye().unwrap_or_default())).as_ref()
}

pub fn flow_map(v: &Volume) -> Option<&Arc<Vec<f64>>> {
    v.0.flow_map.as_ref()
}

pub fn same(a: &Volume, b: &Volume) -> bool {
    Arc::ptr_eq(&a.0, &b.0)
}

pub fn homogeneous_box(resolution: [i64; 3], origin: vec3::T, size: vec3::T, value: f64) -> Result<Volume, String> {
    if resolution.iter().any(|&n| n <= 0) {
        return Err("Volume.homogeneous_box: resolution must be positive".to_owned());
    }
    let count = (resolution[0] * resolution[1] * resolution[2]) as usize;
    create(resolution, origin, size, Arc::new(vec![value; count]), None)
}

/// Fixture sphere volume matching `sop::volume::sphere` and `fixtures/volume/volumes.rays`:
/// box `[-1, -1, -1]` with size `[2, 2, 2]`, sphere radius 0.6 at origin, 0.1 linear edge.
pub fn fixture_sphere(resolution: [i64; 3]) -> Result<Volume, String> {
    if resolution.iter().any(|&n| n <= 0) {
        return Err("Volume.fixture_sphere: resolution must be positive".to_owned());
    }
    let [nx, ny, nz] = resolution;
    let origin = vec3::create(-1.0, -1.0, -1.0);
    let size = vec3::create(2.0, 2.0, 2.0);
    let mut values = Vec::with_capacity((nx * ny * nz) as usize);
    for k in 0..nz {
        let pz = origin.z + (k as f64 + 0.5) * (size.z / nz as f64);
        for j in 0..ny {
            let py = origin.y + (j as f64 + 0.5) * (size.y / ny as f64);
            for i in 0..nx {
                let px = origin.x + (i as f64 + 0.5) * (size.x / nx as f64);
                let sdf = ((px * px + py * py) + pz * pz).sqrt() - 0.6;
                values.push((0.5 - sdf / 0.1).clamp(0.0, 1.0));
            }
        }
    }
    create(resolution, origin, size, Arc::new(values), None)
}

/// Exact `specification/volume.md` §3 trilinear sample with clamp-to-edge borders.
fn sample_grid(resolution: [i64; 3], origin: vec3::T, size: vec3::T, grid: &[f64], p: vec3::T) -> f64 {
    if !(p.x.abs() < f64::INFINITY && p.y.abs() < f64::INFINITY && p.z.abs() < f64::INFINITY) {
        return f64::NAN;
    }
    let [nx, ny, nz] = resolution;
    if grid.len() != (nx * ny * nz) as usize {
        return 0.0; // a device volume whose read failed holds no cells
    }
    let ux = (((p.x - origin.x) * nx as f64) / size.x - 0.5).max(0.0).min((nx - 1) as f64);
    let uy = (((p.y - origin.y) * ny as f64) / size.y - 0.5).max(0.0).min((ny - 1) as f64);
    let uz = (((p.z - origin.z) * nz as f64) / size.z - 0.5).max(0.0).min((nz - 1) as f64);
    let (i, j, k) = (ux.floor() as i64, uy.floor() as i64, uz.floor() as i64);
    let (i1, j1, k1) = ((i + 1).min(nx - 1), (j + 1).min(ny - 1), (k + 1).min(nz - 1));
    let (tx, ty, tz) = (ux - i as f64, uy - j as f64, uz - k as f64);
    let at = |x: i64, y: i64, z: i64| grid[(x + nx * (y + ny * z)) as usize];
    let lerp = |a: f64, b: f64, w: f64| a + w * (b - a);
    let y0 = lerp(lerp(at(i, j, k), at(i1, j, k), tx), lerp(at(i, j1, k), at(i1, j1, k), tx), ty);
    let y1 = lerp(lerp(at(i, j, k1), at(i1, j, k1), tx), lerp(at(i, j1, k1), at(i1, j1, k1), tx), ty);
    lerp(y0, y1, tz)
}

pub fn sample_density(v: &Volume, p: vec3::T) -> f64 {
    sample_grid(v.0.resolution, v.0.origin, v.0.size, density(v), p)
}

pub fn sample_temperature(v: &Volume, p: vec3::T) -> f64 {
    match temperature(v) {
        Some(grid) => sample_grid(v.0.resolution, v.0.origin, v.0.size, grid, p),
        None => 0.0,
    }
}

/// IEEE-754 binary16 encoding matching `ogpu_core::types::half_of_float`.
pub fn half_of_float(value: f64) -> u16 {
    let bits = value.to_bits();
    let sign = if bits >> 63 != 0 { 0x8000u64 } else { 0 };
    let exponent = ((bits >> 52) & 0x7ff) as i32;
    let mantissa = bits & 0x000f_ffff_ffff_ffff;
    let round = |val: u64, shift: u32| -> u64 {
        let q = val >> shift;
        let rest = val & ((1u64 << shift) - 1);
        let half = 1u64 << (shift - 1);
        q + if rest > half || (rest == half && (q & 1) == 1) { 1 } else { 0 }
    };
    let encoded = if exponent == 0x7ff {
        sign | if mantissa == 0 { 0x7c00 } else { 0x7e00 }
    } else if exponent - 1008 >= 31 {
        sign | 0x7c00
    } else if exponent - 1008 > 0 {
        sign | ((((exponent - 1008) as u64) << 10) + round(mantissa, 42))
    } else if 1051 - exponent >= 54 {
        sign
    } else {
        sign | round(mantissa | (1u64 << 52), (1051 - exponent) as u32)
    };
    encoded as u16
}

pub fn float_of_half(bits: u16) -> f64 {
    let sign = if (bits & 0x8000) != 0 { -1.0 } else { 1.0 };
    let exp = ((bits >> 10) & 0x1f) as i32;
    let frac = (bits & 0x03ff) as f64;
    if exp == 0 {
        sign * (frac / 1024.0) * 2.0_f64.powi(-14)
    } else if exp == 31 {
        if frac == 0.0 { sign * f64::INFINITY } else { f64::NAN }
    } else {
        sign * (1.0 + frac / 1024.0) * 2.0_f64.powi(exp - 15)
    }
}

/// Pack density (R) and temperature (G) into a 3D `Rgba16Float` volume (x fastest, 8 bytes/texel).
pub fn pack_rgba16f_3d(v: &Volume) -> Result<Vec<u8>, String> {
    let total = cells(v)
        .checked_mul(8)
        .ok_or_else(|| "Volume.pack_rgba16f_3d: byte size overflow".to_owned())?;
    let mut bytes = vec![0u8; total];
    let one = half_of_float(1.0).to_le_bytes();
    let zero = 0u16.to_le_bytes();
    let temp = temperature(v);
    for (idx, &raw_d) in density(v).iter().enumerate() {
        let d = raw_d.clamp(0.0, 65504.0);
        let t = temp.map_or(0.0, |g| g[idx].clamp(-65504.0, 65504.0));
        let dst = idx * 8;
        bytes[dst..dst + 2].copy_from_slice(&half_of_float(d).to_le_bytes());
        bytes[dst + 2..dst + 4].copy_from_slice(&half_of_float(t).to_le_bytes());
        bytes[dst + 4..dst + 6].copy_from_slice(&zero);
        bytes[dst + 6..dst + 8].copy_from_slice(&one);
    }
    Ok(bytes)
}

/// Cells per side of an occupancy brick (`brick_maxima`).
pub const BRICK: i64 = 8;

/// Brick counts per axis for a volume of `resolution` cells.
pub fn brick_counts(resolution: [i64; 3]) -> [i64; 3] {
    resolution.map(|n| (n + BRICK - 1) / BRICK)
}

/// Empty-space table of the raster marcher, read from the packed binary16 texels the device
/// samples (`pack_rgba16f_3d` or `pack_volume_texels`, `texel_bytes` apart): per `BRICK`^3 brick (x fastest), the maximum density (R) and
/// temperature (G) over the brick's cells and a one-cell apron. A trilinear tap of a sample inside
/// a brick reads only cells of that apron, so where the density maximum is 0 every tap reads 0
/// and the sample adds nothing unless temperature emission reaches its threshold.
pub fn brick_maxima(resolution: [i64; 3], texels: &[u8], texel_bytes: i64) -> Vec<f32> {
    let [nx, ny, nz] = resolution;
    let [bx, by, bz] = brick_counts(resolution);
    // binary16 channels: density first, then temperature when the texel holds it
    let at = |i: i64, j: i64, k: i64, channel: usize| -> f64 {
        if channel as i64 * 2 >= texel_bytes {
            return f64::NEG_INFINITY;
        }
        let o = ((i + nx * (j + ny * k)) * texel_bytes) as usize + channel * 2;
        float_of_half(u16::from_le_bytes([texels[o], texels[o + 1]]))
    };
    let mut out = vec![0f32; (2 * bx * by * bz) as usize];
    for k in 0..bz {
        for j in 0..by {
            for i in 0..bx {
                let span = |b: i64, n: i64| ((b * BRICK - 1).max(0), (b * BRICK + BRICK).min(n - 1));
                let ((x0, x1), (y0, y1), (z0, z1)) = (span(i, nx), span(j, ny), span(k, nz));
                let (mut density, mut temperature) = (0.0f64, f64::NEG_INFINITY);
                for z in z0..=z1 {
                    for y in y0..=y1 {
                        for x in x0..=x1 {
                            density = density.max(at(x, y, z, 0));
                            temperature = temperature.max(at(x, y, z, 1));
                        }
                    }
                }
                let o = (2 * (i + bx * (j + by * k))) as usize;
                out[o] = density as f32;
                out[o + 1] = temperature as f32;
            }
        }
    }
    out
}

/// Cell-space box `[lo, hi]` covering every brick whose density maximum is positive
/// (`brick_maxima` pairs), or `None` when no brick holds density. Outside it every sample reads
/// zero density, so a march can start and end at its faces.
pub fn occupied_cells(resolution: [i64; 3], bricks: &[f32]) -> Option<([i64; 3], [i64; 3])> {
    let [bx, by, _] = brick_counts(resolution);
    let mut found: Option<([i64; 3], [i64; 3])> = None;
    for (n, pair) in bricks.chunks(2).enumerate() {
        if pair[0] > 0.0 {
            let b = [n as i64 % bx, n as i64 / bx % by, n as i64 / (bx * by)];
            let (lo, hi) = found.get_or_insert((b, b));
            for a in 0..3 {
                lo[a] = lo[a].min(b[a]);
                hi[a] = hi[a].max(b[a]);
            }
        }
    }
    found.map(|(lo, hi)| (lo.map(|b| b * BRICK), [0, 1, 2].map(|a| ((hi[a] + 1) * BRICK).min(resolution[a]))))
}

/// The raster volume texture's texels: binary16 density (R16Float, 2 bytes), or density and
/// temperature (Rg16Float, 4 bytes) when the volume has temperature. Returns the bytes and the
/// bytes a texel. The values are `pack_rgba16f_3d`'s, so the filtered samples are too.
pub fn pack_volume_texels(v: &Volume) -> Result<(Vec<u8>, i64), String> {
    let temperature = temperature(v);
    let texel = if temperature.is_some() { 4 } else { 2 };
    let total = cells(v).checked_mul(texel).ok_or_else(|| "Volume.pack_volume_texels: byte size overflow".to_owned())?;
    let mut bytes = Vec::with_capacity(total);
    for (idx, &raw_d) in density(v).iter().enumerate() {
        bytes.extend_from_slice(&half_of_float(raw_d.clamp(0.0, 65504.0)).to_le_bytes());
        if let Some(t) = temperature {
            bytes.extend_from_slice(&half_of_float(t[idx].clamp(-65504.0, 65504.0)).to_le_bytes());
        }
    }
    Ok((bytes, texel as i64))
}

/// CPU reference of hardware trilinear 3D `Rgba16Float` sampling (`gpu/sample_3d`) with
/// normalized coordinates clamped to `[0.5 / n, 1 - 0.5 / n]` per axis.
pub fn sample_rgba16f_3d(resolution: [i64; 3], bytes: &[u8], origin: vec3::T, size: vec3::T, p: vec3::T) -> (f64, f64) {
    let [nx, ny, nz] = resolution;
    let axis = |coord: f64, lo: f64, extent: f64, n: i64| -> f64 {
        let nf = n as f64;
        let half = 0.5 / nf;
        let u = ((coord - lo) / extent).clamp(half, 1.0 - half);
        (u * nf - 0.5).clamp(0.0, (n - 1) as f64)
    };
    let (ux, uy, uz) = (axis(p.x, origin.x, size.x, nx), axis(p.y, origin.y, size.y, ny), axis(p.z, origin.z, size.z, nz));
    let (i0, j0, k0) = (ux.floor() as i64, uy.floor() as i64, uz.floor() as i64);
    let (i1, j1, k1) = ((i0 + 1).min(nx - 1), (j0 + 1).min(ny - 1), (k0 + 1).min(nz - 1));
    let (tx, ty, tz) = (ux - i0 as f64, uy - j0 as f64, uz - k0 as f64);
    let read = |i: i64, j: i64, k: i64| -> (f64, f64) {
        let off = ((i + nx * (j + ny * k)) * 8) as usize;
        let r = float_of_half(u16::from_le_bytes([bytes[off], bytes[off + 1]]));
        let g = float_of_half(u16::from_le_bytes([bytes[off + 2], bytes[off + 3]]));
        (r, g)
    };
    let lerp2 = |(a0, a1): (f64, f64), (b0, b1): (f64, f64), w: f64| (a0 + w * (b0 - a0), a1 + w * (b1 - a1));
    let c00 = lerp2(read(i0, j0, k0), read(i1, j0, k0), tx);
    let c10 = lerp2(read(i0, j1, k0), read(i1, j1, k0), tx);
    let c01 = lerp2(read(i0, j0, k1), read(i1, j0, k1), tx);
    let c11 = lerp2(read(i0, j1, k1), read(i1, j1, k1), tx);
    lerp2(lerp2(c00, c10, ty), lerp2(c01, c11, ty), tz)
}

/// Normalized Henyey-Greenstein phase function `P(cos_theta, g)` integrating to 1 over the sphere.
/// `cos_theta = dot(view_ray_dir, to_light_dir)`: `g > 0` peaks for forward scattering (light
/// behind the volume shining toward the camera).
pub fn henyey_greenstein(cos_theta: f64, g: f64) -> f64 {
    let g2 = g * g;
    let denom = (1.0 + g2 - 2.0 * g * cos_theta).max(1e-6);
    (1.0 - g2) / (4.0 * PI * denom * denom.sqrt())
}

/// Ray-AABB slab intersection returning `Some((t_near, t_far))` when the ray hits the box.
pub fn ray_box_intersect(origin: vec3::T, dir: vec3::T, box_min: vec3::T, box_max: vec3::T) -> Option<(f64, f64)> {
    let axis = |o: f64, d: f64, lo: f64, hi: f64| -> (f64, f64) {
        if d.abs() < 1e-12 {
            if o >= lo && o <= hi { (f64::NEG_INFINITY, f64::INFINITY) } else { (1.0, -1.0) }
        } else {
            let inv = 1.0 / d;
            let t0 = (lo - o) * inv;
            let t1 = (hi - o) * inv;
            if t0 <= t1 { (t0, t1) } else { (t1, t0) }
        }
    };
    let (tx0, tx1) = axis(origin.x, dir.x, box_min.x, box_max.x);
    let (ty0, ty1) = axis(origin.y, dir.y, box_min.y, box_max.y);
    let (tz0, tz1) = axis(origin.z, dir.z, box_min.z, box_max.z);
    let t_near = tx0.max(ty0).max(tz0);
    let t_far = tx1.min(ty1).min(tz1);
    if t_far > t_near { Some((t_near, t_far)) } else { None }
}

fn color_vec3(c: color::T) -> vec3::T {
    vec3::create(c.r as f64 / 255.0, c.g as f64 / 255.0, c.b as f64 / 255.0)
}

fn mul3(a: vec3::T, b: vec3::T) -> vec3::T {
    vec3::create(a.x * b.x, a.y * b.y, a.z * b.z)
}

/// Evaluate one `scene_core::light::Light` at `world_pos`, returning `(to_light_dir, radiance,
/// max_shadow_distance)`. Mirrors `scene.rays` `scene-light`.
pub fn eval_light(l: &light::Light, world_pos: vec3::T) -> (vec3::T, vec3::T, f64) {
    let tint = color_vec3(l.diffuse);
    match &l.kind {
        light::Kind::Directional { direction } => {
            (vec3::normalize(vec3::neg(*direction)), vec3::scale(tint, l.intensity), f64::INFINITY)
        }
        light::Kind::Point { position, attenuation } => {
            let delta = vec3::sub(*position, world_pos);
            let dist = vec3::length(delta);
            if dist <= 0.0 {
                return (vec3::zero(), vec3::zero(), 0.0);
            }
            let dir = vec3::scale(delta, 1.0 / dist);
            let att = attenuation.constant + attenuation.quadratic * dist * dist;
            let strength = if att > 0.0 { l.intensity / att } else { 0.0 };
            (dir, vec3::scale(tint, strength), dist)
        }
        light::Kind::Spot { position, direction, cutoff, concentration, attenuation } => {
            let delta = vec3::sub(*position, world_pos);
            let dist = vec3::length(delta);
            if dist <= 0.0 {
                return (vec3::zero(), vec3::zero(), 0.0);
            }
            let dir = vec3::scale(delta, 1.0 / dist);
            let att = attenuation.constant + attenuation.quadratic * dist * dist;
            let falloff = if att > 0.0 { l.intensity / att } else { 0.0 };
            let cosine = vec3::dot(vec3::neg(dir), vec3::normalize(*direction));
            let cone = if cosine < cutoff.cos() { 0.0 } else { cosine.max(0.0).powf(*concentration) };
            (dir, vec3::scale(tint, falloff * cone), dist)
        }
        light::Kind::Area { position, direction, width, height, samples, attenuation } => {
            let axis = vec3::normalize(*direction);
            let reference = if axis.z.abs() < 0.999 { vec3::unit_z() } else { vec3::unit_y() };
            let u = vec3::normalize(vec3::cross(reference, axis));
            let w = vec3::cross(axis, u);
            let side = (*samples as f64).sqrt().round().max(1.0) as i64;
            let cells = (side * side) as f64;
            let mut weighted = vec3::zero();
            let mut total = 0.0;
            for row in 0..side {
                for col in 0..side {
                    let a = (col as f64 + 0.5) / side as f64 - 0.5;
                    let b = (row as f64 + 0.5) / side as f64 - 0.5;
                    let sample_pos = vec3::add(
                        *position,
                        vec3::add(vec3::scale(u, a * *width), vec3::scale(w, b * *height)),
                    );
                    let delta = vec3::sub(sample_pos, world_pos);
                    let dist = vec3::length(delta);
                    if dist > 0.0 {
                        let ray = vec3::scale(delta, 1.0 / dist);
                        let facing = vec3::dot(axis, vec3::neg(ray)).max(0.0);
                        let att = attenuation.constant + attenuation.quadratic * dist * dist;
                        let weight = if att > 0.0 { (l.intensity * facing) / (cells * att) } else { 0.0 };
                        weighted = vec3::add(weighted, vec3::scale(ray, weight));
                        total += weight;
                    }
                }
            }
            let dir = if vec3::length_sq(weighted) > 0.0 { vec3::normalize(weighted) } else { vec3::zero() };
            let dist = vec3::length(vec3::sub(*position, world_pos));
            (dir, vec3::scale(tint, total), dist)
        }
    }
}

/// Light volumes are baked at most this many cells per axis (and at least 2, so the device
/// texture is 3D): in-scattered light is low-frequency, and the bake (one march per cell and
/// light) and its texture stay small for 256^3 densities.
pub const LIGHT_RESOLUTION_MAX: i64 = 64;

/// The light volume's cells per axis for a density of `resolution` cells.
pub fn light_resolution(resolution: [i64; 3]) -> [i64; 3] {
    light_resolution_max(resolution, LIGHT_RESOLUTION_MAX)
}

/// The light volume's cells per axis with at most `max` (`Look::light_resolution`) per axis.
pub fn light_resolution_max(resolution: [i64; 3], max: i64) -> [i64; 3] {
    resolution.map(|n| n.clamp(2, max.max(2)))
}

/// Direction toward the light for the phase function at `world_pos`, as `volume.rays` computes
/// it: exact for directional, point and spot lights; an area light uses its centre.
/// ponytail: the area-light phase direction is the centre's; bake a radiance-weighted direction
/// (a second light texture) if anisotropic media under large area lights show the difference.
pub fn phase_direction(l: &light::Light, world_pos: vec3::T) -> vec3::T {
    let toward = |position: vec3::T| {
        let delta = vec3::sub(position, world_pos);
        if vec3::length_sq(delta) > 0.0 { vec3::normalize(delta) } else { vec3::zero() }
    };
    match &l.kind {
        light::Kind::Directional { direction } => vec3::normalize(vec3::neg(*direction)),
        light::Kind::Point { position, .. } | light::Kind::Spot { position, .. } | light::Kind::Area { position, .. } => toward(*position),
    }
}

/// CPU reference of the light-volume compute kernel (`volume_light.rays`): per cell of the
/// `light_resolution` grid over the box and per light (up to `MAX_VOLUME_LIGHTS`), the light's
/// radiance there (tint, strength, attenuation, cone) times the per-channel transmittance of a
/// march toward it, stored at `(light_index * cell_count + cell_index) * 3`.
pub fn compute_light_volume(v: &Volume, medium: &Medium, transform: &mat4::T, lights: &[light::Light]) -> Vec<f32> {
    compute_light_volume_look(v, medium, transform, lights).0
}

/// `compute_light_volume` on the look's light grid with remapped density, and each cell's
/// optical depth toward each light (`integral of rho ds`, world units; `volume_light.rays` stores
/// it in alpha). With more than one scattering octave the radiance is stored unshadowed: the
/// march applies `exp(-optical * sigma_t * falloff^i)` per octave.
pub fn compute_light_volume_look(v: &Volume, medium: &Medium, transform: &mat4::T, lights: &[light::Light]) -> (Vec<f32>, Vec<f32>) {
    let [nx, ny, nz] = light_resolution_max(v.0.resolution, medium.look.light_resolution);
    let count = (nx * ny * nz) as usize;
    let unshadowed = medium.look.octaves > 1;
    let mut optical_out = vec![0.0f32; lights.len().min(MAX_VOLUME_LIGHTS) * count];
    let light_count = lights.len().min(MAX_VOLUME_LIGHTS);
    let inv_model = mat4::inverse(transform).unwrap_or_else(mat4::identity);
    let box_min = v.0.origin;
    let box_max = vec3::add(v.0.origin, v.0.size);
    let sigma_t = vec3::add(medium.absorption, medium.scattering);
    let steps = medium.light_steps.max(1);
    let mut out = vec![0.0f32; light_count * count * 3];

    for (li, l) in lights.iter().take(light_count).enumerate() {
        let base = li * count * 3;
        for id in 0..count {
            let i = (id as i64) % nx;
            let j = ((id as i64) / nx) % ny;
            let k = (id as i64) / (nx * ny);
            let p_local = vec3::create(
                box_min.x + (i as f64 + 0.5) * (v.0.size.x / nx as f64),
                box_min.y + (j as f64 + 0.5) * (v.0.size.y / ny as f64),
                box_min.z + (k as f64 + 0.5) * (v.0.size.z / nz as f64),
            );
            let p_world = mat4::transform_point(transform, p_local);
            let (_, radiance, _) = eval_light(l, p_world);
            let dir_world = phase_direction(l, p_world);
            let max_world_dist = match &l.kind {
                light::Kind::Directional { .. } => f64::INFINITY,
                light::Kind::Point { position, .. } | light::Kind::Spot { position, .. } | light::Kind::Area { position, .. } => {
                    vec3::length(vec3::sub(*position, p_world))
                }
            };
            let mut optical = 0.0;
            let dir_local_raw = mat4::transform_direction(&inv_model, dir_world);
            let raw_len = vec3::length(dir_local_raw);
            if vec3::length_sq(dir_world) > 0.0 && raw_len > 1e-12 {
                let dir_local = vec3::scale(dir_local_raw, 1.0 / raw_len);
                let world_per_local = 1.0 / raw_len;
                let max_local_from_light = if max_world_dist.is_finite() { max_world_dist * raw_len } else { f64::INFINITY };
                if let Some((_, t_exit)) = ray_box_intersect(p_local, dir_local, box_min, box_max) {
                    let t_max = t_exit.max(0.0).min(max_local_from_light);
                    if t_max > 0.0 {
                        let dt = t_max / steps as f64;
                        for s in 0..steps {
                            let sample_p = vec3::add(p_local, vec3::scale(dir_local, (s as f64 + 0.5) * dt));
                            let rho = medium.look.remap(sample_density(v, sample_p).max(0.0) * medium.density_scale);
                            optical += rho * dt * world_per_local;
                        }
                    }
                }
            }
            optical_out[li * count + id] = optical as f32;
            if unshadowed {
                out[base + id * 3] = radiance.x as f32;
                out[base + id * 3 + 1] = radiance.y as f32;
                out[base + id * 3 + 2] = radiance.z as f32;
                continue;
            }
            out[base + id * 3] = (radiance.x * (-optical * sigma_t.x).exp()) as f32;
            out[base + id * 3 + 1] = (radiance.y * (-optical * sigma_t.y).exp()) as f32;
            out[base + id * 3 + 2] = (radiance.z * (-optical * sigma_t.z).exp()) as f32;
        }
    }
    (out, optical_out)
}

/// Trilinear lookup of a light's baked radiance (clamp to edge), as the device's filtered tap.
fn sample_light_volume(v: &Volume, lres: [i64; 3], light_volume: &[f32], light_index: usize, p_local: vec3::T) -> vec3::T {
    let c = sample_light_grid(v, lres, light_volume, 3, light_index, p_local);
    vec3::create(c[0], c[1], c[2])
}

/// Trilinear lookup of `channels` floats per cell of light `light_index`'s grid (clamp to edge).
fn sample_light_grid(v: &Volume, lres: [i64; 3], data: &[f32], channels: usize, light_index: usize, p_local: vec3::T) -> [f64; 3] {
    let [nx, ny, nz] = lres;
    let count = (nx * ny * nz) as usize;
    let base = light_index * count * channels;
    if base + count * channels > data.len() {
        return [0.0; 3];
    }
    let ux = (((p_local.x - v.0.origin.x) * nx as f64) / v.0.size.x - 0.5).clamp(0.0, (nx - 1) as f64);
    let uy = (((p_local.y - v.0.origin.y) * ny as f64) / v.0.size.y - 0.5).clamp(0.0, (ny - 1) as f64);
    let uz = (((p_local.z - v.0.origin.z) * nz as f64) / v.0.size.z - 0.5).clamp(0.0, (nz - 1) as f64);
    let (i, j, k) = (ux.floor() as i64, uy.floor() as i64, uz.floor() as i64);
    let (i1, j1, k1) = ((i + 1).min(nx - 1), (j + 1).min(ny - 1), (k + 1).min(nz - 1));
    let (tx, ty, tz) = (ux - i as f64, uy - j as f64, uz - k as f64);
    let at = |x: i64, y: i64, z: i64, c: usize| data[base + (x + nx * (y + ny * z)) as usize * channels + c] as f64;
    let lerp = |a: f64, b: f64, w: f64| a + w * (b - a);
    let chan = |c: usize| {
        let y0 = lerp(lerp(at(i, j, k, c), at(i1, j, k, c), tx), lerp(at(i, j1, k, c), at(i1, j1, k, c), tx), ty);
        let y1 = lerp(lerp(at(i, j, k1, c), at(i1, j, k1, c), tx), lerp(at(i, j1, k1, c), at(i1, j1, k1, c), tx), ty);
        lerp(y0, y1, tz)
    };
    let mut out = [0.0; 3];
    for (c, o) in out.iter_mut().enumerate().take(channels) {
        *o = chan(c);
    }
    out
}

/// Energy-conserving single-step integral (Hillaire, Frostbite 2016):
/// `S * (1 - exp(-sigma_t * dt)) / sigma_t`, with smooth limit `S * dt` as `sigma_t * dt -> 0`.
fn integrate_channel(s: f64, sigma_t: f64, dt: f64) -> (f64, f64) {
    let tau = sigma_t * dt;
    let step_t = (-tau).exp();
    let s_int = if tau > 1e-5 { s * (1.0 - step_t) / sigma_t } else { s * dt * (1.0 - 0.5 * tau) };
    (s_int, step_t)
}

/// Interleaved gradient noise in `[0, 1)` matching `volume.rays`.
pub fn interleaved_gradient_noise(px: f64, py: f64) -> f64 {
    (52.9829189 * (0.06711056 * px + 0.00583715 * py).fract()).fract()
}

/// CPU reference of the `volume.rays` ray marcher for one world-space ray.
#[allow(clippy::too_many_arguments)]
pub fn march_ray(
    v: &Volume,
    medium: &Medium,
    transform: &mat4::T,
    lights: &[light::Light],
    light_volume: &[f32],
    ambient: vec3::T,
    ray_origin_world: vec3::T,
    ray_dir_world: vec3::T,
    max_distance_world: f64,
    jitter: f64,
) -> MarchResult {
    march_ray_look(v, medium, transform, lights, (light_volume, &[]), ambient, ray_origin_world, ray_dir_world, max_distance_world, jitter)
}

/// `march_ray` with the light bake's optical depths (`compute_light_volume_look`), which
/// multiple-scattering octaves need.
#[allow(clippy::too_many_arguments)]
pub fn march_ray_look(
    v: &Volume,
    medium: &Medium,
    transform: &mat4::T,
    lights: &[light::Light],
    (light_volume, light_optical): (&[f32], &[f32]),
    ambient: vec3::T,
    ray_origin_world: vec3::T,
    ray_dir_world: vec3::T,
    max_distance_world: f64,
    jitter: f64,
) -> MarchResult {
    let lres = light_resolution_max(v.0.resolution, medium.look.light_resolution);
    let dir_w = vec3::normalize(ray_dir_world);
    let Some(inv_model) = mat4::inverse(transform) else {
        return MarchResult { radiance: vec3::zero(), transmittance: vec3::create(1.0, 1.0, 1.0) };
    };
    let origin_l = mat4::transform_point(&inv_model, ray_origin_world);
    let dir_l_raw = mat4::transform_direction(&inv_model, dir_w);
    let raw_len = vec3::length(dir_l_raw);
    if raw_len <= 1e-12 {
        return MarchResult { radiance: vec3::zero(), transmittance: vec3::create(1.0, 1.0, 1.0) };
    }
    let dir_l = vec3::scale(dir_l_raw, 1.0 / raw_len);
    let world_per_local = 1.0 / raw_len;
    let box_min = v.0.origin;
    let box_max = vec3::add(v.0.origin, v.0.size);
    let Some((t0, t1)) = ray_box_intersect(origin_l, dir_l, box_min, box_max) else {
        return MarchResult { radiance: vec3::zero(), transmittance: vec3::create(1.0, 1.0, 1.0) };
    };
    let max_local = if max_distance_world.is_finite() { max_distance_world * raw_len } else { f64::INFINITY };
    let t_near = t0.max(0.0);
    let t_far = t1.min(max_local);
    if t_far <= t_near {
        return MarchResult { radiance: vec3::zero(), transmittance: vec3::create(1.0, 1.0, 1.0) };
    }

    let steps = medium.steps.max(1);
    let dt_local = (t_far - t_near) / steps as f64;
    let dt_world = dt_local * world_per_local;
    let sigma_t_unit = vec3::add(medium.absorption, medium.scattering);
    let light_count = lights.len().min(MAX_VOLUME_LIGHTS);
    let j = jitter.clamp(0.0, 0.999999);

    let mut radiance = vec3::zero();
    let mut transmittance = vec3::create(1.0, 1.0, 1.0);

    for step in 0..steps {
        if transmittance.x < TRANSMITTANCE_CUTOFF
            && transmittance.y < TRANSMITTANCE_CUTOFF
            && transmittance.z < TRANSMITTANCE_CUTOFF
        {
            break;
        }
        let t = t_near + (step as f64 + j) * dt_local;
        let p_local = vec3::add(origin_l, vec3::scale(dir_l, t));
        let scaled = sample_density(v, p_local).max(0.0) * medium.density_scale;
        let rho = medium.look.remap(scaled);
        let heat = if medium.emission.scale > 0.0 {
            let temp = if temperature(v).is_some() { sample_temperature(v, p_local) } else { scaled };
            (temp - medium.emission.threshold).max(0.0)
        } else {
            0.0
        };
        let emit_temp = heat * medium.emission.scale;
        if rho <= 0.0 && emit_temp <= 0.0 {
            continue;
        }

        let sigma_t = vec3::scale(sigma_t_unit, rho);
        let sigma_s = vec3::scale(medium.scattering, rho);
        let mut scatter = vec3::scale(ambient, 1.0 / (4.0 * PI));
        if light_count > 0 && (sigma_s.x > 0.0 || sigma_s.y > 0.0 || sigma_s.z > 0.0) {
            let p_world = mat4::transform_point(transform, p_local);
            for (li, l) in lights.iter().take(light_count).enumerate() {
                let cos_theta = vec3::dot(dir_w, phase_direction(l, p_world));
                let light = sample_light_volume(v, lres, light_volume, li, p_local);
                if medium.look.octaves <= 1 {
                    scatter = vec3::add(scatter, vec3::scale(light, medium.look.phase(cos_theta, medium.phase_g, 1.0)));
                    continue;
                }
                // Wrenninge octaves over the unshadowed radiance and the optical depth toward the light
                let optical = sample_light_grid(v, lres, light_optical, 1, li, p_local)[0];
                let mut k = 1.0;
                for _ in 0..medium.look.octaves {
                    let tr = vec3::create((-optical * sigma_t_unit.x * k).exp(), (-optical * sigma_t_unit.y * k).exp(), (-optical * sigma_t_unit.z * k).exp());
                    scatter = vec3::add(scatter, vec3::scale(mul3(light, tr), k * medium.look.phase(cos_theta, medium.phase_g, k)));
                    k *= medium.look.octave_falloff;
                }
            }
        }
        let emitted = if medium.look.ramp == Ramp::Constant { vec3::scale(medium.emission.color, emit_temp) } else { emitted(medium, heat) };
        let source = vec3::add(emitted, mul3(sigma_s, scatter));
        let (sr, tr) = integrate_channel(source.x, sigma_t.x, dt_world);
        let (sg, tg) = integrate_channel(source.y, sigma_t.y, dt_world);
        let (sb, tb) = integrate_channel(source.z, sigma_t.z, dt_world);
        radiance = vec3::create(
            radiance.x + transmittance.x * sr,
            radiance.y + transmittance.y * sg,
            radiance.z + transmittance.z * sb,
        );
        transmittance = vec3::create(transmittance.x * tr, transmittance.y * tg, transmittance.z * tb);
    }

    MarchResult { radiance, transmittance }
}

/// Render a full viewport with the CPU reference volume ray marcher, compositing
/// `background * transmittance + radiance` per channel (returns `width * height * 4` RGBA floats).
#[allow(clippy::too_many_arguments)]
pub fn render_view(
    v: &Volume,
    medium: &Medium,
    transform: &mat4::T,
    cam: &camera::Camera,
    viewport: (i64, i64, i64, i64),
    lights: &[light::Light],
    ambient: vec3::T,
    background: vec3::T,
    depth_buffer: Option<&[f64]>,
    jittered: bool,
) -> Result<Vec<f64>, String> {
    let (_, _, width, height) = viewport;
    if width <= 0 || height <= 0 {
        return Err("Volume.render_view: viewport must be positive".to_owned());
    }
    let vp = camera::view_projection_matrix(viewport, cam)?;
    let native_proj = mat4::mul(
        &mat4::of_rows((1.0, 0.0, 0.0, 0.0), (0.0, 1.0, 0.0, 0.0), (0.0, 0.0, 0.5, 0.5), (0.0, 0.0, 0.0, 1.0)),
        &vp,
    );
    let inv_vp = mat4::inverse(&native_proj).ok_or_else(|| "Volume.render_view: singular view-projection".to_owned())?;
    let (light_volume, light_optical) = compute_light_volume_look(v, medium, transform, lights);
    let pixels = (width * height) as usize;
    if let Some(d) = depth_buffer
        && d.len() != pixels
    {
        return Err("Volume.render_view: depth buffer length does not match viewport".to_owned());
    }
    let unproject = |nx: f64, ny: f64, nz: f64| -> vec3::T {
        let (x, y, z, w) = mat4::transform(&inv_vp, (nx, ny, nz, 1.0));
        vec3::create(x / w, y / w, z / w)
    };
    let mut out = vec![0.0; pixels * 4];
    for py in 0..height {
        for px in 0..width {
            let ndc_x = ((px as f64 + 0.5) / width as f64) * 2.0 - 1.0;
            let ndc_y = 1.0 - ((py as f64 + 0.5) / height as f64) * 2.0;
            let near_w = unproject(ndc_x, ndc_y, 0.0);
            let far_w = unproject(ndc_x, ndc_y, 1.0);
            let dir_w = vec3::normalize(vec3::sub(far_w, near_w));
            let idx = (py * width + px) as usize;
            let max_dist = match depth_buffer {
                Some(buf) if buf[idx] < 0.999_999 => {
                    let hit_w = unproject(ndc_x, ndc_y, buf[idx]);
                    vec3::dot(vec3::sub(hit_w, near_w), dir_w).max(0.0)
                }
                _ => f64::INFINITY,
            };
            let jitter = if jittered { interleaved_gradient_noise(px as f64 + 0.5, py as f64 + 0.5) } else { 0.5 };
            let r = march_ray_look(v, medium, transform, lights, (&light_volume, &light_optical), ambient, near_w, dir_w, max_dist, jitter);
            let t_avg = (r.transmittance.x + r.transmittance.y + r.transmittance.z) / 3.0;
            out[idx * 4] = background.x * r.transmittance.x + r.radiance.x;
            out[idx * 4 + 1] = background.y * r.transmittance.y + r.radiance.y;
            out[idx * 4 + 2] = background.z * r.transmittance.z + r.radiance.z;
            out[idx * 4 + 3] = 1.0 - t_avg;
        }
    }
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn homogeneous_box_matches_beer_lambert_per_channel() {
        // Ink-like medium with distinct per-channel absorption and small scattering (proposal §4.5).
        let box_vol = homogeneous_box([8, 8, 8], vec3::create(-1.0, -1.0, -1.0), vec3::create(2.0, 2.0, 2.0), 0.75).unwrap();
        let med = medium(
            Some(vec3::create(2.1, 6.0, 0.4)),
            Some(vec3::create(0.05, 0.05, 0.05)),
            Some(0.0),
            None,
            Some(1.0),
            Some(64),
            Some(32),
        )
        .unwrap();
        let id = mat4::identity();
        let lv = compute_light_volume(&box_vol, &med, &id, &[]);

        // Ray straight through the box along -z: crossing length = 2.0.
        let r = march_ray(&box_vol, &med, &id, &[], &lv, vec3::zero(), vec3::create(0.0, 0.0, 3.0), vec3::create(0.0, 0.0, -1.0), f64::INFINITY, 0.5);
        let sigma_t = vec3::scale(vec3::add(med.absorption, med.scattering), 0.75);
        let expected = vec3::create((-sigma_t.x * 2.0).exp(), (-sigma_t.y * 2.0).exp(), (-sigma_t.z * 2.0).exp());
        assert!((r.transmittance.x - expected.x).abs() < 1e-10, "R: got {} expected {}", r.transmittance.x, expected.x);
        assert!((r.transmittance.y - expected.y).abs() < 1e-10, "G: got {} expected {}", r.transmittance.y, expected.y);
        assert!((r.transmittance.z - expected.z).abs() < 1e-10, "B: got {} expected {}", r.transmittance.z, expected.z);

        // With jitter and across different step counts (16, 48, 64, 96), Hillaire energy-conserving
        // step integration keeps homogeneous transmittance & emitted radiance step-count invariant.
        let emit_med = medium(
            Some(vec3::create(0.8, 1.6, 0.3)),
            Some(vec3::create(0.2, 0.1, 0.4)),
            Some(0.0),
            Some(emission(vec3::create(1.0, 0.5, 0.2), 2.0, 0.0).unwrap()),
            Some(1.0),
            Some(16),
            Some(16),
        )
        .unwrap();
        let st = vec3::scale(vec3::add(emit_med.absorption, emit_med.scattering), 0.75);
        let le = vec3::scale(emit_med.emission.color, 0.75 * emit_med.emission.scale);
        let analytic_t = vec3::create((-st.x * 2.0).exp(), (-st.y * 2.0).exp(), (-st.z * 2.0).exp());
        let analytic_l = vec3::create(
            le.x * (1.0 - analytic_t.x) / st.x,
            le.y * (1.0 - analytic_t.y) / st.y,
            le.z * (1.0 - analytic_t.z) / st.z,
        );
        for steps in [16, 48, 64, 96] {
            let mut m = emit_med;
            m.steps = steps;
            let res = march_ray(&box_vol, &m, &id, &[], &lv, vec3::zero(), vec3::create(0.0, 0.0, 3.0), vec3::create(0.0, 0.0, -1.0), f64::INFINITY, 0.37);
            assert!((res.transmittance.x - analytic_t.x).abs() < 1e-10);
            assert!((res.transmittance.y - analytic_t.y).abs() < 1e-10);
            assert!((res.transmittance.z - analytic_t.z).abs() < 1e-10);
            assert!((res.radiance.x - analytic_l.x).abs() < 1e-10, "steps={steps} L.x");
            assert!((res.radiance.y - analytic_l.y).abs() < 1e-10, "steps={steps} L.y");
            assert!((res.radiance.z - analytic_l.z).abs() < 1e-10, "steps={steps} L.z");
        }

        // Depth-limited march: opaque wall at z = 0 (distance 3.0 from z = 3.0 -> 1.0 inside box).
        let clipped = march_ray(&box_vol, &med, &id, &[], &lv, vec3::zero(), vec3::create(0.0, 0.0, 3.0), vec3::create(0.0, 0.0, -1.0), 3.0, 0.5);
        let expected_half = vec3::create((-sigma_t.x * 1.0).exp(), (-sigma_t.y * 1.0).exp(), (-sigma_t.z * 1.0).exp());
        assert!((clipped.transmittance.x - expected_half.x).abs() < 1e-10);
        assert!((clipped.transmittance.y - expected_half.y).abs() < 1e-10);
        assert!((clipped.transmittance.z - expected_half.z).abs() < 1e-10);

        // Camera inside the box (origin at z = 0.0 -> exits at z = -1.0, length 1.0).
        let inside = march_ray(&box_vol, &med, &id, &[], &lv, vec3::zero(), vec3::zero(), vec3::create(0.0, 0.0, -1.0), f64::INFINITY, 0.5);
        assert!((inside.transmittance.x - expected_half.x).abs() < 1e-10);
        assert!((inside.transmittance.y - expected_half.y).abs() < 1e-10);
        assert!((inside.transmittance.z - expected_half.z).abs() < 1e-10);
    }

    /// The blackbody ramp runs deep red -> orange -> yellow-white, is white at 6500 K and rises as
    /// (K / 1000)^4; zero heat emits nothing and extreme temperatures stay finite.
    #[test]
    fn look_blackbody_ramp() {
        assert_eq!(blackbody(0.0), vec3::zero());
        assert_eq!(blackbody(-5.0), vec3::zero());
        let white = blackbody(6500.0);
        let i = 6.5f64.powi(4);
        assert!((white.x - i).abs() < 1e-9 * i && (white.y - i).abs() < 1e-9 * i && (white.z - i).abs() < 1e-9 * i, "{white:?}");
        let mut last = (0.0, 0.0);
        for k in [800.0, 1000.0, 1500.0, 2000.0, 3000.0, 4000.0, 6500.0] {
            let c = blackbody(k);
            assert!((c.x - (k / 1000.0f64).powi(4)).abs() < 1e-12 * c.x, "red carries the intensity at {k}");
            let (g, b) = (c.y / c.x, c.z / c.x);
            assert!(g > last.0 && b > last.1 && b <= g + 1e-12 && g <= 1.0 + 1e-12, "{k}: {g} {b}");
            last = (g, b);
        }
        let deep = blackbody(1000.0);
        assert!(deep.y / deep.x < 0.05 && deep.z / deep.x < 0.01, "1000 K is deep red");
        let warm = blackbody(3000.0);
        assert!((0.35..0.6).contains(&(warm.y / warm.x)), "3000 K is orange-yellow");
        for k in [1e-30, 0.5, 1e5, 1e9] {
            let c = blackbody(k);
            assert!(c.x.is_finite() && c.y.is_finite() && c.z.is_finite() && c.x >= 0.0 && c.y >= 0.0 && c.z >= 0.0, "{k}: {c:?}");
        }
    }

    /// The look's remap, blackbody emission, dual lobe and octaves against analytic references; the
    /// default look is the identity.
    #[test]
    fn look_remap_emission_phase_octaves() {
        let box_vol = homogeneous_box([8, 8, 8], vec3::create(-1.0, -1.0, -1.0), vec3::create(2.0, 2.0, 2.0), 0.75).unwrap();
        let id = mat4::identity();
        let (o, d) = (vec3::create(0.0, 0.0, 3.0), vec3::create(0.0, 0.0, -1.0));
        let base = medium(Some(vec3::create(2.1, 6.0, 0.4)), Some(vec3::create(0.05, 0.05, 0.05)), Some(0.0), None, Some(1.0), Some(64), Some(32)).unwrap();
        assert!(!base.look.remaps() && base.look.remap(0.37) == 0.37);
        // floor 0.25, gamma 2: 0.75 -> 0.25
        let remapped = Medium { look: look(Look { density_floor: 0.25, density_gamma: 2.0, ..Look::default() }).unwrap(), ..base };
        let lv = compute_light_volume(&box_vol, &remapped, &id, &[]);
        let r = march_ray(&box_vol, &remapped, &id, &[], &lv, vec3::zero(), o, d, f64::INFINITY, 0.5);
        let st = vec3::scale(vec3::add(base.absorption, base.scattering), 0.25);
        for (got, sigma) in [(r.transmittance.x, st.x), (r.transmittance.y, st.y), (r.transmittance.z, st.z)] {
            assert!((got - (-2.0 * sigma).exp()).abs() < 1e-10, "{got} vs {sigma}");
        }

        // blackbody emission: heat = 0.75 - 0.25 at 2000 K per unit heat -> blackbody(1000 K)
        let glow = Medium {
            emission: emission(vec3::create(1.0, 0.8, 0.6), 2.0, 0.25).unwrap(),
            look: look(Look { ramp: Ramp::Blackbody, kelvin: 2000.0, ..Look::default() }).unwrap(),
            ..base
        };
        let lv = compute_light_volume(&box_vol, &glow, &id, &[]);
        let r = march_ray(&box_vol, &glow, &id, &[], &lv, vec3::zero(), o, d, f64::INFINITY, 0.37);
        let le = mul3(vec3::create(1.0, 0.8, 0.6), vec3::scale(blackbody(1000.0), 2.0));
        let st = vec3::scale(vec3::add(base.absorption, base.scattering), 0.75);
        for (got, (l, s)) in [(r.radiance.x, (le.x, st.x)), (r.radiance.y, (le.y, st.y)), (r.radiance.z, (le.z, st.z))] {
            let want = l * (1.0 - (-2.0 * s).exp()) / s;
            assert!((got - want).abs() < 1e-10 * want.max(1.0), "{got} vs {want}");
        }

        // the dual-lobe phase is normalised and is one lobe at mix 0
        let dual = Look { phase_back: -0.4, phase_mix: 0.3, ..Look::default() };
        let n = 8192;
        let du = 2.0 / n as f64;
        let integral: f64 = (0..n).map(|k| dual.phase(-1.0 + (k as f64 + 0.5) * du, 0.6, 1.0) * 2.0 * PI * du).sum();
        assert!((integral - 1.0).abs() < 1e-4, "{integral}");
        assert_eq!(Look::default().phase(0.3, 0.6, 1.0), henyey_greenstein(0.3, 0.6));

        // octaves: falloff 0 leaves single scattering (through the unshadowed bake and its
        // optical depth; filtering the depth rather than the transmittance darkens by the Jensen gap
        // of the 8^3 light grid, 3.6% here); more octaves add light
        let smoke_box = homogeneous_box([8, 8, 8], vec3::create(-1.0, -1.0, -1.0), vec3::create(2.0, 2.0, 2.0), 1.5).unwrap();
        let sun = light::directional(None, Some(3.0), vec3::create(-0.3, -1.0, -0.2)).unwrap();
        let lit = smoke(2.0, 0.1, 0.4).unwrap();
        let render = |m: &Medium| {
            let (lv, od) = compute_light_volume_look(&smoke_box, m, &id, std::slice::from_ref(&sun));
            march_ray_look(&smoke_box, m, &id, std::slice::from_ref(&sun), (&lv, &od), vec3::zero(), vec3::create(0.3, 0.2, 3.0), d, f64::INFINITY, 0.5)
        };
        let single = render(&lit);
        let zero_falloff = render(&Medium { look: Look { octaves: 4, octave_falloff: 0.0, ..Look::default() }, ..lit });
        let rel = |a: f64, b: f64| (a - b).abs() / b.abs().max(1e-12);
        assert!(rel(zero_falloff.radiance.x, single.radiance.x) < 0.05, "{zero_falloff:?} vs {single:?}");
        assert!(zero_falloff.radiance.x <= single.radiance.x, "exp of the filtered depth is the smaller");
        let octaves = render(&Medium { look: Look { octaves: 4, ..Look::default() }, ..lit });
        assert!(octaves.radiance.x > 1.2 * single.radiance.x, "{octaves:?} vs {single:?}");
        assert_eq!(octaves.transmittance, single.transmittance);
        assert!(look(Look { octaves: 0, ..Look::default() }).is_err() && look(Look { density_gamma: 0.0, ..Look::default() }).is_err());
    }

    #[test]
    fn light_volume_matches_beer_lambert_toward_light() {
        let box_vol = homogeneous_box([4, 4, 4], vec3::zero(), vec3::create(2.0, 2.0, 2.0), 1.0).unwrap();
        let med = medium(
            Some(vec3::create(1.0, 2.0, 0.5)),
            Some(vec3::create(0.5, 0.5, 0.5)),
            Some(0.0),
            None,
            Some(1.0),
            Some(32),
            Some(32),
        )
        .unwrap();
        // Directional light shining downward (-y), so toward-light is +y; the bake holds its
        // radiance (white, strength 2) times the transmittance.
        let sun = light::directional(None, Some(2.0), vec3::create(0.0, -1.0, 0.0)).unwrap();
        let lv: Vec<f32> = compute_light_volume(&box_vol, &med, &mat4::identity(), &[sun]).iter().map(|r| r / 2.0).collect();
        let st = vec3::add(med.absorption, med.scattering);
        for k in 0..4 {
            for j in 0..4 {
                let y = (j as f64 + 0.5) * 0.5;
                let dist_to_top = 2.0 - y;
                for i in 0..4 {
                    let id = (i + 4 * (j + 4 * k)) as usize;
                    assert!((lv[id * 3] as f64 - (-st.x * dist_to_top).exp()).abs() < 1e-5);
                    assert!((lv[id * 3 + 1] as f64 - (-st.y * dist_to_top).exp()).abs() < 1e-5);
                    assert!((lv[id * 3 + 2] as f64 - (-st.z * dist_to_top).exp()).abs() < 1e-5);
                }
            }
        }
    }

    #[test]
    fn volume_3d_rgba16f_round_trip_within_filtered_tier_bound() {
        let sphere = fixture_sphere([16, 16, 16]).unwrap();
        let bytes = pack_rgba16f_3d(&sphere).unwrap();
        assert_eq!(bytes.len(), 16 * 16 * 16 * 8);
        // specification/volume.md §4 filtered tier: |filtered - cpu| <= 4e-3 * max(1, max |g|).
        let mut worst = 0.0f64;
        for s in 0..500 {
            let f = s as f64;
            let p = vec3::create(
                -1.0 + 2.0 * (f * 0.618_033_9).fract(),
                -1.0 + 2.0 * (f * 0.754_877_6).fract(),
                -1.0 + 2.0 * (f * 0.569_840_2).fract(),
            );
            let cpu = sample_density(&sphere, p);
            let (tex3d_d, _) = sample_rgba16f_3d(resolution(&sphere), &bytes, origin(&sphere), size(&sphere), p);
            worst = worst.max((cpu - tex3d_d).abs());
        }
        assert!(worst <= 4e-3, "3D Rgba16Float worst error {worst} exceeded filtered tier 4e-3");

        // Single-slice 3D volume (nz = 1) samples identically across z.
        let flat = homogeneous_box([4, 4, 1], vec3::zero(), vec3::create(1.0, 1.0, 1.0), 0.625).unwrap();
        let flat_bytes = pack_rgba16f_3d(&flat).unwrap();
        assert_eq!(flat_bytes.len(), 4 * 4 * 8);
        for z in [-0.5, 0.0, 0.5, 1.0, 1.5] {
            let (d, _) = sample_rgba16f_3d([4, 4, 1], &flat_bytes, origin(&flat), size(&flat), vec3::create(0.3, 0.7, z));
            assert!((d - 0.625).abs() <= 4e-3, "single-slice z={z} got {d}");
        }
    }

    #[test]
    fn fixture_sphere_cpu_render_is_shaded_and_bounded() {
        let sphere = fixture_sphere([24, 24, 24]).unwrap();
        let med = smoke(3.0, 0.5, 0.3).unwrap();
        let cam = camera::orthographic(2.4, vec3::create(0.0, 0.0, 3.0), vec3::zero()).unwrap();
        let key = light::directional(None, Some(12.0), vec3::create(-0.6, -0.7, -0.4)).unwrap();
        let bg = vec3::create(0.05, 0.05, 0.08);
        let img = render_view(&sphere, &med, &mat4::identity(), &cam, (0, 0, 32, 32), &[key], vec3::create(0.2, 0.2, 0.2), bg, None, false).unwrap();
        let px = |x: usize, y: usize| -> [f64; 4] {
            let i = (y * 32 + x) * 4;
            [img[i], img[i + 1], img[i + 2], img[i + 3]]
        };
        // Corner outside the box keeps the exact background and alpha 0.
        let corner = px(0, 0);
        assert!((corner[0] - bg.x).abs() < 1e-12 && corner[3] == 0.0);
        // Centre hits the dense sphere: high opacity and visible lit smoke above background.
        let center = px(16, 16);
        assert!(center[3] > 0.9, "sphere center opacity {} too low", center[3]);
        assert!(center[0] > bg.x, "lit sphere center {} should brighten over background {}", center[0], bg.x);
        // Upper-right side faces the directional key light (+0.6, +0.7, +0.4) and is brighter than
        // the shadowed lower-left side.
        let lit_side = px(20, 12);
        let shadow_side = px(11, 20);
        assert!(lit_side[0] > shadow_side[0], "lit side {} must exceed shadowed side {}", lit_side[0], shadow_side[0]);

        // Phase function integrates to 1 over the unit sphere for forward, isotropic, and back g.
        for g in [-0.6, 0.0, 0.3, 0.7] {
            let n = 4096;
            let du = 2.0 / n as f64;
            let integral: f64 = (0..n).map(|k| henyey_greenstein(-1.0 + (k as f64 + 0.5) * du, g) * 2.0 * PI * du).sum();
            assert!((integral - 1.0).abs() < 1e-4, "HG(g={g}) integral {integral} != 1");
        }
    }

    /// Every sample inside a brick whose density maximum is 0 reads 0 through the packed texels;
    /// a brick next to density (inside the apron) is not empty.
    #[test]
    fn brick_maxima_bound_every_sample_inside_a_brick() {
        let res = [20, 9, 17];
        let origin = vec3::create(-1.0, -0.5, 0.25);
        let size = vec3::create(2.0, 0.9, 1.7);
        let mut values = vec![0.0; 20 * 9 * 17];
        for (n, value) in values.iter_mut().enumerate() {
            let (i, j, k) = (n as i64 % 20, n as i64 / 20 % 9, n as i64 / 180);
            if (5..=7).contains(&i) && (2..=4).contains(&j) && k == 9 {
                *value = 0.25 + 0.01 * (i + j) as f64;
            }
        }
        let temperature = Arc::new(values.iter().map(|d| d * 3.0 - 0.5).collect::<Vec<_>>());
        let v = create(res, origin, size, Arc::new(values), Some(temperature)).unwrap();
        let texels = pack_rgba16f_3d(&v).unwrap();
        let bricks = brick_maxima(res, &texels, 8);
        let (compact, texel) = pack_volume_texels(&v).unwrap();
        assert_eq!(texel, 4);
        assert_eq!(brick_maxima(res, &compact, texel), bricks, "Rg16 texels give the same table");
        let density_only = create(res, origin, size, density(&v).clone(), None).unwrap();
        let (r16, texel) = pack_volume_texels(&density_only).unwrap();
        assert_eq!((texel, r16.len()), (2, 20 * 9 * 17 * 2));
        let r16_bricks = brick_maxima(res, &r16, 2);
        assert!(r16_bricks.chunks(2).zip(bricks.chunks(2)).all(|(a, b)| a[0] == b[0] && a[1] == f32::NEG_INFINITY));
        assert_eq!(brick_counts(res), [3, 2, 3]);
        assert_eq!(bricks.len(), 2 * 3 * 2 * 3);
        // Density in cells x 5..7, y 2..4, z 9: brick x 0 holds it and brick x 1 (cells 8..15)
        // reaches cell 7 through its apron; z 9 is in brick z 1 and outside the aprons of z 0
        // (up to cell 8) and z 2 (from cell 15).
        let brick = |i: usize, j: usize, k: usize| bricks[2 * (i + 3 * (j + 2 * k))];
        assert!(brick(0, 0, 1) > 0.0 && brick(1, 0, 1) > 0.0);
        assert!(bricks[1] < 0.0 && bricks[2 * 6 + 1] > 0.0, "temperature maxima of bricks 0,0,0 and 0,0,1");
        assert_eq!(occupied_cells(res, &bricks), Some(([0, 0, 8], [16, 8, 16])), "bricks x 0..1, y 0, z 1");
        assert_eq!(occupied_cells(res, &vec![0.0; bricks.len()]), None);
        for (i, j, k) in [(2, 0, 1), (0, 1, 1), (0, 0, 0), (0, 0, 2)] {
            assert_eq!(brick(i, j, k), 0.0, "brick {i},{j},{k}");
        }
        let mut checked = 0;
        for k in 0..3 {
            for j in 0..2 {
                for i in 0..3 {
                    if brick(i, j, k) > 0.0 {
                        continue;
                    }
                    // Sample a lattice inside the brick (clamped to the volume) through the texels.
                    for s in 0..64 {
                        let f = |b: usize, n: i64, axis: f64, lo: f64, w: f64| {
                            let c0 = (b as i64 * BRICK) as f64;
                            let c1 = ((b as i64 + 1) * BRICK).min(n) as f64;
                            lo + (c0 + (c1 - c0) * axis) / n as f64 * w
                        };
                        let a = [(s % 4) as f64 / 3.999, (s / 4 % 4) as f64 / 3.999, (s / 16) as f64 / 3.999];
                        let p = vec3::create(f(i, 20, a[0], origin.x, size.x), f(j, 9, a[1], origin.y, size.y), f(k, 17, a[2], origin.z, size.z));
                        assert_eq!(sample_rgba16f_3d(res, &texels, origin, size, p).0, 0.0, "brick {i},{j},{k} sample {s}");
                        checked += 1;
                    }
                }
            }
        }
        assert!(checked > 0);
    }

    /// A device volume answers shape and temperature presence without a read, reads once on first
    /// CPU use, and from then on is the host volume it read (`device` no longer offers it).
    #[test]
    fn device_volume_reads_once_on_cpu_use() {
        struct Fake(std::sync::atomic::AtomicUsize);
        impl DeviceVolume for Fake {
            fn has_temperature(&self) -> bool { true }
            fn read(&self) -> Result<(Arc<Vec<f64>>, Option<Arc<Vec<f64>>>), String> {
                self.0.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                Ok((Arc::new(vec![0.5; 8]), Some(Arc::new(vec![2.0; 8]))))
            }
            fn buffers(&self) -> Option<Box<dyn std::any::Any>> { None }
        }
        let fake = Arc::new(Fake(std::sync::atomic::AtomicUsize::new(0)));
        let v = create_device([2, 2, 2], vec3::zero(), vec3::create(1.0, 1.0, 1.0), fake.clone()).unwrap();
        assert!(device(&v).is_some() && has_temperature(&v) && cells(&v) == 8);
        assert_eq!(fake.0.load(std::sync::atomic::Ordering::Relaxed), 0);
        assert_eq!(sample_density(&v, vec3::create(0.5, 0.5, 0.5)), 0.5);
        assert_eq!(temperature(&v).unwrap()[3], 2.0);
        assert_eq!(fake.0.load(std::sync::atomic::Ordering::Relaxed), 1);
        assert!(device(&v).is_none());
        assert!(create_device([0, 2, 2], vec3::zero(), vec3::create(1.0, 1.0, 1.0), fake).is_err());
    }

    #[test]
    fn validation_rejects_malformed_volumes_and_media() {
        assert!(create([0, 2, 2], vec3::zero(), vec3::create(1.0, 1.0, 1.0), Arc::new(vec![]), None).is_err());
        assert!(create([2, 2, 2], vec3::zero(), vec3::create(1.0, 0.0, 1.0), Arc::new(vec![0.0; 8]), None).is_err());
        assert!(create([2, 2, 2], vec3::zero(), vec3::create(1.0, 1.0, 1.0), Arc::new(vec![0.0; 7]), None).is_err());
        assert!(create([2, 2, 2], vec3::zero(), vec3::create(1.0, 1.0, 1.0), Arc::new(vec![f64::NAN; 8]), None).is_err());
        assert!(medium(Some(vec3::create(-1.0, 0.0, 0.0)), None, None, None, None, None, None).is_err());
        assert!(medium(None, None, Some(1.0), None, None, None, None).is_err());
        assert!(medium(None, None, Some(-1.0), None, None, None, None).is_err());
        assert!(medium(None, None, None, None, None, Some(0), None).is_err());
        assert!(emission(vec3::create(1.0, 1.0, 1.0), -0.1, 0.0).is_err());
        let a = homogeneous_box([2, 2, 2], vec3::zero(), vec3::create(1.0, 1.0, 1.0), 1.0).unwrap();
        let b = a.clone();
        let c = homogeneous_box([2, 2, 2], vec3::zero(), vec3::create(1.0, 1.0, 1.0), 1.0).unwrap();
        assert!(same(&a, &b) && !same(&a, &c));
    }
}
