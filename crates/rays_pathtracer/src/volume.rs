//! Preparation for the packed float tables consumed by volume_transport.rays.

/// One density bound for every eight-cell brick, x fastest, in the same order as the fine grid.
/// Each bound includes a one-cell halo because trilinear gathers can read across the brick wall.
/// The result covers the f32 gather as well as the CPU's f64 gather.
pub fn majorant_grid(resolution: [usize; 3], density: &[f64]) -> Result<Vec<f64>, String> {
    majorant_grid_with_halo(resolution, density, 1)
}

fn majorant_grid_with_halo(resolution: [usize; 3], density: &[f64], halo_cells: usize) -> Result<Vec<f64>, String> {
    let [nx, ny, nz] = resolution;
    if resolution.contains(&0)
        || nx.checked_mul(ny).and_then(|n| n.checked_mul(nz)) != Some(density.len())
        || density.len() > i32::MAX as usize
    {
        return Err("invalid path tracer volume resolution or density length".into());
    }
    if density
        .iter()
        .any(|&v| !(0. ..=f32::MAX as f64 / 2.).contains(&v))
    {
        return Err(
            "path tracer volume density must be finite, nonnegative and fit in a float table"
                .into(),
        );
    }
    let [bx, by, bz] = resolution.map(|n| n.div_ceil(8));
    let mut bounds = Vec::new();
    bounds
        .try_reserve_exact(bx * by * bz)
        .map_err(|_| "path tracer majorant allocation failed")?;
    let halo = |brick: usize, n: usize| (brick * 8).saturating_sub(halo_cells)..((brick + 1) * 8 + halo_cells).min(n);
    for k in 0..bz {
        for j in 0..by {
            for i in 0..bx {
                let mut max: f64 = 0.;
                for z in halo(k, nz) {
                    for y in halo(j, ny) {
                        let row = nx * (y + ny * z);
                        for x in halo(i, nx) {
                            max = max.max(density[row + x]);
                        }
                    }
                }
                // Allow for float conversion and round-off in the separable reconstruction.
                let bound = if max == 0. {
                    0.
                } else {
                    let margin = if halo_cells >= 2 { 64. } else { 8. };
                    (max * (1. + margin * f32::EPSILON as f64)).max(f32::MIN_POSITIVE as f64) as f32
                };
                bounds.push(f64::from(bound));
            }
        }
    }
    Ok(bounds)
}

/// A cell-centred temperature grid in simulation units with a linear RGB emission coefficient.
#[derive(Clone, Debug)]
pub struct Temperature {
    pub grid: std::sync::Arc<Vec<f64>>,
    pub emission: [f64; 3],
    /// A scene medium emits above this threshold independently of density. None uses the
    /// direct tracer API's density-weighted temperature convention.
    pub threshold: Option<f64>,
}

/// Cycle displacements in the volume's local space, with sample-time detail settings.
#[derive(Clone, Debug)]
pub struct FlowMap {
    pub offsets: std::sync::Arc<Vec<f64>>,
    pub size: [f64; 3],
    pub frequency: f64,
    pub phase: f64,
    pub strength: f64,
}

/// One V0-shaped density grid. Coefficients multiply density to give extinction per world unit.
#[derive(Clone, Debug)]
pub struct Volume {
    pub resolution: [usize; 3],
    pub origin: [f64; 3],
    pub size: [f64; 3],
    pub density: std::sync::Arc<Vec<f64>>,
    pub absorption: [f64; 3],
    pub scattering: [f64; 3],
    pub spectral: bool,
    pub flow: Option<FlowMap>,
    pub anisotropy: f64,
    pub temperature: Option<Temperature>,
    /// The scene's look (`rays::volume::Look`): density remap, blackbody ramp and dual-lobe phase.
    /// The default traces as before looks existed; octaves and the light grid are raster-only.
    pub look: rays::volume::Look,
}

impl Volume {
    pub fn tracks_spectrally(&self) -> bool {
        self.spectral && [self.absorption, self.scattering].iter().any(|c| c[0] != c[1] || c[0] != c[2])
    }

    fn max_extinction(&self) -> f64 {
        let max = |c: [f64; 3]| c.into_iter().fold(0., f64::max);
        max(self.absorption) + max(self.scattering)
    }

    pub(crate) fn validate_medium(&self) -> Result<(), String> {
        let usable_box = (0..3).all(|axis| {
            let o = self.origin[axis] as f32;
            let e = self.size[axis] as f32;
            let hi = o + e;
            o.is_finite()
                && hi.is_finite()
                && hi > o
                && e >= f32::MIN_POSITIVE
                && (self.resolution[axis] as f32 / e).is_finite()
                && self.resolution[axis] <= (1 << 24)
        });
        if !usable_box {
            return Err("path tracer volume bounds and resolution must fit in float32".into());
        }
        if !self.spectral && self.scattering != [self.scattering[0]; 3] {
            return Err(SceneVolumeError::SpectralScattering.to_string());
        }
        if !((self.max_extinction() as f32).is_finite()
            && self.absorption.iter().chain(&self.scattering).all(|&c| c >= 0. && c.is_finite())
            && (self.anisotropy as f32).abs() < 1.)
        {
            return Err(
                "path tracer volume needs nonnegative finite coefficients and |anisotropy| < 1"
                    .into(),
            );
        }
        Ok(())
    }

    pub(crate) fn density_halo(&self) -> usize {
        1 + usize::from(self.look.cubic_density) + usize::from(self.look.prefilter_density)
    }

    pub(crate) fn prefiltered_density(&self) -> Vec<f64> {
        let [nx, ny, nz] = self.resolution;
        let taps = [(-1, 0.25), (0, 0.5), (1, 0.25)];
        let offset = |index: usize, delta, size| index.saturating_add_signed(delta).min(size - 1);
        let mut result = Vec::with_capacity(self.density.len());
        for z in 0..nz {
            for y in 0..ny {
                for x in 0..nx {
                    let mut sample = 0.;
                    for (dz, wz) in taps {
                        for (dy, wy) in taps {
                            let row = nx * (offset(y, dy, ny) + ny * offset(z, dz, nz));
                            for (dx, wx) in taps {
                                sample += self.density[row + offset(x, dx, nx)] * (wx * wy * wz);
                            }
                        }
                    }
                    result.push(sample);
                }
            }
        }
        result
    }

    pub fn majorants(&self) -> Result<Vec<f64>, String> {
        self.validate_medium()?;
        let halo = self.density_halo();
        let mut bounds = majorant_grid_with_halo(self.resolution, &self.density, halo)?;
        if self.look.remaps() {
            // the remap is monotone, so the remapped bound bounds every remapped trilinear sample;
            // the margin covers the device's float pow
            for b in &mut bounds {
                let r = self.look.remap(*b);
                *b = if r > 0. { f64::from((r * (1. + 64. * f32::EPSILON as f64)).max(f32::MIN_POSITIVE as f64) as f32) } else { 0. };
            }
        }
        let mut detail_bound = 1.;
        if let Some(flow) = &self.flow {
            if self.density.len().checked_mul(3) != Some(flow.offsets.len())
                || self.density.len() > i32::MAX as usize / 3
                || !(0. ..=1.).contains(&flow.strength)
                || !(flow.frequency >= 0. && (flow.frequency as f32).is_finite())
                || !flow.phase.is_finite()
                || flow.size.iter().any(|&v| !(v > 0. && (v as f32).is_finite()))
                || flow.offsets.iter().chain(&flow.size).any(|&v| {
                    !((v as f32).is_finite() && ((v * flow.frequency) as f32).abs() <= f32::MAX / 16.)
                })
            {
                return Err("path tracer flow map needs three finite displacements per density cell and valid detail settings".into());
            }
            detail_bound += flow.strength;
        }
        let proposal = self.max_extinction().max(1.);
        if bounds.iter().any(|b| !((*b * detail_bound * proposal) as f32).is_finite()) {
            return Err("path tracer volume extinction exceeds float32".into());
        }
        if let Some(t) = &self.temperature {
            if t.grid.len() != self.density.len()
                || t.grid
                    .iter()
                    .any(|&v| (t.threshold.is_none() && v < 0.) || !(v as f32).is_finite())
                || t.emission
                    .iter()
                    .any(|&v| v < 0. || !(v as f32).is_finite())
            {
                return Err("path tracer temperature must match the volume and have finite nonnegative values and emission".into());
            }
            let threshold = t.threshold.unwrap_or(0.);
            let hot =
                (t.grid.iter().copied().fold(f64::NEG_INFINITY, f64::max) - threshold).max(0.);
            if !(threshold as f32).is_finite() || !(hot as f32).is_finite() {
                return Err("path tracer temperature and threshold must fit in float32".into());
            }
            let emission = t.emission.iter().copied().fold(0., f64::max);
            if !((hot * emission) as f32).is_finite() {
                return Err("path tracer volume emission exceeds float32".into());
            }
        }
        Ok(bounds)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SceneVolumeError {
    Transform,
    Multiple,
    SpectralScattering,
}

impl std::fmt::Display for SceneVolumeError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(match self {
            Self::Transform => "E_VOLUME_TRANSFORM: Path tracing needs a translated or positively scaled volume box.",
            Self::Multiple => "E_VOLUME_COUNT: Path tracing supports one volume per scene.",
            Self::SpectralScattering => "E_VOLUME_SCATTERING: Path tracing needs the same scattering coefficient in each channel.",
        })
    }
}

impl std::error::Error for SceneVolumeError {}

/// A scene medium with its source grids still in their original storage.
#[derive(Clone)]
pub struct SceneVolume {
    // Grid storage stays in source until the installation path has chosen its backend.
    pub(crate) description: Volume,
    pub(crate) source: rays::volume::Volume,
    pub(crate) density_scale: f64,
    pub(crate) flow_bake: Option<renderer::volume_flow_bake::Input>,
}

/// Resolve the box and coefficients without materializing device grids.
pub fn scene_volume(scene: &rays::scene3::Scene3) -> Result<Option<SceneVolume>, SceneVolumeError> {
    use rays::scene3::walk::iter_volumes;
    use rays::volume as source;
    use rays_math::mat4;

    let mut drawing = None;
    let mut multiple = false;
    iter_volumes(
        &mut |node| {
            multiple |= drawing.replace(node.clone()).is_some();
        },
        scene,
    );
    if multiple {
        return Err(SceneVolumeError::Multiple);
    }
    let Some(node) = drawing else { return Ok(None) };
    let v = &node.volume;
    let m = node.medium;
    let rgb = |v: rays_math::vec3::T| [v.x, v.y, v.z];
    let [sx, sy, sz] = rgb(m.scattering);
    if !m.spectral && (sx != sy || sx != sz) {
        return Err(SceneVolumeError::SpectralScattering);
    }
    // ponytail: the packed tracker clips a world-space AABB. Walk in local coordinates when
    // rotated volumes are needed. Reflections also need reversed grid addresses.
    for row in 0..4 {
        for col in 0..4 {
            let x = mat4::get(&node.transform, row, col).expect("matrix entry");
            if !x.is_finite()
                || match (row, col) {
                    (3, 3) => x != 1.,
                    (3, _) => x != 0.,
                    (_, 3) => false,
                    _ if row == col => x <= 0.,
                    _ => x != 0.,
                }
            {
                return Err(SceneVolumeError::Transform);
            }
        }
    }
    let emission = rgb(m.emission.color).map(|c| c * m.emission.scale);
    let temperature = emission.iter().any(|&v| v != 0.).then(|| Temperature {
        grid: Default::default(),
        emission,
        threshold: Some(m.emission.threshold),
    });
    let description = Volume {
        resolution: source::resolution(v).map(|n| n as usize),
        origin: rgb(mat4::transform_point(&node.transform, source::origin(v))),
        size: rgb(mat4::transform_direction(&node.transform, source::size(v))),
        density: Default::default(),
        absorption: rgb(m.absorption),
        scattering: [sx, sy, sz],
        spectral: m.spectral,
        flow: source::flow_map(v).filter(|_| m.flow_strength != 0.).map(|offsets| FlowMap {
            offsets: offsets.clone(),
            size: rgb(source::size(v)),
            frequency: m.flow_frequency,
            phase: m.flow_phase,
            strength: m.flow_strength,
        }),
        anisotropy: m.phase_g,
        temperature,
        look: m.look,
    };
    let flow_bake = if m.flow_per_sample || m.look.cubic_density || m.look.prefilter_density { None } else { renderer::volume_flow_bake::Input::new(v, m) };
    Ok(Some(SceneVolume { description, source: v.clone(), density_scale: m.density_scale, flow_bake }))
}

impl SceneVolume {
    pub(crate) fn materialize(&self) -> Volume {
        use rays::volume as source;
        use std::sync::Arc;

        let raw = source::density(&self.source);
        let mut v = self.description.clone();
        v.density = if self.density_scale == 1. && raw.iter().all(|&d| d >= 0.) {
            raw.clone()
        } else {
            Arc::new(raw.iter().map(|&d| d.max(0.) * self.density_scale).collect())
        };
        if let Some(t) = &mut v.temperature {
            t.grid = source::temperature(&self.source).unwrap_or(&v.density).clone();
        }
        v
    }
}

/// Resolve and materialize the scene's single medium for a CPU consumer.
pub fn from_scene(scene: &rays::scene3::Scene3) -> Result<Option<Volume>, SceneVolumeError> {
    Ok(scene_volume(scene)?.map(|v| v.materialize()))
}
