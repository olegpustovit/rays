//! Host preparation for the packed float tables consumed by volume_transport.rays.

/// One density bound for every eight-cell brick, x fastest, in the same order as the fine grid.
/// Each bound includes a one-cell halo because trilinear gathers can read across the brick wall.
/// The result covers the f32 gather as well as the CPU's f64 gather.
pub fn majorant_grid(resolution: [usize; 3], density: &[f64]) -> Result<Vec<f64>, String> {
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
    let halo = |brick: usize, n: usize| (brick * 8).saturating_sub(1)..((brick + 1) * 8 + 1).min(n);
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
                // Leave room for float conversion and round-off in the three lerps.
                let bound = if max == 0. {
                    0.
                } else {
                    (max * (1. + 8. * f32::EPSILON as f64)).max(f32::MIN_POSITIVE as f64) as f32
                };
                bounds.push(f64::from(bound));
            }
        }
    }
    Ok(bounds)
}

/// A cell-centred temperature grid in simulation units. At a sample, the emitted linear RGB
/// radiance per world unit is density times temperature times emission.
#[derive(Clone, Debug)]
pub struct Temperature {
    pub grid: std::sync::Arc<Vec<f64>>,
    pub emission: [f64; 3],
}

/// One V0-shaped density grid. Coefficients multiply density to give extinction per world unit.
#[derive(Clone, Debug)]
pub struct Volume {
    pub resolution: [usize; 3],
    pub origin: [f64; 3],
    pub size: [f64; 3],
    pub density: std::sync::Arc<Vec<f64>>,
    pub absorption: [f64; 3],
    pub scattering: f64,
    pub anisotropy: f64,
    pub temperature: Option<Temperature>,
}

impl Volume {
    pub fn majorants(&self) -> Result<Vec<f64>, String> {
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
        if !(self.scattering >= 0.
            && (self.scattering as f32).is_finite()
            && self
                .absorption
                .iter()
                .all(|&a| a >= 0. && ((a + self.scattering) as f32).is_finite())
            && (self.anisotropy as f32).abs() < 1.)
        {
            return Err(
                "path tracer volume needs nonnegative finite coefficients and |anisotropy| < 1"
                    .into(),
            );
        }
        let bounds = majorant_grid(self.resolution, &self.density)?;
        let sigma = self.absorption.iter().copied().fold(0., f64::max) + self.scattering;
        if bounds.iter().any(|b| !((*b * sigma) as f32).is_finite()) {
            return Err("path tracer volume extinction exceeds float32".into());
        }
        if let Some(t) = &self.temperature {
            if t.grid.len() != self.density.len()
                || t.grid.iter().any(|&v| v < 0. || !(v as f32).is_finite())
                || t.emission
                    .iter()
                    .any(|&v| v < 0. || !(v as f32).is_finite())
            {
                return Err("path tracer temperature must match the volume and have finite nonnegative values and emission".into());
            }
            let hot = t.grid.iter().copied().fold(0., f64::max);
            let emission = t.emission.iter().copied().fold(0., f64::max);
            if !((hot * emission) as f32).is_finite() {
                return Err("path tracer volume emission exceeds float32".into());
            }
        }
        Ok(bounds)
    }
}
