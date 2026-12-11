//! Polyline Laplacian/Taubin smoothing and Catmull-Rom resampling (CPU reference).
use rdk_core::error::{self, Code};
use rdk_core::{
    geometry, packed,
    topology::{self, PrimitiveKind},
};

fn fail(op: &str, message: impl Into<String>) -> error::T {
    error::new(op, Code::InvalidParameter, message.into())
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SmoothMode {
    Laplacian,
    Taubin,
}

#[derive(Clone, Copy, Debug)]
pub struct SmoothParams {
    pub iterations: i64,
    pub mode: SmoothMode,
    pub step: f64,
    pub pin_ends: bool,
}

impl Default for SmoothParams {
    fn default() -> Self {
        Self {
            iterations: 8,
            mode: SmoothMode::Taubin,
            step: 0.5,
            pin_ends: true,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ResampleMethod {
    Linear,
    CatmullRom,
}

#[derive(Clone, Copy, Debug)]
pub struct ResampleParams {
    pub segments: i64,
    pub method: ResampleMethod,
}

impl Default for ResampleParams {
    fn default() -> Self {
        Self {
            segments: 32,
            method: ResampleMethod::CatmullRom,
        }
    }
}

fn positions_xyz(geo: &geometry::T) -> Result<(Vec<f64>, Vec<f64>, Vec<f64>), error::T> {
    let view = packed::float3::view::view(geometry::positions(geo))?;
    Ok((view.x.to_vec(), view.y.to_vec(), view.z.to_vec()))
}

fn pack_positions(x: &[f64], y: &[f64], z: &[f64]) -> Result<packed::float3::T, error::T> {
    let n = x.len() as i64;
    let mut b = packed::float3::builder::create(n)?;
    for i in 0..n {
        let i = i as usize;
        packed::float3::builder::set(&mut b, i as i64, x[i], y[i], z[i])?;
    }
    packed::float3::builder::freeze(&mut b)
}

fn catmull(p0: [f64; 3], p1: [f64; 3], p2: [f64; 3], p3: [f64; 3], t: f64) -> [f64; 3] {
    let t2 = t * t;
    let t3 = t2 * t;
    let mut out = [0.0; 3];
    for c in 0..3 {
        out[c] = 0.5
            * ((2.0 * p1[c])
                + (-p0[c] + p2[c]) * t
                + (2.0 * p0[c] - 5.0 * p1[c] + 4.0 * p2[c] - p3[c]) * t2
                + (-p0[c] + 3.0 * p1[c] - 3.0 * p2[c] + p3[c]) * t3);
    }
    out
}

fn lerp(a: [f64; 3], b: [f64; 3], t: f64) -> [f64; 3] {
    [a[0] + (b[0] - a[0]) * t, a[1] + (b[1] - a[1]) * t, a[2] + (b[2] - a[2]) * t]
}

fn point_at(x: &[f64], y: &[f64], z: &[f64], idx: usize) -> [f64; 3] {
    [x[idx], y[idx], z[idx]]
}

/// Laplacian / Taubin smooth along open and closed polylines. Polygons are left unchanged.
/// Endpoints of open polylines stay fixed when `pin_ends` is true.
pub fn smooth(geo: &geometry::T, params: &SmoothParams) -> Result<geometry::T, error::T> {
    if params.iterations < 0 {
        return Err(fail("curve_smooth", "iterations must be >= 0"));
    }
    if !(0.0..=1.0).contains(&params.step) || !params.step.is_finite() {
        return Err(fail("curve_smooth", "step must be finite and in [0, 1]"));
    }
    let topo = topology::view::view(geometry::topology(geo))?;
    let (mut x, mut y, mut z) = positions_xyz(geo)?;
    let n = x.len();
    if n == 0 || params.iterations == 0 {
        return Ok(geo.clone());
    }

    let (odd, even) = match params.mode {
        SmoothMode::Laplacian => (params.step, params.step),
        SmoothMode::Taubin => (params.step, -(params.step + 0.03).min(1.0)),
    };

    for iter in 0..params.iterations {
        let amount = if iter % 2 == 0 { odd } else { even };
        let mut nx = x.clone();
        let mut ny = y.clone();
        let mut nz = z.clone();
        for (prim, &kind_code) in topo.primitive_kinds.iter().enumerate() {
            let kind = match kind_code {
                1 => PrimitiveKind::OpenPolyline,
                2 => PrimitiveKind::ClosedPolyline,
                _ => continue,
            };
            let first = topo.primitive_offsets[prim] as usize;
            let last = topo.primitive_offsets[prim + 1] as usize;
            let count = last - first;
            if count < 2 {
                continue;
            }
            let closed = kind == PrimitiveKind::ClosedPolyline;
            for local in 0..count {
                if !closed && params.pin_ends && (local == 0 || local + 1 == count) {
                    continue;
                }
                let p = topo.vertex_points[first + local] as usize;
                let prev_local = if local == 0 {
                    if closed {
                        count - 1
                    } else {
                        continue;
                    }
                } else {
                    local - 1
                };
                let next_local = if local + 1 == count {
                    if closed {
                        0
                    } else {
                        continue;
                    }
                } else {
                    local + 1
                };
                let a = topo.vertex_points[first + prev_local] as usize;
                let b = topo.vertex_points[first + next_local] as usize;
                let ax = 0.5 * (x[a] + x[b]);
                let ay = 0.5 * (y[a] + y[b]);
                let az = 0.5 * (z[a] + z[b]);
                nx[p] = x[p] + amount * (ax - x[p]);
                ny[p] = y[p] + amount * (ay - y[p]);
                nz[p] = z[p] + amount * (az - z[p]);
            }
        }
        x = nx;
        y = ny;
        z = nz;
    }
    if x.iter().chain(y.iter()).chain(z.iter()).any(|v| !v.is_finite()) {
        return Err(fail("curve_smooth", "smoothed positions are non-finite"));
    }
    geometry::with_positions(pack_positions(&x, &y, &z)?, geo)
}

fn resample_curve(
    pts: &[[f64; 3]],
    segments: usize,
    method: ResampleMethod,
    closed: bool,
) -> Vec<[f64; 3]> {
    let n = pts.len();
    if n < 2 || segments < 1 {
        return pts.to_vec();
    }
    let samples = if closed { segments } else { segments + 1 };
    let mut out = Vec::with_capacity(samples);
    for s in 0..samples {
        let u = if samples == 1 {
            0.0
        } else if closed {
            (s as f64) / (segments as f64)
        } else {
            (s as f64) / (segments as f64)
        };
        let path_u = if closed { u * n as f64 } else { u * (n - 1) as f64 };
        let i = path_u.floor() as usize;
        let t = path_u - i as f64;
        let p = match method {
            ResampleMethod::Linear => {
                let i0 = i % n;
                let i1 = if closed { (i + 1) % n } else { (i + 1).min(n - 1) };
                lerp(pts[i0], pts[i1], t)
            }
            ResampleMethod::CatmullRom => {
                let i1 = if closed { i % n } else { i.min(n - 1) };
                let i2 = if closed {
                    (i1 + 1) % n
                } else {
                    (i1 + 1).min(n - 1)
                };
                let i0 = if closed {
                    (i1 + n - 1) % n
                } else {
                    i1.saturating_sub(1)
                };
                let i3 = if closed {
                    (i2 + 1) % n
                } else {
                    (i2 + 1).min(n - 1)
                };
                catmull(pts[i0], pts[i1], pts[i2], pts[i3], t)
            }
        };
        out.push(p);
    }
    out
}

/// Rebuild curve primitives with a fixed segment count using linear or Catmull-Rom interpolation.
/// Point attributes other than P are dropped (ponytail: transfer when a sketch needs them).
pub fn resample(geo: &geometry::T, params: &ResampleParams) -> Result<geometry::T, error::T> {
    if params.segments < 1 {
        return Err(fail("curve_resample", "segments must be >= 1"));
    }
    let topo = topology::view::view(geometry::topology(geo))?;
    let (x, y, z) = positions_xyz(geo)?;
    let mut out_pts: Vec<(f64, f64, f64)> = Vec::new();
    let mut vertex_points: Vec<u32> = Vec::new();
    let mut offsets: Vec<u32> = vec![0];
    let mut kinds: Vec<PrimitiveKind> = Vec::new();

    for (prim, &kind_code) in topo.primitive_kinds.iter().enumerate() {
        let kind = match kind_code {
            1 => PrimitiveKind::OpenPolyline,
            2 => PrimitiveKind::ClosedPolyline,
            0 => {
                // Keep polygons as point copies of their rings (no resample).
                let first = topo.primitive_offsets[prim] as usize;
                let last = topo.primitive_offsets[prim + 1] as usize;
                for v in first..last {
                    let p = topo.vertex_points[v] as usize;
                    let idx = out_pts.len() as u32;
                    out_pts.push((x[p], y[p], z[p]));
                    vertex_points.push(idx);
                }
                offsets.push(vertex_points.len() as u32);
                kinds.push(PrimitiveKind::Polygon);
                continue;
            }
            _ => {
                return Err(fail(
                    "curve_resample",
                    "unsupported primitive kind",
                ))
            }
        };
        let first = topo.primitive_offsets[prim] as usize;
        let last = topo.primitive_offsets[prim + 1] as usize;
        let mut pts = Vec::with_capacity(last - first);
        for v in first..last {
            let p = topo.vertex_points[v] as usize;
            pts.push(point_at(&x, &y, &z, p));
        }
        let closed = kind == PrimitiveKind::ClosedPolyline;
        let samples = resample_curve(&pts, params.segments as usize, params.method, closed);
        for p in &samples {
            let idx = out_pts.len() as u32;
            out_pts.push((p[0], p[1], p[2]));
            vertex_points.push(idx);
        }
        offsets.push(vertex_points.len() as u32);
        kinds.push(kind);
    }

    if out_pts.is_empty() {
        return Ok(geo.clone());
    }
    if out_pts.iter().any(|&(a, b, c)| !(a.is_finite() && b.is_finite() && c.is_finite())) {
        return Err(fail("curve_resample", "resampled positions are non-finite"));
    }
    let positions = pack_positions(
        &out_pts.iter().map(|p| p.0).collect::<Vec<_>>(),
        &out_pts.iter().map(|p| p.1).collect::<Vec<_>>(),
        &out_pts.iter().map(|p| p.2).collect::<Vec<_>>(),
    )?;
    let topo = topology::create_owned(out_pts.len() as i64, vertex_points, offsets, kinds)?;
    geometry::create(positions, topo, None, None, None)
}

#[cfg(test)]
mod tests {
    use super::*;
    use rdk_ops::line_geometry;

    fn open_zigzag() -> geometry::T {
        line_geometry::polyline(
            &line_geometry::Params { closed: false },
            &[
                (0.0, 0.0, 0.0),
                (1.0, 1.0, 0.0),
                (2.0, 0.0, 0.0),
                (3.0, 1.0, 0.0),
                (4.0, 0.0, 0.0),
            ],
        )
        .unwrap()
    }

    #[test]
    fn taubin_pin_ends_reduces_zigzag_amplitude() {
        let g = open_zigzag();
        let (x0, y0, _) = positions_xyz(&g).unwrap();
        let amp0 = y0.iter().copied().map(f64::abs).fold(0.0, f64::max);
        let s = smooth(
            &g,
            &SmoothParams {
                iterations: 12,
                mode: SmoothMode::Taubin,
                step: 0.5,
                pin_ends: true,
            },
        )
        .unwrap();
        let (x1, y1, _) = positions_xyz(&s).unwrap();
        assert_eq!(x1[0].to_bits(), x0[0].to_bits());
        assert_eq!(x1[4].to_bits(), x0[4].to_bits());
        let amp1 = y1.iter().copied().map(f64::abs).fold(0.0, f64::max);
        assert!(amp1 + 1e-9 < amp0, "amp {amp0} -> {amp1}");
    }

    #[test]
    fn catmull_rom_resample_is_deterministic_and_keeps_ends() {
        let g = open_zigzag();
        let a = resample(
            &g,
            &ResampleParams {
                segments: 16,
                method: ResampleMethod::CatmullRom,
            },
        )
        .unwrap();
        let b = resample(
            &g,
            &ResampleParams {
                segments: 16,
                method: ResampleMethod::CatmullRom,
            },
        )
        .unwrap();
        let (xa, ya, za) = positions_xyz(&a).unwrap();
        let (xb, yb, zb) = positions_xyz(&b).unwrap();
        assert_eq!(xa, xb);
        assert_eq!(ya, yb);
        assert_eq!(za, zb);
        assert_eq!(xa.len(), 17);
        assert!((xa[0] - 0.0).abs() < 1e-12 && (ya[0] - 0.0).abs() < 1e-12);
        assert!((xa[16] - 4.0).abs() < 1e-12 && (ya[16] - 0.0).abs() < 1e-12);
    }
}
