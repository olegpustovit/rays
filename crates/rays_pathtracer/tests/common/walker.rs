//! A brute-force CPU scene for `cpu_trace`: triangles of one mesh (prim = triangle index) and round capsules
//! per strand segment (instance -2, prim = segment), as the device's capsule loop reports them.
#![allow(dead_code)]
use flow_check::ray_host::{self, Hit};
use std::sync::Arc;

type V = [f64; 3];
fn sub(a: V, b: V) -> V { [a[0] - b[0], a[1] - b[1], a[2] - b[2]] }
fn dot(a: V, b: V) -> f64 { a[0] * b[0] + a[1] * b[1] + a[2] * b[2] }
fn cross(a: V, b: V) -> V { [a[1] * b[2] - a[2] * b[1], a[2] * b[0] - a[0] * b[2], a[0] * b[1] - a[1] * b[0]] }
fn scale(a: V, k: f64) -> V { [a[0] * k, a[1] * k, a[2] * k] }
fn add(a: V, b: V) -> V { [a[0] + b[0], a[1] + b[1], a[2] + b[2]] }
fn normalize(a: V) -> V { scale(a, 1. / dot(a, a).sqrt()) }

/// The triangles of a packed mesh, in index order.
pub fn triangles(mesh: &rays::mesh::Mesh) -> Vec<[V; 3]> {
    let view = rays::mesh::view::packed_view(mesh).unwrap();
    let at = |k: u32| { let p = view.vertices.get(k as usize); [p.x, p.y, p.z] };
    view.indices.chunks_exact(3).map(|t| [at(t[0] as u32), at(t[1] as u32), at(t[2] as u32)]).collect()
}

/// The device's capsule test (flow_shader's `rays_curve_intersect`): every root of the cylinder and both caps
/// within [tmin, tmax], exits included, in a frame shifted to the segment's middle; and the outward normal.
fn capsule(o: V, d: V, a: V, b: V, r: f64, tmin: f64, tmax: f64) -> Option<(f64, V)> {
    let shift = dot(sub(scale(add(a, b), 0.5), o), d);
    let o = add(o, scale(d, shift));
    let (tmin, tmax) = (tmin - shift, tmax - shift);
    let (ba, oa, ob) = (sub(b, a), sub(o, a), sub(o, b));
    let (baba, bard, baoa) = (dot(ba, ba), dot(ba, d), dot(ba, oa));
    let qa = baba - bard * bard;
    let qb = baba * dot(d, oa) - baoa * bard;
    let qc = baba * dot(oa, oa) - baoa * baoa - r * r * baba;
    let disc = qb * qb - qa * qc;
    let root = disc.max(0.).sqrt();
    let safe = if qa != 0. { qa } else { 1. };
    let mut best = f64::INFINITY;
    let mut nearer = |t: f64, valid: bool| if valid && t >= tmin && t <= tmax && t < best { best = t };
    for t in [(-qb - root) / safe, (-qb + root) / safe] {
        let y = baoa + t * bard;
        nearer(t, qa > 0. && disc >= 0. && y > 0. && y < baba);
    }
    let ha = dot(oa, d);
    let cap_a = ha * ha - (dot(oa, oa) - r * r);
    for t in [-ha - cap_a.max(0.).sqrt(), -ha + cap_a.max(0.).sqrt()] {
        nearer(t, cap_a >= 0. && baoa + t * bard <= 0.);
    }
    let hb = dot(ob, d);
    let cap_b = hb * hb - (dot(ob, ob) - r * r);
    for t in [-hb - cap_b.max(0.).sqrt(), -hb + cap_b.max(0.).sqrt()] {
        nearer(t, cap_b >= 0. && baoa + t * bard >= baba);
    }
    if !best.is_finite() {
        return None;
    }
    let k = ((baoa + best * bard) / if baba > 0. { baba } else { 1. }).clamp(0., 1.);
    let p = add(o, scale(d, best));
    Some((best + shift, normalize(sub(p, add(a, scale(ba, k))))))
}

pub fn register(triangles: Vec<[V; 3]>, capsules: Vec<(V, V, f64)>) {
    ray_host::register(
        1,
        Arc::new(move |q: &[f64]| {
            let o = [q[0], q[1], q[2]];
            let d = normalize([q[3], q[4], q[5]]);
            let mut best = ray_host::MISS;
            for (k, [p0, p1, p2]) in triangles.iter().enumerate() {
                let (e1, e2) = (sub(*p1, *p0), sub(*p2, *p0));
                let pv = cross(d, e2);
                let det = dot(e1, pv);
                if det.abs() > 1e-12 {
                    let inv = 1. / det;
                    let tv = sub(o, *p0);
                    let u = dot(tv, pv) * inv;
                    let qv = cross(tv, e1);
                    let v = dot(d, qv) * inv;
                    let t = dot(e2, qv) * inv;
                    if u >= 0. && v >= 0. && u + v <= 1. && t >= q[6] && t <= q[7] && (!best.hit || t < best.t) {
                        let [nx, ny, nz] = normalize(cross(e1, e2));
                        best = Hit { t, prim: k as i64, u, v, nx, ny, nz, hit: true, instance: 0 };
                    }
                }
            }
            for (k, (a, b, r)) in capsules.iter().enumerate() {
                if let Some((t, [nx, ny, nz])) = capsule(o, d, *a, *b, *r, q[6], q[7])
                    && (!best.hit || t < best.t) {
                        best = Hit { t, prim: k as i64, u: 0., v: 0., nx, ny, nz, hit: true, instance: -2 };
                    }
            }
            best
        }),
    );
}

fn aces8(c: f64) -> f64 {
    ((c * (2.51 * c + 0.03) / (c * (2.43 * c + 0.59) + 0.14)).clamp(0., 1.).powf(1. / 2.2) * 255.).round()
}

/// Rows of the film: '.' equal, digits the largest channel difference in tens (9 for 90 or more).
pub fn diff_map(accum: &[f64], film: &[u8], width: usize, height: usize) -> String {
    let mut out = String::new();
    for y in 0..height {
        for x in 0..width {
            let p = y * width + x;
            let weight = accum[4 * p + 3].max(1.);
            let worst = (0..3).map(|c| (aces8(accum[4 * p + c] / weight) - film[4 * p + c] as f64).abs()).fold(0., f64::max);
            out.push(if worst == 0. { '.' } else { char::from(b'0' + (worst / 10.).min(9.) as u8) });
        }
        out.push('\n');
    }
    out
}

/// ACES and 8-bit quantization of a CPU accumulation, compared with the device's RGBA8 film:
/// (channels that differ, RMSE in display units, largest channel difference).
pub fn compare(accum: &[f64], film: &[u8], pixels: usize) -> (usize, f64, f64) {
    let aces = |c: f64| (c * (2.51 * c + 0.03) / (c * (2.43 * c + 0.59) + 0.14)).clamp(0., 1.).powf(1. / 2.2);
    let (mut different, mut squares, mut worst) = (0, 0., 0f64);
    for pixel in 0..pixels {
        let weight = accum[4 * pixel + 3].max(1.);
        for c in 0..3 {
            let x = (aces(accum[4 * pixel + c] / weight) * 255.).round();
            let y = film[4 * pixel + c] as f64;
            if x != y {
                different += 1;
            }
            squares += ((x - y) / 255.).powi(2);
            worst = worst.max((x - y).abs());
        }
    }
    (different, (squares / (pixels * 3) as f64).sqrt(), worst)
}
