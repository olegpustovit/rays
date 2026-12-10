//! Dense CPU reference for rasterizing geometry onto cell-centred volume grids.
use rdk_core::{attribute, cancel, error, geometry, packed, support};
use rdk_geom::{
    predicates::{Sign, orient2d, orient3d},
    surface_index,
};

#[derive(Clone, Copy)]
pub struct GridBox {
    pub resolution: [i64; 3],
    pub origin: [f64; 3],
    pub size: [f64; 3],
}

#[derive(Clone, Copy)]
pub enum Mode {
    Density,
    Sdf,
}

fn invalid(message: &str) -> error::T {
    error::new("volume_raster", error::Code::InvalidParameter, message.to_owned())
}

fn memory() -> error::T {
    error::new(
        "volume_raster",
        error::Code::ArrayMemory,
        "Volume rasterization exceeds CPU storage bounds".into(),
    )
}

fn reserved<T>(count: usize) -> Result<Vec<T>, error::T> {
    let mut values = Vec::new();
    values.try_reserve_exact(count).map_err(|_| memory())?;
    Ok(values)
}

fn filled<T: Clone>(count: usize, value: T) -> Result<Vec<T>, error::T> {
    let mut values = reserved(count)?;
    values.resize(count, value);
    Ok(values)
}

struct Lattice {
    n: [usize; 3],
    step: [f64; 3],
    axes: [Vec<f64>; 3],
    cells: usize,
}

impl Lattice {
    fn new(b: GridBox, bytes_per_cell: usize) -> Result<Self, error::T> {
        if b.resolution.iter().any(|&n| n <= 0) {
            return Err(invalid("Volume resolution must be positive"));
        }
        let cells = b
            .resolution
            .iter()
            .try_fold(1usize, |acc, &n| acc.checked_mul(usize::try_from(n).ok()?))
            .ok_or_else(memory)?;
        // ponytail: bound transient dense grids before touching memory. Move to a shared scratch budget
        // or a device/sparse implementation when larger rasters are needed.
        if cells > (512 << 20) / bytes_per_cell {
            return Err(memory());
        }
        let n = b.resolution.map(|n| n as usize);
        let step = std::array::from_fn(|a| b.size[a] / n[a] as f64);
        let mut axes = [Vec::new(), Vec::new(), Vec::new()];
        for a in 0..3 {
            let end = b.origin[a] + b.size[a];
            if !b.origin[a].is_finite() || !end.is_finite() || end <= b.origin[a] || step[a] <= 0.0 {
                return Err(invalid("Volume bounds must be finite and have positive extent"));
            }
            axes[a] = reserved(n[a])?;
            axes[a].extend((0..n[a]).map(|i| b.origin[a] + (i as f64 + 0.5) * step[a]));
            if axes[a][0] <= b.origin[a] || axes[a][n[a] - 1] >= end || axes[a].windows(2).any(|p| p[0] >= p[1]) {
                return Err(invalid("Volume cell centres are not representable within the bounds"));
            }
        }
        Ok(Self { n, step, axes, cells })
    }

    fn index(&self, [i, j, k]: [usize; 3]) -> usize {
        i + self.n[0] * (j + self.n[1] * k)
    }

    fn coords(&self, i: usize) -> [usize; 3] {
        let [nx, ny, _] = self.n;
        [i % nx, i / nx % ny, i / (nx * ny)]
    }

    fn position(&self, ijk: [usize; 3]) -> [f64; 3] {
        std::array::from_fn(|a| self.axes[a][ijk[a]])
    }
}

fn triangles(
    index: &surface_index::T,
    mesh: &geometry::T,
    token: Option<&cancel::T>,
) -> Result<Vec<[[f64; 3]; 3]>, error::T> {
    let view = packed::float3::view::view(geometry::positions(mesh))?;
    let count = surface_index::triangle_count(index);
    let mut out = reserved(count as usize)?;
    for t in 0..count {
        cancel::poll(token, t, 4095)?;
        out.push(std::array::from_fn(|i| {
            let p = surface_index::view::triangle_point(index, t, i as i64) as usize;
            [view.x[p], view.y[p], view.z[p]]
        }));
    }
    Ok(out)
}

fn bounds(triangles: &[[[f64; 3]; 3]], resolution: [i64; 3]) -> GridBox {
    let mut lo = [f64::INFINITY; 3];
    let mut hi = [f64::NEG_INFINITY; 3];
    for p in triangles.iter().flatten() {
        for a in 0..3 {
            lo[a] = lo[a].min(p[a]);
            hi[a] = hi[a].max(p[a]);
        }
    }
    let extent = std::array::from_fn::<_, 3, _>(|a| hi[a] - lo[a]);
    let widest = extent.into_iter().fold(0.0, f64::max);
    let pad = std::array::from_fn::<_, 3, _>(|a| {
        let span = if extent[a] == 0.0 { widest } else { extent[a] };
        span / resolution[a].saturating_sub(2).max(1) as f64
    });
    GridBox {
        resolution,
        origin: std::array::from_fn(|a| lo[a] - pad[a]),
        size: std::array::from_fn(|a| extent[a] + 2.0 * pad[a]),
    }
}

fn parity(l: &Lattice, triangles: &[[[f64; 3]; 3]], token: Option<&cancel::T>) -> Result<Vec<u8>, error::T> {
    let mut votes = filled(l.cells, 0u8)?;
    let mut flips = filled(l.cells, 0u8)?;
    for axis in 0..3 {
        let (u, v) = ((axis + 1) % 3, (axis + 2) % 3);
        let orient = |a: [f64; 3], b: [f64; 3], x, y| orient2d(a[u], a[v], b[u], b[v], x, y);
        for (t, &[a, mut b, mut c]) in triangles.iter().enumerate() {
            cancel::poll(token, t as i64, 63)?;
            match orient(a, b, c[u], c[v]) {
                Sign::Zero => continue, // parallel to the ray
                Sign::Negative => std::mem::swap(&mut b, &mut c),
                Sign::Positive => (),
            }
            let range = |d: usize| {
                let lo = a[d].min(b[d]).min(c[d]);
                let hi = a[d].max(b[d]).max(c[d]);
                l.axes[d].partition_point(|&x| x < lo)..l.axes[d].partition_point(|&x| x <= hi)
            };
            let vr = range(v);
            let mut ijk = [0; 3];
            for i in range(u) {
                cancel::poll(token, i as i64, 63)?;
                ijk[u] = i;
                for j in vr.clone() {
                    cancel::poll(token, j as i64, 4095)?;
                    ijk[v] = j;
                    let (x, y) = (l.axes[u][i], l.axes[v][j]);
                    // Half-open projected edges count once when crossing and zero or twice when grazing.
                    let covers = |p: [f64; 3], q: [f64; 3]| match orient(p, q, x, y) {
                        Sign::Positive => true,
                        Sign::Negative => false,
                        Sign::Zero => p[v] < q[v] || (p[v] == q[v] && p[u] > q[u]),
                    };
                    if covers(a, b) && covers(b, c) && covers(c, a) {
                        let before = l.axes[axis].partition_point(|&z| {
                            let mut p = [0.0; 3];
                            (p[axis], p[u], p[v]) = (z, x, y);
                            orient3d(a[0], a[1], a[2], b[0], b[1], b[2], c[0], c[1], c[2], p[0], p[1], p[2])
                                == Sign::Positive
                        });
                        if before != 0 {
                            ijk[axis] = before - 1;
                            flips[l.index(ijk)] ^= 1;
                        }
                    }
                }
            }
        }
        let mut p = [0; 3];
        for i in 0..l.n[u] {
            p[u] = i;
            for j in 0..l.n[v] {
                cancel::poll(token, (i * l.n[v] + j) as i64, 4095)?;
                p[v] = j;
                let mut inside = 0;
                for k in (0..l.n[axis]).rev() {
                    p[axis] = k;
                    let at = l.index(p);
                    inside ^= flips[at];
                    flips[at] = 0;
                    votes[at] += inside;
                }
            }
        }
    }
    Ok(votes)
}

fn squared(a: [f64; 3], b: [f64; 3]) -> f64 {
    (a[0] - b[0]).powi(2) + (a[1] - b[1]).powi(2) + (a[2] - b[2]).powi(2)
}

fn seed_surface(
    l: &Lattice,
    surface: &surface_index::T,
    triangles: &[[[f64; 3]; 3]],
    token: Option<&cancel::T>,
) -> Result<Vec<Option<[f64; 3]>>, error::T> {
    // Every surface-intersecting cell lies in this band; query exact closest points there.
    let radius2 = squared(l.step, [0.0; 3]);
    let diagonal2 = squared(
        l.axes.each_ref().map(|x| x[0]),
        l.axes.each_ref().map(|x| x[x.len() - 1]),
    );
    if !(radius2 > 0.0 && radius2.is_finite() && diagonal2.is_finite()) {
        return Err(invalid("Volume distances are not representable"));
    }
    const BATCH: usize = 4096;
    let mut seeds = filled(l.cells, None)?;
    let (mut primitives, mut ids) = ([0; BATCH], [0; BATCH]);
    let (mut a, mut b, mut c, mut distances) = ([0.0; BATCH], [0.0; BATCH], [0.0; BATCH], [0.0; BATCH]);
    for (batch, out) in seeds.chunks_mut(BATCH).enumerate() {
        cancel::check_opt(token)?;
        let first = batch * BATCH;
        let [x, y, z] =
            std::array::from_fn(|d| (first..first + out.len()).map(|i| l.axes[d][l.coords(i)[d]]).collect());
        let queries = packed::float3::of_owned(x, y, z)?;
        surface_index::closest_many_into(
            token,
            None,
            None,
            BATCH as i64,
            surface,
            &queries,
            radius2,
            &mut primitives,
            &mut ids,
            &mut a,
            &mut b,
            &mut c,
            &mut distances,
        )?;
        for (i, dst) in out.iter_mut().enumerate() {
            if ids[i] >= 0 {
                let [p, q, r] = triangles[ids[i] as usize];
                *dst = Some(std::array::from_fn(|d| a[i] * p[d] + b[i] * q[d] + c[i] * r[d]));
            }
        }
    }
    if seeds.iter().all(Option::is_none) {
        return Err(invalid("The volume grid has no surface seeds"));
    }
    Ok(seeds)
}

fn flood(
    l: &Lattice,
    mut seeds: Vec<Option<[f64; 3]>>,
    token: Option<&cancel::T>,
) -> Result<Vec<Option<[f64; 3]>>, error::T> {
    let mut next = filled(l.cells, None)?;
    let mut jump = l.n.into_iter().max().unwrap().next_power_of_two() / 2;
    const GRAIN: i64 = 2048;
    while jump != 0 {
        let windows = support::Windows::even(&mut next, GRAIN);
        support::run_indexed_ranges(GRAIN, l.cells as i64, &|range, first, last| {
            cancel::check_opt(token)?;
            for (i, dst) in (first as usize..last as usize).zip(windows.take(range)) {
                let [x, y, z] = l.coords(i);
                let p = l.position([x, y, z]);
                let offsets = |k: usize, n: usize| [k.checked_sub(jump), Some(k), (k + jump < n).then_some(k + jump)];
                let mut best = seeds[i];
                let mut distance = best.map_or(f64::INFINITY, |s| squared(p, s));
                for sz in offsets(z, l.n[2]).into_iter().flatten() {
                    for sy in offsets(y, l.n[1]).into_iter().flatten() {
                        for sx in offsets(x, l.n[0]).into_iter().flatten() {
                            if let Some(s) = seeds[l.index([sx, sy, sz])] {
                                let d = squared(p, s);
                                if d < distance {
                                    best = Some(s);
                                    distance = d;
                                }
                            }
                        }
                    }
                }
                *dst = best;
            }
            Ok(())
        })?;
        std::mem::swap(&mut seeds, &mut next);
        jump /= 2;
    }
    Ok(seeds)
}

/// Ray-parity majority density (0 or 1), or world-space signed distance (negative inside).
/// Uses the triangulated mesh bounds with one cell of padding per side on axes with at least 3 cells.
pub fn from_mesh(
    mesh: &geometry::T,
    resolution: [i64; 3],
    mode: Mode,
    token: Option<&cancel::T>,
) -> Result<(GridBox, Vec<f64>), error::T> {
    let surface = surface_index::create(token, None, None, None, None, mesh)?;
    let triangles = triangles(&surface, mesh, token)?;
    if triangles.is_empty() {
        return Err(invalid("Mesh-to-volume requires a polygon surface"));
    }
    let b = bounds(&triangles, resolution);
    let scratch = 2 * size_of::<Option<[f64; 3]>>();
    let l = Lattice::new(
        b,
        3 * size_of::<f64>() + 2 + if matches!(mode, Mode::Sdf) { scratch } else { 0 },
    )?;
    let votes = parity(&l, &triangles, token)?;
    let mut values = reserved(l.cells)?;
    match mode {
        Mode::Density => values.extend(votes.into_iter().map(|v| if v >= 2 { 1.0 } else { 0.0 })),
        Mode::Sdf => {
            let seeds = flood(&l, seed_surface(&l, &surface, &triangles, token)?, token)?;
            for (i, (seed, vote)) in seeds.into_iter().zip(votes).enumerate() {
                cancel::poll(token, i as i64, 4095)?;
                let seed = seed.ok_or_else(|| invalid("Jump flooding left an unseeded cell"))?;
                let d = squared(l.position(l.coords(i)), seed).sqrt();
                values.push(if vote >= 2 { -d } else { d });
            }
        }
    }
    Ok((b, values))
}

/// Sum a float/vec3 point attribute, or count points when the name is empty. The box is half-open;
/// finite points outside it are ignored. Contributors in each cell are summed in input order.
pub fn from_points(
    points: &geometry::T,
    b: GridBox,
    name: &str,
    token: Option<&cancel::T>,
) -> Result<(usize, Vec<f64>), error::T> {
    cancel::check_opt(token)?;
    let attr = if name.is_empty() {
        None
    } else {
        Some(
            geometry::find_attribute(attribute::Owner::Point, name, points)
                .ok_or_else(|| invalid("Missing point attribute to rasterize"))?,
        )
    };
    let planes = match &attr {
        None => Vec::new(),
        Some(a) => attribute::float_planes(attribute::view::storage(a)?)?
            .filter(|p| matches!(p.len(), 1 | 3))
            .ok_or_else(|| invalid("Point rasterization requires a float or vec3 attribute"))?,
    };
    let components = planes.len().max(1);
    let l = Lattice::new(b, (3 + components) * size_of::<f64>())?;
    let view = packed::float3::view::view(geometry::positions(points))?;
    let end = std::array::from_fn::<_, 3, _>(|a| b.origin[a] + b.size[a]);
    let mut order = reserved(view.x.len())?;
    for (i, ((&x, &y), &z)) in view.x.iter().zip(view.y.iter()).zip(view.z.iter()).enumerate() {
        cancel::poll(token, i as i64, 4095)?;
        let p = [x, y, z];
        if !p.iter().all(|x| x.is_finite()) || planes.iter().any(|plane| !plane[i].is_finite()) {
            return Err(invalid("Point positions and rasterized attributes must be finite"));
        }
        if (0..3).all(|a| p[a] >= b.origin[a] && p[a] < end[a]) {
            let ijk = std::array::from_fn(|a| (((p[a] - b.origin[a]) / l.step[a]) as usize).min(l.n[a] - 1));
            order.push((l.index(ijk), i));
        }
    }
    order.sort_unstable();
    cancel::check_opt(token)?;
    let mut values = filled(l.cells * components, 0.0)?;
    for (i, batch) in order.chunk_by(|a, b| a.0 == b.0).enumerate() {
        cancel::poll(token, i as i64, 255)?;
        let base = batch[0].0 * components;
        if planes.is_empty() {
            values[base] = batch.len() as f64;
        } else {
            for (j, &(_, point)) in batch.iter().enumerate() {
                cancel::poll(token, j as i64, 4095)?;
                for a in 0..components {
                    values[base + a] += planes[a][point];
                }
            }
        }
    }
    if values.iter().any(|v| !v.is_finite()) {
        return Err(invalid("Summed point attributes are not finite"));
    }
    Ok((components, values))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn volume_parity_counts_projected_diagonals_once_and_votes_across_a_hole() {
        let lattice = Lattice::new(
            GridBox {
                resolution: [7; 3],
                origin: [-0.2; 3],
                size: [1.4; 3],
            },
            8,
        )
        .unwrap();
        let vertex = |i: usize| [(i & 1) as f64, ((i >> 1) & 1) as f64, ((i >> 2) & 1) as f64];
        let mut triangles = Vec::new();
        for quad in [
            [0, 2, 6, 4],
            [0, 1, 5, 4],
            [2, 3, 7, 6],
            [0, 1, 3, 2],
            [4, 5, 7, 6],
            [1, 3, 7, 5],
        ] {
            let [a, b, c, d] = quad.map(vertex);
            triangles.extend([[a, b, c], [c, a, d]]); // different windings
        }
        let closed = parity(&lattice, &triangles, None).unwrap();
        let open = parity(&lattice, &triangles[..10], None).unwrap();
        for (i, (&a, &b)) in closed.iter().zip(&open).enumerate() {
            let inside = lattice.coords(i).iter().all(|n| (1..=5).contains(n));
            assert_eq!(a, if inside { 3 } else { 0 });
            assert_eq!(b >= 2, inside);
        }
    }
}
