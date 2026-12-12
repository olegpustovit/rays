//! Immutable cooked volumes (specification/volume.md): a box of nx * ny * nz cells and named grids of
//! packed f64 values, cell (i j k) at element i + nx * (j + ny * k), x fastest. Each grid keeps its own
//! data ID, so a volume that replaces one grid shares the rest and the session charges them once.
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{Arc, OnceLock};

use rays_diagnostic::Diagnostic;

/// One named grid: `components` values per cell (1 for float, 3 for vec3).
#[derive(Clone)]
pub struct Grid {
    pub components: usize,
    pub values: Arc<Vec<f64>>,
    data_id: i64,
}

/// A grid a device holds (a resident solver step): `handle` is the backend's small placeholder
/// array for it (a later device consumer finds its buffer through it), `read` copies it to the
/// host. Nothing is read until a CPU consumer asks for the volume's grids.
#[derive(Clone)]
pub struct DeviceGrid {
    pub components: usize,
    pub handle: Arc<Vec<f64>>,
    read: Arc<dyn Fn() -> Result<Arc<Vec<f64>>, Diagnostic> + Send + Sync>,
    data_id: i64,
}

struct Data {
    resolution: [i64; 3],
    origin: [f64; 3],
    size: [f64; 3],
    /// host grids: given at creation, or read once from `device` on first CPU use
    grids: OnceLock<Vec<(String, Grid)>>,
    device: Vec<(String, DeviceGrid)>,
    data_id: i64,
}

static MATERIALISATIONS: AtomicUsize = AtomicUsize::new(0);

/// Device volumes read to the host so far in this process (a raster-only frame reads none).
pub fn materialisations() -> usize {
    MATERIALISATIONS.load(Ordering::Relaxed)
}

#[derive(Clone)]
pub struct T(Arc<Data>);

fn code_error(code: &str, message: &str) -> Diagnostic {
    rays_diagnostic::error(code.to_owned(), message.to_owned(), None, None, None, Vec::new(), Vec::new())
}

fn error(message: &str) -> Diagnostic {
    code_error("E_VOLUME", message)
}

/// A grid of `components` (1 or 3) finite values per cell, taking ownership of `values`.
pub fn grid(components: usize, values: Vec<f64>) -> Result<Grid, Diagnostic> {
    grid_shared(components, Arc::new(values))
}

/// Share a grid with an already packed array, such as a solver’s next state.
pub fn grid_shared(components: usize, values: Arc<Vec<f64>>) -> Result<Grid, Diagnostic> {
    if components != 1 && components != 3 {
        return Err(error("A volume grid holds 1 or 3 components per cell."));
    }
    if !values.iter().all(|x| x.is_finite()) {
        return Err(error("Volume grid values must be finite."));
    }
    Ok(Grid { components, values, data_id: rdk_core::geometry::fresh_data_id() })
}

/// Checked cell count; representability is independent of available memory.
pub fn cell_count(resolution: [i64; 3]) -> Result<usize, Diagnostic> {
    if resolution.iter().any(|n| *n <= 0) {
        return Err(error("Volume resolution must be positive on every axis."));
    }
    resolution.iter().try_fold(1usize, |acc, n| usize::try_from(*n).ok().and_then(|n| acc.checked_mul(n)))
        .filter(|cells| cells.checked_mul(3).is_some_and(|c| c <= isize::MAX as usize / std::mem::size_of::<f64>()))
        .ok_or_else(|| code_error("E_ARRAY_MEMORY", "Volume resolution exceeds native storage bounds."))
}

fn valid_name(name: &str) -> bool {
    let mut bytes = name.bytes();
    matches!(bytes.next(), Some(b'a'..=b'z')) && bytes.all(|b| matches!(b, b'a'..=b'z' | b'0'..=b'9' | b'_'))
}

/// A volume over the box `origin` + `size`; grid names are Lisp names (`density`), unique, each grid one
/// value set per cell.
pub fn create(resolution: [i64; 3], origin: [f64; 3], size: [f64; 3], grids: Vec<(String, Grid)>) -> Result<T, Diagnostic> {
    let cells = cell_count(resolution)?;
    if !origin.iter().all(|x| x.is_finite()) || !size.iter().all(|x| x.is_finite() && *x > 0.0) {
        return Err(error("A volume's origin must be finite and its size finite and positive."));
    }
    for (i, (name, grid)) in grids.iter().enumerate() {
        if !valid_name(name) || grids[..i].iter().any(|(other, _)| other == name) {
            return Err(error(&format!("Invalid or duplicate volume grid name {name:?}.")));
        }
        if grid.values.len() != cells * grid.components {
            return Err(error(&format!("Volume grid {name} must hold {} values per cell.", grid.components)));
        }
    }
    Ok(T(Arc::new(Data { resolution, origin, size, grids: OnceLock::from(grids), device: Vec::new(), data_id: rdk_core::geometry::fresh_data_id() })))
}

/// A device grid of `components` (1 or 3) values per cell; `read` returns its host copy.
pub fn device_grid(
    components: usize,
    handle: Arc<Vec<f64>>,
    read: Arc<dyn Fn() -> Result<Arc<Vec<f64>>, Diagnostic> + Send + Sync>,
) -> Result<DeviceGrid, Diagnostic> {
    if components != 1 && components != 3 {
        return Err(error("A volume grid holds 1 or 3 components per cell."));
    }
    Ok(DeviceGrid { components, handle, read, data_id: rdk_core::geometry::fresh_data_id() })
}

/// A volume whose grids stay on the device until a CPU consumer reads them (`grids`, `find`,
/// `sample`). Shape, grid names and types, and accounting need no read.
/// ponytail: device values are not checked finite until they are read; check on the device if a
/// solver can emit non-finite cells into a raster-only frame.
pub fn create_device(resolution: [i64; 3], origin: [f64; 3], size: [f64; 3], grids: Vec<(String, DeviceGrid)>) -> Result<T, Diagnostic> {
    cell_count(resolution)?;
    if !origin.iter().all(|x| x.is_finite()) || !size.iter().all(|x| x.is_finite() && *x > 0.0) {
        return Err(error("A volume's origin must be finite and its size finite and positive."));
    }
    for (i, (name, _)) in grids.iter().enumerate() {
        if !valid_name(name) || grids[..i].iter().any(|(other, _)| other == name) {
            return Err(error(&format!("Invalid or duplicate volume grid name {name:?}.")));
        }
    }
    Ok(T(Arc::new(Data { resolution, origin, size, grids: OnceLock::new(), device: grids, data_id: rdk_core::geometry::fresh_data_id() })))
}

/// The device grids of a resident volume (empty for a host one).
pub fn device(v: &T) -> &[(String, DeviceGrid)] {
    &v.0.device
}

/// Whether the host grids exist (a host volume, or a device one read already).
pub fn on_host(v: &T) -> bool {
    v.0.grids.get().is_some()
}

/// Grid names and components, without reading a device volume.
pub fn grid_types(v: &T) -> Vec<(String, usize)> {
    match v.0.grids.get() {
        Some(grids) => grids.iter().map(|(n, g)| (n.clone(), g.components)).collect(),
        None => v.0.device.iter().map(|(n, g)| (n.clone(), g.components)).collect(),
    }
}

/// Read a device volume's grids to the host once; a host volume is already there.
pub fn materialise(v: &T) -> Result<&[(String, Grid)], Diagnostic> {
    if let Some(grids) = v.0.grids.get() {
        return Ok(grids);
    }
    let cells = cell_count(v.0.resolution)?;
    let mut grids = Vec::with_capacity(v.0.device.len());
    for (name, d) in &v.0.device {
        let values = (d.read)()?;
        if values.len() != cells * d.components {
            return Err(error(&format!("Device volume grid {name} read {} values, not {}.", values.len(), cells * d.components)));
        }
        grids.push((name.clone(), Grid { components: d.components, values, data_id: d.data_id }));
    }
    MATERIALISATIONS.fetch_add(1, Ordering::Relaxed);
    Ok(v.0.grids.get_or_init(|| grids))
}

pub fn resolution(v: &T) -> [i64; 3] {
    v.0.resolution
}
pub fn origin(v: &T) -> [f64; 3] {
    v.0.origin
}
pub fn size(v: &T) -> [f64; 3] {
    v.0.size
}
pub fn data_id(v: &T) -> i64 {
    v.0.data_id
}
/// The host grids; a device volume is read once here (a failed read gives no grids).
pub fn grids(v: &T) -> &[(String, Grid)] {
    materialise(v).unwrap_or(&[])
}
pub fn find<'a>(v: &'a T, name: &str) -> Option<&'a Grid> {
    grids(v).iter().find(|(n, _)| n == name).map(|(_, g)| g)
}
pub fn cells(v: &T) -> i64 {
    v.0.resolution.iter().product()
}

/// Physical identity of a shared volume.
pub fn ptr_eq(a: &T, b: &T) -> bool {
    Arc::ptr_eq(&a.0, &b.0)
}

/// One host accounting component per materialised grid. The GPU allocator
/// already charges resident grids to the device ledger.
/// Strong references to the volume: one for each clone a reader or a cache holds. One means it is idle.
pub fn holders(v: &T) -> usize {
    Arc::strong_count(&v.0)
}

pub fn payload_components(v: &T) -> Vec<(i64, i64)> {
    match v.0.grids.get() {
        Some(grids) => grids.iter().map(|(_, g)| (g.data_id, g.values.len() as i64 * 8)).collect(),
        None => Vec::new(),
    }
}

pub fn payload_bytes(v: &T) -> i64 {
    payload_components(v).iter().map(|(_, bytes)| bytes).sum()
}

/// The CPU reference of `volume_sample` (crates/flow_sop/nodes/volume.rays): trilinear between cell
/// centres, clamped to the border cells, NaN at a position that is not finite. `None` for a missing or
/// vec3 grid. Same operations in the same order, so the bytes match the Lisp CPU path.
pub fn sample(v: &T, name: &str, p: [f64; 3]) -> Option<f64> {
    let g = find(v, name).filter(|g| g.components == 1)?;
    if !p.iter().all(|x| x.abs() < f64::INFINITY) {
        return Some(f64::NAN);
    }
    let [nx, ny, nz] = v.0.resolution;
    let axis = |a: usize, n: i64| (((p[a] - v.0.origin[a]) * n as f64) / v.0.size[a] - 0.5).max(0.0).min((n - 1) as f64);
    let (ux, uy, uz) = (axis(0, nx), axis(1, ny), axis(2, nz));
    let (i, j, k) = (ux.floor() as i64, uy.floor() as i64, uz.floor() as i64);
    let (i1, j1, k1) = ((i + 1).min(nx - 1), (j + 1).min(ny - 1), (k + 1).min(nz - 1));
    let (tx, ty, tz) = (ux - i as f64, uy - j as f64, uz - k as f64);
    let at = |i: i64, j: i64, k: i64| g.values[(i + nx * (j + ny * k)) as usize];
    let lerp = |a: f64, b: f64, w: f64| a + w * (b - a);
    let y0 = lerp(lerp(at(i, j, k), at(i1, j, k), tx), lerp(at(i, j1, k), at(i1, j1, k), tx), ty);
    let y1 = lerp(lerp(at(i, j, k1), at(i1, j, k1), tx), lerp(at(i, j1, k1), at(i1, j1, k1), tx), ty);
    Some(lerp(y0, y1, tz))
}

/// The world position of element `index`'s cell centre, as `grid_position` computes it.
pub fn position(v: &T, index: i64) -> [f64; 3] {
    let [nx, ny, _] = v.0.resolution;
    let ijk = [index % nx, (index / nx) % ny, index / (nx * ny)];
    std::array::from_fn(|a| v.0.origin[a] + (ijk[a] as f64 + 0.5) * (v.0.size[a] / v.0.resolution[a] as f64))
}

fn bake(resolution: [i64; 3], origin: [f64; 3], size: [f64; 3], fields: &[(&str, usize, &dyn Fn([f64; 3]) -> [f64; 3])]) -> Result<T, Diagnostic> {
    let shape = create(resolution, origin, size, Vec::new())?;
    let grids = fields.iter().map(|(name, components, f)| {
        let values = (0..cells(&shape)).flat_map(|i| f(position(&shape, i)).into_iter().take(*components)).collect();
        grid(*components, values).map(|g| ((*name).to_owned(), g))
    }).collect::<Result<Vec<_>, _>>()?;
    create(resolution, origin, size, grids)
}

/// fixtures/volume/volumes.rays' `volume_fixture_ramp`, value for value.
pub fn ramp(resolution: [i64; 3]) -> Result<T, Diagnostic> {
    bake(resolution, [-1.0, -0.5, 0.25], [2.0, 1.5, 3.0], &[
        ("density", 1, &|p| [ramp_field(p), 0.0, 0.0]),
        ("velocity", 3, &|_| [1.0, 0.5, -0.25]),
    ])
}

pub fn ramp_field(p: [f64; 3]) -> f64 {
    (2.0 * p[0] + -1.0 * p[1]) + 0.5 * p[2]
}

pub fn sphere_sdf(p: [f64; 3]) -> f64 {
    ((p[0] * p[0] + p[1] * p[1]) + p[2] * p[2]).sqrt() - 0.6
}

/// fixtures/volume/volumes.rays' `volume_fixture_sphere`, value for value.
pub fn sphere(resolution: [i64; 3]) -> Result<T, Diagnostic> {
    bake(resolution, [-1.0; 3], [2.0; 3], &[
        ("sdf", 1, &|p| [sphere_sdf(p), 0.0, 0.0]),
        ("density", 1, &|p| [(0.5 - sphere_sdf(p) / 0.1).max(0.0).min(1.0), 0.0, 0.0]),
    ])
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::payload;

    #[test]
    fn volumes_validate_account_per_grid_and_refuse_other_payloads() {
        let v = ramp([5, 4, 6]).unwrap();
        assert_eq!(cells(&v), 120);
        assert_eq!(payload_bytes(&v), 120 * 8 + 120 * 3 * 8);
        // a volume that keeps a grid shares its data ID, so accounting charges it once
        let kept = create(resolution(&v), origin(&v), size(&v), vec![("density".into(), find(&v, "density").unwrap().clone())]).unwrap();
        assert_eq!(payload_components(&kept)[0], payload_components(&v)[0]);
        let p = payload::T::Volume(v.clone());
        assert_eq!(payload::element_count(&p), 120);
        assert_eq!(payload::payload_components(&p).len(), 2);
        assert!(payload::ptr_eq(&p, &payload::T::Volume(v.clone())) && !payload::ptr_eq(&p, &payload::T::Volume(kept)));
        assert_eq!(payload::geometry(&p).err().unwrap().code, "E_PAYLOAD");
        assert_eq!(payload::image(&p).err().unwrap().code, "E_PAYLOAD");
        assert!(payload::volume(&p).is_ok());
        let image = payload::T::Image(crate::image::create(1, 1, &[0.0, 0.0, 0.0, 1.0]).unwrap());
        assert_eq!(payload::volume(&image).err().unwrap().code, "E_PAYLOAD");

        let one = || grid(1, vec![0.0; 8]).unwrap();
        for bad in [
            create([2, 2, 0], [0.0; 3], [1.0; 3], vec![]),
            create([2, 2, 2], [0.0; 3], [1.0, 0.0, 1.0], vec![]),
            create([2, 2, 2], [f64::NAN, 0.0, 0.0], [1.0; 3], vec![]),
            create([2, 2, 2], [0.0; 3], [1.0; 3], vec![("Density".into(), one())]),
            create([2, 2, 2], [0.0; 3], [1.0; 3], vec![("d".into(), one()), ("d".into(), one())]),
            create([2, 2, 3], [0.0; 3], [1.0; 3], vec![("d".into(), one())]),
            grid(2, vec![0.0; 8]).map(|_| v.clone()),
            grid(1, vec![f64::INFINITY]).map(|_| v.clone()),
        ] {
            assert_eq!(bad.err().unwrap().code, "E_VOLUME");
        }
        assert_eq!(create([1 << 62, 4, 1], [0.0; 3], [1.0; 3], vec![]).err().unwrap().code, "E_ARRAY_MEMORY");
    }

    #[test]
    fn sampling_reproduces_a_linear_field_and_clamps_at_the_border() {
        let v = ramp([5, 4, 6]).unwrap();
        for k in 0..500 {
            let f = k as f64;
            let p = [-0.8 + 1.6 * (f * 0.618).fract(), -0.3125 + 1.125 * (f * 0.755).fract(), 0.5 + 2.5 * (f * 0.570).fract()];
            assert!((sample(&v, "density", p).unwrap() - ramp_field(p)).abs() <= 1e-12);
        }
        let density = &find(&v, "density").unwrap().values;
        assert_eq!(sample(&v, "density", [-9.0; 3]), Some(density[0]));
        assert_eq!(sample(&v, "density", [9.0; 3]), Some(density[119]));
        assert!(sample(&v, "density", [f64::NAN, 0.0, 0.0]).unwrap().is_nan());
        assert_eq!(sample(&v, "velocity", [0.0; 3]), None);
        assert_eq!(sample(&sphere([16; 3]).unwrap(), "density", [0.0; 3]), Some(1.0));
    }
}

#[cfg(test)]
mod device_tests {
    use super::*;

    /// A device volume answers shape, grid types and accounting without a read, reads its grids
    /// once on first CPU use, and then behaves as the host volume it read.
    #[test]
    fn device_volume_reads_once_and_only_when_asked() {
        let reads = Arc::new(AtomicUsize::new(0));
        let counter = reads.clone();
        let read: Arc<dyn Fn() -> Result<Arc<Vec<f64>>, Diagnostic> + Send + Sync> = Arc::new(move || {
            counter.fetch_add(1, Ordering::Relaxed);
            Ok(Arc::new((0..8).map(|i| i as f64).collect()))
        });
        let density = device_grid(1, Arc::new(vec![0.0]), read).unwrap();
        let v = create_device([2, 2, 2], [0.0; 3], [1.0; 3], vec![("density".to_owned(), density)]).unwrap();
        let before = materialisations();
        assert_eq!(payload_bytes(&v), 0, "resident grids do not consume host payload budget");
        assert_eq!(grid_types(&v), vec![("density".to_owned(), 1)]);
        assert!(!on_host(&v) && device(&v).len() == 1);
        assert_eq!(reads.load(Ordering::Relaxed), 0);
        assert_eq!(sample(&v, "density", [0.75, 0.25, 0.25]), Some(1.0));
        assert_eq!(find(&v, "density").unwrap().values[7], 7.0);
        assert_eq!(reads.load(Ordering::Relaxed), 1);
        assert!(on_host(&v) && materialisations() > before);
        assert_eq!(payload_bytes(&v), 64, "materialised host grids account as f64");
        assert!(create_device([2, 2, 2], [0.0; 3], [0.0, 1.0, 1.0], vec![]).is_err());
    }
}
