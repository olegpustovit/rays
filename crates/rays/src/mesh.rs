//! Immutable indexed geometry shares Arc planes/indices for constant-time identity and returns validation failures as Result messages.
use crate::num::{fmax, fmin};
use rays_math::color;
use rays_math::vec2;
use rays_math::vec3;
use std::cell::RefCell;
use std::rc::Rc;
use std::sync::{Arc, Mutex};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Mode {
    Points,
    Lines,
    LineStrip,
    LineLoop,
    Triangles,
    TriangleStrip,
    TriangleFan,
}

/// Packed coordinate planes.
#[derive(Clone, Debug, Default)]
pub struct Vec3Buffer {
    pub x: Arc<Vec<f64>>,
    pub y: Arc<Vec<f64>>,
    pub z: Arc<Vec<f64>>,
}

pub type Vec3View = Vec3Buffer;

impl Vec3Buffer {
    pub fn length(&self) -> i64 {
        self.x.len() as i64
    }

    pub fn get(&self, index: usize) -> vec3::T {
        vec3::create(self.x[index], self.y[index], self.z[index])
    }

    pub(crate) fn of_array(values: &[vec3::T]) -> Vec3Buffer {
        Vec3Buffer {
            x: Arc::new(values.iter().map(|v| v.x).collect()),
            y: Arc::new(values.iter().map(|v| v.y).collect()),
            z: Arc::new(values.iter().map(|v| v.z).collect()),
        }
    }

    pub fn of_planes(x: Vec<f64>, y: Vec<f64>, z: Vec<f64>) -> Vec3Buffer {
        Vec3Buffer { x: Arc::new(x), y: Arc::new(y), z: Arc::new(z) }
    }

    #[cfg(test)]
    pub(crate) fn to_array(&self) -> Vec<vec3::T> {
        (0..self.x.len()).map(|i| self.get(i)).collect()
    }

    fn same(&self, other: &Vec3Buffer) -> bool {
        Arc::ptr_eq(&self.x, &other.x) && Arc::ptr_eq(&self.y, &other.y) && Arc::ptr_eq(&self.z, &other.z)
    }
}

/// Positions (and normals) a device holds.
pub struct Device {
    pub key: String,
    pub count: i64,
    pub device_normals: bool,
    pub device_index_count: Option<i64>,
    pub device_color_width: i64,
    /// Its normals made from its positions for display (it has none of its own): a tracer, which
    /// cusps a mesh without normals, reads the host copy.
    pub derived: bool,
    /// Held by the mesh: its producer watches it to release its buffers.
    pub keep: Rc<dyn Fn()>,
    host: Option<Rc<dyn Fn() -> Result<Mesh, String>>>,
    host_made: RefCell<Option<Mesh>>,
    device_bounds: Option<Rc<dyn Fn() -> Option<(vec3::T, vec3::T)>>>,
}

/// Radius in world units, constant across the draw or one float32 per resident point.
#[derive(Clone)]
pub enum SphereSizes {
    Uniform(f64),
    PerPoint(ogpu_core::backend::Buffer),
}

impl PartialEq for SphereSizes {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Uniform(a), Self::Uniform(b)) => a == b,
            (Self::PerPoint(a), Self::PerPoint(b)) =>
                ogpu_core::backend::buffer_id(a) == ogpu_core::backend::buffer_id(b),
            _ => false,
        }
    }
}

#[derive(Clone)]
pub struct Mesh {
    mode: Mode,
    vertices: Vec3Buffer,
    indices: Arc<Vec<u32>>,
    normals: Option<Vec3Buffer>,
    colors: Option<Arc<Vec<color::T>>>,
    tex_coords: Option<Arc<Vec<vec2::T>>>,
    strand_widths: Option<Arc<Vec<f64>>>,
    sphere_sizes: Option<SphereSizes>,
    device: Option<Rc<Device>>,
}

fn same_colors(a: &Option<Arc<Vec<color::T>>>, b: &Option<Arc<Vec<color::T>>>) -> bool {
    match (a, b) {
        (None, None) => true,
        (Some(x), Some(y)) => Arc::ptr_eq(x, y),
        _ => false,
    }
}

fn same_uvs(a: &Option<Arc<Vec<vec2::T>>>, b: &Option<Arc<Vec<vec2::T>>>) -> bool {
    match (a, b) {
        (None, None) => true,
        (Some(x), Some(y)) => Arc::ptr_eq(x, y),
        _ => false,
    }
}

/// The same mesh by identity: its packed arrays physically, a device mesh by its key. O(1): a
/// structural compare walks every index of a mesh a live cook replaced.
pub fn same(a: &Mesh, b: &Mesh) -> bool {
    a.mode == b.mode
        && a.vertices.same(&b.vertices)
        && Arc::ptr_eq(&a.indices, &b.indices)
        && match (&a.normals, &b.normals) {
            (None, None) => true,
            (Some(x), Some(y)) => x.same(y),
            _ => false,
        }
        && same_colors(&a.colors, &b.colors)
        && same_uvs(&a.tex_coords, &b.tex_coords)
        && a.sphere_sizes == b.sphere_sizes
        && match (&a.strand_widths, &b.strand_widths) {
            (None, None) => true,
            (Some(x), Some(y)) => Arc::ptr_eq(x, y),
            _ => false,
        }
        && match (&a.device, &b.device) {
            (None, None) => true,
            (Some(x), Some(y)) => {
                x.key == y.key
                    && x.count == y.count
                    && x.device_normals == y.device_normals
                    && x.device_index_count == y.device_index_count
                    && x.device_color_width == y.device_color_width
                    && x.derived == y.derived
            }
            _ => false,
        }
}

/// A device mesh's host copy where a reader needs vertices; any other mesh itself.
fn readable(mesh: &Mesh) -> Result<Mesh, String> {
    if let Some(d) = &mesh.device
        && let Some(host) = &d.host {
            if let Some(made) = d.host_made.borrow().as_ref() {
                return Ok(made.clone());
            }
            let made = host()?;
            *d.host_made.borrow_mut() = Some(made.clone());
            return Ok(made);
        }
    Ok(mesh.clone())
}

fn count_error(name: &str, vertex_count: i64, len: usize) -> String {
    format!("Mesh.create: {name} count ({len}) must match vertex count ({vertex_count})")
}

fn colors_attribute(vertex_count: i64, values: Option<Vec<color::T>>) -> Result<Option<Arc<Vec<color::T>>>, String> {
    match values {
        None => Ok(None),
        Some(values) if values.len() as i64 == vertex_count => Ok(Some(Arc::new(values))),
        Some(values) => Err(count_error("color", vertex_count, values.len())),
    }
}

fn uv_attribute(vertex_count: i64, values: Option<Vec<vec2::T>>) -> Result<Option<Arc<Vec<vec2::T>>>, String> {
    match values {
        None => Ok(None),
        Some(values) if values.len() as i64 == vertex_count => Ok(Some(Arc::new(values))),
        Some(values) => Err(count_error("texture coordinate", vertex_count, values.len())),
    }
}

fn first_bad_index(indices: &[u32], vertex_count: i64) -> Option<i64> {
    indices.iter().copied().find(|&index| i64::from(index) >= vertex_count).map(i64::from)
}

/// Lisp index arrays are i64: reject negative or above-u32 values before they become u32 mesh indices.
fn narrow_indices(indices: Vec<i64>) -> Result<Vec<u32>, String> {
    indices
        .into_iter()
        .map(|index| u32::try_from(index).map_err(|_| format!("Mesh.create: index {index} is outside the vertex array")))
        .collect()
}

pub(crate) fn create_owned_full(
    mode_: Option<Mode>,
    indices: Option<Vec<i64>>,
    normals: Option<Vec<vec3::T>>,
    colors: Option<Vec<color::T>>,
    tex_coords: Option<Vec<vec2::T>>,
    vertices: &[vec3::T],
) -> Result<Mesh, String> {
    let vertex_count = vertices.len() as i64;
    let indices = match indices {
        Some(indices) => narrow_indices(indices)?,
        None => (0..u32::try_from(vertex_count).map_err(|_| "Mesh.create: too many vertices".to_owned())?).collect(),
    };
    if let Some(index) = first_bad_index(&indices, vertex_count) {
        return Err(format!("Mesh.create: index {index} is outside the vertex array"));
    }
    let normals = match normals {
        None => Ok(None),
        Some(values) if values.len() as i64 == vertex_count => Ok(Some(values)),
        Some(values) => Err(format!("Mesh.create: normal count ({}) must match vertex count ({vertex_count})", values.len())),
    };
    let colors = colors_attribute(vertex_count, colors);
    let tex_coords = uv_attribute(vertex_count, tex_coords);
    // Validate normals, then colors, then texture coordinates; the first failure wins.
    let normals = normals?;
    let colors = colors?;
    let tex_coords = tex_coords?;
    Ok(Mesh {
        mode: mode_.unwrap_or(Mode::Triangles),
        vertices: Vec3Buffer::of_array(vertices),
        indices: Arc::new(indices),
        normals: normals.map(|n| Vec3Buffer::of_array(&n)),
        colors,
        tex_coords,
        strand_widths: None,
        sphere_sizes: None,
        device: None,
    })
}

pub(crate) fn create_packed_owned(
    mode_: Option<Mode>,
    indices: Option<Vec<i64>>,
    normals: Option<Vec3Buffer>,
    colors: Option<Vec<color::T>>,
    tex_coords: Option<Vec<vec2::T>>,
    vertices: Vec3Buffer,
) -> Result<Mesh, String> {
    let colors = colors.map(Arc::new);
    let tex_coords = tex_coords.map(Arc::new);
    let indices = indices.map(narrow_indices).transpose()?;
    create_packed_arcs(mode_, indices.map(Arc::new), normals, colors, tex_coords, vertices)
}

/// Zero-copy construction from already-published immutable packed storage: the arrays are
/// retained and may be shared with another immutable value.
pub(crate) fn create_packed_arcs(
    mode_: Option<Mode>,
    indices: Option<Arc<Vec<u32>>>,
    normals: Option<Vec3Buffer>,
    colors: Option<Arc<Vec<color::T>>>,
    tex_coords: Option<Arc<Vec<vec2::T>>>,
    vertices: Vec3Buffer,
) -> Result<Mesh, String> {
    let vertex_count = vertices.length();
    let indices: Arc<Vec<u32>> = match indices {
        Some(indices) => indices,
        None => Arc::new((0..u32::try_from(vertex_count).map_err(|_| "Mesh.create: too many vertices".to_owned())?).collect()),
    };
    if let Some(index) = first_bad_index(&indices, vertex_count) {
        return Err(format!("Mesh.create: index {index} is outside the vertex array"));
    }
    let normals = match normals {
        None => Ok(None),
        Some(values) if values.length() == vertex_count => Ok(Some(values)),
        Some(values) => Err(format!("Mesh.create: normal count ({}) must match vertex count ({vertex_count})", values.length())),
    };
    let colors_checked = match &colors {
        Some(c) if c.len() as i64 != vertex_count => Err(count_error("color", vertex_count, c.len())),
        _ => Ok(()),
    };
    let uv_checked = match &tex_coords {
        Some(c) if c.len() as i64 != vertex_count => Err(count_error("texture coordinate", vertex_count, c.len())),
        _ => Ok(()),
    };
    let normals = normals?;
    colors_checked?;
    uv_checked?;
    Ok(Mesh {
        mode: mode_.unwrap_or(Mode::Triangles),
        vertices,
        indices,
        normals,
        colors,
        tex_coords,
        strand_widths: None,
        sphere_sizes: None,
        device: None,
    })
}

pub fn mode(mesh: &Mesh) -> Mode {
    mesh.mode
}


pub fn vertex_count(mesh: &Mesh) -> i64 {
    match &mesh.device {
        Some(d) => d.count,
        None => mesh.vertices.length(),
    }
}

pub fn index_count(mesh: &Mesh) -> i64 {
    match &mesh.device {
        Some(d) if d.device_index_count.is_some() => d.device_index_count.unwrap_or(0),
        _ => mesh.indices.len() as i64,
    }
}

pub fn centroid(mesh: &Mesh) -> Result<Option<vec3::T>, String> {
    let mesh = readable(mesh)?;
    let count = mesh.vertices.length();
    if count == 0 {
        return Ok(None);
    }
    let (mut x, mut y, mut z) = (0., 0., 0.);
    for index in 0..count as usize {
        x += mesh.vertices.x[index];
        y += mesh.vertices.y[index];
        z += mesh.vertices.z[index];
    }
    let inverse = 1. / count as f64;
    Ok(Some(vec3::create(x * inverse, y * inverse, z * inverse)))
}

/// The vertices' box: a device mesh's `bounds` where it has them (its host copy is not made),
/// otherwise a scan of the vertices.
pub(crate) fn bounds(mesh: &Mesh) -> Result<Option<(vec3::T, vec3::T)>, String> {
    if let Some(d) = &mesh.device
        && let Some(bounds) = &d.device_bounds {
            return Ok(bounds());
        }
    let readable = readable(mesh)?;
    let v = &readable.vertices;
    if v.x.is_empty() {
        return Ok(None);
    }
    let mut lo = [f64::INFINITY; 3];
    let mut hi = [f64::NEG_INFINITY; 3];
    for i in 0..v.x.len() {
        lo[0] = fmin(lo[0], v.x[i]);
        lo[1] = fmin(lo[1], v.y[i]);
        lo[2] = fmin(lo[2], v.z[i]);
        hi[0] = fmax(hi[0], v.x[i]);
        hi[1] = fmax(hi[1], v.y[i]);
        hi[2] = fmax(hi[2], v.z[i]);
    }
    Ok(Some((vec3::create(lo[0], lo[1], lo[2]), vec3::create(hi[0], hi[1], hi[2]))))
}


pub fn recalculate_normals(mesh: &Mesh) -> Mesh {
    if mesh.device.is_some() { mesh.clone() } else { recalculate_host_normals(mesh) }
}

fn recalculate_host_normals(mesh: &Mesh) -> Mesh {
    let vertex_count = mesh.vertices.length() as usize;
    let (mut nx, mut ny, mut nz) = (vec![0.; vertex_count], vec![0.; vertex_count], vec![0.; vertex_count]);
    let v = &mesh.vertices;
    let mut add_triangle = |a: usize, b: usize, c: usize| {
        let abx = v.x[b] - v.x[a];
        let aby = v.y[b] - v.y[a];
        let abz = v.z[b] - v.z[a];
        let acx = v.x[c] - v.x[a];
        let acy = v.y[c] - v.y[a];
        let acz = v.z[c] - v.z[a];
        let x = (aby * acz) - (abz * acy);
        let y = (abz * acx) - (abx * acz);
        let z = (abx * acy) - (aby * acx);
        for i in [a, b, c] {
            nx[i] += x;
            ny[i] += y;
            nz[i] += z;
        }
    };
    let values = &mesh.indices;
    let count = values.len() as i64;
    let at = |i: i64| values[i as usize] as usize;
    match mesh.mode {
        Mode::Triangles => {
            for face in 0..count / 3 {
                let offset = face * 3;
                add_triangle(at(offset), at(offset + 1), at(offset + 2));
            }
        }
        Mode::TriangleStrip => {
            for face in 0..(count - 2).max(0) {
                if face & 1 == 0 {
                    add_triangle(at(face), at(face + 1), at(face + 2));
                } else {
                    add_triangle(at(face + 1), at(face), at(face + 2));
                }
            }
        }
        Mode::TriangleFan => {
            for face in 0..(count - 2).max(0) {
                add_triangle(at(0), at(face + 1), at(face + 2));
            }
        }
        Mode::Points | Mode::Lines | Mode::LineStrip | Mode::LineLoop => {}
    }
    // ponytail: normal generation is serial; use shared disjoint ranges if normalization becomes measurable.
    let (mut ox, mut oy, mut oz) = (Vec::with_capacity(vertex_count), Vec::with_capacity(vertex_count), Vec::with_capacity(vertex_count));
    for index in 0..vertex_count {
        let (x, y, z) = (nx[index], ny[index], nz[index]);
        let length = ((x * x) + (y * y) + (z * z)).sqrt();
        let n = if length <= 1e-18 { vec3::zero() } else { vec3::create(x / length, y / length, z / length) };
        ox.push(n.x);
        oy.push(n.y);
        oz.push(n.z);
    }
    Mesh { normals: Some(Vec3Buffer::of_planes(ox, oy, oz)), ..mesh.clone() }
}

fn positive(name: &str, value: f64) -> Result<(), String> {
    if !value.is_finite() || value <= 0. {
        return Err(format!("Mesh.{name}: dimensions must be finite and positive"));
    }
    Ok(())
}

pub fn plane(width: f64, height: f64) -> Result<Mesh, String> {
    positive("plane", width)?;
    positive("plane", height)?;
    let x = width * 0.5;
    let y = height * 0.5;
    let vertices = [
        vec3::create(-x, -y, 0.),
        vec3::create(x, -y, 0.),
        vec3::create(-x, y, 0.),
        vec3::create(x, y, 0.),
    ];
    let normals = vec![vec3::unit_z(); 4];
    let tex_coords = vec![vec2::create(0., 1.), vec2::create(1., 1.), vec2::create(0., 0.), vec2::create(1., 0.)];
    create_owned_full(None, Some(vec![0, 1, 3, 0, 3, 2]), Some(normals), None, Some(tex_coords), &vertices)
}

static DEVICE_IDENTITY: Mutex<Option<Arc<Vec<u32>>>> = Mutex::new(None);
static DEVICE_CHECKED: Mutex<Option<(Arc<Vec<u32>>, i64)>> = Mutex::new(None);

pub mod view {
    use super::*;

    thread_local! {
        static CYLINDERS: RefCell<Vec<(usize, Mesh)>> = const { RefCell::new(Vec::new()) };
    }

    pub fn strand_cylinder(sides: usize) -> Mesh {
        let sides = sides.clamp(3, 32);
        CYLINDERS.with(|cache| {
            let mut cache = cache.borrow_mut();
            if let Some((_, mesh)) = cache.iter().find(|(n, _)| *n == sides) {
                return mesh.clone();
            }
            let mut positions = Vec::new();
            let mut normals = Vec::new();
            for (height, cap) in [(-0.5, false), (0.5, false), (-0.5, true), (0.5, true)] {
                for i in 0..sides {
                    let a = std::f64::consts::TAU * i as f64 / sides as f64;
                    let (z, x) = a.sin_cos();
                    positions.push(vec3::create(x, height, z));
                    normals.push(if cap { vec3::create(0., 2. * height, 0.) } else { vec3::create(x, 0., z) });
                }
            }
            let n = sides as i64;
            let mut indices = Vec::with_capacity(sides * 12);
            for i in 0..n {
                let j = (i + 1) % n;
                indices.extend([i, i + n, j, j, i + n, j + n]);
            }
            for i in 1..n - 1 {
                indices.extend([2 * n, 2 * n + i, 2 * n + i + 1, 3 * n, 3 * n + i + 1, 3 * n + i]);
            }
            let cylinder = create_owned_full(None, Some(indices), Some(normals), None, None, &positions).expect("unit cylinder");
            cache.push((sides, cylinder.clone()));
            cylinder
        })
    }

    pub struct View {
        pub mode: Mode,
        pub vertices: Vec<vec3::T>,
        pub normals: Option<Vec<vec3::T>>,
        pub colors: Option<Arc<Vec<color::T>>>,
        pub tex_coords: Option<Arc<Vec<vec2::T>>>,
    }

    #[cfg(test)]
    pub(crate) fn view(mesh: &Mesh) -> Result<View, String> {
        let mesh = readable(mesh)?;
        Ok(View {
            mode: mesh.mode,
            vertices: mesh.vertices.to_array(),
            normals: mesh.normals.as_ref().map(|n| n.to_array()),
            colors: mesh.colors.clone(),
            tex_coords: mesh.tex_coords,
        })
    }

    #[derive(Clone)]
    pub struct PackedView {
        pub mode: Mode,
        pub vertices: Vec3View,
        pub indices: Arc<Vec<u32>>,
        pub normals: Option<Vec3View>,
        pub colors: Option<Arc<Vec<color::T>>>,
        pub tex_coords: Option<Arc<Vec<vec2::T>>>,
    }

    /// The mesh's own arrays: a device mesh's indices, colours and texture coordinates with no
    /// vertices, its host copy never made.
    pub fn unread(mesh: &Mesh) -> PackedView {
        PackedView {
            mode: mesh.mode,
            vertices: mesh.vertices.clone(),
            indices: mesh.indices.clone(),
            normals: mesh.normals.clone(),
            colors: mesh.colors.clone(),
            tex_coords: mesh.tex_coords.clone(),
        }
    }

    pub fn packed_view(mesh: &Mesh) -> Result<PackedView, String> {
        Ok(unread(&readable(mesh)?))
    }

    pub fn sphere_sizes(mesh: &Mesh) -> Option<&SphereSizes> {
        mesh.sphere_sizes.as_ref()
    }

    pub fn sphere_radius(mesh: &Mesh) -> Option<f64> {
        match sphere_sizes(mesh) {
            Some(SphereSizes::Uniform(radius)) => Some(*radius),
            _ => None,
        }
    }

    pub fn with_sphere_radius(mesh: Mesh, radius: f64) -> Result<Mesh, String> {
        with_sphere_sizes(mesh, SphereSizes::Uniform(radius))
            .map_err(|_| "Sphere radius requires point geometry and a positive finite float32 radius".to_owned())
    }

    pub fn with_sphere_sizes(mut mesh: Mesh, sizes: SphereSizes) -> Result<Mesh, String> {
        let valid = match &sizes {
            SphereSizes::Uniform(radius) => (*radius as f32).is_finite() && (*radius as f32) > 0.0,
            SphereSizes::PerPoint(buffer) => mesh.device.as_ref().is_some_and(|device|
                device.count.checked_mul(4).is_some_and(|bytes| ogpu_core::backend::buffer_size(buffer) >= bytes)),
        };
        if mesh.mode != Mode::Points || !valid {
            return Err("Sphere sizes require point geometry and a positive radius or resident float32 radii".to_owned());
        }
        mesh.sphere_sizes = Some(sizes);
        Ok(mesh)
    }

    /// World-space diameter per line index pair. A zero width omits that pair from tracing.
    pub fn strand_widths(mesh: &Mesh) -> Option<&[f64]> {
        mesh.strand_widths.as_deref().map(Vec::as_slice)
    }

    pub fn with_strand_widths(mut mesh: Mesh, widths: Vec<f64>) -> Result<Mesh, String> {
        if mesh.mode != Mode::Lines || widths.len() != mesh.indices.len() / 2 || !mesh.indices.len().is_multiple_of(2) {
            return Err("Strand widths require one value per line segment".to_owned());
        }
        if widths.iter().any(|&width| width != 0.0 && !(width > 0.0 && width <= f32::MAX as f64 && (width * 0.5) as f32 > 0.0)) {
            return Err("Strand width must be zero or a positive finite diameter representable in float32".to_owned());
        }
        mesh.strand_widths = Some(Arc::new(widths));
        Ok(mesh)
    }

    /// Ownership-transfer construction for sibling-library generators.
    pub fn create_owned(mode_: Option<Mode>, indices: Option<Vec<i64>>, vertices: &[vec3::T]) -> Result<Mesh, String> {
        create_owned_full(mode_, indices, None, None, None, vertices)
    }

    pub fn create_packed_owned(
        mode_: Option<Mode>,
        indices: Option<Vec<i64>>,
        normals: Option<Vec3View>,
        colors: Option<Vec<color::T>>,
        tex_coords: Option<Vec<vec2::T>>,
        vertices: Vec3View,
    ) -> Result<Mesh, String> {
        super::create_packed_owned(mode_, indices, normals, colors, tex_coords, vertices)
    }

    /// Zero-copy construction from already-published immutable packed storage. The returned mesh
    /// retains the supplied arrays and may share them with another immutable value.
    pub fn create_packed_shared(
        mode_: Option<Mode>,
        indices: Option<Arc<Vec<u32>>>,
        normals: Option<Vec3View>,
        colors: Option<Arc<Vec<color::T>>>,
        tex_coords: Option<Arc<Vec<vec2::T>>>,
        vertices: Vec3View,
    ) -> Result<Mesh, String> {
        super::create_packed_arcs(mode_, indices, normals, colors, tex_coords, vertices)
    }

    /// create_device options use the declared defaults for omitted values.
    #[derive(Default)]
    pub struct DeviceArgs {
        pub mode: Option<Mode>,
        pub indices: Option<Arc<Vec<u32>>>,
        pub colors: Option<Vec<color::T>>,
        pub tex_coords: Option<Vec<vec2::T>>,
        pub host: Option<Rc<dyn Fn() -> Result<Mesh, String>>>,
        pub bounds: Option<Rc<dyn Fn() -> Option<(vec3::T, vec3::T)>>>,
        pub derived: bool,
        pub device_index_count: Option<i64>,
        pub device_color_width: i64,
        pub key: String,
        pub normals: bool,
        pub keep: Option<Rc<dyn Fn()>>,
    }

    /// A mesh of `count` vertices whose packed float3 positions (and, with `normals`, normals) a
    /// device holds, registered under `key`; colours, texture coordinates and indices stay host
    /// arrays unless their device metadata is supplied.
    pub fn create_device(args: DeviceArgs, count: i64) -> Result<Mesh, String> {
        let DeviceArgs {
            mode: mode_,
            indices,
            colors,
            tex_coords,
            host,
            bounds,
            derived,
            device_index_count,
            device_color_width,
            key,
            normals,
            keep,
        } = args;
        if key.is_empty() || count <= 0 {
            return Err("Mesh.create_device: a device mesh has vertices".to_string());
        }
        let mode_ = mode_.unwrap_or(Mode::Triangles);
        // a frame's device mesh has the last one's indices: the same cloud identity, the same
        // topology's corners, so neither is made or checked again
        let indices: Arc<Vec<u32>> = match indices {
            Some(indices) => indices,
            None if device_index_count.is_some() => Arc::new(Vec::new()),
            None => {
                let mut identity = DEVICE_IDENTITY.lock().expect("device identity");
                match identity.as_ref() {
                    Some(known) if known.len() as i64 == count => known.clone(),
                    _ => {
                        let length = usize::try_from(count).map_err(|_| "Mesh.create_device: identity exceeds native address space".to_string())?;
                        let mut made = Vec::new();
                        made.try_reserve_exact(length).map_err(|_| "Mesh.create_device: identity exceeds available memory".to_string())?;
                        made.extend(0..length as u32);
                        let made = Arc::new(made);
                        *identity = Some(made.clone());
                        made
                    }
                }
            }
        };
        let checked = {
            let mut known = DEVICE_CHECKED.lock().expect("device checked");
            match known.as_ref() {
                Some((arr, n)) if Arc::ptr_eq(arr, &indices) && *n == count => None,
                _ => {
                    let bad = first_bad_index(&indices, count);
                    if bad.is_none() {
                        *known = Some((indices.clone(), count));
                    }
                    bad
                }
            }
        };
        let bad_indices = match device_index_count {
            Some(n) => n <= 0 || n > u32::MAX as i64 || n % 3 != 0 || mode_ != Mode::Triangles || !indices.is_empty(),
            None => false,
        };
        if bad_indices || ![0, 3, 4].contains(&device_color_width) || (device_color_width != 0 && (colors.is_some() || tex_coords.is_some())) {
            return Err("Mesh.create_device: incompatible device indices or colours".to_string());
        }
        if let Some(index) = checked {
            return Err(format!("Mesh.create_device: index {index} is outside the vertex array"));
        }
        let colors = colors_attribute(count, colors);
        let tex_coords = uv_attribute(count, tex_coords);
        let colors = colors?;
        let tex_coords = tex_coords?;
        Ok(Mesh {
            mode: mode_,
            vertices: Vec3Buffer::default(),
            indices,
            normals: None,
            colors,
            tex_coords,
            strand_widths: None,
            sphere_sizes: None,
            device: Some(Rc::new(Device {
                key,
                count,
                device_normals: normals,
                device_index_count,
                device_color_width,
                derived,
                keep: keep.unwrap_or_else(|| Rc::new(|| {})),
                host,
                host_made: RefCell::new(None),
                device_bounds: bounds,
            })),
        })
    }

    /// A device mesh's key and whether it carries normals.
    pub fn device(mesh: &Mesh) -> Option<(String, bool)> {
        mesh.device.as_ref().map(|d| (d.key.clone(), d.device_normals))
    }

    /// The borrowed triangle index count, without reading any buffer.
    pub fn device_index_count(mesh: &Mesh) -> Option<i64> {
        mesh.device.as_ref().and_then(|d| d.device_index_count)
    }

    /// 3 or 4 for colours the device holds under the mesh's key, otherwise 0.
    pub fn device_color_width(mesh: &Mesh) -> i64 {
        mesh.device.as_ref().map_or(0, |d| d.device_color_width)
    }

    /// Whether a device mesh's normals were made from its positions for display.
    pub fn derived_normals(mesh: &Mesh) -> bool {
        mesh.device.as_ref().is_some_and(|d| d.derived)
    }

    #[cfg(test)]
    pub(crate) fn triangle_count(mesh: &Mesh) -> i64 {
        match mesh.mode {
            Mode::Triangles => index_count(mesh) / 3,
            Mode::TriangleStrip | Mode::TriangleFan => (mesh.indices.len() as i64 - 2).max(0),
            Mode::Points | Mode::Lines | Mode::LineStrip | Mode::LineLoop => 0,
        }
    }
}
