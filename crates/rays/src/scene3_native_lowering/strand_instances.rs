use super::{Error, mat4, mesh, se, vec3};
use ogpu_core::backend as b;
use ogpu_core::shader::{self, Binding, BindingKind, EntryPoint, Stage};
use ogpu_core::types::{BufferDescriptor, BufferUsage, Memory};
use renderer::renderer as runtime;
use std::cell::RefCell;
use std::rc::Rc;
use std::sync::Arc;

thread_local! {
    static CYLINDERS: RefCell<Vec<(usize, mesh::Mesh)>> = const { RefCell::new(Vec::new()) };
}

pub(super) fn cylinder(sides: usize) -> mesh::Mesh {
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
        let cylinder = mesh::create_owned_full(None, Some(indices), Some(normals), None, None, &positions).expect("unit cylinder");
        cache.push((sides, cylinder.clone()));
        cylinder
    })
}

fn frame(a: vec3::T, z: vec3::T, radius: f64) -> mat4::T {
    let delta = vec3::sub(z, a);
    let length = vec3::length(delta);
    let y = if length > 0. { vec3::scale(delta, 1. / length) } else { vec3::unit_y() };
    let reference = if y.z.abs() < 0.9 { vec3::unit_z() } else { vec3::unit_x() };
    let x = vec3::normalize(vec3::cross(y, reference));
    let z = vec3::cross(x, y);
    let center = vec3::add(a, vec3::scale(delta, 0.5));
    mat4::of_rows(
        (radius * x.x, delta.x, radius * z.x, center.x),
        (radius * x.y, delta.y, radius * z.y, center.y),
        (radius * x.z, delta.z, radius * z.z, center.z),
        (0., 0., 0., 1.),
    )
}

pub(super) fn host_matrices(source: &mesh::Mesh, widths: &[f64]) -> Result<Rc<Vec<mat4::T>>, Error> {
    let source = mesh::view::packed_view(source).map_err(|_| Error::InvalidMesh)?;
    let p = &source.vertices;
    let at = |i: u32| vec3::create(p.x[i as usize], p.y[i as usize], p.z[i as usize]);
    Ok(Rc::new(source.indices.chunks_exact(2).zip(widths).filter_map(|(i, &width)| {
        let (a, z) = (at(i[0]), at(i[1]));
        (width > 0. && a != z).then(|| frame(a, z, width * 0.5))
    }).collect()))
}

pub(super) struct Compute {
    gpu: runtime::Gpu,
    library: b::Library,
    pipeline: b::Pipeline,
    edges: Option<Edges>,
}

impl Drop for Compute {
    fn drop(&mut self) {
        self.edges.take();
        let _ = b::destroy_pipeline(&self.pipeline);
        let _ = b::destroy_library(&self.library);
        runtime::release_gpu(&self.gpu);
    }
}

struct Edges {
    buffer: b::Buffer,
    indices: Arc<Vec<u32>>,
    widths: Vec<f64>,
}

impl Drop for Edges {
    fn drop(&mut self) {
        let _ = b::destroy_buffer(&self.buffer);
    }
}

const KERNEL: &str = r#"
#include <metal_stdlib>
using namespace metal;
struct Edge { uint a; uint z; float radius; };
struct Matrices { float4x4 clip; float4x4 world; float4x4 normal; };
kernel void strand_instances(device const packed_float3 *positions [[buffer(0)]],
                             device const Edge *edges [[buffer(1)]],
                             device Matrices *instances [[buffer(2)]],
                             constant Matrices &parent [[buffer(3)]],
                             uint index [[thread_position_in_grid]]) {
    Edge edge = edges[index];
    float3 a = float3(positions[edge.a]);
    float3 d = float3(positions[edge.z]) - a;
    float l = length(d);
    float3 y = l > 0.0f ? d / l : float3(0, 1, 0);
    float3 reference = abs(y.z) < 0.9f ? float3(0, 0, 1) : float3(1, 0, 0);
    float3 x = normalize(cross(y, reference));
    float3 z = cross(x, y);
    float r = l > 0.0f ? edge.radius : 0.0f;
    float4x4 local(float4(r*x,0), float4(d,0), float4(r*z,0), float4(a + d*0.5f,1));
    float ri = r > 0.0f ? 1.0f/r : 0.0f;
    float li = l > 0.0f ? 1.0f/l : 0.0f;
    float4x4 normal(float4(ri*x,0), float4(li*y,0), float4(ri*z,0), float4(0,0,0,1));
    instances[index] = Matrices{transpose(transpose(parent.clip) * local),
                                transpose(transpose(parent.world) * local),
                                transpose(transpose(parent.normal) * normal)};
}
"#;

impl Compute {
    fn new(gpu: runtime::Gpu) -> Result<Self, Error> {
        let result = (|| {
            let device = runtime::gpu_device(&gpu);
            let bindings: Vec<_> = (0..4).map(|binding| Binding {
                group: 0, binding,
                kind: if binding == 3 { BindingKind::UniformBuffer } else { BindingKind::StorageBuffer },
                visibility: vec![Stage::Compute],
            }).collect();
            let shader = shader::create(shader::Descriptor {
                backend: "metal".to_owned(), label: Some("Scene3 strand instances".to_owned()), bytes: KERNEL.as_bytes().to_vec(),
                entry_points: vec![EntryPoint { name: "strand_instances".to_owned(), stage: Stage::Compute }], bindings: bindings.clone(),
            })?;
            let library = b::create_library(&device, &shader)?;
            match b::create_compute_pipeline_from(&library, "strand_instances", None, &bindings) {
                Ok(pipeline) => Ok((library, pipeline)),
                Err(e) => { let _ = b::destroy_library(&library); Err(e) }
            }
        })();
        match result {
            Ok((library, pipeline)) => Ok(Self { gpu, library, pipeline, edges: None }),
            Err(e) => { runtime::release_gpu(&gpu); Err(Error::Resource(e)) }
        }
    }

    fn map(&mut self, source: &b::Buffer, indices: &Arc<Vec<u32>>, widths: &[f64], parent: &[u8]) -> Result<se::InstanceMatrices, Error> {
        let started = se::profile_raster_passes().then(std::time::Instant::now);
        let device = runtime::gpu_device(&self.gpu);
        let queue = runtime::gpu_queue(&self.gpu);
        let count = widths.len() as i64;
        let result = (|| {
            // Solver steps can replace the positions and recreate identical edge metadata.
            let mut uploaded = 0;
            if !self.edges.as_ref().is_some_and(|edges| {
                (Arc::ptr_eq(&edges.indices, indices) || edges.indices == *indices) && edges.widths == widths
            }) {
                let mut bytes = Vec::with_capacity(widths.len() * 12);
                for (pair, &width) in indices.chunks_exact(2).zip(widths) {
                    bytes.extend(pair[0].to_le_bytes());
                    bytes.extend(pair[1].to_le_bytes());
                    bytes.extend(((width * 0.5) as f32).to_le_bytes());
                }
                let edges = Edges {
                    buffer: b::create_buffer(&device, BufferDescriptor {
                        label: Some("Scene3 strand edges".to_owned()), size: count * 12,
                        usage: vec![BufferUsage::Storage, BufferUsage::CopyDst],
                    }, Some(Memory::Shared))?,
                    indices: indices.clone(),
                    widths: widths.to_vec(),
                };
                b::write_buffer(&edges.buffer, 0, &bytes)?;
                uploaded = bytes.len();
                self.edges = Some(edges);
            }
            let edges = self.edges.as_ref().expect("strand edges");
            let output = b::create_buffer(&device, BufferDescriptor {
                label: Some("Scene3 strand matrices".to_owned()), size: count * 192, usage: vec![BufferUsage::Storage, BufferUsage::Vertex],
            }, Some(Memory::DeviceLocal))?;
            let matrices = se::InstanceMatrices::from_buffer(output.clone(), count)?;
            let commands = b::begin_commands(&queue)?;
            let encoded = (|| {
                let encoder = b::compute_encoder(&commands)?;
                b::set_pipeline(&encoder, &self.pipeline)?;
                b::set_buffer(&encoder, 0, source)?;
                b::set_buffer(&encoder, 1, &edges.buffer)?;
                b::set_buffer(&encoder, 2, &output)?;
                b::set_bytes(&encoder, 3, parent)?;
                b::dispatch_threads(&encoder, (count, 1, 1), (64, 1, 1))?;
                b::end_compute(&encoder)?;
                b::commit(&commands)
            })();
            let receipt = match encoded {
                Ok(receipt) => receipt,
                Err(e) => { let _ = b::abandon(&commands); return Err(e); }
            };
            se::complete_raster_pass(&queue, receipt, "strand_matrix_map")?;
            if let Some(started) = started {
                eprintln!("raster matrix_map_wall_ms={:.3} edge_upload_bytes={} matrix_bytes={} segments={count}",
                    started.elapsed().as_secs_f64() * 1000., uploaded, matrices.byte_len());
            }
            Ok(matrices)
        })();
        result.map_err(Error::Resource)
    }
}

pub(super) fn device_matrices(
    cache: &RefCell<Option<Compute>>, source: &mesh::Mesh, widths: &[f64], parent: &[u8],
) -> Result<Option<Rc<se::InstanceMatrices>>, Error> {
    let Some((key, _)) = mesh::view::device(source) else { return Ok(None) };
    if !ogpu_core::impl_::backend().is_ok_and(|name| name == "metal") {
        return Ok(None);
    }
    let mut compute = cache.borrow_mut();
    if compute.is_none() {
        let gpu = runtime::acquire_gpu().map_err(Error::Resource)?;
        let started = se::profile_raster_passes().then(std::time::Instant::now);
        *compute = Some(Compute::new(gpu)?);
        if let Some(started) = started {
            eprintln!("raster matrix_pipeline_create_ms={:.3}", started.elapsed().as_secs_f64() * 1000.);
        }
    }
    let compute = compute.as_mut().expect("strand compute");
    let Some((positions, _, _)) = runtime::gpu_positions(&compute.gpu, &key) else { return Ok(None) };
    let indices = &mesh::view::unread(source).indices;
    compute.map(&positions, indices, widths, parent).map(|m| Some(Rc::new(m)))
}

#[cfg(test)]
#[test]
fn strand_instance_matrix_maps_axis_and_diameter() {
    let a = vec3::create(0., -2., 2.);
    let z = vec3::create(0., 2., 2.);
    let m = frame(a, z, 0.25);
    assert_eq!(m, mat4::of_rows((0.25, 0., 0., 0.), (0., 4., 0., 0.), (0., 0., 0.25, 2.), (0., 0., 0., 1.)));
}
