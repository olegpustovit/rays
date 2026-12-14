//! scene geometry on the device, built in stages
//! (upload, primitive structure, compaction, instance structure) without waiting.
use crate::frame_data::{buffer, gpu_err, put_f32, put_u32, storage};
use crate::mesh_data;
use flow_shader::trace::Curves;
use rays::material::StrandMethod;
use ogpu_core::backend::{self as b, Accel, AccelDescriptor, Buffer, Commands, Device, Geometry, Queue, Receipt};
use ogpu_core::types::{BufferUsage, Memory};

#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Shape {
    pub instanced: bool,
    pub colored: bool,
    pub lone: bool,
    pub motion: bool,
    pub spheres: bool,
    pub curves: bool,
    pub curves_only: bool,
    pub curve_method: Curves,
    pub scene: bool,
}

/// The kernel's views of a mesh (pathtrace.rays): float material ids (per triangle, then per strand
/// segment), four vec3 rows per instance (first triangle, material or -1, then the normal-matrix columns;
/// seven with motion, the shutter end's columns last), scene/trace's instance table (16 floats: first
/// triangle and the world-to-object rows; 32 with motion: first triangle, start and end object-to-world
/// rows), the analytic spheres as (centre, radius) and the strand segments as (end a, radius), (end b,
/// radius).
#[derive(Clone)]
pub struct Tables {
    pub ids: Buffer,
    pub uv: Buffer,
    pub textures: Buffer,
    pub textured: bool,
    pub inst: Buffer,
    pub trace_instances: Option<Buffer>,
    pub spheres: Buffer,
    pub strands: Buffer,
    pub id_count: i64,
    pub instance_count: i64,
    pub sphere_count: i64,
    pub sphere_base: i64,
    pub strand_count: i64,
    pub triangle_ids: i64,
    /// some material is metallic, emissive, round: the kernel folds what none is
    pub classes: (bool, bool, bool),
}

/// A device mesh's gathered corners (`positions` and `normals` of its gpu_mesh, device-written): the
/// topology they were made for (`corners` by contents, `material_key` the material bytes), the corners'
/// vertex indices as floats, the refittable structure's scratch, and the device mesh whose buffers the
/// last gather read, kept until the gather's `receipt` completes.
#[derive(Clone)]
pub struct DeviceGpu {
    pub corners: std::sync::Arc<Vec<u32>>,
    pub vertex_count: i64,
    pub material_key: Vec<u8>,
    pub vix: Buffer,
    /// the producer's nonzero stamp of the borrowed index content and its corner count (0: host corners)
    pub topology: (u64, i64),
    /// false: the producer's index stream
    pub owns_vix: bool,
    pub refit_scratch: Buffer,
    pub source: rays::mesh::Mesh,
    pub receipt: Receipt,
}

pub type PrototypeKey = (Vec<u8>, Vec<u8>, Vec<u8>, Vec<u8>, Vec<u8>);

#[derive(Clone)]
pub(crate) struct DeviceStrandRefit {
    keys: [Vec<u8>; 9],
    triangle_sides: u8,
    edges: Buffer,
    descriptor: AccelDescriptor,
    scratch: Buffer,
}

#[derive(Clone)]
pub struct GpuMesh {
    pub device: Option<DeviceGpu>,
    pub positions: Buffer,
    pub normals: Buffer,
    pub colors: Buffer,
    /// Borrowed from the point drawing, which owns both the colour and its registration.
    pub sphere_colors: Option<(Buffer, rays::mesh::Mesh)>,
    pub materials: Buffer,
    /// Strand acceleration, plus its geometry or instance buffers.
    pub curves: Option<(Accel, Vec<Buffer>)>,
    pub(crate) device_strand_refit: Option<DeviceStrandRefit>,
    pub native_curves: bool,
    pub strand_blas: Vec<Accel>,
    /// Vulkan motion instances: the prototype's one-instance structure the kernel's nested query reads,
    /// with its instance record
    pub prototypes: Option<(Accel, Buffer)>,
    pub structure: Accel,
    pub primitive: Option<Accel>,
    pub instance_buffer: Option<Buffer>,
    pub motion_buffer: Option<Buffer>,
    pub prototype_key: Option<PrototypeKey>,
    pub scene_blas: Vec<Accel>,
    /// what they took before compaction
    pub scene_unpacked: i64,
    /// owned even when the prototype is borrowed
    pub tables: Tables,
    pub owns_prototype: bool,
    pub shape: Shape,
}

/// A replacement build runs in stages: the primitive structure builds and writes its compacted size; then
/// it is compacted into a right-sized structure and the instance structure (if any) builds over the
/// compacted one; then the uncompacted structure is released.
#[derive(Clone, Copy, Debug, PartialEq)]
pub enum Stage {
    Building(Receipt),
    Compacting(Receipt),
    Ready,
}

pub struct MeshBuild {
    pub gpu: GpuMesh,
    pub scratch: Buffer,
    pub extra_scratch: Option<Buffer>,
    pub size_buffer: Option<Buffer>,
    pub uncompacted: Option<Accel>,
    pub uncompacted_scene: Vec<Accel>,
    pub stage: Stage,
    pub instance_count: i64,
    /// Encoded instances retain their own acceleration structure identity.
    pub instances_built: bool,
    /// the prototype structure's build scratch, until the build finishes
    pub proto_scratch: Option<Buffer>,
}

pub fn shared(device: &Device, label: &str, bytes: &[u8]) -> Result<Buffer, String> {
    let value = storage(device, label, bytes.len() as i64)?;
    match b::write_buffer(&value, 0, bytes).map_err(gpu_err) {
        Ok(()) => Ok(value),
        Err(e) => {
            let _ = b::destroy_buffer(&value);
            Err(e)
        }
    }
}

pub fn table_buffers(t: &Tables) -> Vec<Buffer> {
    let mut v = vec![t.ids.clone(), t.inst.clone(), t.spheres.clone(), t.strands.clone(), t.uv.clone(), t.textures.clone()];
    v.extend(t.trace_instances.iter().cloned());
    v
}

pub fn destroy_gpu(gpu: &GpuMesh) {
    let _ = b::destroy_accel(&gpu.structure);
    for value in table_buffers(&gpu.tables) {
        let _ = b::destroy_buffer(&value);
    }
    if let Some(motion) = &gpu.motion_buffer {
        let _ = b::destroy_buffer(motion);
    }
    if let Some(instances) = &gpu.instance_buffer {
        let _ = b::destroy_buffer(instances);
    }
    if gpu.owns_prototype {
        if let Some(d) = &gpu.device {
            if d.owns_vix {
                let _ = b::destroy_buffer(&d.vix);
            }
            let _ = b::destroy_buffer(&d.refit_scratch);
        }
        if let Some(primitive) = &gpu.primitive {
            let _ = b::destroy_accel(primitive);
        }
        for value in [&gpu.positions, &gpu.normals, &gpu.colors, &gpu.materials] {
            let _ = b::destroy_buffer(value);
        }
        for blas in &gpu.scene_blas {
            let _ = b::destroy_accel(blas);
        }
        if let Some((proto, record)) = &gpu.prototypes {
            let _ = b::destroy_accel(proto);
            let _ = b::destroy_buffer(record);
        }
        if let Some((curves, buffers)) = &gpu.curves {
            let _ = b::destroy_accel(curves);
            for prototype in &gpu.strand_blas { let _ = b::destroy_accel(prototype); }
            for value in buffers {
                let _ = b::destroy_buffer(value);
            }
        }
        if let Some(refit) = &gpu.device_strand_refit {
            let _ = b::destroy_buffer(&refit.edges);
            let _ = b::destroy_buffer(&refit.scratch);
        }
    }
}

/// Encodes the instance structure build over `build.gpu.primitive`.
pub fn encode_instances(device: &Device, build: &mut MeshBuild, command: &Commands) -> Result<(), String> {
    let structures: Vec<Accel> = match &build.gpu.primitive {
        Some(primitive) => vec![primitive.clone()],
        None => build.gpu.scene_blas.clone(),
    };
    match (&build.gpu.instance_buffer, structures.is_empty()) {
        (Some(instances), false) => {
            let kind = if build.gpu.motion_buffer.is_none() { b::InstanceKind::UserIdInstances } else { b::InstanceKind::MotionInstances };
            // Vulkan has no motion ray queries: the kernel interpolates a moving instance itself and runs a
            // nested query on the prototype's one-instance structure
            let proto = if build.gpu.motion_buffer.is_some() && flow_gpu::pipelines::is_vulkan() && build.gpu.prototypes.is_none() {
                let identity = vec![1.0, 0.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 1.0, 0.0];
                let record = b::InstanceRecord { instance: b::Instance { transform: identity, mask: 0xFFFF_FFFF, structure_index: 0 }, user_id: 0 };
                let packed = b::pack_instance_records(device, &[record]).map_err(gpu_err)?;
                let record_buffer = shared(device, "pathtracer-prototype-instance", &packed)?;
                let created = b::create_accel(device, AccelDescriptor::TlasOf { instances: record_buffer.clone(), offset: 0, instance_count: 1, kind: b::InstanceKind::UserIdInstances, structures: structures.clone(), motion_transforms: None }, false);
                match created {
                    Ok(accel) => {
                        let scratch = buffer(Memory::DeviceLocal, vec![BufferUsage::Storage], device, "pathtracer-prototype-scratch", b::accel_sizes(&accel).build_scratch_size);
                        match scratch {
                            Ok(scratch) => Some((accel, record_buffer, scratch)),
                            Err(e) => {
                                let _ = b::destroy_accel(&accel);
                                let _ = b::destroy_buffer(&record_buffer);
                                return Err(e);
                            }
                        }
                    }
                    Err(e) => {
                        let _ = b::destroy_buffer(&record_buffer);
                        return Err(gpu_err(e));
                    }
                }
            } else {
                None
            };
            let structure = b::create_accel(
                device,
                AccelDescriptor::TlasOf {
                    instances: instances.clone(),
                    offset: 0,
                    instance_count: build.instance_count,
                    kind,
                    structures,
                    motion_transforms: build.gpu.motion_buffer.as_ref().map(|buf| (buf.clone(), 0, 2 * build.instance_count)),
                },
                false,
            )
            .map_err(gpu_err)?;
            let needed = b::accel_sizes(&structure).build_scratch_size;
            let scratch = if needed <= b::buffer_size(&build.scratch) {
                build.scratch.clone()
            } else {
                let extra = buffer(Memory::DeviceLocal, vec![BufferUsage::Storage], device, "pathtracer-instance-scratch", needed)?;
                build.extra_scratch = Some(extra.clone());
                extra
            };
            let encoded = (|| -> Result<(), String> {
                let encoder = b::accel_encoder(command).map_err(gpu_err)?;
                if let Some((accel, _, proto_scratch)) = &proto {
                    b::build_accel(&encoder, accel, proto_scratch, None).map_err(gpu_err)?;
                }
                b::build_accel(&encoder, &structure, &scratch, None).map_err(gpu_err)?;
                b::end_accel(&encoder).map_err(gpu_err)
            })();
            match encoded {
                Ok(()) => {
                    build.gpu.structure = structure;
                    build.instances_built = true;
                    if let Some((accel, record, proto_scratch)) = proto {
                        build.gpu.prototypes = Some((accel, record));
                        build.proto_scratch = Some(proto_scratch);
                    }
                    Ok(())
                }
                Err(e) => {
                    let _ = b::destroy_accel(&structure);
                    if let Some((accel, record, proto_scratch)) = proto {
                        let _ = b::destroy_accel(&accel);
                        let _ = b::destroy_buffer(&record);
                        let _ = b::destroy_buffer(&proto_scratch);
                    }
                    Err(e)
                }
            }
        }
        _ => Ok(()),
    }
}

pub fn submit_instances(device: &Device, queue: &Queue, build: &mut MeshBuild) -> Result<(), String> {
    let command = b::begin_commands(queue).map_err(gpu_err)?;
    let result = (|| -> Result<Receipt, String> {
        encode_instances(device, build, &command)?;
        b::commit(&command).map_err(gpu_err)
    })();
    match result {
        Ok(receipt) => {
            build.stage = Stage::Compacting(receipt);
            Ok(())
        }
        Err(e) => {
            let _ = b::abandon(&command);
            Err(e)
        }
    }
}

pub fn mesh_shape(mesh: &mesh_data::MeshData) -> Shape {
    let mut strand_modes = 0;
    for id in mesh.extras.ids.chunks_exact(4) {
        let material = i32::from_le_bytes(id.try_into().unwrap()) as usize;
        strand_modes |= match mesh.materials[material].strand_method {
            Some(StrandMethod::Ribbon) => 2,
            Some(StrandMethod::Instanced) => 4,
            _ => 1,
        };
    }
    Shape {
        instanced: mesh.instances.is_some(),
        colored: mesh.extras.device_spheres.is_some() || !mesh.colors.is_empty() || mesh.device.as_ref().map(|d| d.colored).unwrap_or(false),
        lone: mesh.device.is_some(),
        motion: matches!(&mesh.instances, Some(i) if i.motion_transforms.is_some()),
        spheres: mesh.extras.sphere_count > 0,
        curves: mesh.extras.segments > 0,
        // A strand-only editor scene carries one zero-area triangle to allocate the bootstrap BVH.
        curves_only: mesh.extras.segments > 0 && (mesh.triangles == 0
            || (mesh.triangles == 1 && mesh.positions.as_slice() == [0; 36])),
        curve_method: if mesh.extras.device_spheres.is_some() { Curves::Spheres } else { match strand_modes { 0 | 1 => Curves::Loop, 2 => Curves::Ribbon, 4 => Curves::Cylinder, _ => Curves::Mixed } },
        scene: mesh.scene.is_some(),
    }
}

fn floats(values: &[f64]) -> Vec<u8> {
    let mut bytes = vec![0u8; 4 * values.len().max(1)];
    for (i, v) in values.iter().enumerate() {
        put_f32(&mut bytes, 4 * i, *v);
    }
    bytes
}

fn f32_at(bytes: &[u8], offset: usize) -> f64 {
    f32::from_le_bytes(bytes[offset..offset + 4].try_into().unwrap()) as f64
}

fn i32_at(bytes: &[u8], offset: usize) -> i64 {
    i32::from_le_bytes(bytes[offset..offset + 4].try_into().unwrap()) as i64
}

pub fn upload_tables(material_data: &[u8], device: &Device, mesh: &mesh_data::MeshData, strand_table: Option<&Buffer>, triangles: bool) -> Result<Tables, String> {
    let some = |k: &[usize]| {
        for m in 0..material_data.len() / 48 {
            for c in k {
                if f32_at(material_data, 48 * m + 4 * c) != 0. {
                    return true;
                }
            }
        }
        false
    };
    let (records, shader): (&[b::InstanceRecord], &[u8]) = match &mesh.instances {
        Some(i) => (&i.records, &i.shader_bytes),
        None => (&[], &[]),
    };
    let keyframes: Option<&Vec<Vec<f64>>> = mesh.instances.as_ref().and_then(|i| i.motion_transforms.as_ref());
    let n = records.len();
    let stride = if keyframes.is_none() { 84 } else { 168 };
    let first = |i: usize| match &mesh.scene {
        Some(l) => i32_at(&l.table, 8 * i) as f64,
        None => 0.,
    };
    let material = |i: usize| match &mesh.scene {
        Some(l) => i32_at(&l.table, 8 * i + 4) as f64,
        None => {
            let user = records[i].user_id;
            if user == 0 { -1. } else { user as f64 }
        }
    };
    let column = |at: usize, i: usize, k: usize| -> Vec<f64> { (0..3).map(|r| f32_at(shader, stride * i + at + 4 * (3 * k + r))).collect() };
    let mut inst: Vec<f64> = Vec::new();
    for i in 0..n {
        inst.extend_from_slice(&[first(i), material(i), 0.]);
        inst.extend(column(0, i, 4));
        inst.extend(column(0, i, 5));
        inst.extend(column(0, i, 6));
        if keyframes.is_some() {
            inst.extend(column(84, i, 4));
            inst.extend(column(84, i, 5));
            inst.extend(column(84, i, 6));
        }
    }
    // world-to-object row r is normal-matrix column r; its translation is minus that row dotted with t
    let mut trace: Vec<f64> = Vec::new();
    for i in 0..n {
        match keyframes {
            Some(k) => {
                trace.push(first(i));
                trace.extend_from_slice(&k[2 * i]);
                trace.extend_from_slice(&k[2 * i + 1]);
                trace.extend_from_slice(&[0.; 7]);
            }
            None => {
                let t = column(0, i, 3);
                trace.push(first(i));
                for r in 0..3 {
                    let w = column(0, i, 4 + r);
                    trace.extend_from_slice(&[w[0], w[1], w[2], -(w[0] * t[0] + w[1] * t[1] + w[2] * t[2])]);
                }
                trace.extend_from_slice(&[0., 0., 0.]);
            }
        }
    }
    let e = &mesh.extras;
    let spheres: Vec<f64> = (0..4 * e.sphere_count as usize).map(|j| f32_at(&e.sphere_bytes, 4 * j)).collect();
    let strands: Vec<f64> = (0..if strand_table.is_some() { 0 } else { e.segments as usize })
        .flat_map(|segment| {
            let first = i32_at(&e.indices, 4 * segment) as usize;
            let point = |p| std::array::from_fn(|axis| f32_at(&e.points, 12 * p + 4 * axis));
            let r = f32_at(&e.radii, 4 * first);
            let material = i32_at(&e.ids, 4 * segment) as usize;
            let [ax, ay, az] = point(first);
            let [bx, by, bz] = point(first + 1);
            match mesh.materials[material].strand_method {
                Some(StrandMethod::Instanced) => {
                    let ([x, y, z], [ix, iy, iz]) = cylinder_frame([ax, ay, az], [bx, by, bz]);
                    [x, y, z, r, ix, iy, iz, if triangles { f64::from(strand_sides(mesh, segment)) } else { 0. }]
                }
                Some(StrandMethod::Ribbon) => [ax, ay, az, r, bx, by, bz, -r],
                _ => [ax, ay, az, r, bx, by, bz, r],
            }
        })
        .collect();
    let id = |bytes: &[u8]| -> Vec<f64> { (0..bytes.len() / 4).map(|i| i32_at(bytes, 4 * i) as f64).collect() };
    let triangle_ids = (mesh.ids.len() / 4) as i64;
    let mut ids = id(&mesh.ids);
    ids.extend(id(&e.ids));
    let mut owned: Vec<Buffer> = Vec::new();
    let made = (|| -> Result<Tables, String> {
        let mut upload = |label: &str, values: &[f64]| -> Result<Buffer, String> {
            let buf = shared(device, label, &floats(values))?;
            owned.push(buf.clone());
            Ok(buf)
        };
        let textured = !mesh.uv.is_empty();
        let mut texture_data = vec![0; if textured { 12 * mesh.materials.len() } else { 4 }];
        let mut offsets = Vec::new();
        if textured {
            for (i, material) in mesh.materials.iter().enumerate() {
                let Some((width, height, pixels)) = &material.texture else { continue };
                if *width <= 0 || *height <= 0 || *width > 1 << 24 || *height > 1 << 24
                    || width.checked_mul(*height).and_then(|n| n.checked_mul(4)) != Some(pixels.len() as i64)
                {
                    return Err("path tracer texture has invalid size or texel count".to_string());
                }
                let at = match offsets.iter().find(|(source, _)| std::sync::Arc::ptr_eq(source, pixels)) {
                    Some((_, at)) => *at,
                    None => {
                        // Align texel bases so a float32 stores the integer exactly even above 2^24.
                        let at = (texture_data.len() / 4).next_multiple_of(256);
                        if at.checked_add(pixels.len() / 4).is_none_or(|n| n > i32::MAX as usize) {
                            return Err("path tracer texture table exceeds 32-bit indices".to_string());
                        }
                        texture_data.resize(at * 4, 0);
                        texture_data.try_reserve(pixels.len()).map_err(|error| error.to_string())?;
                        for rgb in pixels.chunks_exact(4) {
                            let value = u32::from_be_bytes([0, rgb[0], rgb[1], rgb[2]]);
                            texture_data.extend_from_slice(&(value as f32).to_le_bytes());
                        }
                        offsets.push((pixels.clone(), at));
                        at
                    }
                };
                for (j, value) in [at as f32, *width as f32, *height as f32].into_iter().enumerate() {
                    let a = 12 * i + 4 * j;
                    texture_data[a..a + 4].copy_from_slice(&value.to_le_bytes());
                }
            }
        }
        let ids_buffer = upload("pathtracer-lisp-ids", &ids)?;
        let inst_buffer = upload("pathtracer-lisp-instances", &if n == 0 { vec![0.; 12] } else { inst })?;
        let spheres_buffer = upload("pathtracer-lisp-spheres", &if spheres.is_empty() { vec![0.; 4] } else { spheres })?;
        let strands_buffer = match strand_table {
            Some(table) => table.clone(),
            None => upload("pathtracer-lisp-strands", &if strands.is_empty() { vec![0.; 8] } else { strands })?,
        };
        let trace_instances = if n == 0 { None } else { Some(upload("pathtracer-lisp-trace", &trace)?) };
        let uv = shared(device, "pathtracer-uv", if textured { &mesh.uv } else { &[0; 8] })?;
        owned.push(uv.clone());
        let textures = shared(device, "pathtracer-texels", &texture_data)?;
        owned.push(textures.clone());
        Ok(Tables {
            ids: ids_buffer,
            uv,
            textures,
            textured,
            inst: inst_buffer,
            trace_instances,
            spheres: spheres_buffer,
            strands: strands_buffer,
            id_count: ids.len() as i64,
            instance_count: (n as i64).max(1),
            sphere_count: e.sphere_count,
            sphere_base: e.sphere_material,
            strand_count: e.segments,
            triangle_ids,
            classes: (some(&[7]), some(&[4, 5, 6]), some(&[8])),
        })
    })();
    if made.is_err() {
        for value in &owned {
            let _ = b::destroy_buffer(value);
        }
    }
    made
}

/// What a failed `upload_mesh_async` releases.
struct OwnedResources {
    buffers: Vec<Buffer>,
    structures: Vec<Accel>,
    scratch: Option<Buffer>,
    commands: Option<Commands>,
    strand_table: Option<Buffer>,
}

fn owned(device: &Device, o: &mut OwnedResources, bytes: &[u8], label: &str) -> Result<Buffer, String> {
    let value = shared(device, label, bytes)?;
    o.buffers.push(value.clone());
    Ok(value)
}

fn accel(device: &Device, o: &mut OwnedResources, descriptor: AccelDescriptor) -> Result<Accel, String> {
    let value = b::create_accel(device, descriptor, false).map_err(gpu_err)?;
    o.structures.push(value.clone());
    Ok(value)
}

/// Metal's hardware input is packed float3s, or two packed corners per capsule bounding box.
/// The same dispatch writes the tracer's two float4 records for each segment.
const STRAND_PACK: &str = r#"
#include <metal_stdlib>
using namespace metal;
struct Edge { uint start; uint end; float radius; uint method; };
struct StrandInstance {
    packed_float3 x, y, z, center;
    uint options, mask, table_offset, blas, id;
};
kernel void pack_strands(device const packed_float3* points [[buffer(0)]],
                         device const Edge* edges [[buffer(1)]],
                         device float4* table [[buffer(2)]],
                         device packed_float3* input [[buffer(3)]],
                         constant uint2& params [[buffer(4)]],
                         uint segment [[thread_position_in_grid]]) {
    if (segment >= params.x) return;
    Edge edge = edges[segment];
    float3 a = float3(points[edge.start]);
    float3 b = float3(points[edge.end]);
    uint pair = 2 * segment;
    float radius = edge.radius;
    float3 axis = b - a;
    float length_squared = dot(axis, axis);
    if (edge.method == 2) {
        float3 yrow = length_squared > 0.0f ? axis / length_squared : float3(0.0f);
        table[pair] = float4((a + b) * 0.5f, radius);
        table[pair + 1] = float4(yrow, params.y > 1u ? float(params.y) : 0.0f);
    } else {
        table[pair] = float4(a, radius);
        table[pair + 1] = float4(b, edge.method == 1 ? -radius : radius);
    }
    if (params.y > 1u) {
        bool valid = isfinite(length_squared) && length_squared > 0.0f && radius > 0.0f;
        float3 y = valid ? axis * rsqrt(length_squared) : float3(0, 1, 0);
        float3 x = normalize(cross(y, abs(y.z) < 0.9f ? float3(0, 0, 1) : float3(1, 0, 0)));
        float scale = valid ? radius : 1.0f;
        StrandInstance instance = {packed_float3(x * scale), packed_float3(valid ? axis : y),
            packed_float3(cross(x, y) * scale), packed_float3(valid ? (a + b) * 0.5f : float3(0)),
            0u, valid ? 255u : 0u, 0u, 0u, 0u};
        reinterpret_cast<device StrandInstance*>(input)[segment] = instance;
    } else if (params.y) {
        input[pair] = packed_float3(a);
        input[pair + 1] = packed_float3(b);
        device float* radii = reinterpret_cast<device float*>(input + 2 * params.x);
        radii[pair] = radii[pair + 1] = radius;
    } else {
        float3 extent = radius;
        if (edge.method != 0) {
            if (length_squared > 0.0f) {
                extent *= sqrt(max(float3(0.0f), 1.0f - axis * axis / length_squared));
            }
        }
        float3 lo = min(a, b) - extent;
        float3 hi = max(a, b) + extent;
        float3 pad = 1e-5f * max(float3(1.0f), max(abs(lo), abs(hi)));
        input[pair] = packed_float3(lo - pad);
        input[pair + 1] = packed_float3(hi + pad);
    }
}
"#;

/// Each ribbon edge stays inside the disk perpendicular to its segment, for any facing ray.
pub fn strand_bounds(a: [f64; 3], b: [f64; 3], radius: f64, ribbon: bool) -> ([f64; 3], [f64; 3]) {
    let axis = std::array::from_fn::<_, 3, _>(|i| b[i] - a[i]);
    let length_squared = axis.iter().map(|x| x * x).sum::<f64>();
    let extent = |i: usize| if ribbon && length_squared > 0. {
        radius * (1. - axis[i] * axis[i] / length_squared).max(0.).sqrt()
    } else { radius };
    let ends = |i: usize| {
        let r = extent(i);
        let low = a[i].min(b[i]) - r;
        let high = a[i].max(b[i]) + r;
        let epsilon = 1e-5 * 1.0f64.max(low.abs().max(high.abs()));
        (low - epsilon, high + epsilon)
    };
    let [x, y, z] = std::array::from_fn(ends);
    ([x.0, y.0, z.0], [x.1, y.1, z.1])
}

/// A circular cylinder only needs its origin and the axial row of the inverse instance matrix.
/// Distances in its radial plane are independent of rotation around that row.
pub fn cylinder_frame(a: [f64; 3], b: [f64; 3]) -> ([f64; 3], [f64; 3]) {
    let axis = std::array::from_fn::<_, 3, _>(|i| b[i] - a[i]);
    let length2 = axis.iter().map(|x| x * x).sum::<f64>();
    (std::array::from_fn(|i| (a[i] + b[i]) * 0.5), if length2 > 0. { axis.map(|x| x / length2) } else { [0.; 3] })
}

pub fn strand_pack_pipeline(device: &Device) -> Result<(b::Library, b::Pipeline), String> {
    use ogpu_core::shader::{self, Binding, BindingKind, EntryPoint, Stage};
    let bindings: Vec<_> = (0..5).map(|binding| Binding {
        group: 0,
        binding,
        kind: if binding == 4 { BindingKind::UniformBuffer } else { BindingKind::StorageBuffer },
        visibility: vec![Stage::Compute],
    }).collect();
    let backend = ogpu_core::impl_::backend().map_err(gpu_err)?;
    let source = if backend == "metal" { STRAND_PACK.as_bytes() }
                 else { include_bytes!("strand_instances.spv") };
    let shader = shader::create(shader::Descriptor {
        backend,
        label: Some("pathtracer-pack-strands".to_owned()),
        bytes: source.to_vec(),
        entry_points: vec![EntryPoint { name: "pack_strands".to_owned(), stage: Stage::Compute }],
        bindings: bindings.clone(),
    }).map_err(gpu_err)?;
    let library = b::create_library(device, &shader).map_err(gpu_err)?;
    match b::create_compute_pipeline_from(&library, "pack_strands", None, &bindings) {
        Ok(pipeline) => Ok((library, pipeline)),
        Err(e) => {
            let _ = b::destroy_library(&library);
            Err(gpu_err(e))
        }
    }
}

// The GLSL entry point includes the same body when regenerating device_spheres.spv.
const SPHERE_PACK: &str = concat!(r#"
#include <metal_stdlib>
using namespace metal;
#define PackVec3 float3
#define PackVec4 float4
struct SphereParams { uint count; float radius; uint per_point; };
kernel void pack_spheres(device const float* positions [[buffer(0)]],
                         device float4* spheres [[buffer(1)]],
                         device float* bounds [[buffer(2)]],
                         constant SphereParams& params [[buffer(3)]],
                         device const float* radii [[buffer(4)]],
                         uint2 gid [[thread_position_in_grid]]) {
    uint count = params.count;
    float radius = params.radius;
    uint per_point = params.per_point;
"#, include_str!("device_spheres.inc"), "}\n");

pub fn sphere_pack_pipeline(device: &Device) -> Result<(b::Library, b::Pipeline), String> {
    use ogpu_core::shader::{self, Binding, BindingKind, EntryPoint, Stage};
    let bindings: Vec<_> = (0..5).map(|binding| Binding {
        group: 0,
        binding,
        kind: if binding == 3 { BindingKind::UniformBuffer } else { BindingKind::StorageBuffer },
        visibility: vec![Stage::Compute],
    }).collect();
    let backend = ogpu_core::impl_::backend().map_err(gpu_err)?;
    let source = if backend == "metal" { SPHERE_PACK.as_bytes() }
                 else { include_bytes!("device_spheres.spv") };
    let shader = shader::create(shader::Descriptor {
        backend,
        label: Some("pathtracer-pack-spheres".to_owned()),
        bytes: source.to_vec(),
        entry_points: vec![EntryPoint { name: "pack_spheres".to_owned(), stage: Stage::Compute }],
        bindings: bindings.clone(),
    }).map_err(gpu_err)?;
    let library = b::create_library(device, &shader).map_err(gpu_err)?;
    match b::create_compute_pipeline_from(&library, "pack_spheres", None, &bindings) {
        Ok(pipeline) => Ok((library, pipeline)),
        Err(error) => {
            let _ = b::destroy_library(&library);
            Err(gpu_err(error))
        }
    }
}

fn sphere_pack_dispatch(queue: &Queue, pipeline: &b::Pipeline, buffers: [&Buffer; 3], count: i64,
                        sizes: &rays::mesh::SphereSizes) -> Result<Receipt, String> {
    use rays::mesh::SphereSizes;
    let (radius, per_point, radii) = match sizes {
        SphereSizes::Uniform(radius) => (*radius, 0, buffers[0]),
        SphereSizes::PerPoint(radii) => (0.0, 1, radii),
    };
    let command = b::begin_commands(queue).map_err(gpu_err)?;
    let result = (|| {
        let encoder = b::compute_encoder(&command)?;
        b::set_pipeline(&encoder, pipeline)?;
        for (slot, buffer) in buffers.into_iter().enumerate() {
            b::set_buffer(&encoder, slot as i64, buffer)?;
        }
        let mut params = [0; 16];
        put_u32(&mut params, 0, count);
        put_f32(&mut params, 4, radius);
        put_u32(&mut params, 8, per_point);
        b::set_bytes(&encoder, 3, &params)?;
        b::set_buffer(&encoder, 4, radii)?;
        const ROW: i64 = 65_536;
        b::dispatch_threads(&encoder, (count.min(ROW), (count + ROW - 1) / ROW, 1), (64, 1, 1))?;
        b::end_compute(&encoder)?;
        b::commit(&command)
    })();
    if result.is_err() { let _ = b::abandon(&command); }
    result.map_err(gpu_err)
}

fn strand_pack_dispatch(queue: &Queue, pipeline: &b::Pipeline, buffers: [&Buffer; 4], count: i64, mode: u8, refit: Option<(&Accel, &DeviceStrandRefit)>) -> Result<Receipt, String> {
    let cmd = b::begin_commands(queue).map_err(gpu_err)?;
    let result = (|| {
        let encoder = b::compute_encoder(&cmd)?;
        b::set_pipeline(&encoder, pipeline)?;
        for (slot, buffer) in buffers.into_iter().enumerate() {
            b::set_buffer(&encoder, slot as i64, buffer)?;
        }
        let mut params = [0; 8];
        put_u32(&mut params, 0, count);
        put_u32(&mut params, 4, i64::from(mode));
        b::set_bytes(&encoder, 4, &params)?;
        b::dispatch_threads(&encoder, (count, 1, 1), (64, 1, 1))?;
        b::end_compute(&encoder)?;
        if let Some((structure, saved)) = refit {
            let encoder = b::accel_encoder(&cmd)?;
            b::refit_accel(&encoder, structure, saved.descriptor.clone(), &saved.scratch, None)?;
            b::end_accel(&encoder)?;
        }
        b::commit(&cmd)
    })();
    if result.is_err() { let _ = b::abandon(&cmd); }
    result.map_err(gpu_err)
}

fn strand_refit_keys<'a>(mesh: &'a mesh_data::MeshData, materials: &'a [u8]) -> [&'a [u8]; 9] {
    let extras = &mesh.extras;
    [&mesh.positions, &mesh.normals, &mesh.colors, &mesh.uv, &mesh.ids, materials,
        &extras.ids, &extras.indices, &extras.device_strands.as_ref().expect("device strands").edges]
}

fn strand_sides(mesh: &mesh_data::MeshData, segment: usize) -> u8 {
    mesh.materials[i32_at(&mesh.extras.ids, 4 * segment) as usize].strand_sides.clamp(3, 32)
}

fn instance_kind() -> b::InstanceKind {
    if ogpu_core::impl_::backend().is_ok_and(|backend| backend == "metal") {
        b::InstanceKind::UserIdInstances
    } else {
        b::InstanceKind::GpuUserIdInstances
    }
}

pub(crate) fn triangle_strands_enabled() -> bool {
    std::env::var_os("RAYS_PT_ANALYTIC_STRANDS").is_none()
        && ogpu_core::impl_::backend().is_ok_and(|backend| matches!(backend.as_str(), "metal" | "vulkan"))
}

fn strand_prototypes(device: &Device, o: &mut OwnedResources, sides: &[u8]) -> Result<(Vec<Accel>, Vec<Buffer>), String> {
    let mut structures = Vec::new();
    let mut buffers = Vec::new();
    for &sides in sides {
        let cylinder = rays::mesh::view::strand_cylinder(usize::from(sides));
        let mesh = rays::mesh::view::packed_view(&cylinder).map_err(|e| format!("strand cylinder: {e:?}"))?;
        let mut bytes = vec![0; mesh.indices.len() * 12];
        for (corner, &vertex) in mesh.indices.iter().enumerate() {
            let vertex = vertex as usize;
            for (axis, values) in [&mesh.vertices.x, &mesh.vertices.y, &mesh.vertices.z].into_iter().enumerate() {
                put_f32(&mut bytes, 12 * corner + 4 * axis, values[vertex]);
            }
        }
        let vertices = owned(device, o, &bytes, "pathtracer-strand-prototype")?;
        structures.push(accel(device, o, AccelDescriptor::Blas { geometries: vec![Geometry::Triangles {
            vertices: vertices.clone(), offset: 0, length: bytes.len() as i64,
            vertex_stride: 12, vertex_count: mesh.indices.len() as i64,
        }] })?);
        buffers.push(vertices);
    }
    Ok((structures, buffers))
}

fn strand_instances(input: Buffer, count: i64, structures: Vec<Accel>) -> AccelDescriptor {
    AccelDescriptor::TlasOf { instances: input, offset: 0, instance_count: count,
        kind: instance_kind(), structures, motion_transforms: None }
}

fn host_triangle_strands(device: &Device, o: &mut OwnedResources, mesh: &mesh_data::MeshData) -> Result<(Accel, Vec<Buffer>, Vec<Accel>), String> {
    use rays_math::vec3;
    let e = &mesh.extras;
    let count = e.segments as usize;
    let mut sides: Vec<_> = (0..count).map(|k| strand_sides(mesh, k)).collect();
    sides.sort_unstable();
    sides.dedup();
    let (structures, mut buffers) = strand_prototypes(device, o, &sides)?;
    let mut records = Vec::with_capacity(count);
    for segment in 0..count {
        let first = i32_at(&e.indices, 4 * segment) as usize;
        let point = |p| vec3::create(f32_at(&e.points, 12 * p), f32_at(&e.points, 12 * p + 4), f32_at(&e.points, 12 * p + 8));
        let (a, end) = (point(first), point(first + 1));
        let mut axis = vec3::sub(end, a);
        let mut radius = f32_at(&e.radii, 4 * first);
        let mut center = vec3::scale(vec3::add(a, end), 0.5);
        let length = vec3::length(axis);
        let valid = length.is_finite() && length > 0. && radius > 0.;
        if !valid {
            axis = vec3::unit_y();
            radius = 1.;
            center = vec3::scale(axis, 0.);
        }
        let y = vec3::normalize(axis);
        let reference = if y.z.abs() < 0.9 { vec3::unit_z() } else { vec3::unit_x() };
        let x = vec3::normalize(vec3::cross(y, reference));
        let z = vec3::cross(x, y);
        let transform = vec![radius*x.x, axis.x, radius*z.x, center.x,
                             radius*x.y, axis.y, radius*z.y, center.y,
                             radius*x.z, axis.z, radius*z.z, center.z];
        let structure_index = sides.binary_search(&strand_sides(mesh, segment)).expect("cylinder prototype") as i64;
        records.push(b::InstanceRecord { instance: b::Instance { transform, mask: if valid { 255 } else { 0 }, structure_index }, user_id: 0 });
    }
    let bytes = if instance_kind() == b::InstanceKind::UserIdInstances {
        b::pack_instance_records(device, &records).map_err(gpu_err)?
    } else {
        let mut bytes = Vec::with_capacity(count * 64);
        for r in records {
            bytes.extend(r.instance.transform.iter().flat_map(|&f| (f as f32).to_le_bytes()));
            for word in [0, r.instance.mask, 0, r.instance.structure_index] {
                bytes.extend_from_slice(&(word as u32).to_le_bytes());
            }
        }
        bytes
    };
    let input = owned(device, o, &bytes, "pathtracer-strand-instances")?;
    let structure = accel(device, o, strand_instances(input.clone(), e.segments, structures.clone()))?;
    buffers.push(input);
    Ok((structure, buffers, structures))
}

pub(crate) fn refit_device_strands(queue: &Queue, gpu: &GpuMesh, mesh: &mesh_data::MeshData, materials: &[u8], source: &Buffer, pipeline: &b::Pipeline, profile: bool) -> Result<bool, String> {
    let (Some(saved), Some((structure, inputs))) = (&gpu.device_strand_refit, &gpu.curves) else { return Ok(false) };
    let sides = if gpu.shape.curve_method == Curves::TriangleInstances { strand_sides(mesh, 0) } else { 0 };
    if sides != saved.triangle_sides || (sides > 0) != (mesh_shape(mesh).curve_method == Curves::Cylinder && triangle_strands_enabled())
        || saved.keys.iter().zip(strand_refit_keys(mesh, materials)).any(|(old, new)| old.as_slice() != new) {
        return Ok(false);
    }
    let receipt = strand_pack_dispatch(queue, pipeline, [source, &saved.edges, &gpu.tables.strands, &inputs[0]], mesh.extras.segments, sides, Some((structure, saved)))?;
    wait(queue, receipt)?;
    if profile && let Some(seconds) = b::gpu_duration(queue, receipt) {
        eprintln!("pathtracer pass=refit_strands gpu_ms={:.4}", seconds * 1000.);
    }
    Ok(true)
}

fn pack_device_strands(device: &Device, queue: &Queue, o: &mut OwnedResources, mesh: &mesh_data::MeshData, materials: &[u8], source: &Buffer, pipeline: &b::Pipeline, native: bool, triangle_sides: u8, profile: bool) -> Result<(Accel, Vec<Buffer>, Vec<Accel>, Option<DeviceStrandRefit>), String> {
    let extras = &mesh.extras;
    let count = extras.segments;
    let strands = extras.device_strands.as_ref().expect("device strands");
    let local = |label, bytes| buffer(Memory::DeviceLocal, vec![BufferUsage::Storage], device, label, bytes);
    let table = local("pathtracer-lisp-strands", count * 32)?;
    o.strand_table = Some(table.clone());
    let stride = if triangle_sides > 0 {
        if instance_kind() == b::InstanceKind::UserIdInstances { 68 } else { 64 }
    } else if native { 32 } else { 24 };
    let input_size = count * stride;
    let input = buffer(if profile && !native && triangle_sides == 0 { Memory::Shared } else { Memory::DeviceLocal }, vec![BufferUsage::Storage], device, "pathtracer-strand-input", input_size)?;
    o.buffers.push(input.clone());
    let edges = owned(device, o, &strands.edges, "pathtracer-strand-edges")?;
    let receipt = strand_pack_dispatch(queue, pipeline, [source, &edges, &table, &input], count, triangle_sides.max(u8::from(native)), None)?;
    wait(queue, receipt)?;
    if profile && let Some(seconds) = b::gpu_duration(queue, receipt) {
        eprintln!("pathtracer pass=pack_strands gpu_ms={:.4}", seconds * 1000.);
    }
    if profile && !native && triangle_sides == 0 {
        let boxes = b::read_buffer(&input, 0, input_size).map_err(gpu_err)?;
        let mut volume = 0.;
        let mut overlap = 0.;
        let mut neighbors = 0;
        let mut previous: Option<([f64; 3], [f64; 3], f64, &[u8])> = None;
        for (bounds, edge) in boxes.chunks_exact(24).zip(strands.edges.chunks_exact(16)) {
            let get = |i: usize| f32::from_le_bytes(bounds[4 * i..4 * i + 4].try_into().unwrap()) as f64;
            let lo = [get(0), get(1), get(2)];
            let hi = [get(3), get(4), get(5)];
            let size: f64 = (0..3).map(|i| hi[i] - lo[i]).product();
            volume += size;
            if let Some((plo, phi, psize, end)) = previous && end == &edge[..4] {
                let shared: f64 = (0..3).map(|i| (hi[i].min(phi[i]) - lo[i].max(plo[i])).max(0.)).product();
                overlap += shared / (size + psize - shared);
                neighbors += 1;
            }
            previous = Some((lo, hi, size, &edge[4..8]));
        }
        eprintln!("pathtracer segment_mean_aabb_volume={:.8e} segment_neighbor_mean_iou={:.6} segment_neighbor_pairs={neighbors}", volume / count as f64, overlap / f64::from(neighbors.max(1)));
    }
    let mut inputs = vec![input.clone()];
    let keyframe = |offset| b::Keyframe { buffer: input.clone(), offset };
    let mut prototypes = vec![];
    let descriptor = if triangle_sides > 0 {
        let (structures, buffers) = strand_prototypes(device, o, &[triangle_sides])?;
        inputs.extend(buffers);
        prototypes = structures;
        strand_instances(input, count, prototypes.clone())
    } else {
        let geometry = if native {
            let indices = owned(device, o, &extras.indices, "pathtracer-strand-indices")?;
            inputs.push(indices.clone());
            Geometry::Curves {
                control_points: vec![keyframe(0)],
                control_stride: 12,
                control_point_count: extras.point_count,
                radii: vec![keyframe(count * 24)],
                radius_stride: 4,
                indices,
                index_offset: 0,
                segment_count: count,
                control_points_per_segment: 2,
                curve_type: b::CurveType::RoundCurve,
                basis: b::CurveBasis::LinearBasis,
                caps: b::CurveCaps::SphereCaps,
            }
        } else {
            Geometry::BoundingBoxes { boxes: vec![keyframe(0)], stride: 24, count, options: b::DEFAULT_GEOMETRY_OPTIONS }
        };
        AccelDescriptor::Blas { geometries: vec![geometry] }
    };
    let refittable = !native && b::capabilities(device).ray_tracing_refit;
    let structure = b::create_accel(device, descriptor.clone(), refittable).map_err(gpu_err)?;
    o.structures.push(structure.clone());
    let refit = if refittable {
        let scratch = local("pathtracer-strand-refit-scratch", b::accel_sizes(&structure).refit_scratch_size)?;
        o.buffers.push(scratch.clone());
        Some(DeviceStrandRefit { triangle_sides, keys: strand_refit_keys(mesh, materials).map(<[u8]>::to_vec), edges, descriptor, scratch })
    } else {
        o.buffers.retain(|b| b::buffer_id(b) != b::buffer_id(&edges));
        let _ = b::destroy_buffer(&edges);
        None
    };
    Ok((structure, inputs, prototypes, refit))
}

/// Stage one of a replacement build: upload the geometry, build the primitive structure, and write its
/// compacted size, all without waiting. A reused prototype skips straight to the instance build.
#[derive(Clone, Copy)]
pub(crate) enum DeviceExtra<'a> {
    Strands(&'a Buffer, &'a b::Pipeline, bool),
    Spheres { positions: &'a Buffer, colors: &'a Buffer, pipeline: &'a b::Pipeline, sizes: &'a rays::mesh::SphereSizes, profile: bool },
}

fn pack_device_spheres(device: &Device, queue: &Queue, o: &mut OwnedResources, positions: &Buffer,
                       pipeline: &b::Pipeline, count: i64, sizes: &rays::mesh::SphereSizes, profile: bool) -> Result<(Accel, Vec<Buffer>), String> {
    let local = |label, bytes| buffer(Memory::DeviceLocal, vec![BufferUsage::Storage], device, label, bytes);
    let records = local("pathtracer-sphere-records", count * 16)?;
    o.strand_table = Some(records.clone());
    let boxes = local("pathtracer-sphere-boxes", count * 24)?;
    o.buffers.push(boxes.clone());
    let receipt = sphere_pack_dispatch(queue, pipeline, [positions, &records, &boxes], count, sizes)?;
    wait(queue, receipt)?;
    let geometry = Geometry::BoundingBoxes {
        boxes: vec![b::Keyframe { buffer: boxes.clone(), offset: 0 }],
        stride: 24, count, options: b::DEFAULT_GEOMETRY_OPTIONS,
    };
    let blas = accel(device, o, AccelDescriptor::Blas { geometries: vec![geometry] })?;
    if profile || std::env::var_os("RAYS_RENDER_PROFILE").is_some() {
        let bytes = b::accel_sizes(&blas);
        let per_point = matches!(sizes, rays::mesh::SphereSizes::PerPoint(_));
        eprintln!("pathtracer pass=pack_spheres sphere_count={count} per_point={per_point} aabb_bytes={} bvh_bytes={} scratch_bytes={} gpu_ms={:.4}",
                  count * 24, bytes.structure_size, bytes.build_scratch_size,
                  b::gpu_duration(queue, receipt).unwrap_or(0.0) * 1000.0);
    }
    Ok((blas, vec![boxes]))
}

pub(crate) fn upload_mesh_async(reuse: Option<&GpuMesh>, material_data: &[u8], device: &Device, queue: &Queue, mesh: &mesh_data::MeshData, device_extra: Option<DeviceExtra<'_>>) -> Result<MeshBuild, String> {
    let mut o = OwnedResources { buffers: vec![], structures: vec![], scratch: None, commands: None, strand_table: None };
    let result = upload_inner(&mut o, reuse, material_data, device, queue, mesh, device_extra);
    match result {
        Ok(build) => Ok(build),
        Err(e) => {
            if let Some(command) = &o.commands {
                let _ = b::abandon(command);
            }
            if let Some(work) = &o.scratch {
                let _ = b::destroy_buffer(work);
            }
            for built in &o.structures {
                let _ = b::destroy_accel(built);
            }
            for value in o.buffers.iter().chain(o.strand_table.iter()) {
                let _ = b::destroy_buffer(value);
            }
            Err(e)
        }
    }
}

fn upload_inner(o: &mut OwnedResources, reuse: Option<&GpuMesh>, material_data: &[u8], device: &Device, queue: &Queue, mesh: &mesh_data::MeshData, device_extra: Option<DeviceExtra<'_>>) -> Result<MeshBuild, String> {
    let midpoint;
    let mesh = if mesh_shape(mesh).motion && !b::capabilities(device).ray_tracing_motion {
        midpoint = mesh_data::shutter_midpoint(mesh)?;
        &midpoint
    } else {
        mesh
    };
    let mut shape = mesh_shape(mesh);
    let triangle_strands = shape.curve_method == Curves::Cylinder && triangle_strands_enabled();
    if triangle_strands { shape.curve_method = Curves::TriangleInstances; }
    let extras = &mesh.extras;
    let capabilities = b::capabilities(device);
    // Ribbons share a procedural acceleration structure with tubes in mixed scenes.
    let native_curves = shape.curves && capabilities.ray_tracing_curves && shape.curve_method == Curves::Loop;
    let extra_key = || {
        let mut bytes = [extras.sphere_bytes.as_slice(), extras.points.as_slice(), mesh.colors.as_slice()].concat();
        if shape.curves {
            for values in [&extras.indices, &extras.radii, &extras.ids] {
                bytes.extend_from_slice(&values.len().to_le_bytes());
                bytes.extend_from_slice(values);
            }
            for material in &mesh.materials {
                bytes.extend([match material.strand_method {
                    Some(StrandMethod::Ribbon) => 1,
                    Some(StrandMethod::Instanced) => 2,
                    _ => 0,
                }, material.strand_sides]);
            }
        }
        bytes
    };
    let reused: Option<(&GpuMesh, Accel)> = match (reuse, &mesh.instances) {
        (Some(gpu), Some(_)) if mesh.scene.is_none() && gpu.shape.curve_method == shape.curve_method && gpu.shape.curves == shape.curves => match (&gpu.prototype_key, &gpu.primitive) {
            (Some((positions, normals, ids, materials, key)), Some(primitive))
                if *positions == mesh.positions && *normals == mesh.normals && *ids == mesh.ids && materials.as_slice() == material_data && *key == extra_key() =>
            {
                Some((gpu, primitive.clone()))
            }
            _ => None,
        },
        _ => None,
    };
    let mut device_strand_refit = None;
    let mut strand_blas = reused.as_ref().map(|(gpu, _)| gpu.strand_blas.clone()).unwrap_or_default();
    let (positions, normals, colors, materials, curves, primitive, scene_blas, build_primitive) = match &reused {
        Some((gpu, primitive)) => (gpu.positions.clone(), gpu.normals.clone(), gpu.colors.clone(), gpu.materials.clone(), gpu.curves.clone(), primitive.clone(), vec![], false),
        None => {
            let positions = owned(device, o, &mesh.positions, "pathtracer-positions")?;
            let normals = owned(device, o, &mesh.normals, "pathtracer-normals")?;
            let colors = owned(device, o, if mesh.colors.is_empty() { &[0u8; 12] } else { mesh.colors.as_slice() }, "pathtracer-colors")?;
            let materials = owned(device, o, material_data, "pathtracer-materials")?;
            let curves = if !shape.curves {
                None
            } else if let Some(DeviceExtra::Spheres { positions, pipeline, sizes, profile, .. }) = device_extra {
                Some(pack_device_spheres(device, queue, o, positions, pipeline, extras.segments, sizes, profile)?)
            } else if let Some(DeviceExtra::Strands(source, pipeline, profile)) = device_extra {
                let sides = if triangle_strands { strand_sides(mesh, 0) } else { 0 };
                let (structure, inputs, prototypes, refit) = pack_device_strands(device, queue, o, mesh, material_data, source, pipeline, native_curves, sides, profile)?;
                strand_blas = prototypes;
                device_strand_refit = refit;
                Some((structure, inputs))
            } else if triangle_strands {
                let (structure, buffers, prototypes) = host_triangle_strands(device, o, mesh)?;
                strand_blas = prototypes;
                Some((structure, buffers))
            } else if !native_curves {
                // capsule candidates: one box per segment, the kernel resolves each against the strand records
                let value = |bytes: &[u8], at: usize| f32::from_le_bytes(bytes[at..at + 4].try_into().unwrap()) as f64;
                let segments = extras.segments as usize;
                let mut boxes = vec![0u8; segments * 24];
                for segment in 0..segments {
                    let first = i32::from_le_bytes(extras.indices[4 * segment..4 * segment + 4].try_into().unwrap()) as usize;
                    let radius = value(&extras.radii, 4 * first).abs().max(value(&extras.radii, 4 * (first + 1)).abs());
                    let at = segment * 4;
                    let material = i32::from_le_bytes(extras.ids[at..at + 4].try_into().unwrap()) as usize;
                    let flat_ends = matches!(mesh.materials[material].strand_method, Some(StrandMethod::Ribbon | StrandMethod::Instanced));
                    let point = |p| std::array::from_fn(|axis| value(&extras.points, 12 * p + 4 * axis));
                    let (lo, hi) = strand_bounds(point(first), point(first + 1), radius, flat_ends);
                    for axis in 0..3 {
                        put_f32(&mut boxes, segment * 24 + axis * 4, lo[axis]);
                        put_f32(&mut boxes, segment * 24 + 12 + axis * 4, hi[axis]);
                    }
                }
                let boxes = owned(device, o, &boxes, "pathtracer-strand-boxes")?;
                let curves = accel(
                    device,
                    o,
                    AccelDescriptor::Blas { geometries: vec![Geometry::BoundingBoxes { boxes: vec![b::Keyframe { buffer: boxes.clone(), offset: 0 }], stride: 24, count: extras.segments, options: b::DEFAULT_GEOMETRY_OPTIONS }] },
                )?;
                Some((curves, vec![boxes]))
            } else {
                let points = owned(device, o, &extras.points, "pathtracer-strand-points")?;
                let radii = owned(device, o, &extras.radii, "pathtracer-strand-radii")?;
                let indices = owned(device, o, &extras.indices, "pathtracer-strand-indices")?;
                let curves = accel(
                    device,
                    o,
                    AccelDescriptor::Blas {
                        geometries: vec![Geometry::Curves {
                            control_points: vec![b::Keyframe { buffer: points.clone(), offset: 0 }],
                            control_stride: 12,
                            control_point_count: extras.point_count,
                            radii: vec![b::Keyframe { buffer: radii.clone(), offset: 0 }],
                            radius_stride: 4,
                            indices: indices.clone(),
                            index_offset: 0,
                            segment_count: extras.segments,
                            control_points_per_segment: 2,
                            curve_type: b::CurveType::RoundCurve,
                            basis: b::CurveBasis::LinearBasis,
                            caps: b::CurveCaps::SphereCaps,
                        }],
                    },
                )?;
                Some((curves, vec![points, radii, indices]))
            };
            let triangles = |mesh_data::Part::TrianglePart(first, vertex_count): mesh_data::Part| Geometry::Triangles {
                vertices: positions.clone(),
                offset: first * 12,
                length: vertex_count * 12,
                vertex_stride: 12,
                vertex_count,
            };
            let parts: Vec<mesh_data::Part> = match &mesh.scene {
                Some(layout) => layout.parts.clone(),
                None => vec![mesh_data::Part::TrianglePart(0, mesh.positions.len() as i64 / 12)],
            };
            let mut blas = Vec::new();
            for part in parts {
                blas.push(accel(device, o, AccelDescriptor::Blas { geometries: vec![triangles(part)] })?);
            }
            let primitive = blas[0].clone();
            (positions, normals, colors, materials, curves, primitive, if mesh.scene.is_none() { vec![] } else { blas }, true)
        }
    };
    let (instance_buffer, motion_buffer) = match &mesh.instances {
        None => (None, None),
        Some(instances) => {
            let motion_buffer = match &instances.motion_transforms {
                None => None,
                Some(keyframes) => {
                    let packed = b::pack_transforms(keyframes).map_err(gpu_err)?;
                    Some(owned(device, o, &packed, "pathtracer-motion")?)
                }
            };
            let packed = match &instances.motion_transforms {
                None => b::pack_instance_records(device, &instances.records).map_err(gpu_err)?,
                Some(_) => {
                    let list: Vec<b::MotionInstance> = instances
                        .records
                        .iter()
                        .enumerate()
                        .map(|(index, record)| b::MotionInstance {
                            record: record.clone(),
                            transforms_start: 2 * index as i64,
                            transforms_count: 2,
                            start_time: 0.,
                            end_time: 1.,
                            start_border: b::Border::Clamp,
                            end_border: b::Border::Clamp,
                        })
                        .collect();
                    b::pack_motion_instances(device, &list).map_err(gpu_err)?
                }
            };
            let instance_buffer = owned(device, o, &packed, "pathtracer-instances")?;
            (Some(instance_buffer), motion_buffer)
        }
    };
    let tables = upload_tables(material_data, device, mesh, o.strand_table.as_ref(), triangle_strands)?;
    o.strand_table = None;
    o.buffers.extend(table_buffers(&tables));
    // Scene BLASes build side by side, each in its own 256-byte-aligned slice of one scratch buffer.
    let mut scratch_offsets = Vec::new();
    let mut offset = 0i64;
    for blas in &scene_blas {
        let size = b::accel_sizes(blas).build_scratch_size;
        scratch_offsets.push(offset);
        offset += (size + 255) / 256 * 256;
    }
    let work = buffer(
        Memory::DeviceLocal,
        vec![BufferUsage::Storage],
        device,
        "pathtracer-scratch",
        if !scene_blas.is_empty() {
            scene_blas.iter().fold(1024, |total, blas| total + (b::accel_sizes(blas).build_scratch_size + 255) / 256 * 256)
        } else {
            1024.max(2 * b::accel_sizes(&primitive).build_scratch_size)
        },
    )?;
    o.scratch = Some(work.clone());
    let gpu_mesh_ = GpuMesh {
        device: None,
        positions,
        normals,
        colors,
        sphere_colors: match device_extra {
            Some(DeviceExtra::Spheres { colors, .. }) =>
                mesh.extras.device_spheres.as_ref().map(|source| (colors.clone(), source.clone())),
            _ => None,
        },
        materials,
        curves: curves.clone(),
        device_strand_refit,
        strand_blas: strand_blas.clone(),
        native_curves: match &reused {
            Some((gpu, _)) => gpu.native_curves,
            None => native_curves,
        },
        prototypes: reused.as_ref().and_then(|(gpu, _)| gpu.prototypes.clone()),
        structure: primitive.clone(),
        primitive: None,
        instance_buffer,
        motion_buffer,
        prototype_key: match &mesh.instances {
            Some(_) if mesh.scene.is_none() => Some((mesh.positions.clone(), mesh.normals.clone(), mesh.ids.clone(), material_data.to_vec(), extra_key())),
            _ => None,
        },
        scene_blas: scene_blas.clone(),
        scene_unpacked: 0,
        tables,
        owns_prototype: reused.is_none(),
        shape,
    };
    let instance_count = mesh.instances.as_ref().map(|i| i.records.len() as i64).unwrap_or(0);
    let building = |gpu: GpuMesh, extra_scratch: Option<Buffer>, size_buffer: Option<Buffer>, receipt: Receipt| MeshBuild {
        gpu,
        scratch: work.clone(),
        extra_scratch,
        size_buffer,
        uncompacted: None,
        uncompacted_scene: vec![],
        stage: Stage::Building(receipt),
        instance_count,
        instances_built: false,
        proto_scratch: None,
    };
    let curve_scratch = match curves.as_ref().filter(|_| build_primitive) {
        None => None,
        Some((c, _)) => {
            let size = strand_blas.iter().chain(std::iter::once(c)).map(|a| b::accel_sizes(a).build_scratch_size).max().unwrap();
            let scratch = buffer(Memory::DeviceLocal, vec![BufferUsage::Storage], device, "pathtracer-curve-scratch", size)?;
            o.buffers.push(scratch.clone());
            Some(scratch)
        }
    };
    let build_curves = |encoder: &b::AccelEncoder, scratch: &Buffer, structure: &Accel| -> Result<(), String> {
        for prototype in &strand_blas { b::build_accel(encoder, prototype, scratch, None).map_err(gpu_err)?; }
        b::build_accel(encoder, structure, scratch, None).map_err(gpu_err)
    };
    if !scene_blas.is_empty() {
        // each writes its compacted size, read once they are built
        let size_buffer = buffer(Memory::Shared, vec![BufferUsage::Storage, BufferUsage::CopySrc], device, "pathtracer-compacted-sizes", 8 * scene_blas.len() as i64)?;
        o.buffers.push(size_buffer.clone());
        let command = b::begin_commands(queue).map_err(gpu_err)?;
        o.commands = Some(command.clone());
        let encoder = b::accel_encoder(&command).map_err(gpu_err)?;
        if let (Some((c, _)), Some(scratch)) = (&curves, &curve_scratch) { build_curves(&encoder, scratch, c)?; }
        for (blas, offset) in scene_blas.iter().zip(&scratch_offsets) {
            b::build_accel(&encoder, blas, &work, Some(*offset)).map_err(gpu_err)?;
        }
        for (index, blas) in scene_blas.iter().enumerate() {
            b::write_compacted_size(&encoder, blas, &size_buffer, Some(8 * index as i64)).map_err(gpu_err)?;
        }
        b::end_accel(&encoder).map_err(gpu_err)?;
        let receipt = b::commit(&command).map_err(gpu_err)?;
        Ok(building(gpu_mesh_, curve_scratch, Some(size_buffer), receipt))
    } else if build_primitive {
        let size_buffer = buffer(Memory::Shared, vec![BufferUsage::Storage, BufferUsage::CopySrc], device, "pathtracer-compacted-size", 8)?;
        o.buffers.push(size_buffer.clone());
        let command = b::begin_commands(queue).map_err(gpu_err)?;
        o.commands = Some(command.clone());
        let receipt = (|| -> Result<Receipt, String> {
            let encoder = b::accel_encoder(&command).map_err(gpu_err)?;
            if let (Some((c, _)), Some(scratch)) = (&curves, &curve_scratch) {
                build_curves(&encoder, scratch, c)?;
            }
            b::build_accel(&encoder, &primitive, &work, None).map_err(gpu_err)?;
            b::write_compacted_size(&encoder, &primitive, &size_buffer, None).map_err(gpu_err)?;
            b::end_accel(&encoder).map_err(gpu_err)?;
            b::commit(&command).map_err(gpu_err)
        })()?;
        Ok(building(gpu_mesh_, curve_scratch, Some(size_buffer), receipt))
    } else {
        // A reused compacted prototype only needs its instance structure.
        let mut build = MeshBuild {
            gpu: GpuMesh { primitive: Some(primitive), ..gpu_mesh_ },
            scratch: work.clone(),
            extra_scratch: None,
            size_buffer: None,
            uncompacted: None,
            uncompacted_scene: vec![],
            stage: Stage::Ready,
            instance_count,
            instances_built: false,
            proto_scratch: None,
        };
        submit_instances(device, queue, &mut build)?;
        Ok(build)
    }
}

/// Polling a later epoch retires earlier ones, so a wait on an already completed receipt is a no-op
/// rather than an invalid-epoch error.
pub fn wait(queue: &Queue, receipt: Receipt) -> Result<(), String> {
    if b::completed_epoch(queue) >= receipt.epoch { Ok(()) } else { b::complete_through(queue, receipt.epoch).map_err(gpu_err) }
}

/// The scene's structures are built: compact them, then build the instances over the compacted ones.
pub fn compact_scene(device: &Device, queue: &Queue, build: &mut MeshBuild) -> Result<(), String> {
    let size_bytes = match &build.size_buffer {
        Some(size_buffer) => b::read_buffer(size_buffer, 0, 8 * build.gpu.scene_blas.len() as i64).map_err(gpu_err)?,
        None => return Err("path tracer build lost its compacted sizes".to_string()),
    };
    let built = build.gpu.scene_blas.clone();
    let mut made: Vec<Accel> = Vec::new();
    for (index, template) in built.iter().enumerate() {
        let size = i64::from_le_bytes(size_bytes[8 * index..8 * index + 8].try_into().unwrap());
        match b::create_accel(device, AccelDescriptor::Sized { size, template: template.clone() }, false) {
            Ok(compacted) => made.push(compacted),
            Err(e) => {
                for blas in &made {
                    let _ = b::destroy_accel(blas);
                }
                return Err(gpu_err(e));
            }
        }
    }
    let compacted = made;
    build.uncompacted_scene = built.clone();
    build.gpu.scene_unpacked = built.iter().fold(0, |total, blas| total + b::accel_sizes(blas).structure_size);
    build.gpu.scene_blas = compacted.clone();
    build.gpu.structure = compacted[0].clone();
    let command = b::begin_commands(queue).map_err(gpu_err)?;
    let encoded = (|| -> Result<Receipt, String> {
        let encoder = b::accel_encoder(&command).map_err(gpu_err)?;
        for (src, dst) in built.iter().zip(&compacted) {
            b::compact_accel(&encoder, src, dst).map_err(gpu_err)?;
        }
        b::end_accel(&encoder).map_err(gpu_err)?;
        encode_instances(device, build, &command)?;
        b::commit(&command).map_err(gpu_err)
    })();
    match encoded {
        Ok(receipt) => {
            build.stage = Stage::Compacting(receipt);
            Ok(())
        }
        Err(e) => {
            let _ = b::abandon(&command);
            Err(e)
        }
    }
}

pub fn advance_build(device: &Device, queue: &Queue, build: &mut MeshBuild) -> Result<(), String> {
    match build.stage {
        Stage::Ready => Ok(()),
        Stage::Building(_) if !build.gpu.scene_blas.is_empty() => compact_scene(device, queue, build),
        Stage::Building(_) => {
            let uncompacted = build.gpu.structure.clone();
            let size_bytes = match &build.size_buffer {
                Some(size_buffer) => b::read_buffer(size_buffer, 0, 8).map_err(gpu_err)?,
                None => return Err("path tracer build lost its compacted size".to_string()),
            };
            let size = i64::from_le_bytes(size_bytes[0..8].try_into().unwrap());
            let compacted = b::create_accel(device, AccelDescriptor::Sized { size, template: uncompacted.clone() }, false).map_err(gpu_err)?;
            build.uncompacted = Some(uncompacted.clone());
            build.gpu.structure = compacted.clone();
            if build.instance_count > 0 {
                build.gpu.primitive = Some(compacted.clone());
            }
            let command = b::begin_commands(queue).map_err(gpu_err)?;
            let encoded = (|| -> Result<Receipt, String> {
                let encoder = b::accel_encoder(&command).map_err(gpu_err)?;
                b::compact_accel(&encoder, &uncompacted, &compacted).map_err(gpu_err)?;
                b::end_accel(&encoder).map_err(gpu_err)?;
                encode_instances(device, build, &command)?;
                b::commit(&command).map_err(gpu_err)
            })();
            match encoded {
                Ok(receipt) => {
                    build.stage = Stage::Compacting(receipt);
                    Ok(())
                }
                Err(e) => {
                    let _ = b::abandon(&command);
                    Err(e)
                }
            }
        }
        Stage::Compacting(_) => {
            if let Some(structure) = build.uncompacted.take() {
                let _ = b::destroy_accel(&structure);
            }
            for structure in build.uncompacted_scene.drain(..) {
                let _ = b::destroy_accel(&structure);
            }
            if let Some(size_buffer) = build.size_buffer.take() {
                let _ = b::destroy_buffer(&size_buffer);
            }
            build.stage = Stage::Ready;
            Ok(())
        }
    }
}

pub fn finish_build(device: &Device, queue: &Queue, mut build: MeshBuild) -> Result<GpuMesh, String> {
    let finished = (|| -> Result<(), String> {
        loop {
            match build.stage {
                Stage::Ready => return Ok(()),
                Stage::Building(receipt) | Stage::Compacting(receipt) => {
                    wait(queue, receipt)?;
                    advance_build(device, queue, &mut build)?;
                }
            }
        }
    })();
    let _ = b::destroy_buffer(&build.scratch);
    if let Some(extra) = &build.extra_scratch {
        let _ = b::destroy_buffer(extra);
    }
    if let Some(extra) = &build.proto_scratch {
        let _ = b::destroy_buffer(extra);
    }
    match finished {
        Ok(()) => Ok(build.gpu),
        Err(e) => {
            if let Some(structure) = &build.uncompacted {
                let _ = b::destroy_accel(structure);
            }
            for structure in &build.uncompacted_scene {
                let _ = b::destroy_accel(structure);
            }
            if let Some(size_buffer) = &build.size_buffer {
                let _ = b::destroy_buffer(size_buffer);
            }
            destroy_gpu(&build.gpu);
            Err(e)
        }
    }
}

pub fn discard_build(queue: &Queue, build: &MeshBuild) {
    match build.stage {
        Stage::Ready => {}
        Stage::Building(receipt) | Stage::Compacting(receipt) => {
            let _ = wait(queue, receipt);
        }
    }
    let _ = b::destroy_buffer(&build.scratch);
    if let Some(extra) = &build.extra_scratch {
        let _ = b::destroy_buffer(extra);
    }
    if let Some(extra) = &build.proto_scratch {
        let _ = b::destroy_buffer(extra);
    }
    if let Some(structure) = &build.uncompacted {
        let _ = b::destroy_accel(structure);
    }
    for structure in &build.uncompacted_scene {
        let _ = b::destroy_accel(structure);
    }
    if let Some(size_buffer) = &build.size_buffer {
        let _ = b::destroy_buffer(size_buffer);
    }
    destroy_gpu(&build.gpu);
}
