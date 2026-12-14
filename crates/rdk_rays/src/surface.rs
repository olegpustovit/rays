//! Prepared surfaces share converted material meshes and explode whole pieces before material splitting. Conversion errors stay typed; last_topology keys by topology data ID.
use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;
use std::sync::{Arc, Mutex};

use rays::material;
use rays::mesh;
use rays::scene3::{self as d3, Cull};
use rays_math::{color, mat4};
use rdk_core::attribute::{self, Owner, Storage};
use rdk_core::topology::PrimitiveKind;
use rdk_core::{error, geometry, packed, topology, topology_remap};
use rdk_ops::triangulate;

use crate::geometry_view;
use crate::packed_pieces::{self, Explosion};
use crate::rays_mesh;

/// [`Preview::Device`]: resident positions, normals/colours and optional topology, bound on the
/// initial domain.
pub enum Preview {
    Pieces(packed_pieces::T),
    Mesh(mesh::Mesh),
    Device(geometry::T),
    DeviceLines(geometry::T, Arc<Vec<u32>>, Option<Vec<f64>>),
    Mixed(Box<[T; 2]>),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ConversionError(pub String);

pub struct T {
    preview: Preview,
    transforms: Option<Vec<mat4::T>>,
    batches: Vec<(material::Material, Vec<i64>)>,
    host_reason: Option<String>,
    /// the device mesh last bound, reused while the display names the same registration
    device_copy: RefCell<Option<(String, mesh::Mesh)>>,
    /// the host mesh of a device preview the device declined: one per surface, so drawing it again
    /// names the renderer's cached copy rather than converting and uploading anew
    host_copy: RefCell<Option<mesh::Mesh>>,
}

/// What a successful device borrow reports: the key, whether N is bound, the device triangle index
/// count if any, the colour component width (0, 3 or 4), optional resident sphere sizes,
/// and the binding the mesh keeps alive.
pub type DeviceBinding = (String, bool, Option<i64>, i64, Option<mesh::SphereSizes>, Rc<dyn Fn()>);

fn has_sphere_sizes(g: &geometry::T) -> bool {
    geometry::find_attribute(Owner::Detail, "sphere_radius", g).is_some()
        || geometry::find_attribute(Owner::Point, "sphere_radii", g).is_some()
}

fn text(e: error::T) -> String {
    error::to_string(&e)
}

// Whether every primitive is a triangle, the last topology's answer kept: a deforming mesh's
// frames share their topology.
static LAST_TOPOLOGY: Mutex<Option<(i64, bool)>> = Mutex::new(None);

fn triangles(topo: &topology::T) -> bool {
    let id = topology::data_id(topo);
    let mut last = LAST_TOPOLOGY.lock().expect("last topology");
    if let Some((known, answer)) = *last {
        if known == id {
            return answer;
        }
    }
    let answer = topology::all_triangles(topo).unwrap_or(false);
    *last = Some((id, answer));
    answer
}

fn device_color(g: &geometry::T) -> bool {
    match geometry::find_attribute(Owner::Point, "Cd", g) {
        None => true,
        Some(a) => attribute::resident(&a) && ["float3", "float4"].contains(&attribute::kind_name(&a)),
    }
}

// Point Cd stays with P/N on device. Resident polygon topology is offered to the checked index
// kernel; unsupported layouts take the host bridge.
fn device_refusal(g: &geometry::T) -> Option<String> {
    let topo = geometry::topology(g);
    if !packed::float3::resident(geometry::positions(g)) {
        Some("Positions are on the CPU.".to_owned())
    } else if geometry::point_count(g) == 0 {
        Some("Geometry is empty.".to_owned())
    } else if geometry::find_attribute(Owner::Point, "N", g).is_some_and(|n| !(attribute::resident(&n) && attribute::kind_name(&n) == "float3")) {
        Some("Point normals are not a resident float3 stream.".to_owned())
    } else if !device_color(g) {
        Some("Point colours are not a resident float3/float4 stream.".to_owned())
    } else if geometry::primitive_count(g) != 0
        && if topology::resident(topo) && geometry::find_attribute(Owner::Point, "width", g).is_none() {
            topology::holder(topo).is_none() || geometry::find_attribute(Owner::Point, "N", g).is_none()
        } else {
            !triangles(topo)
        }
    {
        Some("Topology requires the host bridge (resident polygons also require point normals).".to_owned())
    } else {
        [
            (Owner::Point, "uv"),
            (Owner::Vertex, "N"),
            (Owner::Vertex, "Cd"),
            (Owner::Vertex, "uv"),
            (Owner::Primitive, "Cd"),
            (Owner::Primitive, "piece"),
            (Owner::Primitive, "material_color"),
            (Owner::Primitive, "material_roughness"),
            (Owner::Primitive, "material_emission"),
            (Owner::Primitive, "material_round"),
            (Owner::Primitive, "material_strand_reference"),
        ]
        .iter()
        .find_map(|(owner, name)| geometry::find_attribute(*owner, name, g).map(|_| format!("Attribute {name} requires the host bridge.")))
    }
}

pub fn of_geometry(instances: Option<Vec<mat4::T>>, g: &geometry::T) -> Result<T, String> {
    match device_refusal(g) {
        None => Ok(T {
            preview: Preview::Device(g.clone()),
            transforms: instances,
            batches: Vec::new(),
            host_reason: None,
            device_copy: RefCell::new(None),
            host_copy: RefCell::new(None),
        }),
        Some(reason) if has_sphere_sizes(g) =>
            Err(format!("Particle spheres need resident point geometry: {reason}")),
        Some(reason) => of_host(instances, reason, g),
    }
}

/// A primitive-owned storage the material channels read, or `None` when absent.
fn primitive_storage(g: &geometry::T, name: &str) -> Option<Storage> {
    geometry::find_attribute(Owner::Primitive, name, g).map(|a| attribute::view::storage(&a).cloned().expect("attribute storage"))
}

fn valid(x: f64) -> bool {
    x.is_finite() && (0.0..=1.0).contains(&x)
}

fn valid_tuple(a: &Option<packed::float4::T>) -> bool {
    a.as_ref().is_none_or(|a| {
        let v = packed::float4::view::view(a);
        v.x.iter().all(|x| valid(*x)) && v.y.iter().all(|x| valid(*x)) && v.z.iter().all(|x| valid(*x))
    })
}

/// Numeric cache keys normalize 0 and -0 to the same value.
fn key_bits(values: [f64; 8]) -> [u64; 8] {
    values.map(|v| (v + 0.0).to_bits())
}

fn of_host(instances: Option<Vec<mat4::T>>, reason: String, g: &geometry::T) -> Result<T, String> {
    let topo = geometry::topology(g);
    let triangular = triangles(topo);
    let kinds = if triangular { Vec::new() } else { rays_mesh::primitive_kinds(topo)? };
    let curves = kinds.iter().any(|kind| *kind != PrimitiveKind::Polygon);
    if curves && kinds.contains(&PrimitiveKind::Polygon) {
        let topo = topology::view::view(topo).map_err(text)?;
        let subset = |polygon| -> Result<T, String> {
            let mut offsets = vec![0];
            let (mut vertex_map, mut primitive_map, mut points, mut subset_kinds) = (Vec::new(), Vec::new(), Vec::new(), Vec::new());
            for (p, &kind) in kinds.iter().enumerate() {
                if (kind == PrimitiveKind::Polygon) == polygon {
                    let (first, last) = (topo.primitive_offsets[p], topo.primitive_offsets[p + 1]);
                    points.extend_from_slice(&topo.vertex_points[first as usize..last as usize]);
                    offsets.push(points.len() as u32);
                    vertex_map.extend((first..last).map(i64::from));
                    primitive_map.push(p as i64);
                    subset_kinds.push(kind);
                }
            }
            let subset = topology::create_owned(topo.point_count, points, offsets, subset_kinds).map_err(text)?;
            let subset = topology_remap::preserving_points(None, 16_384, &subset, &vertex_map, &primitive_map, g).map_err(text)?;
            of_host(instances.clone(), reason.clone(), &subset)
        };
        return Ok(T {
            preview: Preview::Mixed(Box::new([subset(true)?, subset(false)?])),
            transforms: None,
            batches: Vec::new(),
            host_reason: Some(reason),
            device_copy: RefCell::new(None),
            host_copy: RefCell::new(None),
        });
    }
    let needs_triangles = ["piece", "material_color", "material_roughness", "material_emission", "material_round"]
        .iter()
        .any(|name| geometry::find_attribute(Owner::Primitive, name, g).is_some());
    let g = if curves
        || !needs_triangles
        || triangular
        || geometry::primitive_count(g) == 0
    {
        g.clone()
    } else {
        triangulate::run(&triangulate::Params { cancel: None, grain: None, primitives: None }, g).map_err(text)?
    };
    // ponytail: piece explosion applies to polygons. Extend the piece layout to line indices if
    // a curve scene needs exploded pieces.
    let count = geometry::primitive_count(&g);
    let roughness = match primitive_storage(&g, "material_roughness") {
        None => None,
        Some(Storage::Float(a)) => Some(a),
        Some(_) => return Err("material_roughness must be primitive float".to_owned()),
    };
    let round = match primitive_storage(&g, "material_round") {
        None => None,
        Some(Storage::Float(a)) => Some(a),
        Some(_) => return Err("material_round must be primitive float".to_owned()),
    };
    let emission = match primitive_storage(&g, "material_emission") {
        None => None,
        Some(Storage::Float4(a)) => Some(a),
        Some(_) => return Err("material_emission must be primitive float4".to_owned()),
    };
    let color_ = match primitive_storage(&g, "material_color") {
        None => None,
        Some(Storage::Float4(a)) => Some(a),
        Some(_) => return Err("material_color must be primitive float4".to_owned()),
    };
    let strand_references = if curves {
        match primitive_storage(&g, "material_strand_reference") {
            None => None,
            Some(Storage::Text(a)) => Some(a),
            Some(_) => return Err("material_strand_reference must be primitive text".to_owned()),
        }
    } else { None };
    let has_material = roughness.is_some() || emission.is_some() || color_.is_some() || round.is_some() || strand_references.is_some();
    if !round.as_ref().is_none_or(|a| a.iter().all(|x| x.is_finite() && *x >= 0.0)) {
        return Err("material_round must be finite and non-negative".to_owned());
    }
    if !(roughness.as_ref().is_none_or(|a| a.iter().all(|x| valid(*x))) && valid_tuple(&color_) && valid_tuple(&emission)) {
        return Err("material channels must be finite and in [0,1]".to_owned());
    }
    let batches = if !has_material {
        Vec::new()
    } else {
        let mut table = HashMap::new();
        // first-appearance order of each key, with the primitives it holds
        let mut order = Vec::new();
        for primitive in 0..count {
            let at = primitive as usize;
            let rough = roughness.as_ref().map_or((2.0f64 / 34.0).sqrt(), |a| a[at]);
            let (er, eg, eb) = match &emission {
                None => (0.0, 0.0, 0.0),
                Some(a) => {
                    let (r, g, b, _) = packed::float4::get(a, primitive).map_err(text)?;
                    (r, g, b)
                }
            };
            let (r, g, b) = match &color_ {
                None => (1.0, 1.0, 1.0),
                Some(a) => {
                    let (r, g, b, _) = packed::float4::get(a, primitive).map_err(text)?;
                    (r, g, b)
                }
            };
            let round = round.as_ref().map_or(0.0, |a| a[at]);
            let key = [rough, r, g, b, er, eg, eb, round];
            let strand_reference = match strand_references.as_ref().map(|a| &a[at]).filter(|s| !s.is_empty()) {
                Some(key) => Some(std::str::from_utf8(key).ok().and_then(|s| s.parse::<i64>().ok()).filter(|id| *id >= 0)
                    .ok_or("material_strand_reference must be a nonnegative integer")?),
                None => None,
            };
            let slot = *table.entry((key_bits(key), strand_reference)).or_insert_with(|| {
                order.push((key, strand_reference, Vec::new()));
                order.len() - 1
            });
            order[slot].2.push(primitive);
        }
        let mut offsets = vec![0];
        if curves {
            for (p, kind) in kinds.iter().enumerate() {
                let size = topology::primitive_size(topo, p as i64).map_err(text)?;
                offsets.push(offsets[p] + 2 * (size - 1 + i64::from(*kind == PrimitiveKind::ClosedPolyline)));
            }
        }
        let mut batches = Vec::with_capacity(order.len());
        for ([rough, r, g, b, er, eg, eb, round], strand_reference, primitives) in order {
            let indices = primitives.into_iter().flat_map(|p| {
                if curves { offsets[p as usize]..offsets[p as usize + 1] } else { p * 3..p * 3 + 3 }
            }).collect();
            let shininess = f64::max(0.0, 2.0 / f64::max(0.0001, rough * rough) - 2.0);
            let mut material = material::create(
                Some(color::of_floats(r, g, b, 1.0)),
                None,
                None,
                Some(color::of_floats(er, eg, eb, 1.0)),
                Some(shininess),
                Some(round),
            )?;
            material.strand_reference = strand_reference;
            batches.push((material, indices));
        }
        batches
    };
    let resident_lines = curves && batches.len() <= 1 && !topology::resident(topo)
        && packed::float3::resident(geometry::positions(&g))
        && [Owner::Point, Owner::Vertex].iter().all(|owner| {
            ["N", "Cd", "uv"].iter().all(|name| geometry::find_attribute(*owner, name, &g).is_none())
        });
    let (preview, host_reason) = if resident_lines {
        let topo = topology::view::view(topo).map_err(text)?;
        let (indices, widths) = rays_mesh::curve_edges(&g, &kinds, false, &topo.vertex_points)?;
        (Preview::DeviceLines(g, Arc::new(indices), widths), None)
    } else {
        let preview = match geometry::find_attribute(Owner::Primitive, "piece", &g) {
            Some(_) if !curves && geometry::primitive_count(&g) > 0 => Preview::Pieces(packed_pieces::of_geometry("piece", &g)?),
            _ => Preview::Mesh(rays_mesh::to_mesh(&g).map_err(text)?),
        };
        (preview, Some(reason))
    };
    Ok(T {
        preview,
        transforms: instances,
        batches,
        host_reason,
        device_copy: RefCell::new(None),
        host_copy: RefCell::new(None),
    })
}

/// Why preparation selected the host bridge; `None` for a device-eligible surface. A later
/// rejected device borrow is reported by the callback's owner.
pub fn host_reason(surface: &T) -> Option<String> {
    surface.host_reason.clone()
}

// the host mesh of a device preview, reading P back
fn host(g: &geometry::T) -> Result<mesh::Mesh, String> {
    rays_mesh::to_mesh(g).map_err(text)
}

/// On the initial domain. Resident point P/N/Cd and triangle/quad topology can be drawn from the
/// device. Other attributes/layouts use the host bridge. For resident polygon topology, the device
/// callback validates and generates display indices before accepting the borrow: `device`
/// registers its buffers with the renderer. Without `device`, or when it returns `None`, the host
/// mesh is built (reading P back).
pub fn scene3_result(
    explosion: Option<&Explosion>,
    device: Option<&dyn Fn(&geometry::T) -> Option<DeviceBinding>>,
    surface: &T,
) -> Result<d3::Scene3, String> {
    let m = match &surface.preview {
        Preview::Mixed(parts) => {
            let mut nodes = Vec::new();
            for part in parts.iter() {
                nodes.extend(d3::nodes(&scene3_result(explosion, device, part)?));
            }
            return d3::create(None, None, None, None, nodes);
        }
        Preview::Mesh(m) => m.clone(),
        Preview::Pieces(pieces) => packed_pieces::mesh_for_explosion(explosion, pieces)?,
        Preview::Device(g) | Preview::DeviceLines(g, ..) => {
            let count = geometry::point_count(g);
            let lines = match &surface.preview {
                Preview::DeviceLines(_, indices, widths) => Some((indices, widths)),
                _ => None,
            };
            let mode = if lines.is_some() { mesh::Mode::Lines } else if geometry::primitive_count(g) == 0 { mesh::Mode::Points } else { mesh::Mode::Triangles };
            match device.and_then(|device| device(g)) {
                Some((key, normals, device_index_count, device_color_width, sphere_sizes, keep)) => {
                    let indices = match lines {
                        Some((indices, _)) => Some(indices.clone()),
                        None if mode == mesh::Mode::Triangles && device_index_count.is_none() => {
                            Some(topology::view::view(geometry::topology(g)).map_err(text)?.vertex_points)
                        }
                        None => None,
                    };
                    let reuse = match &*surface.device_copy.borrow() {
                        Some((bound, m)) if *bound == key => Some(m.clone()),
                        _ => None,
                    };
                    match reuse {
                        Some(m) => m,
                        None => {
                            let host_geometry = g.clone();
                            let bounds_geometry = g.clone();
                            let m = mesh::view::create_device(
                                mesh::view::DeviceArgs {
                                    mode: Some(mode),
                                    indices,
                                    device_index_count,
                                    device_color_width,
                                    host: Some(Rc::new(move || {
                                        host(&host_geometry)
                                    })),
                                    bounds: Some(Rc::new(move || geometry_view::bounds(&bounds_geometry))),
                                    derived: mode == mesh::Mode::Triangles && geometry::find_attribute(Owner::Point, "N", g).is_none(),
                                    key: key.clone(),
                                    normals,
                                    keep: Some(keep),
                                    ..Default::default()
                                },
                                count,
                            )?;
                            let m = if let Some((_, Some(widths))) = lines {
                                mesh::view::with_strand_widths(m, widths.clone())?
                            } else {
                                m
                            };
                            let m = if mode == mesh::Mode::Points {
                                if let Some(sizes) = sphere_sizes {
                                    mesh::view::with_sphere_sizes(m, sizes)?
                                } else {
                                    match geometry::find_attribute(Owner::Detail, "sphere_radius", g) {
                                        None => m,
                                        Some(a) => match attribute::view::storage(&a) {
                                            Ok(Storage::Float(values)) if values.len() == 1 =>
                                                mesh::view::with_sphere_radius(m, values[0])?,
                                            _ => return Err("sphere_radius must be a detail float".to_owned()),
                                        },
                                    }
                                }
                            } else { m };
                            *surface.device_copy.borrow_mut() = Some((key, m.clone()));
                            m
                        }
                    }
                }
                // no device to bind (another renderer, a closed runner): the host copy
                None => {
                    if has_sphere_sizes(g) {
                        return Err("Particle spheres need a registered point stream".to_owned());
                    }
                    if device.is_none() {
                        host(g)?
                    } else {
                        let kept = surface.host_copy.borrow().clone();
                        match kept {
                            Some(m) => m,
                            None => {
                                let m = host(g)?;
                                *surface.host_copy.borrow_mut() = Some(m.clone());
                                m
                            }
                        }
                    }
                }
            }
        }
    };
    // back faces are culled: a closed surface draws about half its triangles. An open one (a
    // plane, a grid) is empty from behind; its winding decides which side shows.
    let draw = |material: material::Material, m: mesh::Mesh| match &surface.transforms {
        None => d3::mesh(Some(material), None, None, Some(Cull::CullBack), None, m),
        Some(transforms) => d3::instances_array(Some(material), None, Some(Cull::CullBack), None, m, transforms),
    };
    let drawings = if surface.batches.is_empty() {
        vec![draw(material::default(), m)]
    } else if matches!(&surface.preview, Preview::DeviceLines(..)) {
        vec![draw(surface.batches[0].0.clone(), m)]
    } else {
        let view = mesh::view::packed_view(&m)?;
        let mut drawings = Vec::with_capacity(surface.batches.len());
        for (material, offsets) in &surface.batches {
            let indices: Vec<u32> = offsets.iter().map(|&o| view.indices[o as usize]).collect();
            let batch = mesh::view::create_packed_shared(
                Some(view.mode),
                Some(std::sync::Arc::new(indices)),
                view.normals.clone(),
                view.colors.clone(),
                view.tex_coords.clone(),
                view.vertices.clone(),
            )?;
            let batch = match mesh::view::strand_widths(&m) {
                None => batch,
                Some(widths) => mesh::view::with_strand_widths(batch, offsets.chunks_exact(2).map(|pair| widths[pair[0] as usize / 2]).collect())?,
            };
            drawings.push(draw(material.clone(), batch));
        }
        drawings
    };
    d3::create(None, None, None, None, drawings)
}

/// Convenience form of [`scene3_result`]: a deferred host conversion failure is a
/// [`ConversionError`].
pub fn scene3(
    explosion: Option<&Explosion>,
    device: Option<&dyn Fn(&geometry::T) -> Option<DeviceBinding>>,
    surface: &T,
) -> Result<d3::Scene3, ConversionError> {
    scene3_result(explosion, device, surface).map_err(ConversionError)
}
