//! Wavefront OBJ text to geometry: every `v` is a point, every `f` a polygon (1-based or negative
//! indices, `v`, `v/t`, `v//n` and `v/t/n` corners). Texture coordinates become the vertex Float2
//! attribute "uv" and normals the vertex Float3 "N" when any corner names one (corners without get
//! zeros). Each `g`/`o` name and each `usemtl` material becomes a primitive group, sanitized to
//! letters, digits and underscores (materials prefixed "mtl_"). Lines, curves, smoothing and
//! per-vertex colours are ignored.
use std::collections::BTreeMap;
use std::sync::Arc;

use rdk_core::error::Code;
use rdk_core::{attribute, error, geometry, group, packed, topology};

fn fail(line: usize, message: &str) -> error::T {
    error::new("file", Code::InvalidGeometry, format!("sop/file: line {line}: {message}"))
}

/// A group name from an OBJ name: unsupported characters become underscores, a leading digit gets one.
pub fn group_name(raw: &str) -> String {
    let mut name: String = raw.trim().chars().map(|c| if c.is_ascii_alphanumeric() || c == '_' { c } else { '_' }).collect();
    if name.is_empty() || name.starts_with(|c: char| c.is_ascii_digit()) {
        name.insert(0, '_');
    }
    name
}

fn numbers<const N: usize>(line: usize, parts: &mut std::str::SplitWhitespace<'_>) -> Result<[f64; N], error::T> {
    let mut out = [0.0; N];
    for slot in &mut out {
        let token = parts.next().ok_or_else(|| fail(line, "missing coordinate"))?;
        *slot = token.parse::<f64>().map_err(|_| fail(line, &format!("bad number {token:?}")))?;
        if !slot.is_finite() {
            return Err(fail(line, "non-finite coordinate"));
        }
    }
    Ok(out)
}

/// 1-based or negative (relative to the end) index into `count` entries.
fn index(line: usize, token: &str, count: usize, what: &str) -> Result<usize, error::T> {
    let raw: i64 = token.parse().map_err(|_| fail(line, &format!("bad {what} index {token:?}")))?;
    let resolved = if raw > 0 { raw - 1 } else { count as i64 + raw };
    if raw == 0 || resolved < 0 || resolved >= count as i64 {
        return Err(fail(line, &format!("{what} index {raw} is out of range (have {count})")));
    }
    Ok(resolved as usize)
}

pub fn parse(text: &str) -> Result<geometry::T, error::T> {
    let (mut px, mut py, mut pz) = (Vec::new(), Vec::new(), Vec::new());
    let mut uvs: Vec<[f64; 2]> = Vec::new();
    let mut normals: Vec<[f64; 3]> = Vec::new();
    let mut vertex_points: Vec<u32> = Vec::new();
    let mut corner_uv: Vec<Option<usize>> = Vec::new();
    let mut corner_n: Vec<Option<usize>> = Vec::new();
    let mut offsets: Vec<u32> = vec![0];
    // primitive membership by group name, in first-seen order
    let mut groups: BTreeMap<String, (usize, Vec<bool>)> = BTreeMap::new();
    let (mut current_group, mut current_material): (Option<String>, Option<String>) = (None, None);
    for (number, raw) in text.lines().enumerate() {
        let line = number + 1;
        let mut parts = raw.split_whitespace();
        match parts.next() {
            Some("v") => {
                let [x, y, z] = numbers::<3>(line, &mut parts)?;
                px.push(x);
                py.push(y);
                pz.push(z);
            }
            Some("vt") => uvs.push(numbers::<2>(line, &mut parts)?),
            Some("vn") => normals.push(numbers::<3>(line, &mut parts)?),
            Some("g") | Some("o") => {
                let name: Vec<&str> = parts.collect();
                current_group = (!name.is_empty()).then(|| group_name(&name.join(" ")));
            }
            Some("usemtl") => {
                let name: Vec<&str> = parts.collect();
                current_material = (!name.is_empty()).then(|| format!("mtl_{}", group_name(&name.join(" "))));
            }
            Some("f") => {
                let first = vertex_points.len();
                for corner in parts {
                    let mut fields = corner.split('/');
                    let point = index(line, fields.next().unwrap_or(""), px.len(), "vertex")?;
                    let uv = match fields.next() {
                        Some(t) if !t.is_empty() => Some(index(line, t, uvs.len(), "texture")?),
                        _ => None,
                    };
                    let n = match fields.next() {
                        Some(t) if !t.is_empty() => Some(index(line, t, normals.len(), "normal")?),
                        _ => None,
                    };
                    vertex_points.push(point as u32);
                    corner_uv.push(uv);
                    corner_n.push(n);
                }
                if vertex_points.len() - first < 3 {
                    return Err(fail(line, "a face needs three corners"));
                }
                let primitive = offsets.len() - 1;
                offsets.push(vertex_points.len() as u32);
                for name in [&current_group, &current_material].into_iter().flatten() {
                    let order = groups.len();
                    let (_, members) = groups.entry(name.clone()).or_insert((order, Vec::new()));
                    members.resize(primitive, false);
                    members.push(true);
                }
            }
            _ => {}
        }
    }
    let primitives = offsets.len() - 1;
    let points = px.len() as i64;
    let topology_value = topology::create_owned(points, vertex_points, offsets, vec![topology::PrimitiveKind::Polygon; primitives])?;
    let mut attributes = Vec::new();
    if corner_uv.iter().any(Option::is_some) {
        let (u, v): (Vec<f64>, Vec<f64>) = corner_uv.iter().map(|c| c.map_or((0., 0.), |i| (uvs[i][0], uvs[i][1]))).unzip();
        attributes.push(attribute::create_owned("uv", attribute::Owner::Vertex, attribute::Storage::Float2(packed::float2::of_owned(u, v)?))?);
    }
    if corner_n.iter().any(Option::is_some) {
        let pick = |k: usize| corner_n.iter().map(|c| c.map_or(0., |i| normals[i][k])).collect::<Vec<_>>();
        let storage = attribute::Storage::Float3(packed::float3::of_owned(pick(0), pick(1), pick(2))?);
        attributes.push(attribute::create_owned("N", attribute::Owner::Vertex, storage)?);
    }
    let mut ordered: Vec<(usize, String, Vec<bool>)> = groups.into_iter().map(|(name, (order, members))| (order, name, members)).collect();
    ordered.sort_by_key(|(order, _, _)| *order);
    let mut made = Vec::new();
    for (_, name, members) in ordered {
        let members = Arc::new(members);
        made.push(group::init(None, group::Owner::Primitive, &name, primitives as i64, &|p| Ok(members.get(p as usize).copied().unwrap_or(false)))?);
    }
    geometry::create(packed::float3::view::of_owned_exn(px, py, pz)?, topology_value, Some(attributes), Some(made), None)
}

#[cfg(test)]
mod tests {
    use super::*;

    const QUADS: &str = "# two faces\nv 0 0 0\nv 1 0 0\nv 1 0 1\nv 0 0 1\nv 2 0 0\nvt 0 0\nvt 1 1\nvn 0 1 0\n\
                         g body part\nusemtl colormap\nf 1/1/1 4/2/1 3/2/1 2/1/1\ng wheel-front\nf -4//1 -1//1 -2//1\n";

    #[test]
    fn faces_groups_uvs_and_normals() {
        let g = parse(QUADS).unwrap();
        assert_eq!((geometry::point_count(&g), geometry::primitive_count(&g), geometry::vertex_count(&g)), (5, 2, 7));
        let member = |name: &str, p: i64| group::mem(p, &geometry::find_group(group::Owner::Primitive, name, &g).expect(name));
        assert!(member("body_part", 0) && !member("body_part", 1));
        assert!(member("wheel_front", 1) && !member("wheel_front", 0));
        assert!(member("mtl_colormap", 0) && member("mtl_colormap", 1), "a material spans groups");
        let view = topology::view::view(geometry::topology(&g)).unwrap();
        assert_eq!(view.vertex_points[4..], [1, 4, 3], "negative indices count from the end");
        match attribute::view::storage(&geometry::find_attribute(attribute::Owner::Vertex, "uv", &g).unwrap()).unwrap() {
            attribute::Storage::Float2(uv) => {
                let uv = packed::float2::view::view(uv);
                assert_eq!((uv.x[1], uv.x[4]), (1., 0.), "a corner without a texture index gets zero");
            }
            _ => panic!("uv storage"),
        }
        assert!(geometry::find_attribute(attribute::Owner::Vertex, "N", &g).is_some());
    }

    #[test]
    fn bad_input_names_its_line() {
        let message = |text: &str| error::message(&parse(text).err().expect("an error")).to_owned();
        assert!(message("v 0 0 0\nv 1 0 0\nf 1 2\n").contains("line 3"));
        assert!(message("v 0 0 0\nf 1 2 9\n").contains("out of range"));
        assert!(message("v 0 nope 0\n").contains("bad number"));
    }
}
