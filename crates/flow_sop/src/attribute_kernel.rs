//! Connect immutable geometry to packed Flow attributes. Lower calls this module; no reverse dependency or hook is needed.
use flow_syntax::symbol::Symbol;
use std::io::Write as _;
use std::collections::HashSet;
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex, Weak};

use flow_check::op;
use flow_check::workspace::{self as W, HofKind, Node as TNode, Term};
use flow_eval as E;
use flow_ir::flow_ir::{cost, executor, gpu, Sink};
use flow_ir::packed::Column;
use flow_syntax::context as fctx;
use flow_syntax::ty::{self, Ty};
use flow_syntax::value::{self as V, Value, struct_value, source_value};
use rays_diagnostic::Diagnostic;
use rdk_core::attribute::{self, Owner, Storage};
use rdk_core::cancel;
use rdk_core::error as rerror;
use rdk_core::geometry;
use rdk_core::packed::{float2, float3, float4, float_array, int_array};
use rdk_core::support;
use sop::context::{self, dependencies as D};
use sop::node::{self, build, CookMode, Elementwise, Facts, InputUse, Topology};

use flow_ir::flow_ir::Id as FId;
use crate::{attribute_metadata, graph_kernel, group_kernel, topology_kernel_impl};

pub type GeometryFn<'a> = &'a (dyn Fn(i64) -> Option<geometry::T> + Send + Sync);
pub type GeometryLookup = Arc<dyn Fn(i64) -> Option<geometry::T> + Send + Sync>;

fn fail(code: &str, message: &str) -> Diagnostic {
    V::fail(code, message)
}
fn err<X>(code: &str, message: &str) -> Result<X, Diagnostic> {
    Err(fail(code, message))
}
fn assoc<'a>(fields: &'a [(Symbol, Value)], key: &str) -> Option<&'a Value> {
    fields.iter().find(|(k, _)| k == key).map(|(_, v)| v)
}
fn text_of(value: &Value) -> Option<String> {
    match value {
        Value::Text(bytes) => std::str::from_utf8(bytes).ok().map(str::to_owned),
        _ => None,
    }
}
fn geometry_id(value: &Value) -> Option<i64> {
    match value {
        Value::Deferred(t, id) if ty::is_geometry(t) => Some(*id),
        _ => None,
    }
}
fn float_array(v: Vec<f64>) -> Value {
    Value::Floats(1, Arc::new(v))
}
fn rerr(e: &rerror::T) -> String {
    rerror::message(e).to_owned()
}
fn sorted_unique<X: Ord>(mut v: Vec<X>) -> Vec<X> {
    v.sort();
    v.dedup();
    v
}

// ---- sources / reads -------------------------------------------------------------------------

#[derive(Default)]
struct Seen {
    residuals: HashSet<i64>,
    functions: HashSet<i64>,
}

pub fn sources(value: &Value) -> Vec<i64> {
    fn visit(value: &Value, seen: &mut Seen, ids: &mut Vec<i64>) {
        match value {
            Value::Deferred(t, id) if ty::is_geometry(t) || ty::is_volume(t) => ids.push(*id),
            Value::Residual(r) => {
                if seen.residuals.insert(r.0) {
                    if let Some(bindings) = E::residual::residual_bindings(*r) {
                        for (_, v) in &bindings {
                            visit(v, seen, ids);
                        }
                    }
                }
            }
            Value::List(vs) => vs.iter().for_each(|v| visit(v, seen, ids)),
            Value::Fn(f) => {
                if seen.functions.insert(f.0) {
                    for (_, v) in E::residual::function_bindings(*f) {
                        visit(&v, seen, ids);
                    }
                }
            }
            v @ (Value::Record(_) | Value::Struct(_) | Value::Source(_)) => {
                v.geo_fields().unwrap().iter().for_each(|(_, v)| visit(v, seen, ids))
            }
            _ => {}
        }
    }
    let mut ids = Vec::new();
    visit(value, &mut Seen::default(), &mut ids);
    sorted_unique(ids)
}

const TOPOLOGY_OPS: [&str; 11] = [
    "sop/count", "sop/edges", "sop/topology", "sop/adjacency", "sop/components", "sop/triangles", "sop/fans",
    "sop/group", "sop/group_names", "sop/group_order", "sop/group_entries",
];
const ATTR_OPS: [&str; 5] = ["sop/attr", "sop/attr_checked", "sop/attr_planes", "sop/has_attr", "sop/attr_type"];

fn field_of(value: Option<Value>, field: &str) -> Option<Value> {
    match value? {
        v @ (Value::Record(_) | Value::Struct(_)) => (v.geo_fields().unwrap()).get_str(field).cloned(),
        _ => None,
    }
}

/// Resolve the captured value named by a term.
fn lookup(bindings: &dyn Fn(&str) -> Option<Value>, term: &Term) -> Option<Value> {
    match term.node {
        TNode::Text(id) => Some(Value::Text(term.arena().shared_bytes(id))),
        TNode::RefBinding(id) => {
            let binding = term.arena().ref_binding(id);
            let mut value = bindings(term.name(binding.name));
            for &field in term.arena().name_ids(binding.fields) {
                value = field_of(value, term.name(field));
            }
            value
        }
        TNode::Get(id) => {
            let get = term.arena().get(id);
            field_of(lookup(bindings, &term.child(get.value)), term.name(get.name))
        }
        TNode::Expanded(id) => lookup(bindings, &term.child(term.arena().expanded(id).body)),
        TNode::Bypass(body) => lookup(bindings, &term.child(body)),
        _ => None,
    }
}

/// `captured`: like `lookup` but a literal `Text` term is not a capture.
pub fn captured(bindings: &dyn Fn(&str) -> Option<Value>, term: &Term) -> Option<Value> {
    match term.node {
        TNode::RefBinding(_) => lookup(bindings, term),
        TNode::Get(id) => {
            let get = term.arena().get(id);
            field_of(captured(bindings, &term.child(get.value)), term.name(get.name))
        }
        TNode::Bypass(body) => captured(bindings, &term.child(body)),
        TNode::Expanded(id) => captured(bindings, &term.child(term.arena().expanded(id).body)),
        _ => None,
    }
}

struct Reads {
    seen: Seen,
    names: Vec<String>,
    opaque: bool,
}

fn arg_geometry(bindings: &dyn Fn(&str) -> Option<Value>, term: &Term, args: flow_check::term_arena::RangeId) -> Option<i64> {
    term.arena().fields(args).iter().find(|field| term.name(field.name) == "geometry")
        .and_then(|field| lookup(bindings, &term.child(field.term))).as_ref().and_then(geometry_id)
}

fn checked_reads(bindings: &dyn Fn(&str) -> Option<Value>, term: &Term, st: &mut Reads) -> Vec<i64> {
    fn scan(bindings: &dyn Fn(&str) -> Option<Value>, term: &Term, st: &mut Reads, safe: &mut Vec<i64>, unsafe_: &mut Vec<i64>) {
        match term.node {
            TNode::Op(id) => {
                let op = term.arena().op(id);
                let name = term.name(op.op);
                if ATTR_OPS.contains(&name) {
                    let attribute = term.arena().fields(op.args).iter().find(|field| term.name(field.name) == "attribute")
                        .and_then(|field| lookup(bindings, &term.child(field.term)));
                    match (attribute.as_ref().and_then(text_of), arg_geometry(bindings, term, op.args)) {
                        (Some(name), Some(id)) => { st.names.push(name); safe.push(id); }
                        _ => st.opaque = true,
                    }
                } else if TOPOLOGY_OPS.contains(&name) || matches!(name, "sop/attr_names" | "sop/attr_entries") {
                    if matches!(name, "sop/attr_names" | "sop/attr_entries") { st.names.push("*".to_owned()); }
                    match arg_geometry(bindings, term, op.args) {
                        Some(id) => safe.push(id),
                        None => st.opaque = true,
                    }
                } else {
                    for &child in term.children() { scan(bindings, &term.child(child), st, safe, unsafe_); }
                }
            }
            TNode::RefBinding(_) if ty::is_geometry(term.ty()) => {
                if let Some(Value::Deferred(_, id)) = lookup(bindings, term) { unsafe_.push(id); }
            }
            TNode::Bypass(call) => {
                if let Some(input) = W::bypass_input(&term.child(call)) { scan(bindings, &input, st, safe, unsafe_); }
            }
            _ => {
                for &child in term.children() { scan(bindings, &term.child(child), st, safe, unsafe_); }
            }
        }
    }
    let (mut safe, mut unsafe_) = (Vec::new(), Vec::new());
    scan(bindings, term, st, &mut safe, &mut unsafe_);
    safe.retain(|id| !unsafe_.contains(id));
    safe
}

fn attr_read(args: &V::Record, st: &mut Reads) {
    match (args.get_str("attribute").and_then(text_of), args.get_str("geometry").and_then(geometry_id)) {
        (Some(name), Some(_)) => st.names.push(name),
        _ => st.opaque = true,
    }
}

fn visit_reads(safe: &[i64], value: &Value, st: &mut Reads) {
    match value {
        Value::Source(g) if TOPOLOGY_OPS.contains(&g.name.as_str()) => {
            if g.fields.get_str("geometry").and_then(geometry_id).is_none() {
                st.opaque = true;
            }
        }
        Value::Source(g) if g.name == "sop/attr_names" || g.name == "sop/attr_entries" => {
            st.names.push("*".to_owned());
            if g.fields.get_str("geometry").and_then(geometry_id).is_none() {
                st.opaque = true;
            }
        }
        Value::Struct(g) if g.name == "sop/attr" => attr_read(&g.fields, st),
        Value::Source(g) if ATTR_OPS.contains(&g.name.as_str()) => attr_read(&g.fields, st),
        Value::Deferred(t, id) if ty::is_geometry(t) => {
            if !safe.contains(id) {
                st.opaque = true;
            }
        }
        Value::Residual(r) => {
            if st.seen.residuals.insert(r.0) {
                if let Ok(view) = E::residual::residual_view(*r) {
                    let safe = checked_reads(&|name| view.bindings.iter().find(|(n, _)| n.as_ref() == name).map(|(_, v)| v.clone()), &view.term, st);
                    for (_, v) in view.bindings.iter() {
                        visit_reads(&safe, v, st);
                    }
                }
            }
        }
        Value::Fn(f) => {
            if st.seen.functions.insert(f.0) {
                let bindings = E::residual::function_bindings(*f);
                let safe = match E::residual::function_body(*f) {
                    None => {
                        st.opaque = true;
                        Vec::new()
                    }
                    Some((_, body)) => checked_reads(&|name| assoc(&bindings, name).cloned(), &body, st),
                };
                for (_, v) in &bindings {
                    visit_reads(&safe, v, st);
                }
            }
        }
        Value::List(values) => values.iter().for_each(|v| visit_reads(safe, v, st)),
        v @ (Value::Record(_) | Value::Struct(_) | Value::Source(_)) => {
            v.geo_fields().unwrap().iter().for_each(|(_, v)| visit_reads(safe, v, st))
        }
        _ => {}
    }
}

pub fn reads(value: &Value) -> Vec<String> {
    let mut st = Reads { seen: Seen::default(), names: Vec::new(), opaque: false };
    visit_reads(&[], value, &mut st);
    if st.opaque {
        vec!["*".to_owned()]
    } else {
        sorted_unique(st.names)
    }
}

// ---- owner / type names ----------------------------------------------------------------------

pub fn owner(name: &str) -> Result<Owner, Diagnostic> {
    match name {
        "point" => Ok(Owner::Point),
        "vertex" => Ok(Owner::Vertex),
        "primitive" => Ok(Owner::Primitive),
        "detail" => Ok(Owner::Detail),
        _ => err("E_ATTR_OWNER", "Attribute owner is point, vertex, primitive or detail."),
    }
}

fn owner_name(owner: Owner) -> &'static str {
    match owner {
        Owner::Point => "point",
        Owner::Vertex => "vertex",
        Owner::Primitive => "primitive",
        Owner::Detail => "detail",
    }
}

fn array_of(t: Ty) -> Ty {
    Ty::Array(Box::new(t))
}

pub fn value_type(name: &str) -> Result<Ty, Diagnostic> {
    match name {
        "float" => Ok(array_of(Ty::Float)),
        "int" => Ok(array_of(Ty::Int)),
        "vec2" => Ok(array_of(Ty::Vec2)),
        "vec3" => Ok(array_of(Ty::Vec3)),
        "vec4" => Ok(array_of(Ty::Vec4)),
        "text" => Ok(array_of(Ty::Text)),
        "float_array" => Ok(Ty::Record(vec![("offsets".into(), array_of(Ty::Int)), ("values".into(), array_of(Ty::Float))])),
        "int_array" => Ok(Ty::Record(vec![("offsets".into(), array_of(Ty::Int)), ("values".into(), array_of(Ty::Int))])),
        _ => err("E_ATTR_TYPE", "Attribute type is float, int, vec2, vec3, vec4, text, float_array or int_array."),
    }
}

fn owner_count(g: &geometry::T, owner: Owner) -> usize {
    (match owner {
        Owner::Point => geometry::point_count(g),
        Owner::Vertex => geometry::vertex_count(g),
        Owner::Primitive => geometry::primitive_count(g),
        Owner::Detail => 1,
    }) as usize
}

fn width(kind: &str) -> usize {
    match kind {
        "float" => 1,
        "vec2" => 2,
        "vec3" => 3,
        "vec4" => 4,
        _ => 0,
    }
}

fn options(owner_value: Option<&Value>, type_value: Option<&Value>) -> Result<(Owner, String), Diagnostic> {
    let text = |key: &str, default: &str, code: &str| -> Result<String, Diagnostic> {
        match if key == "owner" { owner_value } else { type_value } {
            None => Ok(default.to_owned()),
            Some(Value::Text(t)) => std::str::from_utf8(t).map(str::to_owned).map_err(|_| fail(code, &format!("Attribute {key} must be UTF-8 text."))),
            _ => err(code, &format!("Attribute {key} must be text.")),
        }
    };
    let owner = owner(&text("owner", "point", "E_ATTR_OWNER")?)?;
    let kind = text("type", "vec3", "E_ATTR_TYPE")?;
    value_type(&kind)?;
    Ok((owner, kind))
}

// ---- storage ---------------------------------------------------------------------------------

/// What `storage` found: a named attribute, or canonical positions.
enum Held {
    Attr(attribute::T),
    Positions(Storage),
}

fn held_of(owner: Owner, name: &str, g: &geometry::T) -> Option<Held> {
    if owner == Owner::Point && name == "P" {
        Some(Held::Positions(Storage::Float3(geometry::positions(g).clone())))
    } else {
        geometry::find_attribute(owner, name, g).map(Held::Attr)
    }
}
fn held_storage(held: &Held) -> Result<&Storage, Diagnostic> {
    match held {
        Held::Positions(s) => Ok(s),
        Held::Attr(a) => attribute::view::storage(a).map_err(|e| fail("E_ATTR_TYPE", &rerr(&e))),
    }
}

fn storage_kind(storage: &Storage) -> &'static str {
    match storage {
        Storage::Float(_) => "float",
        Storage::Int(_) => "int",
        Storage::Float2(_) => "vec2",
        Storage::Float3(_) => "vec3",
        Storage::Float4(_) => "vec4",
        Storage::Text(_) => "text",
        Storage::FloatArray(_) => "float_array",
        Storage::IntArray(_) => "int_array",
    }
}

/// Borrow a storage's float planes.
fn columns(storage: &Storage) -> Result<Option<Vec<&[f64]>>, Diagnostic> {
    attribute::float_planes(storage).map_err(|e| fail("E_ATTR_TYPE", &rerr(&e)))
}

/// Shared planes of a float-kind storage (`None` for integer, text and CSR storage).
fn shared_planes(storage: &Storage) -> Option<Vec<Arc<Vec<f64>>>> {
    match storage {
        Storage::Float(d) => Some(vec![d.clone()]),
        Storage::Float2(d) => {
            let v = float2::view::view(d);
            Some(vec![v.x, v.y])
        }
        Storage::Float3(d) => float3::view::view(d).ok().map(|v| vec![v.x, v.y, v.z]),
        Storage::Float4(d) => {
            let v = float4::view::view(d);
            Some(vec![v.x, v.y, v.z, v.w])
        }
        _ => None,
    }
}

fn typed_storage(owner: Owner, name: &str, kind: &str, g: &geometry::T) -> Result<Held, Diagnostic> {
    if let Some(held) = held_of(owner, name, g) {
        if storage_kind(held_storage(&held)?) == kind {
            return Ok(held);
        }
    }
    err("E_ATTR_TYPE", &format!("{} attribute {} is missing or is not {}.", owner_name(owner), name, kind))
}

// ---- parallel pieces -------------------------------------------------------------------------

/// Fill `strides.len()` columns of `count * stride[c]` floats: `piece(first, last, columns)` writes
/// the disjoint `(last - first) * stride[c]` window of each column for one grain-sized range on the
/// shared pool, so the result is byte-identical to the sequential path.
fn ranges(grain: i64, count: usize, strides: &[usize], piece: impl Fn(usize, usize, &mut [&mut [f64]]) + Send + Sync) -> Result<Vec<Vec<f64>>, Diagnostic> {
    let grain = grain.max(1);
    let mut out: Vec<Vec<f64>> = strides.iter().map(|s| {
        let slots = count.checked_mul(*s).ok_or_else(|| V::fail("E_ARRAY_MEMORY", "Attribute storage exceeds native bounds."))?;
        let mut column = V::array_buffer(slots)?;
        column.resize(slots, 0.0);
        Ok(column)
    }).collect::<Result<_, Diagnostic>>()?;
    let windows: Vec<support::Windows<f64>> = out
        .iter_mut()
        .zip(strides)
        .map(|(column, &stride)| {
            support::Windows::new(column, support::range_count(count as i64, grain), |range| (range * grain).min(count as i64) as usize * stride)
        })
        .collect();
    support::run_indexed_ranges(grain, count as i64, &|range, first, last| {
        let mut columns: Vec<&mut [f64]> = windows.iter().map(|window| window.take(range)).collect();
        piece(first as usize, last as usize, &mut columns);
        Ok(())
    })
    .expect("attribute_kernel ranges");
    Ok(out)
}

/// A bounded ring keys on first-plane identity; differing companion planes make a miss without replacing that entry.
struct Ring<X> {
    slots: Mutex<Vec<(Vec<Weak<Vec<f64>>>, X)>>,
}
const RING: usize = 32;

fn same_planes(seen: &[Weak<Vec<f64>>], planes: &[Arc<Vec<f64>>]) -> bool {
    seen.len() == planes.len() && seen.iter().zip(planes).all(|(w, p)| w.upgrade().is_some_and(|a| Arc::ptr_eq(&a, p)))
}

impl<X: Clone> Ring<X> {
    const fn new() -> Ring<X> {
        Ring { slots: Mutex::new(Vec::new()) }
    }
    fn recall(&self, planes: &[Arc<Vec<f64>>], build: &dyn Fn() -> X) -> X {
        {
            let slots = self.slots.lock().unwrap();
            if let Some((seen, value)) = slots.iter().find(|(seen, _)| seen[0].upgrade().is_some_and(|a| Arc::ptr_eq(&a, &planes[0]))) {
                return if same_planes(seen, planes) { value.clone() } else { drop(slots); build() };
            }
        }
        let value = build();
        let mut slots = self.slots.lock().unwrap();
        slots.retain(|(seen, _)| seen[0].strong_count() > 0);
        if slots.len() >= RING {
            slots.remove(0);
        }
        slots.push((planes.iter().map(Arc::downgrade).collect(), value.clone()));
        value
    }
}

static INTERLEAVED: Ring<Result<Value, Diagnostic>> = Ring::new();
static CHECKED_VALUES: Ring<Result<Value, Diagnostic>> = Ring::new();
static CHECKED_VALID: Ring<Result<Value, Diagnostic>> = Ring::new();

// ---- reading attributes as Flow values --------------------------------------------------------

fn interleave(count: usize, planes: &[&[f64]], grain: i64) -> Result<Value, Diagnostic> {
    let width = planes.len();
    let planes_owned: Vec<&[f64]> = planes.to_vec();
    let columns = ranges(grain, count, &[width], move |first, last, cols| {
        // One loop per width: no inner component loop for the common widths.
        let out = &mut *cols[0];
        match planes_owned.as_slice() {
            [x, y, z] => {
                for (row, i) in out.chunks_exact_mut(3).zip(first..last) {
                    (row[0], row[1], row[2]) = (x[i], y[i], z[i]);
                }
            }
            [x, y] => {
                for (row, i) in out.chunks_exact_mut(2).zip(first..last) {
                    (row[0], row[1]) = (x[i], y[i]);
                }
            }
            [x, y, z, w] => {
                for (row, i) in out.chunks_exact_mut(4).zip(first..last) {
                    (row[0], row[1], row[2], row[3]) = (x[i], y[i], z[i], w[i]);
                }
            }
            _ => {
                for i in first..last {
                    for (c, plane) in planes_owned.iter().enumerate() {
                        out[(i - first) * width + c] = plane[i];
                    }
                }
            }
        }
    })?;
    let values = columns.into_iter().next().unwrap_or_default();
    Ok(wide_array(width, values))
}

fn wide_array(width: usize, values: Vec<f64>) -> Value {
    Value::Floats(width, Arc::new(values))
}

pub(crate) fn read(component: Option<&str>, owner: Owner, kind: &str, name: &str, g: &geometry::T) -> Result<Value, Diagnostic> {
    let held = typed_storage(owner, name, kind, g)?;
    let storage = held_storage(&held)?;
    let Some(planes) = columns(storage)? else {
        return match (storage, component) {
            (Storage::Int(data), None) => Ok(Value::IntArray(data.clone())),
            (Storage::Text(data), None) => Ok(Value::TextArray(data.clone())),
            (Storage::FloatArray(data), Some("offsets")) => Ok(Value::IntArray(float_array::view::view(data).offsets)),
            (Storage::FloatArray(data), Some("values")) => Ok(Value::Floats(1, float_array::view::view(data).values)),
            (Storage::IntArray(data), Some("offsets")) => Ok(Value::IntArray(int_array::view::view(data).offsets)),
            (Storage::IntArray(data), Some("values")) => Ok(Value::IntArray(int_array::view::view(data).values)),
            _ => err("E_ATTR_TYPE", "This attribute storage requires its typed array foundation."),
        };
    };
    let count = owner_count(g, owner);
    let width = planes.len();
    if let Storage::Float(data) = storage {
        if data.len() == count {
            return Ok(Value::Floats(1, data.clone()));
        }
    }
    if count.saturating_mul(width) > 4096 && planes.iter().all(|p| p.len() == count) {
        if let Some(arcs) = shared_planes(storage) {
            return INTERLEAVED.recall(&arcs, &|| interleave(count, &planes, 16_384));
        }
    }
    interleave(count, &planes, 16_384)
}

fn read_checked(component: &str, owner: Owner, kind: &str, name: &str, g: &geometry::T) -> Result<Value, Diagnostic> {
    let held = typed_storage(owner, name, kind, g)?;
    let storage = held_storage(&held)?;
    let Some(planes) = columns(storage)? else {
        return err("E_ATTR_TYPE", "Checked attributes require float, vec2, vec3 or vec4 storage.");
    };
    let count = owner_count(g, owner);
    let width = planes.len();
    if component != "values" && component != "valid" {
        return err("E_ATTR_TYPE", "Checked attribute component is values or valid.");
    }
    let valid_only = component == "valid";
    let build = || -> Result<Value, Diagnostic> {
        let stride = if valid_only { 1 } else { width };
        let columns = ranges(16_384, count, &[stride], |first, last, cols| {
            let out = &mut *cols[0];
            for i in first..last {
                let row = (i - first) * stride;
                let finite = planes.iter().all(|p| p[i].is_finite());
                if valid_only {
                    out[row] = if finite { 1.0 } else { 0.0 };
                } else {
                    for (c, p) in planes.iter().enumerate() {
                        out[row + c] = if finite { p[i] } else { 0.0 };
                    }
                }
            }
        })?;
        let data = columns.into_iter().next().unwrap_or_default();
        Ok(if valid_only {
            let mut valid = V::array_buffer(data.len())?;
            valid.extend(data.into_iter().map(|x| x as i64));
            Value::IntArray(Arc::new(valid))
        } else { wide_array(width, data) })
    };
    if count.saturating_mul(width) <= 4096 {
        return build();
    }
    match shared_planes(storage) {
        Some(arcs) => (if valid_only { &CHECKED_VALID } else { &CHECKED_VALUES }).recall(&arcs, &build),
        None => build(),
    }
}

fn read_planes(component: &str, owner: Owner, name: &str, g: &geometry::T) -> Result<Value, Diagnostic> {
    let Some(held) = held_of(owner, name, g) else {
        return err("E_ATTR_TYPE", &format!("{} attribute {} is missing.", owner_name(owner), name));
    };
    let Some(planes) = columns(held_storage(&held)?)? else {
        return err("E_ATTR_TYPE", &format!("{} attribute {} is not float, vec2, vec3 or vec4.", owner_name(owner), name));
    };
    if component == "width" {
        return Ok(Value::Int(planes.len() as i64));
    }
    let index = if component.len() == 1 { "xyzw".find(component) } else { None };
    match index {
        None => err("E_ATTR_TYPE", "Plane component is width, x, y, z or w."),
        Some(c) => {
            let count = if c < planes.len() { planes[c].len() } else { owner_count(g, owner) };
            let mut data = V::array_buffer(count)?;
            if c < planes.len() { data.extend_from_slice(planes[c]); } else { data.resize(count, 0.0); }
            Ok(float_array(data))
        },
    }
}

/// `(operation, count, value)` of a constant-array descriptor source.
fn constant_source(value: &Value) -> Option<Result<(String, i64, Value), Diagnostic>> {
    let Value::Source(g) = value else { return None };
    let (name, ty, args) = (&g.name, &g.ty, &g.fields);
    let operation = name.strip_prefix("$core/constant-array/")?;
    Some(match op::constant_array_record_descriptor(operation, args) {
        Ok(Value::Source(g)) if g.ty == *ty => match (g.fields.get_str("count"), g.fields.get_str("value")) {
            (Some(Value::Int(count)), Some(value)) => Ok((operation.to_owned(), *count, value.clone())),
            _ => err("E_ARRAY_TYPE", "Malformed constant array descriptor."),
        },
        Ok(_) => err("E_ARRAY_TYPE", "Constant array descriptor has the wrong declared type."),
        Err(d) => Err(d),
    })
}

// ---- cook context ------------------------------------------------------------------------------

/// Every seed/salt bit participates; UTF-8 namespace and label are separately framed parts.
pub fn seed_for(salt: i64, seed: i64, namespace: &str, label: &str) -> i64 {
    let hash = rays_math::hash::word(seed as u64, salt as u64);
    rays_math::hash::bytes(rays_math::hash::bytes(hash, namespace.as_bytes()), label.as_bytes()) as i64
}

pub fn context_label() -> &'static str {
    E::context_label()
}

/// The cook context an inlined body reads: a kernel node declares it ([dependencies]) and
/// resolves it from its cook context, as the nested card specialized it.
fn context_value(context: &context::T, value: &Value) -> Option<Value> {
    let Value::Source(g) = value else { return None };
    let (name, args) = (&g.name, &g.fields);
    match name.as_str() {
        "sop/context_seed" => {
            let text = |key: &str| match args.get_str(key) { None => Some(String::new()), Some(value) => text_of(value) };
            let salt = match args.get_str("salt") {
                Some(Value::Int(n)) => *n,
                _ => 0,
            };
            Some(Value::Int(seed_for(salt, context::seed(context), &text("namespace")?, &text(context_label())?)))
        }
        "sop/context_frame" => Some(Value::Float(context::frame(context) as f64)),
        "sop/context_time" => Some(Value::Float(context::time(context))),
        _ => None,
    }
}

fn context_fact(name: &str) -> Option<D::Fact> {
    match name {
        "sop/context_seed" => Some(D::Fact::Seed),
        "sop/context_frame" => Some(D::Fact::Frame),
        "sop/context_time" => Some(D::Fact::Time),
        _ => None,
    }
}

/// The seed, frame and time alone.
pub fn context_reads(value: &Value) -> D::T {
    fn visit(value: &Value, seen: &mut Seen, found: &mut D::T) {
        match value {
            Value::Source(g) => {
                if let Some(fact) = context_fact(&g.name) {
                    *found = D::union(*found, D::one(fact));
                }
                g.fields.iter().for_each(|(_, v)| visit(v, seen, found));
            }
            Value::Residual(r) => {
                if seen.residuals.insert(r.0) {
                    if let Some(bindings) = E::residual::residual_bindings(*r) {
                        bindings.iter().for_each(|(_, v)| visit(v, seen, found));
                    }
                }
            }
            Value::List(vs) => vs.iter().for_each(|v| visit(v, seen, found)),
            Value::Fn(f) => {
                if seen.functions.insert(f.0) {
                    E::residual::function_bindings(*f).iter().for_each(|(_, v)| visit(v, seen, found));
                }
            }
            v @ (Value::Record(_) | Value::Struct(_)) => v.geo_fields().unwrap().iter().for_each(|(_, v)| visit(v, seen, found)),
            _ => {}
        }
    }
    let mut found = D::STATIC;
    visit(value, &mut Seen::default(), &mut found);
    found
}

/// Private parameter descriptors have owner-local Arc identity. A global cache keyed only by
/// durable value bytes must not retain a prepared node bound to another operator's descriptors.
pub fn has_parameters(value: &Value) -> bool {
    fn visit(value: &Value, seen: &mut Seen) -> bool {
        if crate::lisp_node::is_parameter(value) { return true; }
        match value {
            Value::Residual(id) if seen.residuals.insert(id.0) => E::residual::residual_bindings(*id).is_some_and(|bindings| bindings.iter().any(|(_, value)| visit(value, seen))),
            Value::Fn(id) if seen.functions.insert(id.0) => E::residual::function_bindings(*id).iter().any(|(_, value)| visit(value, seen)),
            Value::List(values) => values.iter().any(|value| visit(value, seen)),
            value => value.geo_fields().is_some_and(|fields| fields.iter().any(|(_, value)| visit(value, seen))),
        }
    }
    visit(value, &mut Seen::default())
}

/// The host-input slices a frame-dependent value reads: `t` is the clock, a fold steps with the
/// frame, and each live operator names its own slice.
pub fn input_reads(value: &Value) -> D::T {
    E::frame_reads(value).iter().fold(D::STATIC, |found, name| {
        let fact = match name.as_str() {
            "time" => D::Fact::Time,
            "state" | "frame/dt" | "frame/index" => D::Fact::Step,
            "frame/width" | "frame/height" => D::Fact::Size,
            "key/down" => D::Fact::Keys,
            n if n.starts_with("pointer/") => D::Fact::Pointer,
            _ => D::Fact::Input,
        };
        D::union(found, D::one(fact))
    })
}

pub fn dependencies(value: &Value) -> D::T {
    D::union(context_reads(value), input_reads(value))
}

struct Specializer<'a> {
    context: &'a context::T,
    residuals: std::cell::RefCell<std::collections::HashMap<i64, (Value, bool)>>,
    functions: std::cell::RefCell<std::collections::HashMap<i64, (Value, bool)>>,
}

impl Specializer<'_> {
    /// The mapped value and whether it differs from the input.
    fn map(&self, value: &Value) -> (Value, bool) {
        if crate::lisp_node::is_parameter(value) { return (value.clone(), false); }
        if let Some(v) = context_value(self.context, value).filter(|_| matches!(value, Value::Source(g) if g.name == "sop/context_seed")) {
            return (v, true);
        }
        match value {
            Value::Residual(r) => {
                if let Some(done) = self.residuals.borrow().get(&r.0) {
                    return done.clone();
                }
                let done = match E::residual::residual_view(*r) {
                    Err(_) => (value.clone(), false),
                    Ok(view) => {
                        let mapped: Vec<(flow_syntax::symbol::Symbol, (Value, bool))> = view.bindings.iter().map(|(n, v)| (*n, self.map(v))).collect();
                        if mapped.iter().all(|(_, (_, changed))| !changed) {
                            (value.clone(), false)
                        } else {
                            let bindings: Vec<(flow_syntax::symbol::Symbol, Value)> = mapped.into_iter().map(|(n, (v, _))| (n, v)).collect();
                            match E::residual::with_bindings(*r, &view.term, &bindings) {
                                Ok(id) => (Value::Residual(id), true),
                                Err(_) => (value.clone(), false),
                            }
                        }
                    }
                };
                self.residuals.borrow_mut().insert(r.0, done.clone());
                done
            }
            Value::Fn(f) => {
                if let Some(done) = self.functions.borrow().get(&f.0) {
                    return done.clone();
                }
                let changed = std::cell::Cell::new(false);
                let mapped = E::bind_captures(*f, &|v| {
                    let (m, c) = self.map(v);
                    if c {
                        changed.set(true);
                    }
                    m
                });
                let done = (Value::Fn(mapped), changed.get());
                self.functions.borrow_mut().insert(f.0, done.clone());
                done
            }
            Value::List(vs) => {
                let m: Vec<(Value, bool)> = vs.iter().map(|v| self.map(v)).collect();
                let changed = m.iter().any(|(_, c)| *c);
                (Value::List(Arc::new(m.into_iter().map(|(v, _)| v).collect())), changed)
            }
            Value::Record(fs) => {
                let (fs, c) = self.fields(fs);
                (Value::Record(fs), c)
            }
            Value::Struct(g) => {
                let (fs, c) = self.fields(&g.fields);
                (struct_value(g.name.clone(), g.ty.clone(), fs), c)
            }
            Value::Source(g) => {
                let (fs, c) = self.fields(&g.fields);
                (source_value(g.name.clone(), g.ty.clone(), fs), c)
            }
            other => (other.clone(), false),
        }
    }
    fn fields(&self, fs: &V::Record) -> (V::Record, bool) {
        let mut changed = false;
        let out = fs
            .iter()
            .map(|(n, v)| {
                let (m, c) = self.map(v);
                changed |= c;
                (n.clone(), m)
            })
            .collect();
        (if changed { V::Record::new(out) } else { fs.clone() }, changed)
    }
}

/// The data with its context-seed sources replaced by this cook context's seed: a kernel over it
/// compiles them as constants (a noise seed is a region immediate). Frame and time stay cook-time
/// sources, so a frame never lowers a kernel again.
pub fn specialize(context: &context::T, value: &Value) -> Value {
    let s = Specializer { context, residuals: Default::default(), functions: Default::default() };
    s.map(value).0
}

// ---- resolve -----------------------------------------------------------------------------------

fn not_cooked<X>() -> Result<X, Diagnostic> {
    err("E_DATA_SOURCE", "Attribute source has not been cooked.")
}

fn component_sources(args: &V::Record, what: &str) -> Result<(i64, String, String), Diagnostic> {
    match (args.get_str("geometry").and_then(geometry_id), args.get_str("attribute").and_then(text_of), args.get_str("component").and_then(text_of)) {
        (Some(id), Some(name), Some(component)) => Ok((id, name, component)),
        _ => err("E_ATTR_TYPE", &format!("{what} needs geometry, an attribute name and a component.")),
    }
}

/// Resolve immutable cooked attributes and owner/type predicates, shared by kernels and reference
/// probes. CSR reads expose typed offsets and values.
pub fn resolve(context: Option<&context::T>, geometry: &GeometryLookup, value: &Value) -> Result<Value, Diagnostic> {
    if let Some(value) = crate::lisp_node::resolve_parameter(value) { return value; }
    if let Some(v) = context.and_then(|c| context_value(c, value)) {
        return Ok(v);
    }
    match constant_source(value) {
        Some(result) => {
            let (operation, count, value) = result?;
            let found = op::find(&[], &operation, &fctx::value()).ok_or_else(|| fail("E_ARRAY_TYPE", "Unknown constant array constructor."))?;
            let args = vec![("count".into(), Value::Int(count)), ("value".into(), value)];
            (found.body)(&input::at_time(0.0), &|_, _| unreachable!("constant array bodies run no nodes"), &args)
        }
        None => match value {
            Value::Source(g) if g.name == "sop/attr_checked" => {
                let args = &g.fields;
                let (id, attribute, component) = component_sources(args, "sop/attr_checked")?;
                let g = geometry(id).map_or_else(not_cooked, Ok)?;
                let (owner, kind) = options(args.get_str("owner"), args.get_str("type"))?;
                read_checked(&component, owner, &kind, &attribute, &g)
            }
            Value::Source(g) if g.name == "sop/attr_planes" => {
                let args = &g.fields;
                let (id, attribute, component) = component_sources(args, "sop/attr_planes")?;
                let g = geometry(id).map_or_else(not_cooked, Ok)?;
                let (owner, _) = options(args.get_str("owner"), args.get_str("type"))?;
                read_planes(&component, owner, &attribute, &g)
            }
            Value::Struct(g) | Value::Source(g) if g.name == "sop/attr" => {
                let args = &g.fields;
                match (args.get_str("geometry").and_then(geometry_id), args.get_str("attribute").and_then(text_of)) {
                    (Some(id), Some(attribute)) => match geometry(id) {
                        Some(g) => {
                            let (owner, kind) = options(args.get_str("owner"), args.get_str("type"))?;
                            let component = args.get_str("component").map(|value| text_of(value).ok_or_else(|| fail("E_ATTR_TYPE", "Attribute component must be UTF-8 text."))).transpose()?;
                            read(component.as_deref(), owner, &kind, &attribute, &g)
                        }
                        None => not_cooked(),
                    },
                    _ => err("E_ATTR_TYPE", "sop/attr needs geometry and an attribute name."),
                }
            }
            Value::Source(g) if g.name == "sop/has_attr" => {
                let args = &g.fields;
                match (args.get_str("geometry").and_then(geometry_id), args.get_str("attribute").and_then(text_of)) {
                    (Some(id), Some(attribute)) => {
                        let g = geometry(id).map_or_else(not_cooked, Ok)?;
                        let (owner, _) = options(args.get_str("owner"), args.get_str("type"))?;
                        let requested = args.get_str("type").and_then(text_of);
                        Ok(Value::Bool(match attribute_metadata::kind(owner, &attribute, &g) {
                            None => false,
                            Some(kind) => requested.is_none_or(|r| r == kind),
                        }))
                    }
                    _ => err("E_ATTR_TYPE", "sop/has_attr needs geometry and an attribute name."),
                }
            }
            Value::Source(g) if g.name == "sop/components" => {
                let args = concrete_args(context, geometry, &g.fields)?;
                topology_kernel_impl::resolve(&**geometry, &source_value(g.name.clone(), g.ty.clone(), args.into()))
            }
            Value::Source(g) if ["sop/count", "sop/edges", "sop/topology", "sop/adjacency", "sop/triangles", "sop/fans"].contains(&g.name.as_str()) => {
                topology_kernel_impl::resolve(&**geometry, value)
            }
            Value::Source(g) if ["sop/attr_type", "sop/attr_names", "sop/attr_entries"].contains(&g.name.as_str()) => {
                attribute_metadata::resolve(&**geometry, value)
            }
            Value::Source(g) if ["graph/shortest_paths", "graph/forest", "graph/color", "graph/chains"].contains(&g.name.as_str()) => {
                let args = concrete_args(context, geometry, &g.fields)?;
                graph_kernel::resolve(&source_value(g.name.clone(), g.ty.clone(), args.into()))
            }
            Value::Source(g) if g.name == "$core/cooked" && ty::is_geometry(&g.ty) && g.fields.len() == 1 && g.fields[0].0 == "id" => {
                // a geometry a lowered program passes to a host source (Core_lower)
                match &g.fields[0].1 {
                    Value::Int(id) if geometry(*id).is_some() => Ok(Value::Deferred(g.ty.clone(), *id)),
                    Value::Int(_) => not_cooked(),
                    _ => group_kernel::resolve(&**geometry, value),
                }
            }
            source => group_kernel::resolve(&**geometry, source),
        },
    }
}

/// Array arguments of a pure source may still be host sources (a sop/adjacency record): resolve
/// them so the algorithm sees concrete arrays.
fn concrete_args(context: Option<&context::T>, geometry: &GeometryLookup, args: &V::Record) -> Result<Vec<(Symbol, Value)>, Diagnostic> {
    fn concrete(context: Option<&context::T>, geometry: &GeometryLookup, value: &Value) -> Result<Value, Diagnostic> {
        match value {
            Value::Residual(_) => {
                let live = context.map_or_else(|| input::at_time(0.0), |c| context::input(c).clone());
                let program = executor::compile(value, &executor::CompileOptions { strict: true, ..Default::default() })?;
                let (ctx, geo) = (context.cloned(), geometry.clone());
                let resolver: flow_ir::core_exec::ResolveFn = crate::lisp_node::resolver(Arc::new(move |v| resolve(ctx.as_ref(), &geo, v)));
                let forced = executor::force(&program, &executor::ForceOptions { strict: true, resolve: Some(resolver), ..Default::default() }, &live)?;
                concrete(context, geometry, &forced)
            }
            Value::Source(..) => concrete(context, geometry, &resolve(context, geometry, value)?),
            Value::Struct(g) if g.name == "sop/attr" => concrete(context, geometry, &resolve(context, geometry, value)?),
            Value::Record(fields) => Ok(Value::Record(
                fields.iter().map(|(n, v)| Ok((n.clone(), concrete(context, geometry, v)?))).collect::<Result<Vec<_>, Diagnostic>>()?.into(),
            )),
            other => Ok(other.clone()),
        }
    }
    args.iter().map(|(n, v)| Ok((n.clone(), concrete(context, geometry, v)?))).collect()
}

// ---- writing attributes ------------------------------------------------------------------------

/// Plane data to install: freshly computed vectors wrapped once, or planes shared with a Flow value.
fn shared(planes: Vec<Vec<f64>>) -> Vec<Arc<Vec<f64>>> {
    planes.into_iter().map(Arc::new).collect()
}

fn make_storage(kind: &str, planes: Vec<Arc<Vec<f64>>>) -> Result<Storage, String> {
    let mut p = planes.into_iter();
    let mut next = || p.next().unwrap();
    match kind {
        "float" => Ok(Storage::Float(next())),
        "vec2" => float2::of_shared(next(), next()).map(Storage::Float2).map_err(|e| rerr(&e)),
        "vec3" => float3::view::of_shared_exn(next(), next(), next()).map(Storage::Float3).map_err(|e| rerr(&e)),
        "vec4" => float4::of_shared(next(), next(), next(), next()).map(Storage::Float4).map_err(|e| rerr(&e)),
        _ => Err("Unsupported floating attribute type".to_owned()),
    }
}

fn attr_err(message: String) -> Diagnostic {
    fail("E_ATTR_TYPE", &message)
}

/// `G.with_positions`/`with_attribute` of an already made storage.
fn place(owner: Owner, name: &str, storage: Storage, g: &geometry::T) -> Result<geometry::T, String> {
    if owner == Owner::Point && name == "P" {
        match storage {
            Storage::Float3(positions) => geometry::with_positions(positions, g).map_err(|e| rerr(&e)),
            _ => Err("Canonical point P requires vec3 storage.".to_owned()),
        }
    } else {
        let attr = attribute::create_owned(name, owner, storage).map_err(|e| rerr(&e))?;
        geometry::with_attribute(attr, g).map_err(|e| rerr(&e))
    }
}

fn install_planes(owner: Owner, kind: &str, name: &str, planes: Vec<Arc<Vec<f64>>>, g: &geometry::T) -> Result<geometry::T, Diagnostic> {
    make_storage(kind, planes).and_then(|s| place(owner, name, s, g)).map_err(attr_err)
}

fn install(owner: Owner, kind: &str, name: &str, planes: Vec<Vec<f64>>, g: &geometry::T) -> Result<geometry::T, Diagnostic> {
    install_planes(owner, kind, name, shared(planes), g)
}

fn resident_of(holder: &Arc<dyn rdk_core::packed::deferred::Holder>) -> Option<(Value, i64)> {
    topology_kernel_impl::resident_points_of(holder).map(|r| (r.value.clone(), r.count))
}

fn new_holder(value: Value, count: i64) -> Arc<dyn rdk_core::packed::deferred::Holder> {
    Arc::new(topology_kernel_impl::ResidentPoints { value, count })
}

/// A device output as an attribute's storage, read from the device only when a CPU reader first
/// needs it (any domain); until then the geometry holds the device's buffer.
pub fn install_deferred(owner: Owner, kind: &str, name: &str, planes: &Arc<gpu::Planes>, g: &geometry::T) -> Result<geometry::T, Diagnostic> {
    let holder = planes.resident.clone().map(|v| new_holder(v, planes.count));
    // the session keeps the release, not the planes
    let release: rdk_core::packed::deferred::Release = {
        let p = Arc::downgrade(planes);
        Arc::new(move |held| if let Some(p) = p.upgrade() { p.release(held) })
    };
    let materialise = {
        let p = planes.clone();
        move || p.materialise()
    };
    let like = make_storage(kind, shared(vec![Vec::new(); width(kind).max(1)])).map_err(attr_err)?;
    if owner == Owner::Point && name == "P" {
        match like {
            Storage::Float3(_) => {
                let bounds: float3::Bounds = {
                    let p = planes.clone();
                    Arc::new(move || p.bounds())
                };
                let positions = float3::deferred(holder, Some(release), Some(bounds), planes.count, Arc::new(move || materialise().map_err(crate::topology_kernel_impl::rdk_error)))
                    .map_err(|e| attr_err(rerr(&e)))?;
                geometry::with_positions(positions, g).map_err(|e| attr_err(rerr(&e)))
            }
            _ => err("E_ATTR_TYPE", "Canonical point P requires vec3 storage."),
        }
    } else {
        let kind = kind.to_owned();
        let attr = attribute::create_deferred(
            holder,
            Some(release),
            name,
            owner,
            &like,
            planes.count,
            // ponytail: `create_deferred`'s reader cannot fail and the holder outlives the attribute, so an Err is a broken invariant. Upgrade: a fallible reader in rdk_core.
            Arc::new(move || make_storage(&kind, shared(materialise().expect("deferred planes"))).expect("deferred storage")),
        )
        .map_err(|e| attr_err(rerr(&e)))?;
        geometry::with_attribute(attr, g).map_err(|e| attr_err(rerr(&e)))
    }
}

/// A whole-attribute read (`sop/attr` without a component) of storage a device still holds: its
/// placeholder and count, which the device binds to the held buffer without reading it back.
fn resident_read(geometry: &GeometryLookup, value: &Value) -> Option<(Value, i64)> {
    let (Value::Struct(p) | Value::Source(p)) = value else { return None };
    let (name, args) = (&p.name, &p.fields);
    let id = args.get_str("geometry").and_then(geometry_id)?;
    let g = geometry(id)?;
    if name != "sop/attr" {
        return topology_kernel_impl::resident_source(&g, name, &args.get_str("component").and_then(text_of)?);
    }
    if args.get_str("component").is_some() { return None; }
    let attribute_name = args.get_str("attribute").and_then(text_of)?;
    let (owner, kind) = options(args.get_str("owner"), args.get_str("type")).ok()?;
    let holder = if owner == Owner::Point && attribute_name == "P" {
        float3::holder(geometry::positions(&g))
    } else {
        geometry::find_attribute(owner, &attribute_name, &g).and_then(|a| attribute::holder(&a))
    }?;
    let (v, count) = resident_of(&holder)?;
    let ty = value_type(&kind).ok()?;
    (V::ty_of(&v) == ty && count == owner_count(&g, owner) as i64).then_some((v, count))
}

/// The placeholder of point P or a point vec3 attribute `name` that a device still holds unread,
/// or `None`: asked without materialising it.
pub fn resident_vec3(g: &geometry::T, name: &str) -> Option<Arc<Vec<f64>>> {
    let holder = if name == "P" {
        float3::holder(geometry::positions(g))
    } else {
        geometry::find_attribute(Owner::Point, name, g).and_then(|a| attribute::holder(&a))
    }?;
    match resident_of(&holder)? {
        (Value::Floats(3, placeholder), count) if count == geometry::point_count(g) => Some(placeholder),
        _ => None,
    }
}

pub(crate) fn resident_point_weights(g: &geometry::T, name: &str) -> Option<Value> {
    let attr = geometry::find_attribute(Owner::Point, name, g)?;
    let (value, count) = resident_of(&attribute::holder(&attr)?)?;
    (count == geometry::point_count(g) && matches!(value, Value::Floats(1 | 3, _))).then_some(value)
}

/// Unread point Cd placeholder and its component width (3 or 4), without materialisation.
pub fn resident_color(g: &geometry::T) -> Option<(Arc<Vec<f64>>, usize)> {
    let holder = geometry::find_attribute(Owner::Point, "Cd", g).and_then(|a| attribute::holder(&a))?;
    match resident_of(&holder)? {
        (Value::Floats(3, p), count) if count == geometry::point_count(g) => Some((p, 3)),
        (Value::Floats(4, p), count) if count == geometry::point_count(g) => Some((p, 4)),
        _ => None,
    }
}

fn descriptor(value: &Value) -> Option<(Ty, &V::Record)> {
    match value {
        Value::Struct(g) | Value::Source(g) if g.name == "sop/attr" => Some((g.ty.clone(), &g.fields)),
        _ => None,
    }
}

fn borrowed_attr(geometry: GeometryFn, args: &V::Record) -> Result<(Storage, usize), Diagnostic> {
    match (args.get_str("geometry").and_then(geometry_id), args.get_str("attribute").and_then(text_of)) {
        (Some(id), Some(name)) => {
            let g = geometry(id).map_or_else(not_cooked, Ok)?;
            let (owner, kind) = options(args.get_str("owner"), args.get_str("type"))?;
            let held = typed_storage(owner, &name, &kind, &g)?;
            Ok((held_storage(&held)?.clone(), owner_count(&g, owner)))
        }
        _ => err("E_ATTR_TYPE", "sop/attr needs geometry and an attribute name."),
    }
}

fn typed_array_foundation<X>() -> Result<X, Diagnostic> {
    err("E_ATTR_TYPE", "This attribute storage requires its typed array foundation.")
}

fn borrowed_storage(geometry: GeometryFn, values: &Value) -> Result<Option<(Storage, usize)>, Diagnostic> {
    if let Some((ty, args)) = descriptor(values) {
        let (storage, count) = borrowed_attr(geometry, args)?;
        let component = args.get_str("component");
        let (storage, count) = match (&storage, component) {
            (Storage::FloatArray(_) | Storage::IntArray(_), None) => return typed_array_foundation(),
            (_, None) => (storage, count),
            (Storage::FloatArray(data), Some(Value::Text(c))) if c.as_ref() == b"offsets" => {
                let data = float_array::view::view(data).offsets;
                let n = data.len();
                (Storage::Int(data), n)
            }
            (Storage::FloatArray(data), Some(Value::Text(c))) if c.as_ref() == b"values" => {
                let data = float_array::view::view(data).values;
                let n = data.len();
                (Storage::Float(data), n)
            }
            (Storage::IntArray(data), Some(Value::Text(c))) if c.as_ref() == b"offsets" => {
                let data = int_array::view::view(data).offsets;
                let n = data.len();
                (Storage::Int(data), n)
            }
            (Storage::IntArray(data), Some(Value::Text(c))) if c.as_ref() == b"values" => {
                let data = int_array::view::view(data).values;
                let n = data.len();
                (Storage::Int(data), n)
            }
            _ => return typed_array_foundation(),
        };
        let actual = value_type(storage_kind(&storage))?;
        if ty != Ty::Any && ty != actual {
            return err("E_DATA_SOURCE", "The host returned a data source of the wrong type.");
        }
        return Ok(Some((storage, count)));
    }
    let Value::Record(fields) = values else { return Ok(None) };
    let (Some((offset_ty, offsets)), Some((value_ty, vals))) =
        (fields.get_str("offsets").and_then(descriptor), fields.get_str("values").and_then(descriptor))
    else {
        return Ok(None);
    };
    let is = |args: &V::Record, c: &[u8]| matches!(args.get_str("component"), Some(Value::Text(t)) if t.as_ref() == c);
    if !(is(offsets, b"offsets") && is(vals, b"values") && offsets.iter().filter(|(k, _)| k != "component").eq(vals.iter().filter(|(k, _)| k != "component"))) {
        return Ok(None);
    }
    let (storage, count) = borrowed_attr(geometry, offsets)?;
    let actual = match &storage {
        Storage::FloatArray(_) => Some(array_of(Ty::Float)),
        Storage::IntArray(_) => Some(array_of(Ty::Int)),
        _ => None,
    };
    match actual {
        None => typed_array_foundation(),
        Some(actual) if (offset_ty == Ty::Any || offset_ty == array_of(Ty::Int)) && (value_ty == Ty::Any || value_ty == actual) => Ok(Some((storage, count))),
        Some(_) => err("E_DATA_SOURCE", "The host returned a data source of the wrong type."),
    }
}

/// Share an unchanged typed attribute query's immutable storage after checking owner/type/cardinality.
/// `None` retains the ordinary computed-array path.
pub fn write_source(geometry: GeometryFn, owner: Owner, kind: &str, name: &str, values: &Value, target: &geometry::T) -> Result<Option<geometry::T>, Diagnostic> {
    let Some((storage, count)) = borrowed_storage(geometry, values)? else { return Ok(None) };
    if storage_kind(&storage) != kind {
        return err("E_ATTR_TYPE", &format!("sop/with_attr requires {kind} storage."));
    }
    let wanted = owner_count(target, owner);
    if count != wanted {
        return err(
            "E_ATTR_COUNT",
            &match kind {
                "int" => "Integer attribute count differs from owner count.".to_owned(),
                "text" => "Text attribute count differs from owner count.".to_owned(),
                "float_array" | "int_array" => "CSR row count differs from owner count.".to_owned(),
                _ => format!("{name} needs {wanted} {} values; got {count}.", owner_name(owner)),
            },
        );
    }
    // This transfers immutable RDK storage. Native storage transfers also retain nonfinite planes;
    // computed numeric arrays remain checked.
    place(owner, name, storage, target).map(Some).map_err(attr_err)
}

fn all_finite(data: &[f64]) -> bool {
    data.iter().all(|x| x.is_finite())
}

fn semantic_owned(owner: Owner, name: &str, storage: Storage, g: &geometry::T) -> Result<geometry::T, Diagnostic> {
    place(owner, name, storage, g).map_err(attr_err)
}

/// Write concrete typed arrays into fresh owned storage, checking owner count, storage layout and
/// finite numeric values. `owned_fields`: CSR fields of `values` already fresh (not copied again).
pub fn write_storage(owned_fields: &[&str], grain: i64, owner: Owner, kind: &str, name: &str, values: &Value, g: &geometry::T) -> Result<geometry::T, Diagnostic> {
    let count = owner_count(g, owner);
    match (kind, values) {
        ("int", Value::IntArray(data)) => {
            if data.len() != count {
                return err("E_ATTR_COUNT", "Integer attribute count differs from owner count.");
            }
            semantic_owned(owner, name, Storage::Int(data.clone()), g)
        }
        ("text", Value::TextArray(data)) => {
            if data.len() != count {
                return err("E_ATTR_COUNT", "Text attribute count differs from owner count.");
            }
            semantic_owned(owner, name, Storage::Text(data.clone()), g)
        }
        ("vec2" | "vec3" | "vec4", Value::Record(fields)) => {
            let names: &[&str] = match kind {
                "vec2" => &["x", "y"],
                "vec3" => &["x", "y", "z"],
                _ => &["x", "y", "z", "w"],
            };
            let mut have: Vec<&str> = fields.iter().map(|(k, _)| k.as_str()).collect();
            have.sort();
            let mut want = names.to_vec();
            want.sort();
            if have != want || !fields.iter().all(|(_, v)| matches!(v, Value::Floats(1, _))) {
                return err("E_ATTR_TYPE", &format!("sop/with_attr requires {kind} storage."));
            }
            let planes: Vec<&Arc<Vec<f64>>> = names
                .iter()
                .filter_map(|n| match fields.get_str(n) {
                    Some(Value::Floats(1, d)) => Some(d),
                    _ => None,
                })
                .collect();
            if let Some(bad) = planes.iter().find(|d| d.len() != count) {
                return err("E_ATTR_COUNT", &format!("{name} needs {count} {} values; got {}.", owner_name(owner), bad.len()));
            }
            // the Flow arrays become the planes themselves; only their finiteness is checked
            if !planes.iter().all(|p| all_finite(p)) {
                return err("E_NONFINITE", "Attribute values must be finite.");
            }
            install_planes(owner, kind, name, planes.into_iter().cloned().collect(), g)
        }
        ("float_array" | "int_array", Value::Record(fields)) => match (fields.get_str("offsets"), fields.get_str("values")) {
            (Some(Value::IntArray(offsets)), Some(values)) => {
                if offsets.len() != count + 1 {
                    return err("E_ATTR_COUNT", "CSR row count differs from owner count.");
                }
                let values_owned = owned_fields.contains(&"values");
                match (kind, values) {
                    ("float_array", Value::Floats(1, data)) => {
                        if !values_owned && !all_finite(data) {
                            return err("E_NONFINITE", "Attribute values must be finite.");
                        }
                        let csr = float_array::create_shared(offsets.clone(), data.clone()).map_err(|e| fail("E_ATTR_COUNT", &rerr(&e)))?;
                        semantic_owned(owner, name, Storage::FloatArray(csr), g)
                    }
                    ("int_array", Value::IntArray(data)) => {
                        let csr = int_array::create_shared(offsets.clone(), data.clone()).map_err(|e| fail("E_ATTR_COUNT", &rerr(&e)))?;
                        semantic_owned(owner, name, Storage::IntArray(csr), g)
                    }
                    _ => err("E_ATTR_TYPE", "CSR values do not match the requested storage type."),
                }
            }
            _ => err("E_ATTR_TYPE", "CSR attributes require integer offsets and typed values."),
        },
        _ => {
            let data = match (kind, values) {
                ("float", Value::Floats(1, d)) | ("vec2", Value::Floats(2, d)) | ("vec3", Value::Floats(3, d)) | ("vec4", Value::Floats(4, d)) => Some(d),
                _ => None,
            };
            let Some(values) = data else { return err("E_ATTR_TYPE", &format!("sop/with_attr requires {kind} storage.")) };
            let w = width(kind);
            if values.len() / w != count || values.len() % w != 0 {
                return err("E_ATTR_COUNT", &format!("{name} needs {count} {} values; got {}.", owner_name(owner), values.len() / w));
            }
            if w == 1 {
                if !all_finite(values) {
                    return err("E_NONFINITE", "Attribute values must be finite.");
                }
                return semantic_owned(owner, name, Storage::Float(values.clone()), g);
            }
            if count == 1 {
                if !values[..w].iter().all(|x| x.is_finite()) {
                    return err("E_NONFINITE", "Attribute values must be finite.");
                }
                return install(owner, kind, name, (0..w).map(|c| vec![values[c]]).collect(), g);
            }
            let finite = AtomicBool::new(true);
            let planes = ranges(grain, count, &vec![1; w], |first, last, cols| {
                for i in first..last {
                    for (c, col) in cols.iter_mut().enumerate() {
                        let v = values[i * w + c];
                        if !v.is_finite() {
                            finite.store(false, Ordering::Relaxed);
                        }
                        col[i - first] = v;
                    }
                }
            })?;
            if !finite.load(Ordering::Relaxed) {
                return err("E_NONFINITE", "Attribute values must be finite.");
            }
            install(owner, kind, name, planes, g)
        }
    }
}

/// Write concrete typed arrays into fresh owned storage.
pub fn write(grain: i64, owner: Owner, kind: &str, name: &str, values: &Value, g: &geometry::T) -> Result<geometry::T, Diagnostic> {
    write_storage(&[], grain, owner, kind, name, values, g)
}

/// `[:attribute]`, `[:owner]` and the `[:planes]` record (width and x/y/z/w planes, as
/// `sop/attr_planes` reads them) with the matching float, vec2, vec3 or vec4 storage.
pub fn with_planes(grain: i64, g: &geometry::T, fields: &V::Record) -> Result<geometry::T, Diagnostic> {
    let Some(name) = fields.get_str("attribute").and_then(text_of) else {
        return err("E_ATTR_NAME", "sop/with_planes needs attribute as text.");
    };
    let owner = options(fields.get_str("owner"), fields.get_str("type"))?.0;
    match fields.get_str("planes") {
        Some(Value::Record(planes)) => match planes.get_str("width") {
            Some(Value::Int(w)) if (1..=4).contains(w) => {
                let w = *w as usize;
                let names = &["x", "y", "z", "w"][..w];
                let kind = ["float", "vec2", "vec3", "vec4"][w - 1];
                let values = if w == 1 {
                    planes.get_str("x").cloned().ok_or_else(|| fail("E_ATTR_TYPE", "sop/with_planes needs a planes record."))?
                } else {
                    let mut out = Vec::new();
                    for n in names {
                        out.push(((*n).into(), planes.get_str(n).cloned().ok_or_else(|| fail("E_ATTR_TYPE", "sop/with_planes needs a planes record."))?));
                    }
                    Value::Record(out.into())
                };
                write(grain, owner, kind, &name, &values, g)
            }
            Some(Value::Int(_)) => err("E_ATTR_WIDTH", "Plane width is 1 to 4."),
            _ => err("E_ATTR_TYPE", "sop/with_planes needs an integer width."),
        },
        _ => err("E_ATTR_TYPE", "sop/with_planes needs a planes record."),
    }
}

/// Write finite numeric replacements at a zero/one integer selection. Unselected rows retain
/// matching immutable native storage, including nonfinite bytes; missing or differently typed
/// storage uses the explicit finite default row.
pub fn write_selected(grain: i64, owner: Owner, kind: &str, name: &str, values: &Value, selection: &Value, default: &Value, g: &geometry::T) -> Result<geometry::T, Diagnostic> {
    let w = width(kind);
    let count = owner_count(g, owner);
    let constant = constant_source(values);
    // (row data, constant count)
    let vals: Option<(Arc<Vec<f64>>, Option<usize>)> = match (kind, values) {
        ("float", Value::Floats(1, d)) | ("vec2", Value::Floats(2, d)) | ("vec3", Value::Floats(3, d)) | ("vec4", Value::Floats(4, d)) => {
            Some((d.clone(), None))
        }
        (_, Value::Source(..)) => match &constant {
            Some(Ok((operation, n, value))) if *operation == format!("array/{kind}") => {
                let row = match value {
                    Value::Float(x) => vec![*x],
                    Value::Vec3(x, y, z) => vec![*x, *y, *z],
                    Value::Vec4(x, y, z, q) => vec![*x, *y, *z, *q],
                    _ => Vec::new(),
                };
                (row.len() == w && w > 0).then_some((Arc::new(row), Some(*n as usize)))
            }
            _ => None,
        },
        _ => None,
    };
    let default_row: Option<Vec<f64>> = match (kind, default) {
        ("float", Value::Float(x)) => Some(vec![*x]),
        ("float", Value::Int(x)) => Some(vec![*x as f64]),
        ("vec2", Value::Vec2(x, y)) => Some(vec![*x, *y]),
        ("vec3", Value::Vec3(x, y, z)) => Some(vec![*x, *y, *z]),
        ("vec4", Value::Vec4(x, y, z, q)) => Some(vec![*x, *y, *z, *q]),
        _ => None,
    };
    let (Some((vals, constant_count)), Value::IntArray(selection), Some(default_row)) = (vals, selection, default_row) else {
        return match constant {
            Some(Err(d)) => Err(d),
            _ => err("E_ATTR_TYPE", "Selected writes require numeric arrays, an integer selection and a matching default value."),
        };
    };
    let value_count = constant_count.unwrap_or(vals.len() / w);
    if value_count != count || (constant_count.is_none() && vals.len() % w != 0) {
        return err("E_ATTR_COUNT", &format!("{name} needs {count} {} values; got {value_count}.", owner_name(owner)));
    }
    if selection.len() != count {
        return err("E_ATTR_COUNT", "Attribute selection count differs from owner count.");
    }
    if !selection.iter().all(|&s| s == 0 || s == 1) {
        return err("E_ATTR_SELECTION", "Attribute selection must contain only zero or one.");
    }
    if !(all_finite(&vals) && all_finite(&default_row)) {
        return err("E_NONFINITE", "Attribute values must be finite.");
    }
    let all_selected = constant_count.is_some() && selection.iter().all(|&s| s == 1);
    let held = held_of(owner, name, g);
    let old: Option<Vec<&[f64]>> = match &held {
        Some(h) => match held_storage(h) {
            Ok(s) if storage_kind(s) == kind => columns(s)?,
            _ => None,
        },
        None => None,
    };
    let planes: Vec<Vec<f64>> = if all_selected {
        (0..w).map(|c| {
            let mut plane = V::array_buffer(count)?;
            plane.resize(count, vals[c]);
            Ok(plane)
        }).collect::<Result<_, Diagnostic>>()?
    } else {
        ranges(grain, count, &vec![1; w], |first, last, cols| {
            for i in first..last {
                for (c, col) in cols.iter_mut().enumerate() {
                    col[i - first] = if selection[i] == 1 {
                        let row = if constant_count.is_none() { i * w } else { 0 };
                        vals[row + c]
                    } else {
                        match &old {
                            Some(old) => old[c][i],
                            None => default_row[c],
                        }
                    };
                }
            }
        })?
    };
    install(owner, kind, name, planes, g)
}

/// Consume validated constant-array metadata without dense intermediate storage. Other values
/// return `None` and retain the ordinary writer path.
pub fn write_constant_source(
    grain: i64,
    owner: Owner,
    kind: &str,
    name: &str,
    selection: Option<&Value>,
    default: Option<&Value>,
    values: &Value,
    g: &geometry::T,
) -> Result<Option<geometry::T>, Diagnostic> {
    let Some(result) = constant_source(values) else { return Ok(None) };
    let (operation, count, value) = result?;
    if operation != format!("array/{kind}") {
        return err("E_ATTR_TYPE", &format!("sop/with_attr requires {kind} storage."));
    }
    let wanted = owner_count(g, owner);
    if count != wanted as i64 {
        return err("E_ATTR_COUNT", &format!("{name} needs {wanted} {} values; got {count}.", owner_name(owner)));
    }
    let count = wanted;
    match (selection, default) {
        (Some(selection), Some(default)) => write_selected(grain, owner, kind, name, values, selection, default, g).map(Some),
        (None, None) => match &value {
            Value::Int(n) => {
                let mut data = V::array_buffer(count)?;
                data.resize(count, *n);
                semantic_owned(owner, name, Storage::Int(Arc::new(data)), g).map(Some)
            }
            Value::Text(_) => {
                let Value::TextArray(data) = V::array_init(&Ty::Text, count as i64, &|_| value.clone())? else { unreachable!() };
                semantic_owned(owner, name, Storage::Text(data), g).map(Some)
            }
            Value::Float(_) | Value::Vec3(..) | Value::Vec4(..) => {
                let row = match &value {
                    Value::Float(x) => [*x, 0.0, 0.0, 0.0],
                    Value::Vec3(x,y,z) => [*x,*y,*z,0.0],
                    Value::Vec4(x,y,z,w) => [*x,*y,*z,*w],
                    _ => unreachable!(),
                };
                let planes = row[..width(kind)].iter().map(|&fill| {
                    let mut plane = V::array_buffer(count)?;
                    plane.resize(count, fill);
                    Ok(plane)
                }).collect::<Result<_, Diagnostic>>()?;
                install(owner, kind, name, planes, g).map(Some)
            }
            _ => err("E_ATTR_TYPE", "Constant array fill has the wrong storage."),
        },
        _ => err("E_ATTR_SELECTION", "Selected writes require both selection and default."),
    }
}

// ---- source origins and program preparation ---------------------------------------------------

/// The ordered source-to-topology-origin proof used by [prepare].
pub fn source_origins(sources: &[i64], inputs: &[node::T]) -> Result<Vec<(i64, i64)>, Diagnostic> {
    if sources.len() != inputs.len() {
        return err("E_DATA_SOURCE", "Attribute source ids and inputs must correspond.");
    }
    fn point_origin(n: &node::T, origins: &mut std::collections::HashMap<i64, i64>) -> i64 {
        if let Some(origin) = origins.get(&node::id(n)) {
            return *origin;
        }
        let facts = node::facts(n);
        let input = match facts.cook_mode {
            CookMode::DuplicateInput(i) | CookMode::InPlace(i) | CookMode::InstanceInput(i) | CookMode::Passthrough(i) => Some(i),
            _ => None,
        };
        // a pass-through (a card marker) has its input's elements
        let passthrough = matches!(facts.cook_mode, CookMode::Passthrough(_));
        let origin = match input {
            Some(i) if facts.topology == Topology::Preserved && (passthrough || facts.elementwise != Elementwise::None) => {
                let inputs = build::input_array(n);
                if i >= 0 && (i as usize) < inputs.len() {
                    point_origin(&inputs[i as usize], origins)
                } else {
                    node::id(n)
                }
            }
            _ => node::id(n),
        };
        origins.insert(node::id(n), origin);
        origin
    }
    let mut origins = std::collections::HashMap::new();
    Ok(sources.iter().zip(inputs).map(|(id, n)| (*id, point_origin(n, &mut origins))).collect())
}

/// A normal geometry consumer: cooking it through Session expands upstream packed instances at the
/// existing input boundary. Retain it with its source.
pub fn materialized_source(source: &node::T) -> node::T {
    let made = build::make_geometry(
        build::Args {
            parameters: Vec::new(),
            cook_mode: CookMode::Generic,
            dependencies: D::STATIC,
            inputs: vec![source.clone()],
            ..build::args("flow.capture")
        },
        None,
        Arc::new(|_, _, geometries| Ok(node::GeometryCooked { geometry: geometries[0].clone(), instances: None })),
    );
    build::with_input_use(InputUse::Cpu, &made)
}

type Origin = (flow_check::workspace::Path, Vec<i64>);

fn origin_of(by_source: &[(i64, i64)], id: i64) -> Option<i64> {
    by_source.iter().find(|(k, _)| *k == id).map(|(_, o)| *o)
}

fn captured_args(bindings: &dyn Fn(&str) -> Option<Value>, term: &Term, args: flow_check::term_arena::RangeId) -> Vec<(Symbol, Value)> {
    term.arena().fields(args).iter().filter_map(|field| captured(bindings, &term.child(field.term)).map(|v| (term.symbol(field.name), v))).collect()
}

fn promoted<X: Clone>(args: &[(Symbol, X)], target_of: &dyn Fn(&X) -> X) -> Vec<(Symbol, X)> {
    match args.iter().find(|(k, _)| k == "as_owner") {
        None => args.to_vec(),
        Some((_, target)) => {
            let mut out = vec![("owner".into(), target_of(target))];
            out.extend(args.iter().filter(|(k, _)| k != "owner").cloned());
            out
        }
    }
}

fn owner_origin(by_source: &[(i64, i64)], id: i64, parts: &[&str]) -> Option<Origin> {
    origin_of(by_source, id).map(|o| {
        let mut p: flow_check::workspace::Path = parts.iter().map(|s| (*s).into()).collect();
        p.push(o.to_string().into());
        (p, Vec::new())
    })
}

fn count_source(by_source: &[(i64, i64)], residual: ResidualIdAlias, term: &Term) -> Option<Origin> {
    let view = E::residual::residual_view(residual).ok()?;
    let bindings = |name: &str| view.bindings.iter().find(|(n, _)| n.as_ref() == name).map(|(_, v)| v.clone());
    let topology_component: Option<(String, V::Record)> = match term.node {
        TNode::Get(id) if {
            let inner = term.child(term.arena().get(id).value);
            matches!(inner.node, TNode::Op(op) if inner.name(inner.arena().op(op).op) == "sop/topology")
        } => {
            let get = term.arena().get(id);
            let inner = term.child(get.value);
            let TNode::Op(op) = inner.node else { unreachable!() };
            Some((term.name(get.name).to_owned(), captured_args(&bindings, &inner, inner.arena().op(op).args).into()))
        }
        _ => match captured(&bindings, term) {
            Some(Value::Source(g)) if g.name == "sop/topology" => g.fields.get_str("component").and_then(text_of).map(|c| (c, g.fields.clone())),
            _ => None,
        },
    };
    // a fill of one value per point ([array/int (sop/count g :points) v]) or its index
    // ([array/range (sop/count g :points)]) counts g's points
    fn filled(by_source: &[(i64, i64)], residual: ResidualIdAlias, term: &Term) -> Option<Origin> {
        let view = E::residual::residual_view(residual).ok()?;
        let bindings = |name: &str| view.bindings.iter().find(|(n, _)| n.as_ref() == name).map(|(_, v)| v.clone());
        match term.node {
            TNode::Op(id) if ["array/int", "array/float", "array/vec2", "array/vec3", "array/vec4", "array/range"].contains(&term.name(term.arena().op(id).op)) => {
                match term.arena().fields(term.arena().op(id).args).iter().find(|field| term.name(field.name) == "count").and_then(|field| captured(&bindings, &term.child(field.term))) {
                    Some(Value::Source(g) | Value::Struct(g)) if g.name == "sop/count" => {
                        match (g.fields.get_str("geometry").and_then(geometry_id), g.fields.get_str("element").and_then(text_of)) {
                            (Some(id), Some(element)) if element == "points" => owner_origin(by_source, id, &["@sop-owner", "point"]),
                            _ => None,
                        }
                    }
                    _ => None,
                }
            }
            TNode::Expanded(id) => filled(by_source, residual, &term.child(term.arena().expanded(id).body)),
            TNode::Op(id) if term.name(term.arena().op(id).op) == "exact" && term.arena().fields(term.arena().op(id).args).len() == 1 => {
                count_source(by_source, residual, &term.child(term.arena().fields(term.arena().op(id).args)[0].term))
            }
            TNode::Hof(id) if term.arena().hof(id).kind == HofKind::Map && term.arena().term_ids(term.arena().hof(id).args).len() >= 2 => {
                // a map zips its arrays: when they share an origin it has it
                let arrays = &term.arena().term_ids(term.arena().hof(id).args)[1..];
                match count_source(by_source, residual, &term.child(arrays[0])) {
                    Some(origin) if arrays.iter().all(|&a| count_source(by_source, residual, &term.child(a)).as_ref() == Some(&origin)) => Some(origin),
                    _ => None,
                }
            }
            TNode::RefBinding(..) | TNode::Get(..) => match captured(&bindings, term) {
                Some(Value::Residual(r)) => {
                    let view = E::residual::residual_view(r).ok()?;
                    count_source(by_source, r, &view.term)
                }
                _ => None,
            },
            _ => None,
        }
    }
    let filled = filled(by_source, residual, term);
    if filled.is_some() {
        return filled;
    }
    if let Some((component, args)) = topology_component {
        let id = args.get_str("geometry").and_then(geometry_id)?;
        return match component.as_str() {
            "vertex_points" => owner_origin(by_source, id, &["@sop-owner", "vertex"]),
            "kinds" => owner_origin(by_source, id, &["@sop-owner", "primitive"]),
            "primitive_offsets" => owner_origin(by_source, id, &["@sop-csr-offsets", "primitive"]),
            _ => None,
        };
    }
    let owner_edge = |v: Option<&Option<Value>>| matches!(v, Some(Some(Value::Text(t))) if t.as_ref() == b"edge");
    let (edge, args): (bool, Option<V::Record>) = match term.node {
        TNode::Get(id) if {
            let get = term.arena().get(id);
            let inner = term.child(get.value);
            matches!(term.name(get.name), "a" | "b") && matches!(inner.node, TNode::Op(op) if inner.name(inner.arena().op(op).op) == "sop/edges")
        } => {
            let inner = term.child(term.arena().get(id).value);
            let TNode::Op(op) = inner.node else { unreachable!() };
            (true, Some(captured_args(&bindings, &inner, inner.arena().op(op).args).into()))
        }
        TNode::Op(id) if matches!(term.name(term.arena().op(id).op), "sop/attr" | "sop/group") => {
            let call = term.arena().op(id);
            let op = term.name(call.op);
            let resolved: Vec<(Symbol, Option<Value>)> = term.arena().fields(call.args).iter().map(|field| {
                let t = term.child(field.term);
                (term.symbol(field.name), match t.node {
                    TNode::Text(id) => Some(Value::Text(t.arena().shared_bytes(id))),
                    _ => captured(&bindings, &t),
                })
            }).collect();
            let resolved = if op == "sop/group" { promoted(&resolved, &|x: &Option<Value>| x.clone()) } else { resolved };
            let edge = op == "sop/group" && owner_edge(resolved.iter().find(|(k, _)| k == "owner").map(|(_, v)| v));
            let missing = resolved.iter().any(|(n, v)| ["owner", "type", "as_owner"].contains(&n.as_str()) && v.is_none());
            (edge, if missing { None } else { Some(resolved.into_iter().filter_map(|(n, v)| v.map(|v| (n, v))).collect::<Vec<_>>().into()) })
        }
        _ => match captured(&bindings, term) {
            Some(Value::Struct(g)) if g.name == "sop/attr" => (false, Some(g.fields.clone())),
            Some(Value::Source(g)) if g.name == "sop/attr" || g.name == "sop/attr_checked" => (false, Some(g.fields.clone())),
            Some(Value::Source(g)) if g.name == "sop/edges" => (true, Some(g.fields.clone())),
            Some(Value::Source(g)) if g.name == "sop/group" => {
                let args = match g.fields.get_str("as_owner") {
                    None => g.fields.clone(),
                    Some(target) => {
                        let mut fields = vec![("owner".into(), target.clone())];
                        fields.extend(g.fields.iter().filter(|(key, _)| key != "owner").cloned());
                        fields.into()
                    }
                };
                (matches!(args.get_str("owner"), Some(Value::Text(t)) if t.as_ref() == b"edge"), Some(args))
            }
            _ => (false, None),
        },
    };
    let args = args?;
    let id = args.get_str("geometry").and_then(geometry_id)?;
    if edge {
        return origin_of(by_source, id).map(|o| (vec!["@sop-edges".into(), o.to_string().into()], Vec::new()));
    }
    let (owner, kind) = options(args.get_str("owner"), args.get_str("type")).ok()?;
    if ["float", "int", "vec2", "vec3", "vec4", "text"].contains(&kind.as_str()) {
        owner_origin(by_source, id, &["@sop-owner", owner_name(owner)])
    } else if kind == "float_array" || kind == "int_array" {
        match args.get_str("component") {
            Some(Value::Text(c)) if c.as_ref() == b"offsets" => owner_origin(by_source, id, &["@sop-csr-offsets", owner_name(owner)]),
            Some(Value::Text(c)) if c.as_ref() == b"values" => {
                let name = args.get_str("attribute").and_then(text_of)?;
                Some((vec!["@sop-csr-values".into(), owner_name(owner).into(), name.into(), kind.into(), id.to_string().into()], Vec::new()))
            }
            _ => None,
        }
    } else {
        None
    }
}

type ResidualIdAlias = flow_syntax::value::ResidualId;

/// Use instantiated, parameter-sensitive topology and elementwise facts to prove equal owner-array
/// counts before dynamic multi-input fusion. CSR row offsets and flattened values use separate
/// count origins.
pub fn prepare(
    profile: Option<Arc<flow_ir::flow_ir::profile::T>>,
    strict: bool,
    approx: Option<flow_check::workspace::Paths>,
    sink: Option<Sink>,
    sources: &[i64],
    inputs: &[node::T],
    values: &Value,
) -> Result<executor::Program, Diagnostic> {
    let by_source = source_origins(sources, inputs)?;
    let count = flow_ir::packed::CountSource::new(Arc::new(move |residual, term| count_source(&by_source, residual, term)));
    executor::compile(values, &executor::CompileOptions { trace: None, profile, strict, approx: approx.unwrap_or_default(), sink, count_source: Some(count) })
}

fn columns_of(storage: &Storage) -> Result<Option<Vec<Column>>, Diagnostic> {
    Ok(shared_planes(storage).map(|arcs| arcs.into_iter().map(|data| Column { data, offset: 0, stride: 1 }).collect()))
}

fn borrowed_value(geometry: &GeometryLookup, value: &Value) -> Result<Option<Vec<Column>>, Diagnostic> {
    match value {
        Value::Struct(g) | Value::Source(g) if g.name == "sop/attr" => {
            let args = &g.fields;
            match (args.get_str("geometry").and_then(geometry_id), args.get_str("attribute").and_then(text_of)) {
                (Some(id), Some(name)) => match geometry(id) {
                    None => not_cooked(),
                    Some(g) => {
                        let (owner, kind) = options(args.get_str("owner"), args.get_str("type"))?;
                        let held = typed_storage(owner, &name, &kind, &g)?;
                        columns_of(held_storage(&held)?)
                    }
                },
                _ => Ok(None),
            }
        }
        Value::Residual(r) => match E::residual::residual_view(*r) {
            Ok(view) => borrowed_source(geometry, *r, &view.term),
            Err(_) => Ok(None),
        },
        _ => Ok(None),
    }
}

fn borrowed_source(geometry: &GeometryLookup, residual: ResidualIdAlias, term: &Term) -> Result<Option<Vec<Column>>, Diagnostic> {
    let Ok(view) = E::residual::residual_view(residual) else { return Ok(None) };
    let bindings = |name: &str| view.bindings.iter().find(|(n, _)| n.as_ref() == name).map(|(_, v)| v.clone());
    match term.node {
        TNode::Op(id) if term.name(term.arena().op(id).op) == "sop/attr" => {
            let args = term.arena().fields(term.arena().op(id).args);
            let argument = |name: &str| -> Option<Value> {
                args.iter().find(|field| term.name(field.name) == name).and_then(|field| {
                    let t = term.child(field.term);
                    match t.node {
                        TNode::Text(id) => Some(Value::Text(t.arena().shared_bytes(id))),
                        _ => captured(&bindings, &t),
                    }
                })
            };
            if ["owner", "type"].iter().any(|key| args.iter().any(|field| term.name(field.name) == *key) && argument(key).is_none()) {
                return Ok(None);
            }
            match (argument("geometry"), argument("attribute")) {
                (Some(g), Some(a)) => {
                    let mut fields = vec![("geometry".into(), g), ("attribute".into(), a)];
                    fields.extend(["owner", "type"].iter().filter_map(|k| argument(k).map(|v| ((*k).into(), v))));
                    borrowed_value(geometry, &struct_value("sop/attr", term.ty().clone(), fields.into()))
                }
                _ => Ok(None),
            }
        }
        TNode::Expanded(id) => borrowed_source(geometry, residual, &term.child(term.arena().expanded(id).body)),
        TNode::Bypass(body) => match W::bypass_input(&term.child(body)) {
            Some(input) => borrowed_source(geometry, residual, &input),
            None => Ok(None),
        },
        _ => match captured(&bindings, term) {
            Some(v) => borrowed_value(geometry, &v),
            None => Ok(None),
        },
    }
}

#[allow(clippy::too_many_arguments)]
fn write_planes(
    state: Option<&E::State>,
    elems: Option<&[(Symbol, Value)]>,
    gpu: Option<&gpu::Config>,
    strict: bool,
    resolve: &flow_ir::core_exec::ResolveFn,
    geometry: &GeometryLookup,
    owner: Owner,
    kind: &str,
    name: &str,
    program: &executor::Program,
    target: &geometry::T,
    live: &input::Frame,
) -> Result<Option<geometry::T>, Diagnostic> {
    let Some(region) = executor::packed_root(program) else { return Ok(None) };
    if !flow_ir::packed::elementwise(&region) {
        return Ok(None);
    }
    let w = width(kind);
    if w == 0 || region.outputs.len() != 1 || region.outputs[0].len() != w {
        return Ok(None);
    }
    let is_p = owner == Owner::Point && kind == "vec3" && name == "P";
    use flow_ir::core_ir::region::Instruction as I;
    // A P component that copies a borrowed column may keep the target's own plane. Only then is P
    // viewed: otherwise the view would read back positions a device still holds, for a write that
    // never reads them.
    let copied: Vec<Option<flow_ir::packed::Column>> = region.outputs[0]
        .iter()
        .map(|register| match &region.code[*register as usize] {
            I::Input(input, _, index) if is_p => {
                let (residual, term) = &region.sources[*input as usize];
                match borrowed_source(geometry, *residual, term) {
                    Ok(Some(columns)) => columns.get(*index as usize).cloned(),
                    _ => None,
                }
            }
            _ => None,
        })
        .collect();
    let original = if copied.iter().any(Option::is_some) {
        let view = float3::view::view(geometry::positions(target)).map_err(|e| attr_err(rerr(&e)))?;
        Some([view.x, view.y, view.z])
    } else {
        None
    };
    let count = owner_count(target, owner);
    let source_geometry = geometry.clone();
    let column_source: flow_ir::packed::ColumnSource = Arc::new(move |residual, term| borrowed_source(&source_geometry, residual, term));
    let keep: Vec<bool> = copied
        .iter()
        .enumerate()
        .map(|(c, column)| match (column, &original) {
            (Some(column), Some(original)) => Arc::ptr_eq(&column.data, &original[c]) && column.offset == 0 && column.stride == 1,
            _ => false,
        })
        .collect();
    let columns = keep.iter().map(|k| {
        if *k { Ok(None) } else {
            let mut data = V::array_buffer(count)?;
            data.resize(count, 0.0);
            Ok(Some(data))
        }
    }).collect::<Result<Vec<Option<Vec<f64>>>, Diagnostic>>()?;
    let outputs = Arc::new(Mutex::new(vec![columns]));
    let options = executor::ForceOptions { state: state.cloned(), elems: elems.map(|e| e.to_vec()), resolve: Some(resolve.clone()), strict, ..Default::default() };
    let forced = executor::force_into(&options, gpu.cloned(), column_source, count as i64, outputs.clone(), program, live).map_err(|mut d| {
        if d.code == "E_ARRAY_COUNT" {
            d.code = "E_ATTR_COUNT".to_owned();
        }
        d
    })?;
    if forced.is_none() {
        return Ok(None);
    }
    let mut filled = std::mem::take(&mut outputs.lock().unwrap()[0]);
    if is_p {
        let planes: Vec<Arc<Vec<f64>>> = (0..3).map(|c| match filled[c].take() {
            Some(data) => Arc::new(data),
            None => original.as_ref().expect("a kept plane is the target's")[c].clone(),
        }).collect();
        install_planes(owner, kind, name, planes, target).map(Some)
    } else {
        let planes: Vec<Vec<f64>> = filled.into_iter().map(|p| p.unwrap_or_default()).collect();
        install(owner, kind, name, planes, target).map(Some)
    }
}

#[derive(Clone)]
struct Constant {
    op: &'static op::Op,
    count: executor::Program,
    value: Option<executor::Program>,
}

fn prepare_constant(kind: &str, values: &Value) -> Option<Constant> {
    let constructors = [("array/int", "int"), ("array/text", "text"), ("array/float", "float"), ("array/vec3", "vec3"), ("array/vec4", "vec4")];
    fn find(constructors: &[(&str, &str)], kind: &str, seen: &mut Vec<i64>, residual: ResidualIdAlias, term: &Term) -> Option<(ResidualIdAlias, Term)> {
        match term.node {
            TNode::Expanded(id) => find(constructors, kind, seen, residual, &term.child(term.arena().expanded(id).body)),
            TNode::Op(id) if {
                let op = term.arena().op(id);
                let args = term.arena().fields(op.args);
                term.name(op.op) == "exact" && args.len() == 1 && term.name(args[0].name) == "value"
            } => find(constructors, kind, seen, residual, &term.child(term.arena().fields(term.arena().op(id).args)[0].term)),
            TNode::RefBinding(..) | TNode::Get(..) => {
                let view = E::residual::residual_view(residual).ok()?;
                let bindings = |name: &str| view.bindings.iter().find(|(n, _)| n.as_ref() == name).map(|(_, v)| v.clone());
                match captured(&bindings, term) {
                    Some(Value::Residual(nested)) if !seen.contains(&nested.0) => {
                        seen.push(nested.0);
                        let view = E::residual::residual_view(nested).ok()?;
                        find(constructors, kind, seen, nested, &view.term)
                    }
                    _ => None,
                }
            }
            TNode::Op(id) if constructors.iter().any(|(o, k)| *o == term.name(term.arena().op(id).op) && *k == kind) => Some((residual, term.clone())),
            _ => None,
        }
    }
    let Value::Residual(residual) = values else { return None };
    let view = E::residual::residual_view(*residual).ok()?;
    let (residual, term) = find(&constructors, kind, &mut vec![residual.0], *residual, &view.term)?;
    let TNode::Op(id) = term.node else { unreachable!() };
    let call = term.arena().op(id);
    let operation = term.name(call.op);
    let args = term.arena().fields(call.args);
    let compile = |term: &Term| -> Result<executor::Program, Diagnostic> {
        let id = E::residual::with_bindings(residual, term, &[])?;
        executor::compile(&Value::Residual(id), &executor::CompileOptions { strict: true, ..Default::default() })
    };
    let count = compile(&term.child(args.iter().find(|field| term.name(field.name) == "count")?.term));
    let value = args.iter().find(|field| term.name(field.name) == "value").map(|field| compile(&term.child(field.term)));
    match (count, value) {
        (Ok(count), None) => Some(Constant { op: op::find(&[], &operation, &fctx::value())?, count, value: None }),
        (Ok(count), Some(Ok(value))) => Some(Constant { op: op::find(&[], &operation, &fctx::value())?, count, value: Some(value) }),
        _ => None,
    }
}

#[allow(clippy::too_many_arguments)]
fn write_constant(
    state: Option<&E::State>,
    elems: Option<&[(Symbol, Value)]>,
    resolve: &flow_ir::core_exec::ResolveFn,
    owner: Owner,
    kind: &str,
    name: &str,
    prepared: Option<&Constant>,
    target: &geometry::T,
    live: &input::Frame,
) -> Result<Option<geometry::T>, Diagnostic> {
    let Some(c) = prepared else { return Ok(None) };
    let options = executor::ForceOptions { state: state.cloned(), elems: elems.map(|e| e.to_vec()), resolve: Some(resolve.clone()), strict: true, ..Default::default() };
    let count = executor::force(&c.count, &options, live)?;
    let mut args = vec![("count".into(), count)];
    if let Some(program) = &c.value {
        args.push(("value".into(), executor::force(program, &options, live)?));
    }
    let sample = op::constant_array_descriptor(&c.op.name, &args)?;
    write_constant_source(4096, owner, kind, name, None, None, &sample, target)
}

/// Delete each (owner, pattern) in order, as `sop/delete_attr` does.
pub fn delete_after(deletes: &[(String, String)], cancel_token: &Arc<cancel::T>, g: &geometry::T) -> Result<geometry::T, Diagnostic> {
    let mut g = g.clone();
    for (owner, pattern) in deletes {
        let pattern_for = |selected: &str| Some(if owner == selected { pattern.clone() } else { String::new() });
        let params = rdk_ops::attribute_lifecycle::DeleteParams {
            cancel: Some(cancel_token.clone()),
            reference: None,
            delete_non_selected: false,
            point_pattern: pattern_for("point"),
            vertex_pattern: pattern_for("vertex"),
            primitive_pattern: pattern_for("primitive"),
            detail_pattern: pattern_for("detail"),
        };
        g = rdk_ops::attribute_ops::delete(&params, &g).map_err(|e| fail("E_ATTR_DELETE", &rerror::to_string(&e)))?;
    }
    Ok(g)
}

/// The measured display sinks of a backend (`Gpu::Display` in its evidence): seconds per float the
/// editor spent preparing a host mesh for display, and a resident one.

pub mod display_sink {
    use super::*;

    fn with_rates<R>(evidence: &gpu::Evidence, f: impl FnOnce(&mut gpu::Display) -> R) -> R {
        f(&mut evidence.display.lock().unwrap())
    }

    /// Seconds the editor spent preparing a mesh of `floats` floats for display.
    pub fn observe(evidence: &gpu::Evidence, resident: bool, floats: i64, seconds: f64) {
        if floats > 0 {
            let rate = seconds / floats as f64;
            with_rates(evidence, |r| {
                if resident {
                    r.resident = r.resident.min(rate)
                } else {
                    r.host = r.host.min(rate)
                }
            });
        }
    }

    /// Seconds from a host mesh's frame to its presentation: the renderer's conversion and upload,
    /// which preparation does not see. The smallest rate is kept.
    pub fn observe_draw(evidence: &gpu::Evidence, floats: i64, seconds: f64) {
        if floats > 0 {
            let rate = seconds / floats as f64;
            with_rates(evidence, |r| r.draw = r.draw.min(rate));
        }
    }

    /// Seconds per float (host mesh, resident mesh); infinity while unmeasured. A host mesh's
    /// includes its first draw once seen.
    pub fn rates(evidence: &gpu::Evidence) -> (f64, f64) {
        with_rates(evidence, |r| (r.host + if r.draw < f64::INFINITY { r.draw } else { 0.0 }, r.resident))
    }

    /// The cheaper rate of the two `(size, seconds per unit)` samples nearest `size`, priced at
    /// `size`: a route's first cook pays one-time preparation. `None` below two samples.
    pub fn priced(samples: &[(i64, f64)], size: i64) -> Option<f64> {
        if samples.len() < 2 {
            return None;
        }
        let distance = |n: i64| ((n.max(1) as f64) / (size.max(1) as f64)).ln().abs();
        let mut nearest = samples.to_vec();
        nearest.sort_by(|a, b| distance(a.0).total_cmp(&distance(b.0)));
        let rate = nearest.iter().take(2).fold(f64::INFINITY, |m, (_, r)| m.min(*r));
        Some(rate * size as f64)
    }

    /// Whether a write site with no CPU measurement stays on the device: for its first two priced
    /// cooks, or while the device cannot price it. False: sample the CPU under a budget.
    pub fn device_first(evidence: &gpu::Evidence, site: &FId, device_seconds: Option<f64>) -> bool {
        if device_seconds.is_none() {
            return true;
        }
        with_rates(evidence, |r| {
            let seen = r.devices.get(site).copied().unwrap_or(0);
            if seen >= 2 {
                false
            } else {
                if seen == 0 && r.devices.len() >= 256 {
                    r.devices.clear();
                }
                r.devices.insert(site.to_owned(), seen + 1);
                true
            }
        })
    }

    /// The measured seconds of an attribute write site's CPU route at `count` elements.
    pub fn cpu_write(evidence: &gpu::Evidence, site: &FId, count: i64) -> Option<f64> {
        with_rates(evidence, |r| priced(r.writes.get(site).map_or(&[][..], |v| v.as_slice()), count))
    }

    /// One CPU cook of a write site.
    pub fn observe_cpu_write(evidence: &gpu::Evidence, site: &FId, count: i64, seconds: f64) {
        if count > 0 {
            with_rates(evidence, |r| {
                let mut old = r.writes.get(site).cloned().unwrap_or_default();
                if old.is_empty() && r.writes.len() >= 256 {
                    r.writes.clear();
                }
                old.truncate(7);
                old.insert(0, (count, seconds / count as f64));
                r.writes.insert(site.to_owned(), old);
            });
        }
    }
}

// ---- the node ----------------------------------------------------------------------------------

#[derive(Clone)]
pub struct NodeOptions {
    pub state: Option<E::State>,
    pub reference: bool,
    pub strict: bool,
    pub elems: Option<Vec<(Symbol, Value)>>,
    pub profile: Option<Arc<flow_ir::flow_ir::profile::T>>,
    pub approx: flow_check::workspace::Paths,
    /// the cache identity text of the kernel that built the node (`kernel_source`)
    pub source: String,
    pub gpu: Option<gpu::Config>,
    pub selection: Option<Value>,
    pub default: Option<Value>,
    pub guard: Option<Value>,
    pub prior: Vec<(String, String, Value)>,
    pub owner: Owner,
    pub kind: String,
    pub deletes: Vec<(String, String)>,
}

impl Default for NodeOptions {
    fn default() -> NodeOptions {
        NodeOptions {
            state: None,
            reference: false,
            strict: false,
            elems: None,
            profile: None,
            approx: flow_check::workspace::Paths::new(),
            source: String::new(),
            gpu: None,
            selection: None,
            default: None,
            guard: None,
            prior: Vec::new(),
            owner: Owner::Point,
            kind: "vec3".to_owned(),
            deletes: Vec::new(),
        }
    }
}

struct Kernel {
    clock: Arc<dyn Fn() -> f64 + Send + Sync>,
    state: Option<E::State>,
    reference: bool,
    strict: bool,
    elems: Option<Vec<(Symbol, Value)>>,
    gpu: Option<gpu::Config>,
    guard: Option<Value>,
    prior: Vec<(String, String, Value)>,
    owner: Owner,
    kind: String,
    name: String,
    deletes: Vec<(String, String)>,
    sources: Vec<i64>,
    values: Value,
    selected: bool,
    program: Result<executor::Program, Diagnostic>,
    lone_record: Option<Result<executor::Program, Diagnostic>>,
    owned_fields: Vec<Symbol>,
    constant: Option<Constant>,
    selected_constant: Option<(Constant, Result<executor::Program, Diagnostic>)>,
}

impl Kernel {

    fn cook(&self, node_id: i64, context: &context::T, payloads: &[sop::payload::T]) -> Result<node::Cooked, Diagnostic> {
        let target_geometry = if payloads.is_empty() { None } else { Some(sop::payload::geometry(&payloads[0])?) };
        let geo: GeometryLookup = crate::volume_kernel::geometry_lookup(payloads, &self.sources);
        let vol: crate::volume_kernel::VolumeLookup = crate::volume_kernel::lookup(payloads, &self.sources);
        let all_inputs_host = payloads.iter().all(|p| match p {
            sop::payload::T::Geometry(g) => geometry::releasers(g).is_empty(),
            sop::payload::T::Volume(v) => sop::volume::on_host(v),
            _ => true,
        });
        let resolver: flow_ir::core_exec::ResolveFn = {
            let (g, vl, c) = (geo.clone(), vol.clone(), context.clone());
            crate::lisp_node::resolver(Arc::new(move |v| crate::volume_kernel::resolve(&vl, v).unwrap_or_else(|| resolve(Some(&c), &g, v))))
        };
        let live = context::input(context).clone();
        // the site and count a measured decision asked about, and when it left this cook to the CPU
        let asked: Arc<Mutex<Option<(Arc<gpu::Evidence>, FId, i64)>>> = Arc::new(Mutex::new(None));
        let cpu_began: Mutex<Option<f64>> = Mutex::new(None);
        // set when this cook samples the CPU: when that sample has lost, and its cost
        let probe: Arc<Mutex<Option<(f64, f64)>>> = Arc::new(Mutex::new(None));
        // a cooked [:when] is decided before the values, which may read what it tests for
        let guarded: Result<bool, Diagnostic> = match &self.guard {
            None => Ok(true),
            Some(guard) => E::host::force_reference(guard, &live, self.state.as_ref(), self.elems.as_deref(), Some(resolver.clone())).and_then(|v| match v {
                Value::Bool(b) => Ok(b),
                _ => err("E_ATTR_TYPE", "sop/with_attr :when must be a bool"),
            }),
        };
        let attempt = || -> Result<geometry::T, Diagnostic> {
            let Some(ref target) = target_geometry else {
                return err("E_DATA_SOURCE", "Attribute write needs geometry.");
            };
            if context::cancelled(context) {
                return cancelled_err();
            }
            let guarded = guarded.clone()?;
            let grain = context::grain(context);
            let (owner, kind, name) = (self.owner, self.kind.as_str(), self.name.as_str());
            let mut writes: Vec<(String, String, String)> = self.prior.iter().enumerate().map(|(i, (n, k, _))| (format!("w{i}").into(), n.clone(), k.clone())).collect();
            writes.push(("values".into(), self.name.clone(), self.kind.clone()));
            let write = |install: &dyn Fn(&str, &str, &str, &geometry::T) -> Result<geometry::T, Diagnostic>| -> Result<geometry::T, Diagnostic> {
                let mut g = target.clone();
                for (key, n, k) in &writes {
                    g = install(key, n, k, &g)?;
                }
                Ok(g)
            };
            // the record's outputs kept on the device, installed as deferred storage; `None` leaves
            // it to the CPU
            let on_device = |program: &executor::Program| -> Result<Option<geometry::T>, Diagnostic> {
                let device: Option<Vec<(Symbol, gpu::Planes)>> = if self.reference || self.elems.is_some() || context::device_refused(context, node_id) {
                    None
                } else {
                    let resident: Option<Arc<dyn Fn(&Value) -> Option<(Value, i64)> + Send + Sync>> = if all_inputs_host {
                        None
                    } else {
                        let (g, vl) = (geo.clone(), vol.clone());
                        Some(Arc::new(move |v| crate::volume_kernel::resident_grid(&vl, v).or_else(|| resident_read(&g, v))))
                    };
                    // a display borrows only a mesh resident whole: positions held already or written
                    // here, with this write's other outputs
                    let whole = float3::resident(geometry::positions(target)) || name == "P" || self.prior.iter().any(|(n, _, _)| n == "P");
                    // the CPU route leaves a host or mixed mesh, which the display converts and uploads
                    let cpu_penalty = match (context::cpu_consumers(context, node_id), &self.gpu) {
                        (Some(0), Some(gpu)) if gpu.backend.is_some() && whole => {
                            let g = target;
                            let floats = geometry::point_count(g) * 9 + geometry::primitive_count(g) * 6;
                            let (host, _) = display_sink::rates(&gpu.evidence);
                            if host < f64::INFINITY { host * floats as f64 } else { cost::readback(Some(gpu), floats, 1) }
                        }
                        _ => 0.0,
                    };
                    let cpu_cost: Option<Arc<dyn Fn(&FId, i64) -> Option<f64> + Send + Sync>> = self.gpu.as_ref().filter(|gpu| gpu.backend.is_some()).map(|gpu| gpu.evidence.clone()).map(|evidence| {
                        let asked = asked.clone();
                        Arc::new(move |owner: &FId, count: i64| {
                            let site = owner.clone();
                            *asked.lock().unwrap() = Some((evidence.clone(), site.clone(), count));
                            display_sink::cpu_write(&evidence, &site, count)
                        }) as Arc<dyn Fn(&FId, i64) -> Option<f64> + Send + Sync>
                    });
                    let device_first: Option<Arc<dyn Fn(&FId, i64, Option<f64>) -> bool + Send + Sync>> = self.gpu.as_ref().filter(|gpu| gpu.backend.is_some()).map(|gpu| gpu.evidence.clone()).map(|evidence| {
                        let asked = asked.clone();
                        let probe = probe.clone();
                        let clock = self.clock.clone();
                        let consumers = context::cpu_consumers(context, node_id).unwrap_or(0);
                        Arc::new(move |owner: &FId, count: i64, device_seconds: Option<f64>| {
                            let site = owner.clone();
                            *asked.lock().unwrap() = Some((evidence.clone(), site.clone(), count));
                            // with a declared CPU reader the device route reads back: a write the CPU
                            // is expected to cook faster than the device dispatches measures the CPU first
                            let cpu_first = consumers > 0 && device_seconds.is_some_and(|device| cost::estimate(cost::packed(count), count) < device);
                            if !cpu_first && display_sink::device_first(&evidence, &site, device_seconds) {
                                return true;
                            }
                            let budget = cost::probe_budget(device_seconds.unwrap_or(0.0));
                            *probe.lock().unwrap() = Some((clock() + budget, budget));
                            false
                        }) as Arc<dyn Fn(&FId, i64, Option<f64>) -> bool + Send + Sync>
                    });
                    let options = executor::RecordOptions {
                        state: self.state.clone(),
                        resolve: Some(resolver.clone()),
                        resident,
                        expected_count: Some(owner_count(target, owner) as i64),
                        cpu_consumers: match context::cpu_consumers(context, node_id) {
                            // beside host positions the written field is read back to be drawn
                            Some(0) if !whole => Some(1),
                            readers => readers,
                        },
                        cpu_penalty,
                        cpu_cost,
                        device_first,
                        gpu: self.gpu.clone(),
                    };
                    executor::record_on_device(program, &options, &live)?
                };
                let Some(fields) = device else {
                    *cpu_began.lock().unwrap() = Some((self.clock)());
                    return Ok(None);
                };
                // in flight: the session settles the dispatch before a CPU reader, and recooks this
                // write on the CPU if its status fails
                let kept: Vec<(Symbol, Arc<gpu::Planes>)> = fields.into_iter().map(|(k, p)| (k, Arc::new(p))).collect();
                if let Some((_, first)) = kept.first() {
                    let first = first.clone();
                    context::defer(context, node_id, Box::new(move || first.settle()));
                }
                write(&|key, n, k, g| {
                    let planes = &kept.iter().find(|(f, _)| f == key).expect("record field").1;
                    let count = owner_count(g, owner);
                    if width(k) as i64 == planes.width && planes.count == count as i64 {
                        install_deferred(owner, k, n, planes, g)
                    } else {
                        let _ = planes.settle();
                        let data = planes.materialise()?;
                        let values = match (k, data.len()) {
                            ("int", 1) => {
                                let mut values = V::array_buffer(data[0].len())?;
                                values.extend(data[0].iter().map(|x| *x as i64));
                                Value::IntArray(Arc::new(values))
                            },
                            (_, 1) => float_array(data.into_iter().next().unwrap()),
                            _ => Value::Record(Vec::new().into()),
                        };
                        write_storage(&[], grain, owner, k, n, &values, g)
                    }
                })
                .map(Some)
            };
            // a lone write over data the device holds (a gather of a resident P) stays there
            let lone = || -> Result<Option<geometry::T>, Diagnostic> {
                match &self.lone_record {
                    Some(Ok(program)) => on_device(program),
                    _ => Ok(None),
                }
            };
            let force_options = || executor::ForceOptions {
                state: self.state.clone(),
                elems: self.elems.clone(),
                resolve: Some(resolver.clone()),
                reference: self.reference,
                strict: self.strict,
                ..Default::default()
            };
            if !guarded {
                return Ok(target.clone());
            }
            if !self.prior.is_empty() {
                let program = self.program.clone()?;
                if let Some(g) = on_device(&program)? {
                    return Ok(g);
                }
                return match executor::force(&program, &force_options(), &live)? {
                    Value::Record(fields) => write(&|key, n, k, g| {
                        let owned: Vec<&str> = if key == "values" { self.owned_fields.iter().map(|name| name.as_str()).collect() } else { Vec::new() };
                        let value = fields.get_str(key).ok_or_else(|| fail("E_ATTR_TYPE", "A fused write's data must be a record."))?;
                        write_storage(&owned, grain, owner, k, n, value, g)
                    }),
                    _ => err("E_ATTR_TYPE", "A fused write's data must be a record."),
                };
            }
            let program = self.program.clone()?;
            if self.selected {
                let force = |program: &executor::Program| executor::force(program, &force_options(), &live);
                let fields = match &self.selected_constant {
                    None => force(&program)?,
                    Some((c, rest)) => {
                        let mut args = vec![("count".into(), force(&c.count)?)];
                        if let Some(v) = &c.value {
                            args.push(("value".into(), force(v)?));
                        }
                        let count = op::constant_array_descriptor(&c.op.name, &args)?;
                        let rest = rest.clone()?;
                        match force(&rest)? {
                            Value::Record(mut fields) => {
                                fields.insert(0, ("values".into(), count));
                                Value::Record(fields)
                            }
                            _ => return err("E_ATTR_TYPE", "Selected write data must be a record."),
                        }
                    }
                };
                let Value::Record(fields) = fields else { return err("E_ATTR_TYPE", "Selected write data must be a record.") };
                return match (fields.get_str("values"), fields.get_str("selection"), fields.get_str("default")) {
                    (Some(values), Some(selection), Some(default)) => {
                        if context::cancelled(context) {
                            cancelled_err()
                        } else {
                            write_selected(grain, owner, kind, name, values, selection, default, target)
                        }
                    }
                    _ => err("E_ATTR_SELECTION", "Selected writes require both selection and default."),
                };
            }
            if let Some(g) = lone()? {
                return Ok(g);
            }
            let borrowed = write_source(&*geo, owner, kind, name, &self.values, target)?;
            let direct = match borrowed {
                Some(g) => Some(g),
                None if self.reference => None,
                None => match write_constant(self.state.as_ref(), self.elems.as_deref(), &resolver, owner, kind, name, self.constant.as_ref(), target, &live)? {
                    Some(g) => Some(g),
                    None => write_planes(self.state.as_ref(), self.elems.as_deref(), self.gpu.as_ref(), self.strict, &resolver, &geo, owner, kind, name, &program, target, &live)?,
                },
            };
            if context::cancelled(context) {
                return cancelled_err();
            }
            if let Some(g) = direct {
                return Ok(g);
            }
            let values = executor::force(&program, &force_options(), &live)?;
            if context::cancelled(context) {
                return cancelled_err();
            }
            let owned: Vec<&str> = self.owned_fields.iter().map(|name| name.as_str()).collect();
            write_storage(&owned, grain, owner, kind, name, &values, target)
        };
        let expired: Arc<dyn Fn() -> bool + Send + Sync> = {
            let (probe, clock) = (probe.clone(), self.clock.clone());
            let cancel = context::cancel_token(context).clone();
            Arc::new(move || cancel::is_cancelled(&cancel) || probe.lock().unwrap().is_some_and(|(stop, _)| clock() > stop))
        };
        let mut outcome: Option<Result<geometry::T, Diagnostic>> = None;
        let completed = E::with_interrupt(expired, &mut || outcome = Some(attempt()));
        let result = match outcome {
            Some(result) if completed => result,
            _ => {
                // the CPU has lost: this is its measurement, and the cook runs on the device
                let (asked_now, probe_now) = (asked.lock().unwrap().clone(), *probe.lock().unwrap());
                if let (Some((evidence, site, count)), Some((_, budget))) = (asked_now, probe_now) {
                    display_sink::observe_cpu_write(&evidence, &site, count, budget);
                    display_sink::observe_cpu_write(&evidence, &site, count, budget);
                }
                *probe.lock().unwrap() = None;
                *cpu_began.lock().unwrap() = None;
                attempt()
            }
        };
        let (asked_now, began) = (asked.lock().unwrap().clone(), *cpu_began.lock().unwrap());
        if let (Some((evidence, site, count)), Some(began), Ok(_)) = (asked_now, began, &result) {
            display_sink::observe_cpu_write(&evidence, &site, count, (self.clock)() - began);
        }
        let result = if self.deletes.is_empty() { result } else { result.and_then(|g| delete_after(&self.deletes, context::cancel_token(context), &g)) };
        result.map(|geometry| node::Cooked { payload: sop::payload::T::Geometry(geometry), instances: None })
    }
}

pub fn node(clock: Option<Arc<dyn Fn() -> f64 + Send + Sync>>, o: &NodeOptions, name: &str, values: &Value, sources: &[i64], inputs: &[node::T]) -> node::T {
    let (o, values, sources, inputs) = (o.clone(), values.clone(), sources.to_vec(), inputs.to_vec());
    let source = o.source.clone();
    let source = source.as_str();
    let clock = clock.unwrap_or_else(|| Arc::new(|| std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).map_or(0.0, |d| d.as_secs_f64())));
    let selected = o.selection.is_some() || o.default.is_some();
    assert!(!(selected && !o.prior.is_empty()), "Attribute_kernel.node: a selected write with prior");
    let data = if !o.prior.is_empty() {
        // a fused chain's writes, one record program: the earlier ones, then this one
        let mut fields: Vec<(Symbol, Value)> = o.prior.iter().enumerate().map(|(i, (_, _, v))| (format!("w{i}").into(), v.clone())).collect();
        fields.push(("values".into(), values.clone()));
        Value::Record(fields.into())
    } else if !selected {
        values.clone()
    } else {
        let mut fields = vec![("values".into(), values.clone())];
        fields.extend(o.selection.clone().map(|v| ("selection".into(), v)));
        fields.extend(o.default.clone().map(|v| ("default".into(), v)));
        Value::Record(fields.into())
    };
    let program = prepare(o.profile.clone(), o.strict, Some(o.approx.clone()), Some(Sink::SopInput), &sources, &inputs, &data);
    // a lone write as a one-field record, for the device (Executor::record_on_device)
    let lone_record = match &o.gpu {
        Some(gpu) if gpu.fast && gpu.backend.is_some() && o.prior.is_empty() && !selected && !o.reference => Some(prepare(
            o.profile.clone(),
            o.strict,
            Some(o.approx.clone()),
            Some(Sink::SopInput),
            &sources,
            &inputs,
            &Value::Record(vec![("values".into(), values.clone())].into()),
        )),
        _ => None,
    };
    let owned_fields = if o.strict && !o.reference && (o.kind == "float_array" || o.kind == "int_array") {
        program.as_ref().map(executor::fresh_csr_fields).unwrap_or_default()
    } else {
        Vec::new()
    };
    let constant = if o.reference { None } else { prepare_constant(&o.kind, &values) };
    let selected_constant = match (selected, constant.clone(), &o.selection, &o.default) {
        (true, Some(constructor), Some(selection), Some(default)) => Some((
            constructor,
            prepare(None, o.strict, None, None, &sources, &inputs, &Value::Record(vec![("selection".into(), selection.clone()), ("default".into(), default.clone())].into())),
        )),
        _ => None,
    };
    let key = |v: &Value| V::key_of(&|id| E::residual::residual_id(id), v);
    let mut parameters = format!(
        "{};{};{};{};{};{};",
        source,
        owner_name(o.owner),
        o.kind,
        name,
        o.prior.iter().map(|(n, k, _)| format!("{n}:{k}")).collect::<Vec<_>>().join(","),
        o.deletes.iter().map(|(ow, p)| format!("{ow}:{p}")).collect::<Vec<_>>().join(","),
    )
    .into_bytes();
    parameters.extend(key(&data));
    if let Some(guard) = &o.guard {
        parameters.extend(b";when ");
        parameters.extend(key(guard));
    }
    if let Some(elems) = &o.elems {
        parameters.extend(key(&Value::Record(elems.clone().into())));
    }
    if let Some(state) = &o.state {
        write!(parameters, "{}", E::state_stamp(state)).unwrap();
    }
    let deps = dependencies(&match &o.guard {
        None => data.clone(),
        Some(g) => Value::Record(vec![("d".into(), data.clone()), ("w".into(), g.clone())].into()),
    });
    let reads_of = if selected {
        let mut r = reads(&data);
        r.push(name.to_owned());
        sorted_unique(r)
    } else {
        reads(&data)
    };
    let writes = sorted_unique(o.prior.iter().map(|(n, _, _)| n.clone()).chain(std::iter::once(name.to_owned())).chain(o.deletes.iter().map(|(_, p)| p.clone())).collect());
    let deletes_empty = o.deletes.is_empty();
    let owner = o.owner;
    let kernel = Arc::new(Kernel {
        clock,
        state: o.state,
        reference: o.reference,
        strict: o.strict,
        elems: o.elems,
        gpu: o.gpu,
        guard: o.guard,
        prior: o.prior,
        owner: o.owner,
        kind: o.kind,
        name: name.to_owned(),
        deletes: o.deletes,
        sources,
        values,
        selected,
        program,
        lone_record,
        owned_fields,
        constant,
        selected_constant,
    });
    let made = build::make(
        build::Args {
            label: Some(format!("Write {name}")),
            parameters,
            cook_mode: CookMode::DuplicateInput(0),
            dependencies: deps,
            inputs,
            ..build::args("flow.with_attr")
        },
        None,
        Arc::new(move |node_id, context, payloads| kernel.cook(node_id, context, payloads)),
    );
    // a write that reads no attribute and deletes none carries its input's storage through unread
    let mut facts: Facts = node::facts(&made).clone();
    facts.elementwise = match owner {
        Owner::Point => Elementwise::Points,
        Owner::Primitive => Elementwise::Primitives,
        _ => Elementwise::None,
    };
    facts.topology = Topology::Preserved;
    let forward = reads_of.is_empty() && deletes_empty;
    facts.reads = reads_of;
    facts.writes = writes;
    let made = build::with_facts(facts, &made);
    build::with_input_use(if forward { InputUse::Forward(0) } else { InputUse::Cpu }, &made)
}

fn cancelled_err<X>() -> Result<X, Diagnostic> {
    err("E_CANCELLED", "Attribute kernel cancelled.")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn native_attribute_capacity_fails_before_fill() {
        let count = V::array_max_length(&Ty::Float).unwrap() + 1;
        assert_eq!(interleave(count, &[&[]], 97).unwrap_err().code, "E_ARRAY_MEMORY");
        for (count, stride) in [(usize::MAX, 2), (isize::MAX as usize / 8 + 1, 1)] {
            assert_eq!(ranges(97, count, &[stride], |_, _, _| panic!("oversized storage reached fill")).unwrap_err().code, "E_ARRAY_MEMORY");
        }
        assert_eq!(ranges(97, 0, &[4], |_, _, _| panic!("empty storage reached fill")).unwrap(), vec![Vec::<f64>::new()]);
    }

    use rdk_core::topology;
use rdk_ops::line_geometry;

    /// Describe positions and attributes as exact payload bytes, excluding groups.
    fn bits(g: &geometry::T) -> Vec<u64> {
        let mut out = Vec::new();
        let view = float3::view::view(geometry::positions(g)).unwrap();
        for plane in [&view.x, &view.y, &view.z] {
            out.extend(plane.iter().map(|x| x.to_bits()));
            out.push(u64::MAX);
        }
        for item in geometry::attributes(g) {
            out.push(attribute::owner(&item) as u64);
            out.extend(attribute::name(&item).bytes().map(u64::from));
            out.push(u64::MAX - 1);
            match attribute::storage(&item).unwrap() {
                Storage::Float(v) => out.extend(v.iter().map(|x| x.to_bits())),
                Storage::Int(v) => out.extend(v.iter().map(|x| *x as u64)),
                Storage::Text(v) => v.iter().for_each(|s| out.extend(s.iter().copied().map(u64::from))),
                Storage::Float2(v) => {
                    let w = float2::view::view(&v);
                    [&w.x, &w.y].iter().for_each(|p| out.extend(p.iter().map(|x| x.to_bits())))
                }
                Storage::Float3(v) => {
                    let w = float3::view::view(&v).unwrap();
                    [&w.x, &w.y, &w.z].iter().for_each(|p| out.extend(p.iter().map(|x| x.to_bits())))
                }
                Storage::Float4(v) => {
                    let w = float4::view::view(&v);
                    [&w.x, &w.y, &w.z, &w.w].iter().for_each(|p| out.extend(p.iter().map(|x| x.to_bits())))
                }
                Storage::IntArray(v) => {
                    let w = int_array::view::view(&v);
                    out.extend(w.offsets.iter().map(|x| *x as u64));
                    out.extend(w.values.iter().map(|x| *x as u64));
                }
                Storage::FloatArray(v) => {
                    let w = float_array::view::view(&v);
                    out.extend(w.offsets.iter().map(|x| *x as u64));
                    out.extend(w.values.iter().map(|x| x.to_bits()));
                }
            }
            out.push(u64::MAX - 2);
        }
        out
    }

    fn points(n: usize) -> geometry::T {
        line_geometry::points(&(0..n).map(|i| (i as f64, 0.0, 0.0)).collect::<Vec<_>>()).unwrap()
    }

    fn pack(width: usize, planes: &[Vec<f64>]) -> Storage {
        make_storage(["float", "vec2", "vec3", "vec4"][width - 1], shared(planes.to_vec())).unwrap()
    }

    fn array(width: usize, values: Vec<f64>) -> Value {
        wide_array(width, values)
    }

    fn row(width: usize, v: &[f64]) -> Value {
        match width {
            1 => Value::Float(v[0]),
            2 => Value::Vec2(v[0], v[1]),
            3 => Value::Vec3(v[0], v[1], v[2]),
            _ => Value::Vec4(v[0], v[1], v[2], v[3]),
        }
    }

    fn with_attr(g: &geometry::T, owner: Owner, name: &str, storage: Storage) -> geometry::T {
        geometry::with_attribute(attribute::create_owned(name, owner, storage).unwrap(), g).unwrap()
    }

    fn on_domains(domains: i64, work: &(dyn Fn() + Send + Sync)) {
        parallel::run_unit(Some(domains), &|| {
            work();
            Ok(())
        })
        .unwrap();
    }

    fn no_geometry() -> GeometryLookup {
        Arc::new(|_| None)
    }

    fn code<X>(r: Result<X, Diagnostic>) -> String {
        match r {
            Err(d) => d.code,
            Ok(_) => panic!("expected an error"),
        }
    }

    /// Selected attribute writes: all numeric owners, native nonfinite untouched bytes, explicit
    /// defaults and one/eight-domain ownership/refusals.
    #[test]
    fn selected_writes_all_numeric_owners() {
        for count in [0usize, 6, 32769] {
            let mut base = points(count);
            if count == 6 {
                let t = topology::create_owned(6, vec![0, 1, 2, 3, 4, 5], vec![0, 3, 6], vec![topology::PrimitiveKind::Polygon; 2]).unwrap();
                base = geometry::create(geometry::positions(&base).clone(), t, None, None, None).unwrap();
            }
            let owners: Vec<(Owner, usize)> = if count == 6 {
                vec![(Owner::Point, 6), (Owner::Vertex, 6), (Owner::Primitive, 2), (Owner::Detail, 1)]
            } else {
                vec![(Owner::Point, count)]
            };
            for (owner, count) in owners {
                for (kind, width) in [("float", 1usize), ("vec2", 2), ("vec3", 3), ("vec4", 4)] {
                    let replacements: Vec<f64> = (0..count * width).map(|i| if i % width == 0 { -0.0 } else { (i % width) as f64 + 0.25 }).collect();
                    let defaults: Vec<f64> = (0..width).map(|i| i as f64 + 0.75).collect();
                    let values = array(width, replacements.clone());
                    let default = row(width, &defaults);
                    let special = [f64::from_bits(0x7ff8000000001234), f64::INFINITY, f64::NEG_INFINITY, -0.0];
                    let old: Vec<Vec<f64>> = (0..width)
                        .map(|c| (0..count).map(|i| if c == width - 1 { special[i % 4] } else { i as f64 + c as f64 }).collect())
                        .collect();
                    for mode in ["absent", "wrong", "matching"] {
                        let original = match mode {
                            "absent" => base.clone(),
                            "wrong" => with_attr(&base, owner, "selected", Storage::Int(Arc::new(vec![7; count]))),
                            _ => with_attr(&base, owner, "selected", pack(width, &old)),
                        };
                        let before = bits(&original);
                        let selects: [&dyn Fn(usize) -> i64; 3] = [&|_| 0, &|_| 1, &|i| (i % 2) as i64];
                        for select in selects {
                            let mask: Vec<i64> = (0..count).map(select).collect();
                            let expected_planes: Vec<Vec<f64>> = (0..width)
                                .map(|c| {
                                    (0..count)
                                        .map(|i| {
                                            if mask[i] == 1 {
                                                replacements[i * width + c]
                                            } else if mode == "matching" {
                                                old[c][i]
                                            } else {
                                                defaults[c]
                                            }
                                        })
                                        .collect()
                                })
                                .collect();
                            let expected = bits(&with_attr(&original, owner, "selected", pack(width, &expected_planes)));
                            for domains in [1, 8] {
                                on_domains(domains, &|| {
                                    let out = write_selected(97, owner, kind, "selected", &values, &Value::IntArray(Arc::new(mask.clone())), &default, &original).unwrap();
                                    assert_eq!(bits(&out), expected);
                                    assert_eq!(bits(&original), before);
                                });
                            }
                        }
                        let invalid = |selection: Value, default: &Value, values: &Value, want: &str| {
                            assert_eq!(code(write_selected(97, owner, kind, "selected", values, &selection, default, &original)), want);
                            assert_eq!(bits(&original), before);
                        };
                        invalid(Value::IntArray(Arc::new(vec![0; count + 1])), &default, &values, "E_ATTR_COUNT");
                        invalid(Value::IntArray(Arc::new(vec![0; count])), &Value::Text(b"wrong".as_slice().into()), &values, "E_ATTR_TYPE");
                        if count > 0 {
                            invalid(Value::IntArray(Arc::new(vec![2; count])), &default, &values, "E_ATTR_SELECTION");
                            let mut bad = replacements.clone();
                            bad[0] = f64::NAN;
                            invalid(Value::IntArray(Arc::new(vec![0; count])), &default, &array(width, bad.clone()), "E_NONFINITE");
                            let mut late = vec![0; count];
                            late[count - 1] = -1;
                            invalid(Value::IntArray(Arc::new(late)), &default, &array(width, bad), "E_ATTR_SELECTION");
                        }
                    }
                }
            }
        }
    }

    /// CSR writer finite scan: empty/finite signed-zero owned rows and first/last nonfinite refusals.
    #[test]
    fn csr_writer_finite_scan() {
        let geo = points(1);
        let write = |data: &[f64]| {
            write(97, Owner::Point, "float_array", "csr", &Value::Record(vec![("offsets".into(), Value::IntArray(Arc::new(vec![0, data.len() as i64]))), ("values".into(), float_array(data.to_vec()))].into()), &geo)
        };
        let data = [-0.0, 0.0, f64::MAX];
        let written = write(&data).unwrap();
        let stored = geometry::find_attribute(Owner::Point, "csr", &written).unwrap();
        match attribute::view::storage(&stored).unwrap() {
            Storage::FloatArray(s) => {
                let s = float_array::view::view(s);
                assert_eq!(&*s.offsets, &[0, 3]);
                for (i, x) in s.values.iter().enumerate() {
                    assert_eq!(x.to_bits(), data[i].to_bits());
                }
            }
            _ => panic!("not a CSR attribute"),
        }
        for (index, value) in [(0, f64::NAN), (2, f64::INFINITY), (2, f64::NEG_INFINITY)] {
            let mut invalid = data;
            invalid[index] = value;
            let d = write(&invalid).err().expect("nonfinite refused");
            assert!(d.code == "E_NONFINITE" && d.message == "Attribute values must be finite.");
        }
        assert!(geometry::find_attribute(Owner::Point, "csr", &geo).is_none());
        let empty = write_storage(
            &[],
            97,
            Owner::Point,
            "float_array",
            "csr",
            &Value::Record(vec![("offsets".into(), Value::IntArray(Arc::new(vec![0]))), ("values".into(), float_array(vec![]))].into()),
            &points(0),
        );
        assert!(empty.is_ok());
    }

    fn input_node(original: &geometry::T) -> node::T {
        let held = original.clone();
        build::make_geometry(
            build::Args { cook_mode: CookMode::Generator, ..build::args("test.xyz_write") },
            None,
            Arc::new(move |_, _, _| Ok(node::GeometryCooked { geometry: held.clone(), instances: None })),
        )
    }

    fn cook(session: &mut sop::session::T, domains: i64, node: &node::T) -> Result<geometry::T, Diagnostic> {
        let context = context::create(context::Options { domains: Some(domains), grain: Some(257), time: Some(0.0), ..Default::default() }).unwrap();
        sop::session::cook(session, None, &context, node).and_then(|o| sop::payload::geometry(&o.payload))
    }

    /// XYZ attribute writes: empty/multi-block, signed-zero/domain bytes, ownership and error
    /// immutability.
    #[test]
    fn xyz_attribute_writes_by_domain() {
        for count in [0usize, 1, 32769] {
            let original = points(count);
            let before = bits(&original);
            let input = input_node(&original);
            let values: Vec<f64> = (0..count * 3)
                .map(|j| {
                    if j % 17 == 0 {
                        -0.0
                    } else {
                        match j % 3 {
                            0 => (j / 3) as f64 + 0.125,
                            1 => -((j / 3) as f64) - 0.25,
                            _ => (j / 3) as f64 * 0.5 + 0.375,
                        }
                    }
                })
                .collect();
            let mut first: Option<Vec<u64>> = None;
            for domains in [1, 8] {
                let mut session = sop::session::create(32, 64 * 1024 * 1024).unwrap();
                let source = values.clone();
                let node_for = |v: Vec<f64>| node(None, &NodeOptions { source: "xyz-write".into(), ..Default::default() }, "Cd", &Value::Floats(3, Arc::new(v)), &[0], &[input.clone()]);
                let output = cook(&mut session, domains, &node_for(source.clone())).unwrap();
                let packed = float3::view::view(&match attribute::storage(&geometry::find_attribute(Owner::Point, "Cd", &output).unwrap()).unwrap() {
                    Storage::Float3(p) => p,
                    _ => panic!("Cd is vec3"),
                })
                .unwrap();
                for i in 0..count {
                    assert_eq!(packed.x[i].to_bits(), values[3 * i].to_bits());
                    assert_eq!(packed.y[i].to_bits(), values[3 * i + 1].to_bits());
                    assert_eq!(packed.z[i].to_bits(), values[3 * i + 2].to_bits());
                }
                let b = bits(&output);
                match &first {
                    None => first = Some(b.clone()),
                    Some(f) => assert_eq!(*f, b),
                }
                assert_eq!(source, values);
                assert!(bits(&output) == b && bits(&original) == before);
                let mut failure = |v: Vec<f64>, want: &str| {
                    let d = cook(&mut session, domains, &node_for(v)).err().expect("write refused");
                    assert_eq!(d.code, want);
                    assert_eq!(bits(&original), before);
                };
                failure(vec![0.0; count * 3 + 3], "E_ATTR_COUNT");
                if count > 0 {
                    let mut bad = values.clone();
                    *bad.last_mut().unwrap() = f64::INFINITY;
                    failure(bad, "E_NONFINITE");
                }
                sop::session::close(&mut session);
            }
        }
    }

    /// Constant storage descriptors: full/selected numeric and exact Int/Text, resolver backstop,
    /// malformed types, at 1/4/8 domains.
    #[test]
    fn constant_storage_descriptors() {
        let geo = no_geometry();
        for count in [0usize, 1, 32769] {
            let original = points(count);
            let before = bits(&original);
            let fills: Vec<(&str, Value)> = vec![
                ("float", Value::Float(-0.0)),
                ("vec3", Value::Vec3(-0.0, 1.0, f64::from_bits(1))),
                ("vec4", Value::Vec4(-0.0, 1.0, 2.0, f64::from_bits(1))),
                ("int", Value::Int(9007199254740993)),
                ("text", Value::Text("猫😀".as_bytes().into())),
            ];
            for (kind, fill) in fills {
                let name = format!("array/{kind}");
                let args = vec![("count".into(), Value::Int(count as i64)), ("value".into(), fill.clone())];
                let marker = op::constant_array_descriptor(&name, &args).unwrap();
                if kind == "float" {
                    let selection = Value::IntArray(Arc::new(vec![1; count]));
                    assert_eq!(code(write_selected(97, Owner::Point, kind, "constant", &marker, &selection, &Value::Float(f64::NAN), &original)), "E_NONFINITE");
                    assert_eq!(bits(&original), before);
                }
                let dense = (op::find(&[], &name, &fctx::value()).unwrap().body)(&input::at_time(0.0), &|_, _| unreachable!(), &args).unwrap();
                let resolved = resolve(None, &geo, &marker).unwrap();
                let key = |v: &Value| V::key_of(&|id| E::residual::residual_id(id), v);
                assert_eq!(key(&resolved), key(&dense));
                for domains in [1, 4, 8] {
                    on_domains(domains, &|| {
                        let actual = write_constant_source(97, Owner::Point, kind, "constant", None, None, &marker, &original).unwrap().unwrap();
                        let expected = write(97, Owner::Point, kind, "constant", &dense, &original).unwrap();
                        assert_eq!(bits(&actual), bits(&expected));
                        if ["float", "vec3", "vec4"].contains(&kind) {
                            let selects: [&dyn Fn(usize) -> i64; 3] = [&|_| 0, &|_| 1, &|i| (i % 2) as i64];
                            for select in selects {
                                let selection = Value::IntArray(Arc::new((0..count).map(select).collect()));
                                let actual = write_constant_source(97, Owner::Point, kind, "constant", Some(&selection), Some(&fill), &marker, &original).unwrap().unwrap();
                                let expected = write_selected(97, Owner::Point, kind, "constant", &dense, &selection, &fill, &original).unwrap();
                                assert_eq!(bits(&actual), bits(&expected));
                            }
                        }
                        assert_eq!(bits(&original), before);
                    });
                }
            }
        }
        for source in [
            source_value("$core/constant-array/array/vec4", array_of(Ty::Int), vec![("count".into(), Value::Int(1)), ("value".into(), Value::Vec4(0.0, 0.0, 0.0, 0.0))].into()),
            source_value("$core/constant-array/array/vec4", array_of(Ty::Vec4), vec![].into()),
            source_value("$core/constant-array/missing", array_of(Ty::Float), vec![("count".into(), Value::Int(1))].into()),
        ] {
            assert_eq!(code(resolve(None, &geo, &source)), "E_ARRAY_TYPE");
        }
    }

    fn planar_record(planes: &[Vec<f64>]) -> Value {
        Value::Record(planes.iter().enumerate().map(|(i, d)| (["x", "y", "z", "w"][i].into(), float_array(d.clone()))).collect::<Vec<_>>().into())
    }

    fn planar_oracle(owner: Owner, name: &str, planes: &[Vec<f64>], original: &geometry::T) -> geometry::T {
        let storage = pack(planes.len(), planes);
        if owner == Owner::Point && name == "P" {
            match storage {
                Storage::Float3(p) => geometry::with_positions(p, original).unwrap(),
                _ => panic!("P is vec3"),
            }
        } else {
            with_attr(original, owner, name, storage)
        }
    }

    /// Validate all planar attribute owners/vector widths, exact native payload bytes, capacity types and equal 1/4/8-domain errors.
    #[test]
    fn full_planar_attributes() {
        for n in [0usize, 1, 6, 32769] {
            let mut base = points(n);
            if n == 6 {
                let t = topology::create_owned(6, vec![0, 1, 2, 3, 4, 5], vec![0, 3, 6], vec![topology::PrimitiveKind::Polygon, topology::PrimitiveKind::OpenPolyline]).unwrap();
                base = geometry::create(geometry::positions(&base).clone(), t, None, None, None).unwrap();
            }
            let raw = attribute::create_owned("untouched", Owner::Detail, Storage::Float(Arc::new(vec![f64::from_bits(0x7ff8000000001234)]))).unwrap();
            let text = attribute::create_owned("bytes", Owner::Detail, Storage::Text(Arc::new(vec!["é".as_bytes().to_vec()].into()))).unwrap();
            let matrix = float_array::create_owned(vec![0, 16], (0..16).map(|i| if i == 0 { -0.0 } else { i as f64 }).collect()).unwrap();
            let mut original = base;
            for a in [raw, text, attribute::create_owned("matrix", Owner::Detail, Storage::FloatArray(matrix)).unwrap()] {
                original = geometry::with_attribute(a, &original).unwrap();
            }
            let before = bits(&original);
            let owners = [
                (Owner::Point, "point", n),
                (Owner::Vertex, "vertex", geometry::vertex_count(&original) as usize),
                (Owner::Primitive, "primitive", geometry::primitive_count(&original) as usize),
                (Owner::Detail, "detail", 1),
            ];
            for (owner, owner_label, count) in owners {
                for (kind, width) in [("vec2", 2usize), ("vec3", 3), ("vec4", 4)] {
                    let data: Vec<Vec<f64>> = (0..width)
                        .map(|c| (0..count).map(|i| if i % 3 == 0 { -0.0 } else if i % 3 == 1 { f64::from_bits(1) } else { c as f64 + i as f64 * 0.125 }).collect())
                        .collect();
                    let values = planar_record(&data);
                    let expected = bits(&planar_oracle(owner, "planes", &data, &original));
                    let grains: &[i64] = if count > 6 { &[97, 4096] } else { &[1, 97, 4096] };
                    for domains in [1, 4, 8] {
                        for grain in grains {
                            on_domains(domains, &|| {
                                let output = write(*grain, owner, kind, "planes", &values, &original).unwrap();
                                assert!(bits(&output) == expected && bits(&original) == before);
                            });
                        }
                    }
                    let error = |values: &Value, want: &str, message: Option<String>| {
                        let d = write(97, owner, kind, "bad", values, &original).err().expect("refused");
                        assert_eq!(d.code, want);
                        if let Some(m) = message {
                            assert_eq!(d.message, m);
                        }
                    };
                    let Value::Record(fields) = &values else { unreachable!() };
                    let rest: Vec<_> = fields.iter().skip(1).cloned().collect();
                    let mut extra = vec![("extra".into(), float_array(vec![]))];
                    extra.extend(fields.clone());
                    let mut dup = vec![fields[0].clone()];
                    dup.extend(fields.clone());
                    let mut int_x = vec![("x".into(), Value::IntArray(Arc::new(vec![0; count])))];
                    int_x.extend(fields.iter().skip(1).cloned());
                    let mut vec3_x = vec![("x".into(), Value::Floats(3, Arc::new(vec![])))];
                    vec3_x.extend(fields.iter().skip(1).cloned());
                    for f in [rest, extra, dup, int_x, vec3_x] {
                        error(&Value::Record(f.into()), "E_ATTR_TYPE", None);
                    }
                    let mut bad = data.clone();
                    bad[0] = vec![f64::NAN; count + 1];
                    error(&planar_record(&bad), "E_ATTR_COUNT", Some(format!("bad needs {count} {owner_label} values; got {}.", count + 1)));
                    if count > 0 {
                        let mut bad = data.clone();
                        bad[width - 1][count - 1] = f64::INFINITY;
                        error(&planar_record(&bad), "E_NONFINITE", Some("Attribute values must be finite.".to_owned()));
                        let alias = planar_record(&vec![data[0].clone(); width]);
                        let output = write(97, owner, kind, "aliased", &alias, &original).unwrap();
assert_eq!(bits(&output), bits(&with_attr(&original, owner, "aliased", pack(width, &vec![data[0].clone(); width]))));
                    }
                    if owner == Owner::Point {
                        if width == 3 {
                            assert_eq!(bits(&write(97, owner, kind, "P", &values, &original).unwrap()), bits(&planar_oracle(owner, "P", &data, &original)));
                        } else {
                            let d = write(97, owner, kind, "P", &values, &original).err().expect("P is vec3");
                            assert!(d.code == "E_ATTR_TYPE" && d.message == "Canonical point P requires vec3 storage.");
                        }
                    }
                    let default = match width {
                        2 => Value::Vec2(0.0, 0.0),
                        3 => Value::Vec3(0.0, 0.0, 0.0),
                        _ => Value::Vec4(0.0, 0.0, 0.0, 0.0),
                    };
                    let selection = Value::IntArray(Arc::new(vec![1; count]));
                    assert_eq!(code(write_selected(97, owner, kind, "planes", &values, &selection, &default, &original)), "E_ATTR_TYPE");
                    assert_eq!(bits(&original), before);
                }
            }
        }
    }

    use flow_check::catalog::Catalog;
    use flow_syntax::syntax;

    fn fixture(index: usize) -> geometry::T {
        let make = |count: i64, vertices: Vec<i64>, offsets: Vec<i64>, kinds: Vec<topology::PrimitiveKind>| {
            let t = topology::create_owned(count, topology::saturate(&vertices), topology::saturate(&offsets), kinds).unwrap();
            let x: Vec<f64> = (0..count).map(|i| i as f64).collect();
            let y: Vec<f64> = (0..count).map(|i| if i % 2 == 0 { -0.0 } else { 0.25 }).collect();
            geometry::create(float3::of_owned(x, y, vec![2.0; count as usize]).unwrap(), t, None, None, None).unwrap()
        };
        use topology::PrimitiveKind::{ClosedPolyline, OpenPolyline, Polygon};
        match index {
            1 => make(5, vec![0, 1, 2, 2, 1, 3], vec![0, 3, 6], vec![Polygon, Polygon]),
            2 => make(3, vec![0, 1, 1, 2, 1], vec![0, 5], vec![OpenPolyline]),
            _ => make(4, vec![3, 2, 1, 0], vec![0, 4], vec![ClosedPolyline]),
        }
    }

    fn evaluate(expression: &str) -> Value {
        let source = format!("(workspace query (graph g :context sop [(geo : geometry nil)] (let* [tested {expression}] geo)))");
        let forms = syntax::parse(&source).unwrap();
        let (checked, ds) = W::check(crate::operators::all(), false, false, None, &Catalog { version: 1, kinds: vec![] }, &forms);
        let checked = checked.unwrap_or_else(|| panic!("{}", ds.iter().map(rays_diagnostic::to_string).collect::<Vec<_>>().join("; ")));
        let inputs = vec![("g".into(), vec![("geo".into(), Value::Deferred(ty::geometry(), 7))])];
        let evaluation = E::r#static(&checked, true, Some(&inputs)).unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)));
        evaluation.records.iter().find(|(p, _)| p == &vec!["g".to_owned(), "tested".to_owned()]).expect("tested record").1[0].1.clone()
    }

    /// Expose topology planes as Flow arrays without geometry points.
    fn topology_fields(g: &geometry::T) -> Vec<(Symbol, Value)> {
        let view = topology::view::view(geometry::topology(g)).unwrap();
        vec![
            ("vertex_points".into(), Value::IntArray(Arc::new(view.vertex_points.iter().map(|&v| i64::from(v)).collect()))),
            ("primitive_offsets".into(), Value::IntArray(Arc::new(view.primitive_offsets.iter().map(|&v| i64::from(v)).collect()))),
            ("kinds".into(), Value::IntArray(Arc::new(view.primitive_kinds.iter().map(|k| i64::from(*k)).collect()))),
        ]
    }

    fn resolver(original: geometry::T) -> flow_ir::core_exec::ResolveFn {
        let lookup: GeometryLookup = Arc::new(move |id| (id == 7).then(|| original.clone()));
        Arc::new(move |v| resolve(None, &lookup, v))
    }

    /// Topology queries resolve to the planes in order, readers leave the source alone, captured
    /// and direct counts have the same, distinct origins, and the compiled form equals the reference.
    #[test]
    fn topology_queries_origins_and_readers() {
        let original = fixture(1);
        let resolve_fn = resolver(original.clone());
        let queried = evaluate("(sop/topology geo)");
        let live = input::at_time(0.0);
        let expected = Value::Record(topology_fields(&original).into());
        let result = E::host::force_reference(&queried, &live, None, None, Some(resolve_fn.clone())).unwrap();
        assert_eq!(result, expected, "topology kind codes or plane order differ");
        let before = bits(&original);
        for read in [
            "(map (fn [(i : int)] (int/add i 1)) topo.vertex_points)",
            "(array/grade topo.vertex_points)",
            "(array/scan_sum topo.vertex_points)",
            "(array/slice topo.primitive_offsets 0 1)",
            "(array/concat topo.vertex_points topo.primitive_offsets)",
            "(array/compact (map (fn [(i : int)] (if (= i 0) 1 0)) topo.vertex_points))",
            "(array/segment_sum topo.vertex_points topo.primitive_offsets)",
            "(array/scatter_add topo.vertex_points topo.vertex_points 64)",
            "(array/sum topo.vertex_points)",
        ] {
            let expression = format!("(let* [topo (sop/topology geo)] {read})");
            E::host::force_reference(&evaluate(&expression), &live, None, None, Some(resolve_fn.clone())).unwrap();
            assert_eq!(bits(&original), before, "topology reader wrote its source: {read}");
        }
        let source = input_node(&original);
        let mut origins = Vec::new();
        for component in ["vertex_points", "primitive_offsets", "kinds"] {
            let captured = format!("(let* [topology (sop/topology geo)] (map (fn [(i : int)] i) topology.{component}))");
            let direct = format!("(map (fn [(i : int)] i) (get (sop/topology geo) :{component}))");
            let origin = |expression: &str| {
                let values = evaluate(expression);
                assert_eq!(sources(&values), vec![7], "topology capture lost its geometry dependency");
                let program = prepare(None, true, None, None, &[7], &[source.clone()], &values).unwrap();
                let packed = executor::packed_region(&program).expect("packed region");
                flow_ir::packed::count_origin(&packed).unwrap_or_else(|| panic!("topology count origin missing for {expression}"))
            };
            let (captured, direct) = (origin(&captured), origin(&direct));
            assert_eq!(captured, direct, "direct topology Get and captured field have different origins");
            origins.push(captured);
        }
        origins.sort();
        origins.dedup();
        assert_eq!(origins.len(), 3, "distinct topology plane counts share a false origin");
        for domains in [1, 8] {
            parallel::run_unit(Some(domains), &|| {
                let program = executor::compile(&queried, &executor::CompileOptions { strict: true, ..Default::default() }).unwrap();
                let forced = executor::force(&program, &executor::ForceOptions { strict: true, resolve: Some(resolve_fn.clone()), ..Default::default() }, &live).unwrap();
                assert_eq!(forced, expected, "compiled topology differs from reference");
                Ok(())
            })
            .unwrap();
        }
    }

    /// A topology-only capture reads no attribute, and its cache survives position and unrelated
    /// attribute changes but not layout or topology changes.
    #[test]
    fn topology_capture_reads_nothing_and_caches() {
        let mut input = fixture(1);
        let n = geometry::point_count(&input) as usize;
        input = with_attr(&input, Owner::Point, "unrelated", Storage::Float(Arc::new(vec![0.0; n])));
        let value = evaluate("(array/int 1 (array/count (get (sop/topology geo) :kinds)))");
        let kernel = node(
            None,
            &NodeOptions { strict: true, owner: Owner::Detail, kind: "int".into(), source: "C1 topology".into(), ..Default::default() },
            "primitive_count",
            &value,
            &[7],
            &[input_node(&input)],
        );
        assert!(node::facts(&kernel).reads.is_empty(), "topology-only capture reads unrelated attributes");
        let mut session = sop::session::create(32, 64 * 1024 * 1024).unwrap();
        cook_ok(&mut session, &kernel);
        let positions = float3::of_owned(vec![8.0; n], vec![4.0; n], vec![2.0; n]).unwrap();
        let changed = geometry::with_positions(positions.clone(), &input).unwrap();
        let changed = with_attr(&changed, Owner::Point, "unrelated", Storage::Float(Arc::new(vec![1.0; n])));
        let source = input_node(&changed);
        cook_ok(&mut session, &source);
        let before = sop::session::stats(&session);
        let rebuilt = |source: &node::T| build::adopt_identity(&kernel, &build::rebuild_with_inputs(&kernel, std::slice::from_ref(source)));
        let output = cook_ok(&mut session, &rebuilt(&source));
        assert_eq!(sop::session::stats(&session).misses, before.misses, "topology capture missed for position/attribute-only change");
        assert_eq!(float3::data_id(geometry::positions(&output)), float3::data_id(&positions), "cached capture failed to carry fresh positions");
        match attribute::storage(&geometry::find_attribute(Owner::Point, "unrelated", &output).unwrap()).unwrap() {
            Storage::Float(v) => assert_eq!(*v, vec![1.0; n], "cached capture failed to carry fresh unread attribute values"),
            _ => panic!("unrelated is float"),
        }
        let changed = with_attr(&changed, Owner::Point, "added", Storage::Float(Arc::new(vec![2.0; n])));
        let source = input_node(&changed);
        cook_ok(&mut session, &source);
        let before = sop::session::stats(&session);
        cook_ok(&mut session, &rebuilt(&source));
        assert_eq!(sop::session::stats(&session).misses, before.misses + 1, "changed attribute layout failed to invalidate the write cache");
        let other = fixture(2);
        let before = sop::session::stats(&session);
        let output = cook_ok(&mut session, &rebuilt(&input_node(&other)));
        assert!(sop::session::stats(&session).misses > before.misses, "topology change did not invalidate query");
        match attribute::storage(&geometry::find_attribute(Owner::Detail, "primitive_count", &output).unwrap()).unwrap() {
            Storage::Int(v) => assert_eq!(*v, vec![1], "topology query carried stale count"),
            _ => panic!("primitive_count is int"),
        }
        let _ = line_geometry::points;
    }

    fn cook_ok(session: &mut sop::session::T, n: &node::T) -> geometry::T {
        let context = context::create(context::Options { domains: Some(1), grain: Some(97), time: Some(0.0), ..Default::default() }).unwrap();
        sop::session::cook(session, None, &context, n).and_then(|o| sop::payload::geometry(&o.payload)).unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)))
    }

    /// An unavailable geometry (missing, wrong type or not geometry) is E_DATA_SOURCE.
    #[test]
    fn missing_geometry_source_is_refused() {
        let lookup: GeometryLookup = Arc::new(|_| None);
        for geometry in [Value::NoGeo, Value::Deferred(ty::geometry(), 7), Value::Deferred(Ty::Float, 7)] {
            let source = source_value("sop/topology", array_of(Ty::Int), vec![("geometry".into(), geometry), ("component".into(), Value::Text(b"vertex_points".as_slice().into()))].into());
            assert_eq!(code(resolve(None, &lookup, &source)), "E_DATA_SOURCE");
        }
    }



    fn wide_bits(v: &Value) -> Vec<u64> {
        match v {
            Value::Floats(3, d) | Value::Floats(1, d) => d.iter().map(|x| x.to_bits()).collect(),
            _ => panic!("a float array"),
        }
    }

    fn attr_source(name: &str, attribute: &str, extra: &[(&str, Value)]) -> Value {
        let mut args = vec![("geometry".into(), Value::Deferred(ty::geometry(), 7)), ("attribute".into(), Value::Text(attribute.as_bytes().into()))];
        args.extend(extra.iter().map(|(k, v)| ((*k).into(), v.clone())));
        source_value(name, array_of(Ty::Vec3), args.into())
    }

    /// `sources` and `reads` of plain source values: named attributes, topology-only readers and
    /// opaque geometry.
    #[test]
    fn sources_and_reads_of_values() {
        let value = Value::Record(vec![("a".into(), attr_source("sop/attr", "P", &[])), ("b".into(), Value::Deferred(ty::geometry(), 3))].into());
        assert_eq!(sources(&value), vec![3, 7]);
        assert_eq!(reads(&value), vec!["*".to_owned()], "a bare geometry is opaque");
        let named = Value::List(Arc::new(vec![attr_source("sop/attr", "P", &[]), attr_source("sop/attr_checked", "Cd", &[]), attr_source("sop/attr", "P", &[])]));
        assert_eq!(reads(&named), vec!["Cd".to_owned(), "P".to_owned()]);
        let topology = source_value("sop/count", Ty::Int, vec![("geometry".into(), Value::Deferred(ty::geometry(), 7)), ("element".into(), Value::Text(b"points".as_slice().into()))].into());
        assert!(reads(&topology).is_empty(), "topology-only readers read no attribute");
        let names = source_value("sop/attr_names", array_of(Ty::Text), vec![("geometry".into(), Value::Deferred(ty::geometry(), 7))].into());
        assert_eq!(reads(&names), vec!["*".to_owned()]);
        assert!(sources(&Value::Int(1)).is_empty());
    }

    /// Attribute reads resolve to interleaved arrays whose bytes do not depend on the domain count;
    /// checked reads zero nonfinite rows; planes read per component.
    #[test]
    fn attribute_reads_resolve_deterministically() {
        for count in [0usize, 5, 32769] {
            let x: Vec<f64> = (0..count).map(|i| if i % 7 == 3 { f64::NAN } else { i as f64 }).collect();
            let y: Vec<f64> = (0..count).map(|i| -(i as f64)).collect();
            let z: Vec<f64> = (0..count).map(|_| -0.0).collect();
            let g = geometry::create(float3::of_owned(x, y.clone(), z).unwrap(), topology::empty(count as i64).unwrap(), None, None, None).unwrap();
            let lookup: GeometryLookup = {
                let g = g.clone();
                Arc::new(move |id| (id == 7).then(|| g.clone()))
            };
            let read = |value: &Value| resolve(None, &lookup, value).unwrap();
            let mut first: Option<Value> = None;
            for domains in [1, 8] {
                let out = Mutex::new(None);
                parallel::run_unit(Some(domains), &|| {
                    *out.lock().unwrap() = Some(read(&attr_source("sop/attr", "P", &[])));
                    Ok(())
                })
                .unwrap();
                let value = out.into_inner().unwrap().unwrap();
                match &first {
                    None => first = Some(value),
                    Some(f) => assert_eq!(wide_bits(f), wide_bits(&value)),
                }
            }
            match first.unwrap() {
                Value::Floats(3, data) => {
                    assert_eq!(data.len(), count * 3);
                    for i in 0..count {
                        assert_eq!(data[3 * i + 1].to_bits(), y[i].to_bits());
                        assert_eq!(data[3 * i + 2].to_bits(), (-0.0f64).to_bits());
                    }
                }
                other => panic!("P reads as a vec3 array, got {other:?}"),
            }
            let component = |name: &str| Value::Text(name.as_bytes().into());
            match read(&attr_source("sop/attr_checked", "P", &[("component", component("valid"))])) {
                Value::IntArray(valid) => {
                    assert_eq!(valid.len(), count);
                    for i in 0..count {
                        assert_eq!(valid[i], i64::from(i % 7 != 3));
                    }
                }
                other => panic!("valid reads as ints, got {other:?}"),
            }
            match read(&attr_source("sop/attr_checked", "P", &[("component", component("values"))])) {
                Value::Floats(3, v) => assert!(v.iter().all(|x| x.is_finite())),
                other => panic!("values read as vec3, got {other:?}"),
            }
            assert_eq!(read(&attr_source("sop/attr_planes", "P", &[("component", component("width"))])), Value::Int(3));
            match read(&attr_source("sop/attr_planes", "P", &[("component", component("y"))])) {
                Value::Floats(1, p) => assert_eq!(&p[..], &y[..]),
                other => panic!("plane reads as floats, got {other:?}"),
            }
            assert_eq!(read(&attr_source("sop/has_attr", "P", &[])), Value::Bool(true));
            assert_eq!(read(&attr_source("sop/has_attr", "missing", &[])), Value::Bool(false));
            assert_eq!(code(resolve(None, &lookup, &attr_source("sop/attr_checked", "P", &[("component", component("nope"))]))), "E_ATTR_TYPE");
            assert_eq!(code(resolve(None, &lookup, &attr_source("sop/attr", "missing", &[]))), "E_ATTR_TYPE");
            assert_eq!(code(resolve(None, &lookup, &attr_source("sop/attr_planes", "P", &[("component", component("q"))]))), "E_ATTR_TYPE");
        }
    }

    /// Context sources resolve from the cook context and specialize into constants.
    #[test]
    fn context_sources_specialize() {
        let context = context::create(context::Options { frame: Some(5), time: Some(1.5), seed: Some(42), ..Default::default() }).unwrap();
        let lookup = no_geometry();
        let source = |name: &str, extra: &[(&str, Value)]| source_value(name, Ty::Float, extra.iter().map(|(k, v)| ((*k).into(), v.clone())).collect::<Vec<_>>().into());
        assert_eq!(resolve(Some(&context), &lookup, &source("sop/context_frame", &[])).unwrap(), Value::Float(5.0));
        assert_eq!(resolve(Some(&context), &lookup, &source("sop/context_time", &[])).unwrap(), Value::Float(1.5));
        let seeded = source("sop/context_seed", &[("namespace", Value::Text(b"n".as_slice().into())), ("salt", Value::Int(3))]);
        let expected = seed_for(3, 42, "n", "");
        assert_eq!(resolve(Some(&context), &lookup, &seeded).unwrap(), Value::Int(expected));
        let record = Value::Record(vec![("t".into(), seeded.clone()), ("f".into(), source("sop/context_time", &[])), ("k".into(), Value::Int(1))].into());
        // only the seed picks compiled constants; time and frame stay cook-time sources
        assert_eq!(specialize(&context, &record), Value::Record(vec![("t".into(), Value::Int(expected)), ("f".into(), source("sop/context_time", &[])), ("k".into(), Value::Int(1))].into()));
        assert_eq!(context_reads(&record), D::union(D::one(D::Fact::Seed), D::one(D::Fact::Time)));
        let forms=flow_syntax::syntax::parse("(workspace w (graph g :context value [(bias : float 0)] (let* [f (fn [(x : float)] (+ x bias))] 0)))").unwrap();
        let (workspace,diagnostics)=W::check(&[],false,false,None,&flow_check::catalog::Catalog {version:1,kinds:vec![]},&forms);
        assert!(diagnostics.is_empty());
        let evaluated=E::r#static(&workspace.unwrap(),true,None).unwrap();
        let Value::Fn(original)=evaluated.records.iter().find(|(p,_)|p==&["g","f"]).unwrap().1[0].1 else {panic!("closure")};
        let captured=seeded.clone();
        E::host::map_function_bindings(original,&|_|captured.clone());
        for seed in [1,2] {
            let context=context::create(context::Options {seed:Some(seed),..Default::default()}).unwrap();
            let time = seed_for(3, seed, "n", "");
            let Value::Fn(bound)=specialize(&context,&Value::Fn(original)) else {panic!("bound closure")};
            assert!(E::residual::function_bindings(bound).iter().all(|(_,v)|*v==Value::Int(time)));
            assert!(E::residual::function_bindings(original).iter().all(|(_,v)|*v==captured));
        }
        assert_eq!(D::to_list(context_reads(&seeded)), vec![D::Fact::Seed]);
        assert_eq!(seed_for(3, 42, "n", ""), 7121092723464601618);
        assert_eq!(seed_for(-1, 7, "a", "b"), -125837849065051118);
        assert_eq!(seed_for(i64::MAX, 7, "a", "b"), -8179457758241169492);
        assert_eq!(seed_for(i64::MIN, i64::MIN, "ž🙂", "a\0b"), 8304211011590275141);
        // The sign bit of the salt is part of its full-width identity.
        assert_ne!(seed_for(-1, 7, "a", "b"), seed_for(i64::MAX, 7, "a", "b"));
        assert_ne!(seed_for(0, 7, "a:b", "c"), seed_for(0, 7, "a", "b:c"));
        assert!(seed_for(0, 1, "x", "y") != seed_for(0, 2, "x", "y"));
    }

    /// The measured display sinks: priced from the two nearest samples, with a bounded count of
    /// device-first cooks per site.
    #[test]
    fn display_sink_prices() {
        let site: FId = (vec!["site".into()], Vec::new());
        assert_eq!(display_sink::priced(&[(100, 2.0)], 10), None);
        // the two samples nearest 400 are 100 and 1000; the cheaper per-unit rate wins
        assert_eq!(display_sink::priced(&[(100, 3.0), (1000, 2.0), (1_000_000, 0.5)], 400), Some(2.0 * 400.0));
        let backend = gpu::Evidence::default();
        assert_eq!(display_sink::rates(&backend), (f64::INFINITY, f64::INFINITY));
        display_sink::observe(&backend, false, 100, 1.0);
        display_sink::observe(&backend, false, 100, 2.0);
        display_sink::observe(&backend, true, 50, 1.0);
        assert_eq!(display_sink::rates(&backend), (0.01, 0.02));
        display_sink::observe_draw(&backend, 100, 0.5);
        assert_eq!(display_sink::rates(&backend).0, 0.01 + 0.005);
        assert!(display_sink::device_first(&backend, &site, None));
        assert!(display_sink::device_first(&backend, &site, Some(1.0)));
        assert!(display_sink::device_first(&backend, &site, Some(1.0)));
        assert!(!display_sink::device_first(&backend, &site, Some(1.0)), "the third priced cook samples the CPU");
        assert_eq!(display_sink::cpu_write(&backend, &site, 10), None);
        display_sink::observe_cpu_write(&backend, &site, 10, 1.0);
        display_sink::observe_cpu_write(&backend, &site, 20, 4.0);
        assert_eq!(display_sink::cpu_write(&backend, &site, 10), Some(1.0));
    }
}
