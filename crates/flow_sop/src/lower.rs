//! Lower checked workspaces into SOP networks. Prepared factories are cached outside the context retained by cook closures so returned nodes cannot retain themselves. Failures propagate as Results.
use flow_syntax::symbol::Symbol;
use std::fmt::Write as _;
use crate::{
    attribute_kernel as ak, attribute_metadata as am, catalog, context_kernel as ck, curve,
    encoded_parameters as ep, function_kernel as fk, group_kernel as gk, lisp_node as ln, network,
    operators as ops, port, topology_kernel as tk, topology_kernel_impl as tki, value_lane as vl,
};
use flow_check::catalog::Slot;
use flow_check::workspace::{self as W, Graph as WGraph, NodeDefinition, Term, Workspace};
use flow_check::term_arena::{Draft, TermBuilder, TermId};
use flow_eval::{self as E, Instance, Node as ENode, Plan, State, Value};
use input::Frame;
use flow_ir::flow_ir::{cost, executor, gpu, Placement, PlacementReason, profile, Sink};
use flow_syntax::context as fctx;
#[cfg(test)]
use flow_syntax::syntax;
use flow_syntax::syntax::Syntax;
use flow_syntax::ty::{self, FnSignature, Ty};
use flow_syntax::value::{FnId, ResidualId, source_value, struct_value};
use rays_diagnostic::Diagnostic;
use sop::context::{self as sctx, dependencies as deps_mod};
use sop::edit_graph::{self as edit, Factory, InputRequirement};
use sop::node::{self, build, CookMode, Elementwise, Facts, InputUse, Topology};
use sop::payload;
use sop::zone as szone;
mod fold;
use fold::{fold_mesh_writes, fold_writes, template_flags};
use std::cell::RefCell;
use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::sync::atomic::{AtomicI64, AtomicU64, Ordering};
use std::sync::{Arc, LazyLock, Mutex, OnceLock, Weak};

type R<T> = Result<T, Diagnostic>;
pub type PathMap = BTreeMap<Vec<i64>, i64>;
pub type Clock = Arc<dyn Fn() -> f64 + Send + Sync>;
pub type OnProfile = Arc<dyn Fn(&Arc<profile::T>) + Send + Sync>;

/// The primitive Int provenance attribute every collecting merge writes.
pub const SOURCE_ATTRIBUTE: &str = "__flow_src";
pub fn source_attribute() -> &'static str {
    SOURCE_ATTRIBUTE
}

/// Serial for host-call nodes: they are cooked once in a session that keeps no cache entries, so
/// their arguments need no content key.
static HOST_SERIAL: AtomicI64 = AtomicI64::new(0);

#[derive(Clone, Debug)]
pub struct Pending {
    pub node: i64,
    pub field: String,
    pub value: Value,
}

#[derive(Clone, Debug, PartialEq)]
pub struct Origin {
    pub merge: i64,
    pub input: i64,
    pub source: i64,
    pub site: W::Path,
    pub iter: Vec<i64>,
}

#[derive(Clone)]
pub struct Zone {
    pub cid: i64,
    pub site: W::Path,
    pub iter: Vec<i64>,
    pub body_site: W::Path,
    pub base: i64,
    pub count: Arc<AtomicI64>,
    pub ekey: Option<Symbol>,
    pub positions: Arc<Mutex<Arc<Vec<(f64, f64, f64)>>>>,
}

#[derive(Clone)]
pub struct Graph {
    pub name: String,
    /// index in `Plan.instances`
    pub instance: usize,
    /// the graph with its own default inputs, not a `ref` override
    pub default: bool,
    pub network: network::Network,
    /// displayed node (the graph result); `None` for `nil`
    pub root: Option<i64>,
}

pub type PreviewFn = Arc<dyn Fn(i64, &[i64], &network::Network) -> Option<(network::Network, i64)> + Send + Sync>;
pub type CardNodeFn = Arc<dyn Fn(i64) -> Result<node::T, String> + Send + Sync>;

#[derive(Clone)]
pub struct T {
    pub gpu: gpu::Config,
    pub defer: bool,
    pub graphs: Vec<Graph>,
    pub factories: Vec<Factory>,
    pub compiled_ids: PathMap,
    pub sites: Vec<W::Path>,
    pub compiled: BTreeMap<i64, i64>,
    pub pending: Vec<Pending>,
    pub provenance: BTreeMap<i64, Origin>,
    pub zones: Vec<Zone>,
    pub volatile: BTreeMap<i64, ()>,
    pub plan: Plan,
    pub image_sites: Vec<Option<W::Path>>,
    pub reads: Arc<std::sync::LazyLock<deps_mod::T, Box<dyn FnOnce() -> deps_mod::T + Send + Sync>>>,
    pub states: Vec<Value>,
    pub evaluated: Arc<E::Eval>,
    pub approx: W::Paths,
    pub approx_reasons: Arc<Vec<(W::Path, Vec<Diagnostic>)>>,
    pub profile: Arc<profile::T>,
    pub preview: PreviewFn,
    pub card_node: CardNodeFn,
    /// The lowering behind `preview` and `card_node`; cook nodes retain only its cycle-free services.
    pub lowering: Weak<Lowerer>,
}

fn fail(code: &str, message: &str) -> Diagnostic {
    port::error(code, message)
}
thread_local! {
    static LAST_BUILD_FAILURE: std::cell::RefCell<Option<Diagnostic>> = const { std::cell::RefCell::new(None) };
}
/// Factory errors expose only text, so preserve the full diagnostic in a thread-local slot until edit_r restores its code/span. ponytail: the slot is matched by message; factory build and edit_r must stay on the same thread.
fn keep_diagnostic(d: Diagnostic) -> String {
    let message = d.message.clone();
    LAST_BUILD_FAILURE.with(|slot| *slot.borrow_mut() = Some(d));
    message
}
fn edit_r<A>(r: Result<A, String>) -> R<A> {
    r.map_err(|message| LAST_BUILD_FAILURE.with(|slot| slot.borrow_mut().take()).filter(|d| d.message == message).unwrap_or_else(|| fail("E_LOWER", &message)))
}
/// A geometry lookup by plan id over the cooked inputs of a node.
fn lookup(geometries: Vec<rdk_core::geometry::T>, sources: Vec<i64>) -> ak::GeometryLookup {
    Arc::new(move |id: i64| sources.iter().position(|s| *s == id).map(|i| geometries[i].clone()))
}
fn key_text(v: &Value) -> String {
    if let Value::Record(fields) = v {
        let mut arrays: Vec<&Value> = Vec::new();
        for (_, value) in fields.iter() {
            let large = match value {
                Value::IntArray(values) => values.len() >= 1_048_576,
                Value::Floats(_, values) => values.len() >= 1_048_576,
                _ => false,
            };
            if large && !arrays.iter().any(|previous| match (*previous, value) {
                (Value::IntArray(a), Value::IntArray(b)) => Arc::ptr_eq(a, b),
                (Value::Floats(_, a), Value::Floats(_, b)) => Arc::ptr_eq(a, b),
                _ => false,
            }) {
                arrays.push(value);
                if arrays.len() > 32 { break; }
            }
        }
        // The measured 1M-word dispatch bound amortizes pool overhead; digest memoization still
        // starts at 4096. Stay within its 32 slots, then assemble ordered keys/residuals here.
        // A pool failure leaves misses for the original sequential computation.
        if (2..=32).contains(&arrays.len()) {
            let _ = parallel::for_(1, 0, arrays.len() as i64 - 1, &|index| {
                flow_syntax::value::key_of(&|_| 0, arrays[index as usize]);
                Ok(())
            });
        }
    }
    txt(&flow_syntax::value::key_of(&|r: ResidualId| E::residual::residual_id(r), v))
}
fn txt(bytes: &[u8]) -> String {
    String::from_utf8_lossy(bytes).into_owned()
}
fn text_arg(args: &[(Symbol, Value)], key: &str) -> Option<String> {
    match get(args, key) {
        Some(Value::Text(t)) => Some(txt(t)),
        _ => None,
    }
}
fn get<'a>(args: &'a [(Symbol, Value)], key: &str) -> Option<&'a Value> {
    args.iter().find(|(k, _)| k == key).map(|(_, v)| v)
}
fn has(args: &[(Symbol, Value)], key: &str) -> bool {
    args.iter().any(|(k, _)| k == key)
}
fn without(args: &[(Symbol, Value)], key: &str) -> Vec<(Symbol, Value)> {
    args.iter().filter(|(k, _)| k != key).cloned().collect()
}
fn is_geometry_ty(t: &Ty) -> bool {
    *t == ty::geometry()
}
fn dep_union(a: deps_mod::T, b: deps_mod::T) -> deps_mod::T {
    deps_mod::union(a, b)
}

#[derive(Clone)]
pub struct ImageContext {
    pub compiled: BTreeMap<i64, i64>,
    pub network: network::Network,
}

pub type ImageResolver = Arc<
    dyn Fn(Option<&gpu::Config>, Option<&ImageContext>, &Plan, &State, &Frame, &Value) -> Result<sop::image::T, Diagnostic>
        + Send
        + Sync,
>;
pub type ImageMetadata = Arc<dyn Fn(&Plan, i64) -> Option<(i64, i64)> + Send + Sync>;

#[derive(Clone)]
struct Images {
    gpu: Option<gpu::Config>,
    resolve: ImageResolver,
    metadata: Option<ImageMetadata>,
}

impl Images {
    fn resolve(&self, gpu: Option<&gpu::Config>, context: &ImageContext, plan: &Plan, state: &State, live: &Frame, value: &Value) -> Result<sop::image::T, Diagnostic> {
        (self.resolve)(gpu.or(self.gpu.as_ref()), Some(context), plan, state, live, value)
    }
}

thread_local! {
    static IMAGE_PROVIDER: RefCell<Option<Images>> = const { RefCell::new(None) };
}

/// Scope an initial-domain resource resolver around value-lane resolution.
pub fn with_images(gpu: Option<gpu::Config>, metadata: Option<ImageMetadata>, resolver: ImageResolver, run: &mut dyn FnMut()) {
    struct Restore(Option<Images>);
    impl Drop for Restore {
        fn drop(&mut self) {
            IMAGE_PROVIDER.with(|p| *p.borrow_mut() = self.0.take());
        }
    }
    let _restore = Restore(IMAGE_PROVIDER.with(|p| p.borrow_mut().replace(Images { gpu, resolve: resolver, metadata })));
    run();
}

pub fn image_metadata(plan: &Plan, node: i64) -> Option<(i64, i64)> {
    let metadata = IMAGE_PROVIDER.with(|p| p.borrow().as_ref().and_then(|images| images.metadata.clone()));
    metadata.and_then(|find| find(plan, node))
}

fn image_provider() -> Option<Images> {
    IMAGE_PROVIDER.with(|p| p.borrow().clone())
}

fn resource_image(operation: &str, result: Result<sop::image::T, Diagnostic>) -> node::T {
    let parameters = match &result {
        Ok(image) => sop::image::data_id(image).to_string().into_bytes(),
        Err(_) => b"unbound".to_vec(),
    };
    build::make(
        build::Args { parameters, cook_mode: CookMode::Generator, ..build::args(operation) },
        None,
        Arc::new(move |_, _, _| match &result {
            Ok(image) => Ok(node::Cooked { payload: payload::T::Image(image.clone()), instances: None }),
            Err(d) => Err(d.clone()),
        }),
    )
}

#[derive(Clone)]
pub struct KernelInput {
    pub index: usize,
    pub cid: i64,
    pub identity: i64,
    pub signature: FnSignature,
    pub fun: FnId,
    pub sources: Vec<i64>,
}

#[derive(Clone)]
pub struct Zinfo {
    pub plan_id: i64,
    pub lo: i64,
    pub hi: i64,
    pub preview: Option<(i64, Vec<i64>)>,
    pub root: i64,
    pub order: Vec<i64>,
    pub live: bool,
    /// the input slices the zone's arguments read
    pub reads: deps_mod::T,
    pub stateful: bool,
    pub captures: Vec<i64>,
    pub ekey: Option<Symbol>,
    pub kind: szone::Kind,
    pub key: Option<String>,
    pub base: i64,
    pub count: Arc<AtomicI64>,
    pub positions: Arc<Mutex<Arc<Vec<(f64, f64, f64)>>>>,
}

pub type Dynamic = (Value, Arc<dyn Fn(&Value) -> R<Vec<(String, param::Value)>> + Send + Sync>);

#[derive(Clone)]
pub struct Prepared {
    pub cid: i64,
    pub factory: Factory,
    /// slot index, source plan id
    pub slots: Vec<(usize, i64)>,
    pub arity: usize,
    pub changes: Vec<(String, param::Value)>,
    /// a template node: arguments that read the element, forced for each one
    pub dynamic: Vec<Dynamic>,
    pub zone: Option<Zinfo>,
    pub kernels: Vec<KernelInput>,
}

fn hex(text: &str) -> R<Value> {
    match port::color_of_text(text) {
        Some((r, g, b)) => Ok(Value::Vec3(r, g, b)),
        None => Err(fail("E_LOWER", &format!("Bad colour {text}"))),
    }
}

fn typed(value: &Value) -> R<flow_check::port_type::PortValue> {
    use flow_check::port_type::PortValue;
    match value {
        Value::Int(n) => Ok(PortValue::Int(*n)),
        Value::Float(f) => Ok(PortValue::Float(*f)),
        Value::Bool(b) => Ok(PortValue::Bool(*b)),
        Value::Vec3(x, y, z) => Ok(PortValue::Vec3(*x, *y, *z)),
        _ => Err(fail("E_LOWER", "Argument is not a number, bool or vec3")),
    }
}

pub fn changes_of(parameter: &port::Parameter, value: &Value) -> R<Vec<(String, param::Value)>> {
    match (&parameter.ty, value) {
        (None, Value::Text(text)) => {
            let literal = match parameter.fields.as_slice() {
                [f] if matches!(f.kind, param::KindView::Choice(_)) => param::Value::Choice(txt(text)),
                _ => param::Value::Text(text.clone()),
            };
            port::literal_changes(parameter, &port::Literal::Scalar(literal))
        }
        (None, _) => Err(fail("E_LOWER", &format!("Port {} takes text", parameter.path))),
        (Some(_), Value::Text(text)) => Ok(port::normalize(parameter, &typed(&hex(&txt(text))?)?)?.1),
        (Some(_), value) => {
            let finite = match value {
                Value::Float(f) => f.is_finite(),
                Value::Vec3(x, y, z) => x.is_finite() && y.is_finite() && z.is_finite(),
                _ => true,
            };
            if !finite {
                return Err(fail("E_LOWER", &format!("Port {} takes a finite number", parameter.path)));
            }
            Ok(port::normalize(parameter, &typed(value)?)?.1)
        }
    }
}

/// The field values a catalog parameter takes from an evaluated argument (colour text, number,
/// vec3, choice or text), hard bounds applied.
pub fn changes(parameter: &port::Parameter, value: &Value) -> R<Vec<(String, param::Value)>> {
    changes_of(parameter, value)
}

/// sop/material takes a material value as its fields.
fn material_args(kind: &str, args: Vec<(Symbol, Value)>) -> Vec<(Symbol, Value)> {
    if kind != "sop/material" {
        return args;
    }
    let mut out = Vec::new();
    for arg in args {
        match &arg {
            (name, Value::Struct(g)) if name == "material" && matches!(g.name.as_str(), "material/standard" | "material/strand") => {
                let fields = &g.fields;
                let field = |n: &str, default: Value| fields.get_str(n).cloned().unwrap_or(default);
                out.push(("material".into(), field("name", Value::Text(Vec::new().into()))));
                out.push(("color".into(), field("color", Value::Vec3(1., 1., 1.))));
                out.push(("roughness".into(), field("roughness", Value::Float(0.4))));
                out.push(("emission".into(), field("emission", Value::Vec3(0., 0., 0.))));
                if let Some(Value::Int(instance)) = fields.get_str("_strand_instance") {
                    out.push(("strand_reference".into(), Value::Text(instance.to_string().into_bytes().into())));
                }
            }
            _ => out.push(arg),
        }
    }
    out
}

/// A library definition's cone digest is kept by kind and first form id: library forms have fixed
/// ids and the library is part of the binary. An authored one is digested afresh.
static LIBRARY_KEYS: Mutex<BTreeMap<(String, i64), String>> = Mutex::new(BTreeMap::new());

fn digest(text: &str) -> String { format!("{:032x}", rays_math::hash::digest(text.as_bytes())) }

pub fn declaration_key(checked: &Workspace, d: &NodeDefinition) -> String {
    let compute = || digest(&ck::declaration_source(checked, d));
    let id = d.body.body.form().id;
    if id < catalog::library_base() {
        return compute();
    }
    let key = (d.kind.qualified.clone(), id);
    if let Some(found) = LIBRARY_KEYS.lock().unwrap().get(&key) {
        return found.clone();
    }
    let value = compute();
    LIBRARY_KEYS.lock().unwrap().insert(key, value.clone());
    value
}


fn empty_form() -> Syntax {
    let mut builder = flow_syntax::arena::SyntaxBuilder::new();
    let range = builder.range(&[]);
    let root = builder.push(0, flow_syntax::arena::Node::List(range), rays_diagnostic::Span { start: 0, finish: 0 }, None);
    builder.freeze().handle(root)
}

/// An inlined Lisp call's parameters take the node path: the call's changes over the schema
/// defaults, then the node's arguments. The body's context operators carry the card's cook label.
fn inline_policy(checked: &Workspace, d: &NodeDefinition) -> E::InlineParameterPolicy {
    let _phase = flow_syntax::phase_timer::measure("lower.inline_policy");
    let normalizers = Arc::new(ep::for_node(checked, d));
    let key = d.kind.qualified[4..].to_owned();
    let (body, context_inputs) = ck::label_context(&key, &d.body);
    // the policy keeps what its canonicalization reads, not copies of the checked workspace and the definition (each a deep copy per kind)
    let definition = NodeDefinition {
        kind: d.kind.clone(), slots: d.slots.clone(), keyword_inputs: d.keyword_inputs.clone(), fields: d.fields.clone(), label: d.label.clone(),
        category: d.category.clone(), description: d.description.clone(), operation: d.operation.clone(), version: d.version, body,
        validations: d.validations.clone(), normalizers: d.normalizers.clone(),
    };
    let defs = checked.defs.clone();
    let (fields, qualified) = (d.fields.clone(), d.kind.qualified.clone());
    let original_body = if context_inputs.is_empty() { None } else { Some(d.body.clone()) };
    let source_key = declaration_key(checked, d);
    // Encoded defaults run checked Lisp while a schema is built; preserve those calls' ids/order.
    let schema = normalizers.is_empty().then(|| ln::schema("parameters", &fields, &normalizers));
    let parameters = port::parameters(false, &fields);
    let canonicalize: E::InlineParameterCanonicalizer = Arc::new(move |vals: &[(Symbol, Value)]| {
        let normalized_schema;
        let schema = match &schema {
            Some(schema) => schema,
            None => {
                normalized_schema = ln::schema("parameters", &fields, &normalizers);
                &normalized_schema
            }
        };
        let parameters = parameters.as_ref().map_err(Clone::clone)?;
        let vals = material_args(&qualified, vals.to_vec());
        let (live, vals): (Vec<_>, Vec<_>) = vals.into_iter().partition(|(_, v)| E::is_live(v));
        // a live vec3 group is its three components, each a program input of its field
        let mut grouped: Vec<(Symbol, Value)> = Vec::new();
        for (name, value) in live {
            let components: Vec<(i64, String)> = fields
                .iter()
                .filter_map(|f| match &f.vec3 {
                    Some((group, axis)) if name == *group => Some((*axis, f.name.clone())),
                    _ => None,
                })
                .collect();
            let component = |axis: i64| -> Option<Value> {
                match &value {
                    Value::List(xs) if xs.len() == 3 => Some(xs[axis as usize].clone()),
                    Value::Residual(r) => {
                        let view = E::residual::residual_view(*r).ok()?;
                        let mut builder = TermBuilder::new();
                        let form = builder.import_form(&view.term.form());
                        let term = builder.push(None, &Ty::Float, form, Draft::RefBinding("$vec3".into(), vec![["x", "y", "z"][axis as usize].to_owned()]));
                        let term = builder.freeze().handle(term);
                        E::residual::with_bindings(*r, &term, &[("$vec3".into(), value.clone())]).ok().map(Value::Residual)
                    }
                    Value::Source(_) => components.iter().find(|(component, _)| *component == axis)
                        .and_then(|(_, field)| ln::parameter_component(&qualified, name, &value, field)),
                    _ => None,
                }
            };
            if components.len() != 3 {
                grouped.push((name, value));
            } else {
                let parts: Vec<(String, Option<Value>)> = components.iter().map(|(axis, field)| (field.clone(), component(*axis))).collect();
                if parts.iter().all(|(_, v)| v.is_some()) {
                    grouped.push((name, value.clone()));
                    grouped.extend(parts.into_iter().map(|(f, v)| (f.into(), v.unwrap())));
                } else {
                    grouped.push((name, value));
                }
            }
        }
        let mut live = grouped;
        // a live Int with hard bounds is clamped in the program, as the node's parameters clamp it
        let mut clamped: Vec<Symbol> = Vec::new();
        let mut next_live = Vec::new();
        for (name, value) in live.drain(..) {
            let field = fields.iter().find(|f| name == f.name);
            match (field.map(|f| &f.kind), &value) {
                (Some(param::KindView::Integer(range)), Value::Residual(r))
                    if (range.hard_min.is_some() || range.hard_max.is_some()) && !normalizers.iter().any(|(n, _)| name == *n) =>
                {
                    let mut builder = TermBuilder::new();
                    let form = builder.import_form(&E::residual::residual_view(*r)?.term.form());
                    let mut bounded = builder.push(None, &Ty::Int, form, Draft::RefBinding("$int".into(), Vec::new()));
                    for (op, limit) in [("int/lt", range.hard_min), ("int/gt", range.hard_max)] {
                        if let Some(n) = limit {
                            let literal = builder.push(None, &Ty::Int, form, Draft::Lit(param::Value::Int(n)));
                            let test = builder.push(None, &Ty::Bool, form, Draft::Op { op: op.to_owned(), args: vec![("a".into(), bounded), ("b".into(), literal)], skip: Vec::new() });
                            bounded = builder.push(None, &Ty::Int, form, Draft::If(test, literal, bounded));
                        }
                    }
                    clamped.push(name);
                    let bounded = builder.freeze().handle(bounded);
                    let r2 = E::residual::with_bindings(*r, &bounded, &[("$int".into(), value.clone())])?;
                    next_live.push((name, Value::Residual(r2)));
                }
                _ => next_live.push((name, value)),
            }
        }
        let live = next_live;
        let mut changes = Vec::new();
        for (name, value) in &vals {
            if let Ok(parameter) = port::find_parameter(&parameters, name) {
                changes.extend(changes_of(&parameter, value)?);
            }
        }
        // a live argument is passed as it is, a program input: its field must have nothing to canonicalize
        let raw = |(name, value): &(Symbol, Value)| -> bool {
            match fields.iter().find(|f| *name == f.name) {
                None if fields.iter().any(|f| live.iter().any(|(n, _)| *n == f.name) && f.vec3.is_some() && f.vec3.as_ref().map(|v| v.0.as_str()) == Some(name.as_str())) => true,
                None => !fields.iter().any(|f| f.vec3.is_some() && f.vec3.as_ref().map(|v| v.0.as_str()) == Some(name.as_str())),
                Some(_) if ln::owns_parameter(&qualified, *name, value) => true,
                Some(f) => {
                    !normalizers.iter().any(|(n, _)| *name == *n)
                        && match &f.kind {
                            param::KindView::Toggle => true,
                            param::KindView::Integer(_) if clamped.contains(name) => true,
                            param::KindView::Integer(r) => r.hard_min.is_none() && r.hard_max.is_none(),
                            param::KindView::Floating(r) => r.hard_min.is_none() && r.hard_max.is_none(),
                            _ => false,
                        }
                }
            }
        };
        if !live.iter().all(raw) {
            return Ok(None);
        }
        let live_names: Vec<Symbol> = live.iter().map(|(n, _)| n.clone()).collect();
        let (values, _) = schema.apply_all(schema.default(), &changes).map_err(|m| fail("E_LOWER", &m))?;
        let arguments = ln::arguments(&fields, &values).map_err(|m| fail("E_LOWER", &m))?;
        // a context input the call does not reach is bound to a placeholder, so no kernel captures its source
        // a live argument is unknown here: its default must not prune a branch the live value may take
        let reached = if context_inputs.is_empty() { Vec::new() } else {
            let scanned: Vec<_> = arguments.iter().map(|(n, v)| (*n, live.iter().find(|(l, _)| l == n).map_or_else(|| v.clone(), |(_, l)| l.clone()))).collect();
            ck::context_ops_reached(&scanned, &defs, original_body.as_ref().expect("context inputs keep the body"))
        };
        let mut out: Vec<(Symbol, Value)> = arguments.into_iter().filter(|(n, _)| !live_names.contains(n)).collect();
        out.extend(live);
        out.extend(context_inputs.iter().filter(|(_, op)| !reached.contains(op)).map(|(n, _)| (n.clone(), Value::Int(0))));
        Ok(Some(out))
    });
    E::InlineParameterPolicy { definition, key: source_key, canonicalize }
}

fn at_zero(value: &Value) -> R<Value> {
    if E::is_live(value) {
        let context = sctx::create(sctx::Options::default()).expect("the default context");
        let empty: ak::GeometryLookup = Arc::new(|_| None);
        let resolve = ln::resolver(Arc::new(move |value| match value {
            Value::Source(g) if matches!(g.name.as_str(), "sop/context_seed" | "sop/context_frame" | "sop/context_time") => ak::resolve(Some(&context), &empty, value),
            _ => Err(flow_syntax::value::fail("E_DATA_SOURCE", "This data source needs its host's cooked data.")),
        }));
        E::force_with(value, &input::at_time(0.0), None, None, Some(resolve))
    } else {
        Ok(value.clone())
    }
}
fn is_zone(kind: &str) -> bool {
    ops::lowering(kind) == Some(ops::Lowering::Zone)
}

fn metadata_factory(operation: &str, args: &[(Symbol, Value)], sources: &[i64]) -> R<Factory> {
    let text = |name: &str, default: &str| -> R<String> {
        match get(args, name) {
            None => Ok(default.to_owned()),
            Some(Value::Text(t)) => Ok(txt(t)),
            _ => Err(fail("E_METADATA_TEXT", "Metadata names and patterns must be static text")),
        }
    };
    let flag = |name: &str| -> R<bool> {
        match get(args, name) {
            None => Ok(false),
            Some(Value::Bool(b)) => Ok(*b),
            _ => Err(fail("E_METADATA_BOOL", "Metadata flags must be static booleans")),
        }
    };
    // Read all arguments during lowering so validation errors are not delayed until a later rebuild.
    let (owner, pattern, replacement, conflict) = (text("owner", "any")?, text("pattern", "")?, text("replacement", "")?, text("conflict", "error")?);
    let (owner_p, source, destination, method) = (text("owner", "point")?, text("source", "")?, text("destination", "")?, text("method", "swap")?);
    let (inverse, unused) = (flag("inverse")?, flag("unused")?);
    let (point, vertex, primitive, detail) = (text("point", "")?, text("vertex", "")?, text("primitive", "")?, text("detail", "")?);
    let name = text("name", "")?;
    let op = operation.to_owned();
    let build_fn: edit::BuildFn = Arc::new(move |inputs: &[Option<node::T>]| {
        let inputs: Vec<node::T> = inputs.iter().flatten().cloned().collect();
        let Some(input) = inputs.first().cloned() else {
            panic!("Metadata operations require geometry");
        };
        Ok(match op.as_str() {
            "sop/rename_attr" => am::rename(&owner, &pattern, &replacement, &conflict, &input).map_err(|d| d.message)?,
            "sop/swap_attr" => am::swap(&owner_p, &source, &destination, &method, &input).map_err(|d| d.message)?,
            "sop/delete_attrs" => am::delete_attributes(inputs.get(1), inverse, &point, &vertex, &primitive, &detail, &input),
            "sop/rename_group" => am::rename_group(&owner, &pattern, &replacement, &conflict, &input).map_err(|d| d.message)?,
            "sop/delete_group" => am::delete_group(&owner, &pattern, unused, &input).map_err(|d| d.message)?,
            "sop/rename_edge" => am::rename_edge(&pattern, &replacement, &input),
            "sop/delete_edge" => am::delete_edge(&name, &input),
            _ => return Err(format!("No metadata lowering for {op}")),
        })
    });
    let _ = build_fn.clone();
    let key = operation.to_owned();
    let inner = build_fn;
    Ok(edit::factory(
        edit::factory_args(&key, &key, &["Flow", "Metadata"]),
        sources.len(),
        Arc::new(move |inputs: &[node::T]| {
            let options: Vec<Option<node::T>> = inputs.iter().cloned().map(Some).collect();
            inner(&options)
        }),
    ))
}

fn is_geometry_arrays(kind: &str) -> bool {
    ops::lowering(kind) == Some(ops::Lowering::GeometryArrays)
}
fn geometry_arrays_key(kind: &str) -> &'static str {
    match kind {
        "sop/remap" => "flow.remap",
        "sop/concat" => "flow.concat",
        "sop/with_planes" => "flow.with_planes",
        _ => "flow.mesh",
    }
}
fn geometry_arrays_label(kind: &str) -> &'static str {
    match kind {
        "sop/remap" => "Remap",
        "sop/concat" => "Concat",
        "sop/with_planes" => "With planes",
        _ => "Mesh",
    }
}
fn geometry_arrays_data<'a>(args: impl IntoIterator<Item = &'a (Symbol, Value)>) -> Value {
    Value::Record(args.into_iter().filter(|(n, _)| !["source", "target", "sources", "geometry"].contains(&n.as_str()))
        .map(|(name, value)| {
            let name = if name == "sphere_colors" { "$attr:Cd:vec3".into() } else { *name };
            (name, value.clone())
        }).collect::<Vec<_>>().into())
}

/// Forward the caller's CPU-consumer fact to a kernel's retained inner node.
fn cook_wrapped(n: &node::T, node_id: i64, context: &sctx::T, payloads: &[payload::T]) -> R<node::Cooked> {
    let context = sctx::with_cpu_consumers(context, node::id(n), sctx::cpu_consumers(context, node_id));
    build::cook(n, &context, payloads)
}

type Build = dyn Fn(&dyn Fn(&Value) -> Value) -> R<node::T> + Send + Sync;

fn own_roots(roots: E::Roots, node: node::T) -> node::T {
    if roots.is_empty() { node } else { build::with_owner(Arc::new(roots), node) }
}

fn per_context(value: &Value, build_with: Arc<Build>) -> R<node::T> {
    let roots = E::roots(std::iter::once(value));
    let reads = ak::context_reads(value);
    // Frame and time sources are cook-time uniforms. Only the seed picks compiled constants (a noise
    // table), so only a seed read rebuilds the kernel, once per seed.
    if !deps_mod::mem(deps_mod::Fact::Seed, reads) {
        return Ok(own_roots(roots, build_with(&Value::clone)?));
    }
    let make = {
        let build_with = build_with.clone();
        // A noise seed is a construction decision: the rebuild answers it from this cook's context.
        move |context: &sctx::T| {
            let (live, resolve) = (sctx::input(context).clone(), {
                let (context, empty): (sctx::T, ak::GeometryLookup) = (context.clone(), Arc::new(|_| None));
                ln::resolver(Arc::new(move |value| ak::resolve(Some(&context), &empty, value)))
            });
            let shape = Arc::new(move |residual| match E::host::force_reference(&Value::Residual(residual), &live, None, None, Some(resolve.clone())) {
                Ok(value) => Ok(Some(value)),
                Err(d) if d.code == "E_DATA_SOURCE" => Ok(None),
                Err(d) => Err(d),
            });
            let mut built = Err(fail("E_LOWER", "A kernel was not built"));
            E::residual::with_shape(shape, &mut || built = build_with(&|v: &Value| ak::specialize(context, v)));
            built
        }
    };
    let base = make(&sctx::create(sctx::Options::default()).expect("context"))?;
    let last: Arc<Mutex<Option<(i64, node::T)>>> = Arc::new(Mutex::new(None));
    let facts = node::facts(&base).clone();
    let wrapped = build::make(
        build::Args {
            label: Some(node::label(&base).to_owned()),
            operation: node::operation(&base).to_owned(),
            version: node::version(&base),
            parameters: node::parameters(&base).to_vec(),
            cook_mode: facts.cook_mode,
            dependencies: dep_union(node::dependencies(&base), reads),
            input_policy: Some(build::input_policy(&base)),
            inputs: build::input_array(&base),
        },
        None,
        Arc::new(move |node_id, context, payloads| {
            let seed = sctx::seed(context);
            let cached = last.lock().unwrap().as_ref().filter(|(k, _)| *k == seed).map(|(_, n)| n.clone());
            let n = match cached {
                Some(n) => n,
                None => {
                    let n = make(context)?;
                    *last.lock().unwrap() = Some((seed, n.clone()));
                    n
                }
            };
            cook_wrapped(&n, node_id, context, payloads)
        }),
    );
    Ok(own_roots(roots, build::with_facts(facts, &build::with_input_use(node::input_use(&base), &wrapped))))
}

// ---------------------------------------------------------------------------------------------
// Whole-chain placement of a resident mesh scope, measured rather than assumed. Per backend and
// authored site, each route keeps the seconds-per-output-float of its recent cooks, with the output
// size they had. The evidence is `gpu::Evidence`, owned with the config's backend, so a closed
// owner's evidence goes with it.
pub mod chain {
    use super::*;

    const SITES_CAP: usize = 256;

    pub fn floats_of(geometry: &rdk_core::geometry::T) -> i64 {
        rdk_core::geometry::point_count(geometry) * 9 + rdk_core::geometry::primitive_count(geometry) * 6
    }

    pub fn site_of(value: &Value) -> Option<(W::Path, Vec<i64>)> {
        match value {
            Value::Residual(r) => {
                let view = E::residual::residual_view(*r).ok()?;
                Some((view.site.as_ref().clone(), view.iter.to_vec()))
            }
            Value::Record(fields) => fields.iter().rev().find_map(|(_, v)| site_of(v)),
            _ => None,
        }
    }

    pub fn observe_display(gpu: &gpu::Config, geometry: &rdk_core::geometry::T, seconds: f64) {
        if let (Some(_), gpu::Policy::Measured) = (&gpu.backend, gpu.policy) {
            ak::display_sink::observe(&gpu.evidence, rdk_core::packed::float3::resident(rdk_core::geometry::positions(geometry)), floats_of(geometry), seconds);
        }
    }

    pub fn observe_draw(gpu: &gpu::Config, geometry: &rdk_core::geometry::T, seconds: f64) {
        if let (Some(_), gpu::Policy::Measured) = (&gpu.backend, gpu.policy) {
            if !rdk_core::packed::float3::resident(rdk_core::geometry::positions(geometry)) {
                ak::display_sink::observe_draw(&gpu.evidence, floats_of(geometry), seconds);
            }
        }
    }

    #[derive(Clone, Copy, Debug, PartialEq)]
    pub enum Route {
        Device,
        Cpu,
        Probe(f64),
    }

    pub struct Placed {
        pub route: Route,
        pub record: Box<dyn Fn(&rdk_core::geometry::T, bool, f64) + Send + Sync>,
        /// A `Probe` ran past its budget.
        pub abandoned: Box<dyn Fn() + Send + Sync>,
    }

    pub fn unplaced(route: Route) -> Placed {
        Placed { route, record: Box::new(|_, _, _| {}), abandoned: Box::new(|| {}) }
    }

    pub fn place(gpu: &gpu::Config, profile: &Arc<profile::T>, owner: (W::Path, Vec<i64>), readers: Option<i64>) -> Placed {
        if gpu.policy == gpu::Policy::Qualification {
            return unplaced(Route::Device);
        }
        let site = owner.clone();
        let report = {
            let (profile, owner, readers) = (profile.clone(), owner.clone(), readers);
            move |points: Option<i64>, reason: PlacementReason, cpu_seconds: Option<f64>, device_seconds: Option<f64>| {
                profile::place(Some(&profile), &Placement { owner: owner.clone(), count: points, reason, cpu_seconds, device_seconds, cpu_consumers: readers });
            }
        };
        let state = gpu.backend.as_ref().map(|_| gpu.evidence.chain.clone());
        let gpu_c = gpu.clone();
        let device_cost = {
            let gpu = gpu.clone();
            move |samples: &gpu::Samples, floats: i64| -> Option<f64> {
                let moved = cost::readback(Some(&gpu), floats, 1);
                let rate = |r: f64, fallback: f64| if r < f64::INFINITY { r * floats as f64 } else { fallback };
                let (_, resident_sink) = ak::display_sink::rates(&gpu.evidence);
                ak::display_sink::priced(&samples.device, floats).map(|s| {
                    s + rate(resident_sink, 0.0) + if readers.unwrap_or(0) == 0 { 0.0 } else { moved }
                })
            }
        };
        let device_cost = Arc::new(device_cost);
        let decide = {
            let (gpu, device_cost, report, site) = (gpu_c.clone(), device_cost.clone(), report.clone(), site.clone());
            move |state: &Arc<Mutex<gpu::Chain>>, floats: i64, points: i64| -> PlacementReason {
                let cpu_consumers = readers.unwrap_or(0);
                let mut guard = state.lock().unwrap();
                let st = &mut *guard;
                let samples = st.sites.get(&site).expect("site evidence");
                let moved = cost::readback(Some(&gpu), floats, 1);
                let rate = |r: f64, fallback: f64| if r < f64::INFINITY { r * floats as f64 } else { fallback };
                let (host_sink, _) = ak::display_sink::rates(&gpu.evidence);
                let cpu_seconds = ak::display_sink::priced(&samples.cpu, floats).map(|s| s + rate(host_sink, moved));
                let device_seconds = device_cost(samples, floats);
                let reason = cost::choose(cpu_seconds, device_seconds, false, cpu_consumers);
                report(Some(points), reason, cpu_seconds, device_seconds);
                reason
            }
        };
        let decide = Arc::new(decide);
        let evidence = {
            let site = site.clone();
            move |state: &Arc<Mutex<gpu::Chain>>| {
                let mut st = state.lock().unwrap();
                if !st.sites.contains_key(&site) {
                    if st.sites.len() >= SITES_CAP {
                        st.sites.clear();
                        st.last.clear();
                    }
                    st.sites.insert(site.clone(), gpu::Samples::default());
                }
            }
        };
        let evidence = Arc::new(evidence);
        let record: Box<dyn Fn(&rdk_core::geometry::T, bool, f64) + Send + Sync> = {
            let (state, site, evidence, decide) = (state.clone(), site.clone(), evidence.clone(), decide.clone());
            Box::new(move |geometry: &rdk_core::geometry::T, device: bool, seconds: f64| {
                let Some(state) = &state else { return };
                let points = rdk_core::geometry::point_count(geometry);
                let floats = floats_of(geometry);
                if floats <= 0 {
                    return;
                }
                evidence(state);
                {
                    let mut st = state.lock().unwrap();
                    let sample = (floats, seconds / floats as f64);
                    let samples = st.sites.get_mut(&site).unwrap();
                    let keep = |l: &Vec<(i64, f64)>| -> Vec<(i64, f64)> { std::iter::once(sample).chain(l.iter().take(7).copied()).collect() };
                    if device {
                        samples.device = keep(&samples.device);
                    } else {
                        samples.cpu = keep(&samples.cpu);
                        samples.measured += 1;
                    }
                    st.last.insert(site.clone(), (floats, points));
                }
                if readers.is_some() {
                    decide(state, floats, points);
                }
            })
        };
        let none_placed = |reason, route| {
            report(None, reason, None, None);
            Placed { route, record: Box::new(|_, _, _| {}), abandoned: Box::new(|| {}) }
        };
        let rebuild_record = |route: Route, abandoned: Box<dyn Fn() + Send + Sync>, record: Box<dyn Fn(&rdk_core::geometry::T, bool, f64) + Send + Sync>| Placed { route, record, abandoned };
        match (&state, readers) {
            (None, _) => {
                report(None, PlacementReason::NoCostEvidence, None, None);
                rebuild_record(Route::Cpu, Box::new(|| {}), record)
            }
            (_, None) => {
                report(None, PlacementReason::MissingConsumer, None, None);
                rebuild_record(Route::Cpu, Box::new(|| {}), record)
            }
            (Some(state), Some(_)) => {
                evidence(state);
                let (size, n_device, n_cpu, measured) = {
                    let st = state.lock().unwrap();
                    let samples = st.sites.get(&site).unwrap();
                    (st.last.get(&site).copied(), samples.device.len(), samples.cpu.len(), samples.measured)
                };
                match size {
                    Some((floats, points)) if n_device >= 2 => {
                        // The CPU runs unbudgeted only on measured cooks: a bound left by an abandoned probe
                        // can lose to one noisy device sample while the true cost is minutes, so it is probed
                        // again under a budget that follows the device's present cost.
                        let on_device = if n_cpu >= 2 { Some(cost::on_device(decide(state, floats, points))) } else { None };
                        match on_device {
                            Some(true) => rebuild_record(Route::Device, Box::new(|| {}), record),
                            Some(false) if measured >= 2 => rebuild_record(Route::Cpu, Box::new(|| {}), record),
                            _ => {
                                let budget = {
                                    let st = state.lock().unwrap();
                                    let samples = st.sites.get(&site).unwrap();
                                    cost::probe_budget(device_cost(samples, floats).unwrap_or(0.0))
                                };
                                let abandoned: Box<dyn Fn() + Send + Sync> = {
                                    let (state, site, decide) = (state.clone(), site.clone(), decide.clone());
                                    Box::new(move || {
                                        {
                                            let mut st = state.lock().unwrap();
                                            let samples = st.sites.get_mut(&site).unwrap();
                                            let sample = (floats, budget / floats as f64);
                                            samples.cpu.insert(0, sample);
                                            samples.cpu.insert(0, sample);
                                        }
                                        decide(&state, floats, points);
                                    })
                                };
                                rebuild_record(Route::Probe(budget), abandoned, record)
                            }
                        }
                    }
                    _ => {
                        let _ = none_placed;
                        report(None, PlacementReason::NoCostEvidence, None, None);
                        rebuild_record(Route::Device, Box::new(|| {}), record)
                    }
                }
            }
        }
    }
}

/// The point attributes `fold_mesh_writes` folded into a mesh's record, in write order.
pub const MESH_ATTRIBUTE_PREFIX: &str = "$attr:";

fn mesh_attributes(fields: &flow_syntax::value::Record) -> Vec<(String, String, Value)> {
    fields
        .iter()
        .filter_map(|(key, value)| {
            if !key.starts_with(MESH_ATTRIBUTE_PREFIX) {
                return None;
            }
            let parts: Vec<&str> = key.split(':').collect();
            match parts.as_slice() {
                [_, name, kind] => Some(((*name).to_owned(), (*kind).to_owned(), value.clone())),
                _ => None,
            }
        })
        .collect()
}

fn mesh_host_attributes(grain: i64, fields: &flow_syntax::value::Record, geometry: rdk_core::geometry::T) -> R<rdk_core::geometry::T> {
    let mut geometry = geometry;
    for (name, kind, values) in mesh_attributes(fields) {
        geometry = ak::write(grain, rdk_core::attribute::Owner::Point, &kind, &name, &values, &geometry)?;
    }
    Ok(geometry)
}

/// On the device each attribute keeps its buffer. A stream that is not resident, or whose count is
/// not the mesh's, takes the host writer, which reports the count error as a CPU cook does.
fn mesh_resident_attributes(grain: i64, scope: &dyn gpu::Residency, fields: &flow_syntax::value::Record, geometry: rdk_core::geometry::T) -> R<rdk_core::geometry::T> {
    let points = rdk_core::geometry::point_count(&geometry);
    let mut current = geometry.clone();
    let mut result: R<()> = Ok(());
    for (name, kind, values) in mesh_attributes(fields) {
        let retained = if scope.executor().count(&values)? == Some(points) { scope.retain_float(&values) } else { None };
        let next = match retained {
            Some(planes) => ak::install_deferred(rdk_core::attribute::Owner::Point, &kind, &name, &Arc::new(planes), &current),
            None => flow_ir::core_exec::host_value(scope.executor().as_ref(), &values).and_then(|v| ak::write(grain, rdk_core::attribute::Owner::Point, &kind, &name, &v, &current)),
        };
        match next {
            Ok(g) => current = g,
            Err(e) => {
                result = Err(e);
                break;
            }
        }
    }
    match result {
        Ok(()) => Ok(current),
        Err(e) => {
            for (_, release) in rdk_core::geometry::releasers(&geometry) {
                release(false);
            }
            Err(e)
        }
    }
}

/// A stateful mesh's arguments and inputs: the arguments by content, the input nodes by identity.
struct StatefulKey(flow_syntax::value::Record, Vec<node::T>);

impl PartialEq for StatefulKey {
    fn eq(&self, other: &Self) -> bool {
        self.0 == other.0 && self.1.len() == other.1.len() && self.1.iter().zip(&other.1).all(|(a, b)| node::ptr_eq(a, b))
    }
}
impl Eq for StatefulKey {}
impl std::hash::Hash for StatefulKey {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.0.iter().for_each(|(name, _)| name.hash(state));
        self.1.iter().for_each(|node| node::id(node).hash(state));
    }
}

type StatefulPrograms = (R<executor::Program>, Arc<std::sync::OnceLock<R<executor::Program>>>);
// ponytail: the 8 newest; key a weak table if more stateful meshes live at once
static STATEFUL_PROGRAMS: LazyLock<lru::Memo<StatefulKey, StatefulPrograms>> = LazyLock::new(|| lru::Memo::new("flow_sop.stateful_programs", 8));

/// Settings shared by all kernel-node builders.
#[derive(Clone)]
pub struct KernelEnv {
    pub gpu: gpu::Config,
    pub profile: Arc<profile::T>,
    pub clock: Clock,
    pub strict_body: bool,
    pub reference: bool,
    pub approx: W::Paths,
    pub kernel_source: Arc<dyn Fn() -> String + Send + Sync>,
    pub checked: Arc<Workspace>,
    pub factories: Arc<Vec<Factory>>,
}

#[derive(Clone, Default)]
pub struct NodeOpts {
    pub check: Option<bool>,
    pub host: bool,
    pub state: Option<State>,
    pub elems: Option<Vec<(Symbol, Value)>>,
    pub resolve: Option<flow_ir::core_exec::ResolveFn>,
}

fn static_topology_of(operation: &str, args: &flow_syntax::value::Record) -> bool {
    operation == "sop/mesh"
        && ["vertex_points", "primitive_offsets", "kinds"].iter().all(|name| match args.get_str(name) {
            Some(v) => !(E::frame_dependent(v) || E::state_dependent(v)),
            None => false,
        })
}

pub fn geometry_arrays_node(env: &KernelEnv, opts: &NodeOpts, operation: &str, args: &[(Symbol, Value)], sources: &[i64], inputs: &[node::T]) -> R<node::T> {
    let operation = operation.to_owned();
    let (env_c, opts_c, sources_c, inputs_c) = (env.clone(), opts.clone(), sources.to_vec(), inputs.to_vec());
    let args_all = args.to_vec();
    per_context(
        &Value::Record(args.to_vec().into()),
        Arc::new(move |specialize: &dyn Fn(&Value) -> Value| {
            let args = match specialize(&Value::Record(args_all.clone().into())) {
                Value::Record(a) => a,
                _ => unreachable!("a record specializes to a record"),
            };
            geometry_arrays_node_in(&env_c, &opts_c, &operation, &args, &sources_c, &inputs_c)
        }),
    )
}

fn geometry_arrays_node_in(env: &KernelEnv, opts: &NodeOpts, operation: &str, args: &flow_syntax::value::Record, sources: &[i64], inputs: &[node::T]) -> R<node::T> {
    let _phase = flow_syntax::phase_timer::measure("lower.geometry_programs");
    let check = opts.check.unwrap_or(true);
    let data = geometry_arrays_data(args);
    let prepare = {
        let (env, sources, inputs) = (env.clone(), sources.to_vec(), inputs.to_vec());
        move |data: &Value| ak::prepare(Some(env.profile.clone()), env.strict_body, Some(env.approx.clone()), Some(Sink::SopInput), &sources, &inputs, data)
    };
    // a topology no frame or state changes is built once (Topology_kernel_impl.static_cached): later
    // cooks run `points_program`, without it
    let static_topology = static_topology_of(operation, args);
    let make_programs = || -> (R<executor::Program>, Arc<OnceLock<R<executor::Program>>>) {
        let lazy = Arc::new(OnceLock::new());
        let first = prepare(&data);
        // A stateless CPU/reference node cannot select cached device topology. Stateful programs
        // remain shared across CPU/GPU rebuilds, so keep their existing points preparation.
        if opts.state.is_some() || (!env.reference && env.gpu.fast) {
            let points = match &data {
                Value::Record(fields) => prepare(&Value::Record(
                    fields.iter().filter(|(n, _)| !["vertex_points", "primitive_offsets", "kinds"].contains(&n.as_str())).cloned().collect::<Vec<_>>().into(),
                )),
                _ => prepare(&data),
            };
            let _ = lazy.set(points);
        }
        (first, lazy)
    };
    // a stateful mesh is rebuilt each frame over the same arguments: its programs, and so its kernels'
    // device sites, slots and buffers, are the last frame's
    let (program, points_program) = if opts.state.is_none() || ak::has_parameters(&Value::Record(args.clone())) {
        make_programs()
    } else {
        let key = StatefulKey(args.clone(), inputs.to_vec());
        match STATEFUL_PROGRAMS.get(&key) {
            Some(programs) => (*programs).clone(),
            None => STATEFUL_PROGRAMS.insert(key, make_programs()).as_ref().clone(),
        }
    };
    if env.strict_body && check {
        program.clone()?;
    }
    let mut parameters = (env.kernel_source)();
    parameters.push_str(match operation {
        "sop/remap" => ";remap;",
        "sop/concat" => ";concat;",
        "sop/with_planes" => ";planes;",
        _ => ";mesh;",
    });
    if opts.host {
        parameters.push_str(&format!("host{}", HOST_SERIAL.fetch_add(1, Ordering::SeqCst)));
    } else {
        parameters.push_str(&key_text(&data));
    }
    if let Some(state) = &opts.state {
        write!(parameters, "{}", E::state_stamp(state)).unwrap();
    }
    if let Some(fields) = &opts.elems {
        parameters.push_str(&key_text(&Value::Record(fields.clone().into())));
    }
    let generic = ["sop/remap", "sop/concat", "sop/with_planes"].contains(&operation);
    let (env_k, opts_k, args_k, sources_k, operation_k, data_k) = (env.clone(), opts.clone(), args.clone(), sources.to_vec(), operation.to_owned(), data.clone());
    let n = build::make(
        build::Args {
            label: Some(geometry_arrays_label(operation).to_owned()),
            parameters: parameters.into_bytes(),
            cook_mode: if generic { CookMode::Generic } else { CookMode::Generator },
            dependencies: ak::dependencies(&data),
            inputs: inputs.to_vec(),
            ..build::args(geometry_arrays_key(operation))
        },
        None,
        Arc::new(move |node_id, context, payloads| {
            mesh_cook(&env_k, &opts_k, &operation_k, &args_k, &sources_k, &data_k, static_topology, &program, &points_program, node_id, context, payloads)
        }),
    );
    let facts = Facts {
        reads: if generic { vec!["*".to_owned()] } else { ak::reads(&data) },
        writes: vec!["*".to_owned()],
        topology: Topology::Changed,
        elementwise: Elementwise::None,
        ..node::facts(&n).clone()
    };
    Ok(build::with_facts(facts, &n))
}

#[allow(clippy::too_many_arguments)]
fn mesh_cook(
    env: &KernelEnv,
    opts: &NodeOpts,
    operation: &str,
    args: &flow_syntax::value::Record,
    sources: &[i64],
    data: &Value,
    static_topology: bool,
    program: &R<executor::Program>,
    points_program: &Arc<OnceLock<R<executor::Program>>>,
    node_id: i64,
    context: &sctx::T,
    payloads: &[payload::T],
) -> R<node::Cooked> {
    let cancelled = || sctx::cancelled(context);
    let error = || Err(fail("E_CANCELLED", "Mesh kernel cancelled."));
    let sphere_points = args.get_str("sphere_radius").is_some();
    let eligible = !env.reference && env.gpu.fast && matches!(operation, "sop/mesh" | "sop/mesh_planes");
    let placed = if eligible && sphere_points {
        chain::unplaced(chain::Route::Device)
    } else if eligible {
        chain::place(
            &env.gpu,
            &env.profile,
            chain::site_of(&Value::Record(args.clone())).unwrap_or((vec![operation.into()], Vec::new())),
            sctx::cpu_consumers(context, node_id),
        )
    } else {
        chain::unplaced(chain::Route::Cpu)
    };
    let began = std::cell::Cell::new((env.clock)());
    let on_device = std::cell::Cell::new(false);
    let geometry = |id: i64| -> Option<rdk_core::geometry::T> {
        sources.iter().position(|s| *s == id).and_then(|i| payload::geometry(&payloads[i]).ok())
    };
    let cooked = |device: bool| -> R<rdk_core::geometry::T> {
        if cancelled() {
            return error();
        }
        // keyed by its vertices' value: the same while the node's arguments are, across a
        // stateful node's per-frame rebuilds too
        let topology_key = args.get_str("vertex_points").cloned().unwrap_or_else(|| data.clone());
        let cached = static_topology && !sphere_points && device && tki::static_cached(&topology_key);
        let program: executor::Program = if cached { points_program.get().cloned().unwrap_or_else(|| program.clone())? } else { program.clone()? };
        let force = |resident: Option<Arc<dyn flow_ir::core_exec::Resident>>| -> R<Value> {
            let host = Arc::new(OnceLock::<Arc<HostRun>>::new());
            let resolve: flow_ir::core_exec::ResolveFn = opts.resolve.clone().unwrap_or_else(|| {
                let (context, payloads_v, sources, host) = (context.clone(), payloads.to_vec(), sources.to_vec(), host.clone());
                let (checked, factories, reference, gpu, profile, clock) = (env.checked.clone(), env.factories.clone(), env.reference, env.gpu.clone(), env.profile.clone(), env.clock.clone());
                let geometry = crate::volume_kernel::geometry_lookup(&payloads_v, &sources);
                let volumes = crate::volume_kernel::lookup(&payloads_v, &sources);
                ln::resolver(Arc::new(move |value: &Value| {
                    if matches!(value, Value::Source(g) if g.name == "$core/operator" || g.name == "$core/catalog") {
                        host.get_or_init(|| {
                            let run = Arc::new(HostRun {
                                checked: checked.clone(), factories: factories.clone(), reference,
                                gpu: gpu.clone(), profile: profile.clone(), clock: clock.clone(), context: context.clone(),
                                handles: Mutex::new(HashMap::new()), geometries: Mutex::new(HashMap::new()), next: AtomicI64::new(-1),
                                session: Mutex::new(None), stash: Mutex::new(None), resolver: OnceLock::new(),
                            });
                            for (id, p) in sources.iter().zip(&payloads_v) {
                                let pty = match p {
                                    payload::T::Geometry(_) => ty::geometry(),
                                    payload::T::Image(_) => ty::image(),
                                    payload::T::Volume(_) => ty::volume(),
                                    payload::T::Kernel(_) => Ty::Any,
                                };
                                run.handles.lock().unwrap().insert(*id, (pty, None, Some(sop::session::Output { payload: p.clone(), instances: None })));
                            }
                            run
                        });
                    }
                    match host.get() {
                        Some(run) => run.resolve(value),
                        None => crate::volume_kernel::resolve(&volumes, value).unwrap_or_else(|| ak::resolve(Some(&context), &geometry, value)),
                    }
                }))
            });
            let resolve = if resident.is_some() && sphere_points {
                let volumes = crate::volume_kernel::lookup(payloads, sources);
                let fallback = resolve;
                Arc::new(move |value: &Value| {
                    match crate::volume_kernel::resident_grid(&volumes, value) {
                        Some((held, _)) => Ok(held),
                        None => fallback(value),
                    }
                })
            } else { resolve };
            let options = executor::ForceOptions { resident, state: opts.state.clone(), elems: opts.elems.clone(), resolve: Some(resolve), reference: env.reference, strict: env.strict_body };
            // Core and evaluator loops must observe the cook's cancellation, including a first cook.
            let cancel = sctx::cancel_token(context).clone();
            let mut result = Err(fail("E_CANCELLED", "Mesh kernel cancelled."));
            E::with_interrupt(Arc::new(move || rdk_core::cancel::is_cancelled(&cancel)), &mut || result = executor::force(&program, &options, sctx::input(context)));
            if let Some(run) = host.get() { if let Some(session) = run.session.lock().unwrap().as_mut() { sop::session::close(session); } }
            result
        };
        let scope = if device { env.gpu.backend.as_ref().and_then(|b| b.residency(true)) } else { None };
        match scope {
            Some(scope) => {
                on_device.set(true);
                let out = (|| -> R<rdk_core::geometry::T> {
                    match force(Some(scope.executor().clone()))? {
                        Value::Record(fields) => {
                            if cancelled() {
                                return error();
                            }
                            let sphere_radius = match fields.get_str("sphere_radius") {
                                Some(Value::Float(r)) if r.is_finite() && *r >= 0.0 => *r,
                                None => 0.0,
                                _ => return Err(fail("E_SPHERE_RADIUS", "Sphere radius must be finite and nonnegative.")),
                            };
                            if sphere_radius > 0.0 {
                                let color_count = match fields.get_str("$attr:Cd:vec3") {
                                    Some(colors) => scope.executor().count(colors)?,
                                    None => None,
                                };
                                let point_count = match fields.get_str("points") {
                                    Some(points) => scope.executor().count(points)?,
                                    None => None,
                                };
                                if color_count.is_none() || color_count != point_count {
                                    return Err(fail("E_SPHERE_POINTS", &format!(
                                        "Particle spheres need resident positions and colours of equal length (positions {point_count:?}, colours {color_count:?})."
                                    )));
                                }
                            }
                            let result = if sphere_radius > 0.0 {
                                for (name, expected) in [("vertex_points", 0), ("primitive_offsets", 1), ("kinds", 0)] {
                                    let Some(value) = fields.get_str(name) else {
                                        return Err(fail("E_SPHERE_POINTS", "Particle spheres need point-only topology."));
                                    };
                                    let found = scope.executor().count(value)?.or_else(||
                                        flow_syntax::value::array_length(value).ok().and_then(|n| i64::try_from(n).ok()));
                                    if found != Some(expected) {
                                        return Err(fail("E_SPHERE_POINTS", "Particle spheres need point-only topology."));
                                    }
                                }
                                let empty = Value::IntArray(Arc::new(Vec::new()));
                                let zero_offset = Value::IntArray(Arc::new(vec![0]));
                                let topology = |name: &str| match name {
                                    "vertex_points" | "kinds" => Some(&empty),
                                    "primitive_offsets" => Some(&zero_offset),
                                    _ => fields.get_str(name),
                                };
                                tki::mesh_resident_with(None, &*scope, &topology)
                                    .unwrap_or_else(|| Err(fail("E_SPHERE_POINTS", "Particle spheres need resident point positions.")))
                            } else {
                                let static_key = static_topology.then_some(&topology_key);
                                match tki::mesh_resident_with(static_key, &*scope, &|name| fields.get_str(name)) {
                                    Some(result) => result,
                                    None => {
                                        let host: R<Vec<(Symbol, Value)>> =
                                            fields.iter().map(|(k, v)| Ok((k.clone(), flow_ir::core_exec::host_value(scope.executor().as_ref(), v)?))).collect();
                                        tk::mesh(&host?)
                                    }
                                }
                            };
                            let result = result.and_then(|g| mesh_resident_attributes(sctx::grain(context), &*scope, &fields, g));
                            result.and_then(|geometry| {
                                let geometry = if sphere_radius > 0.0 {
                                    let radius = Value::Floats(1, Arc::new(vec![sphere_radius]));
                                    ak::write(sctx::grain(context), rdk_core::attribute::Owner::Detail, "float", "sphere_radius", &radius, &geometry)?
                                } else { geometry };
                                if cancelled() {
                                    for (_, release) in rdk_core::geometry::releasers(&geometry) {
                                        release(false);
                                    }
                                    error()
                                } else {
                                    Ok(geometry)
                                }
                            })
                        }
                        _ => Err(fail("E_TOPOLOGY_TYPE", "Mesh data must be a record.")),
                    }
                })();
                scope.executor().close();
                out
            }
            None => match force(None)? {
                Value::Record(fields) => {
                    if cancelled() {
                        return error();
                    }
                    if matches!(fields.get_str("sphere_radius"), Some(Value::Float(r)) if *r > 0.0) {
                        return Err(fail("E_SPHERE_POINTS", "Particle spheres need a device cook."));
                    }
                    let result = if operation == "sop/with_planes" {
                        match args.get_str("geometry") {
                            Some(Value::Deferred(t, id)) if is_geometry_ty(t) && geometry(*id).is_some() => {
                                ak::with_planes(sctx::grain(context), &geometry(*id).unwrap(), &fields)
                            }
                            _ => Err(fail("E_DATA_SOURCE", "With planes needs a cooked geometry.")),
                        }
                    } else if operation == "sop/concat" {
                        let collect = |values: &[Value]| -> R<Vec<rdk_core::geometry::T>> {
                            let mut out = Vec::new();
                            for v in values {
                                match v {
                                    Value::NoGeo => {}
                                    Value::Deferred(t, id) if is_geometry_ty(t) => match geometry(*id) {
                                        Some(g) => out.push(g),
                                        None => return Err(fail("E_DATA_SOURCE", "Concat needs cooked source geometries.")),
                                    },
                                    _ => return Err(fail("E_CONCAT_TYPE", "Concat sources must be a geometry list.")),
                                }
                            }
                            Ok(out)
                        };
                        match args.get_str("sources") {
                            Some(Value::List(values)) => collect(values)
                                .and_then(|sources| tki::concat_with(Some(sctx::cancel_token(context).clone()), sctx::grain(context), &sources, &|name| fields.get_str(name))),
                            _ => Err(fail("E_CONCAT_TYPE", "Concat sources must be a geometry list.")),
                        }
                    } else if operation != "sop/remap" {
                        tki::mesh_with(&|name| fields.get_str(name)).and_then(|g| mesh_host_attributes(sctx::grain(context), &fields, g))
                    } else {
                        let cooked_of = |name: &str| -> R<rdk_core::geometry::T> {
                            match args.get_str(name) {
                                Some(Value::Deferred(t, id)) if is_geometry_ty(t) => {
                                    geometry(*id).ok_or_else(|| fail("E_DATA_SOURCE", "Remap needs two cooked geometries."))
                                }
                                _ => Err(fail("E_DATA_SOURCE", "Remap needs two cooked geometries.")),
                            }
                        };
                        cooked_of("source").and_then(|source| {
                            cooked_of("target").and_then(|target| tki::remap_with(Some(&**sctx::cancel_token(context)), sctx::grain(context), &source, &target, &|name| fields.get_str(name)))
                        })
                    };
                    result.and_then(|g| if cancelled() { error() } else { Ok(g) })
                }
                _ => Err(fail("E_TOPOLOGY_TYPE", "Mesh data must be a record.")),
            },
        }
    };
    let result = match placed.route {
        chain::Route::Device => cooked(true),
        chain::Route::Cpu => cooked(false),
        chain::Route::Probe(budget) => {
            let stop = began.get() + budget;
            let clock = env.clock.clone();
            let mut out: Option<R<rdk_core::geometry::T>> = None;
            let finished = E::with_interrupt(Arc::new(move || clock() > stop), &mut || out = Some(cooked(false)));
            if finished {
                out.unwrap()
            } else {
                (placed.abandoned)();
                began.set((env.clock)());
                cooked(true)
            }
        }
    };
    if eligible && !cancelled() {
        if let Ok(g) = &result {
            (placed.record)(g, on_device.get(), (env.clock)() - began.get());
        }
    }
    result.map(|geometry| node::Cooked { payload: payload::T::Geometry(geometry), instances: None })
}

fn attribute_options(args: &[(Symbol, Value)]) -> R<(rdk_core::attribute::Owner, String)> {
    let text = |key: &str, default: &str, code: &str| -> R<String> {
        match get(args, key) {
            None => Ok(default.to_owned()),
            Some(Value::Text(t)) => Ok(txt(t)),
            _ => Err(fail(code, &format!("Attribute {key} must be static text"))),
        }
    };
    let owner = ak::owner(&text("owner", "point", "E_ATTR_OWNER")?)?;
    let kind = text("type", "vec3", "E_ATTR_TYPE")?;
    ak::value_type(&kind)?;
    Ok((owner, kind))
}

fn group_data(args: &[(Symbol, Value)]) -> Value {
    Value::Record(args.iter().filter(|(n, _)| n == "values" || n == "order").cloned().collect::<Vec<_>>().into())
}

/// the arguments `fold_writes` adds to a write it fuses
pub const FUSED_DELETES: &str = "$deletes";
pub const FUSED_WRITES: &str = "$writes";
pub const FUSED_CHAIN: &str = "$chain";
pub const FUSED_GUARDS: &str = "$guards";

/// A card's deferred checks: a write folded through the card checks them as it cooks.
fn guards_of(key: &str, args: &[(Symbol, Value)]) -> Vec<Value> {
    match get(args, key) {
        Some(Value::List(guards)) => (**guards).clone(),
        _ => Vec::new(),
    }
}

/// Decode a deferred guard's code/message envelope. ponytail: the evaluator stores code:message text; retain a structured Diagnostic if this representation stops being sufficient.
fn decode_error(text: &[u8]) -> Diagnostic {
    let s = txt(text);
    match s.split_once(": ") {
        Some((code, message)) => fail(code, message),
        None => fail("E_LOWER", &s),
    }
}

fn check_guards(guards: &[Value], context: &sctx::T) -> R<()> {
    let live = sctx::input(context);
    for guard in guards {
        match guard {
            Value::Record(f) if f.len() == 3 && f[0].0 == "test" && f[1].0 == "fails" && f[2].0 == "error" => {
                if let (test, Value::Bool(fails), Value::Text(error)) = (&f[0].1, &f[1].1, &f[2].1) {
                    match E::force(test, live, None)? {
                        Value::Bool(b) if b == *fails => return Err(decode_error(error)),
                        _ => {}
                    }
                    continue;
                }
                return Err(fail("E_LOWER", "A card's deferred check is malformed"));
            }
            _ => return Err(fail("E_LOWER", "A card's deferred check is malformed")),
        }
    }
    Ok(())
}

/// `n` checking `guards` before it cooks.
fn guarded(guards: Vec<Value>, n: node::T) -> node::T {
    if guards.is_empty() {
        return n;
    }
    let dependencies = guards.iter().fold(node::dependencies(&n), |found, guard| dep_union(found, ak::input_reads(guard)));
    let roots = E::roots(&guards);
    let inner = n.clone();
    let wrapped = build::make(
        build::Args {
            label: Some(node::label(&n).to_owned()),
            operation: node::operation(&n).to_owned(),
            version: node::version(&n),
            parameters: node::parameters(&n).to_vec(),
            cook_mode: node::facts(&n).cook_mode,
            dependencies,
            input_policy: Some(build::input_policy(&n)),
            inputs: build::input_array(&n),
        },
        None,
        Arc::new(move |node_id, context, payloads| {
            let _roots = &roots;
            check_guards(&guards, context)?;
            cook_wrapped(&inner, node_id, context, payloads)
        }),
    );
    build::with_facts(node::facts(&n).clone(), &build::with_input_use(node::input_use(&n), &wrapped))
}

fn attribute_data(args: &[(Symbol, Value)]) -> Value {
    let data = ["selection", "default", "when", FUSED_WRITES];
    if !data.iter().any(|k| has(args, k)) {
        return get(args, "values").cloned().expect("a write has values");
    }
    Value::Record(args.iter().filter(|(n, _)| n == "values" || data.contains(&n.as_str())).cloned().collect::<Vec<_>>().into())
}

fn kernel_data(n: &ENode) -> Option<Value> {
    match ops::lowering(&n.kind) {
        Some(ops::Lowering::AttributeWrite) => Some(attribute_data(&n.args)),
        Some(ops::Lowering::GroupWrite) => Some(group_data(&n.args)),
        Some(ops::Lowering::GeometryArrays) => Some(geometry_arrays_data(&n.args)),
        Some(ops::Lowering::Volume) => Some(crate::volume_kernel::data(&n.args)),
        _ => None,
    }
}

fn is_resource(n: &ENode) -> bool {
    ops::lowering(&n.kind) == Some(ops::Lowering::Resource) && (n.kind != "exact" || n.ty == ty::image())
}

#[derive(Clone, Default)]
pub struct AttrOpts {
    pub check: Option<bool>,
    pub state: Option<State>,
    pub elems: Option<Vec<(Symbol, Value)>>,
    pub selection: Option<Value>,
    pub default: Option<Value>,
    pub guard: Option<Value>,
    pub prior: Vec<(String, String, Value)>,
    pub owner: Option<rdk_core::attribute::Owner>,
    pub kind: Option<String>,
    pub deletes: Option<Vec<(String, String)>>,
}

pub fn attribute_node(env: &KernelEnv, o: &AttrOpts, name: &str, values: &Value, sources: &[i64], inputs: &[node::T]) -> R<node::T> {
    let mut fields = vec![("values".into(), values.clone())];
    for (i, (_, _, v)) in o.prior.iter().enumerate() {
        fields.push((format!("prior{i}").into(), v.clone()));
    }
    if let Some(v) = &o.selection {
        fields.push(("selection".into(), v.clone()));
    }
    if let Some(v) = &o.default {
        fields.push(("default".into(), v.clone()));
    }
    if let Some(v) = &o.guard {
        fields.push(("when".into(), v.clone()));
    }
    let data = Value::Record(fields.into());
    let (env_c, o_c, name_c, values_c, sources_c, inputs_c) = (env.clone(), o.clone(), name.to_owned(), values.clone(), sources.to_vec(), inputs.to_vec());
    per_context(
        &data,
        Arc::new(move |specialize: &dyn Fn(&Value) -> Value| {
            let values = specialize(&values_c);
            let o = AttrOpts {
                selection: o_c.selection.as_ref().map(specialize),
                default: o_c.default.as_ref().map(specialize),
                guard: o_c.guard.as_ref().map(specialize),
                prior: o_c.prior.iter().map(|(n, k, v)| (n.clone(), k.clone(), specialize(v))).collect(),
                ..o_c.clone()
            };
            if env_c.strict_body && o_c.check.unwrap_or(true) {
                ak::prepare(None, true, None, None, &sources_c, &inputs_c, &values)?;
            }
            Ok(ak::node(
                Some(env_c.clock.clone()),
                &ak::NodeOptions {
                    state: o.state.clone(),
                    reference: env_c.reference,
                    strict: env_c.strict_body,
                    elems: o.elems.clone(),
                    profile: Some(env_c.profile.clone()),
                    approx: env_c.approx.clone(),
                    source: (env_c.kernel_source)(),
                    gpu: Some(env_c.gpu.clone()),
                    selection: o.selection.clone(),
                    default: o.default.clone(),
                    guard: o.guard.clone(),
                    prior: o.prior.clone(),
                    owner: o.owner.unwrap_or(rdk_core::attribute::Owner::Point),
                    kind: o.kind.clone().unwrap_or_else(|| "vec3".into()),
                    deletes: o.deletes.clone().unwrap_or_default(),
                },
                &name_c,
                &values,
                &sources_c,
                &inputs_c,
            ))
        }),
    )
}

pub fn group_node(env: &KernelEnv, o: &NodeOpts, args: &[(Symbol, Value)], sources: &[i64], inputs: &[node::T]) -> R<node::T> {
    let (env_c, o_c, args_c, sources_c, inputs_c) = (env.clone(), o.clone(), args.to_vec(), sources.to_vec(), inputs.to_vec());
    per_context(
        &Value::Record(args.to_vec().into()),
        Arc::new(move |specialize: &dyn Fn(&Value) -> Value| {
            let args = match specialize(&Value::Record(args_c.clone().into())) {
                Value::Record(a) => a,
                _ => unreachable!("a record specializes to a record"),
            };
            group_node_in(&env_c, &o_c, &args, &sources_c, &inputs_c)
        }),
    )
}

fn group_node_in(env: &KernelEnv, o: &NodeOpts, args: &flow_syntax::value::Record, sources: &[i64], inputs: &[node::T]) -> R<node::T> {
    let text = |key: &str, default: &str| -> R<String> {
        match args.get_str(key) {
            None => Ok(default.to_owned()),
            Some(Value::Text(t)) => Ok(txt(t)),
            _ => Err(fail("E_GROUP_TYPE", &format!("Group {key} must be static text"))),
        }
    };
    let owner_name = text("owner", "point")?;
    let name = text("name", "")?;
    let owner = gk::owner(&owner_name)?;
    let values = Value::Record(args.iter().filter(|(n, _)| n == "values" || n == "order").cloned().collect::<Vec<_>>().into());
    let program = ak::prepare(Some(env.profile.clone()), env.strict_body, None, None, sources, inputs, &values);
    if env.strict_body && o.check.unwrap_or(true) {
        program.clone()?;
    }
    let mut parameters = format!("{}{}:{}{}", (env.kernel_source)(), owner_name, name, key_text(&values));
    if let Some(state) = &o.state { write!(parameters, "{}", E::state_stamp(state)).unwrap(); }
    let (env_c, o_c, args_c, sources_c) = (env.clone(), o.clone(), args.clone(), sources.to_vec());
    let n = build::make_geometry(
        build::Args {
            label: Some(format!("Write group {name}")),
            parameters: parameters.into_bytes(),
            cook_mode: CookMode::Generic,
            dependencies: ak::dependencies(&values),
            inputs: inputs.to_vec(),
            ..build::args("flow.with_group")
        },
        None,
        Arc::new(move |_, context, geometries| {
            let result = if geometries.is_empty() || args_c.get_str("geometry") == Some(&Value::NoGeo) {
                Err(fail("E_DATA_SOURCE", "Group write needs geometry."))
            } else if sctx::cancelled(context) {
                Err(fail("E_CANCELLED", "Group kernel cancelled."))
            } else {
                program.clone().and_then(|program| {
                    let geoms = geometries.to_vec();
                    let sources = sources_c.clone();
                    let resolve: flow_ir::core_exec::ResolveFn = {
                        let context = context.clone();
                        ln::resolver(Arc::new(move |v: &Value| {
                            ak::resolve(Some(&context), &lookup(geoms.clone(), sources.clone()), v)
                        }))
                    };
                    let forced = executor::force(
                        &program,
                        &executor::ForceOptions { resident: None, state: o_c.state.clone(), elems: o_c.elems.clone(), resolve: Some(resolve), reference: env_c.reference, strict: env_c.strict_body },
                        sctx::input(context),
                    )?;
                    match forced {
                        Value::Record(fields) => {
                            let order: R<Option<Vec<i64>>> = match fields.get_str("order") {
                                None => Ok(None),
                                Some(Value::IntArray(order)) => Ok(Some((**order).clone())),
                                Some(Value::Record(f)) => match (f.get_str("ordered"), f.get_str("indices")) {
                                    (Some(Value::Bool(ordered)), Some(Value::IntArray(indices))) => Ok(if *ordered { Some((**indices).clone()) } else { None }),
                                    _ => Err(fail("E_GROUP_ORDER", "Group order requires an integer array or an ordered/indices record.")),
                                },
                                _ => Err(fail("E_GROUP_ORDER", "Group order requires an integer array or an ordered/indices record.")),
                            };
                            let order = order?;
                            match fields.get_str("values") {
                                Some(Value::IntArray(mask)) => gk::write(order.as_deref(), owner, &name, mask, &geometries[0]),
                                _ => Err(fail("E_GROUP_MASK", "Group mask requires an integer array.")),
                            }
                        }
                        _ => unreachable!("a group program returns a record"),
                    }
                })
            };
            result.map(|geometry| node::GeometryCooked { geometry, instances: None })
        }),
    );
    let facts = Facts { topology: Topology::Preserved, reads: vec!["*".into()], writes: vec!["*".into()], ..node::facts(&n).clone() };
    Ok(build::with_facts(facts, &n))
}

type BodyResult = ln::Built;

/// An evaluated body error belongs to cooking: the node keeps its inputs and declared facts.
fn lisp_body_failed(checked: &Workspace, definition: &NodeDefinition, inputs: &[node::T], parameters: &[(Symbol, Value)], diagnostic: Diagnostic) -> BodyResult {
    let mut dependencies = deps_mod::STATIC;
    for (op, fact) in [("sop/context_seed", deps_mod::Fact::Seed), ("sop/context_frame", deps_mod::Fact::Frame), ("sop/context_time", deps_mod::Fact::Time)] {
        if ck::depends(Some(op), parameters, &checked.defs, &definition.body) {
            dependencies = dep_union(dependencies, deps_mod::one(fact));
        }
    }
    let cook_mode = if inputs.is_empty() { CookMode::Generator } else { CookMode::Generic };
    let exact = definition.kind.facts.as_ref().is_none_or(|f| f.exact);
    let facts = Facts { cook_mode, elementwise: Elementwise::None, reads: vec!["*".into()], writes: vec!["*".into()], topology: Topology::Changed, exact };
    (Arc::new(move |_| Err(diagnostic.clone())), dependencies, dependencies, facts)
}

fn function_elements(value: &Value) -> Vec<FnId> {
    match value {
        Value::Fn(f) => vec![*f],
        Value::List(values) => values.iter().flat_map(function_elements).collect(),
        _ => Vec::new(),
    }
}


/// Builds the body of one Lisp-node call: validation, then one lowering of the body over the
/// node's parameters, slots and forwarded captures.
#[allow(clippy::too_many_arguments)]
pub fn build_call(
    env: &CallEnvShared,
    provenance: Option<i64>,
    definition: &NodeDefinition,
    functions: &[(Symbol, Value)],
    bindings: &[(String, Vec<usize>)],
    label: &str,
    context: &sctx::T,
    inputs: &[node::T],
    parameters: &[(Symbol, Value)],
) -> Result<BodyResult, String> {
    let checked: &Workspace = &env.checked;
    if definition.kind.qualified == "sop/smoke_solve"
        && matches!(get(parameters, "storage"), Some(Value::Text(mode)) if mode.as_ref() == b"half")
        && env.o.gpu.fast && env.o.gpu.backend.as_ref().is_some_and(|gpu| !gpu.binary16_storage())
    {
        let diagnostic = fail("E_ARRAY_STORAGE", "Native binary16 array storage requires Metal or Vulkan.");
        return Ok(lisp_body_failed(checked, definition, inputs, parameters, diagnostic));
    }
    let make_capture_factories = |aliases: &[(usize, Vec<(i64, i64)>)]| -> Vec<(String, Factory)> {
        inputs
            .iter()
            .enumerate()
            .map(|(index, input)| {
                let key = format!("lisp_capture_{index}");
                let sources = aliases.iter().find(|(i, _)| *i == index).map(|(_, s)| s.clone());
                let id = node::id(input);
                let factory = edit::factory(
                    edit::factory_args(&key, &key, &["Flow"]),
                    0,
                    Arc::new({
                        let key = key.clone();
                        move |_| {
                            Ok(build::make(
                                build::Args { parameters: id.to_string().into_bytes(), cook_mode: CookMode::Generator, ..build::args(&key) },
                                None,
                                Arc::new({
                                    let sources = sources.clone();
                                    move |_, _, _| {
                                        let p = ln::input(index)?;
                                        let p = match (&p, &sources) {
                                            (payload::T::Kernel(k), Some(sources)) => payload::T::Kernel(sop::kernel::remap_geometry_captures(sources, k)),
                                            _ => p,
                                        };
                                        Ok(node::Cooked { payload: p, instances: None })
                                    }
                                }),
                            ))
                        }
                    }),
                );
                (key, factory)
            })
            .collect()
    };
    let capture_factories = make_capture_factories(&[]);
    let specialized = ck::label_context(label, &definition.body).0;
    // callable slots forwarded as kernels
    let mut forwarded: Vec<(String, FnId, usize)> = Vec::new();
    for (name, value) in functions {
        let fns = function_elements(value);
        let indices = bindings.iter().find(|(n, _)| *name == *n).map(|(_, i)| i.clone()).unwrap_or_default();
        if fns.len() != indices.len() {
            return Err("E_LOWER: Callable slots do not match their cooked inputs".to_owned());
        }
        for (offset, (f, index)) in fns.into_iter().zip(indices).enumerate() {
            forwarded.push((format!("lisp_kernel_{name}_{offset}"), f, index));
        }
    }
    let mut geometry_captures: Vec<(String, i64, usize, Factory)> = Vec::new();
    for (_, f, index) in &forwarded {
        for source in ak::sources(&Value::Fn(*f)) {
            let key = format!("lisp_capture_geometry_{index}_{source}");
            let index = *index;
            let input_id = node::id(&inputs[index]);
            let factory = edit::factory(
                edit::factory_args(&key, &key, &["Flow"]),
                0,
                Arc::new({
                    let key = key.clone();
                    move |_| {
                        Ok(build::make(
                            build::Args { parameters: input_id.to_string().into_bytes(), cook_mode: CookMode::Generator, ..build::args(&key) },
                            None,
                            Arc::new(move |_, _, _| {
                                let payload = ln::input(index)?;
                                let kernel = payload::kernel(&payload)?;
                                if let Some(geometry) = sop::kernel::geometry_capture(&kernel)(source) {
                                    Ok(node::Cooked { payload: payload::T::Geometry(geometry), instances: None })
                                } else if let Some(volume) = sop::kernel::volume_capture(&kernel)(source) {
                                    Ok(node::Cooked { payload: payload::T::Volume(volume), instances: None })
                                } else {
                                    Err(fail("E_DATA_SOURCE", "A forwarded function capture is unavailable"))
                                }
                            }),
                        ))
                    }
                }),
            );
            geometry_captures.push((key, source, index, factory));
        }
    }
    // The body over its slots: a pure function of the specialized graph and the slot bindings
    // when no function is forwarded (each parameter edit would otherwise import it again).
    let assemble = |mut body: WGraph| -> Result<WGraph, String> {
        let mut builder = TermBuilder::new();
        let blank = builder.import_form(&empty_form());
        let body_id = builder.import(&body.body);
        let graph_form = builder.import_form(&body.form);
        let call_node = |kind: String, ctx| Draft::Call { kind, ctx, args: Vec::new() };
        // inputs bound to captured cooked inputs
        let mut input_ids = Vec::with_capacity(body.inputs.len());
        for (name, ty, default) in &body.inputs {
            let default = match bindings.iter().find(|(n, _)| n == name) {
                None => default.as_ref().map(|term| builder.import(term)),
                Some((_, indices)) => {
                    let element_ty = match ty { Ty::List(element) => (**element).clone(), _ => ty.clone() };
                    let capture = |builder: &mut TermBuilder, index: usize| {
                        let (key, _) = &capture_factories[index];
                        builder.push(None, &element_ty, blank, call_node(format!("sop/{key}"), if element_ty == ty::image() { fctx::image() } else { fctx::sop() }))
                    };
                    Some(match (ty, indices.as_slice()) {
                        (Ty::List(_), _) => {
                            let terms = indices.iter().map(|&i| capture(&mut builder, i)).collect();
                            builder.push(None, ty, blank, Draft::ListLit(terms))
                        }
                        (_, [index]) => capture(&mut builder, *index),
                        (_, []) => builder.push(None, ty, blank, Draft::Nil),
                        _ => return Err("A fixed Lisp slot has several inputs".to_owned()),
                    })
                }
            };
            input_ids.push((name.clone(), ty.clone(), default));
        }
        let mut new_inputs = Vec::new();
        for (name, key) in forwarded.iter().map(|(name, _, index)| (name.clone(), format!("sop/{}", capture_factories[*index].0)))
            .chain(geometry_captures.iter().map(|(name, ..)| (name.clone(), format!("sop/{name}")))) {
            let term = builder.push(None, &ty::geometry(), blank, call_node(key, fctx::sop()));
            new_inputs.push((name, ty::geometry(), Some(term)));
        }
        new_inputs.extend(input_ids);
        let arena = builder.freeze();
        body.body = arena.handle(body_id);
        body.form = arena.syntax().handle(graph_form);
        body.inputs = new_inputs.into_iter().map(|(name, ty, default)| (name.as_str().to_owned(), ty, default.map(|id| arena.handle(id)))).collect();
        Ok(body)
    };
    type AssembledKey = (Symbol, (u64, u32), (u64, u32), Vec<(Symbol, Symbol, Option<(u64, u32)>)>, Vec<(Symbol, Vec<usize>)>);
    static ASSEMBLED: LazyLock<lru::Memo<AssembledKey, WGraph>> = LazyLock::new(|| lru::Memo::new("flow_sop.assembled_bodies", 256));
    let body = if forwarded.is_empty() {
        let key: AssembledKey = (
            flow_syntax::symbol::intern(&specialized.name),
            specialized.body.identity(),
            specialized.form.identity(),
            specialized.inputs.iter().map(|(name, ty, default)| (flow_syntax::symbol::intern(name), flow_syntax::symbol::intern_owned(ty::to_string(ty)), default.as_ref().map(|t| t.identity()))).collect(),
            bindings.iter().map(|(name, slots)| (flow_syntax::symbol::intern(name), slots.clone())).collect(),
        );
        match ASSEMBLED.get(&key) {
            Some(hit) => (*hit).clone(),
            None => (*ASSEMBLED.insert(key, assemble(specialized)?)).clone(),
        }
    } else {
        assemble(specialized)?
    };
    let validations: Vec<WGraph> = definition
        .validations
        .iter()
        .enumerate()
        .map(|(index, (predicate, _, _))| WGraph { name: format!("lisp_validate_{index}"), context: fctx::value(), body: predicate.clone(), inputs: body.inputs.clone(), form: body.form.clone() })
        .collect();
    let normalizers: Vec<WGraph> = definition.normalizers.iter().map(|(_, term)| WGraph { name: body.name.clone(), context: body.context, body: term.clone(), inputs: body.inputs.clone(), form: body.form.clone() }).collect();
    // Both scans walk every helper the body reaches, once per cook of a stateful node. Term arena
    // identities are never reused, so the helpers' and roots' identities key their results.
    type Identity = (u64, u32);
    let graph_identity = |g: &WGraph| -> (Identity, Vec<Option<Identity>>) { (g.body.identity(), g.inputs.iter().map(|(_, _, d)| d.as_ref().map(|t| t.identity())).collect()) };
    let def_identities: Vec<(Identity, Vec<Option<Identity>>)> = checked.defs.iter().map(graph_identity).collect();
    type ReachedKey = (Vec<(Identity, Vec<Option<Identity>>)>, Vec<(Identity, Vec<Option<Identity>>)>);
    static REACHED: LazyLock<lru::Memo<ReachedKey, Vec<usize>>> = LazyLock::new(|| lru::Memo::new("flow_sop.reached_defs", 64));
    let roots_key: ReachedKey = (def_identities.clone(), std::iter::once(&body).chain(validations.iter()).chain(normalizers.iter()).map(graph_identity).collect());
    let reached: Vec<usize> = match REACHED.get(&roots_key) {
        Some(hit) => (*hit).clone(),
        None => {
            let found = ck::reachable_defs(checked, std::iter::once(&body).chain(validations.iter()).chain(normalizers.iter()));
            let indices: Vec<usize> = checked.defs.iter().enumerate().filter(|(_, d)| found.iter().any(|r| std::ptr::eq(*r, *d))).map(|(i, _)| i).collect();
            (*REACHED.insert(roots_key, indices)).clone()
        }
    };
    let reached_has = |def: &WGraph| reached.iter().any(|&i| std::ptr::eq(&checked.defs[i], def));
    let mut graphs = vec![body.clone()];
    graphs.extend(validations.iter().cloned());
    let defs: Vec<WGraph> = checked.defs.iter().zip(env.def_context_use().iter())
        .filter_map(|(def, uses)| if !reached_has(def) { None } else { Some(if *uses { ck::specialize(None, context, label, def).unwrap_or_else(|_| def.clone()) } else { def.clone() }) })
        .collect();
    // The catalog's packed sites of helpers this body does not reach can never be observed here; a
    // qualification still gave each one a pending refusal (38,740 sites per edit in a full catalog).
    let reached_names: std::collections::HashSet<&str> = defs.iter().map(|d| d.name.as_str()).collect();
    // another kind's body cooks as its own node (`lower_default`), never inline in this one
    let own_body = format!("node:{}", definition.kind.qualified);
    let reached = |owner: Option<&Symbol>| {
        owner.is_none_or(|owner| match (owner.strip_prefix("def:"), owner.starts_with("node:")) {
            (Some(name), _) => reached_names.contains(name),
            (None, true) => owner.as_str() == own_body,
            (None, false) => true,
        })
    };
    let packed = env.packed_by_owner(&reached).into();
    let packed_roots = checked.packed_roots.iter().filter(|(_, path)| reached(path.first())).cloned().collect();
    // field by field: `..checked.clone()` would copy every catalog packed root first
    let library = Workspace {
        name: checked.name.clone(),
        graphs: graphs.into(),
        defs: defs.into(),
        nodes: checked.nodes.iter().filter(|d| d.kind.qualified != definition.kind.qualified).cloned().collect::<Vec<_>>().into(),
        macros: checked.macros.clone(),
        source: checked.source.clone(),
        live: checked.live.clone(),
        invariant: checked.invariant.clone(),
        approx: checked.approx.clone(),
        packed,
        packed_roots,
        approx_reasons: checked.approx_reasons.clone(),
        kind_fns: checked.kind_fns.clone(),
        ops: checked.ops.clone(),
    };
    let overrides: Vec<(String, Vec<(Symbol, Value)>)> = library
        .graphs
        .iter()
        .map(|g| (g.name.clone(), parameters.iter().chain(functions.iter()).filter(|(name, _)| g.inputs.iter().any(|(input, _, _)| *name == *input)).cloned().collect()))
        .collect();
    let invalid_parameter = |code: &str, message: &str| -> String { if code == "E_PARAM" { message.to_owned() } else { format!("{code}: {message}") } };
    let validated = E::r#static(&Workspace { graphs: validations.clone().into(), ..library.clone() }, false, Some(&overrides[1..]));
    match validated {
        Err(d) => return Err(invalid_parameter(&d.code, &d.message)),
        Ok(validated) => {
            for (index, (_, code, message)) in definition.validations.iter().enumerate() {
                match validated.results.iter().find(|(n, _)| *n == format!("lisp_validate_{index}")).map(|(_, v)| v) {
                    Some(Value::Bool(true)) => {}
                    Some(Value::Bool(false)) => return Err(invalid_parameter(code, message)),
                    _ => panic!("A Lisp node validation must return bool"),
                }
            }
        }
    }
    // Header validation is a constructor contract and must run even when the body is retained.
    let parameters = ln::parameter_values(parameters);
    type OpsKey = (Vec<(Identity, Vec<Option<Identity>>)>, (Identity, Vec<Option<Identity>>), Vec<u8>);
    static OPS: LazyLock<lru::Memo<OpsKey, Vec<String>>> = LazyLock::new(|| lru::Memo::new("flow_sop.context_ops_reached", 64));
    let ops_key: OpsKey = (def_identities, graph_identity(&definition.body), flow_syntax::value::key_of(&|r| r.0, &Value::Record(parameters.clone().into())));
    let reached_ops = match OPS.get(&ops_key) {
        Some(hit) => (*hit).clone(),
        None => (*OPS.insert(ops_key, ck::context_ops_reached(&parameters, &checked.defs, &definition.body))).clone(),
    };
    // Body lowering sees generic capture slots; only their arity shapes those bindings.
    let inputs_key = Value::Int(inputs.len() as i64);
    let key = flow_syntax::value::key_of(&|r| r.0, &Value::Record(vec![
        // A vec3 group's port only restates its components, which the body reads instead.
        ("parameters".into(), Value::Record(parameters.iter().filter(|(name, _)| !definition.fields.iter()
            .any(|f| f.vec3.as_ref().is_some_and(|(group, _)| group.as_str() == name.as_str()))).cloned().collect::<Vec<_>>().into())),
        ("functions".into(), Value::Record(functions.iter().map(|(name, value)| (*name,
            Value::List(Arc::new(function_elements(value).into_iter().map(|id| Value::List(Arc::new(vec![
                Value::Int(id.0), Value::Int(id.1), Value::Text(E::structure(&Value::Fn(id)).into_bytes().into()),
            ]))).collect())))).collect::<Vec<_>>().into())),
        ("inputs".into(), inputs_key),
        ("label".into(), Value::Text(label.as_bytes().into())),
        ("provenance".into(), Value::Int(provenance.unwrap_or(-1))),
    ].into()));
    ln::cached_body(key, context, &mut || {
    let parameters = parameters.as_slice();
    let mut overrides = overrides.clone();
    for (name, value) in &mut overrides[0].1 {
        if let Some((_, bound)) = parameters.iter().find(|(field, _)| field == name) { *value = bound.clone(); }
    }
    // Evaluated body errors belong to cooking. Strict compiler refusals remain construction errors.
    let outcome = (|| -> R<BodyResult> {
        let (body_overrides, kernel_bindings, aliases): (_, Vec<(FnId, i64)>, Vec<(usize, Vec<(i64, i64)>)>) = if forwarded.is_empty() {
            (overrides[0].clone(), Vec::new(), Vec::new())
        } else {
            let forwarded_evaluation = E::r#static(&Workspace { graphs: vec![body.clone()].into(), ..library.clone() }, false, Some(&[overrides[0].clone()]))?;
            let marker = |name: &str| -> R<i64> {
                match get(&forwarded_evaluation.plan.instances[0].inputs, name) {
                    Some(Value::Deferred(_, source)) => Ok(*source),
                    _ => Err(fail("E_LOWER", "A forwarded kernel needs a cooked source")),
                }
            };
            let mut remapped: Vec<(String, FnId, i64, usize, Vec<(i64, i64)>)> = Vec::new();
            for (name, f, index) in &forwarded {
                let sources: R<Vec<(i64, i64)>> = geometry_captures.iter().filter(|(_, _, slot, _)| slot == index).map(|(n, source, _, _)| Ok((*source, marker(n)?))).collect();
                let sources = sources?;
                remapped.push((name.clone(), E::host::remap_function_geometry(&sources, *f), marker(name)?, *index, sources));
            }
            let functions2: Vec<(Symbol, Value)> = functions
                .iter()
                .map(|(name, value)| {
                    let remap = |offset: usize, f: FnId| -> Value {
                        let key = format!("lisp_kernel_{name}_{offset}");
                        match remapped.iter().find(|(m, ..)| *m == key) {
                            Some((_, f2, _, _, _)) => Value::Fn(*f2),
                            None => Value::Fn(f),
                        }
                    };
                    let v = match value {
                        Value::Fn(f) => remap(0, *f),
                        Value::List(_) => Value::List(Arc::new(function_elements(value).into_iter().enumerate().map(|(i, f)| remap(i, f)).collect())),
                        _ => value.clone(),
                    };
                    (name.clone(), v)
                })
                .collect();
            let selected: Vec<(Symbol, Value)> =
                parameters.iter().chain(functions2.iter()).filter(|(name, _)| body.inputs.iter().any(|(input, _, _)| *name == *input)).cloned().collect();
            (
                (body.name.clone(), selected),
                remapped.iter().map(|(_, f, source, _, _)| (*f, *source)).collect(),
                remapped.iter().map(|(_, _, _, index, sources)| (*index, sources.clone())).collect(),
            )
        };
        let capture_factories = make_capture_factories(&aliases);
        // one program of one call: the graph's inputs feed a call of the kind, which inlines in the
        // calling program, its context read through the cook context as a card's is
        let mut builder = TermBuilder::new();
        let blank = builder.import_form(&empty_form());
        let graph_form = builder.import_form(&body.form);
        // A vec3 group's concrete components regroup into its vector. Slot components stay the
        // body's scalar aliases: regrouping would suspend the live Sources and lose slot identity.
        let mut call_args = Vec::new();
        for (name, ty, _) in &definition.body.inputs {
            let slot = parameters.iter().any(|(field, value)| field.as_str() == name.as_str() && ln::is_parameter(value));
            let value = match definition.fields.iter().find_map(|f| if *name == f.name { f.vec3.clone() } else { None }) {
                Some(_) if slot => Some((name.clone(), builder.push(None, ty, blank, Draft::RefBinding(name.clone(), Vec::new())))),
                None => Some((name.clone(), builder.push(None, ty, blank, Draft::RefBinding(name.clone(), Vec::new())))),
                Some((group, 0)) => {
                    let components = (0..3).map(|i| {
                        let field = definition.fields.iter().find(|f| f.vec3 == Some((group.clone(), i))).expect("vec3 component");
                        builder.push(None, &Ty::Float, blank, Draft::RefBinding(field.name.clone(), Vec::new()))
                    }).collect();
                    Some((group, builder.push(None, &Ty::Vec3, blank, Draft::Vec(components))))
                }
                Some(_) => None,
            };
            if let Some((name, value)) = value { call_args.push((name.as_str().into(), value)); }
        }
        let call_id = builder.push(None, &ty::geometry(), blank, Draft::Call { kind: definition.kind.qualified.clone(), ctx: fctx::sop(), args: call_args });
        // the cooked node inputs, not the graph's parameter inputs shadowed below
        let input_count = inputs.len();
        let inputs: Vec<_> = body.inputs.iter().map(|(name, ty, default)| (name.clone(), ty.clone(), default.as_ref().map(|term| builder.import(term)))).collect();
        let arena = builder.freeze();
        let call = WGraph {
            body: arena.handle(call_id),
            name: body.name.clone(),
            context: body.context,
            inputs: inputs.into_iter().map(|(name, ty, default)| (name.as_str().to_owned(), ty, default.map(|id| arena.handle(id)))).collect(),
            form: arena.syntax().handle(graph_form),
        };
        let mut call_factories: Vec<Factory> = capture_factories.iter().map(|(_, f)| f.clone()).collect();
        call_factories.extend(geometry_captures.iter().map(|(_, _, _, f)| f.clone()));
        call_factories.extend(env.factories.iter().cloned());
        let lowered = env.lower_call(
            provenance,
            kernel_bindings,
            call_factories,
            vec![body_overrides],
            Workspace {
                graphs: vec![call].into(),
                defs: checked.defs.iter().filter(|def| reached_has(def)).cloned().collect::<Vec<_>>().into(),
                // This invocation's actual header was validated before binding its live slots.
                // Revalidating those slots here would defer to this same catalog factory again.
                nodes: checked.nodes.iter().map(|node| {
                    if node.kind.qualified == definition.kind.qualified && !node.validations.is_empty() {
                        Arc::new(NodeDefinition { validations: Vec::new(), ..(**node).clone() })
                    } else { node.clone() }
                }).collect::<Vec<_>>().into(),
                ..library.clone()
            },
        )?;
        if let Some(record) = &env.o.on_profile {
            record(&lowered.profile);
        }
        let [graph] = lowered.graphs.as_slice() else {
            return Err(fail("E_LOWER", "A Lisp node body needs one SOP graph"));
        };
        let root = graph.root.ok_or_else(|| fail("E_LOWER", "A Lisp node body must return geometry"))?;
        let compiled = edit_r(edit::compile_node(&graph.network.geometry, root))?;
        let mut dependencies = node::graph_dependencies(&compiled);
        let driven = !graph.network.states.is_empty() || !graph.network.drives.is_empty() || !graph.network.frame_nodes.is_empty();
        let mut construction = deps_mod::STATIC;
        dependencies = dep_union(dependencies, vl::dependencies(&graph.network));
        for (op, fact) in [("sop/context_seed", deps_mod::Fact::Seed), ("sop/context_frame", deps_mod::Fact::Frame), ("sop/context_time", deps_mod::Fact::Time)] {
            if reached_ops.iter().any(|o| o == op) {
                construction = dep_union(construction, deps_mod::one(fact));
            }
        }
        dependencies = dep_union(dependencies, construction);
        let owned: Vec<node::Info> = node::inspect(&compiled).into_iter().filter(|n| !n.operation.starts_with("lisp_capture_")).collect();
        let declared = definition.kind.facts.clone();
        // A driven or context-shaped body can select different topology and read/write sets.
        // Without a declaration, the default-context nodes do not prove facts for later cooks.
        let context_dependent = reached_ops.iter().any(|op| matches!(op.as_str(), "sop/context_seed" | "sop/context_frame" | "sop/context_time"));
        let conservative = (driven || context_dependent) && declared.is_none();
        // A declared `:facts` is the node's contract: the body's selection root reads "*" and replaces
        // topology on paper, which would otherwise defeat component caching for every node that
        // declares it. Session still refuses an undeclared write or a replaced topology at cook time.
        let preserved = match &declared {
            Some(f) => f.preserves_topology,
            None => !conservative && owned.iter().all(|n| n.facts.topology == Topology::Preserved),
        };
        let resolve = |names: &[String]| -> Vec<String> {
            flow_check::catalog::resolve_component_names(
                &|name| match get(parameters, name) {
                    Some(Value::Text(t)) => Some(txt(t)),
                    _ => None,
                },
                names,
            )
        };
        // Declared names (parameter-named ones resolved), then what the body's attribute kernels name
        // themselves. Behind a wildcard (a selection root) only the declaration speaks; otherwise
        // only what the body reads counts.
        let components = |declared: Option<&Vec<String>>, names: &dyn Fn(&Facts) -> Vec<String>| -> Vec<String> {
            let mut inferred: Vec<String> = owned.iter().flat_map(|n| names(&n.facts)).collect();
            inferred.sort();
            inferred.dedup();
            match declared {
                None => if conservative { vec!["*".to_owned()] } else { inferred },
                Some(declared) => {
                    let declared = resolve(declared);
                    if inferred.iter().any(|n| n == "*") {
                        let mut out = declared.clone();
                        out.extend(inferred.iter().filter(|n| *n != "*" && !declared.contains(n)).cloned());
                        out
                    } else {
                        let mut out: Vec<String> = declared.iter().filter(|n| inferred.contains(n)).cloned().collect();
                        out.extend(inferred.iter().filter(|n| !declared.contains(n)).cloned());
                        out
                    }
                }
            }
        };
        let facts = Facts {
            cook_mode: if input_count == 0 {
                CookMode::Generator
            } else if preserved && input_count == 1 {
                CookMode::DuplicateInput(0)
            } else {
                CookMode::Generic
            },
            elementwise: match &declared {
                Some(f) if preserved => match f.elementwise {
                    flow_check::catalog::KernelElements::Points => Elementwise::Points,
                    flow_check::catalog::KernelElements::Primitives => Elementwise::Primitives,
                    flow_check::catalog::KernelElements::Irregular => Elementwise::None,
                },
                _ => if preserved { node::facts(&compiled).elementwise } else { Elementwise::None },
            },
            reads: components(declared.as_ref().map(|f| &f.reads), &|f| f.reads.clone()),
            writes: components(declared.as_ref().map(|f| &f.writes), &|f| f.writes.clone()),
            topology: if preserved { Topology::Preserved } else { Topology::Changed },
            exact: definition.kind.facts.as_ref().is_none_or(|f| f.exact) && owned.iter().all(|n| n.facts.exact),
        };
        let gpu = env.o.gpu.clone();
        let network = graph.network.clone();
        let body_fn: Arc<dyn Fn(&sctx::T) -> R<node::T> + Send + Sync> = Arc::new(move |context: &sctx::T| {
            if !driven {
                return Ok(compiled.clone());
            }
            let lane = vl::create(None);
            let empty: ak::GeometryLookup = Arc::new(|_| None);
            let captured = context.clone();
            let resolve = ln::resolver(Arc::new(move |value| ak::resolve(Some(&captured), &empty, value)));
            let resolved = vl::resolve_with(Some(&gpu), Some(sctx::input(context)), &lane, sctx::time(context), &network, resolve)?;
            if edit::ptr_eq(&resolved.geometry, &network.geometry) {
                Ok(compiled.clone())
            } else {
                edit_r(edit::compile_node(&resolved.geometry, root))
            }
        });
        Ok((body_fn, dependencies, construction, facts))
    })();
    Ok(match outcome {
        Ok(r) => r,
        Err(d) => lisp_body_failed(checked, definition, inputs, parameters, d),
    })
    })
}

type BuiltEntry = (Option<Arc<dyn gpu::Backend>>, node::T);
// One lowering of the variations workspace builds ~70 inlined nodes; at 64 entries every re-lowering
// after an edit evicted what it was about to reuse (run_ops: 4,360 builds, 0 hits). A node without
// its inputs is small; the owner's close still drops its backend's entries.
// ponytail: fixed count, a byte budget if workspaces outgrow it
static BUILT: LazyLock<lru::Memo<String, BuiltEntry>> = LazyLock::new(|| lru::Memo::new("flow_sop.built", 1024));

/// Drops the inlined-body nodes built for a closed owner's backend.
pub fn forget_backend(backend: &Arc<dyn gpu::Backend>) {
    BUILT.remove_where(|(held, _)| held.as_ref().is_some_and(|b| Arc::ptr_eq(b, backend)));
}

/// The seconds from a host mesh's frame to its first presentation, added to its display sink.
pub fn observe_draw(gpu: &gpu::Config, geometry: &rdk_core::geometry::T, seconds: f64) {
    chain::observe_draw(gpu, geometry, seconds)
}

/// The seconds the editor spent preparing a mesh for display.
pub fn observe_display(gpu: &gpu::Config, geometry: &rdk_core::geometry::T, seconds: f64) {
    chain::observe_display(gpu, geometry, seconds)
}

fn geo_of(args: &[(Symbol, Value)]) -> Vec<i64> {
    fn sources(v: &Value, out: &mut Vec<i64>) {
        match v {
            Value::Deferred(t, j) if ty::is_cooked(t) => out.push(*j),
            Value::List(values) => values.iter().for_each(|v| sources(v, out)),
            _ => {}
        }
    }
    let mut out = Vec::new();
    for (_, v) in args {
        sources(v, &mut out);
    }
    out
}

/// The cooked handles (geometry and images) a value reads, through captures: what a structural node
/// over it takes as inputs.
fn cooked_sources(value: &Value) -> Vec<i64> {
    fn visit(v: &Value, residuals: &mut BTreeSet<i64>, functions: &mut BTreeSet<i64>, ids: &mut Vec<i64>) {
        match v {
            Value::Deferred(t, id) if ty::is_cooked(t) => ids.push(*id),
            Value::Residual(r) => {
                if residuals.insert(E::residual::residual_id(*r)) {
                    if let Ok(view) = E::residual::residual_view(*r) {
                        for (_, b) in view.bindings.iter() {
                            visit(b, residuals, functions, ids);
                        }
                    }
                }
            }
            Value::Fn(f) => {
                if functions.insert(E::residual::function_id(*f)) {
                    for (_, b) in E::residual::function_bindings(*f) {
                        visit(&b, residuals, functions, ids);
                    }
                }
            }
            v @ (Value::Record(_) | Value::Struct(_) | Value::Source(_)) => v.geo_fields().unwrap().iter().for_each(|(_, v)| visit(v, residuals, functions, ids)),
            Value::List(values) => values.iter().for_each(|v| visit(v, residuals, functions, ids)),
            _ => {}
        }
    }
    let (mut residuals, mut functions, mut ids) = (BTreeSet::new(), BTreeSet::new(), Vec::new());
    visit(value, &mut residuals, &mut functions, &mut ids);
    ids.sort();
    ids.dedup();
    ids
}

/// The set alone: the worker keeps this predicate past the lowering it came from.
pub fn is_volatile(lowered: &T) -> Arc<dyn Fn(i64) -> bool + Send + Sync> {
    let volatile = lowered.volatile.clone();
    Arc::new(move |id| volatile.contains_key(&id))
}

// Fusion across cards: see `fold.rs`.
fn literal_pattern(pattern: &str) -> bool {
    !pattern.chars().any(|c| matches!(c, '*' | '?' | '[' | '\\' | '^' | ' ' | '\t' | '\n' | '\r'))
}

#[derive(Clone, Debug, PartialEq)]
pub enum Static {
    Write(String, String, String),
    Delete(String, String),
    Mesh,
    Open,
}

/// What a geometry's producers decide statically, newest first: literal writes (one with a `:when`
/// still to cook decides nothing), literal deletions, and a mesh, which holds positions only. Card
/// markers and group writes pass through; any other producer, or a chain over 64 steps, ends in
/// `Open`. `sop/has_attr` is answered from it, and an inlined body keys on it.
pub fn static_attributes(node: &dyn Fn(i64) -> Option<ENode>, id: i64) -> Vec<Static> {
    fn text(n: &ENode, key: &str, default: &str) -> Option<String> {
        match get(&n.args, key) {
            None => Some(default.to_owned()),
            Some(Value::Text(t)) => Some(txt(t)),
            Some(_) => None,
        }
    }
    let mut acc: Vec<Static> = Vec::new();
    let mut id = id;
    let mut depth = 0;
    loop {
        let Some(n) = node(id) else {
            acc.push(Static::Open);
            return acc;
        };
        if depth >= 64 {
            acc.push(Static::Open);
            return acc;
        }
        let next = |key: &str| -> Option<i64> {
            match get(&n.args, key) {
                Some(Value::Deferred(_, x)) if *x < id => Some(*x),
                _ => None,
            }
        };
        let step: Option<i64> = match n.kind.as_str() {
            k if k == E::card_kind() => next("value"),
            "sop/with_group" => next("geometry"),
            "sop/mesh" | "sop/mesh_planes" => {
                acc.push(Static::Mesh);
                return acc;
            }
            "sop/with_attr" if !has(&n.args, "when") => match (text(&n, "attribute", ""), text(&n, "owner", "point"), text(&n, "type", "vec3")) {
                (Some(name), Some(owner), Some(kind)) if !name.is_empty() => {
                    acc.push(Static::Write(owner, name, kind));
                    let x = next("geometry");
                    x
                }
                _ => {
                    acc.push(Static::Open);
                    return acc;
                }
            },
            "sop/delete_attr" if !has(&n.args, "when") => match (text(&n, "attribute", ""), text(&n, "owner", "point")) {
                (Some(pattern), Some(owner)) if !pattern.is_empty() && literal_pattern(&pattern) => {
                    acc.push(Static::Delete(owner, pattern));
                    let x = next("geometry");
                    x
                }
                _ => {
                    acc.push(Static::Open);
                    return acc;
                }
            },
            _ => {
                acc.push(Static::Open);
                return acc;
            }
        };
        match step {
            Some(x) => {
                id = x;
                depth += 1;
            }
            None => {
                acc.push(Static::Open);
                return acc;
            }
        }
    }
}

fn static_facts_key(node: &dyn Fn(i64) -> Option<ENode>, id: i64) -> String {
    static_attributes(node, id)
        .iter()
        .map(|s| match s {
            Static::Write(o, n, k) => format!("w{o}:{k}:{n}"),
            Static::Delete(o, p) => format!("d{o}:{p}"),
            Static::Mesh => "m".to_owned(),
            Static::Open => "?".to_owned(),
        })
        .collect::<Vec<_>>()
        .join(";")
}

fn static_source_of(node: &dyn Fn(i64) -> Option<ENode>, value: &Value) -> Option<Value> {
    const OWNERS: [&str; 4] = ["point", "vertex", "primitive", "detail"];
    const KINDS: [&str; 8] = ["float", "int", "vec2", "vec3", "vec4", "text", "float_array", "int_array"];
    let Value::Source(g) = value else { return None };
    let (op, args) = (&g.name, &g.fields);
    if op != "sop/has_attr" {
        return None;
    }
    let text = |key: &str, default: &str| -> Option<String> {
        match args.get_str(key) {
            None => Some(default.to_owned()),
            Some(Value::Text(t)) => Some(txt(t)),
            Some(_) => None,
        }
    };
    let kind: Option<Option<String>> = match args.get_str("type") {
        None => Some(None),
        Some(Value::Text(k)) if KINDS.contains(&txt(k).as_str()) => Some(Some(txt(k))),
        Some(_) => None,
    };
    match (args.get_str("geometry"), text("attribute", ""), text("owner", "point"), kind) {
        (Some(Value::Deferred(t, id)), Some(name), Some(owner), Some(kind)) if is_geometry_ty(t) && !name.is_empty() && OWNERS.contains(&owner.as_str()) => {
            let answer = static_attributes(node, *id).into_iter().find_map(|s| match s {
                Static::Write(o, n, k) if o == owner && n == name => Some(Some(kind.is_none() || kind.as_deref() == Some(k.as_str()))),
                Static::Delete(o, p) if o == owner && p == name => Some(Some(false)),
                Static::Write(..) | Static::Delete(..) => None,
                Static::Mesh => Some(Some(owner == "point" && name == "P" && (kind.is_none() || kind.as_deref() == Some("vec3")))),
                Static::Open => Some(None),
            });
            Some(match answer {
                Some(Some(b)) => Value::Bool(b),
                _ => value.clone(),
            })
        }
        _ => Some(value.clone()),
    }
}

static HOOKS: std::sync::Once = std::sync::Once::new();

/// Install evaluator host hooks once before the first lowering: inline parameters, live kernels, static facts and sources.
pub fn install_hooks() {
    HOOKS.call_once(|| {
        E::set_inline_parameters(Arc::new(|checked: &Workspace, d: &NodeDefinition| inline_policy(checked, d)));
        // an inlined call's live arguments stay its kernels' data only where a strict kernel takes
        // them: a noise's seed is a region constant, so such a call stays a node of its own
        E::set_live_kernels(Arc::new(|nodes: &[ENode]| {
            nodes.iter().all(|n| match kernel_data(n) {
                Some(data) if E::frame_dependent(&data) => {
                    executor::compile(&data, &executor::CompileOptions { strict: true, sink: Some(Sink::SopInput), ..Default::default() }).is_ok()
                }
                _ => true,
            })
        }));
        E::set_static_facts(Arc::new(|node: &dyn Fn(i64) -> Option<ENode>, id: i64| static_facts_key(node, id)));
        E::set_static_source(Arc::new(|node: &dyn Fn(i64) -> Option<ENode>, value: &Value| static_source_of(node, value)));
    });
}

fn fused_entries(args: &[(Symbol, Value)]) -> R<Vec<(String, String, Value)>> {
    match get(args, FUSED_WRITES) {
        Some(Value::List(entries)) => entries
            .iter()
            .map(|e| match e {
                Value::Record(f) if f.len() == 3 && f[0].0 == "attribute" && f[1].0 == "type" && f[2].0 == "values" => match (&f[0].1, &f[1].1) {
                    (Value::Text(n), Value::Text(k)) => Ok((txt(n), txt(k), f[2].1.clone())),
                    _ => Err(fail("E_LOWER", "A fused write's earlier writes are attribute/type/values records")),
                },
                _ => Err(fail("E_LOWER", "A fused write's earlier writes are attribute/type/values records")),
            })
            .collect(),
        _ => Ok(Vec::new()),
    }
}

fn static_cpu_data(data: &Value) -> bool {
    !(E::frame_dependent(data) || E::state_dependent(data)) && ak::sources(data).is_empty() && ak::context_reads(data) == deps_mod::STATIC
}

fn same_function(a: FnId, b: FnId) -> bool {
    a == b
        || (E::residual::function_id(a) == E::residual::function_id(b)
            && E::residual::function_origin(a) == E::residual::function_origin(b)
            && E::host::function_scope(a) == E::host::function_scope(b)
            && E::residual::function_name(a) == E::residual::function_name(b)
            && {
                let (x, y) = (E::residual::function_bindings(a), E::residual::function_bindings(b));
                x.len() == y.len() && x.iter().zip(y.iter()).all(|((an, av), (bn, bv))| an == bn && av == bv)
            })
}

pub fn objects(lowered: &T) -> Vec<(usize, network::Network, i64)> {
    lowered.graphs.iter().filter_map(|g| g.root.map(|root| (g.instance, g.network.clone(), root))).collect()
}

/// One host call lowers a synthetic workspace. Memoize the source digest by the checked workspace
/// content: 8 entries (each pins a workspace's forms).
static DIGEST_CACHE: LazyLock<lru::Memo<Vec<usize>, String>> = LazyLock::new(|| lru::Memo::new("flow_sop.digests", 8));

fn cached_digest(checked: &Workspace, extra: &[NodeDefinition], compute: &dyn Fn() -> String) -> String {
    // Keyed by the identity (address) of the forms the lowering shares: a one-call lowering rebuilds the
    // lists (graphs = [call]) but shares their forms.
    let mut key: Vec<usize> = Vec::new();
    key.extend(checked.source.iter().map(|s| s as *const Syntax as usize));
    key.push(0);
    key.extend(checked.macros.iter().map(|s| s as *const Syntax as usize));
    key.push(1);
    key.extend(checked.defs.iter().map(|g| g as *const WGraph as usize));
    key.push(2);
    key.extend(checked.nodes.iter().map(|g| Arc::as_ptr(g) as usize));
    key.push(3);
    key.extend(checked.graphs.iter().map(|g| g as *const WGraph as usize));
    key.push(4);
    key.extend(extra.iter().map(|g| g as *const NodeDefinition as usize));
    if let Some(digest) = DIGEST_CACHE.get(&key) {
        return (*digest).clone();
    }
    DIGEST_CACHE.insert(key, compute()).as_ref().clone()
}

// ---------------------------------------------------------------------------------------------
// One lowering of a checked workspace: the qualified plan, the per-kind node builders and the zone,
// kernel and preview machinery over it. `lower_checked` recurses for cooked calls and a node's own
// cook (one inlined call).

#[derive(Clone)]
pub struct Options {
    pub provenance_tags: bool,
    /// Editor probe records; command-line validation does not consume them.
    pub record: bool,
    pub tag_base: i64,
    pub reference: bool,
    pub gpu: gpu::Config,
    pub defer: bool,
    pub strict_body: bool,
    pub defer_body_errors: bool,
    pub kernel_bindings: Vec<(FnId, i64)>,
    pub clock: Clock,
    pub on_profile: Option<OnProfile>,
    pub compiled_ids: PathMap,
    pub sites: Vec<W::Path>,
    pub inputs: Option<Vec<(String, Vec<(Symbol, Value)>)>>,
    /// The Lisp-node environment (`CallEnvShared::id`) whose body this lowering builds; 0 otherwise.
    pub body_of: u64,
}

pub fn default_clock() -> Clock {
    Arc::new(|| std::time::SystemTime::now().duration_since(std::time::UNIX_EPOCH).map_or(0.0, |d| d.as_secs_f64()))
}

impl Default for Options {
    fn default() -> Options {
        Options {
            provenance_tags: true,
            record: true,
            tag_base: 0,
            reference: false,
            gpu: gpu::default(),
            defer: false,
            strict_body: false,
            defer_body_errors: false,
            kernel_bindings: Vec::new(),
            clock: default_clock(),
            on_profile: None,
            compiled_ids: PathMap::new(),
            sites: Vec::new(),
            inputs: None,
            body_of: 0,
        }
    }
}

type Lazy = Arc<dyn Fn() -> String + Send + Sync>;

fn lazy(f: Box<dyn FnOnce() -> String + Send + Sync>) -> Lazy {
    let cell = Arc::new(std::sync::LazyLock::new(f));
    Arc::new(move || (**cell).clone())
}

#[derive(Clone)]
enum Kind {
    Arrays,
    Metadata,
    Attribute,
    Group,
    Delete,
    Curve,
    Zone,
    Resource,
    Volume,
    Card,
}

struct Ids {
    ids: PathMap,
    site_table: HashMap<W::Path, i64>,
    site_list: Vec<W::Path>,
}

type HostHandle = (Ty, Option<node::T>, Option<sop::session::Output>);

pub struct Lowerer {
    services: Arc<CookServices>,
    prepared: Mutex<HashMap<i64, Prepared>>,
}

impl std::ops::Deref for Lowerer {
    type Target = CookServices;
    fn deref(&self) -> &CookServices { &self.services }
}

/// Cook state never owns prepared factories or nodes made from this state.
pub struct CookServices {
    o: Options,
    factories: Arc<Vec<Factory>>,
    checked: Arc<Workspace>,
    evaluated: Arc<E::Eval>,
    _roots: E::Roots,
    profile: Arc<profile::T>,
    plan: Plan,
    templ: Vec<bool>,
    compiled: Vec<i64>,
    kernel_source: Lazy,
    card_sources: OnceLock<HashMap<W::Path, Vec<(Vec<i64>, Lazy)>>>,
    ids: Mutex<Ids>,
    zinfos: Mutex<HashMap<i64, Zinfo>>,
    params_cache: Mutex<HashMap<String, Vec<port::Parameter>>>,
    pending: Mutex<Vec<Pending>>,
    provenance: Mutex<BTreeMap<i64, Origin>>,
    tags: AtomicI64,
    zones: Mutex<Vec<Zone>>,
    concat_tags: Mutex<HashMap<(W::Path, Vec<i64>), i64>>,
    lisp_factories: Vec<Factory>,
    call_env: Arc<CallEnvShared>,
    image_origins: Arc<Mutex<HashMap<(i64, W::Path, Vec<i64>), Option<W::Path>>>>,
    volatile_nodes: Mutex<BTreeMap<i64, ()>>,
    volatile: Mutex<Vec<bool>>,
}

/// A zone owns only its upstream template factories, never the enclosing factory cache.
struct ZoneCook {
    services: Arc<CookServices>,
    prepared: HashMap<i64, Prepared>,
}

impl std::ops::Deref for ZoneCook {
    type Target = CookServices;
    fn deref(&self) -> &CookServices { &self.services }
}

pub struct CallEnvShared {
    /// Unique per environment: its bodies' builds share the operators and factories they close over.
    id: u64,
    checked: Arc<Workspace>,
    factories: Vec<Factory>,
    o: Options,
    def_context_use: OnceLock<Arc<Vec<bool>>>,
    /// `checked.packed` positions by their path's owner (first segment; `None` for the root).
    packed_owners: OnceLock<BTreeMap<Option<Symbol>, Vec<usize>>>,
}

impl CookServices {
    fn deferred_cpu(&self, data: &Value) -> bool {
        self.o.defer && E::is_live(data) && static_cpu_data(data)
    }

    /// A node of an inlined body (its site is under a card's `node:kind`) compiles strictly; its
    /// refusals cook as errors rather than refusing the program.
    fn inlined(node: Option<&ENode>) -> bool {
        node.is_some_and(|n| n.site.iter().any(|s| s.starts_with("node:")))
    }

    /// An inlined body's kernels key on its card (declaration cone and canonical parameters), not on
    /// the whole authored source, so an edit elsewhere keeps them cached, as the card was.
    fn card_sources(&self) -> &HashMap<W::Path, Vec<(Vec<i64>, Lazy)>> {
        self.card_sources.get_or_init(|| {
            let mut table: HashMap<W::Path, Vec<(Vec<i64>, Lazy)>> = HashMap::new();
            let checked = self.checked.clone();
            let authored: Lazy = {
                let checked = checked.clone();
                lazy(Box::new(move || E::authored_key(&checked)))
            };
            for n in &self.evaluated.plan.nodes {
                if n.kind != E::card_kind() {
                    continue;
                }
                if let (Some(Value::Text(kind)), Some(parameters)) = (get(&n.args, "kind"), get(&n.args, "parameters")) {
                    let kind = txt(kind);
                    if let Some(definition) = checked.nodes.iter().find(|d| d.kind.qualified == kind) {
                        // terms (a live argument's, a closure's) are their structure and what authored code they may call
                        fn terms(v: &Value) -> bool {
                            match v {
                                Value::Residual(_) | Value::Fn(_) => true,
                                Value::List(xs) => xs.iter().any(terms),
                                v @ (Value::Record(_) | Value::Struct(_) | Value::Source(_)) => v.geo_fields().unwrap().iter().any(|(_, v)| terms(v)),
                                _ => false,
                            }
                        }
                        let (checked2, definition2, parameters2, authored2) = (checked.clone(), definition.clone(), parameters.clone(), authored.clone());
                        let source = lazy(Box::new(move || {
                            let key = if terms(&parameters2) {
                                format!("{}{}", E::structure(&parameters2), authored2())
                            } else {
                                txt(&flow_syntax::value::key_of(&|_| unreachable!("no residual in a static key"), &parameters2))
                            };
                            digest(&format!("{}{}", declaration_key(&checked2, &definition2), key))
                        }));
                        let mut site = n.site.clone();
                        site.push(format!("node:{kind}").into());
                        table.entry(site).or_default().push((n.iter.clone(), source));
                    }
                }
            }
            table
        })
    }

    fn kernel_source_of(&self, node: Option<&ENode>) -> Lazy {
        if let Some(n) = node {
            if has(&n.args, FUSED_CHAIN) {
                // a fused write keys on every card it folds
                let chain: Vec<ENode> = match get(&n.args, FUSED_CHAIN) {
                    Some(Value::List(ids)) => ids
                        .iter()
                        .filter_map(|v| match v {
                            Value::Int(id) => Some(self.evaluated.plan.nodes[*id as usize].clone()),
                            _ => None,
                        })
                        .collect(),
                    _ => Vec::new(),
                };
                let own = self.kernel_source_of(Some(&ENode { args: without(&n.args, FUSED_CHAIN), ..n.clone() }));
                let sources: Vec<Lazy> = chain.iter().map(|u| self.kernel_source_of(Some(u))).collect();
                return lazy(Box::new(move || {
                    let mut parts: Vec<String> = sources.iter().map(|s| s()).collect();
                    parts.push(own());
                    digest(&parts.join(";"))
                }));
            }
            if Self::inlined(Some(n)) || n.kind == E::card_kind() {
                // the innermost card: the site up to its last node: segment
                let site: Option<W::Path> = match get(&n.args, "kind") {
                    Some(Value::Text(kind)) if n.kind == E::card_kind() => {
                        let mut s = n.site.clone();
                        s.push(format!("node:{}", txt(kind)).into());
                        Some(s)
                    }
                    _ => {
                        let mut best = None;
                        for i in 0..n.site.len() {
                            if n.site[i].starts_with("node:") {
                                best = Some(n.site[..=i].to_vec());
                            }
                        }
                        best
                    }
                };
                return match site {
                    None => self.kernel_source.clone(),
                    Some(site) => match self.card_sources().get(&site).and_then(|entries| entries.iter().find(|(iter, _)| n.iter.starts_with(iter))) {
                        Some((_, source)) => source.clone(),
                        None => self.kernel_source.clone(),
                    },
                };
            }
        }
        self.kernel_source.clone()
    }

    /// An inlined body's kernel node, built once for its card: an edit elsewhere relowers the program
    /// but takes the node it built (over its new inputs), and a device keeps the kernels it compiled
    /// for it. The key is what the build reads: the card's key, the data's structure, and of each
    /// input its id and the facts along its pass-throughs; a node built for a device is taken only
    /// for that device.
    fn reuse(&self, node: Option<&ENode>, state: &Option<State>, elems: &Option<Vec<(Symbol, Value)>>, what: &str, data: &Value, inputs: &[node::T], build_fn: &dyn Fn() -> R<node::T>) -> R<node::T> {
        fn input_key(body_of: u64, input: &node::T) -> String {
            let facts = node::facts(input);
            let inputs = build::input_array(input);
            // A Lisp body's captured input is a fresh stand-in per build (its parameters name the
            // cooked node it forwards): within one environment (its operators and factories) the
            // body's nodes read only its slot, so the slot keys them across rebuilds and edits.
            let operation = node::operation(input);
            let mut s = if body_of != 0 && operation.starts_with("lisp_capture_") { format!("{operation}@{body_of}{facts:?}") } else { format!("{}{:?}", node::id(input), facts) };
            if let CookMode::DuplicateInput(i) | CookMode::InPlace(i) | CookMode::InstanceInput(i) | CookMode::Passthrough(i) = facts.cook_mode {
                if i >= 0 && (i as usize) < inputs.len() {
                    s.push('<');
                    s.push_str(&input_key(body_of, &inputs[i as usize]));
                }
            }
            s
        }
        let card = node.is_some_and(|n| n.kind == E::card_kind());
        if ak::has_parameters(data) || !(Self::inlined(node) || card) || state.is_some() || elems.is_some() {
            return build_fn();
        }
        let mut parts = vec![
            (self.kernel_source_of(node))(),
            what.to_owned(),
            E::structure(data),
            self.o.reference.to_string(),
            self.o.strict_body.to_string(),
            self.o.defer.to_string(),
            self.o.gpu.fast.to_string(),
            (self.o.gpu.policy == gpu::Policy::Qualification).to_string(),
        ];
        parts.extend(inputs.iter().map(|input| input_key(self.o.body_of, input)));
        let key = parts.join("\0");
        if let Some((backend, n)) = BUILT.get(&key).map(|entry| (*entry).clone()) {
            let same = match (&backend, &self.o.gpu.backend) {
                (Some(a), Some(b)) => Arc::ptr_eq(a, b),
                (None, None) => true,
                _ => false,
            };
            if same {
                return Ok(build::rebuild_with_inputs(&n, inputs));
            }
        }
        let n = { let _phase = flow_syntax::phase_timer::measure("lower.inlined_build"); build_fn()? };
        // a hit rebuilds over its own inputs: keeping this cook's would pin its whole input graph
        BUILT.insert(key, (self.o.gpu.backend.clone(), build::without_inputs(&n)));
        Ok(n)
    }

    fn kenv(&self, node: Option<&ENode>, strict: bool) -> KernelEnv {
        KernelEnv {
            gpu: self.o.gpu.clone(),
            profile: self.profile.clone(),
            clock: self.o.clock.clone(),
            strict_body: strict || Self::inlined(node),
            reference: self.o.reference,
            approx: self.checked.approx.clone(),
            kernel_source: self.kernel_source_of(node),
            checked: self.checked.clone(),
            factories: self.factories.clone(),
        }
    }

    /// Template and live rebuilds read the original plan: reuse the base allocated at preparation.
    fn resolve_provenance(&self, site: &W::Path, iter: &[i64], args: &mut [(Symbol, Value)]) -> R<()> {
        for (name, value) in args {
            if name.as_str() == "tag_base" && matches!(value, Value::Source(g) if g.ty == Ty::Int && g.name == "sop/provenance_base") {
                let base = self.concat_tags.lock().unwrap().get(&(site.clone(), iter.to_vec())).copied()
                    .ok_or_else(|| fail("E_LOWER", "Provenance request was not prepared."))?;
                *value = Value::Int(base);
            }
        }
        Ok(())
    }

    #[allow(clippy::too_many_arguments)]
    fn arrays_node(&self, node: Option<&ENode>, strict: Option<bool>, host: bool, state: Option<State>, elems: Option<Vec<(Symbol, Value)>>, operation: &str, args: &[(Symbol, Value)], sources: &[i64], inputs: &[node::T]) -> R<node::T> {
        let resolved = if args.iter().any(|(k, v)| k == "tag_base" && matches!(v, Value::Source(g) if g.ty == Ty::Int && g.name == "sop/provenance_base")) {
            let node = node.ok_or_else(|| fail("E_LOWER", "Provenance request has no owning node."))?;
            let mut args = args.to_vec();
            self.resolve_provenance(&node.site, &node.iter, &mut args)?;
            Some(args)
        } else {
            None
        };
        let args = resolved.as_deref().unwrap_or(args);
        let strict_param = strict.unwrap_or(self.o.strict_body);
        let what = format!("arrays {operation}{}", if host { "true" } else { "" });
        let env = self.kenv(node, strict_param);
        let opts = NodeOpts { check: Some(strict_param), host, state: state.clone(), elems: elems.clone(), resolve: None };
        self.reuse(node, &state, &elems, &what, &Value::Record(args.to_vec().into()), inputs, &|| geometry_arrays_node(&env, &opts, operation, args, sources, inputs))
    }

    #[allow(clippy::too_many_arguments)]
    fn attr_node(&self, node: Option<&ENode>, mut o: AttrOpts, name: &str, values: &Value, sources: &[i64], inputs: &[node::T]) -> R<node::T> {
        let mut fields = vec![("values".into(), values.clone())];
        for (_, _, v) in &o.prior {
            fields.push(("prior".into(), v.clone()));
        }
        if let Some(v) = &o.guard {
            fields.push(("when".into(), v.clone()));
        }
        if let Some(v) = &o.selection {
            fields.push(("selection".into(), v.clone()));
        }
        if let Some(v) = &o.default {
            fields.push(("default".into(), v.clone()));
        }
        let data = Value::Record(fields.into());
        let guards = node.map(|n| guards_of(FUSED_GUARDS, &n.args)).unwrap_or_default();
        let owner = o.owner.unwrap_or(rdk_core::attribute::Owner::Point);
        let kind = o.kind.clone().unwrap_or_else(|| "vec3".into());
        let deletes = o.deletes.clone().unwrap_or_default();
        let what = format!(
            "attribute {:?} {} {} {} {}",
            owner,
            kind,
            name,
            deletes.iter().map(|(a, b)| format!("{a}:{b}")).collect::<Vec<_>>().join(","),
            o.prior.iter().map(|(n, k, _)| format!("{n}:{k}")).collect::<Vec<_>>().join(",")
        );
        o.check = Some(self.o.strict_body);
        let env = self.kenv(node, self.o.strict_body);
        let (state, elems) = (o.state.clone(), o.elems.clone());
        let built = self.reuse(node, &state, &elems, &what, &data, inputs, &|| attribute_node(&env, &o, name, values, sources, inputs))?;
        Ok(guarded(guards, built))
    }

    fn grp_node(&self, node: Option<&ENode>, state: Option<State>, elems: Option<Vec<(Symbol, Value)>>, args: &[(Symbol, Value)], sources: &[i64], inputs: &[node::T]) -> R<node::T> {
        let env = self.kenv(node, self.o.strict_body);
        let opts = NodeOpts { check: Some(self.o.strict_body), host: false, state: state.clone(), elems: elems.clone(), resolve: None };
        self.reuse(node, &state, &elems, "group", &Value::Record(args.to_vec().into()), inputs, &|| group_node(&env, &opts, args, sources, inputs))
    }

    fn external_kernel(&self, f: FnId) -> Option<i64> {
        self.o.kernel_bindings.iter().find_map(|(candidate, source)| if same_function(*candidate, f) { Some(*source) } else { None })
    }

    fn int_arg(n: &ENode, k: &str) -> R<i64> {
        match get(&n.args, k) {
            Some(Value::Int(i)) => Ok(*i),
            _ => Err(fail("E_LOWER", &format!("Zone node without {k}"))),
        }
    }

    fn compiled_id(&self, node: &ENode) -> i64 {
        let mut ids = self.ids.lock().unwrap();
        let site = match ids.site_table.get(&node.site) {
            Some(i) => *i,
            None => {
                let i = ids.site_list.len() as i64;
                ids.site_table.insert(node.site.clone(), i);
                ids.site_list.push(node.site.clone());
                i
            }
        };
        let mut key = vec![node.inst, site];
        key.extend(node.iter.iter().map(|k| -(k + 1)));
        if let Some(id) = ids.ids.get(&key) {
            return *id;
        }
        let id = build::fresh_id();
        ids.ids.insert(key, id);
        id
    }

    /// What a zone reads: its collection and the outside geometry of its template.
    fn deps(&self, n: &ENode) -> R<Vec<i64>> {
        if is_zone(&n.kind) {
            let src = match n.args.first() {
                Some((_, Value::Deferred(Ty::Named(name), src))) if name == "geometry" => *src,
                _ => return Err(fail("E_LOWER", "Zone without geometry")),
            };
            let mut out = vec![src];
            out.extend(self.zinfo(n)?.captures);
            Ok(out)
        } else if is_geometry_arrays(&n.kind) {
            let direct = geo_of(&n.args);
            let mut out = direct.clone();
            out.extend(ak::sources(&geometry_arrays_data(&n.args)).into_iter().filter(|id| !direct.contains(id)));
            Ok(out)
        } else if ops::lowering(&n.kind) == Some(ops::Lowering::Volume) {
            let direct = geo_of(&n.args);
            let mut out = direct.clone();
            out.extend(ak::sources(&crate::volume_kernel::data(&n.args)).into_iter().filter(|id| !direct.contains(id)));
            Ok(out)
        } else if n.kind == "sop/delete_attr" && has(&n.args, "when") {
            let direct = geo_of(&[("geometry".into(), get(&n.args, "geometry").cloned().expect("geometry"))]);
            let mut out = direct.clone();
            out.extend(ak::sources(get(&n.args, "when").expect("when")).into_iter().filter(|id| !direct.contains(id)));
            Ok(out)
        } else if n.kind == "sop/with_attr" || n.kind == "sop/with_group" {
            let geometry = get(&n.args, "geometry").expect("geometry");
            let root = match geometry {
                Value::Deferred(_, id) => Some(*id),
                Value::NoGeo => None,
                _ => return Err(fail("E_LOWER", "Attribute write without geometry")),
            };
            let mut out: Vec<i64> = root.into_iter().collect();
            let data = if n.kind == "sop/with_group" { group_data(&n.args) } else { attribute_data(&n.args) };
            out.extend(ak::sources(&data).into_iter().filter(|id| Some(*id) != root));
            Ok(out)
        } else if n.kind == E::card_kind() {
            Ok(cooked_sources(get(&n.args, "value").expect("card value")))
        } else {
            let direct = geo_of(&n.args);
            fn captures(this: &CookServices, v: &Value) -> Vec<i64> {
                match v {
                    Value::Fn(f) => match this.external_kernel(*f) {
                        Some(source) => vec![source],
                        None => ak::sources(v),
                    },
                    Value::List(values) => values.iter().flat_map(|v| captures(this, v)).collect(),
                    _ => Vec::new(),
                }
            }
            let mut caps: Vec<i64> = n.args.iter().flat_map(|(_, v)| captures(self, v)).collect();
            caps.sort();
            caps.dedup();
            let mut out = direct.clone();
            out.extend(caps.into_iter().filter(|id| !direct.contains(id)));
            Ok(out)
        }
    }

    fn zinfo(&self, n: &ENode) -> R<Zinfo> {
        if let Some(z) = self.zinfos.lock().unwrap().get(&n.id) {
            return Ok(z.clone());
        }
        let (lo, hi, root) = (Self::int_arg(n, "lo")?, Self::int_arg(n, "hi")?, Self::int_arg(n, "body")?);
        let mut seen: BTreeSet<i64> = BTreeSet::new();
        let mut caps: Vec<i64> = Vec::new();
        fn visit(this: &CookServices, j: i64, lo: i64, hi: i64, seen: &mut BTreeSet<i64>, caps: &mut Vec<i64>) -> R<()> {
            if j >= lo && j < hi {
                if seen.insert(j) {
                    for d in this.deps(&this.plan.nodes[j as usize])? {
                        visit(this, d, lo, hi, seen, caps)?;
                    }
                }
            } else if !caps.contains(&j) {
                caps.push(j);
            }
            Ok(())
        }
        visit(self, root, lo, hi, &mut seen, &mut caps)?;
        let ekey = text_arg(&n.args, "element").map(flow_syntax::symbol::intern_owned);
        let live = (lo..hi).any(|id| self.plan.nodes[id as usize].args.iter().any(|(_, v)| E::frame_dependent(v)));
        let mut reads = deps_mod::STATIC;
        for id in lo..hi {
            for (_, v) in &self.plan.nodes[id as usize].args {
                reads = dep_union(reads, ak::input_reads(v));
            }
        }
        let stateful = (lo..hi).any(|id| self.plan.nodes[id as usize].args.iter().any(|(_, v)| E::state_dependent(v)));
        let z = Zinfo {
            plan_id: n.id,
            lo,
            hi,
            preview: None,
            root,
            live,
            reads,
            stateful,
            order: seen.into_iter().collect(),
            captures: caps,
            ekey,
            kind: if n.kind == "zone/points" { szone::Kind::Points } else { szone::Kind::Pieces },
            key: text_arg(&n.args, "key"),
            base: 0,
            count: Arc::new(AtomicI64::new(-1)),
            positions: Arc::new(Mutex::new(Arc::new(Vec::new()))),
        };
        self.zinfos.lock().unwrap().insert(n.id, z.clone());
        Ok(z)
    }

    fn parameters(&self, factory: &Factory) -> R<Vec<port::Parameter>> {
        let key = edit::factory_key(factory).to_owned();
        if let Some(p) = self.params_cache.lock().unwrap().get(&key) {
            return Ok(p.clone());
        }
        let parameters = port::parameters(false, edit::factory_fields(factory))?;
        self.params_cache.lock().unwrap().insert(key, parameters.clone());
        Ok(parameters)
    }

    fn lisp_definition(&self, kind: &str) -> Option<&NodeDefinition> {
        self.checked.nodes.iter().find(|d| d.kind.qualified == kind).map(Arc::as_ref)
    }

    /// The editor's provenance: a merge tags its input i with base + i.
    fn tag_sources(&self, cid: i64, args: &[(Symbol, Value)]) -> i64 {
        let sources = geo_of(args);
        let base = self.tags.load(Ordering::SeqCst);
        self.tags.store(base + sources.len() as i64, Ordering::SeqCst);
        let mut provenance = self.provenance.lock().unwrap();
        for (index, source) in sources.iter().enumerate() {
            let s = &self.plan.nodes[*source as usize];
            provenance.insert(base + index as i64, Origin { merge: cid, input: index as i64, source: self.compiled[*source as usize], site: s.site.clone(), iter: s.iter.clone() });
        }
        base
    }

    fn structural_node(&self, node: Option<&ENode>, residual: ResidualId, captures: &[(i64, Ty, node::T)]) -> R<node::T> {
        let kernel_source = self.kernel_source_of(node);
        let (profile, gpu, reference, strict_clock, factories) = (self.profile.clone(), self.o.gpu.clone(), self.o.reference, self.o.clock.clone(), self.factories.clone());
        let checked = self.checked.clone();
        let captures: Vec<(i64, Ty, node::T)> = captures.to_vec();
        per_context(
            &Value::Residual(residual),
            Arc::new(move |specialize: &dyn Fn(&Value) -> Value| {
                let residual = match specialize(&Value::Residual(residual)) {
                    Value::Residual(r) => r,
                    _ => unreachable!("a residual specializes to a residual"),
                };
                let program = flow_ir::core_lower::lower(Some(Value::Residual(residual)), None, true, Some(32768), None, residual)
                    .map_err(|name| fail("E_PACKED_FORM", &format!("Cooked selection cannot compile {name}.")))?;
                let inputs: Vec<node::T> = captures.iter().map(|(_, _, n)| n.clone()).collect();
                let captures: Vec<(i64, Ty)> = captures.iter().map(|(id, ty, _)| (*id, ty.clone())).collect();
                let state_slots = program.state_slots.len();
                let resident = !reference && gpu.fast && state_slots == 0 && gpu.backend.is_some();
                // Preparing cannot fail: a node replaced before it cooks (a Lisp call's inlined body
                // under its factory node, `lisp_sop::root`) never pays for it.
                let prepared: Arc<LazyPrepared> = Arc::new(LazyLock::new(Box::new(move || {
                    let _phase = flow_syntax::phase_timer::measure("lower.structural_prepare");
                    flow_ir::core_exec::prepare_value(&program, resident)
                })));
                let n = build::make(
                    build::Args {
                        parameters: kernel_source().into_bytes(),
                        cook_mode: CookMode::Generic,
                        inputs,
                        dependencies: ak::dependencies(&Value::Residual(residual)),
                        ..build::args("flow.geometry_select")
                    },
                    None,
                    {
                        let (profile, gpu, checked, captures, prepared, clock, factories) = (profile.clone(), gpu.clone(), checked.clone(), captures.clone(), prepared.clone(), strict_clock.clone(), factories.clone());
                        Arc::new(move |node_id, context, payloads| {
                            structural_cook(&StructEnv { profile: profile.clone(), gpu: gpu.clone(), reference, checked: checked.clone(), captures: captures.clone(), prepared: prepared.clone(), clock: clock.clone(), residual, state_slots, factories: factories.clone() }, node_id, context, payloads)
                        })
                    },
                );
                Ok(build::with_facts(Facts { reads: vec!["*".into()], writes: vec!["*".into()], ..node::facts(&n).clone() }, &n))
            }),
        )
    }
}

// ---------------------------------------------------------------------------------------------
// A cooked selection (a geometry decided by cooked data) executes its core program on the host,
// resolving cooked handles and host calls through a one-cook session.

type LazyPrepared = LazyLock<flow_ir::core_exec::Prepared, Box<dyn FnOnce() -> flow_ir::core_exec::Prepared + Send>>;

#[derive(Clone)]
struct StructEnv {
    profile: Arc<profile::T>,
    gpu: gpu::Config,
    reference: bool,
    checked: Arc<Workspace>,
    captures: Vec<(i64, Ty)>,
    prepared: Arc<LazyPrepared>,
    clock: Clock,
    residual: ResidualId,
    state_slots: usize,
    factories: Arc<Vec<Factory>>,
}

/// Lend the session to `f`: the lock is never held across the cook, which can re-enter (a nested
/// geometry lookup). A re-entrant call finds the slot empty and uses a fresh session; whichever
/// finishes second closes its own.
fn lend_session<X>(slot: &Mutex<Option<sop::session::T>>, f: impl FnOnce(&mut sop::session::T) -> X) -> X {
    let taken = slot.lock().unwrap().take();
    let mut session = taken.unwrap_or_else(|| {
        let mut s = sop::session::create(0, 0).expect("a session with no entries");
        sop::session::set_parallel_override(&mut s, Some(false));
        s
    });
    let out = f(&mut session);
    let mut guard = slot.lock().unwrap();
    if guard.is_none() {
        *guard = Some(session);
    } else {
        drop(guard);
        sop::session::close(&mut session);
    }
    out
}

struct HostRun {
    checked: Arc<Workspace>,
    factories: Arc<Vec<Factory>>,
    reference: bool,
    gpu: gpu::Config,
    profile: Arc<profile::T>,
    clock: Clock,
    context: sctx::T,
    handles: Mutex<HashMap<i64, HostHandle>>,
    geometries: Mutex<HashMap<i64, rdk_core::geometry::T>>,
    next: AtomicI64,
    session: Mutex<Option<sop::session::T>>,
    /// a failure raised inside a `geometry` lookup, reported once the resolver returns
    stash: Mutex<Option<Diagnostic>>,
    resolver: OnceLock<flow_ir::core_exec::ResolveFn>,
}

fn data_source(message: &str) -> Diagnostic {
    fail("E_DATA_SOURCE", message)
}

impl HostRun {
    fn handle_exists(&self, ty: &Ty, id: i64) -> R<()> {
        match self.handles.lock().unwrap().get(&id) {
            Some((actual, _, _)) if actual == ty => Ok(()),
            Some(_) => Err(data_source("A cooked handle has the wrong declared type.")),
            None => Err(data_source("A cooked handle is missing from this execution.")),
        }
    }

    fn snapshot(&self, ty: &Ty, id: i64) -> R<sop::session::Output> {
        self.handle_exists(ty, id)?;
        let validate = |value: sop::session::Output| -> R<sop::session::Output> {
            match (&value.payload, is_geometry_ty(ty), *ty == ty::image(), *ty == ty::volume()) {
                (payload::T::Geometry(_), true, _, _) | (payload::T::Image(_), _, true, _) | (payload::T::Volume(_), _, _, true) => Ok(value),
                _ => Err(data_source("A cooked handle returned a payload of the wrong type.")),
            }
        };
        let (node, output) = {
            let handles = self.handles.lock().unwrap();
            let (_, node, output) = handles.get(&id).unwrap();
            (node.clone(), output.clone())
        };
        match (output, node) {
            (Some(output), _) => validate(output),
            (None, None) => Err(data_source("A cooked handle has no result or prepared node.")),
            (None, Some(node)) => {
                let value = lend_session(&self.session, |session| sop::session::cook(session, None, &self.context, &node))?;
                let value = validate(value)?;
                self.handles.lock().unwrap().get_mut(&id).unwrap().2 = Some(value.clone());
                Ok(value)
            }
        }
    }

    fn geometry_r(&self, id: i64) -> R<rdk_core::geometry::T> {
        if let Some(g) = self.geometries.lock().unwrap().get(&id) {
            return Ok(g.clone());
        }
        let output = self.snapshot(&ty::geometry(), id)?;
        let geometry = match (output.payload, output.instances) {
            (payload::T::Geometry(g), None) => g,
            (payload::T::Geometry(source), Some(transforms)) => {
                rdk_ops::instance_copy::materialize_instances(&transforms, &source).map_err(|e| data_source(&rdk_core::error::to_string(&e)))?
            }
            _ => return Err(data_source("A geometry source has an image payload.")),
        };
        self.geometries.lock().unwrap().insert(id, geometry.clone());
        Ok(geometry)
    }

    /// Stash geometry lookup failures until the resolver returns.
    fn geometry(&self, id: i64) -> Option<rdk_core::geometry::T> {
        match self.geometry_r(id) {
            Ok(g) => Some(g),
            Err(e) => {
                self.stash.lock().unwrap().get_or_insert(e);
                None
            }
        }
    }

    fn volume(&self, id: i64) -> Option<sop::volume::T> {
        match self.snapshot(&ty::volume(), id).and_then(|o| payload::volume(&o.payload)) {
            Ok(v) => Some(v),
            Err(e) => {
                self.stash.lock().unwrap().get_or_insert(e);
                None
            }
        }
    }

    fn register_output(&self, ty: Ty, output: sop::session::Output) -> Value {
        let id = self.next.fetch_sub(1, Ordering::SeqCst);
        self.handles.lock().unwrap().insert(id, (ty.clone(), None, Some(output)));
        Value::Deferred(ty, id)
    }

    fn register_node(&self, ty: Ty, n: node::T) -> Value {
        let id = self.next.fetch_sub(1, Ordering::SeqCst);
        self.handles.lock().unwrap().insert(id, (ty.clone(), Some(n), None));
        Value::Deferred(ty, id)
    }

    fn cooked_term(self: &Arc<Self>, builder: &mut TermBuilder, form: flow_syntax::arena::SyntaxId, factories: &mut Vec<Factory>, ty: &Ty, value: &Value) -> R<Option<TermId>> {
        match value {
            Value::Deferred(actual, id) if ty::is_cooked(actual) => {
                if actual != ty {
                    return Err(data_source("A cooked argument has the wrong declared type."));
                }
                self.handle_exists(actual, *id)?;
                let key = format!("lisp_host_capture_{}", factories.len());
                // Editable zero-input factories must return zero-input nodes: compiling a borrowed
                // source directly would disconnect it.
                let (run, actual_c, id_c, key_c) = (Arc::downgrade(self), actual.clone(), *id, key.clone());
                let factory = edit::factory(
                    edit::factory_args(&key, &key, &["Lisp"]),
                    0,
                    Arc::new(move |_| {
                        let (run, actual, key) = (run.clone(), actual_c.clone(), key_c.clone());
                        Ok(build::make(
                            build::Args { parameters: id_c.to_string().into_bytes(), cook_mode: CookMode::Generator, ..build::args(&key) },
                            None,
                            Arc::new(move |_, _, _| run.upgrade().ok_or_else(|| data_source("A cooked handle outlived its execution."))?.snapshot(&actual, id_c).map(|o| node::Cooked { payload: o.payload, instances: o.instances })),
                        ))
                    }),
                );
                factories.push(factory);
                let kind = format!("sop/{key}");
                let ctx = if *actual == ty::image() { fctx::image() } else { fctx::sop() };
                Ok(Some(builder.push(None, ty, form, Draft::Call { kind, ctx, args: Vec::new() })))
            }
            Value::NoGeo if is_geometry_ty(ty) => {
                let syntax = builder.syntax_builder();
                let name = syntax.intern("nil");
                let nil = syntax.push(0, flow_syntax::arena::Node::Sym(name), rays_diagnostic::Span { start: 0, finish: 0 }, None);
                Ok(Some(builder.push(None, ty, nil, Draft::Nil)))
            }
            Value::List(values) => {
                let element = match ty {
                    Ty::List(element) => (**element).clone(),
                    _ => return Err(data_source("A cooked list has the wrong type.")),
                };
                let mut terms = Vec::new();
                for v in values.iter() {
                    terms.push(self.cooked_term(builder, form, factories, &element, v)?);
                }
                if terms.iter().all(|t| t.is_some()) {
                    Ok(Some(builder.push(None, ty, form, Draft::ListLit(terms.into_iter().map(Option::unwrap).collect()))))
                } else {
                    Ok(None)
                }
            }
            _ => Ok(None),
        }
    }

    fn deferred(v: &Value) -> bool {
        match v {
            Value::Source(_) => true,
            Value::Struct(g) if matches!(g.ty, Ty::Array(_)) => true,
            Value::Record(fields) => fields.iter().any(|(_, v)| Self::deferred(v)),
            Value::List(values) => values.iter().any(Self::deferred),
            _ => false,
        }
    }

    fn constant(v: &Value) -> bool {
        matches!(v, Value::Source(g) if g.name.starts_with("$core/constant-array/"))
    }

    fn resolve_fn(self: &Arc<Self>) -> flow_ir::core_exec::ResolveFn {
        self.resolver.get_or_init(|| {
            let run = Arc::downgrade(self);
            ln::resolver(Arc::new(move |v: &Value| {
                run.upgrade().ok_or_else(|| data_source("A cooked source belongs to an expired execution."))?.resolve(v)
            }))
        }).clone()
    }

    fn force_args(self: &Arc<Self>, keep_constant: bool, args: &[(Symbol, Value)]) -> R<Vec<(Symbol, Value)>> {
        args.iter()
            .map(|(name, value)| {
                let forced = if Self::deferred(value) && !(keep_constant && name == "values" && Self::constant(value)) {
                    let r = E::host::force_reference(value, sctx::input(&self.context), None, None, Some(self.resolve_fn()));
                    self.take_stash(r)?
                } else {
                    value.clone()
                };
                Ok((name.clone(), forced))
            })
            .collect()
    }

    fn take_stash<A>(&self, r: R<A>) -> R<A> {
        match self.stash.lock().unwrap().take() {
            Some(e) if r.is_err() => Err(e),
            _ => r,
        }
    }

    /// sop/mesh, sop/mesh_planes and sop/remap build their node directly from the evaluated
    /// arguments: the former synthetic one-node workspace was checked, evaluated and lowered per call.
    fn host_geometry_arrays(self: &Arc<Self>, lowerer: &HostLowering, ty: Ty, name: &str, args: &[(Symbol, Value)]) -> R<Value> {
        let op = flow_check::op::find(&self.checked.ops, name, &fctx::sop()).ok_or_else(|| data_source("A host call has no checked operator."))?;
        (op.check)(args)?;
        let scalar = |v: &Value| -> Option<param::Value> {
            match v {
                Value::Int(n) => Some(param::Value::Int(*n)),
                Value::Float(n) => Some(param::Value::Float(*n)),
                Value::Bool(b) => Some(param::Value::Bool(*b)),
                Value::Text(t) => Some(param::Value::Text(t.clone())),
                _ => None,
            }
        };
        flow_check::op::result_type(&op, &args.iter().map(|(n, v)| (n.clone(), flow_syntax::value::ty_of(v), scalar(v))).collect::<Vec<_>>())?;
        let direct = geo_of(args);
        let mut sources = direct.clone();
        sources.extend(ak::sources(&geometry_arrays_data(args)).into_iter().filter(|id| !direct.contains(id)));
        let mut inputs = Vec::new();
        for id in &sources {
            let actual = match self.handles.lock().unwrap().get(id) {
                Some((actual, _, _)) => actual.clone(),
                None => return Err(data_source("A cooked handle is missing from this execution.")),
            };
            self.handle_exists(&actual, *id)?;
            let (run, id_c, actual_c) = (Arc::downgrade(self), *id, actual);
            inputs.push(build::make(
                build::Args { parameters: id.to_string().into_bytes(), cook_mode: CookMode::Generator, ..build::args("lisp_host_capture") },
                None,
                Arc::new(move |_, _, _| run.upgrade().ok_or_else(|| data_source("A cooked handle outlived its execution."))?.snapshot(&actual_c, id_c).map(|o| node::Cooked { payload: o.payload, instances: o.instances })),
            ));
        }
        let n = (lowerer.arrays)(name, args, &sources, &inputs)?;
        Ok(self.register_node(ty, n))
    }

    fn call(self: &Arc<Self>, lowerer: &HostLowering, ty: Ty, catalog: bool, name: &str, args: Vec<(Symbol, Value)>) -> R<Value> {
        let checked = &self.checked;
        if catalog && !checked.nodes.iter().any(|n| n.kind.qualified == name) && !self.factories.iter().any(|f| format!("sop/{}", edit::factory_key(f)) == name) {
            return Err(data_source("A host call has no checked catalog kind."));
        }
        if !catalog && flow_check::op::find(&checked.ops, name, &fctx::sop()).is_none() {
            return Err(data_source("A host call has no checked operator."));
        }
        let guard = if catalog || (name != "sop/with_attr" && name != "sop/delete_attr") {
            None
        } else {
            match get(&args, "when") {
                None => None,
                Some(guard) => match self.force_args(false, &[("when".into(), guard.clone())])?.as_slice() {
                    [(_, Value::Bool(b))] => Some(*b),
                    _ => return Err(fail("E_ATTR_TYPE", &format!("{name} :when must be a bool"))),
                },
            }
        };
        if guard == Some(false) {
            return Ok(get(&args, "geometry").cloned().expect("a write has geometry"));
        }
        if !catalog && name == "sop/delete_attr" {
            // as its node cooks it: a one-call workspace would requalify the catalog
            let args = self.force_args(false, &args)?;
            let owner = get(&args, "owner").cloned().unwrap_or(Value::Text(b"point".as_slice().into()));
            return match (get(&args, "geometry"), get(&args, "attribute"), owner) {
                (Some(Value::Deferred(actual, id)), Some(Value::Text(pattern)), Value::Text(owner)) if is_geometry_ty(actual) => {
                    let target = self.geometry_r(*id)?;
                    let geometry = ak::delete_after(&[(txt(&owner), txt(pattern))], sctx::cancel_token(&self.context), &target)?;
                    Ok(self.register_output(ty::geometry(), sop::session::Output { payload: payload::T::Geometry(geometry), instances: None }))
                }
                _ => Err(data_source("sop/delete_attr needs geometry and text.")),
            };
        }
        let mut args = without(&args, "when");
        let selected = has(&args, "selection") || has(&args, "default");
        let materialize = !catalog
            && name == "sop/with_attr"
            && if selected {
                match get(&args, "values") {
                    Some(Value::Floats(1..=4, _)) => true,
                    Some(v) => Self::constant(v),
                    None => false,
                }
            } else {
                match (get(&args, "geometry"), get(&args, "values")) {
                    (Some(Value::Deferred(t, _)), Some(values @ Value::Record(_))) if is_geometry_ty(t) && Self::deferred(values) => match get(&args, "type") {
                        None => true,
                        Some(Value::Text(kind)) => ["vec2", "vec3", "vec4"].contains(&txt(kind).as_str()),
                        _ => false,
                    },
                    _ => false,
                }
            };
        if materialize {
            if sctx::cancelled(&self.context) {
                return Err(fail("E_CANCELLED", "Attribute kernel cancelled."));
            }
            if !selected {
                attribute_options(&args)?;
            }
            args = self.force_args(true, &args)?;
        }
        let borrowed: Option<Value> = if catalog || name != "sop/with_attr" {
            None
        } else {
            match (get(&args, "geometry"), get(&args, "attribute"), get(&args, "values")) {
                (Some(Value::Deferred(actual, id)), Some(Value::Text(attr)), Some(values)) if is_geometry_ty(actual) => {
                    if sctx::cancelled(&self.context) {
                        return Err(fail("E_CANCELLED", "Attribute kernel cancelled."));
                    }
                    let (owner, kind) = attribute_options(&args)?;
                    let attr = txt(attr);
                    let target = self.geometry_r(*id)?;
                    let materialized = match values {
                        Value::Floats(1..=4, _) | Value::IntArray(_) | Value::TextArray(_) => true,
                        Value::Record(fields) => {
                            if !selected && ["vec2", "vec3", "vec4"].contains(&kind.as_str()) {
                                !E::is_live(values)
                            } else {
                                matches!((fields.get_str("offsets"), fields.get_str("values")), (Some(Value::IntArray(_)), Some(Value::Floats(1, _) | Value::IntArray(_))))
                            }
                        }
                        _ => false,
                    };
                    let selection = get(&args, "selection");
                    let default = get(&args, "default");
                    let this = self.clone();
                    let geometry_fn = move |gid: i64| this.geometry(gid);
                    let first = if selection.is_some() || default.is_some() { None } else { ak::write_source(&geometry_fn, owner, &kind, &attr, values, &target)? };
                    let selected_materialized = match (selection, default) {
                        (None, None) => true,
                        (Some(Value::IntArray(_)), Some(Value::Float(_) | Value::Int(_) | Value::Vec2(..) | Value::Vec3(..) | Value::Vec4(..))) => true,
                        _ => false,
                    };
                    let grain = sctx::grain(&self.context);
                    let result: Option<rdk_core::geometry::T> = match first {
                        Some(g) => Some(g),
                        None if Self::constant(values) && selected_materialized => ak::write_constant_source(grain, owner, &kind, &attr, selection, default, values, &target)?,
                        None if materialized && selected_materialized => {
                            flow_syntax::value::validate(values)?;
                            Some(match (selection, default) {
                                (None, None) => ak::write(grain, owner, &kind, &attr, values, &target)?,
                                (Some(selection), Some(default)) => {
                                    flow_syntax::value::validate(selection)?;
                                    flow_syntax::value::validate(default)?;
                                    ak::write_selected(grain, owner, &kind, &attr, values, selection, default, &target)?
                                }
                                _ => return Err(fail("E_ATTR_SELECTION", "Selected writes require both selection and default.")),
                            })
                        }
                        None => None,
                    };
                    if sctx::cancelled(&self.context) {
                        return Err(fail("E_CANCELLED", "Attribute kernel cancelled."));
                    }
                    match result {
                        Some(geometry) => {
                            self.snapshot(&ty::geometry(), *id)?;
                            Some(self.register_output(ty::geometry(), sop::session::Output { payload: payload::T::Geometry(geometry), instances: None }))
                        }
                        None => None,
                    }
                }
                _ => None,
            }
        };
        if let Some(result) = borrowed {
            return Ok(result);
        }
        // The volume cook can generate packed data directly on the device.
        let resident_pack = !catalog && name == "sop/volume_pack" && !self.reference && self.gpu.fast && self.gpu.backend.is_some();
        let args = if resident_pack { args } else { self.force_args(false, &args)? };
        if !catalog && is_geometry_arrays(name) {
            return self.host_geometry_arrays(lowerer, ty, name, &args);
        }
        if !catalog && ops::lowering(name) == Some(ops::Lowering::Volume) {
            let direct = geo_of(&args);
            let mut sources = direct.clone();
            sources.extend(ak::sources(&crate::volume_kernel::data(&args)).into_iter().filter(|id| !direct.contains(id)));
            let mut inputs = Vec::new();
            for id in &sources {
                let actual = match self.handles.lock().unwrap().get(id) {
                    Some((actual, _, _)) => actual.clone(),
                    None => return Err(data_source("A cooked handle is missing from this execution.")),
                };
                self.handle_exists(&actual, *id)?;
                let (run, id_c, actual_c) = (Arc::downgrade(self), *id, actual);
                inputs.push(build::make(
                    build::Args { parameters: id.to_string().into_bytes(), cook_mode: CookMode::Generator, ..build::args("lisp_host_capture") },
                    None,
                    Arc::new(move |_, _, _| run.upgrade().ok_or_else(|| data_source("A cooked handle outlived its execution."))?.snapshot(&actual_c, id_c).map(|o| node::Cooked { payload: o.payload, instances: o.instances })),
                ));
            }
            let n = crate::volume_kernel::node(name, &args, &sources, &inputs, None, None, &self.gpu, false, self.reference, true, &self.checked.approx, &format!("host{}", HOST_SERIAL.fetch_add(1, Ordering::SeqCst)))?;
            return Ok(self.register_node(ty, n));
        }
        let call_context = if ty == ty::image() { fctx::image() } else { fctx::sop() };
        let mut builder = TermBuilder::new();
        let form = builder.import_form(&empty_form());
        let mut capture_factories: Vec<Factory> = Vec::new();
        let mut overrides: Vec<(Symbol, Value)> = Vec::new();
        let mut inputs = Vec::new();
        for (n, value) in &args {
            let vty = flow_syntax::value::ty_of(value);
            let default = self.cooked_term(&mut builder, form, &mut capture_factories, &vty, value)?;
            if default.is_none() {
                overrides.insert(0, (n.clone(), value.clone()));
            }
            inputs.push((n.clone(), vty, default));
        }
        let call_args = inputs.iter().map(|(n, ty, _)| (n.clone(), builder.push(None, ty, form, Draft::RefBinding(n.as_str().to_owned(), Vec::new())))).collect();
        let node = if catalog { Draft::Call { kind: name.to_owned(), ctx: call_context, args: call_args } } else { Draft::Op { op: name.to_owned(), args: call_args, skip: Vec::new() } };
        let body = builder.push(None, &ty, form, node);
        let arena = builder.freeze();
        let inputs = inputs.into_iter().map(|(name, ty, default)| (name.as_str().to_owned(), ty, default.map(|id| arena.handle(id)))).collect();
        let graph = WGraph { name: "lisp_host_call".into(), context: fctx::sop(), inputs, body: arena.handle(body), form: arena.syntax().handle(form) };
        // an operator call with no function argument needs none of the library: qualifying it would
        // walk every definition per call
        fn callable(v: &Value) -> bool {
            match v {
                Value::Fn(_) => true,
                Value::List(vs) => vs.iter().any(callable),
                v @ (Value::Record(_) | Value::Struct(_)) => v.geo_fields().unwrap().iter().any(|(_, v)| callable(v)),
                _ => false,
            }
        }
        let library = if catalog || overrides.iter().any(|(_, v)| callable(v)) {
            (**checked).clone()
        } else {
            Workspace { defs: Vec::new().into(), nodes: Vec::new().into(), packed: Vec::new().into(), packed_roots: Vec::new(), ..(**checked).clone() }
        };
        let mut factories = capture_factories;
        factories.extend(self.factories.iter().cloned());
        let lowered = lower_checked(
            factories,
            Options { reference: self.reference, gpu: self.gpu.clone(), strict_body: true, inputs: Some(vec![(graph.name.clone(), overrides)]), ..Options::default() },
            Workspace { graphs: vec![graph].into(), ..library },
        )?;
        match lowered.graphs.as_slice() {
            [graph] => match graph.root {
                None => Err(data_source("A cooked call returned no result.")),
                Some(root) => {
                    let n = edit::compile_node(&graph.network.geometry, root).map_err(|m| fail("E_LOWER", &m))?;
                    Ok(self.register_node(ty, n))
                }
            },
            _ => Err(data_source("A cooked call must return one typed result.")),
        }
    }

    fn resolve(self: &Arc<Self>, value: &Value) -> R<Value> {
        let result = (|| -> R<Value> {
            match value {
                Value::Source(g) if g.ty == Ty::Int && g.name == "$core/diagnostic_index" && g.fields.len() == 2 && g.fields[0].0 == "rows" && g.fields[1].0 == "policy" => {
                    let args = &g.fields;
                    let Value::Text(policy) = &args[1].1 else { return Err(fail("E_DIAGNOSTIC_CONTEXT", "Host diagnosis needs typed rows and policy.")) };
                    let grain = match txt(policy).as_str() {
                        "first" => None,
                        "range-last" => Some(sctx::grain(&self.context)),
                        _ => return Err(fail("E_DIAGNOSTIC_CONTEXT", "Unknown host diagnostic policy.")),
                    };
                    let check = || -> R<()> {
                        if sctx::cancelled(&self.context) {
                            Err(flow_syntax::value::fail("cancelled", "geometry operation was cancelled"))
                        } else {
                            Ok(())
                        }
                    };
                    match flow_syntax::value::error_row_index(&args[0].1, grain, Some(&check))? {
                        Some(index) => Ok(Value::Int(index)),
                        None => Err(fail("E_DIAGNOSTIC_CONTEXT", "Host diagnosis needs a failing row.")),
                    }
                }
                Value::Source(g) if g.name == "$core/diagnostic_index" => Err(fail("E_DIAGNOSTIC_CONTEXT", "Host diagnosis needs typed rows and policy.")),
                Value::Source(g) if g.name == "$core/complete" => { let (ty, args) = (&g.ty, &g.fields); match (args.len(), args.get_str("value")) {
                    (1, Some(Value::Deferred(actual, id))) if actual == ty && ty::is_cooked(ty) => {
                        self.snapshot(ty, *id)?;
                        Ok(Value::Deferred(ty.clone(), *id))
                    }
                    (1, Some(Value::NoGeo)) if is_geometry_ty(ty) => Ok(Value::NoGeo),
                    _ => Err(data_source("Protected completion needs one matching cooked handle.")),
                } },
                Value::Source(g) if g.name == "$core/cooked" && g.fields.len() == 1 && g.fields[0].0 == "id" => match &g.fields[0].1 {
                    Value::Int(id) => {
                        self.handle_exists(&g.ty, *id)?;
                        Ok(Value::Deferred(g.ty.clone(), *id))
                    }
                    _ => Err(data_source("A cooked handle is missing from this execution.")),
                },
                Value::Source(g) if g.name == "$core/operator" || g.name == "$core/catalog" => {
                    let (kind, ty, args) = (&g.name, &g.ty, &g.fields);
                    if !ty::is_cooked(ty) {
                        return Err(data_source("Host calls return a declared cooked type."));
                    }
                    match args.get_str("$name") {
                        Some(Value::Text(name)) => {
                            let rest: Vec<(Symbol, Value)> = args.iter().filter(|(n, _)| n != "$name" && n != "$context").cloned().collect();
                            self.call(&self.lowering(), ty.clone(), kind == "$core/catalog", &txt(name), rest)
                        }
                        _ => Err(data_source("A host call needs its checked kind.")),
                    }
                }
                value => {
                    let this = self.clone();
                    let this_v = self.clone();
                    let vols: crate::volume_kernel::VolumeLookup = Arc::new(move |id| this_v.volume(id));
                    crate::volume_kernel::resolve(&vols, value)
                        .unwrap_or_else(|| ak::resolve(Some(&self.context), &(Arc::new(move |id| this.geometry(id)) as ak::GeometryLookup), value))
                }
            }
        })();
        self.take_stash(result)
    }

    /// The pieces `host_geometry_arrays` needs of the enclosing lowering.
    fn lowering(self: &Arc<Self>) -> HostLowering {
        let run = self.clone();
        HostLowering {
            arrays: Box::new(move |name, args, sources, inputs| {
                let env = KernelEnv {
                    gpu: run.gpu.clone(),
                    profile: run.profile.clone(),
                    clock: run.clock.clone(),
                    strict_body: true,
                    reference: run.reference,
                    approx: run.checked.approx.clone(),
                    kernel_source: Arc::new(String::new),
                    checked: run.checked.clone(),
                    factories: run.factories.clone(),
                };
                geometry_arrays_node(&env, &NodeOpts { check: Some(true), host: true, resolve: Some(run.resolve_fn()), ..NodeOpts::default() }, name, args, sources, inputs)
            }),
        }
    }
}

struct HostLowering {
    arrays: Box<dyn Fn(&str, &[(Symbol, Value)], &[i64], &[node::T]) -> R<node::T>>,
}

fn structural_cook(env: &StructEnv, node_id: i64, context: &sctx::T, payloads: &[payload::T]) -> R<node::Cooked> {
    // prepared before the placement clock starts, as it was at lowering
    LazyLock::force(&env.prepared);
    let eligible = !env.reference && env.gpu.fast && env.state_slots == 0;
    let placed = if eligible {
        chain::place(&env.gpu, &env.profile, chain::site_of(&Value::Residual(env.residual)).expect("a residual has a site"), sctx::cpu_consumers(context, node_id))
    } else {
        chain::unplaced(chain::Route::Cpu)
    };
    let clock = env.clock.clone();
    let began = std::cell::Cell::new(clock());
    let used_device = std::cell::Cell::new(false);
    let scope = if placed.route != chain::Route::Cpu { env.gpu.backend.as_ref().and_then(|b| b.residency(true)).map(Arc::new) } else { None };
    let run = Arc::new(HostRun {
        checked: env.checked.clone(),
        factories: env.factories.clone(),
        reference: env.reference,
        gpu: env.gpu.clone(),
        profile: env.profile.clone(),
        clock: env.clock.clone(),
        context: context.clone(),
        handles: Mutex::new(HashMap::new()),
        geometries: Mutex::new(HashMap::new()),
        next: AtomicI64::new(-1),
        session: Mutex::new(None),
        stash: Mutex::new(None),
        resolver: OnceLock::new(),
    });
    for (index, (id, ty)) in env.captures.iter().enumerate() {
        run.handles.lock().unwrap().insert(*id, (ty.clone(), None, Some(sop::session::Output { payload: payloads[index].clone(), instances: None })));
    }
    let execute = |scope: Option<&Arc<Box<dyn gpu::Residency>>>| -> R<Value> {
        let host_source = scope.map(|scope| {
            let (run, scope) = (run.clone(), scope.clone());
            move |value: &Value| -> R<Option<Value>> {
                match value {
                    Value::Source(g) if g.name == "$core/operator" && is_geometry_ty(&g.ty) && g.fields.get_str("$name") == Some(&Value::Text(b"sop/mesh".as_slice().into())) => {
                        let (ty, args) = (&g.ty, &g.fields);
                        let points = match args.get_str("points") {
                            Some(p) => scope_count(&**scope, p)?,
                            None => None,
                        };
                        if points.is_none() {
                            Ok(None)
                        } else if sctx::cancelled(&run.context) {
                            Err(fail("E_CANCELLED", "Mesh kernel cancelled."))
                        } else {
                            match tki::mesh_resident_with(None, &**scope, &|name| args.get_str(name)) {
                                None => Ok(None),
                                Some(result) => {
                                    let geometry = result?;
                                    if sctx::cancelled(&run.context) {
                                        for (_, release) in rdk_core::geometry::releasers(&geometry) {
                                            release(false);
                                        }
                                        Err(fail("E_CANCELLED", "Mesh kernel cancelled."))
                                    } else {
                                        Ok(Some(run.register_output(ty.clone(), sop::session::Output { payload: payload::T::Geometry(geometry), instances: None })))
                                    }
                                }
                            }
                        }
                    }
                    _ => Ok(None),
                }
            }
        });
        let options = flow_ir::core_exec::Options {
            host_source: host_source.map(|f| Arc::new(f) as flow_ir::core_exec::HostSourceFn),
            resident: scope.map(|s| s.executor().clone()),
            resolve: Some(run.resolve_fn()),
            strict: true,
            force: Some(Arc::new({
                let run = run.clone();
                let live = sctx::input(context).clone();
                move |program: &flow_ir::packed::T| flow_ir::packed::force(program, &live, &flow_ir::packed::ForceOptions { resolve: Some(run.resolve_fn()), strict: true, ..Default::default() })
            })),
            ..Default::default()
        };
        let cancel = sctx::cancel_token(context).clone();
        let mut result = Err(fail("E_CANCELLED", "Geometry kernel cancelled."));
        E::with_interrupt(Arc::new(move || rdk_core::cancel::is_cancelled(&cancel)), &mut || result = flow_ir::core_exec::execute(&env.prepared, sctx::input(context), &options));
        result
    };
    let on_device = || -> R<Value> {
        used_device.set(scope.is_some());
        match execute(scope.as_ref()) {
            Err(_) if scope.is_some() && !sctx::cancelled(context) => {
                if let Some(s) = &scope {
                    s.executor().close();
                }
                used_device.set(false);
                execute(None)
            }
            result => result,
        }
    };
    let result = match placed.route {
        chain::Route::Device => on_device(),
        chain::Route::Cpu => execute(None),
        chain::Route::Probe(budget) => {
            let stop = began.get() + budget;
            let clock2 = env.clock.clone();
            let mut out: Option<R<Value>> = None;
            if E::with_interrupt(Arc::new(move || clock2() > stop), &mut || out = Some(execute(None))) {
                out.unwrap()
            } else {
                (placed.abandoned)();
                began.set(clock());
                on_device()
            }
        }
    };
    let result = result.and_then(|v| match v {
        Value::Deferred(ty, id) if ty::is_cooked(&ty) => run.snapshot(&ty, id),
        Value::NoGeo => Err(fail("E_LOWER", "Cooked selection returned empty geometry.")),
        _ => Err(data_source("Cooked selection must return a cooked handle.")),
    });
    if let Some(s) = &scope {
        s.executor().close();
    }
    if let Some(session) = run.session.lock().unwrap().as_mut() {
        sop::session::close(session);
    }
    result.map(|output| {
        if eligible && !sctx::cancelled(context) {
            if let payload::T::Geometry(g) = &output.payload {
                (placed.record)(g, used_device.get(), clock() - began.get());
            }
        }
        node::Cooked { payload: output.payload, instances: output.instances }
    })
}

fn scope_count(scope: &dyn gpu::Residency, value: &Value) -> R<Option<i64>> {
    scope.executor().count(value)
}

fn failed_node(d: Diagnostic) -> node::T {
    build::make(build::args("flow.failed"), None, Arc::new(move |_, _, _| Err(d.clone())))
}

fn kind_key(qualified: &str) -> String {
    qualified[4..].to_owned()
}

/// The factory of a checked Lisp declaration. `functions` are the call's function arguments;
/// `error` is an evaluation error of the call's own parameters, reported when it cooks.
fn lisp_factory(shared: &Arc<CallEnvShared>, kernel_source: &Lazy, error: Option<Diagnostic>, functions: &[(Symbol, Value)], provenance: Option<i64>, definition_index: usize) -> Factory {
    let _phase = flow_syntax::phase_timer::measure("lower.lisp_factory");
    let checked = shared.checked.clone();
    let definition = &checked.nodes[definition_index];
    let declaration_source: Lazy = {
        let checked = checked.clone();
        lazy(Box::new(move || {
            let definition = checked.nodes[definition_index].as_ref();
            cached_digest(&checked, std::slice::from_ref(definition), &|| ck::declaration_source(&checked, definition))
        }))
    };
    let functions: Vec<(Symbol, Value)> = definition
        .slots
        .iter()
        .filter_map(|slot: &Slot| {
            let values: Vec<Value> = functions.iter().filter(|(name, _)| *name == slot.name).flat_map(|(_, v)| function_elements(v)).map(Value::Fn).collect();
            match values.len() {
                0 => None,
                1 if !slot.rest => Some((slot.name.as_str().into(), values[0].clone())),
                _ => Some((slot.name.as_str().into(), Value::List(Arc::new(values)))),
            }
        })
        .collect();
    let roots = E::roots(functions.iter().map(|(_, value)| value));
    let key = kind_key(&definition.kind.qualified);
    let errored: Arc<Mutex<Option<Vec<(Symbol, Value)>>>> = Arc::new(Mutex::new(None));
    let category: Vec<String> = if definition.category.is_empty() { vec!["Custom".into()] } else { definition.category.clone() };
    let (shared_c, functions_c, kernel_source_c, key_c) = (shared.clone(), functions.clone(), kernel_source.clone(), key.clone());
    let construct = move |inputs: &[Option<node::T>]| -> Result<node::T, String> {
        let definition = &shared_c.checked.nodes[definition_index];
        let mut next = 0usize;
        let connected: Vec<(usize, Option<usize>)> = inputs
            .iter()
            .enumerate()
            .map(|(slot, input)| {
                (
                    slot,
                    input.as_ref().map(|_| {
                        let index = next;
                        next += 1;
                        index
                    }),
                )
            })
            .collect();
        let bindings: Vec<(String, Vec<usize>)> = definition
            .slots
            .iter()
            .enumerate()
            .map(|(slot, s)| (s.name.clone(), connected.iter().filter_map(|(index, input)| if *index == slot || (s.rest && *index >= slot) { *input } else { None }).collect()))
            .collect();
        let slots = &definition.slots;
        let geometry_inputs: Vec<bool> = inputs
            .iter()
            .enumerate()
            .filter_map(|(position, input)| {
                input.as_ref().map(|_| {
                    let slot = &slots[position.min(slots.len().saturating_sub(1))];
                    W::slot_ty(Some(slot), &definition.kind) == ty::geometry()
                })
            })
            .collect();
        let unbound_function = slots.iter().any(|slot| match &slot.ty {
            Some(Ty::Fn(_)) => !functions_c.iter().any(|(n, _)| *n == slot.name) && (slot.required || bindings.iter().find(|(n, _)| *n == slot.name).is_some_and(|(_, v)| !v.is_empty())),
            _ => false,
        });
        let source = format!(
            "{}{}",
            if functions_c.is_empty() { declaration_source() } else { kernel_source_c() },
            provenance.map_or(String::new(), |p| format!(";provenance={p}"))
        );
        let (shared, functions2, bindings2, error2, errored2) = (shared_c.clone(), functions_c.clone(), bindings, error.clone(), errored.clone());
        let roots = roots.clone();
        let build_body: ln::BuildFn = Arc::new(move |label: &str, context: &sctx::T, inputs: &[node::T], parameters: &[(Symbol, Value)]| {
            let _roots = &roots;
            let definition2 = &shared.checked.nodes[definition_index];
            let failed = match (&error2, &*errored2.lock().unwrap()) {
                (Some(_), None) => true,
                (Some(_), Some(original)) => original.as_slice() == parameters,
                (None, _) => false,
            };
            if error2.is_some() && errored2.lock().unwrap().is_none() {
                *errored2.lock().unwrap() = Some(parameters.to_vec());
            }
            if let (Some(diagnostic), true) = (&error2, failed) {
                return Ok(lisp_body_failed(&shared.checked, definition2, inputs, parameters, diagnostic.clone()));
            }
            build_call(&shared, provenance, definition2, &functions2, &bindings2, label, context, inputs, parameters)
        });
        ln::node(
            &ln::NodeOptions {
                kind: definition.kind.qualified.clone(),
                unbound_function,
                geometry_inputs,
                operation: definition.operation.clone(),
                version: definition.version,
                label: key_c.clone(),
                fields: definition.fields.clone(),
                normalizers: ep::for_node(&shared_c.checked, definition),
                source,
            },
            build_body,
            &inputs.iter().flatten().cloned().collect::<Vec<_>>(),
        )
    };
    let args = edit::FactoryArgs {
        description: definition.description.clone().unwrap_or_default(),
        operation: Some(definition.operation.clone()),
        fields: definition.fields.clone(),
        ..edit::factory_args(&key, &definition.label, &category.iter().map(String::as_str).collect::<Vec<_>>())
    };
    if definition.slots.is_empty() {
        edit::factory(args, 0, Arc::new(move |_| construct(&[])))
    } else {
        let args = edit::FactoryArgs {
            slots: Some(definition.slots.iter().map(|s| s.name.clone()).collect()),
            keyword_inputs: definition.keyword_inputs.clone(),
            input_types: Some(definition.slots.iter().map(|s| ty::to_string(&W::slot_ty(Some(s), &definition.kind))).collect()),
            ..args
        };
        let requirements: Vec<InputRequirement> = definition
            .slots
            .iter()
            .map(|s| match (s.required, s.rest) {
                (true, false) => InputRequirement::Required,
                (false, false) => InputRequirement::Optional,
                (true, true) => InputRequirement::Rest,
                (false, true) => InputRequirement::OptionalRest,
            })
            .collect();
        edit::factory_slots(args, requirements, Arc::new(move |inputs| construct(inputs)))
    }
}

impl CallEnvShared {
    /// One lowering of a Lisp-node body over its parameters, slots and forwarded captures.
    fn lower_call(&self, provenance: Option<i64>, kernel_bindings: Vec<(FnId, i64)>, factories: Vec<Factory>, inputs: Vec<(String, Vec<(Symbol, Value)>)>, checked: Workspace) -> R<T> {
        let o = &self.o;
        lower_checked(
            factories,
            Options { reference: o.reference, gpu: o.gpu.clone(), strict_body: true, defer_body_errors: true, kernel_bindings, provenance_tags: o.provenance_tags, tag_base: provenance.unwrap_or(0), on_profile: o.on_profile.clone(), inputs: Some(inputs), body_of: self.id, ..Options::default() },
            checked,
        )
    }

    /// A helper that names no context operator is its own specialization: shared across instances.
    fn def_context_use(&self) -> Arc<Vec<bool>> {
        self.def_context_use.get_or_init(|| Arc::new(self.checked.defs.iter().map(ck::uses_context).collect())).clone()
    }

    /// `checked.packed` in order, kept by owner: a body visits its owners, not every catalog site.
    fn packed_by_owner(&self, keep: &dyn Fn(Option<&Symbol>) -> bool) -> Vec<(W::Path, W::PackedForm)> {
        let owners = self.packed_owners.get_or_init(|| {
            let mut owners: BTreeMap<Option<Symbol>, Vec<usize>> = BTreeMap::new();
            for (i, (path, _)) in self.checked.packed.iter().enumerate() { owners.entry(path.first().cloned()).or_default().push(i); }
            owners
        });
        let mut kept: Vec<usize> = owners.iter().filter(|(owner, _)| keep(owner.as_ref())).flat_map(|(_, at)| at.iter().copied()).collect();
        kept.sort_unstable();
        kept.into_iter().map(|i| self.checked.packed[i].clone()).collect()
    }
}

/// A card's canonical parameters as the values of its schema's fields.
fn card_values(fields: &[param::FieldView], defaults: &[(String, param::Value)], parameters: &flow_syntax::value::Record) -> Vec<(String, param::Value)> {
    defaults
        .iter()
        .map(|(name, default)| {
            let expanded = fields.iter().find(|field| field.name == *name).and_then(|field| {
                let (group, axis) = field.vec3.as_ref()?;
                match parameters.get_str(group) {
                    Some(Value::Vec3(x, y, z)) => Some(Value::Float([*x, *y, *z][*axis as usize])),
                    _ => None,
                }
            });
            let v = match (parameters.get_str(name).or(expanded.as_ref()), default) {
                (Some(Value::Bool(b)), _) => param::Value::Bool(*b),
                (Some(Value::Int(n)), _) => param::Value::Int(*n),
                (Some(Value::Float(f)), _) => param::Value::Float(*f),
                (Some(Value::Text(t)), param::Value::Choice(_)) => param::Value::Choice(txt(t)),
                (Some(Value::Text(t)), _) => param::Value::Text(t.clone()),
                (_, value) => value.clone(),
            };
            (name.clone(), v)
        })
        .collect()
}

fn schema_defaults(schema: &param::Schema) -> Vec<(String, param::Value)> {
    schema.fields().iter().zip(schema.default().iter()).map(|(f, v)| (f.name().to_owned(), v.clone())).collect()
}

impl CookServices {
    fn find_factory(&self, key: &str) -> R<Factory> {
        self.factories
            .iter()
            .chain(self.lisp_factories.iter())
            .find(|f| edit::factory_key(f) == key)
            .cloned()
            .ok_or_else(|| fail("E_LOWER", &format!("Linked catalog has no {key}")))
    }


    fn curve_points(args: &[(Symbol, Value)]) -> R<Vec<(f64, f64, f64)>> {
        match get(args, "points") {
            Some(Value::List(values)) => values
                .iter()
                .map(|v| match v {
                    Value::Vec3(x, y, z) => Ok((*x, *y, *z)),
                    _ => Err(fail("E_LOWER", "sop/curve points must be vec3")),
                })
                .collect(),
            _ => Err(fail("E_LOWER", "sop/curve needs :points")),
        }
    }

    fn lower_default(&self, tag_base: Option<i64>, node: &ENode, args: &[(Symbol, Value)], cid: i64) -> R<Prepared> {
        let kind = node.kind.clone();
        let args: Vec<(Symbol, Value)> = if kind == "image/noise" { args.iter().map(|(n, v)| (if n == "freq" { "frequency".into() } else { *n }, v.clone())).collect() } else { args.to_vec() };
        let key = match kind.split('/').collect::<Vec<_>>().as_slice() {
            ["sop", key] => (*key).to_owned(),
            ["image", "noise"] => "image_noise".to_owned(),
            _ => return Err(fail("E_LOWER", &format!("Cannot lower {kind}"))),
        };
        let factory = if key == "image_noise" {
            sop::image_nodes::noise_factory()
        } else if key == "volume_from_points" && self.o.gpu.fast && !self.o.reference
            && self.o.gpu.backend.is_some()
        {
            sop::volume_raster_nodes::volume_from_points_with_device(crate::volume_kernel::point_binner(self.o.gpu.clone()))
        } else {
            match self.checked.nodes.iter().position(|d| d.kind.qualified == kind) {
                Some(_) if self.o.defer_body_errors && node.error.is_none() && self.checked.graphs.iter().any(|g| node.site.as_slice() == [flow_syntax::symbol::intern(&g.name), flow_syntax::symbol::intern("@result")]) => {
                    // a node's own cook is one inlined call: that call staying a node would cook the same lowering again
                    return Err(fail("E_LOWER", &format!("{kind} does not inline in its own cook")));
                }
                Some(definition_index) => {
                    // the editor's provenance: a Lisp sop/merge tags input i with base + i
                    let tag_base = if kind != "sop/merge" || !self.o.provenance_tags {
                        None
                    } else if tag_base.is_some() {
                        tag_base
                    } else {
                        Some(self.tag_sources(cid, &args))
                    };
                    lisp_factory(&self.call_env, &self.kernel_source, node.error.as_deref().cloned(), &args, tag_base, definition_index)
                }
                None => self.find_factory(&key)?,
            }
        };
        let names = edit::factory_slot_names(&factory).to_vec();
        let parameters = self.parameters(&factory)?;
        let requirements = edit::factory_inputs(&factory);
        let rest = requirements.iter().position(|r| matches!(r, InputRequirement::Rest | InputRequirement::OptionalRest));
        let mut arity = names.len();
        let mut next_rest = rest.unwrap_or(0);
        let mut slots: Vec<(usize, i64)> = Vec::new();
        let mut changes: Vec<(String, param::Value)> = Vec::new();
        let mut kernels: Vec<KernelInput> = Vec::new();
        let mut dynamic: Vec<Dynamic> = Vec::new();
        let input_types = edit::factory_input_types(&factory).to_vec();
        let mut add_function = |index: usize, declared_index: usize, name: &str, f: FnId, slots: &mut Vec<(usize, i64)>, kernels: &mut Vec<KernelInput>| -> R<()> {
            match self.external_kernel(f) {
                Some(source) => slots.push((index, source)),
                None => {
                    let signature = match ty::of_string(&input_types[declared_index]) {
                        Some(Ty::Fn(Some(signature))) => *signature,
                        _ => return Err(fail("E_LOWER", &format!("Input {name} does not declare a function signature"))),
                    };
                    let mut site = node.site.clone();
                    site.push(format!("~kernel:{name}:{index}").into());
                    let cid = self.compiled_id(&ENode { site, ..node.clone() });
                    kernels.push(KernelInput { index, cid, signature, fun: f, identity: build::fresh_id(), sources: ak::sources(&Value::Fn(f)) });
                }
            }
            Ok(())
        };
        fn add_rest(name: &str, value: &Value, next_rest: &mut usize, arity: &mut usize, slots: &mut Vec<(usize, i64)>, kernels: &mut Vec<KernelInput>, rest: usize, add_function: &mut dyn FnMut(usize, usize, &str, FnId, &mut Vec<(usize, i64)>, &mut Vec<KernelInput>) -> R<()>) -> R<()> {
            match value {
                Value::NoGeo => {}
                Value::Deferred(ty, id) if ty::is_cooked(ty) => {
                    slots.push((*next_rest, *id));
                    *next_rest += 1;
                    *arity = (*arity).max(*next_rest);
                }
                Value::Fn(f) => {
                    add_function(*next_rest, rest, name, *f, slots, kernels)?;
                    *next_rest += 1;
                    *arity = (*arity).max(*next_rest);
                }
                Value::List(values) => {
                    for v in values.iter() {
                        add_rest(name, v, next_rest, arity, slots, kernels, rest, add_function)?;
                    }
                }
                _ => return Err(fail("E_LOWER", "Repeated inputs need cooked values or functions")),
            }
            Ok(())
        }
        for (name, value) in &args {
            match (names.iter().position(|n| *name == *n), value) {
                (Some(index), value) if Some(index) == rest => add_rest(name, value, &mut next_rest, &mut arity, &mut slots, &mut kernels, rest.unwrap(), &mut add_function)?,
                (Some(_), Value::NoGeo) => {}
                (Some(index), Value::Deferred(ty, id)) if ty::is_cooked(ty) => slots.push((index, *id)),
                (Some(index), Value::Fn(f)) => add_function(index, index, name, *f, &mut slots, &mut kernels)?,
                (Some(_), _) => return Err(fail("E_LOWER", &format!("Slot {name} needs geometry"))),
                (None, value) => {
                    let parameter = port::find_parameter(&parameters, name)?;
                    if E::is_live(value) {
                        let p = parameter.clone();
                        dynamic.push((value.clone(), Arc::new(move |v: &Value| changes_of(&p, v))));
                    } else {
                        changes.extend(changes_of(&parameter, value)?);
                    }
                }
            }
        }
        Ok(Prepared { cid, factory, arity, dynamic, zone: None, slots, changes, kernels })
    }

    /// An inlined card's marker: a pass-through of the body's result, or the structural node of a
    /// body whose geometry is decided by cooked data.
    fn lower_card(self: &Arc<Self>, node: &ENode, args: &[(Symbol, Value)], cid: i64) -> R<Prepared> {
        let kind = match get(args, "kind") {
            Some(Value::Text(k)) => txt(k),
            _ => String::new(),
        };
        let key = match kind.find('/') {
            Some(i) => kind[i + 1..].to_owned(),
            None => kind.clone(),
        };
        let sources = self.deps(node)?;
        let this = self.clone();
        let node_c = node.clone();
        let args_c = args.to_vec();
        let (key_c, kind_c, sources_c) = (key.clone(), kind.clone(), sources.clone());
        let structural = Mutex::new(None);
        let build_inner: Arc<dyn Fn(&[node::T]) -> R<node::T> + Send + Sync> = Arc::new(move |inputs: &[node::T]| {
            match get(&args_c, "value") {
                Some(Value::Residual(residual)) => {
                    let mut structural = structural.lock().unwrap_or_else(std::sync::PoisonError::into_inner);
                    if let Some(template) = structural.as_ref() {
                        return Ok(build::rebuild_with_inputs(template, inputs));
                    }
                    let captures: Vec<(i64, Ty, node::T)> = sources_c.iter().zip(inputs.iter()).map(|(id, input)| (*id, this.plan.nodes[*id as usize].ty.clone(), input.clone())).collect();
                    let n = this.reuse(Some(&node_c), &None, &None, "structural", &Value::Residual(*residual), inputs, &|| {
                        let _phase = flow_syntax::phase_timer::measure("lower.structural_build");
                        this.structural_node(Some(&node_c), *residual, &captures)
                    })?;
                    let n = node::relabel(&key_c, &n);
                    *structural = Some(build::without_inputs(&n));
                    Ok(n)
                }
                _ => {
                    // a deferred check of a live argument fails the card's cook as the inlined call would have refused or failed
                    let n = build::make(
                        build::Args { label: Some(key_c.clone()), parameters: kind_c.clone().into_bytes(), cook_mode: CookMode::Passthrough(0), inputs: inputs.to_vec(), ..build::args("flow.card") },
                        None,
                        Arc::new(|_, _, payloads| Ok(node::Cooked { payload: payloads[0].clone(), instances: None })),
                    );
                    let n = build::with_input_use(InputUse::Forward(0), &n);
                    let n = build::with_facts(Facts { cook_mode: CookMode::Passthrough(0), elementwise: Elementwise::None, reads: Vec::new(), writes: Vec::new(), topology: Topology::Preserved, exact: true }, &n);
                    Ok(guarded(guards_of("guards", &args_c), n))
                }
            }
        });
        // the card's fields, for the inspector, handles and display; an edit goes through its text
        let schema_fn = {
            let (this, args_c, kind_c, build_inner) = (self.clone(), args.to_vec(), kind.clone(), build_inner.clone());
            move |n: node::T, inputs: &[node::T]| -> node::T {
                let _ = inputs;
                match (this.lisp_definition(&kind_c), get(&args_c, "parameters")) {
                    (Some(d), Some(Value::Record(parameters))) => {
                        let schema = Arc::new(ln::schema("parameters", &d.fields, &ep::for_node(&this.checked, &d)));
                        let values = card_values(&d.fields, &schema_defaults(&schema), parameters);
                        fn attach(n: node::T, schema: &Arc<param::Schema>, values: Vec<(String, param::Value)>, build_inner: &Arc<dyn Fn(&[node::T]) -> R<node::T> + Send + Sync>) -> node::T {
                            let positional: Vec<param::Value> = values.iter().map(|(_, v)| v.clone()).collect();
                            let (schema_c, values_c, build_c) = (schema.clone(), values.clone(), build_inner.clone());
                            let rebuild: node::RebuildFn = Arc::new(move |_label: &str, inputs: &[node::T], changed: &[param::Value]| {
                                // new inputs keep the card; a new value is an edit of its text
                                if changed == values_c.iter().map(|(_, v)| v.clone()).collect::<Vec<_>>().as_slice() {
                                    let rebuilt = build_c(inputs).map_err(keep_diagnostic)?;
                                    Ok(attach(rebuilt, &schema_c, values_c.clone(), &build_c))
                                } else {
                                    Err("An inlined card is edited through its text".to_owned())
                                }
                            });
                            node::parameterize_with_key(None, schema.clone(), positional, rebuild, &n).unwrap_or(n)
                        }
                        attach(n, &schema, values, &build_inner)
                    }
                    _ => n,
                }
            }
        };
        let factory = edit::factory(
            edit::factory_args("flow_card", &key, &["Flow"]),
            sources.len(),
            Arc::new(move |inputs: &[node::T]| {
                let n = build_inner(inputs).map_err(keep_diagnostic)?;
                Ok(schema_fn(n, inputs))
            }),
        );
        Ok(Prepared { cid, factory, arity: sources.len(), changes: Vec::new(), dynamic: Vec::new(), zone: None, kernels: Vec::new(), slots: sources.iter().enumerate().map(|(i, s)| (i, *s)).collect() })
    }

    fn native(&self, node: &ENode) -> Option<Kind> {
        if node.kind == E::card_kind() {
            return Some(Kind::Card);
        }
        if node.kind == "exact" && node.ty != ty::image() {
            return None;
        }
        ops::lowering(&node.kind).map(|l| match l {
            ops::Lowering::GeometryArrays => Kind::Arrays,
            ops::Lowering::Metadata => Kind::Metadata,
            ops::Lowering::AttributeWrite => Kind::Attribute,
            ops::Lowering::GroupWrite => Kind::Group,
            ops::Lowering::AttributeDelete => Kind::Delete,
            ops::Lowering::Curve => Kind::Curve,
            ops::Lowering::Zone => Kind::Zone,
            ops::Lowering::Resource => Kind::Resource,
            ops::Lowering::Volume => Kind::Volume,
        })
    }

}

impl Lowerer {
    fn prepare(self: &Arc<Self>, node: &ENode) -> R<Prepared> {
        if let Some(p) = self.prepared.lock().unwrap().get(&node.id) {
            return Ok(p.clone());
        }
        let template = self.templ[node.id as usize];
        let cid = self.compiled[node.id as usize];
        // an inlined merge body's provenance base (its sop/concat), allocated here as its card was
        let mut node = node.clone();
        if node.args.iter().any(|(k, v)| k == "tag_base" && matches!(v, Value::Source(g) if g.ty == Ty::Int && g.name == "sop/provenance_base")) {
            let base = if self.o.provenance_tags { self.tag_sources(cid, &node.args) } else { -1 };
            self.concat_tags.lock().unwrap().insert((node.site.clone(), node.iter.clone()), base);
            self.resolve_provenance(&node.site, &node.iter, &mut node.args)?;
        }
        let live: Vec<(Symbol, Value)> = node.args.iter().filter(|(_, v)| E::is_live(v)).cloned().collect();
        let resource = is_resource(&node);
        // a template node keeps its live arguments: each element forces them
        let args: Vec<(Symbol, Value)> = if template || kernel_data(&node).is_some() || resource || node.kind == E::card_kind() || (node.kind == "sop/delete_attr" && has(&node.args, "when")) {
            node.args.clone()
        } else {
            node.args.iter().map(|(n, v)| Ok((n.clone(), at_zero(v)?))).collect::<R<Vec<_>>>()?
        };
        let args = material_args(&node.kind, args);
        let p = match self.native(&node) {
            Some(kind) => self.lower_native(kind, &node, &args, cid)?,
            None => self.lower_default(None, &node, &args, cid)?,
        };
        if !template && kernel_data(&node).is_none() && !resource {
            let parameters = self.parameters(&p.factory)?;
            let mut pending = self.pending.lock().unwrap();
            for (field, value) in live {
                let field = if node.kind == "image/noise" && field == "freq" { "frequency".into() } else { field };
                if parameters.iter().any(|parameter| field == parameter.path) {
                    pending.insert(0, Pending { node: cid, field: field.as_str().to_owned(), value });
                }
            }
        }
        self.prepared.lock().unwrap().insert(node.id, p.clone());
        Ok(p)
    }

    fn lower_native(self: &Arc<Self>, kind: Kind, node: &ENode, args: &[(Symbol, Value)], cid: i64) -> R<Prepared> {
        let plain = |factory: Factory, sources: &[i64]| Prepared { cid, factory, arity: sources.len(), changes: Vec::new(), dynamic: Vec::new(), zone: None, kernels: Vec::new(), slots: sources.iter().enumerate().map(|(i, s)| (i, *s)).collect() };
        match kind {
            Kind::Card => self.services.lower_card(node, args, cid),
            Kind::Arrays => {
                let operation = node.kind.clone();
                let sources = self.deps(node)?;
                let (this, node_c, args_c, sources_c, op_c) = (self.services.clone(), node.clone(), args.to_vec(), sources.clone(), operation.clone());
                let factory = edit::factory(
                    edit::factory_args(geometry_arrays_key(&operation), geometry_arrays_label(&operation), &["Flow", "Topology"]),
                    sources.len(),
                    Arc::new(move |inputs: &[node::T]| this.arrays_node(Some(&node_c), None, false, None, None, &op_c, &args_c, &sources_c, inputs).map_err(keep_diagnostic)),
                );
                Ok(plain(factory, &sources))
            }
            Kind::Metadata => {
                let sources = geo_of(args);
                let factory = metadata_factory(&node.kind, args, &sources)?;
                Ok(plain(factory, &sources))
            }
            Kind::Group => {
                let sources = self.deps(node)?;
                let (this, node_c, args_c, sources_c) = (self.services.clone(), node.clone(), args.to_vec(), sources.clone());
                let factory = edit::factory(
                    edit::factory_args("flow.with_group", "Write group", &["Flow"]),
                    sources.len(),
                    Arc::new(move |inputs: &[node::T]| this.grp_node(Some(&node_c), None, None, &args_c, &sources_c, inputs).map_err(keep_diagnostic)),
                );
                Ok(plain(factory, &sources))
            }
            Kind::Resource => {
                let op = node.kind.clone();
                let factory = edit::factory(
                    edit::factory_args(&node.kind, &node.kind, &["Image"]),
                    0,
                    Arc::new(move |_| Ok(resource_image(&op, Err(fail("E_IMAGE", "This image needs an initial-domain image resolver."))))),
                );
                Ok(Prepared { cid, factory, slots: Vec::new(), arity: 0, changes: Vec::new(), dynamic: Vec::new(), zone: None, kernels: Vec::new() })
            }
            Kind::Volume => {
                let operation = node.kind.clone();
                let sources = self.deps(node)?;
                let cooked_state = self.cooked_volume_state(node).is_some();
                let (this, args_c, sources_c, op_c) = (self.services.clone(), args.to_vec(), sources.clone(), operation.clone());
                let factory = edit::factory(
                    edit::factory_args(crate::volume_kernel::op_key(&operation), crate::volume_kernel::op_label(&operation), &["Flow", "Volume"]),
                    sources.len(),
                    Arc::new(move |inputs: &[node::T]| {
                        crate::volume_kernel::node(&op_c, &args_c, &sources_c, inputs, None, None, &this.o.gpu, cooked_state, this.o.reference, this.o.strict_body, &this.checked.approx, &(this.kernel_source)())
                            .map_err(keep_diagnostic)
                    }),
                );
                Ok(plain(factory, &sources))
            }
            Kind::Attribute => {
                let deletes: Vec<(String, String)> = match get(args, FUSED_DELETES) {
                    Some(Value::List(deletes)) => deletes
                        .iter()
                        .map(|d| match d {
                            Value::Record(f) if f.len() == 2 && f[0].0 == "owner" && f[1].0 == "pattern" => match (&f[0].1, &f[1].1) {
                                (Value::Text(o), Value::Text(p)) => Ok((txt(o), txt(p))),
                                _ => Err(fail("E_LOWER", "A fused write's deletions are owner/pattern records")),
                            },
                            _ => Err(fail("E_LOWER", "A fused write's deletions are owner/pattern records")),
                        })
                        .collect::<R<Vec<_>>>()?,
                    _ => Vec::new(),
                };
                let prior = fused_entries(args)?;
                let args: Vec<(Symbol, Value)> = args.iter().filter(|(k, _)| ![FUSED_WRITES, FUSED_DELETES, FUSED_CHAIN].contains(&k.as_str())).cloned().collect();
                let (owner, kind) = attribute_options(&args)?;
                let name = match get(&args, "attribute") {
                    Some(Value::Text(n)) => txt(n),
                    _ => return Err(fail("E_LOWER", "Attribute name must be static text")),
                };
                let values = get(&args, "values").cloned().expect("a write has values");
                let mut sources = self.deps(node)?;
                if matches!(get(&args, "geometry"), Some(Value::NoGeo)) {
                    sources.insert(0, -1);
                }
                let (this, node_c, sources_c) = (self.services.clone(), node.clone(), sources.clone());
                let o = AttrOpts {
                    selection: get(&args, "selection").cloned(),
                    default: get(&args, "default").cloned(),
                    guard: get(&args, "when").cloned(),
                    prior,
                    owner: Some(owner),
                    kind: Some(kind),
                    deletes: Some(deletes),
                    ..AttrOpts::default()
                };
                let factory = edit::factory(
                    edit::factory_args("flow.with_attr", "Write attribute", &["Flow"]),
                    sources.len(),
                    Arc::new(move |inputs: &[node::T]| this.attr_node(Some(&node_c), o.clone(), &name, &values, &sources_c, inputs).map_err(keep_diagnostic)),
                );
                Ok(Prepared {
                    cid,
                    factory,
                    arity: sources.len(),
                    changes: Vec::new(),
                    dynamic: Vec::new(),
                    zone: None,
                    kernels: Vec::new(),
                    slots: sources.iter().enumerate().filter(|(_, s)| **s >= 0).map(|(i, s)| (i, *s)).collect(),
                })
            }
            Kind::Delete => {
                let name = match get(args, "attribute") {
                    Some(Value::Text(n)) => txt(n),
                    _ => return Err(fail("E_ATTR_NAME", "An attribute pattern must be text")),
                };
                let owner = match get(args, "owner") {
                    None => "point".to_owned(),
                    Some(Value::Text(o)) => txt(o),
                    Some(_) => return Err(fail("E_ATTR_OWNER", "An attribute owner must be text")),
                };
                let guard = get(args, "when").cloned();
                let guard_roots = guard.as_ref().map(|value| E::roots(std::iter::once(value)));
                let sources = if guard.is_none() { geo_of(args) } else { self.deps(node)? };
                let arity = sources.len();
                let sources_c = sources.clone();
                let factory = edit::factory(
                    edit::factory_args("flow.delete_attr", "Delete attribute", &["Flow"]),
                    arity,
                    Arc::new(move |inputs: &[node::T]| {
                        if inputs.is_empty() || inputs.len() - 1 != arity - 1 {
                            return Err("Attribute deletion needs one geometry".to_owned());
                        }
                        let extra = inputs[1..].to_vec();
                        let guarded = guard.as_ref().map(|guard| {
                            let (g, sources) = (guard.clone(), sources_c.clone());
                            let roots = guard_roots.clone();
                            let decide: Arc<dyn Fn(&sctx::T, &[rdk_core::geometry::T]) -> R<bool> + Send + Sync> = Arc::new(move |context, geometries| {
                                let _roots = &roots;
                                let geoms = geometries.to_vec();
                                let sources = sources.clone();
                                let resolve: flow_ir::core_exec::ResolveFn = {
                                    let context = context.clone();
                                    ln::resolver(Arc::new(move |v: &Value| {
                                        ak::resolve(Some(&context), &lookup(geoms.clone(), sources.clone()), v)
                                    }))
                                };
                                match E::host::force_reference(&g, sctx::input(context), None, None, Some(resolve))? {
                                    Value::Bool(b) => Ok(b),
                                    _ => Err(fail("E_ATTR_TYPE", "sop/delete_attr :when must be a bool")),
                                }
                            });
                            am::Guard { key: key_text(guard), dependencies: ak::dependencies(guard), inputs: extra.clone(), decide }
                        });
                        Ok(am::delete(guarded, &owner, &name, &inputs[0]))
                    }),
                );
                Ok(plain(factory, &sources))
            }
            Kind::Curve => {
                let mut dynamic: Vec<Dynamic> = Vec::new();
                let encode = |points: &[(Symbol, Value)]| -> R<Vec<(String, param::Value)>> {
                    Ok(vec![(curve::PARAMETER.to_owned(), param::Value::Text(curve::encode(&CookServices::curve_points(points)?).into_bytes().into()))])
                };
                let closed = match get(args, "closed") {
                    None => Vec::new(),
                    Some(Value::Bool(c)) => vec![(curve::CLOSED_PARAMETER.to_owned(), param::Value::Bool(*c))],
                    Some(_) => return Err(fail("E_LOWER", "sop/curve :closed must be a constant bool")),
                };
                let filled = match get(args, "filled") {
                    None => Vec::new(),
                    Some(Value::Bool(f)) => vec![(curve::FILLED_PARAMETER.to_owned(), param::Value::Bool(*f))],
                    Some(_) => return Err(fail("E_LOWER", "sop/curve :filled must be a constant bool")),
                };
                let mut changes = closed;
                changes.extend(filled);
                match get(args, "points") {
                    Some(points) if E::is_live(points) => {
                        dynamic.push((points.clone(), Arc::new(move |v: &Value| Ok(vec![(curve::PARAMETER.to_owned(), param::Value::Text(curve::encode(&CookServices::curve_points(&[("points".into(), v.clone())])?).into_bytes().into()))]))));
                    }
                    _ => changes.extend(encode(args)?),
                }
                Ok(Prepared { cid, factory: curve::factory(), arity: 0, slots: Vec::new(), changes, dynamic, zone: None, kernels: Vec::new() })
            }
            Kind::Zone => {
                let mut z = self.zinfo(node)?;
                z.base = self.tags.load(Ordering::SeqCst);
                z.count = Arc::new(AtomicI64::new(-1));
                z.positions = Arc::new(Mutex::new(Arc::new(Vec::new())));
                self.tags.store(z.base + szone::MAX_ELEMENTS, Ordering::SeqCst);
                let src = match geo_of(&args.iter().filter(|(k, _)| k == "geometry").cloned().collect::<Vec<_>>()).as_slice() {
                    [src] => *src,
                    _ => return Err(fail("E_LOWER", "Zone without geometry")),
                };
                let mut sources = vec![src];
                sources.extend(z.captures.iter().cloned());
                for id in &z.order {
                    let n = &self.plan.nodes[*id as usize];
                    if n.kind != "zone/element" {
                        self.prepare(n)?;
                    }
                }
                let base_site = self.plan.nodes[z.root as usize].site.clone();
                self.zones.lock().unwrap().push(Zone { cid, site: node.site.clone(), iter: node.iter.clone(), body_site: base_site, base: z.base, count: z.count.clone(), ekey: z.ekey.clone(), positions: z.positions.clone() });
                let (this, z_c) = (self.zone_cook(&z), z.clone());
                let factory = edit::factory_slots(
                    edit::FactoryArgs { slots: Some(vec!["input".to_owned()]), ..edit::factory_args("zone", "Loop over geometry", &["Copy"]) },
                    vec![InputRequirement::Rest],
                    Arc::new(move |nodes: &[Option<node::T>]| Ok(this.make_zone(None, Vec::new(), &z_c, nodes.iter().flatten().cloned().collect()))),
                );
                Ok(Prepared { cid, factory, arity: sources.len(), changes: Vec::new(), dynamic: Vec::new(), kernels: Vec::new(), zone: Some(z), slots: sources.iter().enumerate().map(|(i, s)| (i, *s)).collect() })
            }
        }
    }

    fn zone_cook(&self, z: &Zinfo) -> Arc<ZoneCook> {
        Arc::new(ZoneCook {
            services: self.services.clone(),
            prepared: self.prepared.lock().unwrap().iter().filter(|(id, _)| **id >= z.lo && **id < z.hi).map(|(id, p)| (*id, p.clone())).collect(),
        })
    }


}

impl CookServices {
    fn int_geo(&self, node: &ENode) -> R<i64> {
        match geo_of(&node.args.iter().filter(|(k, _)| k == "geometry").cloned().collect::<Vec<_>>()).as_slice() {
            [id] => Ok(*id),
            _ => Err(fail("E_LOWER", "Zone without geometry")),
        }
    }
    /// A kernel node of a function-valued input.
    fn kernel_node(&self, state: Option<State>, elems: Option<Vec<(Symbol, Value)>>, k: &KernelInput, inputs: &[node::T]) -> R<node::T> {
        let n = fk::node(state.as_ref(), self.o.reference, elems.as_deref(), k.identity, &k.signature, k.fun, &k.sources, inputs.to_vec());
        edit_r(build::restore_id(k.cid, &n))
    }

}

impl ZoneCook {
    fn prepare(&self, node: &ENode) -> R<Prepared> {
        self.prepared.get(&node.id).cloned().ok_or_else(|| fail("E_LOWER", "Zone template was not prepared"))
    }

    /// The zone node of a lowered graph: it cooks `z.root` once per element.
    fn make_zone(self: &Arc<Self>, state: Option<State>, outer: Vec<(Symbol, Value)>, z: &Zinfo, inputs: Vec<node::T>) -> node::T {
        let mut stamp = String::new();
        if let Some(state) = &state { write!(stamp, "{}", E::state_stamp(state)).unwrap(); }
        if let Some(choice) = &z.preview {
            stamp.push_str(&format!(";preview={}", digest(&format!("{choice:?}"))));
        }
        let select = z.preview.as_ref().and_then(|(_, probes)| probes.get(self.plan.nodes[z.plan_id as usize].iter.len()).copied());
        let (count, positions) = (z.count.clone(), z.positions.clone());
        let mut args = szone::args(z.kind, source_attribute(), z.base);
        args.report = Some(Arc::new(move |elements: &[szone::Element]| {
            count.store(elements.len() as i64, Ordering::SeqCst);
            *positions.lock().unwrap() = Arc::new(elements.iter().map(|e| e.position).collect());
        }));
        args.live = z.live;
        args.reads = z.reads;
        args.stamp = stamp;
        args.key = z.key.clone();
        args.select = select;
        let (this, z_c) = (self.clone(), z.clone());
        szone::node(
            args,
            Arc::new(move |inputs: &[node::T], context: &sctx::T| this.instantiate(state.clone(), outer.clone(), sctx::input(context).clone(), &z_c, inputs)),
            inputs,
        )
    }

    /// Re-root a geometry-loop template at the selected node. Unused bindings may have different
    /// captures from the authored result, so follow its cone.
    fn focus(self: &Arc<Self>, z: &Zinfo, target: i64, probes: &[i64]) -> R<Zinfo> {
        let contains = |z: &Zinfo| target >= z.lo && target < z.hi;
        let mut inner: Option<Zinfo> = None;
        for id in z.lo..z.hi {
            if is_zone(&self.plan.nodes[id as usize].kind) {
                let candidate = self.prepare(&self.plan.nodes[id as usize])?.zone.expect("a zone node has a zone");
                if contains(&candidate) && !inner.as_ref().is_some_and(|old| old.hi - old.lo >= candidate.hi - candidate.lo) {
                    inner = Some(candidate);
                }
            }
        }
        let root = inner.as_ref().map_or(target, |i| i.plan_id);
        let mut seen: BTreeSet<i64> = BTreeSet::new();
        let mut captures: Vec<i64> = Vec::new();
        fn visit(this: &Arc<ZoneCook>, z: &Zinfo, id: i64, root: i64, target: i64, probes: &[i64], seen: &mut BTreeSet<i64>, captures: &mut Vec<i64>) -> R<()> {
            if id >= z.lo && id < z.hi {
                if seen.insert(id) {
                    let node = &this.plan.nodes[id as usize];
                    let sources = if id == root && is_zone(&node.kind) {
                        let inner = this.focus(&this.prepare(node)?.zone.expect("a zone node has a zone"), target, probes)?;
                        let mut s = vec![this.int_geo(node)?];
                        s.extend(inner.captures);
                        s
                    } else {
                        this.deps(node)?
                    };
                    for s in sources {
                        visit(this, z, s, root, target, probes, seen, captures)?;
                    }
                }
            } else if !captures.contains(&id) {
                captures.push(id);
            }
            Ok(())
        }
        visit(self, z, root, root, target, probes, &mut seen, &mut captures)?;
        Ok(Zinfo { root, preview: Some((target, probes.to_vec())), captures, order: seen.into_iter().collect(), ..z.clone() })
    }


    /// One element's copy of the template, over the zone's own inputs.
    fn instantiate(self: &Arc<Self>, state: Option<State>, outer: Vec<(Symbol, Value)>, live: Frame, z: &Zinfo, inputs: &[node::T]) -> szone::ElementBody {
        let this = self.clone();
        let z = z.clone();
        let build_one = {
            let (this, z, state, live) = (this.clone(), z.clone(), state.clone(), live.clone());
            move |outer: &[(Symbol, Value)], bound: &mut HashMap<i64, node::T>, id: i64| -> R<()> {
                let n = this.plan.nodes[id as usize].clone();
                let p = this.prepare(&n)?;
                let mut options: Vec<Option<node::T>> = Vec::with_capacity(p.arity);
                for i in 0..p.arity {
                    if let Some(k) = p.kernels.iter().find(|k| k.index == i) {
                        let ins: Vec<node::T> = k.sources.iter().map(|s| bound[s].clone()).collect();
                        options.push(Some(this.kernel_node(state.clone(), Some(outer.to_vec()), k, &ins)?));
                    } else {
                        options.push(p.slots.iter().find(|(slot, _)| *slot == i).and_then(|(_, src)| bound.get(src).cloned()));
                    }
                }
                let present: Vec<node::T> = options.iter().flatten().cloned().collect();
                let mut changes = p.changes.clone();
                for (v, f) in &p.dynamic {
                    let forced = E::force_with(v, &live, state.as_ref().map(E::fork_state).as_ref(), Some(outer), None)?;
                    changes.extend(f(&forced)?);
                }
                let made = if let Some(inner) = &p.zone {
                    let inner = match &z.preview {
                        Some((target, probes)) if *target >= inner.lo && *target < inner.hi => this.focus(inner, *target, probes)?,
                        _ => inner.clone(),
                    };
                    let mut opts = vec![this.int_geo(&n)?];
                    opts.extend(inner.captures.iter().cloned());
                    let ins: Vec<node::T> = opts.iter().filter_map(|i| bound.get(i).cloned()).collect();
                    this.make_zone(state.clone(), outer.to_vec(), &inner, ins)
                } else if n.kind == "sop/with_attr" && get(&n.args, "geometry") != Some(&Value::NoGeo) {
                    let name = match get(&n.args, "attribute") {
                        Some(Value::Text(name)) => txt(name),
                        _ => return Err(fail("E_LOWER", "Attribute name must be static text")),
                    };
                    let (owner, kind) = attribute_options(&n.args)?;
                    this.attr_node(
                        Some(&n),
                        AttrOpts { state: state.clone(), elems: Some(outer.to_vec()), selection: get(&n.args, "selection").cloned(), default: get(&n.args, "default").cloned(), guard: get(&n.args, "when").cloned(), owner: Some(owner), kind: Some(kind), ..AttrOpts::default() },
                        &name,
                        get(&n.args, "values").expect("a write has values"),
                        &this.deps(&n)?,
                        &present,
                    )?
                } else if n.kind == "sop/with_group" {
                    this.grp_node(Some(&n), state.clone(), Some(outer.to_vec()), &n.args, &this.deps(&n)?, &present)?
                } else if is_geometry_arrays(&n.kind) {
                    this.arrays_node(Some(&n), None, false, state.clone(), Some(outer.to_vec()), &n.kind, &n.args, &this.deps(&n)?, &present)?
                } else {
                    // an element is built once, from its own values: building it from the shared
                    // ones and then applying its own would make them look like an edit (slots)
                    edit_r(ln::with_initial_changes(edit::factory_operation(&p.factory), &changes, &mut || edit::instantiate_optional(&p.factory, &options)))?
                };
                let made = edit_r(build::restore_id(p.cid, &made))?;
                let made = if changes.is_empty() { made } else { edit_r(node::apply_parameters(&made, &changes))?.0 };
                bound.insert(id, made);
                Ok(())
            }
        };
        // what does not read the element is built once per cook of the zone
        let mut shared: HashMap<i64, node::T> = HashMap::new();
        let mut varies: BTreeSet<i64> = BTreeSet::new();
        let mut failure: Option<Diagnostic> = None;
        for (k, j) in z.captures.iter().enumerate() {
            shared.insert(*j, inputs[k + 1].clone());
        }
        for id in &z.order {
            let n = &this.plan.nodes[*id as usize];
            let step = (|| -> R<()> {
                let special = n.kind == "zone/element" || is_zone(&n.kind);
                let p = if special { None } else { Some(this.prepare(n)?) };
                if special
                    || p.as_ref().is_some_and(|p| !p.dynamic.is_empty())
                    || kernel_data(n).is_some_and(|d| E::is_live(&d))
                    || p.as_ref().is_some_and(|p| !p.kernels.is_empty())
                    || this.deps(n)?.iter().any(|d| varies.contains(d))
                {
                    varies.insert(*id);
                    Ok(())
                } else {
                    build_one(&[], &mut shared, *id)
                }
            })();
            if let Err(e) = step {
                failure = Some(e);
                break;
            }
        }
        let (order, root, ekey) = (z.order.clone(), z.root, z.ekey.clone());
        let shared = Arc::new(shared);
        let varies = Arc::new(varies);
        let failure = Arc::new(failure);
        Arc::new(move |element: &szone::Element| {
            if let Some(e) = failure.as_ref() {
                return failed_node(e.clone());
            }
            let mut outer2 = outer.clone();
            if let Some(key) = &ekey {
                let (x, y, z) = element.position;
                outer2.insert(0, (key.clone(), Value::Vec3(x, y, z)));
            }
            let mut bound: HashMap<i64, node::T> = (*shared).clone();
            for id in &order {
                if varies.contains(id) {
                    if this.plan.nodes[*id as usize].kind == "zone/element" {
                        bound.insert(*id, szone::element_node(element));
                    } else if let Err(e) = build_one(&outer2, &mut bound, *id) {
                        return failed_node(e);
                    }
                }
            }
            bound.get(&root).cloned().unwrap_or_else(|| failed_node(fail("E_LOWER", "Zone body was not built")))
        })
    }
}

impl CookServices {
    fn sop_instance(&self, i: &Instance) -> bool {
        self.checked.graphs.iter().find(|g| g.name == i.graph).is_some_and(|g| ty::is_cooked(&fctx::result(g.context)))
    }

    fn reads_t(v: &Value) -> bool {
        E::frame_dependent(v)
    }

    /// volatile: live, or fed by a volatile node (plan order: inputs first). A loop over geometry
    /// whose body reads `t` is live, and so are the template nodes its elements are copies of (a copy
    /// keeps the template's id, so the elements share one volatile slot per node).
    fn compute_volatile(&self) -> R<()> {
        let mut volatile = vec![false; self.plan.nodes.len()];
        let mut nodes = self.volatile_nodes.lock().unwrap();
        for node in &self.plan.nodes {
            let id = node.id as usize;
            if self.compiled[id] == 0 {
                continue;
            }
            let mut v = self.deps(node)?.iter().any(|j| volatile[*j as usize]) || (is_zone(&node.kind) && self.zinfo(node)?.live);
            if !v && !is_zone(&node.kind) {
                v = node.args.iter().any(|(_, a)| {
                    if self.templ[id] || kernel_data(node).is_some() || node.kind == E::card_kind() {
                        Self::reads_t(a) || E::state_dependent(a)
                    } else {
                        E::is_live(a) || matches!(a, Value::Fn(_)) && (Self::reads_t(a) || E::state_dependent(a))
                    }
                });
            }
            if v {
                volatile[id] = true;
                nodes.insert(self.compiled[id], ());
            }
        }
        *self.volatile.lock().unwrap() = volatile;
        Ok(())
    }

    fn compiled_context(&self) -> BTreeMap<i64, i64> {
        self.compiled.iter().enumerate().filter(|(i, id)| **id != 0 && !self.templ[*i]).map(|(i, id)| (i as i64, *id)).collect()
    }

}

impl Lowerer {
    /// A packed state can advance during its volume cook, with the cooked captures
    /// available for the full state even when the node publishes only one record field.
    fn cooked_volume_state(&self, node: &ENode) -> Option<ResidualId> {
        use flow_check::term_arena::Node;
        if node.kind != "sop/volume_pack" { return None; }
        let Value::Residual(mut id) = get(&node.args, "record")?.clone() else { return None; };
        let mut visited = HashSet::new();
        while visited.insert(id) {
            let state = Value::Residual(id);
            if self.evaluated.states.contains(&state) {
                return (!ak::sources(&state).is_empty()).then_some(id);
            }
            let view = E::residual::residual_view(id).ok()?;
            let mut term = view.term.as_ref().clone();
            let next = loop {
                let arena = term.arena();
                match term.node {
                    Node::RefBinding(binding) => {
                        let name = term.name(arena.ref_binding(binding).name);
                        break E::residual::residual_binding(id, name)?;
                    }
                    Node::Get(get) => term = term.child(arena.get(get).value),
                    Node::Assoc(assoc) => term = term.child(arena.assoc(assoc).value),
                    Node::Expanded(expanded) => term = term.child(arena.expanded(expanded).body),
                    Node::Op(op) if term.name(arena.op(op).op) == "exact" =>
                        term = term.child(arena.fields(arena.op(op).args).first()?.term),
                    _ => return None,
                }
            };
            let Value::Residual(next) = next else { return None };
            id = next;
        }
        None
    }

    fn live_network(self: &Arc<Self>, network: network::Network, graph: &edit::T) -> R<network::Network> {
        let cooked: HashSet<_> = self.plan.nodes.iter().filter_map(|node| self.cooked_volume_state(node)).collect();
        let states = self.evaluated.states.iter().filter(|state| !matches!(state, Value::Residual(id) if cooked.contains(id))).cloned().collect();
        let mut network = network::with_approx(self.checked.approx.clone(), &network::with_reference(self.o.reference, &network::with_profile(self.profile.clone(), &network::with_states(states, &network))));
        let prepared: Vec<Prepared> = self.prepared.lock().unwrap().values().cloned().collect();
        let mut frame_nodes: BTreeMap<i64, network::FrameNode> = BTreeMap::new();
        for p in &prepared {
            if let Some(z) = &p.zone {
                if z.stateful && edit::find(graph, p.cid).is_some() {
                    let (this, z) = (self.zone_cook(z), z.clone());
                    frame_nodes.insert(
                        p.cid,
                        Arc::new(move |_network: &network::Network, state: &State, _live: &Frame, n: &node::T| {
                            let snapshot = E::fork_state(state);
                            Ok(build::adopt_identity(n, &this.make_zone(Some(snapshot), Vec::new(), &z, build::input_array(n))))
                        }),
                    );
                }
            }
        }
        for p in &prepared {
            for k in &p.kernels {
                if !E::state_dependent(&Value::Fn(k.fun)) || edit::find(graph, k.cid).is_none() {
                    continue;
                }
                let (this, k) = (self.services.clone(), k.clone());
                frame_nodes.insert(
                    k.cid,
                    Arc::new(move |_network: &network::Network, state: &State, _live: &Frame, n: &node::T| this.kernel_node(Some(E::fork_state(state)), None, &k, &node::inputs(n))),
                );
            }
        }
        for n in &self.plan.nodes {
            if !is_geometry_arrays(&n.kind) || edit::find(graph, self.compiled[n.id as usize]).is_none() || !E::state_dependent(&geometry_arrays_data(&n.args)) {
                continue;
            }
            let (this, mut n) = (self.services.clone(), n.clone());
            this.resolve_provenance(&n.site, &n.iter, &mut n.args)?;
            frame_nodes.insert(
                self.compiled[n.id as usize],
                Arc::new(move |_network: &network::Network, state: &State, _live: &Frame, node: &node::T| {
                    let sources = this.deps(&n)?;
                    let made = this.arrays_node(None, None, false, Some(E::fork_state(state)), None, &n.kind, &n.args, &sources, &node::inputs(node))?;
                    Ok(build::adopt_identity(node, &made))
                }),
            );
        }
        for n in &self.plan.nodes {
            if n.kind != "sop/with_group" || edit::find(graph, self.compiled[n.id as usize]).is_none() || !E::state_dependent(&group_data(&n.args)) {
                continue;
            }
            let (this, n) = (self.services.clone(), n.clone());
            frame_nodes.insert(
                self.compiled[n.id as usize],
                Arc::new(move |_network: &network::Network, state: &State, _live: &Frame, node: &node::T| {
                    let sources = this.deps(&n)?;
                    let made = this.grp_node(None, Some(E::fork_state(state)), None, &n.args, &sources, &node::inputs(node))?;
                    Ok(build::adopt_identity(node, &made))
                }),
            );
        }
        for n in &self.plan.nodes {
            let Some(values) = get(&n.args, "values") else { continue };
            if n.kind != "sop/with_attr" || edit::find(graph, self.compiled[n.id as usize]).is_none() {
                continue;
            }
            let program = Arc::new(executor::compile(
                values,
                &executor::CompileOptions { profile: Some(self.profile.clone()), approx: self.checked.approx.clone(), sink: Some(Sink::SopInput), ..Default::default() },
            )?);
            // Fast writes choose placement in their cook, where downstream consumers are known,
            // stateful ones too: the lane has advanced the state, and the rebuilt node cooks over its
            // fork. Without the device a write materializes before cooking.
            let eligible = (!self.o.gpu.fast || self.o.gpu.backend.is_none())
                && !self.deferred_cpu(&attribute_data(&n.args))
                && ak::sources(values).is_empty()
                && executor::root_is_packed_or_readback(&program);
            if !eligible && !E::state_dependent(&attribute_data(&n.args)) {
                continue;
            }
            let (this, n, values, program) = (self.services.clone(), n.clone(), values.clone(), program);
            frame_nodes.insert(
                self.compiled[n.id as usize],
                Arc::new(move |_network: &network::Network, state: &State, live: &Frame, node: &node::T| {
                    let name = match get(&n.args, "attribute") {
                        Some(Value::Text(name)) => txt(name),
                        _ => unreachable!("an attribute write names its attribute"),
                    };
                    // Only input-independent producers can materialize before SOP cooking.
                    // Attribute-reading cones keep their existing cooked-input CPU path.
                    let selected = if eligible { executor::try_display(Some(state), None, this.o.reference, &this.o.gpu, &program, live)? } else { None };
                    let values = match &selected {
                        Some(executor::Displayed::Cpu(value)) => value.clone(),
                        None => values.clone(),
                        Some(_) => unreachable!("a displayed write is on the CPU"),
                    };
                    if selected.is_none() && !E::state_dependent(&attribute_data(&n.args)) {
                        return Ok(node.clone());
                    }
                    let (owner, kind) = attribute_options(&n.args)?;
                    let sources = this.deps(&n)?;
                    let o = AttrOpts { state: Some(E::fork_state(state)), selection: get(&n.args, "selection").cloned(), default: get(&n.args, "default").cloned(), owner: Some(owner), kind: Some(kind), ..AttrOpts::default() };
                    let made = this.attr_node(None, o, &name, &values, &sources, &node::inputs(node))?;
                    Ok(build::adopt_identity(node, &guarded(guards_of(FUSED_GUARDS, &n.args), made)))
                }),
            );
        }
        for n in &self.plan.nodes {
            if !is_resource(n) || edit::find(graph, self.compiled[n.id as usize]).is_none() {
                continue;
            }
            let (this, n) = (self.services.clone(), n.clone());
            frame_nodes.insert(
                self.compiled[n.id as usize],
                Arc::new(move |network: &network::Network, state: &State, live: &Frame, node: &node::T| {
                    let Some(images) = image_provider() else {
                        return Err(fail("E_IMAGE", "Image resources need an initial-domain resolver."));
                    };
                    let context = ImageContext { compiled: this.compiled_context(), network: network.clone() };
                    let image = images.resolve(Some(&this.o.gpu), &context, &this.evaluated.plan, state, live, &Value::Deferred(ty::image(), n.id))?;
                    if node::parameters(node) == sop::image::data_id(&image).to_string().as_bytes() {
                        Ok(node.clone())
                    } else {
                        Ok(build::adopt_identity(node, &resource_image(&n.kind, Ok(image))))
                    }
                }),
            );
        }
        network = network::with_frame_nodes(frame_nodes, &network);
        let mut drives: BTreeMap<port::Port, Value> = BTreeMap::new();
        for p in self.pending.lock().unwrap().iter().rev() {
            if edit::find(graph, p.node).is_some() {
                drives.insert(port::Port { node: p.node, path: p.field.clone() }, p.value.clone());
            }
        }
        if drives.is_empty() {
            Ok(network)
        } else {
            network::with_drives(drives, &network)
        }
    }

    fn build_graph(self: &Arc<Self>, index: usize, instance: &Instance) -> R<Graph> {
        let mut seen: BTreeSet<i64> = BTreeSet::new();
        fn reach(this: &Lowerer, id: i64, seen: &mut BTreeSet<i64>) -> R<()> {
            if seen.insert(id) {
                for d in this.deps(&this.plan.nodes[id as usize])? {
                    reach(this, d, seen)?;
                }
            }
            Ok(())
        }
        for node in &self.plan.nodes {
            if node.inst == index as i64 && ty::is_cooked(&node.ty) && !self.templ[node.id as usize] {
                reach(self, node.id, &mut seen)?;
            }
        }
        if let Value::Deferred(t, j) = &instance.result {
            if ty::is_cooked(t) {
                reach(self, *j, &mut seen)?;
            }
        }
        let mut graph = edit::empty();
        for id in &seen {
            let p = self.prepare(&self.plan.nodes[*id as usize])?;
            let mut resources: Vec<(usize, node::T)> = Vec::new();
            for k in &p.kernels {
                let inputs: R<Vec<node::T>> = k
                    .sources
                    .iter()
                    .map(|source| edit::find(&graph, self.compiled[*source as usize]).ok_or_else(|| fail("E_LOWER", "Function capture was not built before its consumer")))
                    .collect();
                resources.push((k.index, self.kernel_node(None, None, k, &inputs?)?));
            }
            for (_, n) in &resources {
                graph = edit_r(edit::add_node(None, None, n, &graph))?;
            }
            let options: Vec<Option<node::T>> = (0..p.arity)
                .map(|i| match resources.iter().find(|(k, _)| *k == i) {
                    Some((_, n)) => Some(n.clone()),
                    None => p.slots.iter().find(|(s, _)| *s == i).and_then(|(_, source)| edit::find(&graph, self.compiled[*source as usize])),
                })
                .collect();
            let driven: Vec<String> = self.pending.lock().unwrap().iter().filter(|d| d.node == p.cid).map(|d| d.field.clone()).collect();
            let n = edit_r(ln::with_driven_initial_changes(edit::factory_operation(&p.factory), &p.changes, &driven, &mut || edit::instantiate_optional(&p.factory, &options)))?;
            let n = edit_r(build::restore_id(p.cid, &n))?;
            let inputs: Vec<Option<i64>> = options.iter().map(|o| o.as_ref().map(node::id)).collect();
            graph = edit_r(edit::add_node(Some(&inputs), Some(&p.factory), &n, &graph))?;
            if !p.changes.is_empty() {
                graph = edit_r(edit::apply_parameters(&graph, p.cid, &p.changes))?.0;
            }
        }
        let (mut graph, root) = match &instance.result {
            Value::Deferred(t, id) if ty::is_cooked(t) => (graph, Some(self.compiled[*id as usize])),
            Value::NoGeo => (graph, None),
            Value::Residual(r) if ty::is_cooked(E::residual::residual_view(*r)?.term.ty()) => {
                let ids = cooked_sources(&instance.result);
                let captures: R<Vec<(i64, Ty, node::T)>> = ids
                    .iter()
                    .map(|id| {
                        edit::find(&graph, self.compiled[*id as usize])
                            .map(|n| (*id, self.plan.nodes[*id as usize].ty.clone(), n))
                            .ok_or_else(|| fail("E_DATA_SOURCE", "A cooked selection capture was not built."))
                    })
                    .collect();
                let n = self.structural_node(None, *r, &captures?)?;
                (edit_r(edit::add_node(None, None, &n, &graph))?, Some(node::id(&n)))
            }
            _ => return Err(fail("E_LOWER", &format!("Graph {} does not return geometry", instance.graph))),
        };
        if let Some(id) = root {
            graph = edit_r(edit::set_root(id, &graph))?;
        }
        Ok(Graph { name: instance.graph.clone(), instance: index, default: instance.default, network: self.live_network(network::of_geometry(&graph), &graph)?, root })
    }

    /// Previewing an unused template must not allocate provenance or zones after this immutable
    /// lowering has been handed to the document.
    fn preview(self: &Arc<Self>, target: i64, probes: &[i64], net: &network::Network) -> R<Option<(network::Network, i64)>> {
        if target < 0 || target as usize >= self.compiled.len() || self.compiled[target as usize] == 0 || probes.len() != self.plan.nodes[target as usize].iter.len() {
            return Ok(None);
        }
        if !self.templ[target as usize] {
            return Ok(edit::find(&net.geometry, self.compiled[target as usize]).map(|_| (net.clone(), self.compiled[target as usize])));
        }
        let mut outer: Option<ENode> = None;
        for node in &self.plan.nodes {
            if is_zone(&node.kind)
                && !self.templ[node.id as usize]
                && target >= CookServices::int_arg(node, "lo")?
                && target < CookServices::int_arg(node, "hi")?
                && edit::find(&net.geometry, self.compiled[node.id as usize]).is_some()
            {
                outer = Some(node.clone());
                break;
            }
        }
        let Some(node) = outer else { return Ok(None) };
        let original = self.prepare(&node)?.zone.expect("a zone node has a zone");
        let cook = self.zone_cook(&original);
        let z = cook.focus(&original, target, probes)?;
        let mut sources = vec![self.int_geo(&node)?];
        sources.extend(z.captures.iter().cloned());
        let inputs: R<Vec<node::T>> = sources
            .iter()
            .map(|id| edit::find(&net.geometry, self.compiled[*id as usize]).ok_or_else(|| fail("E_LOWER", "Preview capture is not in the owning network")))
            .collect();
        let viewed = cook.make_zone(None, Vec::new(), &z, inputs?);
        let root = node::id(&viewed);
        let geometry = edit_r(edit::add_node(None, None, &viewed, &net.geometry))?;
        let net = network::with_geometry(&geometry, net)?;
        let mut frames = net.frame_nodes.clone();
        if z.stateful {
            let (this, z) = (cook, z.clone());
            frames.insert(
                root,
                Arc::new(move |_network: &network::Network, state: &State, _live: &Frame, n: &node::T| Ok(build::adopt_identity(n, &this.make_zone(Some(E::fork_state(state)), Vec::new(), &z, build::input_array(n))))),
            );
        }
        Ok(Some((network::with_frame_nodes(frames, &net), root)))
    }

    /// A card's factory node (the node menu's and inspector's), over the nodes its call's slots name
    /// in the graph that holds the card, with the call's parameters and functions.
    fn card_node(self: &Arc<Self>, graphs: &[Graph], cid: i64) -> Result<node::T, String> {
        let Some(n) = self.evaluated.plan.nodes.iter().find(|n| n.kind == E::card_kind() && self.compiled[n.id as usize] == cid) else {
            return Err("No card has this compiled id".to_owned());
        };
        let graph = graphs.iter().find(|g| edit::find(&g.network.geometry, cid).is_some());
        let (Some(Value::Text(kind)), Some(Value::Record(parameters)), Some(Value::Record(slots)), Some(graph)) = (get(&n.args, "kind"), get(&n.args, "parameters"), get(&n.args, "slots"), graph) else {
            return Err("The card has no kind, parameters, slots or graph".to_owned());
        };
        let kind = txt(kind);
        let run = || -> R<node::T> {
            let slot_value = |v: &Value| -> Value {
                match v {
                    Value::Int(id) => Value::Deferred(self.plan.nodes[*id as usize].ty.clone(), *id),
                    _ => Value::NoGeo,
                }
            };
            let rest: Vec<String> = self.lisp_definition(&kind).map(|d| d.slots.iter().filter(|s| s.rest).map(|s| s.name.clone()).collect()).unwrap_or_default();
            let mut args: Vec<(Symbol, Value)> = slots
                .iter()
                .filter_map(|(name, ids)| match ids {
                    Value::List(ids) if ids.is_empty() => None,
                    Value::List(ids) if ids.len() == 1 && !rest.iter().any(|n| *name == *n) => Some((name.clone(), slot_value(&ids[0]))),
                    Value::List(ids) => Some((name.clone(), Value::List(Arc::new(ids.iter().map(slot_value).collect())))),
                    _ => None,
                })
                .collect();
            args.extend(n.args.iter().filter(|(name, _)| !["value", "kind", "parameters", "slots"].contains(&name.as_str())).cloned());
            let tag_base = {
                let mut card = n.site.clone();
                card.push(format!("node:{kind}").into());
                let mut found = None;
                for ((site, iter), base) in self.concat_tags.lock().unwrap().iter() {
                    if *iter == n.iter && site.len() > card.len() && site[..card.len()] == card[..] {
                        found = Some(*base);
                    }
                }
                found
            };
            // its own site: the call's kernels must not take the ids of the body's
            let mut site = n.site.clone();
            site.push("~factory".to_owned().into());
            let p = self.lower_default(tag_base, &ENode { kind: kind.clone(), args: args.clone(), site, ..n.clone() }, &args, cid)?;
            let changes = match self.lisp_definition(&kind) {
                Some(d) => card_values(&d.fields, &schema_defaults(&ln::schema("parameters", &d.fields, &ep::for_node(&self.checked, &d))), parameters),
                None => Vec::new(),
            };
            let compile = |id: i64| edit_r(edit::compile_node(&graph.network.geometry, self.compiled[id as usize]));
            let mut options: Vec<Option<node::T>> = Vec::new();
            for i in 0..p.arity {
                options.push(match p.kernels.iter().find(|k| k.index == i) {
                    Some(k) => {
                        let ins: R<Vec<node::T>> = k.sources.iter().map(|s| compile(*s)).collect();
                        Some(self.kernel_node(None, None, k, &ins?)?)
                    }
                    None => match p.slots.iter().find(|(s, _)| *s == i) {
                        Some((_, id)) => Some(compile(*id)?),
                        None => None,
                    },
                });
            }
            let made = edit_r(ln::with_initial_changes(edit::factory_operation(&p.factory), &changes, &mut || edit::instantiate_optional(&p.factory, &options)))?;
            edit_r(build::restore_id(cid, &made))
        };
        run().map_err(|d| rays_diagnostic::to_string(&d))
    }
}

fn make_lowerer(factories: Vec<Factory>, o: Options, checked_in: Workspace) -> R<Arc<Lowerer>> {
    install_hooks();
    // Initial authored evaluation also reaches helper bodies; capturing only the later custom
    // node's workspace leaves these context reads embedded in residual terms.
    let checked_in = Workspace { defs: checked_in.defs.iter().map(ck::capture_context).collect::<Vec<_>>().into(), ..checked_in };
    let image_origins: Arc<Mutex<HashMap<(i64, W::Path, Vec<i64>), Option<W::Path>>>> = Arc::new(Mutex::new(HashMap::new()));
    let observe: Arc<dyn Fn(Option<W::Path>, ResidualId) + Send + Sync> = {
        let origins = image_origins.clone();
        Arc::new(move |producer: Option<W::Path>, residual: ResidualId| {
            let Ok(view) = E::residual::residual_view(residual) else { return };
            let key = (view.instance, view.site.as_ref().clone(), view.iter.to_vec());
            let mut origins = origins.lock().unwrap();
            let origin = match origins.get(&key) {
                None => producer,
                Some(Some(previous)) if producer.as_ref() == Some(previous) => producer,
                _ => None,
            };
            origins.insert(key, origin);
        })
    };
    let (checked, evaluated) = flow_ir::flow_ir::qualify_workspace(
        &flow_ir::flow_ir::QualifyOptions { record: o.record, inputs: o.inputs.clone(), observe: Some(observe), replay: true, verify: false, defer: o.defer, gpu: Some(o.gpu.clone()) },
        &checked_in,
    )?;
    let checked = Arc::new(checked);
    let evaluated = Arc::new(evaluated);
    let profile = profile::create(o.clock.clone());
    // Kernel bodies are cache inputs as well as their captures. The digest is lazy so ordinary
    // catalog edits retain their existing pipeline counts. ponytail: the whole source invalidates
    // kernels; narrow to body/defn cones if unrelated structural edits measurably recook them.
    let kernel_source: Lazy = {
        let checked = checked.clone();
        lazy(Box::new(move || cached_digest(&checked, &[], &|| ck::kernel_source(&checked))))
    };
    let plan = if o.reference {
        evaluated.plan.clone()
    } else {
        let plan = fold_writes(o.gpu.fast && o.gpu.backend.is_some(), o.defer, &evaluated.plan)?;
        if o.gpu.fast && o.gpu.backend.is_some() { fold_mesh_writes(&plan) } else { plan }
    };
    let nodes = plan.nodes.iter().map(|n| failed_card_as_call(n, &plan, &checked)).collect();
    let plan = Plan { id: E::fresh_plan_id(), nodes, ..plan };
    let shared = Arc::new(CallEnvShared { id: { static NEXT: AtomicU64 = AtomicU64::new(1); NEXT.fetch_add(1, Ordering::Relaxed) }, checked: checked.clone(), factories: factories.clone(), o: o.clone(), def_context_use: OnceLock::new(), packed_owners: OnceLock::new() });
    let lisp_factories: Vec<Factory> = (0..checked.nodes.len()).map(|index| lisp_factory(&shared, &kernel_source, None, &[], None, index)).collect();
    let templ = template_flags(&plan.nodes);
    let sites = o.sites.clone();
    let site_table: HashMap<W::Path, i64> = sites.iter().enumerate().map(|(i, p)| (p.clone(), i as i64)).collect();
    let roots = E::roots(plan.nodes.iter().flat_map(|node| node.args.iter().map(|(_, value)| value))
        .chain(plan.instances.iter().flat_map(|instance| instance.inputs.iter().map(|(_, value)| value).chain(std::iter::once(&instance.result))))
        .chain(&evaluated.states));
    let mut services = CookServices {
        _roots: roots,
        o: o.clone(),
        factories: Arc::new(factories),
        checked,
        evaluated,
        profile,
        compiled: vec![0; plan.nodes.len()],
        plan,
        templ,
        kernel_source,
        card_sources: OnceLock::new(),
        ids: Mutex::new(Ids { ids: o.compiled_ids.clone(), site_table, site_list: sites }),
        zinfos: Mutex::new(HashMap::new()),
        params_cache: Mutex::new(HashMap::new()),
        pending: Mutex::new(Vec::new()),
        provenance: Mutex::new(BTreeMap::new()),
        tags: AtomicI64::new(o.tag_base),
        zones: Mutex::new(Vec::new()),
        concat_tags: Mutex::new(HashMap::new()),
        lisp_factories,
        call_env: shared,
        image_origins,
        volatile_nodes: Mutex::new(BTreeMap::new()),
        volatile: Mutex::new(Vec::new()),
    };
    // every plan node gets its id up front, in plan order, so ids do not depend on which network asks first
    for node in &services.plan.nodes {
        if services.sop_instance(&services.plan.instances[node.inst as usize]) && ty::is_cooked(&node.ty) {
            let id = services.compiled_id(node);
            services.compiled[node.id as usize] = id;
        }
    }
    services.compute_volatile()?;
    let lowerer = Arc::new(Lowerer { services: Arc::new(services), prepared: Mutex::new(HashMap::new()) });
    Ok(lowerer)
}

fn finish(lowerer: &Arc<Lowerer>) -> R<T> {
    let _phase = flow_syntax::phase_timer::measure("lower.finish");
    let l = lowerer;
    let mut graphs: Vec<Graph> = Vec::new();
    for (index, instance) in l.plan.instances.iter().enumerate() {
        if l.sop_instance(instance) {
            graphs.push(l.build_graph(index, instance)?);
        }
    }
    {
        let volatile = l.volatile.lock().unwrap().clone();
        let prepared = l.prepared.lock().unwrap();
        let mut nodes = l.volatile_nodes.lock().unwrap();
        for p in prepared.values() {
            for k in &p.kernels {
                if E::frame_dependent(&Value::Fn(k.fun)) || E::state_dependent(&Value::Fn(k.fun)) || k.sources.iter().any(|id| volatile[*id as usize]) {
                    nodes.insert(k.cid, ());
                }
            }
        }
    }
    // Previewing an unused template must not allocate provenance or zones after this immutable
    // lowering has been handed to the document.
    for node in &l.plan.nodes {
        if l.compiled[node.id as usize] != 0 && node.kind != "zone/element" && ty::is_cooked(&node.ty) {
            l.prepare(node)?;
        }
    }
    let image_sites: Vec<Option<W::Path>> = l
        .plan
        .nodes
        .iter()
        .map(|node| if node.kind == "image/map" { l.image_origins.lock().unwrap().get(&(node.inst, node.site.clone(), node.iter.clone())).cloned().flatten() } else { None })
        .collect();
    let (preview, card, graphs_for_card) = (l.clone(), l.clone(), graphs.clone());
    let ids = l.ids.lock().unwrap();
    let evaluated = l.evaluated.clone();
    let reads = {
        let evaluated = evaluated.clone();
        Arc::new(std::sync::LazyLock::new(Box::new(move || {
            let mut found = deps_mod::STATIC;
            for n in &evaluated.plan.nodes {
                for (_, v) in &n.args {
                    found = dep_union(found, ak::input_reads(v));
                }
            }
            for v in &evaluated.states {
                found = dep_union(found, ak::input_reads(v));
            }
            found
        }) as Box<dyn FnOnce() -> deps_mod::T + Send + Sync>))
    };
    Ok(T {
        gpu: l.o.gpu.clone(),
        defer: l.o.defer,
        graphs,
        factories: l.lisp_factories.clone(),
        card_node: Arc::new(move |cid| card.card_node(&graphs_for_card, cid)),
        compiled_ids: ids.ids.clone(),
        sites: ids.site_list.clone(),
        compiled: l.compiled_context(),
        pending: l.pending.lock().unwrap().iter().rev().cloned().collect(),
        provenance: l.provenance.lock().unwrap().clone(),
        zones: l.zones.lock().unwrap().iter().rev().cloned().collect(),
        volatile: l.volatile_nodes.lock().unwrap().clone(),
        plan: evaluated.plan.clone(),
        image_sites,
        reads,
        states: evaluated.states.clone(),
        evaluated: evaluated.clone(),
        approx: l.checked.approx.clone(),
        approx_reasons: l.checked.approx_reasons.clone(),
        profile: l.profile.clone(),
        preview: Arc::new(move |target, probes, net| preview.preview(target, probes, net).ok().flatten()),
        lowering: Arc::downgrade(l),
    })
}

/// Lower a workspace already qualified by lower_checked.
pub fn lower_checked(factories: Vec<Factory>, o: Options, checked: Workspace) -> R<T> {
    let _phase = flow_syntax::phase_timer::measure("lower");
    let lowerer = make_lowerer(factories, o, checked)?;
    finish(&lowerer)
}

/// Lower an already checked document, without rebuilding a catalog or checking its source again.
/// `provenance_tags` (default true) numbers a Lisp `sop/merge`'s inputs for the editor (`tags`).
pub fn of_checked(factories: Option<Vec<Factory>>, o: Options, checked: &Workspace) -> R<T> {
    static MEMORY: std::sync::Once = std::sync::Once::new();
    MEMORY.call_once(|| mem::root(&mem::plan("flow.eval.arenas"), Arc::new(|visitor| {
        for (address, bytes) in E::memory_allocations() { visitor.allocation(address, bytes); }
    })));
    let checked = { let _phase = flow_syntax::phase_timer::measure("lower.prepare"); ep::checked(checked.clone())? };
    lower_checked(factories.unwrap_or_else(sop::nodes::factories), o, checked)
}

/// `lowered` (of `old`) with the default instances of `names` evaluated again from `checked`, when
/// nothing else in it can change: no other graph references them, none of them made a plan node or
/// an instance with inputs, and evaluated again over the plan none adds to it
/// (`flow_eval::graphs_against`). An editor layout edit; `None` for anything else, which lowers
/// whole. ponytail: the kernel-source digest keeps the source it was made from (only kernels read
/// it), and the plan's nodes are copied twice; share them if a large plan shows in layout edits.
pub fn with_graphs(lowered: &T, old: &Workspace, checked: &Workspace, names: &[&str], record: bool) -> Option<T> {
    let instance = |name: &str| lowered.plan.instances.iter().position(|i| i.default && i.graph == name);
    let made_nodes = names.iter().map(|name| instance(name)).collect::<Option<Vec<_>>>()?;
    if lowered.plan.nodes.iter().any(|n| n.inst >= 0 && made_nodes.contains(&(n.inst as usize))) {
        return None;
    }
    let refs = |g: &WGraph, to: &dyn Fn(&str, bool) -> bool| {
        let arena = g.body.arena();
        arena.rows().iter().any(|row| matches!(row.node, W::Node::GraphRef(id) if to(arena.name(arena.graph_ref(id).graph), !arena.fields(arena.graph_ref(id).inputs).is_empty())))
    };
    let referenced = checked.graphs.iter().filter(|g| !names.contains(&g.name.as_str())).any(|g| refs(g, &|to, _| names.contains(&to)));
    // an instance with inputs one of them made would outlive it
    let made_instances = old.graphs.iter().filter(|g| names.contains(&g.name.as_str())).any(|g| refs(g, &|_, inputs| inputs));
    if referenced || made_instances {
        return None;
    }
    let _phase = flow_syntax::phase_timer::measure("lower.graphs_again");
    // as `make_lowerer` evaluates: helper bodies with their context reads captured
    let workspace = Workspace { defs: checked.defs.iter().map(ck::capture_context).collect::<Vec<_>>().into(), ..checked.clone() };
    let (values, records) = E::graphs_against(&workspace, &lowered.plan, names, record)?;
    let rooted = |path: &[Symbol]| path.first().is_some_and(|root| names.contains(&root.as_str()));
    let mut evaluated = (*lowered.evaluated).clone();
    let mut kept: BTreeMap<_, _> = evaluated.records.drain(..).filter(|(path, _)| !rooted(path)).collect();
    kept.extend(records);
    evaluated.records = kept.into_iter().collect();
    let mut next = lowered.clone();
    for (index, value, inputs) in values {
        for plan in [&mut evaluated.plan, &mut next.plan] {
            plan.instances[index] = Instance { result: value.clone(), inputs: inputs.clone(), ..plan.instances[index].clone() };
        }
        let name = Symbol::from(lowered.plan.instances[index].graph.as_str());
        if let Some((_, result)) = evaluated.results.iter_mut().find(|(n, _)| *n == name) {
            *result = value;
        }
    }
    next.evaluated = Arc::new(evaluated);
    Some(next)
}

/// `factories` is the SOP catalog (default `sop::nodes::factories`). Errors: the checker's first
/// error, the evaluator's, or `E_LOWER`.
pub fn workspace(factories: Option<Vec<Factory>>, extra: Vec<catalog::Descriptor>, o: Options, source: &[Syntax]) -> R<T> {
    let factories = factories.unwrap_or_else(sop::nodes::factories);
    let cat = catalog::of_factories(crate::manifest::VERSION, &extra, None, &factories)?;
    match catalog::check_workspace(ops::all(), false, None, &cat, source) {
        (Some(checked), _) => of_checked(Some(factories), o, &checked),
        (None, diagnostics) => Err(diagnostics.into_iter().find(|d| d.severity == rays_diagnostic::Severity::ErrorSeverity).unwrap_or_else(|| fail("E_LOWER", "Workspace did not check"))),
    }
}

/// The captured geometry node's own instance, including graph overrides.
pub fn source_context(lowered: &T, node: i64) -> R<ImageContext> {
    if node < 0 || node as usize >= lowered.plan.nodes.len() || !is_geometry_ty(&lowered.plan.nodes[node as usize].ty) {
        return Err(data_source("Capture needs a geometry plan node."));
    }
    let Some(id) = lowered.compiled.get(&node) else { return Err(data_source("Capture source was not compiled.")) };
    match lowered.graphs.iter().find(|g| g.instance as i64 == lowered.plan.nodes[node as usize].inst && edit::find(&g.network.geometry, *id).is_some()) {
        None => Err(data_source("Capture source has no owning network.")),
        Some(graph) => Ok(ImageContext { compiled: lowered.compiled.clone(), network: graph.network.clone() }),
    }
}

/// Keep only the source's upstream inputs, drives and frame callbacks; retain the enclosing context
/// separately for any nested image captures.
pub fn source_cone(context: &ImageContext, node: i64) -> R<(network::Network, i64)> {
    let Some(root) = context.compiled.get(&node).copied() else { return Err(data_source("Capture source was not compiled.")) };
    if edit::find(&context.network.geometry, root).is_none() {
        return Err(data_source("Capture source is outside its owning network."));
    }
    let mut seen: BTreeSet<i64> = BTreeSet::new();
    let mut stack = vec![root];
    while let Some(id) = stack.pop() {
        if seen.insert(id) {
            if let Some(inputs) = edit::inputs(&context.network.geometry, id) {
                stack.extend(inputs.into_iter().flatten());
            }
        }
    }
    let removed: Vec<i64> = edit::inspect(&context.network.geometry).into_iter().filter(|n| !seen.contains(&n.id)).map(|n| n.id).collect();
    Ok((network::remove_nodes(&removed, &context.network)?, root))
}

/// (live, cached) node counts.
pub fn counts(lowered: &T) -> (i64, i64) {
    let live = lowered.compiled.values().filter(|id| lowered.volatile.contains_key(id)).count() as i64;
    (live, lowered.compiled.len() as i64 - live)
}

/// The viewport header `t N live ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â¦ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â· M cached ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â¦ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â· frame cook X ms`; `None` when nothing is live.
pub fn status(lowered: &T, seconds: f64) -> Option<String> {
    match counts(lowered) {
        (0, _) => None,
        (live, cached) => Some(format!("t {live} live ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â¦ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â· {cached} cached ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬ÃƒÂ¢Ã¢â‚¬Å¾Ã‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã‚Â¦ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã¢â‚¬Â ÃƒÂ¢Ã¢â€šÂ¬Ã¢â€žÂ¢ÃƒÆ’Ã†â€™Ãƒâ€šÃ‚Â¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡Ãƒâ€šÃ‚Â¬ÃƒÆ’Ã¢â‚¬Â¦Ãƒâ€šÃ‚Â¡ÃƒÆ’Ã†â€™Ãƒâ€ Ã¢â‚¬â„¢ÃƒÆ’Ã‚Â¢ÃƒÂ¢Ã¢â‚¬Å¡Ã‚Â¬Ãƒâ€¦Ã‚Â¡ÃƒÆ’Ã†â€™ÃƒÂ¢Ã¢â€šÂ¬Ã…Â¡ÃƒÆ’Ã¢â‚¬Å¡Ãƒâ€šÃ‚Â· frame cook {} ms", cfmt::f(seconds * 1000.0, 1))),
    }
}

/// The origin of a tag: provenance, else a loop over geometry, whose element `i` has tag `base + i`.
pub fn origin(lowered: &T, tag: i64) -> Option<Origin> {
    if let Some(found) = lowered.provenance.get(&tag) {
        return Some(found.clone());
    }
    lowered.zones.iter().find_map(|z| {
        let index = tag - z.base;
        if index >= 0 && index < szone::MAX_ELEMENTS {
            let mut iter = z.iter.clone();
            iter.push(index);
            Some(Origin { merge: z.cid, input: index, source: z.cid, site: z.body_site.clone(), iter })
        } else {
            None
        }
    })
}

/// Every tag whose origin is this site at this iteration tuple.
pub fn tags(lowered: &T, site: &W::Path, iter: &[i64]) -> Vec<i64> {
    let mut tags: Vec<i64> = lowered.provenance.iter().rev().filter(|(_, o)| o.site == *site && o.iter == iter).map(|(tag, _)| *tag).collect();
    let n = iter.len();
    for z in &lowered.zones {
        if z.site == *site && z.iter == iter {
            let mut head: Vec<i64> = (0..z.count.load(Ordering::SeqCst).max(0)).map(|i| z.base + i).collect();
            head.extend(tags);
            tags = head;
        } else if z.body_site == *site && n >= 1 && z.iter.len() == n - 1 && z.iter[..] == iter[..n - 1] {
            tags.insert(0, z.base + iter[n - 1]);
        }
    }
    tags
}

pub fn zone_count(lowered: &T, site: &W::Path) -> Option<i64> {
    lowered.zones.iter().find_map(|z| if z.site == *site && z.count.load(Ordering::SeqCst) >= 0 { Some(z.count.load(Ordering::SeqCst)) } else { None })
}

pub fn zone_element(lowered: &T, site: &W::Path, k: i64) -> Option<(Symbol, (f64, f64, f64))> {
    lowered.zones.iter().find_map(|z| {
        if z.site != *site {
            return None;
        }
        let key = z.ekey.as_ref()?;
        let positions = z.positions.lock().unwrap().clone();
        if k >= 0 && (k as usize) < positions.len() { Some((key.clone(), positions[k as usize])) } else { None }
    })
}

pub type FieldCall = (i64, i64, Arc<dyn Fn(i64) -> R<Vec<(W::Path, Vec<(Vec<i64>, Value)>)>> + Send + Sync>);

/// Exact selected-call probes for the sampled field domains. Compute one lattice position and
/// reference-evaluate one function call; never allocate or force the complete grid.
pub fn field_calls(state: Option<&State>, live: &Frame, resolve: flow_ir::core_exec::ResolveFn, lowered: &T, zone: &W::Path, outer: &[i64]) -> Vec<FieldCall> {
    let state = state.map(E::fork_state);
    let defaults: Vec<param::FieldView> = lowered.factories.iter().find(|f| edit::factory_key(f) == "iso_surface").map(|f| edit::factory_fields(f).to_vec()).unwrap_or_default();
    let vector = |args: &[(Symbol, Value)], name: &str| -> Option<(f64, f64, f64)> {
        match get(args, name) {
            Some(value) => match E::host::force_reference(value, live, state.as_ref(), None, Some(resolve.clone())) {
                Ok(Value::Vec3(x, y, z)) => Some((x, y, z)),
                _ => None,
            },
            None => {
                let component = |suffix: &str| -> Option<f64> {
                    defaults.iter().find_map(|f| match (&f.current, f.name == format!("{name}{suffix}")) {
                        (param::Value::Float(v), true) => Some(*v),
                        _ => None,
                    })
                };
                Some((component("_x")?, component("_y")?, component("_z")?))
            }
        }
    };
    let mut offset: i64 = 0;
    let mut out: Vec<FieldCall> = Vec::new();
    for node in &lowered.plan.nodes {
        let args: Option<Vec<(Symbol, Value)>> = if node.kind == E::card_kind() && get(&node.args, "kind") == Some(&Value::Text(b"sop/iso_surface".as_slice().into())) {
            match get(&node.args, "parameters") {
                Some(Value::Record(parameters)) => Some(node.args.iter().chain(parameters.iter()).cloned().collect()),
                _ => None,
            }
        } else {
            None
        };
        let Some(args) = args else { continue };
        let Some(Value::Fn(f)) = get(&args, "field") else { continue };
        if E::host::function_scope(*f) != Some((zone.clone(), outer.to_vec())) {
            continue;
        }
        let (Some((rx, ry, rz)), Some((lx, ly, lz)), Some((hx, hy, hz))) = (vector(&args, "resolution"), vector(&args, "min"), vector(&args, "max")) else { continue };
        let limit = flow_syntax::value::array_max_length(&Ty::Vec3).unwrap() as i64;
        let valid = |n: f64| n.is_finite() && n >= 1.0 && n.floor() == n && n < i64::MAX as f64;
        if !(valid(rx) && valid(ry) && valid(rz)) {
            continue;
        }
        let (Some(nx), Some(ny), Some(nz)) = ((rx as i64).checked_add(1), (ry as i64).checked_add(1), (rz as i64).checked_add(1)) else { continue };
        let Some(count) = nx.checked_mul(ny).and_then(|n| n.checked_mul(nz)).filter(|n| *n <= limit) else { continue };
        let start = offset;
        let Some(next) = start.checked_add(count) else { continue };
        offset = next;
        let (f, live, state, resolve) = (*f, live.clone(), state.clone(), resolve.clone());
        let roots = E::roots(std::iter::once(&Value::Fn(f)));
        let at: Arc<dyn Fn(i64) -> R<Vec<(W::Path, Vec<(Vec<i64>, Value)>)>> + Send + Sync> = Arc::new(move |k: i64| {
            let _roots = &roots;
            if k < 0 || k >= count {
                return Err(fail("E_LIST_RANGE", "Probe index is outside the field grid."));
            }
            let p = vec![
                rays_math::fma::fma((k % nx) as f64, (hx - lx) / rx, lx),
                rays_math::fma::fma((k / nx % ny) as f64, (hy - ly) / ry, ly),
                rays_math::fma::fma((k / (nx * ny)) as f64, (hz - lz) / rz, lz),
            ];
            let signature = FnSignature { params: vec![Ty::Vec3], result: Ty::Float };
            match E::host::map_function(None, None, &signature, f, &[Value::Floats(3, Arc::new(p))])? {
                Value::Residual(residual) => {
                    let (_, at) = E::host::map_probe(residual, &live, state.as_ref(), Some(resolve.clone()), None, (start + k) as usize)?;
                    at(0)
                }
                _ => unreachable!("a mapped function is a residual"),
            }
        });
        out.push((start, count, at));
    }
    out
}

/// A failed inline call retains its authored kind, slot inputs, canonical parameters and diagnostic; the factory reports that body failure when cooked.
fn failed_card_as_call(n: &ENode, plan: &Plan, checked: &Workspace) -> ENode {
    if n.kind != E::card_kind() || n.error.is_none() {
        return n.clone();
    }
    let (Some(Value::Text(kind)), Some(Value::Record(parameters)), Some(Value::Record(slots))) = (get(&n.args, "kind"), get(&n.args, "parameters"), get(&n.args, "slots")) else {
        return n.clone();
    };
    let kind = txt(kind);
    let rest: Vec<String> = checked.nodes.iter().find(|d| d.kind.qualified == kind).map(|d| d.slots.iter().filter(|s| s.rest).map(|s| s.name.clone()).collect()).unwrap_or_default();
    let slot_value = |v: &Value| -> Value {
        match v {
            Value::Int(id) => Value::Deferred(plan.nodes[*id as usize].ty.clone(), *id),
            _ => Value::NoGeo,
        }
    };
    let mut args: Vec<(Symbol, Value)> = slots
        .iter()
        .filter_map(|(name, ids)| match ids {
            Value::List(ids) if ids.is_empty() => None,
            Value::List(ids) if ids.len() == 1 && !rest.iter().any(|n| *name == *n) => Some((name.clone(), slot_value(&ids[0]))),
            Value::List(ids) => Some((name.clone(), Value::List(Arc::new(ids.iter().map(slot_value).collect())))),
            _ => None,
        })
        .collect();
    args.extend(parameters.iter().cloned());
    args.extend(n.args.iter().filter(|(name, _)| !["value", "kind", "parameters", "slots"].contains(&name.as_str())).cloned());
    ENode { kind, args, ..n.clone() }
}

#[cfg(test)]
mod lend_session_tests {
    use super::*;

    #[test]
    fn numeric_field_keys_preserve_order_bits_widths_and_residuals_in_all_domains() {
        let record = |length| {
            let ints = Arc::new((0..length).map(|i| i as i64 - 4096).collect::<Vec<_>>());
            let floats = Arc::new((0..length + 3).map(|i| match i % 4 {
                0 => -0.0, 1 => f64::from_bits(0x7ff8000000000042), 2 => f64::INFINITY, _ => i as f64,
            }).collect::<Vec<_>>());
            Value::Record(vec![
                ("z".into(), Value::IntArray(ints.clone())),
                ("residual".into(), Value::Residual(ResidualId(123, 456))),
                ("a".into(), Value::Floats(3, floats.clone())),
                ("same_int".into(), Value::IntArray(ints)),
                ("same_digest_other_width".into(), Value::Floats(1, floats)),
            ].into())
        };
        for length in [8193, 1_048_578] {
            let expected = txt(&flow_syntax::value::key_of(&|id| id.0, &record(length)));
            for domains in [1, 4] {
                parallel::with_domains(domains, || {
                    assert_eq!(key_text(&record(length)), expected);
                    parallel::for_(1, 0, 1, &|_| {
                        assert_eq!(key_text(&record(length)), expected);
                        Ok(())
                    }).unwrap();
                });
            }
        }
        let fields = (0..33).map(|i| (format!("field{i}").into(), Value::IntArray(Arc::new(vec![i; 4097])))).collect::<Vec<_>>();
        let over_capacity = Value::Record(fields.into());
        assert_eq!(key_text(&over_capacity), txt(&flow_syntax::value::key_of(&|id| id.0, &over_capacity)));
    }

    #[test]
    fn reentrant_lend_does_not_deadlock() {
        let slot: Mutex<Option<sop::session::T>> = Mutex::new(None);
        let depth = lend_session(&slot, |_| lend_session(&slot, |_| lend_session(&slot, |_| 3)));
        assert_eq!(depth, 3);
        assert!(slot.lock().unwrap().is_some());
    }

    #[test]
    fn escaped_zone_nodes_own_only_their_cook_context() {
        let source = "(workspace w (graph g :context sop
            (sop/merge (for [p (sop/point_list (sop/line :points 3))]
                (sop/mesh :points (array/vec3 1 p)
                    :vertex_points (array/int 0) :primitive_offsets (array/int 1) :kinds (array/int 0))))))";
        let lowered = workspace(None, Vec::new(), Options::default(), &syntax::parse(source).unwrap()).unwrap();
        let lowering = lowered.lowering.clone();
        let services = Arc::downgrade(&lowering.upgrade().unwrap().services);
        let checked = lowering.upgrade().unwrap().checked.clone();
        let graph = &lowered.graphs[0];
        let root = edit::compile_node(&graph.network.geometry, graph.root.unwrap()).unwrap();
        let zone = node::inspect(&root).into_iter().find_map(|info| {
            let n = node::find(&root, info.id).unwrap();
            build::has_expand(&n).then_some(n)
        }).expect("a geometry zone");
        drop(lowered);
        assert!(lowering.upgrade().is_none(), "the factory cache is not owned by returned nodes");
        assert!(services.upgrade().is_some());
        let context = sctx::create(sctx::Options::default()).unwrap();
        let mut session = sop::session::create(32, 1_000_000).unwrap();
        let cooked = sop::session::cook(&mut session, None, &context, &root).unwrap();
        assert_eq!(rdk_core::geometry::point_count(&payload::geometry(&cooked.payload).unwrap()), 3);
        let inputs = node::inputs(&zone);
        let rebuilt = build::rebuild_with_inputs(&zone, &inputs);
        drop((root, zone));
        let expand = build::expand(&rebuilt).unwrap();
        drop(rebuilt);
        let payloads: Vec<_> = inputs.iter().map(|n| sop::session::cook(&mut session, None, &context, n).unwrap().payload).collect();
        let children = expand(&context, &inputs, &payloads).unwrap();
        assert_eq!(children.len(), 3);
        let source = payload::geometry(&payloads[0]).unwrap();
        drop((expand, inputs));
        sop::session::close(&mut session);
        drop(session);
        // Expanded mesh children retain their residual homes, not the whole zone's factory state.
        assert!(services.upgrade().is_none());
        for _ in 0..65 { drop(E::static_eval(&checked).unwrap()); }
        let mut session = sop::session::create(32, 1_000_000).unwrap();
        for (index, child) in children.iter().enumerate() {
            let output = sop::session::cook(&mut session, None, &context, child).unwrap();
            let geometry = payload::geometry(&output.payload).unwrap();
            assert_eq!(rdk_core::geometry::point_count(&geometry), 1);
            assert_eq!(rdk_core::packed::float3::get(rdk_core::geometry::positions(&geometry), 0).unwrap(),
                rdk_core::packed::float3::get(rdk_core::geometry::positions(&source), index as i64).unwrap());
        }
        drop(children);
        sop::session::close(&mut session);
        drop(session);
        assert!(services.upgrade().is_none(), "no node/cache back-cycle keeps the cook context alive");
    }
}
