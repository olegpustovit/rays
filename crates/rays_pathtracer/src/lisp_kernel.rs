//! Each path-tracer scene shape compiles Lisp kernels once. Static facts fold; dispatch uniforms and retained device buffers supply dynamic values. Placeholders have distinct scalar/Arc identities and CPU reference bindings own a separate declaration copy. The disk cache serializes fields under executable/text/scene content identity.
use flow_syntax::symbol::Symbol;
use flow_check::catalog::Catalog;
use flow_check::op::{self, Op, Shape, Signature};
use flow_check::workspace as w;
use flow_eval as e;
use flow_gpu::{pipelines, run};
use flow_ir::packed::{self, host as phost};
use flow_shader::emit::{self, Curves};
use flow_syntax::ty::{FnSignature, Ty};
use flow_syntax::value::{FnId, Value, source_value};
use flow_syntax::{context, syntax};
use ogpu_core::backend::{self as b, Accel, Buffer, Commands, Device};
use ogpu_core::types::{BufferUsage, Memory};
use rays_diagnostic::Diagnostic;
use std::cell::RefCell;
use std::rc::Rc;
use std::sync::atomic::{AtomicI64, Ordering};
use std::sync::Arc;

pub const SOURCE: &str = concat!(
    include_str!(concat!(env!("CARGO_MANIFEST_DIR"), "/../../crates/rays_pathtracer/pathtrace_helpers.rays")),
    include_str!(concat!(env!("OUT_DIR"), "/pathtrace.rays")),
    include_str!(concat!(env!("CARGO_MANIFEST_DIR"), "/../../crates/rays_pathtracer/resolve_preview.rays")),
);

const VOLUME_TRACE_SOURCE: &str = concat!(
    include_str!("../pathtrace_helpers.rays"),
    include_str!(concat!(env!("OUT_DIR"), "/pathtrace_volume.rays")),
    include_str!("../resolve_preview.rays"),
);

/// Library for participating-medium kernel specializations.
pub const VOLUME_SOURCE: &str = concat!(
    include_str!("../../flow_sop/nodes/volume.rays"),
    include_str!("../volume_transport.rays"),
);

pub use crate::lisp_kernel_cache::CACHE_DIR;

pub fn uniforms() -> Vec<(&'static str, Ty)> {
    vec![
        ("eye", Ty::Vec3),
        ("fwd", Ty::Vec3),
        ("rgt", Ty::Vec3),
        ("up", Ty::Vec3),
        ("tanhalf", Ty::Float),
        ("aspect", Ty::Float),
        ("lens", Ty::Float),
        ("focus", Ty::Float),
        ("frame", Ty::Int),
        ("lo", Ty::Int),
        ("hi", Ty::Int),
        ("peye", Ty::Vec3),
        ("pfwd", Ty::Vec3),
        ("prgt", Ty::Vec3),
        ("pup", Ty::Vec3),
        ("ptan", Ty::Float),
        ("paspect", Ty::Float),
        ("pvalid", Ty::Int),
        ("pacc", Ty::Int),
        ("sky", Ty::Vec3),
        ("ground", Ty::Vec3),
        ("bg", Ty::Vec3),
        ("sundir", Ty::Vec3),
        ("suncos", Ty::Float),
        ("sunrad", Ty::Vec3),
        ("sunpdf", Ty::Float),
        ("exposure", Ty::Float),
        ("grade", Ty::Int),
        ("contrast", Ty::Float),
        ("saturation", Ty::Float),
        ("vignette", Ty::Float),
        ("tint", Ty::Vec3),
        ("count", Ty::Float),
        ("spherebase", Ty::Int),
        ("strandbase", Ty::Int),
        ("width", Ty::Int),
        ("height", Ty::Int),
    ]
}

fn array_of(ty: Ty) -> Ty {
    Ty::Array(Box::new(ty))
}

pub fn tables() -> Vec<(&'static str, Ty)> {
    vec![
        ("lights", array_of(Ty::Vec4)),
        ("pan", array_of(Ty::Vec4)),
        ("wmap", array_of(Ty::Vec3)),
        ("cdf", array_of(Ty::Float)),
        ("mats", array_of(Ty::Vec4)),
        ("ids", array_of(Ty::Int)),
        ("inst", array_of(Ty::Vec3)),
        ("nrm", array_of(Ty::Vec3)),
        ("cols", array_of(Ty::Vec3)),
        ("uvs", array_of(Ty::Vec2)),
        ("texels", array_of(Ty::Float)),
        ("accum", array_of(Ty::Vec4)),
        ("geo", array_of(Ty::Vec4)),
        ("pgeo", array_of(Ty::Vec4)),
        ("pcol", array_of(Ty::Vec4)),
        ("order", array_of(Ty::Int)),
    ]
}

fn placeholder_op(name: &str, ty: Ty) -> Op {
    let mut o = op::find(&[], "noise3", &context::value()).expect("noise3").clone();
    let full = format!("pt/{name}");
    o.name = full.clone();
    o.packed_extension = None;
    o.signature = Signature { pos: vec![], opt: vec![], rest: None, kw: vec![] };
    let out = ty.clone();
    o.out = Arc::new(move |_| Ok(out.clone()));
    o.shape = Shape::Struct { splice: false };
    o.check = Arc::new(|_| Ok(()));
    o.body = Arc::new(move |_, _, _| Ok(source_value(full.clone(), ty.clone(), vec![].into())));
    o
}

pub fn table_types(f: &Facts) -> impl Iterator<Item = (&'static str, Ty)> {
    tables().into_iter().chain(f.aovs.then_some([
        ("aovsurface", array_of(Ty::Vec4)), ("aovnormal", array_of(Ty::Vec4)),
    ]).into_iter().flatten()).chain(f.noise.then(|| ("moments", array_of(Ty::Vec4))))
        .chain(f.adaptive.then_some([
            ("stopped", array_of(Ty::Float)),
            ("piloteven", array_of(Ty::Vec4)),
            ("pilotodd", array_of(Ty::Vec4)),
        ]).into_iter().flatten()).chain(f.volume.then(|| [
        ("voldensity", array_of(Ty::Float)),
        ("volmajorants", array_of(Ty::Float)),
    ]).into_iter().flatten()).chain((f.volume && f.volume_emission).then(|| ("voltemperature", array_of(Ty::Float))))
    .chain((f.volume && f.volume_flow).then(|| ("volflow", array_of(Ty::Float))))
    .chain((f.volume && f.volume_dye).then(|| [("voldye", array_of(Ty::Float)), ("voldyemajorants", array_of(Ty::Float))]).into_iter().flatten())
}

fn inputs(f: &Facts) -> impl Iterator<Item = (&'static str, Ty)> {
    uniforms().into_iter().chain(table_types(f))
        .chain(f.sample_limits.then_some([("samplelimit", Ty::Float), ("indirectlimit", Ty::Float)]).into_iter().flatten())
        .chain(f.regularization.then_some(("secondaryroughness", Ty::Float)))
        .chain(f.film_tile.then_some([("filmw", Ty::Int), ("filmh", Ty::Int), ("filmx", Ty::Int), ("filmy", Ty::Int)]).into_iter().flatten())
        .chain(f.noise.then_some(("probestep", Ty::Int)))
        .chain(f.adaptive.then_some([("noisemin", Ty::Int), ("noisetarget", Ty::Float)]).into_iter().flatten())
        .chain(f.volume.then(|| [
        ("volres", Ty::Vec3),
        ("volorigin", Ty::Vec3),
        ("volsize", Ty::Vec3),
        ("volabsorption", Ty::Vec3),
        ("volscattering", Ty::Vec3),
        ("volg", Ty::Float),
    ]).into_iter().flatten()).chain((f.volume && f.volume_emission).then_some([("volemission", Ty::Vec3), ("volthreshold", Ty::Float), ("volemitdirect", Ty::Int)]).into_iter().flatten())
    .chain((f.volume && f.volume_remap).then_some([("volfloor", Ty::Float), ("volgamma", Ty::Float)]).into_iter().flatten())
    .chain((f.volume && f.volume_emission && f.volume_blackbody).then_some(("volkelvin", Ty::Float)))
    .chain((f.volume && f.volume_flow).then_some([("volflowsize", Ty::Vec3), ("volflowfreq", Ty::Float), ("volflowphase", Ty::Float), ("volflowstrength", Ty::Float)]).into_iter().flatten())
    .chain((f.volume && f.volume_dual).then_some([("volgback", Ty::Float), ("volmix", Ty::Float)]).into_iter().flatten())
}

/// The placeholder ops of a specialization's uniforms and tables (tests bind volume tables through them).
pub fn scene_ops(f: &Facts) -> Vec<Op> {
    inputs(f).map(|(name, ty)| placeholder_op(name, ty)).collect()
}

pub fn ops() -> Vec<Op> {
    uniforms().into_iter().chain(tables()).map(|(name, ty)| placeholder_op(name, ty)).collect()
}

static SERIAL: AtomicI64 = AtomicI64::new(0);

/// Fresh blocks: a placeholder is found again in a template's uniforms by `same_placeholder`.
pub fn placeholder(ty: &Ty) -> Value {
    let k = SERIAL.fetch_add(1, Ordering::Relaxed) + 1;
    let s = 1_000_000.0 * k as f64 + 0.5;
    match ty {
        Ty::Vec3 => Value::Vec3(s, s + 0.25, s + 0.75),
        Ty::Float => Value::Float(s),
        Ty::Int => Value::Int(1_000_000 * k + 7),
        Ty::Array(inner) if **inner == Ty::Vec4 => Value::Floats(4, Arc::new(vec![0.; 4])),
        Ty::Array(inner) if **inner == Ty::Vec3 => Value::Floats(3, Arc::new(vec![0.; 3])),
        Ty::Array(inner) if **inner == Ty::Vec2 => Value::Floats(2, Arc::new(vec![0.; 2])),
        Ty::Array(inner) if **inner == Ty::Int => Value::IntArray(Arc::new(vec![0])),
        _ => Value::Floats(1, Arc::new(vec![0.])),
    }
}

fn same_placeholder(a: &Value, b: &Value) -> bool {
    match (a, b) {
        (Value::Floats(1, x), Value::Floats(1, y)) | (Value::Floats(2, x), Value::Floats(2, y)) | (Value::Floats(3, x), Value::Floats(3, y)) | (Value::Floats(4, x), Value::Floats(4, y)) => Arc::ptr_eq(x, y),
        (Value::IntArray(x), Value::IntArray(y)) => Arc::ptr_eq(x, y),
        _ => a == b,
    }
}

pub fn width(ty: &Ty) -> i64 {
    match ty {
        Ty::Array(inner) if **inner == Ty::Vec4 => 4,
        Ty::Array(inner) if **inner == Ty::Vec3 => 3,
        Ty::Array(inner) if **inner == Ty::Vec2 => 2,
        _ => 1,
    }
}

/// The scene facts a kernel set is specialized on; equal facts share one compiled set.
#[derive(Clone, Debug, PartialEq)]
pub struct Facts {
    pub film_tile: bool,
    pub noise: bool,
    pub adaptive: bool,
    pub importance: bool,
    pub sample_limits: bool,
    pub regularization: bool,
    pub robust_rays: bool,
    pub offline: bool,
    pub aovs: bool,
    pub spp: i64,
    pub bounces: i64,
    pub round_samples: i64,
    pub panels: i64,
    pub lights: i64,
    pub world: bool,
    pub background: i64,
    pub map_w: i64,
    pub map_h: i64,
    pub sun: bool,
    pub bsdf_only: bool,
    pub instanced: bool,
    pub colored: bool,
    pub textured: bool,
    /// a device mesh: one material, whatever its triangles
    pub lone: bool,
    pub classes: (bool, bool, bool),
    pub motion: bool,
    pub curves: Option<Curves>,
    pub spheres: bool,
    pub skip_triangles: bool,
    pub volume: bool,
    pub volume_spectral: bool,
    pub volume_flow: bool,
    pub volume_emission: bool,
    /// the medium's look (`rays::volume::Look`): density remap, blackbody emission, dual-lobe phase
    pub volume_remap: bool,
    pub volume_cubic: bool,
    pub volume_hardware: bool,
    pub volume_blackbody: bool,
    pub volume_dual: bool,
    /// per-voxel RGB dye absorption (`volume::Volume::dye_absorption`)
    pub volume_dye: bool,
}

/// The kernels, in two sets checked apart: an accumulation frame's, and a preview's (when the camera moves).
pub const PREVIEWS: [&str; 3] = ["preview", "preview-geometry", "preview-resolve"];


const WAVE_PASSES: [&str; 14] = ["wf-gen-pass", "wf-extend-pass", "wf-volume-pass", "wf-shade-pass", "wf-accumulate-pass", "wf-finish-pass", "wf-propose-pass", "wf-connect-pass", "wf-classify-pass", "wf-shade-simple-pass", "wf-shade-special-pass", "wf-propose-simple-pass", "wf-propose-special-pass", "wf-shade-packed-flight-pass"];
const SHADOW_PLANES: [&str; 8] = ["wfs0", "wfs1", "wfs2", "wfs3", "wfs4", "wfs5", "wfs6", "wfs7"];

pub(crate) fn shadow_mask(f: &Facts) -> u8 {
    let nee = !f.bsdf_only;
    [nee && f.lights > 0, nee && f.world, nee && f.world && f.sun, f.panels > 0]
        .into_iter().enumerate()
        .fold(0, |mask, (i, active)| if active { mask | (3 << (2 * i)) } else { mask })
}

pub(crate) fn class_queues(f: &Facts) -> bool {
    !f.volume && f.classes != (false, false, false)
}

fn shadow_plane_indices(f: &Facts) -> impl Iterator<Item = usize> {
    let mask = shadow_mask(f);
    (0..8).filter(move |&i| (mask & (1 << i)) != 0)
}

fn wave_inputs() -> impl Iterator<Item = (&'static str, Ty)> {
    ["wfpath", "wfh0", "wfh1", "wfv0", "wfv1", "wfv2", "wfv3", "wfv4", "wffilm", "wfflight"]
        .into_iter().chain(SHADOW_PLANES).chain(["wfp0", "wfp3", "wfp4", "wfp5"])
        .map(|name| (name, array_of(Ty::Vec4)))
        .chain([("wfpixels", array_of(Ty::Int)), ("wfslots", array_of(Ty::Int)), ("wfsample", Ty::Int)])
}

pub fn text(f: &Facts, preview_set: bool) -> String {
    text_set(f, preview_set, false).expect("ordinary path tracer source")
}

fn text_set(f: &Facts, preview_set: bool, wave: bool) -> Result<String, String> {
    let (metallic, emissive, round) = f.classes;
    let with_volume = f.volume;
    let medium = if with_volume {
        let (temperature, emission, threshold, direct) = if f.volume_emission { ("voltemperature", "volemission", "volthreshold", "(int/eq volemitdirect 1)") } else { ("voldensity", "[0. 0. 0.]", "0.", "false") };
        let (floor, gamma) = if f.volume_remap { ("volfloor", "volgamma") } else { ("0.", "1.") };
        let blackbody = f.volume_emission && f.volume_blackbody;
        let kelvin = if blackbody { "volkelvin" } else { "0." };
        let (gback, mix) = if f.volume_dual { ("volgback", "volmix") } else { ("0.", "0.") };
        let look = format!("{{:hardware {} :cubic {} :remap {} :floor {floor} :gamma {gamma} :blackbody {blackbody} :kelvin {kelvin} :dual {} :g2 {gback} :mix {mix}}}", f.volume_hardware, f.volume_cubic, f.volume_remap, f.volume_dual);
        let flow = if f.volume_flow { "{:active true :offsets volflow :size volflowsize :frequency volflowfreq :phase volflowphase :strength volflowstrength}" } else { "(medium-plain-flow voldensity)" };
        let dye = if f.volume_dye { "{:active true :absorb voldye :majorants voldyemajorants}" } else { "{:active false :absorb voldensity :majorants voldensity}" };
        format!(" :medium {{:shape (volume_shape volres volorigin volsize) :density voldensity :majorants volmajorants :absorption volabsorption :scattering volscattering :spectral {} :g volg :emits {} :temperature {temperature} :emission {emission} :threshold {threshold} :emit-direct {direct} :dye {dye} :flow {flow} :look {look}}}", f.volume_spectral, f.volume_emission)
    } else {
        String::new()
    };
    let (film_w, film_h, film_x, film_y) = if f.film_tile {
        ("filmw", "filmh", "filmx", "filmy")
    } else {
        ("width", "height", "0", "0")
    };
    let uniforms = |preview: bool, (metallic, emissive, round)| {
        let sample_limits = f.sample_limits && !preview && !wave;
        let transport = if sample_limits { ("samplelimit", "indirectlimit") } else { ("0.", "0.") };
        let regularization = if f.regularization && !preview && !wave { "secondaryroughness" } else { "0." };
        let importance = f.importance && !preview && !wave;
        let robust = f.robust_rays && !preview && !wave;
        let offline = f.offline && !preview;
        let plain_spheres = f.spheres && robust;
        let cloud_spheres = f.curves == Some(Curves::Spheres) && robust;
        format!(
            "{{:eye eye :lens {} :fwd fwd :rgt rgt :up up :tan-half tanhalf :aspect aspect :focus focus :width width :height height :film-w {film_w} :film-h {film_h} :film-x {film_x} :film-y {film_y} :spp {} :bounces {} :frame frame :sky sky :ground ground :panels {} :lights {} :world {} :background {} :map-w {} :map-h {} :bg bg :sun-dir sundir :sun-cos suncos :sun-rad sunrad :sun-pdf {} :round-samples {} :preview {} :bsdf-only {} :instanced {} :colored {} :textured {} :lone {} :sphere-base spherebase :metallic {} :emissive {} :round {} :motion {} :inst-rows {} :strand-base strandbase :importance {importance} :sample-limit {} :indirect-limit {} :regularize {regularization} :limits {sample_limits} :offline {offline} :robust-rays {robust} :plain-spheres {plain_spheres} :cloud-spheres {cloud_spheres}{medium}}}",
            if preview { "0." } else { "lens" },
            if preview { 1 } else { f.spp },
            if preview { 1 } else { f.bounces },
            f.panels,
            f.lights,
            f.world as i64,
            f.background,
            f.map_w,
            f.map_h,
            if f.sun { "sunpdf" } else { "0." },
            if preview { 1 } else { f.round_samples },
            preview,
            f.bsdf_only,
            f.instanced,
            f.colored,
            f.textured,
            f.lone,
            metallic,
            emissive,
            round,
            f.motion,
            if f.motion { 7 } else { 4 },
            transport.0,
            transport.1,
        )
    };
    let u = |preview| uniforms(preview, (metallic, emissive, round));
    let args = "lights mats ids inst nrm cols uvs texels pan wmap cdf";
    let clear = f.world && f.background == 2;
    // the records are built inside each kernel, whose captures are then the placeholders themselves
    // Surface depth cannot reproject a ray's integrated volume radiance.
    let history_valid = if preview_set && with_volume { "0" } else { "pvalid" };
    let kernel = |params: &str, name: &str, body: String| {
        format!(
            "{name} (fn [{params}] (let* [u {} v {} pc {{:eye peye :fwd pfwd :rgt prgt :up pup :tan-half ptan :aspect paspect :valid {history_valid} :from-accum pacc}}] {body}))",
            u(false),
            u(true)
        )
    };
    let default = "(pixel : int)";
    let resolve_count = if f.adaptive {
        "(max 1. (if (> (array/nth stopped (array/nth order pixel)) 0.) (array/nth stopped (array/nth order pixel)) count))"
    } else { "count" };

    let mut kernels: Vec<String> = if preview_set {
        vec![
            kernel(default, "preview", format!("(preview-pixel v pc {clear} {args} geo pgeo pcol order pixel)")),
            kernel(default, "preview-geometry", "(primary-geo v pixel)".to_string()),
            kernel(default, "preview-resolve", format!("(resolve-pixel pcol geo order pixel width height exposure {clear} grade contrast saturation vignette tint)")),
        ]
    } else if wave {
        let slot = "(slot : int)";
        let indexed = "(slot : int) (lane : int)";
        let mut passes = vec![
            kernel(slot, WAVE_PASSES[0], "(wf-generate wfpath u wfsample slot (array/nth wfpixels slot))".to_owned()),
            kernel(slot, WAVE_PASSES[1], "(wf-extend wfpath slot)".to_owned()),
            kernel(indexed, WAVE_PASSES[3], format!("(wf-shade wfpath wfh0 wfh1 {}u {args} slot lane)",
                if with_volume { "wfv0 wfv1 wfv2 wfv3 wfv4 " } else { "" })),
            kernel(slot, WAVE_PASSES[4], "(wf-accumulate wfpath wffilm u wfsample slot)".to_owned()),
            kernel(slot, WAVE_PASSES[5], format!("(wf-finish wffilm accum u lo hi {clear} slot (array/nth wfpixels slot))")),
        ];
        if with_volume {
            passes.push(kernel(indexed, WAVE_PASSES[2], "(wf-volume wfpath wfh0 wfh1 u lights slot lane)".to_owned()));
            passes.push(kernel(indexed, "wf-shade-packed-flight-pass", format!("(wf-shade-packed-flight wfpath wfh0 wfh1 wfflight u {args} slot lane)")));
        } else {
            let proposals = shadow_plane_indices(f).map(|i| format!(" :s{i} p.s{i}")).collect::<String>();
            let shadow_inputs = SHADOW_PLANES.iter().enumerate().map(|(i, name)| {
                if shadow_mask(f) & (1 << i) != 0 { format!("(array/nth {name} lane)") } else { "[0. 0. 0. 0.]".to_owned() }
            }).collect::<Vec<_>>().join(" ");
            passes.push(kernel(indexed, WAVE_PASSES[6], format!("(let* [p (wf-propose wfpath wfh0 wfh1 u {args} slot lane)] {{:p0 p.p0 :p1 p.p1 :p2 p.p2 :p3 p.p3 :p4 p.p4 :p5 p.p5{proposals}}})")));
            passes.push(kernel("(lane : int)", WAVE_PASSES[7], format!(
                "(wf-connect (array/nth wfp0 lane) (array/nth wfp3 lane) (array/nth wfp4 lane) (array/nth wfp5 lane) {shadow_inputs})",
            )));
            if class_queues(f) {
                passes.push(kernel(indexed, "wf-classify-pass", "(let* [special (wf-special-material (wf-read-hit wfh0 wfh1 lane) u mats ids inst)] {:simple (if special 0. 1.) :special (if special 1. 0.) :slot (float slot)})".to_owned()));
                let simple = uniforms(false, (false, false, false));
                for (suffix, uniform) in [("simple", simple), ("special", u(false))] {
                    passes.push(kernel("(lane : int)", &format!("wf-shade-{suffix}-pass"), format!("(wf-shade wfpath wfh0 wfh1 {uniform} {args} (array/nth wfslots lane) lane)")));
                    passes.push(kernel("(lane : int)", &format!("wf-propose-{suffix}-pass"), format!("(let* [p (wf-propose wfpath wfh0 wfh1 {uniform} {args} (array/nth wfslots lane) lane)] {{:p0 p.p0 :p1 p.p1 :p2 p.p2 :p3 p.p3 :p4 p.p4 :p5 p.p5{proposals}}})")));
                }
            }
        }
        passes
    } else {
        vec![
            kernel("(pixel : int) (slot : int)", "trace", format!("(accumulate-pixel u lo hi {clear} {args} accum slot pixel)")),
            kernel(default, "geometry", "(primary-geo u pixel)".to_string()),
            kernel(default, "resolve", format!("(resolve-accum (array/nth accum (array/nth order pixel)) exposure {clear} {resolve_count} grade contrast saturation vignette tint (film-pixel pixel width {film_w} {film_x} {film_y}) {film_w} {film_h})")),
        ]
    };
    if f.noise && !preview_set && !wave {
        let pixel_position = |p| format!("(film-pixel {p} width {film_w} {film_x} {film_y})");
        let view = "exposure grade contrast saturation vignette tint";
        // Centered moments use the incoming sample and the existing sum, never differenced sums.
        let update = "[n (float frame) delta (- rgb (/ (xyz prior) (max 1. n)))
                       sq (* delta delta) y (dot delta [0.2126 0.7152 0.0722])
                       added (* [sq.x sq.y sq.z (* y y)] (/ n (+ n 1.)))
                       second (if initial [0. 0. 0. 0.] (+ (array/nth moments slot) added))]";
        let zero = "[0. 0. 0. 0.]";
        if f.adaptive {
            let at = pixel_position("pixel");
            kernels.push(kernel("(pixel : int) (slot : int)", "trace-pilot", format!(
                "(let* [initial (int/eq frame 0) old (if initial 0. (array/nth stopped slot))
                         a (if initial {zero} (array/nth piloteven slot))
                         b (if initial {zero} (array/nth pilotodd slot))
                         boundary (and (>= frame noisemin) (int/eq (int/mod (int/sub frame noisemin) 8) 0))
                         passes (if (and boundary (<= old 0.))
                                   (let* [error (pilot-noise a b (array/nth moments slot) {view} {at} {film_w} {film_h})]
                                      (<= error.y noisetarget))
                                   false)
                         done (or (> old 0.) (and passes (< old 0.)))]
                   (if done
                     {{:moments (array/nth moments slot) :stopped (if (> old 0.) old (float frame)) :even a :odd b}}
                     (let* [sample (trace-pixel u {args} pixel (int/add frame 1073741824))
                             rgb sample.sum fresh [rgb.x rgb.y rgb.z 1.] prior (+ a b)
                             even (int/eq (int/mod frame 2) 0)]
                       (let* {update}
                         {{:moments second :stopped (if boundary (if passes -1. 0.) old)
                           :even (if even (+ a fresh) a) :odd (if even b (+ b fresh))}}))))")));
            kernels.push(kernel("(pixel : int) (slot : int)", "trace-adaptive", format!(
                "(if (> (array/nth stopped slot) 0.)
                    (array/nth accum slot)
                    (accumulate-pixel u lo hi {clear} {args} accum slot pixel))")));
        } else {
            kernels.push(kernel("(pixel : int) (slot : int)", "trace-noise", format!(
                "(let* [sample (trace-pixel u {args} pixel frame)
                        rgb sample.sum fresh [rgb.x rgb.y rgb.z (if {clear} sample.cov 1.)]
                        initial (int/eq frame 0) prior (array/nth accum slot)
                        total (if initial fresh (+ fresh prior))]
                   (let* {update} {{:film total :moments second}}))")));
        }
        let stopped = if f.adaptive { "(array/nth stopped slot)" } else { "0." };
        let at = pixel_position("p");
        let measure = if f.adaptive {
            format!("(pilot-noise (array/nth piloteven slot) (array/nth pilotodd slot)
                         (array/nth moments slot) {view} {at} {film_w} {film_h})")
        } else {
            format!("(display-noise (array/nth accum slot) (array/nth moments slot) count {view} {at} {film_w} {film_h})")
        };
        kernels.push(kernel(default, "noise-probe", format!(
            "(let* [p (int/add (int/mul pixel probestep) (int/div probestep 2))
                    slot (array/nth order p) stopped-at {stopped} measured {measure}]
               [measured.x measured.y measured.z (if (> stopped-at 0.) (- 0. (+ 1. measured.w)) measured.w)])")));
    }
    if f.aovs && !preview_set && !wave {
        kernels.push(kernel("(pixel : int) (slot : int)", "trace-aovs",
            "(let* [sample (primary-aovs u mats ids inst cols uvs texels pixel)]
               (if (int/eq frame 0) sample
                 {:surface (+ sample.surface (array/nth aovsurface slot))
                  :normal (+ sample.normal (array/nth aovnormal slot))}))".to_owned()));
    }
    let declarations: Vec<String> = inputs(f).chain(wave.then(wave_inputs).into_iter().flatten())
        .map(|(name, _)| format!("{name} (pt/{name})")).collect();
    let (source, library) = if with_volume { (VOLUME_TRACE_SOURCE, VOLUME_SOURCE) } else { (SOURCE, "") };
    let staged;
    let source = if wave {
        staged = crate::wavefront_lisp::stage_source(source, with_volume)?;
        &staged
    } else { source };
    Ok(format!("(workspace pt {source}{library} (graph g :context value (let* [{} {}] 0.0)))", declarations.join(" "), kernels.join(" ")))
}

pub struct Kernel {
    pub runner: run::T,
    pub msl: emit::Kernel,
    pub base: phost::Inputs,
    /// the placeholder each uniform reads
    pub slots: Vec<Option<(String, Ty)>>,
}

pub struct T {
    pub facts: Facts,
    fns: RefCell<Vec<(String, FnId)>>,
    /// the evaluations whose functions `fns` holds
    evals: RefCell<Vec<e::Eval>>,
    values: Vec<(String, (Ty, Value))>,
    pixels: Value,
    kernels: RefCell<Vec<(String, Rc<Kernel>)>>,
    /// the checked workspace of the CPU oracle's set
    oracle: RefCell<Option<w::Workspace>>,
}

fn diagnostics(ds: &[Diagnostic]) -> String {
    ds.iter().map(rays_diagnostic::to_string).collect::<Vec<_>>().join("\n")
}

fn catalog() -> Catalog {
    Catalog { version: 1, kinds: vec![] }
}

/// One set's kernel functions. The declarations are checked whole once, by a test (`check_library`); a set
/// types them only at its kernels' call sites, which is all it reaches.
/// `checked` keeps the set's checked workspace for another evaluation of the same facts (the CPU oracle
/// evaluates a fresh function per frame).
fn functions(f: &Facts, preview_set: bool, wave: bool, checked: &mut Option<w::Workspace>) -> Result<(Vec<(String, FnId)>, e::Eval), String> {
    let started = std::time::Instant::now();
    let workspace = match checked.clone() {
        Some(ws) => ws,
        None => {
            let forms = syntax::parse(&text_set(f, preview_set, wave)?).map_err(|d| rays_diagnostic::to_string(&d))?;
            let mut ops = scene_ops(f);
            if wave { ops.extend(wave_inputs().map(|(name, ty)| placeholder_op(name, ty))); }
            match w::check(&ops, false, true, None, &catalog(), &forms) {
                (None, ds) => return Err(diagnostics(&ds)),
                (Some(_), ds) if !ds.is_empty() => return Err(diagnostics(&ds)),
                (Some(ws), _) => {
                    *checked = Some(ws.clone());
                    ws
                }
            }
        }
    };
    let parsed = started.elapsed();
    let check_time = started.elapsed();
    let evaluated = e::r#static(&workspace, true, None).map_err(|d| format!("path tracer kernels: {}", rays_diagnostic::to_string(&d)))?;
    if std::env::var_os("RAYS_PT_TIME").is_some() {
        eprintln!("pt functions: parse {:.2}s check {:.2}s static {:.2}s", parsed.as_secs_f64(), (check_time - parsed).as_secs_f64(), (started.elapsed() - check_time).as_secs_f64());
    }
    let mut names: Vec<_> = if preview_set { PREVIEWS.to_vec() } else if wave {
        WAVE_PASSES.into_iter().filter(|name| match *name {
            "wf-volume-pass" | "wf-shade-packed-flight-pass" => f.volume,
            "wf-propose-pass" | "wf-connect-pass" => !f.volume,
            "wf-classify-pass" | "wf-shade-simple-pass" | "wf-shade-special-pass" | "wf-propose-simple-pass" | "wf-propose-special-pass" => class_queues(f),
            _ => true,
        }).collect()
    } else if f.adaptive {
        vec!["trace", "geometry", "resolve", "trace-adaptive", "trace-pilot", "noise-probe"]
    } else if f.noise {
        vec!["trace", "geometry", "resolve", "trace-noise", "noise-probe"]
    } else { vec!["trace", "geometry", "resolve"] };
    if f.aovs && !preview_set && !wave {
        names.push("trace-aovs");
    }
    let mut found = Vec::new();
    for name in names {
        let path = vec!["g".to_string(), name.to_string()];
        let id = match evaluated.records.iter().find(|(p, _)| *p == path) {
            Some((_, list)) => match list.first() {
                Some((_, Value::Fn(id))) => *id,
                _ => return Err(format!("path tracer kernel {name} is not a function")),
            },
            None => return Err(format!("path tracer kernel {name} is not a function")),
        };
        found.push((name.to_string(), id));
    }
    Ok((found, evaluated))
}

/// A set's functions on the first use of one of its kernels.
pub fn compile(f: &Facts) -> Result<Rc<T>, String> {
    Ok(Rc::new(T {
        facts: f.clone(),
        fns: RefCell::new(vec![]),
        evals: RefCell::new(vec![]),
        values: inputs(f).map(|(name, ty)| (name.to_string(), (ty.clone(), placeholder(&ty)))).collect(),
        pixels: Value::IntArray(Arc::new(vec![0])),
        kernels: RefCell::new(vec![]),
        oracle: RefCell::new(None),
    }))
}

/// What one front-end run owns: the front end recurses deeply (check, evaluation, template compile), so
/// it runs on its own large-stack thread with copies of the set's state and hands the functions it
/// evaluated back.
struct FrontJob {
    facts: Facts,
    values: Vec<(String, (Ty, Value))>,
    pixels: Value,
    fns: Vec<(String, FnId)>,
    evals: Vec<e::Eval>,
    /// the selected OGPU implementation is the main thread's
    vulkan: bool,
}

/// The front end's stack (the main thread keeps the SDL and GPU calls).
const BIG_STACK: usize = 256 << 20;

fn fn_in(job: &mut FrontJob, name: &str) -> Result<FnId, String> {
    if !job.fns.iter().any(|(n, _)| n == name) {
        let (fns, evaluated) = functions(&job.facts, PREVIEWS.contains(&name), WAVE_PASSES.contains(&name), &mut None)?;
        job.fns.extend(fns);
        job.evals.push(evaluated);
    }
    job.fns.iter().find(|(n, _)| n == name).map(|(_, f)| *f).ok_or_else(|| format!("no path tracer kernel {name}"))
}

/// Checks pathtrace.rays and its helpers whole; the tracer types them only where its kernels call them.
pub fn check_library() -> Result<(), String> {
    match std::thread::Builder::new().stack_size(BIG_STACK).spawn(check_library_here).expect("front-end thread").join() {
        Ok(r) => r,
        Err(panic) => std::panic::resume_unwind(panic),
    }
}

fn check_library_here() -> Result<(), String> {
    for (source, library) in [(SOURCE, ""), (VOLUME_TRACE_SOURCE, VOLUME_SOURCE)] {
        let forms = syntax::parse(&format!("(workspace pt {source}{library})")).map_err(|d| rays_diagnostic::to_string(&d))?;
        match w::check(&[], true, false, None, &catalog(), &forms) {
            (Some(_), ds) if ds.is_empty() => {},
            (_, ds) => return Err(diagnostics(&ds)),
        }
    }
    Ok(())
}

/// The check of pathtracer.rays's accumulation set, alone: tools/bench_check times it.
pub fn check_sketch() -> Result<(), String> {
    match std::thread::Builder::new().stack_size(BIG_STACK).spawn(check_sketch_here).expect("front-end thread").join() {
        Ok(r) => r,
        Err(panic) => std::panic::resume_unwind(panic),
    }
}

fn check_sketch_here() -> Result<(), String> {
    let f = Facts {
        film_tile: false,
        noise: false,
        adaptive: false,
        importance: false,
        sample_limits: false,
        regularization: false,
        robust_rays: false,
        offline: false,
        aovs: false,
        spp: 1,
        bounces: 5,
        round_samples: 4,
        panels: 0,
        lights: 2,
        world: true,
        background: 0,
        map_w: 512,
        map_h: 256,
        sun: false,
        bsdf_only: false,
        instanced: true,
        colored: true,
        textured: true,
        lone: false,
        classes: (false, false, true),
        motion: false,
        curves: None,
        spheres: false,
        skip_triangles: false,
        volume: false,
        volume_spectral: false,
        volume_flow: false,
        volume_emission: false,
        volume_remap: false,
        volume_cubic: false,
        volume_hardware: false,
        volume_blackbody: false,
        volume_dual: false,
        volume_dye: false,
    };
    let forms = syntax::parse(&text(&f, false)).map_err(|d| rays_diagnostic::to_string(&d))?;
    match w::check(&ops(), false, true, None, &catalog(), &forms) {
        (Some(_), ds) if ds.is_empty() => Ok(()),
        (_, ds) => Err(diagnostics(&ds)),
    }
}

/// The front end's result for one kernel: its MSL, its inputs, and the placeholder each uniform reads.
pub type FrontResult = (emit::Kernel, phost::Inputs, Vec<Option<(String, Ty)>>);

fn replace_sources(values: Vec<(String, (Ty, Value))>) -> Box<dyn Fn(&Value) -> Value> {
    Box::new(move |value| match value {
        Value::Source(p) if p.name.starts_with("pt/") && p.fields.is_empty() => values.iter().find(|(k, _)| *k == p.name[3..]).map(|(_, (_, p))| p.clone()).expect("pt placeholder"),
        value => value.clone(),
    })
}

fn deferred(name: &str, bound: FnId, inputs: &[Value], result: Ty) -> Result<flow_syntax::value::ResidualId, String> {
    let signature = FnSignature { params: inputs.iter().map(|_| Ty::Int).collect(), result };
    match e::host::map_function(None, None, &signature, bound, inputs) {
        Ok(Value::Residual(r)) => Ok(r),
        Ok(_) => Err("path tracer kernel did not defer".to_string()),
        Err(d) => Err(format!("{name}: {}", rays_diagnostic::to_string(&d))),
    }
}

pub const STRAND_STATS_KERNEL: &str = "trace-strand-stats";

fn record_planes(prefix: char, count: usize) -> Ty {
    Ty::Record((0..count).map(|index| (format!("{prefix}{index}").as_str().into(), Ty::Vec4)).collect())
}

fn front(job: &mut FrontJob, name: &str) -> Result<FrontResult, String> {
    let started = std::time::Instant::now();
    let strand_stats = name == STRAND_STATS_KERNEL;
    let name = if strand_stats { "trace" } else { name };
    let f = fn_in(job, name)?;
    let check_done = started.elapsed();
    let bound = e::bind_captures(f, &*replace_sources(job.values.clone()));
    let compacted = matches!(name, "wf-extend-pass" | "wf-volume-pass" | "wf-shade-pass" | "wf-propose-pass" | "wf-classify-pass" | "wf-shade-packed-flight-pass");
    let inputs = if matches!(name, "trace" | "trace-noise" | "trace-adaptive" | "trace-aovs" | "trace-pilot" | "wf-volume-pass" | "wf-shade-pass" | "wf-propose-pass" | "wf-classify-pass" | "wf-shade-packed-flight-pass") {
        vec![job.pixels.clone(), job.pixels.clone()]
    } else { vec![job.pixels.clone()] };
    let result = match name {
        "trace-aovs" => Ty::Record(vec![("surface".into(), Ty::Vec4), ("normal".into(), Ty::Vec4)]),
        "trace-noise" => Ty::Record(vec![("film".into(), Ty::Vec4), ("moments".into(), Ty::Vec4)]),
        "trace-pilot" => Ty::Record(vec![("moments".into(), Ty::Vec4), ("stopped".into(), Ty::Float),
            ("even".into(), Ty::Vec4), ("odd".into(), Ty::Vec4)]),
        "wf-gen-pass" | "wf-shade-pass" | "wf-shade-simple-pass" | "wf-shade-special-pass" | "wf-shade-packed-flight-pass" => record_planes('p', 6),
        "wf-propose-pass" | "wf-propose-simple-pass" | "wf-propose-special-pass" => {
            let Ty::Record(mut paths) = record_planes('p', 6) else { unreachable!() };
            paths.extend(shadow_plane_indices(&job.facts).map(|i| (format!("s{i}").as_str().into(), Ty::Vec4)));
            Ty::Record(paths)
        }
        "wf-connect-pass" => Ty::Record(vec![("p3".into(), Ty::Vec4), ("p4".into(), Ty::Vec4)]),
        "wf-classify-pass" => Ty::Record(vec![("simple".into(), Ty::Float), ("special".into(), Ty::Float), ("slot".into(), Ty::Float)]),
        "wf-extend-pass" => record_planes('h', 2),
        "wf-volume-pass" => record_planes('v', 5),
        _ => Ty::Vec4,
    };
    let residual = deferred(name, bound, &inputs, result)?;
    let term = e::residual::residual_view(residual).map_err(|d| rays_diagnostic::to_string(&d))?.term;
    let template = packed::compile_template(&packed::CompileOptions::default(), residual, &term).ok_or_else(|| format!("path tracer kernel {name} has no device template"))?;
    let slots: Vec<Option<(String, Ty)>> = phost::uniform_shapes(&template)
        .iter()
        .map(|shape| match shape {
            phost::Shape::Value(v) => job.values.iter().find(|(_, (_, p))| same_placeholder(p, v)).map(|(n, (ty, _))| (n.clone(), ty.clone())),
            _ => None,
        })
        .collect();
    // the dye table is binary16 on the device (`volume::Dye::table` rounds the host values alike)
    let half_tables = slots.iter().enumerate().filter(|(_, s)| s.as_ref().is_some_and(|(n, _)| n == "voldye")).map(|(i, _)| i as i64).collect();
    let options = emit::Options {
        half_tables,
        spirv: job.vulkan,
        fast: true,
        instanced: job.facts.instanced,
        motion: job.facts.motion,
        curves: job.facts.curves,
        spheres: job.facts.spheres,
        skip_triangles: job.facts.skip_triangles,
        strand_stats,
        uint32_inputs: if compacted { vec![0] } else { vec![] },
        ..Default::default()
    };
    let msl = emit::kernel(&options, &template).map_err(|d| format!("{name}: {}", rays_diagnostic::to_string(&d)))?;
    let base = phost::prepare(&template, &phost::PrepareOptions { fast: true, ..Default::default() }, &input::at_time(0.)).map_err(|d| format!("{name}: {}", rays_diagnostic::to_string(&d)))?;
    if std::env::var_os("RAYS_PT_TIME").is_some() {
        eprintln!("pt front {name}: check+static {:.2}s total {:.2}s", check_done.as_secs_f64(), started.elapsed().as_secs_f64());
    }
    Ok((msl, base, slots))
}

thread_local! {
    /// A newest-first front-end cache skips checking, evaluation and emission for later tracers with the same scene shape.
    static FRONTS: RefCell<Vec<(String, FrontResult)>> = const { RefCell::new(Vec::new()) };
}

const FRONT_ENTRIES: usize = 24;

/// Print a kernel and inspect its bound tables without opening a device.
pub fn print_kernel(t: &T, name: &str) -> Result<FrontResult, String> {
    front_big(t, name, true)
}

fn front_big(t: &T, name: &str, vulkan: bool) -> Result<FrontResult, String> {
    let mut values = t.values.clone();
    if WAVE_PASSES.contains(&name) {
        values.extend(wave_inputs().map(|(name, ty)| (name.to_owned(), (ty.clone(), placeholder(&ty)))));
    }
    let mut job = FrontJob { facts: t.facts.clone(), values, pixels: t.pixels.clone(), fns: t.fns.borrow().clone(), evals: std::mem::take(&mut *t.evals.borrow_mut()), vulkan };
    let name = name.to_string();
    let handle = std::thread::Builder::new()
        .stack_size(BIG_STACK)
        .spawn(move || {
            let result = front(&mut job, &name);
            (job, result)
        })
        .expect("front-end thread");
    let (job, result) = match handle.join() {
        Ok(done) => done,
        Err(panic) => std::panic::resume_unwind(panic),
    };
    *t.fns.borrow_mut() = job.fns;
    *t.evals.borrow_mut() = job.evals;
    result
}

fn cached_front(t: &T, name: &str) -> Result<FrontResult, String> {
    let key = format!("{:?}|{name}|{}", t.facts, ogpu_core::impl_::backend().unwrap_or_default());
    if let Some(found) = FRONTS.with(|f| f.borrow().iter().find(|(k, _)| *k == key).map(|(_, v)| v.clone())) {
        return Ok(found);
    }
    let print = || front_big(t, name, ogpu_core::impl_::backend().as_deref() == Ok("vulkan"));
    let made = if WAVE_PASSES.contains(&name) { print()? } else { crate::lisp_kernel_cache::disk_cached(t, name, &print)? };
    FRONTS.with(|f| {
        let mut f = f.borrow_mut();
        f.insert(0, (key, made.clone()));
        f.truncate(FRONT_ENTRIES);
    });
    Ok(made)
}

pub(crate) fn surface_split_mask(t: &T) -> Result<u8, String> {
    let mask = shadow_mask(&t.facts);
    if mask == 0 { return Ok(0); }
    let names = if class_queues(&t.facts) { &["wf-propose-simple-pass", "wf-propose-special-pass", "wf-connect-pass"][..] } else { &["wf-propose-pass", "wf-connect-pass"][..] };
    for name in names {
        if !wavefront_stage_fits(t, name)? { return Ok(0); }
    }
    Ok(mask)
}

fn wavefront_stage_fits(t: &T, name: &str) -> Result<bool, String> {
    let (shader, _, _) = cached_front(t, name)?;
    Ok(shader.interface.iter().all(|binding| binding.binding < 31))
}

pub(crate) fn surface_shade_fits(t: &T) -> Result<bool, String> {
    if class_queues(&t.facts) {
        Ok(wavefront_stage_fits(t, "wf-shade-simple-pass")? && wavefront_stage_fits(t, "wf-shade-special-pass")?)
    } else {
        wavefront_stage_fits(t, "wf-shade-pass")
    }
}

pub(crate) fn volume_packing(t: &T) -> Result<Option<bool>, String> {
    for (name, packed) in [("wf-shade-pass", false), ("wf-shade-packed-flight-pass", true)] {
        if wavefront_stage_fits(t, name)? { return Ok(Some(packed)); }
    }
    Ok(None)
}

fn kernel_of(t: &T, lease: &renderer::renderer::Gpu, pipes: &pipelines::T, name: &str) -> Result<Rc<Kernel>, String> {
    if let Some((_, k)) = t.kernels.borrow().iter().find(|(n, _)| n == name) {
        return Ok(k.clone());
    }
    let (msl, base, slots) = cached_front(t, name)?;
    let k = Rc::new(Kernel { runner: run::create(None, lease, pipes, &msl), msl, base, slots });
    t.kernels.borrow_mut().push((name.to_string(), k.clone()));
    Ok(k)
}

/// Encodes kernel `name` over the film's `count` pixels into `commands`, writing `into`: `words(n)` is
/// uniform `n`'s current value and `table(n)` the buffer and element count bound for table `n`.
pub(crate) fn dispatch(
    t: &T,
    lease: &renderer::renderer::Gpu,
    pipes: &pipelines::T,
    commands: &Commands,
    count: i64,
    pixels: &Buffer,
    slots: Option<&Buffer>,
    cell: &Buffer,
    into: &Buffer,
    scene: Option<run::Scene>,
    extras: Option<run::Extras>,
    resident: Vec<Accel>,
    status: Option<Buffer>,
    density: Option<&crate::volume_prepare::SampledDensity>,
    words: &dyn Fn(&str) -> Vec<f64>,
    table: &dyn Fn(&str) -> (Buffer, i64),
    name: &str,
) -> Result<(), String> {
    dispatch_pass(t, lease, pipes, commands, count, pixels, slots, cell, std::slice::from_ref(into),
        scene, extras, resident, status, None, density, words, table, name)
}

pub(crate) fn dispatch_pass(
    t: &T,
    lease: &renderer::renderer::Gpu,
    pipes: &pipelines::T,
    commands: &Commands,
    count: i64,
    pixels: &Buffer,
    slots: Option<&Buffer>,
    cell: &Buffer,
    into: &[Buffer],
    scene: Option<run::Scene>,
    extras: Option<run::Extras>,
    resident: Vec<Accel>,
    status: Option<Buffer>,
    active: Option<&Buffer>,
    density: Option<&crate::volume_prepare::SampledDensity>,
    words: &dyn Fn(&str) -> Vec<f64>,
    table: &dyn Fn(&str) -> (Buffer, i64),
    name: &str,
) -> Result<(), String> {
    let k = kernel_of(t, lease, pipes, name)?;
    if k.msl.output_widths.len() != into.len() {
        return Err(format!("{name}: expected {} output planes, got {}", k.msl.output_widths.len(), into.len()));
    }
    let uniforms: Vec<Vec<f64>> = k
        .base
        .uniforms
        .iter()
        .enumerate()
        .map(|(u, old)| match &k.slots[u] {
            Some((n, ty)) if !matches!(ty, Ty::Array(_)) => words(n),
            _ => old.clone(),
        })
        .collect();
    let inputs = phost::Inputs { arrays: k.base.arrays.iter().map(|_| Arc::new(vec![])).collect(), uniforms, tables: k.base.tables.clone(), frame: k.base.frame.clone(), count };
    let binding = crate::volume_prepare::DENSITY_TEXTURE_BINDING;
    let sampled_volumes = if k.msl.interface.iter().any(|resource| {
        resource.binding == binding && resource.kind == ogpu_core::shader::BindingKind::SampledTexture
    }) {
        let density = density.ok_or("missing path tracer density texture")?;
        vec![(binding, density.texture.clone(), density.sampler.clone())]
    } else { Vec::new() };
    let options = run::Options {
        sampled_volumes,
        uint32_cpu: true,
        commands: Some(commands.clone()),
        reset_status: Some(false),
        status,
        into: Some((into[0].clone(), cell.clone())),
        into_more: into[1..].to_vec(),
        count: active.map(|active| (active.clone(), 1, 1)),
        scene: scene.filter(|_| k.msl.scene.is_some()),
        extras,
        resident,
        ..Default::default()
    };
    let slots = slots.cloned();
    let pixels = pixels.clone();
    let bound = move |i: i64| if i == 0 { Some(pixels.clone()) } else { slots.clone() };
    let bound_table = |u: i64| match &k.slots[u as usize] {
        Some((n, ty @ Ty::Array(_))) => {
            let (buffer, count) = table(n);
            Some((buffer, count * width(ty)))
        }
        _ => None,
    };
    run::dispatch(&k.runner, &options, Some(&bound), Some(&bound_table), &inputs).map(|_| ()).map_err(|d| rays_diagnostic::to_string(&d))
}

const STRAND_STATS_WORDS: usize = 5;

fn strand_stats_bytes(pixels: i64) -> i64 {
    4 * (1 + STRAND_STATS_WORDS as i64 * pixels)
}

pub fn strand_stats_buffer(device: &Device, pixels: i64) -> Result<Buffer, String> {
    use crate::frame_data::{buffer, gpu_err};
    let stats = buffer(Memory::Shared, vec![BufferUsage::Storage], device, "pathtracer-strand-stats", strand_stats_bytes(pixels))?;
    // The usual kernel status word precedes the rows the diagnostic shader overwrites.
    if let Err(e) = b::write_buffer(&stats, 0, &[0; 4]) {
        let _ = b::destroy_buffer(&stats);
        return Err(gpu_err(e));
    }
    Ok(stats)
}

fn strand_stats_totals(bytes: &[u8]) -> [u64; STRAND_STATS_WORDS] {
    let mut totals = [0; STRAND_STATS_WORDS];
    for row in bytes[4..].chunks_exact(4 * STRAND_STATS_WORDS) {
        for (total, word) in totals.iter_mut().zip(row.chunks_exact(4)) {
            *total += u64::from(u32::from_le_bytes(word.try_into().expect("strand counter word")));
        }
    }
    totals
}

pub fn report_strand_stats(buffer: &Buffer, pixels: i64, spp: i64, bounces: i64, batch: i64, native: bool) -> Result<(), String> {
    let bytes = b::read_buffer(buffer, 0, strand_stats_bytes(pixels)).map_err(crate::frame_data::gpu_err)?;
    let [nearest, shadows, nearest_candidates, shadow_candidates, any_hits] = strand_stats_totals(&bytes);
    let camera = pixels as u64 * spp as u64;
    if nearest < camera || nearest > camera.saturating_mul(bounces as u64) || any_hits > shadows {
        return Err(format!("Path strand counters are inconsistent: camera={camera} nearest={nearest} shadows={shadows} any_hits={any_hits}."));
    }
    let bounce = nearest - camera;
    let mean = nearest as f64 / camera as f64;
    let candidates = if native {
        "nearest_candidates=unavailable shadow_candidates=unavailable".to_owned()
    } else {
        format!("nearest_candidates={nearest_candidates} shadow_candidates={shadow_candidates}")
    };
    eprintln!("pathtracer strand_stats batch={batch} camera_rays={camera} bounce_rays={bounce} shadow_rays={shadows} mean_path_rays={mean:.6} any_hits={any_hits} {candidates}");
    Ok(())
}

pub fn max_total_threads(t: &T, lease: &renderer::renderer::Gpu, pipes: &pipelines::T, name: &str) -> Result<i64, String> {
    let k = kernel_of(t, lease, pipes, name)?;
    run::max_total_threads(&k.runner).map_err(|d| rays_diagnostic::to_string(&d))
}

pub fn source(t: &T, lease: &renderer::renderer::Gpu, pipes: &pipelines::T, name: &str) -> Result<String, String> {
    let k = kernel_of(t, lease, pipes, name)?;
    Ok(k.msl.source.clone())
}

pub fn close(t: &T) {
    for (_, k) in t.kernels.borrow().iter() {
        run::close(&k.runner, false);
    }
    t.kernels.borrow_mut().clear();
}

/// A device mesh's triangle corners: each corner's vec3 from a device's packed float3 `src` (positions or
/// normals) at its vertex index, the input (a float per corner, uploaded once per topology), written packed
/// into the tracer's per-corner buffer that the structure and the `nrm` table read.
pub struct Gather {
    pub runner: run::T,
    pub base: phost::Inputs,
    pub src_slot: usize,
}

pub fn gather_kernel(lease: &renderer::renderer::Gpu, pipes: &pipelines::T) -> Result<Gather, String> {
    let src = Value::Floats(3, Arc::new(vec![0.; 3]));
    let text = "(workspace pt (graph g :context value (let* [src (pt/src) gather (fn [(v : int)] (array/nth src v))] 0.0)))";
    let src_op = {
        let mut o = placeholder_op("src", array_of(Ty::Vec3));
        o.name = "pt/src".to_string();
        o
    };
    let forms = syntax::parse(text).map_err(|d| rays_diagnostic::to_string(&d))?;
    let ws = match w::check(&[src_op], false, true, None, &catalog(), &forms) {
        (Some(ws), ds) if ds.is_empty() => ws,
        (_, ds) => return Err(diagnostics(&ds)),
    };
    let evaluated = e::r#static(&ws, true, None).map_err(|d| rays_diagnostic::to_string(&d))?;
    let path = vec!["g".to_string(), "gather".to_string()];
    let f = match evaluated.records.iter().find(|(p, _)| *p == path).and_then(|(_, l)| l.first()) {
        Some((_, Value::Fn(id))) => *id,
        _ => return Err("path tracer gather is not a function".to_string()),
    };
    let replacement = src.clone();
    let bound = e::bind_captures(f, &move |v| match v {
        Value::Source(p) if p.name == "pt/src" && p.fields.is_empty() => replacement.clone(),
        v => v.clone(),
    });
    let residual = deferred("gather", bound, &[Value::IntArray(Arc::new(vec![0]))], Ty::Vec3)?;
    let term = e::residual::residual_view(residual).map_err(|d| rays_diagnostic::to_string(&d))?.term;
    let template = packed::compile_template(&packed::CompileOptions::default(), residual, &term).ok_or("path tracer gather has no device template")?;
    let options = emit::Options {
        spirv: ogpu_core::impl_::backend().map(|b| b == "vulkan").unwrap_or(false),
        fast: true,
        uint32_scalars: true,
        uint32_inputs: vec![0],
        ..Default::default()
    };
    let msl = emit::kernel(&options, &template).map_err(|d| rays_diagnostic::to_string(&d))?;
    let base = phost::prepare(&template, &phost::PrepareOptions { fast: true, ..Default::default() }, &input::at_time(0.)).map_err(|d| rays_diagnostic::to_string(&d))?;
    let src_slot = phost::uniform_shapes(&template)
        .iter()
        .position(|s| matches!(s, phost::Shape::Value(v) if same_placeholder(v, &src)))
        .ok_or("path tracer gather reads no source table")?;
    let mut gather_base = base;
    gather_base.arrays = gather_base.arrays.iter().map(|_| Arc::new(vec![])).collect();
    Ok(Gather { runner: run::create(None, lease, pipes, &msl), base: gather_base, src_slot })
}

/// Encodes the gather of `count` corners whose vertex indices `indices` holds, from `src` (`vertices`
/// packed float3) into `into`.
pub fn gather_dispatch(g: &Gather, commands: &Commands, cell: &Buffer, indices: &Buffer, count: i64, src: &Buffer, vertices: i64, into: &Buffer) -> Result<(), String> {
    let options = run::Options { commands: Some(commands.clone()), reset_status: Some(false), into: Some((into.clone(), cell.clone())), ..Default::default() };
    let indices = indices.clone();
    let bound = move |i: i64| if i == 0 { Some(indices.clone()) } else { None };
    let src = src.clone();
    let slot = g.src_slot as i64;
    let bound_table = move |u: i64| if u == slot { Some((src.clone(), 3 * vertices)) } else { None };
    let inputs = phost::Inputs { count, arrays: g.base.arrays.clone(), uniforms: g.base.uniforms.clone(), tables: g.base.tables.clone(), frame: g.base.frame.clone() };
    run::dispatch(&g.runner, &options, Some(&bound), Some(&bound_table), &inputs).map(|_| ()).map_err(|d| rays_diagnostic::to_string(&d))
}

pub fn close_gather(g: &Gather) {
    run::close(&g.runner, false);
}

/// The CPU walker's run of kernel `name` over `pixels` (the oracle a device film is checked against):
/// `words(n)` gives uniform `n` and `value(n)` table `n` as host values. It evaluates its own copy of the
/// declarations (see the module notes).
pub fn cpu(t: &T, words: Vec<(String, Vec<f64>)>, values: Vec<(Symbol, Value)>, pixels: Value, name: &str) -> Result<Value, String> {
    let facts = t.facts.clone();
    let name = name.to_string();
    let checked = t.oracle.borrow().clone();
    let handle = std::thread::Builder::new().stack_size(BIG_STACK).spawn(move || cpu_here(facts, checked, words, values, pixels, name)).expect("front-end thread");
    let (result, checked) = match handle.join() {
        Ok(done) => done,
        Err(panic) => std::panic::resume_unwind(panic),
    };
    *t.oracle.borrow_mut() = checked;
    result
}

fn cpu_here(facts: Facts, mut checked: Option<w::Workspace>, words: Vec<(String, Vec<f64>)>, values: Vec<(Symbol, Value)>, pixels: Value, name: String) -> (Result<Value, String>, Option<w::Workspace>) {
    let result = cpu_run(&facts, &mut checked, words, values, pixels, &name);
    (result, checked)
}

fn cpu_run(facts: &Facts, checked: &mut Option<w::Workspace>, words: Vec<(String, Vec<f64>)>, values: Vec<(Symbol, Value)>, pixels: Value, name: &str) -> Result<Value, String> {
    let words = |n: &str| words.iter().find(|(k, _)| k == n).expect("uniform").1.clone();
    let value = |n: &str| values.iter().find(|(k, _)| k == n).expect("table").1.clone();
    let (fns, _keep) = functions(facts, PREVIEWS.contains(&name), false, checked)?;
    let f = fns.iter().find(|(n, _)| n == name).map(|(_, f)| *f).ok_or_else(|| format!("no path tracer kernel {name}"))?;
    let types: Vec<(String, Ty)> = inputs(facts).map(|(n, ty)| (n.to_string(), ty)).collect();
    let bound = e::bind_captures(f, &|v| match v {
        Value::Source(p) if p.name.starts_with("pt/") && p.fields.is_empty() => {
            let n = &p.name[3..];
            let ty = &types.iter().find(|(k, _)| k == n).expect("pt placeholder").1;
            match ty {
                Ty::Array(_) => value(n),
                Ty::Vec3 => {
                    let w = words(n);
                    Value::Vec3(w[0], w[1], w[2])
                }
                Ty::Int => Value::Int(words(n)[0] as i64),
                _ => Value::Float(words(n)[0]),
            }
        }
        v => v.clone(),
    });
    let inputs = if name == "trace" { vec![pixels.clone(), pixels] } else { vec![pixels] };
    let residual = deferred(name, bound, &inputs, Ty::Vec4)?;
    let term = e::residual::residual_view(residual).map_err(|d| rays_diagnostic::to_string(&d))?.term;
    let program = packed::compile_result(&packed::CompileOptions::default(), residual, &term).map_err(|ds| diagnostics(&ds))?;
    packed::force(&program, &input::at_time(0.), &Default::default()).map_err(|d| rays_diagnostic::to_string(&d))
}

/// Forgets this thread's in-memory front-end results (the disk cache stays): a test reading the disk
/// cache back needs the memory layer out of the way.
pub fn forget_memory_cache() {
    FRONTS.with(|f| f.borrow_mut().clear());
}

/// film-grade (resolve_preview.rays) on the CPU, for its regression: each case is a linear pixel and its
/// `grade contrast saturation vignette`, at pixel 0 (a corner) of a 4 x 4 film, untinted.
pub fn film_grade_cpu(cases: &[([f64; 3], i64, f64, f64, f64)]) -> Result<Vec<[f64; 3]>, String> {
    let lets: Vec<String> = cases
        .iter()
        .enumerate()
        .map(|(n, (c, grade, contrast, saturation, vignette))| {
            format!("c{n} (film-grade [{:?} {:?} {:?}] {grade} {contrast:?} {saturation:?} {vignette:?} [1. 1. 1.] 0 4 4)", c[0], c[1], c[2])
        })
        .collect();
    let text = format!("(workspace pt {SOURCE} (graph g :context value (let* [{}] 0.0)))", lets.join(" "));
    let run = move || -> Result<Vec<[f64; 3]>, String> {
        let forms = syntax::parse(&text).map_err(|d| rays_diagnostic::to_string(&d))?;
        let ws = match w::check(&ops(), false, true, None, &catalog(), &forms) {
            (Some(ws), ds) if ds.is_empty() => ws,
            (_, ds) => return Err(diagnostics(&ds)),
        };
        let evaluated = e::r#static(&ws, true, None).map_err(|d| rays_diagnostic::to_string(&d))?;
        (0..lets.len())
            .map(|n| {
                let path = vec!["g".to_string(), format!("c{n}")];
                match evaluated.records.iter().find(|(p, _)| *p == path).and_then(|(_, l)| l.first()) {
                    Some((_, Value::Vec3(r, g, b))) => Ok([*r, *g, *b]),
                    other => Err(format!("film-grade case {n}: {other:?}")),
                }
            })
            .collect()
    };
    match std::thread::Builder::new().stack_size(BIG_STACK).spawn(run).expect("front-end thread").join() {
        Ok(r) => r,
        Err(panic) => std::panic::resume_unwind(panic),
    }
}
