//! Tests for lowering_a / shell_eval_a: the lowering parts of
//! and , plus the module's own checks. The parts of those files that drive the
//! editor UI (delete-all through real events) or `Scene_sync` (camera write-back) are not here.
use crate::document::{self, Home};
use crate::document_edit;
use crate::kind_graph as kg;
use crate::kinds;
use crate::lowering::{self, Options};
use crate::preset;
use crate::workspace_doc::{self, TextOptions};
use flow_check::catalog::Catalog;
use flow_graph::flow_edit::{self as fe, ArgKey, Op};
use flow_ir::flow_ir::gpu;
use flow_syntax::syntax::{self as s};
use std::sync::Arc;

fn factories() -> Vec<sop::edit_graph::Factory> {
    sop::nodes::factories()
}

fn catalog() -> std::sync::Arc<Catalog> {
    kinds::shared(None).expect("catalog")
}

fn ws_of_text(text: &str) -> workspace_doc::T {
    match workspace_doc::of_text(&TextOptions::default(), &catalog(), text) {
        Ok(w) => w,
        Err(ds) => panic!("{}", ds.iter().map(rays_diagnostic::to_string).collect::<Vec<_>>().join("; ")),
    }
}

fn lower(previous: Option<&document::T>, ws: &workspace_doc::T) -> document::T {
    let options = Options { factories: Some(factories()), previous: previous.cloned(), ..Default::default() };
    match lowering::of_workspace(&options, ws) {
        Ok(d) => d,
        Err(d) => panic!("{}", rays_diagnostic::to_string(&d)),
    }
}

fn lower_err(text: &str) -> rays_diagnostic::Diagnostic {
    match lowering::of_workspace(&Options { factories: Some(factories()), ..Default::default() }, &ws_of_text(text)) {
        Ok(_) => panic!("expected a lowering error"),
        Err(d) => d,
    }
}

// ---- sha256 ----

#[test]
fn sha256_known_vectors() {
    assert_eq!(lowering::sha256(""), "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855");
    assert_eq!(lowering::sha256("abc"), "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad");
    assert_eq!(lowering::sha256("abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"), "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1");
}

// ---- : the document boundary ----

const DOCUMENT_TEXT: &str = r#"(workspace document
  (graph geo1 :context sop (sop/box :size [1 1 1]))
  (graph scene :context scene
    (scene/merge (scene/geometry (ref geo1) :name "geo1") (scene/camera :name "camera1"))))"#;

struct UnusedBackend;
impl gpu::Backend for UnusedBackend {
    fn prepare(&self, _: bool, _: &flow_ir::packed::T) -> Result<Arc<dyn gpu::Kernel>, rays_diagnostic::Diagnostic> {
        Err(rays_diagnostic::error("E_TEST_GPU".to_owned(), "unused test backend".to_owned(), None, None, None, Vec::new(), Vec::new()))
    }
}

fn test_backend() -> Arc<dyn gpu::Backend> { Arc::new(UnusedBackend) }

#[test]
fn document_boundary_validation_dump_preset_gpu() {
    let workspace = ws_of_text(DOCUMENT_TEXT);
    let doc = lower(None, &workspace);
    let backend = test_backend();
    let gpu = gpu::Config { backend: Some(backend.clone()), fast: true, policy: gpu::Policy::Qualification, readback_per_float: None, ..gpu::default() };
    let carries_gpu = |doc: &document::T| {
        let l = &doc.workspace.lowered.gpu;
        l.fast && l.policy == gpu::Policy::Qualification && l.backend.as_ref().map_or(false, |b| Arc::ptr_eq(b, &backend))
    };
    let gpu_doc = lowering::of_workspace(&Options { factories: Some(factories()), gpu: Some(gpu.clone()), ..Default::default() }, &workspace).expect("gpu lowering");
    assert!(carries_gpu(&gpu_doc), "workspace lowering discarded its explicit GPU config");
    let reloaded = document_edit::text_edit(None, Some(&factories()), &gpu_doc, &workspace_doc::to_text(&workspace).unwrap()).expect("reload");
    assert!(carries_gpu(&reloaded), "a real workspace text reload discarded its GPU config");
    assert!(document::validate(&doc).is_ok(), "a lowered workspace is a valid document");
    let scene = document::scene_graph(&doc);
    let geometry: Vec<_> = crate::objects::ids("geometry", &scene).collect();
    assert!(!scene.is_empty() && document::object_network(&doc, geometry[0]).is_some(), "the lowering has no geometry object with a network");
    // an object must own its network, and a network its object
    assert!(document::validate(&document::T { networks: Default::default(), ..doc.clone() }).is_err(), "an object without its network was accepted");
    let network = doc.networks.values().next().expect("a network").clone();
    let mut extra = (*doc.networks).clone();
    extra.insert(9_999, network);
    assert!(document::validate(&document::T { networks: std::sync::Arc::new(extra), ..doc.clone() }).is_err(), "a network without its object was accepted");
    assert!(document::validate(&document::T { active_camera: Some(9_999), ..doc.clone() }).is_err(), "an active camera that is not a camera object was accepted");
    assert!(document::dump(&doc) == document::dump(&doc) && document::dump(&doc).contains("object "), "the document dump is not deterministic or lost an object");
    // the preset text is the workspace text: it loads back to the same document
    let directory = std::env::temp_dir().join(format!("rays-document-contract-{}", std::process::id()));
    std::fs::create_dir_all(&directory).expect("temp dir");
    let dir = directory.to_string_lossy().into_owned();
    let saved = preset::save(&dir, "round", &doc, &s::make(s::Draft::Map(Vec::new().into()))).expect("save");
    let loaded = preset::load(Some(gpu), &saved, Some(&factories()), &doc.settings).expect("load");
    assert!(
        workspace_doc::to_text(&loaded.doc.workspace.ws).unwrap() == workspace_doc::to_text(&workspace).unwrap() && loaded.doc.networks.len() == doc.networks.len(),
        "a saved preset did not load back"
    );
    assert!(carries_gpu(&loaded.doc), "preset loading discarded its explicit GPU config");
    std::fs::remove_dir_all(&directory).ok();
}

#[test]
fn lowering_reads_objects_root_camera_and_homes() {
    let doc = lower(None, &ws_of_text(DOCUMENT_TEXT));
    let labels: Vec<&str> = doc.scene.iter().map(|n| n.label.as_str()).collect();
    assert_eq!(labels, vec!["geo1", "camera1"]);
    assert_eq!(doc.networks.len(), 1);
    let cam = doc.scene.iter().find(|n| n.kind == "camera").unwrap().id;
    assert_eq!(doc.active_camera, Some(cam), "a scene graph's first camera is the render camera");
    // each object is written at a path of the scene graph (an argument of the merge)
    assert_eq!(doc.homes.objects.len(), 2);
    assert!(doc.homes.objects.iter().all(|(_, h)| matches!(h, Home::InlineIn(..))), "{:?}", doc.homes.objects);
    assert_eq!(lowering::graph_of(&doc.workspace.ws, flow_syntax::context::scene()).map(|g| g.name), Some("scene".to_owned()));
}

#[test]
fn unchanged_scene_and_network_are_kept() {
    // AGENTS.md "Physical identity": an edit elsewhere recomposes nothing
    let ws = ws_of_text(DOCUMENT_TEXT);
    let doc = lower(None, &ws);
    let again = lower(Some(&doc), &ws);
    assert!(kg::same(&doc.scene, &again.scene));
    let (a, b) = (doc.networks.values().next().unwrap(), again.networks.values().next().unwrap());
    assert!(flow_sop_catalog::network::ptr_eq(&a.graph, &b.graph), "the unchanged network was replaced");
    assert!(crate::settings::same_values(&doc.settings, &again.settings));
    assert_eq!(doc.scene.iter().map(|n| n.id).collect::<Vec<_>>(), again.scene.iter().map(|n| n.id).collect::<Vec<_>>(), "ids stay");
}

#[test]
fn settings_graph_gives_the_window() {
    let plain = ws_of_text(DOCUMENT_TEXT);
    assert!(!lowering::has_settings(&plain));
    assert_eq!(lowering::window(&plain).unwrap(), kinds::window_default());
    let text = r#"(workspace w
  (graph geo :context sop (sop/box))
  (graph settings :context settings (settings/config :title "Hello" :width 640 :height 480 :fps 30 :precision "exact")))"#;
    let ws = ws_of_text(text);
    assert!(lowering::has_settings(&ws));
    let window = lowering::window(&ws).unwrap();
    assert_eq!((window.title.as_str(), window.width, window.height, window.fps, window.fast), ("Hello", 640, 480, 30, false));
    let doc = lower(None, &ws);
    assert_eq!(lowering::document_window(&doc).unwrap(), window);
    assert!(!lowering::fast(&doc));
    assert!(doc.homes.settings.is_some());
}

#[test]
fn world_layers_and_loop_copies() {
    let text = r#"(workspace w
  (graph sky :context world (world/gradient :name "top"))
  (graph scene :context scene
    (let* [g (scene/camera :name "c")]
      (scene/merge g (scene/world (ref sky)) (for [i (range 2)] (scene/light :name "lamp")))))) "#;
    let doc = lower(None, &ws_of_text(text));
    assert_eq!(doc.scene.iter().filter(|n| n.kind == "light").count(), 2);
    let copies = doc.homes.objects.iter().filter(|(_, h)| matches!(h, Home::Copy { .. })).count();
    assert_eq!(copies, 2, "{:?}", doc.homes.objects);
    assert_eq!(doc.homes.world_graph.as_deref(), Some("sky"));
    let world = doc.scene.iter().find(|n| n.kind == "world").expect("world object");
    assert_eq!(doc.layers.get(&world.id).map(|l| l.len()), Some(1));
    assert_eq!(doc.homes.layers.len(), 1);
}

#[test]
fn scene_refusals() {
    let two = r#"(workspace w
  (graph sky :context world (world/gradient))
  (graph scene :context scene (scene/root (scene/merge (scene/world (ref sky)) (scene/world (ref sky))))))"#;
    assert_eq!(lower_err(two).code, "E_SCENE_WORLD");
    let nested = r#"(workspace w
  (graph scene :context scene (scene/merge (scene/root (scene/camera)) (scene/camera))))"#;
    assert_eq!(lower_err(nested).code, "E_SCENE_ROOT");
    let parent = r#"(workspace w
  (graph scene :context scene (scene/merge (scene/camera :name "a") (scene/light :name "b" :parent "missing"))))"#;
    assert_eq!(lower_err(parent).code, "E_LOWER");
}

#[test]
fn scene_reads_is_static_without_drives() {
    let doc = lower(None, &ws_of_text(DOCUMENT_TEXT));
    assert_eq!(lowering::scene_reads(&doc), sop::context::dependencies::STATIC);
    let (graph, errors) = lowering::resolve_scene(None, None, None, &doc, 0.5);
    assert!(errors.is_empty() && kg::same(&graph, &doc.scene));
}

#[test]
fn restore_gives_the_snapshot_back() {
    let ws = ws_of_text(DOCUMENT_TEXT);
    let doc = lower(None, &ws);
    let snap = document::snapshot(&doc);
    let again = lowering::restore(Some(&factories()), &doc, &snap).expect("restore");
    assert!(kg::same(&again.scene, &doc.scene));
    assert_eq!(again.homes, doc.homes);
    assert_eq!(again.active_camera, doc.active_camera);
}

// ----  ----

const SEA: &str = r#"(workspace sea
  (graph g :context sop [(height : float 0.5)]
    (let* [a (sop/uv_sphere :radius 0.5)
           l (sop/with_attr a :P (exact (map (fn [(p : vec3)] (+ p [0.0 height 0.0])) (sop/attr a :P))))
           b (sop/transform l :translate [1 0 0])]
      b))
  (graph scene :context scene
    (let* [body (scene/geometry (ref g) :name "body")
           cam (scene/camera :name "cam" :eye [7.0 4.0 7.0] :target [0 0 0] :follow_viewport true)]
      (scene/root (scene/merge body cam) :width 960 :height 640))))"#;

type View = Vec<(String, String, Vec<(String, param::Value)>)>;

fn view(d: &document::T) -> View {
    d.scene.iter().map(|n| (n.label.clone(), n.kind.clone(), kg::fields(n).into_iter().map(|f| (f.name, f.current)).collect())).collect()
}

fn source(doc: &document::T) -> String {
    workspace_doc::to_text(&doc.workspace.ws).unwrap()
}

fn same_as_full(what: &str, doc: &document::T) {
    let full = lower(None, &ws_of_text(&source(doc)));
    assert!(view(doc) == view(&full) && doc.root == full.root, "{what}: differs from a full lowering");
}

fn parse1(text: &str) -> s::Syntax {
    s::parse(text).expect("parse").remove(0)
}

fn plan_key(doc: &document::T) -> Vec<(String, flow_check::workspace::Path, Vec<i64>, String)> {
    doc.workspace.lowered.plan.nodes.iter().map(|n| (n.kind.clone(), n.site.clone(), n.iter.clone(), flow_eval::structure(&flow_syntax::value::Value::Record(n.args.clone().into())))).collect()
}

fn fast_catalog() -> std::sync::Arc<Catalog> {
    kinds::shared(None).expect("catalog")
}

#[test]
fn fast_path_literal_scrub_equals_full_lowering() {
    // SEA reduced to a box (any chain through sop/transform or with_attr hangs flow_sop::lower::of_checked;
    // the faithful text is `fast_path_literal_scrub_with_closure` below)
    let text = r#"(workspace sea
  (graph g :context sop (let* [b (sop/box :size [1 1 1])] b))
  (graph scene :context scene
    (let* [body (scene/geometry (ref g) :name "body")
           cam (scene/camera :name "cam" :eye [7.0 4.0 7.0] :target [0 0 0] :follow_viewport true)]
      (scene/root (scene/merge body cam) :width 960 :height 640))))"#;
    let doc = lower(None, &ws_of_text(text));
    same_as_full("initial", &doc);
    // a literal scrub of a card
    let op = Op::SetArg { node: vec!["g".into(), "b".into()], key: ArgKey::Kw("size".into()), sub: vec![0], value: parse1("3") };
    let ws = workspace_doc::edit(&fast_catalog(), &doc.workspace.ws, &op).expect("edit");
    let scrubbed = lower(Some(&doc), &ws);
    same_as_full("literal scrub", &scrubbed);
    assert!(source(&scrubbed).contains("[3 1 1]"), "{}", source(&scrubbed));
}

fn sketch(file: &str) -> String {
    let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../sketches").join(file);
    std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("{}: {e}", path.display()))
}

fn scrubs(file: &str, steps: &[(flow_check::workspace::Path, &str, Vec<i64>, &str)]) {
    // Keep the same authored graph and scrub sites; large mesh/instance counts add no edit coverage.
    let text = sketch(file).replace("(rings : int 3)", "(rings : int 1)").replace("(moons : int 8)", "(moons : int 2)").replace("(side : int 1000)", "(side : int 8)");
    let mut doc = lower(None, &ws_of_text(&text));
    for (node, key, sub, value) in steps {
        let op = Op::SetArg { node: node.clone(), key: ArgKey::Kw((*key).to_owned()), sub: sub.clone(), value: parse1(value) };
        let ws = workspace_doc::edit(&fast_catalog(), &doc.workspace.ws, &op).expect("edit");
        let next = lower(Some(&doc), &ws);
        let full = lower(None, &ws_of_text(&source(&next)));
        let what = format!("{file} {key} {value}");
        assert!(plan_key(&next) == plan_key(&full), "{what}: plan differs from a full lowering");
        same_as_full(&what, &next);
        doc = next;
    }
}

fn names(v: &[&str]) -> flow_check::workspace::Path {
    v.iter().map(|x| (*x).into()).collect()
}

#[test]
fn fast_path_literal_scrub_with_closure() {
    let doc = lower(None, &ws_of_text(SEA));
    same_as_full("initial", &doc);
    let op = Op::SetArg { node: vec!["g".into(), "b".into()], key: ArgKey::Kw("translate".into()), sub: vec![0], value: parse1("3") };
    let ws = workspace_doc::edit(&fast_catalog(), &doc.workspace.ws, &op).expect("edit");
    same_as_full("literal scrub", &lower(Some(&doc), &ws));
}

#[test]
fn fast_path_inline_scrubs_gpu_sea() {
    let waves = names(&["sea", "waves"]);
    scrubs(
        "gpu_sea.rays",
        &[
            (waves.clone(), "seed", vec![], "9"),
            (waves.clone(), "octaves", vec![], "5"),
            (waves.clone(), "seed", vec![], "11"),
            (waves.clone(), "seed", vec![], "9"),
            // a literal inside a live argument
            (waves.clone(), "lacunarity", vec![1], "2.25"),
            (vec!["sea".into(), fe::nested_leaf("waves", &ArgKey::Pos(0)).expect("nested leaf").into()], "width", vec![], "7.5"),
        ],
    );
}

#[test]
fn fast_path_inline_scrubs_orrery() {
    let base = names(&["orrery", "base"]);
    let sun = names(&["orrery", "sun"]);
    scrubs(
        "ws_orrery.rays",
        &[
            (base.clone(), "amplitude", vec![], "0.07"),
            (sun.clone(), "segments", vec![], "18"),
            (base.clone(), "amplitude", vec![], "0.05"),
            (sun.clone(), "segments", vec![], "16"),
            (names(&["orrery", "glow"]), "color", vec![1, 1], "0.1"),
        ],
    );
}

#[test]
fn live_sop_argument_lowers() {
    let ws = ws_of_text("(workspace driven\n    (graph g :context sop (sop/box :size [(+ 1 t) 1 1]))\n    (graph scene :context scene (scene/geometry (ref g))))");
    lower(None, &ws);
}

#[test]
fn live_sop_arguments_lower_for_transform_grid_sin() {
    for body in [
        "(let* [b (sop/box)] (sop/transform b :shear_xy (sin t)))",
        "(sop/grid :size (+ 1 t))",
    ] {
        let ws = ws_of_text(&format!("(workspace live\n    (graph g :context sop {body})\n    (graph scene :context scene (scene/geometry (ref g))))"));
        if let Err(d) = lowering::of_workspace(&Options { factories: Some(factories()), ..Default::default() }, &ws) { panic!("{body}: {}", rays_diagnostic::to_string(&d)); }
    }
}

#[test]
fn volume_flow_map_and_spectral_controls_are_editable() {
    let ws = ws_of_text(r#"(workspace volume_detail
      (graph smoke :context sop
        (let* [d (sop/volume :field (fn [p] 0.5))
               f (sop/volume :field (fn [p] 0.0))
               mapped (sop/volume_flow_map d d :cycle 0.25)] mapped))
      (graph scene :context scene
        (let* [fog (scene/volume (ref smoke) :flow_phase (* t 3.0))] fog)))"#);
    let cat = catalog();
    let scope = flow_graph::projection::of_graph(&cat, &ws.checked, "smoke").unwrap();
    let card = scope.nodes.iter().find(|node| node.head == "sop/volume_flow_map").unwrap();
    assert_eq!(card.rows.iter().filter(|row| row.ty == Some(flow_syntax::ty::volume())).count(), 2);
    let scope = flow_graph::projection::of_graph(&cat, &ws.checked, "scene").unwrap();
    let card = scope.nodes.iter().find(|node| node.head == "scene/volume").unwrap();
    for field in ["spectral", "flow_per_sample"] {
        assert!(card.rows.iter().any(|row| row.key == ArgKey::Kw(field.into()) && row.ty == Some(flow_syntax::ty::Ty::Bool)));
    }
    let ops = [
        Op::Connect { node: names(&["smoke", "mapped"]), key: ArgKey::Pos(1), src: "f".into(), iter: false },
        Op::SetArg { node: names(&["smoke", "mapped"]), key: ArgKey::Kw("cycle".into()), sub: vec![], value: parse1("0.5") },
        Op::SetArg { node: names(&["scene", "fog"]), key: ArgKey::Kw("spectral".into()), sub: vec![], value: parse1("true") },
        Op::SetArg { node: names(&["scene", "fog"]), key: ArgKey::Kw("flow_per_sample".into()), sub: vec![], value: parse1("true") },
    ];
    let mut doc = lower(None, &ws);
    for op in ops {
        let ws = workspace_doc::edit(&cat, &doc.workspace.ws, &op).unwrap();
        doc = lower(Some(&doc), &ws);
    }
    let text = source(&doc);
    assert!(text.contains("sop/volume_flow_map d f :cycle 0.5"), "{text}");
    let scene = document::scene_graph(&doc);
    let id = crate::objects::ids("volume", &scene).next().unwrap();
    let medium = crate::objects::volume::to_medium(kg::find(&scene, id).unwrap()).unwrap();
    assert!(medium.spectral && medium.flow_per_sample);
    let (animated, errors) = lowering::resolve_scene(None, None, None, &doc, 0.25);
    assert!(errors.is_empty(), "{errors:?}");
    assert_eq!(crate::objects::volume::to_medium(kg::find(&animated, id).unwrap()).unwrap().flow_phase, 0.75);
}

#[test]
fn camera_pose_and_lens_project_edit_and_resolve_at_time() {
    let ws = ws_of_text(r#"(workspace camera_move
      (graph scene :context scene
        (let* [camera (scene/camera :name "main" :eye [0.5 0.2 2.8] :target [0 0 0]
                          :fov 0.75 :aperture 0.0)]
          (scene/root camera :camera camera))))"#);
    let cat = catalog();
    let scope = flow_graph::projection::of_graph(&cat, &ws.checked, "scene").unwrap();
    let card = scope.nodes.iter().find(|node| node.head == "scene/camera").unwrap();
    let mut doc = lower(None, &ws);
    for (field, expression) in [
        ("eye", "[(+ 0.5 t) 0.2 2.8]"),
        ("target", "[(* 2 t) 0 0]"),
        ("fov", "(- 0.75 (* 0.5 t))"),
        ("aperture", "(* 0.125 t)"),
    ] {
        let key = ArgKey::Kw(field.into());
        assert!(card.rows.iter().any(|row| row.key == key), "{field}");
        let ws = workspace_doc::edit(&cat, &doc.workspace.ws, &Op::SetArg {
            node: names(&["scene", "camera"]), key, sub: vec![], value: parse1(expression),
        }).unwrap();
        doc = lower(Some(&doc), &ws);
    }

    for time in [0.25, 0.75] {
        let (scene, errors) = lowering::resolve_scene(None, None, None, &doc, time);
        assert!(errors.is_empty(), "{errors:?}");
        let id = crate::objects::ids("camera", &scene).next().unwrap();
        let (camera, _) = crate::objects::camera::of_node(&kg::find(&scene, id).unwrap()).unwrap();
        use scene_core::camera;
        assert_eq!(camera::position(&camera), rays_math::vec3::create(0.5 + time, 0.2, 2.8));
        assert_eq!(camera::target(&camera), rays_math::vec3::create(2.0 * time, 0.0, 0.0));
        let camera::Projection::Perspective { fov_y, .. } = camera::projection(&camera) else {
            panic!("expected the authored perspective camera");
        };
        assert_eq!(fov_y, 0.75 - 0.5 * time);
        assert_eq!(camera::lens(&camera).aperture, 0.125 * time);
    }
}

#[test]
fn particle_sphere_radius_projects_and_edits() {
    let ws = ws_of_text(r#"(workspace beads
      (graph ink :context sop
        (let* [beads (sop/mesh :points (array/vec3 1 [0 0 0])
                         :vertex_points (array/int 0) :primitive_offsets (array/int 1)
                         :kinds (array/int 0) :sphere_radius 0.0026
                         :sphere_colors (array/vec3 1 [1 0.25 0.5]))]
          beads)))"#);
    let cat = catalog();
    let projection = flow_graph::projection::of_graph(&cat, &ws.checked, "ink").unwrap();
    let card = projection.nodes.iter().find(|node| node.head == "sop/mesh").unwrap();
    let key = ArgKey::Kw("sphere_radius".into());
    assert!(card.rows.iter().any(|row| row.key == key));
    assert!(card.rows.iter().any(|row| row.key == ArgKey::Kw("sphere_colors".into())));
    let doc = lower(None, &ws);
    let op = Op::SetArg { node: names(&["ink", "beads"]), key, sub: vec![], value: parse1("0.004") };
    let ws = workspace_doc::edit(&cat, &doc.workspace.ws, &op).unwrap();
    assert!(source(&lower(Some(&doc), &ws)).contains(":sphere_radius 0.004"));
    let key = ArgKey::Kw("sphere_radii".into());
    assert!(card.rows.iter().any(|row| row.key == key && row.socket));
    let op = Op::SetArg { node: names(&["ink", "beads"]), key, sub: vec![], value: parse1("(array/float 1 0.008)") };
    let ws = workspace_doc::edit(&cat, &doc.workspace.ws, &op).unwrap();
    assert!(source(&lower(Some(&doc), &ws)).contains(":sphere_radii (array/float 1 0.008)"));
}

#[test]
fn ink_particle_transport_projects_and_edits() {
    let ws = ws_of_text(r#"(workspace ink_particles
      (graph ink :context sop
        (let* [box (volume_shape [1 1 1] [0 0 0] [1 1 1])
               flow (sop/volume_pack (assoc box :velocity (array/vec3 1)))
               dye (sop/volume_pack (assoc box :dye (array/vec3 1 [1 2 3])))
               particles (sop/ink_particles flow dye :emit 16 :history 8)]
          particles)))"#);
    let cat = catalog();
    let projection = flow_graph::projection::of_graph(&cat, &ws.checked, "ink").unwrap();
    let card = projection.nodes.iter().find(|node| node.head == "sop/ink_particles").unwrap();
    let key = ArgKey::Kw("seed".into());
    assert!(card.rows.iter().any(|row| row.key == key));
    let doc = lower(None, &ws);
    let op = Op::SetArg { node: names(&["ink", "particles"]), key, sub: vec![], value: parse1("5") };
    let ws = workspace_doc::edit(&cat, &doc.workspace.ws, &op).unwrap();
    assert!(source(&lower(Some(&doc), &ws)).contains(":seed 5"));
}

#[test]
fn refined_ink_controls_are_editable() {
    let ws = ws_of_text(r#"(workspace refined_ink
      (graph dye :context sop
        (let* [flow (sop/volume_pack (assoc (volume_shape [2 2 2] [0 0 0] [1 1 1]) :velocity (array/vec3 8 [0.0 0.0 0.0])))
               dye (sop/volume_pack (assoc (volume_shape [4 4 4] [0 0 0] [1 1 1]) :dye (array/vec3 64 [0.0 0.0 0.0])))
               ink (sop/ink_solve_refined flow dye flow dye :dye_advection "limited")]
          ink)))"#);
    let cat = catalog();
    let scope = flow_graph::projection::of_graph(&cat, &ws.checked, "dye").unwrap();
    let card = scope.nodes.iter().find(|node| node.head == "sop/ink_solve_refined").unwrap();
    for field in ["detail_strength", "detail_scale", "detail_seed", "dye_advection"] {
        assert!(card.rows.iter().any(|row| row.key == ArgKey::Kw(field.into())), "{field}");
    }
    let mut doc = lower(None, &ws);
    for fields in [
        &[("detail_strength", "0.25"), ("detail_scale", "3.0"), ("detail_seed", "7"), ("dye_advection", r#""donor""#)][..],
        &[("detail_strength", "0.0"), ("dye_advection", r#""maccormack""#)][..],
    ] {
        for &(key, value) in fields {
            let op = Op::SetArg { node: names(&["dye", "ink"]), key: ArgKey::Kw(key.into()), sub: vec![], value: parse1(value) };
            let ws = workspace_doc::edit(&cat, &doc.workspace.ws, &op).unwrap();
            doc = lower(Some(&doc), &ws);
        }
        let text = source(&doc);
        for &(key, value) in fields {
            assert!(text.contains(&format!(":{key} {value}")), "{text}");
        }
    }
}

#[test]
fn scene_volume_lowers_with_medium_and_matches_manifest() {
    let text = r#"(workspace volume_scene
  (graph smoke :context sop (sop/volume :resolution [4 4 4] :field (fn [p] 0.5)))
  (graph scene :context scene
    (scene/merge
      (scene/volume (ref smoke) :name "plume" :translate [1 2 3]
        :absorption [0.1 0.2 0.3] :scattering [0.8 0.7 0.6]
        :phase 0.35 :emission [1.0 0.5 0.1] :density_scale 2.5 :steps 48 :interpolation "Cubic" :prefilter 1
        :dye1_absorption [0.5 1.5 2.5])
      (scene/camera :name "cam"))))"#;
    let ws = ws_of_text(text);
    let scope = flow_graph::projection::of_graph(&catalog(), &ws.checked, "scene").unwrap();
    let card = scope.nodes.iter().find(|node| node.head == "scene/volume").expect("volume card");
    assert!(card.rows.iter().any(|row| row.ty == Some(flow_syntax::ty::volume())), "volume input port");
    assert!(card.rows.iter().any(|row| row.key == flow_graph::flow_edit::ArgKey::Kw("interpolation".into())));
    let doc = lower(None, &ws);
    assert!(document::validate(&doc).is_ok(), "lowered volume workspace must validate");
    let scene = document::scene_graph(&doc);
    let vols: Vec<_> = crate::objects::ids("volume", &scene).collect();
    assert_eq!(vols.len(), 1);
    let node = kg::find(&scene, vols[0]).expect("volume node");
    assert_eq!(node.label, "plume");
    assert!(document::object_network(&doc, vols[0]).is_some(), "volume owns its sop network");
    assert_eq!(document::object_graph(&doc, vols[0]).as_deref(), Some("smoke"));
    let m = crate::objects::volume::to_medium(node).expect("medium");
    assert!(m.look.cubic_density);
    assert!(m.look.prefilter_density);
    assert!(card.rows.iter().any(|row| row.key == flow_graph::flow_edit::ArgKey::Kw("prefilter".into())));
    // each dye's colour is a vec3 keyword on the card, read into the medium in dye order
    assert!(card.rows.iter().any(|row| row.key == flow_graph::flow_edit::ArgKey::Kw("dye1_absorption".into())));
    assert_eq!(m.dye_absorption, [rays_math::vec3::zero(), rays_math::vec3::create(0.5, 1.5, 2.5), rays_math::vec3::zero()]);
    assert_eq!(m.absorption, rays_math::vec3::create(0.1, 0.2, 0.3));
    assert_eq!(m.scattering, rays_math::vec3::create(0.8, 0.7, 0.6));
    assert!((m.phase_g - 0.35).abs() < 1e-12);
    assert_eq!(m.emission.color, rays_math::vec3::create(1.0, 0.5, 0.1));
    assert!((m.emission.scale - 1.0).abs() < 1e-12);
    assert!((m.density_scale - 2.5).abs() < 1e-12);
    assert_eq!(m.steps, 48);
    assert_eq!(m.light_steps, scene_core::volume::DEFAULT_LIGHT_STEPS);
    let (edited, _, _) = crate::scene_sync::set_fields(None, &doc, document::Level::Scene, vols[0],
        &[("interpolation".into(), param::Value::Choice("Linear".into())),
          ("prefilter".into(), param::Value::Int(0))]).unwrap().unwrap();
    let edited_scene = document::scene_graph(&edited);
    let edited_id = crate::objects::ids("volume", &edited_scene).next().unwrap();
    let edited_look = crate::objects::volume::to_medium(kg::find(&edited_scene, edited_id).unwrap()).unwrap().look;
    assert!(!edited_look.cubic_density);
    assert!(!edited_look.prefilter_density);
    let world = crate::objects::world(&scene, vols[0]);
    let moved = rays_math::mat4::transform_point(&world, rays_math::vec3::zero());
    assert_eq!(moved, rays_math::vec3::create(1., 2., 3.));

    // Both scene add gestures produce typed scene cards, sharing the graph when it already exists.
    let mut added = crate::document_edit::syntax_batch(None, &doc, &crate::scene_sync::add_volume(&doc, None)).unwrap();
    let ops = crate::scene_sync::add_volume(&added, Some("smoke"));
    added = crate::document_edit::syntax_batch(None, &added, &ops).unwrap();
    let added_scene = document::scene_graph(&added);
    let graphs: Vec<_> = crate::objects::ids("volume", &added_scene).map(|id| document::object_graph(&added, id).unwrap()).collect();
    assert_eq!(graphs.iter().filter(|name| *name == "smoke").count(), 2);
    assert_eq!(graphs.len(), 3);
    let new_graph = graphs.iter().find(|name| *name != "smoke").unwrap();
    assert!(added.workspace.ws.checked.graphs.iter().any(|graph| graph.name == *new_graph && flow_syntax::ty::is_volume(graph.body.ty())));

    // Non-volume input to scene/volume is rejected during checking.
    let bad = r#"(workspace bad_vol
  (graph box1 :context sop (sop/box))
  (graph scene :context scene (scene/volume (ref box1))))"#;
    let err = workspace_doc::of_text(&TextOptions::default(), &catalog(), bad).err().expect("geometry must be rejected");
    assert!(err.iter().any(|d| d.code == "E_TYPE"), "expected E_TYPE, got: {err:?}");

    // Manifest entry matches descriptor_entry byte for byte.
    let desc = kinds::descriptors().into_iter().find(|d| d.qualified == "scene/volume").expect("scene/volume descriptor");
    let expected = flow_sop_catalog::manifest::descriptor_entry(None, &desc);
    let manifest = include_str!("../../flow_sop/flow_manifest.sexp");
    assert!(manifest.contains(&expected), "flow_manifest.sexp does not match scene/volume descriptor_entry:
{expected}");
}
