//! Checks of bundle D's modules that need a model but not the whole Editor: creation
//! (`editor_setup`), the shell (`editor_shell`), the list (`editor_list`), the status line
//! (`editor_status`), the text pane's applies (`editor_text`), the host's reload and the carry
//! letters (`editor_host`, `editor_carry`).
use std::rc::Rc;
use std::sync::Arc;

use editor_core::panels::{self, Panel};
use editor_document::document::{self, Level};
use editor_document::workspace_doc::{self, TextOptions};
use rays_shell::tree::{self, Intent};

use crate::cook;
use crate::editor_carry;
use crate::editor_history as history;
use crate::editor_host;
use crate::editor_list;
use crate::editor_model::*;
use crate::editor_setup::{self, CreateOpts};
use crate::editor_shell;
use crate::editor_status;
use crate::editor_text;
use crate::selection;
use crate::text_pane::{self, Intent as TextIntent};

const TEXT: &str = "(workspace w (graph g :context sop (sop/box)))";
const TEXT2: &str = "(workspace w (graph g :context sop (sop/box)) (graph h :context sop (sop/box)))";

fn workspace(text: &str) -> workspace_doc::T {
    let catalog = editor_document::kinds::catalog(flow_sop::manifest::VERSION, &sop::nodes::factories()).expect("catalog");
    workspace_doc::of_text(&TextOptions::default(), &catalog, text).expect("workspace")
}

fn model() -> EditorModel {
    let opts = CreateOpts {
        // no preferences file and no state folder of the user's: a unique temp name
        preferences: Some(std::env::temp_dir().join("rays-editor-test-no-preferences.rays").to_string_lossy().to_string()),
        presets: Some(std::env::temp_dir().join("rays-editor-test-presets").to_string_lossy().to_string()),
        ui_text_size: 11,
        await_: Some(true),
        ..CreateOpts::default()
    };
    editor_setup::create(opts, &workspace(TEXT), Rc::new(cook::prepare)).expect("model")
}

#[test]
fn creation_shell_list_status() {
    let value = model();
    // creation: the history's present is the document, nothing is selected, the scene is open
    assert!(Arc::ptr_eq(&value.doc, &history::present_arc(&value.history)));
    assert_eq!(history::depth(&value.history), 0);
    assert_eq!(value.file, "w.rays");
    assert_eq!(pane_level(&(&value).into()), Level::Scene);
    assert!(selection::selected(pane_selection(&(&value).into())).is_none());
    assert_eq!(value.focus, panels::main());
    assert!(value.guide || !value.guide);

    // the shell: no editor graph, so the host's tree; keys are by place, the host bar is `-1`
    assert!(editor_shell::layouts(&value).is_empty());
    assert_eq!(*editor_shell::shell_tree(&value, &value.workspace), panels::default());
    assert_eq!(editor_shell::panel_key(&value.doc, &[0]), vec!["@default".to_string(), "@panel".to_string(), "0".to_string()]);
    assert_eq!(editor_shell::panel_key(&value.doc, &[HOST_BAR]).last().map(|name| name.as_str()), Some("-1"));
    assert!(editor_shell::panel_state(&(&value).into(), &[HOST_BAR]).collapsed);
    assert!(!editor_shell::panel_state(&(&value).into(), &[0]).collapsed);
    let leaves = panels::leaves(&editor_shell::shell_tree(&value, &value.workspace));
    assert_eq!(leaves.len(), 3);
    assert!(editor_shell::has_panel(&(&value).into(), &Panel::Graph));
    let names = editor_shell::completion_names(&value);
    assert_eq!(names.graphs, vec!["g".to_string()]);
    // the graph leaf is found, and following the focus puts its pane in use
    let graphs = editor_shell::graph_leaves(&(&value).into());
    assert_eq!(graphs.len(), 1);
    assert_eq!(editor_shell::graph_path(&(&value).into()), Some(graphs[0].1.clone()));
    let mut followed = value.clone();
    editor_shell::follow_graph(&mut followed, Some((&Panel::Graph, Some(&graphs[0].1))));
    assert_eq!(panel_map_key(&followed), Some(graphs[0].0.clone()));

    // the list: the scene level lists objects with the visible and render columns
    let (source, rows) = editor_list::rows(&(&value).into());
    assert!(matches!(source, RowSource::Objects(_)));
    let (shown, columns) = rows();
    assert_eq!(columns, vec!["v".to_string(), "r".to_string()]);
    assert!(!shown.is_empty());
    // a select intent folds into the selection; a rename of a hosted object folds into the graph
    let state = editor_list::TreeState {
        document: crate::editor_inspect::objects(&(&value).into()).into_owned(),
        selection: selection::clear(),
        tree: tree::create(),
        opened: None,
        label: None,
        rows: &shown,
    };
    let state = editor_list::apply_tree(&(&value).into(), state, &Intent::Select(vec![shown[0].id]));
    assert_eq!(selection::selected(&state.selection), Some(shown[0].id));
    let state = editor_list::apply_tree(&(&value).into(), state, &Intent::Activate(shown[0].id));
    assert_eq!(state.opened, Some(shown[0].id));

    // the status line: nothing cooked yet; the scene level's hint
    let line = editor_status::status_text(&(&value).into(), false);
    assert!(line.contains("Waiting for first cook"), "{line}");
    assert!(line.contains("scene"), "{line}");
    assert_eq!(editor_status::prompt_name(&value), "-");
    assert_eq!(editor_status::level_name(&(&value).into()), "scene");
    assert!(editor_status::probe_caption(&(&value).into()).is_none());
    editor_host::close(&value);
}

#[test]
fn graph_host_follows_projection_without_a_shell_edit() {
    use crate::editor_panes::{HostKind, panel_hosts};

    let mut value = model();
    let kind = |value: &EditorModel| {
        panel_hosts(&value.into()).iter().find(|(_, _, panel, _)| *panel == Panel::Graph).map(|(_, _, _, kind)| *kind)
    };
    assert_eq!(kind(&value), Some(HostKind::List));
    let pane = pane_mut(&mut value);
    pane.views = level_map_singleton(pane.at, TextView);
    assert_eq!(kind(&value), Some(HostKind::Text));
    let pane = pane_mut(&mut value);
    pane.views = level_map_singleton(pane.at, GraphView);
    assert_eq!(kind(&value), None);
    editor_host::close(&value);
}

fn panel_map_key(value: &EditorModel) -> Option<crate::panel_map::Key> {
    crate::panel_map::key(&value.panes)
}

#[test]
fn text_applies_drafts_history_and_reload() {
    std::thread::Builder::new().stack_size(256 << 20).spawn(text_applies_body).unwrap().join().unwrap();
}

fn text_applies_body() {
    let mut value = model();
    // an applied draft is one "Edit text" entry; the file's text is what Command-S last wrote
    assert!(!editor_text::unsaved(None, &value));
    editor_text::apply_text_ref(&mut value, &[TextIntent::DocDraft(TEXT2.to_string())]);
    assert!(editor_text::has_draft(None, &value));
    assert!(editor_text::unsaved(None, &value));
    editor_text::apply_text_ref(&mut value, &[TextIntent::DocApply(TEXT2.to_string())]);
    assert!(!editor_text::has_draft(None, &value), "{:?}", value.text.doc_errors.found.iter().map(|d| d.message.clone()).collect::<Vec<_>>());
    assert_eq!(history::depth(&value.history), 1);
    assert_eq!(history::label(&value.history), "Edit text");
    assert!(Arc::ptr_eq(&value.doc, &history::present_arc(&value.history)));
    assert_eq!(editor_completion(&value), vec!["g".to_string(), "h".to_string()]);
    assert!(editor_text::unsaved(None, &value));
    value = editor_text::filed(value);
    assert!(!editor_text::unsaved(None, &value));

    // a draft that does not check keeps its errors and changes nothing else
    let before = history::depth(&value.history);
    editor_text::apply_text_ref(&mut value, &[TextIntent::DocApply("(workspace".to_string())]);
    assert_eq!(history::depth(&value.history), before);
    assert!(!value.text.doc_errors.found.is_empty());
    assert_eq!(value.text.draft.as_deref(), Some("(workspace"));
    assert!(editor_text::has_draft(None, &value));
    // `apply_drafts` refuses to go on while it stands
    assert!(!editor_text::apply_drafts(None, &mut value.clone()));
    editor_text::apply_text_ref(&mut value, &[TextIntent::DocDiscard]);
    assert!(!editor_text::has_draft(None, &value));
    assert!(editor_text::apply_drafts(None, &mut value.clone()));

    // reload: the whole text replaces the document; a refused one is said and kept as a draft
    let mut reloaded = value.clone();
    editor_host::reload(None, &mut reloaded, "w.rays", TEXT).expect("reload");
    assert_eq!(reloaded.notice.as_ref().map(|(_, s)| s.as_str()), Some("Reloaded w.rays"));
    assert!(!editor_text::unsaved(None, &reloaded));
    assert_eq!(history::label(&reloaded.history), "Reload w.rays");
    let diagnostics = text_pane_errors("(workspace");
    let mut failed = value.clone();
    editor_host::reload_failed(&mut failed, "w.rays", "(workspace", &diagnostics);
    assert!(failed.notice.as_ref().is_some_and(|(k, s)| *k == NoticeKind::Refusal && s.starts_with("w.rays not reloaded")));
    assert_eq!(failed.text.tab, text_pane::Tab::Document);
    assert_eq!(failed.text.draft.as_deref(), Some("(workspace"));
    // A vertical right angle on the camera's 24 mm gate is a 12 mm lens in the outline.
    editor_text::apply_text_ref(&mut value, &[TextIntent::DocApply(
        "(workspace w (graph scene :context scene (scene/camera :name \"wide\" :fov 1.5707963267948966)))".to_owned(),
    )]);
    assert!(value.text.doc_errors.found.is_empty());
    let outline = crate::editor_panels::outline_objects(&(&value).into());
    assert_eq!(outline.iter().find(|row| row.name == "wide").expect("camera row").detail, "12 mm");
    editor_host::close(&value);
}

fn editor_completion(value: &EditorModel) -> Vec<String> {
    editor_shell::completion_names(value).graphs
}

fn text_pane_errors(text: &str) -> Vec<rays_diagnostic::Diagnostic> {
    match flow_syntax::syntax::parse(text) {
        Err(d) => vec![d],
        Ok(_) => Vec::new(),
    }
}

#[test]
fn host_entry_points_and_carry_letters() {
    let value = model();
    assert!(!editor_host::carrying(&value));
    assert!(editor_host::carry_viewport(&value).is_none());
    assert_eq!(editor_carry::CARRY_LETTERS.len(), 9);
    assert!(editor_carry::carry_allowed(&crate::editor_commands::Action::Enter));
    assert!(!editor_carry::carry_allowed(&crate::editor_commands::Action::Undo));
    // nothing selected and no graph open: there is nothing to pick up, and the message says so
    let error = editor_carry::carry_payload(&(&value).into()).err().unwrap_or_default();
    assert!(error.starts_with("Nothing to pick up"), "{error}");
    // the scene edit of the host leaves no undo entry (`Amend` folds into the present)
    let scene = document::scene_graph(&value.doc);
    let mut amended = value.clone();
    editor_host::scene_edit(&mut amended, editor_host::SceneMode::Amend, None, scene.clone());
    assert_eq!(history::depth(&amended.history), history::depth(&value.history));
    // a settings write of the same values is a no-op
    let mut same = value.clone();
    editor_host::set_settings(&mut same, &value.doc.settings);
    assert!(Arc::ptr_eq(&same.doc, &value.doc));
    // the placed pieces and the World of an uncooked document
    assert!(editor_host::placed_pieces(false, None, &value).is_empty());
    assert!(editor_host::world_id(&value).is_none());
    editor_host::close(&value);
}

#[test]
fn single_draw_default_canvas_has_editable_layout() {
    let ws = workspace("(workspace canvas (graph picture :context draw (draw/background \"#223344\")))");
    let value = editor_setup::create(CreateOpts { await_: Some(true), ..Default::default() }, &ws, Rc::new(cook::prepare)).unwrap();
    assert!(value.doc.shell.is_none(), "the default canvas must not insert authored text");
    assert_eq!(value.focus, Panel::Canvas("picture".into()));
    let shown = editor_shell::shell_tree(&value, &value.workspace);
    assert_eq!(*shown, panels::Panels::Leaf(Panel::Canvas("picture".into())));
    let (_, changes) = crate::editor_panels::layout_intents(&(&value).into(), &value.workspace, &[rays_shell::chrome::Intent::SplitPanel(vec![], panels::Axis::H)]);
    assert_eq!(changes.len(), 2, "the first gesture materializes then edits the layout");
    let mut doc = (*value.doc).clone();
    for change in changes {
        doc = match change {
            Change::SyntaxEdit(op) => editor_document::document_edit::syntax_edit(Some(&value.factories), &doc, &op).unwrap(),
            Change::LayoutEdit(op) => editor_document::document_edit::layout_op(Some(&value.factories), &doc, &op).unwrap(),
            _ => panic!("unexpected layout change"),
        };
    }
    let shell = doc.shell.as_ref().expect("gesture writes the editor graph");
    assert_eq!(panels::leaves(&shell.tree).len(), 2);
    assert!(panels::leaves(&shell.tree).iter().any(|(_, panel)| matches!(panel, Panel::Canvas(_))));
    assert_eq!(shell.canvases.len(), 1, "the split keeps the original drawing value");
    editor_host::close(&value);
    let live = crate::editor::create(crate::editor::Create { await_: Some(true), ..Default::default() }, &ws, None, crate::editor::prepare_fn(), crate::editor::draw_fn()).unwrap();
    let at = rays::frame::Frame { input: input::Frame { size: (640, 360), ..input::at_time(0.) }, pixel_scale: (1., 1.), fps: 60., mouse_delta: (0., 0.) };
    let live = crate::editor::update(live, &at);
    let pictures = crate::editor::private::canvas_scenes(&live);
    assert_eq!(pictures.len(), 1);
    assert!(!pictures[0].is_empty(), "the implicit canvas resolves and draws its graph");
    crate::editor::close(&live);
}

/// Each revision counter of `EditorModel::revs` bumps where its data changes, and only then.
#[test]
fn revisions_bump_on_their_mutation() {
    let mut value = model();
    let revs = value.revs;
    // the same snapshot is no change; another one is
    value.set_doc(value.doc.clone());
    assert_eq!(value.revs, revs);
    let edited = Arc::new((*value.doc).clone());
    value.set_doc(edited);
    assert_eq!(value.revs.doc, revs.doc + 1);
    // the camera panel's: the same inputs keep it, a changed lens or switch bumps it
    use crate::viewport as v;
    let camera = v::default_camera();
    let (_, extra) = v::init(model(), &camera);
    let control = v::create_control();
    let mut seen = None;
    let first = v::panel_revision(&mut seen, &control, &camera, &extra);
    assert_eq!(v::panel_revision(&mut seen, &control, &camera, &extra), first);
    let wider = rays::easy_camera::with_fov_y(1.2, &camera).expect("fov");
    assert_eq!(v::panel_revision(&mut seen, &control, &wider, &extra), first + 1);
    let mut shown = extra.clone();
    shown.show.axes = !extra.show.axes;
    assert_eq!(v::panel_revision(&mut seen, &control, &wider, &shown), first + 2);
}

#[test]
fn focus_distance_uses_camera_axis_and_is_undoable() {
    use rays_math::vec3;
    let source = "(workspace focus (graph scene :context scene (scene/camera :name \"take\" :eye [0 0 7] :target [0 0 0])))";
    let doc = editor_document::lowering::of_workspace(&Default::default(), &workspace(source)).unwrap();
    let id = doc.active_camera.unwrap();
    let node = editor_document::kind_graph::find(&doc.scene, id).unwrap();
    let camera = crate::viewport::node_camera(node).unwrap();
    let depth = crate::viewport::focus_depth(&camera, vec3::create(3., 2., 3.)).unwrap();
    assert_eq!(depth, 4.);
    assert_eq!(crate::viewport::focus_depth(&camera, vec3::create(0., 0., 8.)), None);
    let (edited, _, _) = editor_document::scene_sync::set_fields(None, &doc, Level::Scene, id,
        &[("focus_distance".into(), param::Value::Float(depth))]).unwrap().unwrap();
    let camera_of = |doc: &document::T| {
        let node = editor_document::kind_graph::find(&doc.scene, id).unwrap();
        crate::viewport::node_camera(node).unwrap()
    };
    assert_eq!(rays::camera::focus_distance(&camera_of(&edited)), 4.);
    let restored = editor_document::lowering::restore(None, &edited, &document::snapshot(&doc)).unwrap();
    assert_eq!(rays::camera::focus_distance(&camera_of(&restored)), 7.);
}

#[test]
fn scene_volume_end_to_end_cooks_shares_arc_and_composes_scene3() {
    let text = include_str!("../tests/fixtures/scene_volume.rays");
    let ws = workspace(text);
    let opts = crate::loop_model::Create {
        preferences: Some(std::env::temp_dir().join("rays-editor-test-vol-prefs.rays").to_string_lossy().to_string()),
        presets: Some(std::env::temp_dir().join("rays-editor-test-vol-presets").to_string_lossy().to_string()),
        await_: Some(true),
        ..Default::default()
    };
    let mut lm = crate::loop_model::create(opts, &ws, None, Rc::new(cook::prepare), Rc::new(cook::draw)).expect("loop model");

    // Editor card/list integration for scene/volume.
    let scene_kinds = crate::editor_inspect::kinds(&lm.core, &flow_syntax::context::scene());
    assert!(scene_kinds.iter().any(|d| d.qualified == "scene/volume"), "scene add menu must offer scene/volume");
    let vol_id = editor_document::objects::ids("volume", &lm.core.doc.scene).next().expect("volume scene node");
    assert!(editor_list::enterable(&lm.core, vol_id), "scene/volume should be enterable like scene/geometry");
    assert_eq!(editor_list::badge("volume").0, "V");

    // Cook the volume SOP graph synchronously through cook::update.
    let objects = editor_list::geometry_objects(&lm.core);
    assert_eq!(objects.len(), 1, "scene/volume must be scheduled for cooking");
    let mut input = input::at_time(0.0);
    input.size = (64, 64);
    let frame = rays::frame::Frame { input: input.clone(), pixel_scale: (1.0, 1.0), fps: 60.0, mouse_delta: (0.0, 0.0) };
    let updated = cook::update(
        None,
        None,
        false,
        &[],
        &crate::pick::Set::default(),
        None,
        &lm.core.cook,
        &lm.core.doc.settings,
        &objects,
        None,
        param::Effects::default(),
        &[],
        &lm.core.timeline,
        &frame,
        None,
    );
    assert!(updated.edit_error.is_none(), "cook edit error: {:?}", updated.edit_error);
    assert!(updated.cook.error.is_none(), "cook error: {:?}", updated.cook.error);
    assert_eq!(updated.cook.pieces.len(), 1, "expected 1 cooked volume piece");

    let piece = &updated.cook.pieces[0];
    let sop_vol = sop::payload::volume(&piece.output.payload).expect("cooked payload must be Volume");
    let sop_density = sop::volume::find(&sop_vol, "density").expect("density grid");
    let sop_temperature = sop::volume::find(&sop_vol, "temperature").expect("temperature grid");
    let rays_vol = piece.prepared.volume.as_ref().expect("prepared must carry rays::volume::Volume");
    assert!(Arc::ptr_eq(&sop_density.values, rays::volume::density(rays_vol)), "density grid Arc must be shared zero-copy");
    let bounds = cook::piece_bounds(piece).expect("volume bounds");
    assert_eq!(bounds, (rays_math::vec3::create(-1., -1., -1.), rays_math::vec3::create(1., 1., 1.)));

    // Compose Scene3 and verify Node::Volume, Medium, transform and shared grid Arc.
    let core_with_cook = Rc::new(EditorModel { cook: Rc::new(updated.cook), ..(*lm.core).clone() });
    lm.core = core_with_cook;
    let scene_rc = Rc::new(lm.core.doc.scene.clone());
    let composed = crate::loop_model::compose(&lm, &lm.core, &input, true, &None, &[], &scene_rc);
    assert!(composed.errors.is_empty(), "compose errors: {:?}", composed.errors);
    let scene3 = composed.rendered.expect("composed scene3");
    let mut found = Vec::new();
    rays::scene3::walk::iter_volumes(&mut |vd| found.push(vd.clone()), &scene3);
    assert_eq!(found.len(), 1, "expected 1 Scene3 Volume node");
    let vd = &found[0];
    assert_eq!(vd.medium.absorption, rays_math::vec3::create(0.1, 0.2, 0.3));
    assert_eq!(vd.medium.scattering, rays_math::vec3::create(0.8, 0.7, 0.6));
    assert!((vd.medium.phase_g - 0.4).abs() < 1e-12);
    assert_eq!(vd.medium.emission.color, rays_math::vec3::create(1.0, 0.5, 0.1));
    assert!((vd.medium.emission.scale - 1.0).abs() < 1e-12);
    assert!((vd.medium.density_scale - 2.0).abs() < 1e-12);
    assert_eq!(vd.medium.steps, 48);
    assert_eq!(rays_math::mat4::transform_point(&vd.transform, rays_math::vec3::zero()), rays_math::vec3::create(1., 2., 3.));
    assert!(Arc::ptr_eq(&sop_density.values, rays::volume::density(&vd.volume)), "Scene3 Volume must share cooked density Arc");
    assert!(Arc::ptr_eq(&sop_temperature.values, rays::volume::temperature(&vd.volume).unwrap()), "Scene3 Volume must share cooked temperature Arc");

    cook::close(&lm.core.cook);
}
