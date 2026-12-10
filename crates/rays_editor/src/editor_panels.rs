//! Panels: titles, the navigator's inputs, the focused leaf, layout gestures, docking, and the
//! clipboard commands.
use flow_syntax::symbol::Symbol;
use std::borrow::Cow;
use std::fmt::Write;
use std::rc::Rc;

use editor_core::panels::{self, Panel};
use editor_document::document::{self, Origin, T as Document};
use editor_document::kind_graph as kg;
use editor_document::layout_by_path::PathMap;
use editor_document::layout_edit as le;
use editor_document::workspace_doc;
use editor_document::{document_edit, objects, panel_kinds, preset};
use flow_graph::flow_edit::{self as fe, ArgKey, Op};
use flow_graph::projection as fproj;
use flow_syntax::{context, lisp, syntax as s, ty::Ty};
use param::Value;
use rays_graph::scope_state as scope;
use rays_shell::chrome::{self, Side};
use rays_shell::layout::{self, Leaf};
use sop::edit_graph::Factory;

use crate::bars;
use crate::editor_commands::{self, Action};
use crate::editor_inspect::{inspector_paths, scene};
use crate::editor_list::scene_rows;
use crate::editor_model::*;
use crate::editor_panes::{graph_name, graph_of_object, peek_target, route_in, shown_pane, graph_name_at};
use crate::editor_shell::{graph_leaves, layouts, panel_key, panel_state, shell_tree};
use crate::editor_status::level_name_at;
use crate::editor_add::add_target;
use crate::navigator;
use crate::selection;
use crate::text_pane;

/// A panel header's title: its type, and where a looped panel comes from (register E1).
pub fn panel_title(value: &ModelView<'_>, leaf: &Leaf) -> String {
    let mut title = String::new();
    write_panel_title(value, leaf, &mut title);
    title
}

pub fn write_panel_title(value: &ModelView<'_>, leaf: &Leaf, title: &mut String) {
    title.push_str(editor_core::panels::definition(&leaf.panel).menu_title);
    let graph_pane = || {
        if leaf.panel == Panel::Graph {
            let leaves = graph_leaves(value);
            let key = leaves.iter().find(|(_, path)| *path == leaf.path)
                .map_or_else(|| Cow::Owned(panel_key(&value.doc, &leaf.path)), |(key, _)| Cow::Borrowed(key));
            shown_pane(value, (&key, &leaf.path, &leaf.panel))
        } else {
            shown_pane(value, (&Vec::new(), &leaf.path, &leaf.panel))
        }
    };

    let add = |title: &mut String, subtitle: &str| {
        if !subtitle.is_empty() {
            title.push('\t');
            title.push_str(subtitle);
        }
    };
    match &leaf.panel {
        Panel::View(_) => {
            let scene_name = value.doc.workspace.ws.checked.graphs.iter().find(|g| g.context == context::scene()).map_or("", |g| g.name.as_str());
            let camera = value.doc.active_camera.and_then(|id| scene(value).iter().find(|node| node.id == id)).map_or("", |node| node.label.as_str());
            if scene_name.is_empty() {
                add(title, camera);
            } else {
                add(title, scene_name);
                if !camera.is_empty() {
                    let _ = write!(title, " / {camera}");
                }
            }
        }
        Panel::Graph => {
            let (pane, path) = graph_pane();
            let graph = graph_name_at(&value.doc, pane.at, pane.shown.as_deref(), path.as_deref().map(Vec::as_slice)).unwrap_or("");
            if !graph.is_empty() {
                if pane.route.is_empty() {
                    add(title, graph);
                } else {
                    title.push('\t');
                    let route = route_in(value, &pane, path.as_deref().map(Vec::as_slice));
                    for (i, part) in route.split('>').enumerate() {
                        if i > 0 { title.push_str(" / "); }
                        title.push_str(part.trim());
                    }
                }
                if let Some(graph) = value.doc.workspace.ws.checked.graphs.iter().find(|g| g.name == graph) {
                    let _ = write!(title, " / {}", context::name(graph.context));
                }
            }
        }
        Panel::List => {
            let (pane, _) = graph_pane();
            add(title, &level_name_at(value, pane.at));
        }
        Panel::Lisp if leaf.frame.2 >= 400 => {
            let (pane, path) = graph_pane();
            let graph = graph_name_at(&value.doc, pane.at, pane.shown.as_deref(), path.as_deref().map(Vec::as_slice)).unwrap_or("");
            if value.file.is_empty() {
                add(title, graph);
            } else {
                add(title, &value.file);
                if !graph.is_empty() {
                    let _ = write!(title, " / {graph}");
                }
            }
        }
        Panel::Inspector => {
            let (pane, path) = graph_pane();
            let graph = graph_name_at(&value.doc, pane.at, pane.shown.as_deref(), path.as_deref().map(Vec::as_slice)).unwrap_or("");
            if !graph.is_empty() {
                let paths = if pane.laid.is_none() { Vec::new() } else { inspector_paths(scope::selected(&pane.view).to_vec()) };
                if let [path] = paths.as_slice() {
                    let label = match pane.laid.as_deref().and_then(|k| fproj::find(&k.scope, path)) {
                        Some(n) => fproj::title(&n),
                        None => path.last().map_or_else(String::new, |last| {
                            let last = last.as_str();
                            last.strip_prefix(':').unwrap_or(last).to_owned()
                        }),
                    };
                    if leaf.frame.2 >= 340 {
                        add(title, graph);
                        let _ = write!(title, " / {label}");
                    } else {
                        add(title, &label);
                    }
                } else {
                    add(title, graph);
                }
            }
        }
        Panel::Outline if leaf.frame.2 >= 300 => add(title, &value.file),
        Panel::Spreadsheet => {
            let (pane, path) = graph_pane();
            add(title, graph_name_at(&value.doc, pane.at, pane.shown.as_deref(), path.as_deref().map(Vec::as_slice)).unwrap_or(""));
        }
        Panel::Timeline if value.steady >= 3 && value.last_dt > 0.0 => {
            let _ = write!(title, "\tfixed dt 1/{}", (1.0 / value.last_dt).round() as i64);
        }
        Panel::Timeline => add(title, "realtime"),
        _ => {}
    }
    if !value.workspace.restored {
        if let Some(Origin::Loop(from, _)) = value.doc.shell.as_ref().and_then(|shell| shell.origins.iter().find(|(p, _)| *p == leaf.path).map(|(_, origin)| origin)) {
            let _ = write!(title, " · from loop {}", document::describe(&value.doc.workspace.ws.source, from));
        }
    }
}

fn ty_text(ty: &Ty) -> Option<String> {
    match ty {
        Ty::Named(n) if n == "geometry" => Some("geometry".to_string()),
        Ty::Float => Some("float".to_string()),
        Ty::Int => Some("int".to_string()),
        Ty::Bool => Some("bool".to_string()),
        Ty::Vec3 => Some("vec3".to_string()),
        Ty::Text => Some("text".to_string()),
        Ty::Fn(_) => Some("fn".to_string()),
        Ty::List(inner) => ty_text(inner).map(|s| format!("(list {s})")),
        _ => None,
    }
}

fn find_ty(name: &str, sc: &fproj::Scope) -> Option<Ty> {
    if let Some(i) = sc.inputs.iter().find(|i| i.name == name) {
        return Some(i.ty.clone());
    }
    sc.nodes.iter().find_map(|n| if n.binds.iter().any(|b| b == name) { Some(n.ty.clone()) } else { n.zone.as_ref().and_then(|z| find_ty(name, &z.scope)) })
}

/// Make a reusable function from the selected nodes: the names they read from outside are typed
/// from the graph pane's projection, the context is the result's (a geometry is `sop`, anything
/// else `value`).
pub fn defn_change<'a>(value: &ModelView<'a>, paths: &[flow_check::workspace::Path]) -> Change {
    let ws = &value.doc.workspace.ws;
    let scope_opt = pane_laid(value).map(|k| k.scope.clone());
    match (fe::defn_draft(&ws.source, paths), scope_opt) {
        (Err(d), _) => Change::Declined(d.message),
        (Ok(_), None) => Change::Declined("Open a graph to make a function from its nodes".to_string()),
        (Ok(draft), Some(scope)) => {
            let typed: Vec<(String, Option<String>)> = draft.free.iter().map(|n| (n.clone(), find_ty(n, &scope).and_then(|t| ty_text(&t)))).collect();
            if let Some((n, _)) = typed.iter().find(|(_, t)| t.is_none()) {
                return Change::Declined(format!("The function reads {n}, whose type a function cannot take."));
            }
            let mut result_ty = None;
            for path in paths {
                if let Some(n) = fproj::find(&scope, path) {
                    result_ty = Some(n.ty);
                }
            }
            Change::SyntaxEdit(Op::MakeDefn {
                nodes: paths.to_vec(),
                name: draft.name,
                context: if result_ty == Some(flow_syntax::ty::geometry()) { "sop" } else { "value" }.to_string(),
                params: typed.into_iter().map(|(n, t)| (n, t.unwrap_or_default())).collect(),
            })
        }
    }
}

/// The Navigator: what it shows of the document (see `navigator`).
/// The scene's objects as the Outline lists them: the list panel's rows, with what each is and the
/// binding that places it.
pub fn outline_objects<'a>(value: &ModelView<'a>) -> Vec<navigator::Obj> {
    let document = scene(value);
    let selected: Vec<i64> = if pane_level(value) == document::Level::Scene { selection::selected_nodes(pane_selection(value)).to_vec() } else { Vec::new() };
    let rows: Vec<(i64, navigator::Obj)> = scene_rows(None, &document)
        .iter()
        .map(|row| {
            let node = kg::find(&document, row.id);
            let flag = |name: &str| node.as_ref().and_then(|n| if objects::has_flag(name, n) { Some(objects::flag(name, n)) } else { None });
            let lead = value.doc.active_camera == Some(row.id);
            // a light says its shape, the render camera that it is active
            let choice = node.as_ref().and_then(|n| {
                kg::fields(n).iter().find_map(|f| match (f.name.as_str(), &f.current) {
                    ("shape" | "type", Value::Choice(v)) => Some(v.to_lowercase()),
                    _ => None,
                })
            });
            let operation = node.as_ref().map(|n| n.kind.clone());
            let field = |name: &str| {
                node.as_ref().and_then(|n| {
                    kg::fields(n).iter().find_map(|f| match (f.name == name, &f.current) {
                        (true, Value::Float(v)) => Some(*v),
                        _ => None,
                    })
                })
            };
            // the sheet's words: a camera its focal length, a geometry object the graph it
            // references, the World a reference to its graph; a light its shape
            let (name, detail) = match operation.as_deref() {
                Some("camera") => (
                    row.label.clone(),
                    match field("fov") {
                        Some(fov) if fov > 0.0 && fov < std::f64::consts::PI => format!("{} mm", cfmt::f(12.0 / (fov / 2.0).tan(), 0)),
                        _ => row.detail.clone(),
                    },
                ),
                Some("geometry" | "volume") => (
                    row.label.clone(),
                    match graph_of_object(value, row.id) {
                        Some(graph) => format!("ref {graph}"),
                        None => row.detail.clone(),
                    },
                ),
                Some("world") => ("world".to_string(), format!("ref {}", row.label)),
                _ => (row.label.clone(), choice.unwrap_or_else(|| row.detail.clone())),
            };
            // the render camera's mark is its flag (the accent); the World renders while it is in
            // the scene; neither is a field a press can write
            let (inert, render) = match operation.as_deref() {
                Some("camera") => (true, Some(lead)),
                Some("world") => (true, Some(true)),
                _ => (false, flag("render")),
            };
            // the render camera has both flags, its visible one only showing
            let visible = match operation.as_deref() {
                Some("camera") => Some(true),
                _ => flag("visible"),
            };
            let rank = match operation.as_deref() {
                Some("camera") => 0,
                Some("light") => 1,
                Some("world") => 4,
                _ => 2,
            };
            let home = match value.doc.homes.objects.iter().find(|(id, _)| *id == row.id) {
                Some((_, document::Home::BoundAt(path))) => Some(path.clone()),
                _ => None,
            };
            (
                rank,
                navigator::Obj { depth: row.depth, letter: row.badge.0.clone(), name, detail, visible, render, lead, inert, chosen: selected.contains(&row.id), home },
            )
        })
        .collect();
    // the sheet's order: the camera, the lights, the geometry, the World; a nested scene keeps its tree
    if rows.iter().all(|(_, o)| o.depth == 0) {
        let mut rows = rows;
        rows.sort_by_key(|(rank, _)| *rank);
        rows.into_iter().map(|(_, o)| o).collect()
    } else {
        rows.into_iter().map(|(_, o)| o).collect()
    }
}

pub fn navigator_params<'a>(value: &ModelView<'a>) -> navigator::Params {
    make_navigator_params(value, graph_name(value).map(str::to_owned))
}

pub(crate) fn retained_navigator_params(value: &ModelView<'_>) -> Rc<navigator::Params> {
    struct Memo {
        doc: std::sync::Weak<Document>,
        laid: Option<std::rc::Weak<ScopeKey>>,
        probes: PathMap<i64>,
        objects: Vec<i64>,
        params: Rc<navigator::Params>,
    }
    // ponytail: the outline panes share the active graph. Keep one entry on this thread until
    // switching between editors is frequent enough to need one entry per editor.
    thread_local! { static LAST: std::cell::RefCell<Option<Memo>> = const { std::cell::RefCell::new(None) }; }
    let active = graph_name(value).map(str::to_owned);
    let laid = value.pane.laid.as_ref().map(Rc::downgrade);
    let objects = if pane_level(value) == document::Level::Scene {
        selection::selected_nodes(pane_selection(value))
    } else {
        &[]
    };
    LAST.with(|last| {
        let mut last = last.borrow_mut();
        let doc = std::sync::Arc::downgrade(value.doc);
        if let Some(memo) = &*last
            && memo.doc.ptr_eq(&doc)
            && match (&memo.laid, &laid) {
                (Some(a), Some(b)) => a.ptr_eq(b),
                (None, None) => true,
                _ => false,
            }
            && memo.probes == value.probes
            && memo.objects == objects
            && memo.params.active == active
            && memo.params.selected == pane_view(value).selected.as_slice()
        {
            return memo.params.clone();
        }
        let params = Rc::new(make_navigator_params(value, active));
        *last = Some(Memo { doc, laid, probes: value.probes.clone(), objects: objects.to_vec(), params: params.clone() });
        params
    })
}

fn make_navigator_params(value: &ModelView<'_>, active: Option<String>) -> navigator::Params {
    let ws = &value.doc.workspace.ws;
    let here = match (pane_laid(value), &active) {
        (Some(k), Some(name)) if k.graph == *name => Some(k),
        _ => None,
    };
    let evaluated = pane_laid(value).and_then(|k| k.evaluated.clone());
    let probes = value.probes.clone();
    navigator::Params {
        workspace: ws.checked.clone(),
        active,
        scope: here.map(|k| k.scope.clone()),
        records: here.and_then(|k| k.records.clone()),
        probes: Rc::new(move |p: &[Symbol]| probes.get(p).copied().unwrap_or(0)),
        selected: scope::selected(pane_view(value)).to_vec(),
        chips: evaluated.as_ref().map(|ev| navigator::chips(ev)).unwrap_or_default(),
        notes: evaluated.as_ref().map(|ev| navigator::notes(ev)).unwrap_or_default(),
        objects: outline_objects(value),
        root_detail: format!("{} spp", objects::root::render(&value.doc.root).max_spp),
        layouts: value.doc.shell.as_ref().and_then(|s| s.switch.as_ref()).map(|sw| (sw.layouts.iter().map(panels::summary).collect(), sw.active)),
    }
}

/// The leaf the graph pane in use draws in, when it is open.
pub fn graph_leaf<'a>(value: &'a ModelView<'a>, g: &'a layout::Geometry) -> Option<&'a Leaf> {
    if let Some(path) = crate::editor_shell::graph_path_known(value) {
        return g.leaves.iter().find(|l| l.path.as_slice() == path && l.panel == Panel::Graph && l.body.3 > 0);
    }
    let path = crate::editor_shell::graph_path(value)?;
    g.leaves.iter().find(|l| l.path == path && l.panel == Panel::Graph && l.body.3 > 0)
}

fn under(prefix: &[usize], path: &[usize]) -> bool {
    path.len() >= prefix.len() && prefix.iter().zip(path).all(|(a, b)| a == b)
}

fn shared(a: &[usize], b: &[usize]) -> i64 {
    a.iter().zip(b).take_while(|(x, y)| x == y).count() as i64
}

/// Chrome emits document edits; splitter drafts stay local until release. A refused structural
/// edit returns a notice and preserves the document.
/// The focused leaf: the one clicked when its kind is shown twice, else the first of its kind.
pub fn focused_leaf<'a>(g: &'a layout::Geometry, focus: &Panel, path: Option<&[usize]>) -> Option<&'a Leaf> {
    if let Some(leaf) = g.leaves.iter().find(|l| Some(l.path.as_slice()) == path && l.panel == *focus) {
        return Some(leaf);
    }
    // the tree changed under the focus: a split moves the leaf a level down (and a viewport's key
    // follows its path), a retype leaves another kind at the path.  The leaf of that kind under
    // the old path, else the leaf now at the path, else the first of the kind.
    let kind = |l: &Leaf| editor_commands::scope(&l.panel) == editor_commands::scope(focus);
    let first = |f: &dyn Fn(&Leaf) -> bool| g.leaves.iter().find(|l| f(l));
    path.and_then(|p| first(&|l| kind(l) && under(p, &l.path)))
        .or_else(|| first(&|l| Some(l.path.as_slice()) == path))
        .or_else(|| layout::find(g, focus))
        .or_else(|| first(&kind))
        // its panel was closed and no other is of its kind: the leaf that shares the most of its
        // path, the neighbour that took its place
        .or_else(|| {
            path.and_then(|p| {
                let mut best: Option<&Leaf> = None;
                for l in &g.leaves {
                    best = match best {
                        Some(b) if shared(p, &b.path) >= shared(p, &l.path) => Some(b),
                        _ => Some(l),
                    };
                }
                best
            })
        })
}

pub fn panel_kind(panel: &Panel) -> &'static str { editor_core::panels::definition(panel).id }

fn scene_name(value: &EditorModel) -> String {
    value.doc.workspace.ws.checked.graphs.iter().find(|g| g.context == context::scene()).map(|g| g.name.clone()).unwrap_or_else(|| "scene".to_string())
}

fn set_editor_graph(form: s::Syntax) -> Change {
    Change::SyntaxEdit(Op::SetGraph { name: "editor".to_string(), form })
}

/// / [ and / n: the layouts of the switch and the floating windows, each one edit of the editor
/// graph (written from the layout shown first, when the document has none).
pub fn layout_actions<'a>(value: &ModelView<'a>, workspace: &Shell, _leaf: Option<&Leaf>, actions: &[Action]) -> Vec<Change> {
    let graph = workspace_doc::editor_graph_ref(&value.doc.workspace.ws).map(|g| &g.name);
    let has_switch = value.doc.shell.as_ref().and_then(|s| s.switch.as_ref()).is_some();
    let edit = |make: &dyn Fn(String) -> le::Op| -> Vec<Change> {
        match graph {
            _ if workspace.restored => vec![Change::Declined("The default layout is showing. / z returns to the editor graph.".to_string())],
            Some(graph) => vec![Change::LayoutEdit(make(graph.clone()))],
            None => {
                let scene = scene_name(value);
                let (text, _) = bars::tree_text("editor", &scene, &shell_tree(value, workspace));
                match s::parse(&text) {
                    Ok(forms) if forms.len() == 1 => vec![set_editor_graph(forms[0].clone()), Change::LayoutEdit(make("editor".to_string()))],
                    _ => vec![Change::Declined("The layout could not be written as an editor graph.".to_string())],
                }
            }
        }
    };
    let window = |kind: &str| -> Vec<Change> {
        match panel_kinds::expr(&value.doc.workspace.ws.source, kind) {
            Ok(panel) => edit(&|graph| le::Op::LayoutWindow { graph, panel: panel.clone() }),
            Err(message) => vec![Change::Declined(message)],
        }
    };
    let mut out = Vec::new();
    for a in actions {
        out.extend(match a {
            Action::LayoutSwitch(index) if has_switch => edit(&|graph| le::Op::SetLayout { graph, index: *index }),
            Action::LayoutSwitch(index) => {
                // an older file: several editor graphs
                match layouts(value).get(*index as usize) {
                    Some((name, _)) => vec![Change::SelectLayout(name.clone())],
                    None => Vec::new(),
                }
            }
            Action::LayoutNew if !has_switch && !layouts(value).is_empty() => {
                // an older file with several editor graphs: they become the layouts of one switch first
                match graph {
                    Some(graph) => vec![Change::LayoutEdit(le::Op::MergeThenNew { graph: graph.clone() })],
                    None => Vec::new(),
                }
            }
            Action::LayoutNew => edit(&|graph| le::Op::LayoutNew { graph }),
            Action::LayoutRemove => edit(&|graph| le::Op::LayoutRemove { graph }),
            Action::WindowNew(panel) => window(panel_kind(panel)),
            Action::Peek => match peek_target(value) {
                Some(target) => window(&format!("graph:{target}")),
                None => vec![Change::Declined("Nothing selected to peek at".to_string())],
            },
            Action::ToggleInspector if !panels::each_leaf(&shell_tree(value, workspace), &mut |_, p| *p == Panel::Inspector) => {
                vec![Change::Notice("No inspector in this layout.".to_string())]
            }
            _ => Vec::new(),
        });
    }
    out
}

type Maker = Rc<dyn Fn(&flow_check::workspace::Path) -> le::Op>;

pub fn layout_intents(value: &ModelView<'_>, workspace: &Shell, intents: &[chrome::Intent]) -> (Shell, Vec<Change>) {
    let (workspace, changes) = layout_intents_cow(value, workspace, intents);
    (workspace.into_owned(), changes)
}

pub fn layout_intents_cow<'a>(value: &ModelView<'_>, workspace: &'a Shell, intents: &[chrome::Intent]) -> (Cow<'a, Shell>, Vec<Change>) {
    if intents.is_empty() {
        return (Cow::Borrowed(workspace), Vec::new());
    }
    let base = shell_tree(value, workspace);
    let editor = workspace_doc::editor_graph_ref(&value.doc.workspace.ws).map(|g| g.name.clone());
    let shell_doc = if workspace.restored { None } else { value.doc.shell.as_ref() };
    let edit = |path: &layout::Path, make: Maker| -> Vec<Change> {
        match (&editor, shell_doc) {
            (Some(graph), Some(s)) => match s.origins.iter().find(|(p, _)| p == path).map(|(_, o)| o) {
                Some(Origin::Bound(name)) => vec![Change::LayoutEdit(make(&vec![graph.clone().into(), name.clone().into()]))],
                Some(Origin::Inline(home, key)) => {
                    let make = make.clone();
                    vec![Change::LayoutInline { home: home.clone(), key: key.clone(), make: Rc::new(move |p: &flow_check::workspace::Path| make(p)) }]
                }
                Some(Origin::Loop(home, key)) => {
                    // a loop's panels are copies of its one template: retyping edits the template
                    match make(&Vec::new()) {
                        le::Op::SetPanelKind { panel, .. } => vec![Change::LayoutInline {
                            home: home.clone(),
                            key: key.clone(),
                            make: Rc::new(move |p: &flow_check::workspace::Path| {
                                let mut node = p.clone();
                                node.push("@result".into());
                                le::Op::SetPanelKind { node, panel: panel.clone() }
                            }),
                        }],
                        le::Op::SetLayoutSize { .. } => vec![Change::Declined(format!(
                            "This split is made by a loop in {}: edit the loop in the editor graph to resize it.",
                            document::describe(&value.doc.workspace.ws.source, home)
                        ))],
                        _ => vec![Change::Declined(format!(
                            "These panels are copies made by a loop in {}: retype them (/ l), or edit the loop in the editor graph.",
                            document::describe(&value.doc.workspace.ws.source, home)
                        ))],
                    }
                }
                None => vec![Change::Declined("This panel is not part of the editor graph's tree.".to_string())],
            },
            _ if workspace.restored => vec![Change::Declined("The default layout is showing. / z returns to the editor graph.".to_string())],
            _ => {
                // no editor graph: the layout shown is written as one first, then edited
                let scene = scene_name(value);
                let (text, name_of) = bars::tree_text("editor", &scene, &base);
                match (s::parse(&text), name_of(path)) {
                    (Ok(forms), Some(leaf)) if forms.len() == 1 => vec![set_editor_graph(forms[0].clone()), Change::LayoutEdit(make(&vec!["editor".into(), leaf.into()]))],
                    _ => vec![Change::Declined("This panel is not part of the layout.".to_string())],
                }
            }
        }
    };
    // a panel of `kind` for `make`: the form the editor's panel table writes, or why there is none
    let with_panel = |kind: &str, path: &layout::Path, make: Rc<dyn Fn(s::Syntax, &flow_check::workspace::Path) -> le::Op>| -> Vec<Change> {
        match panel_kinds::expr(&value.doc.workspace.ws.source, kind) {
            Ok(panel) => edit(path, Rc::new(move |node: &flow_check::workspace::Path| make(panel.clone(), node))),
            Err(message) => vec![Change::Declined(message)],
        }
    };
    let beside = |path: &layout::Path| -> &'static str {
        match panels::at_ref(path, &base) {
            Some(panels::Panels::Leaf(panel)) => panel_kinds::beside(panel_kind(panel)),
            _ => panel_kinds::beside(""),
        }
    };
    let save_state = |path: &layout::Path, state: panels::State| -> Vec<Change> {
        if workspace.restored {
            return vec![Change::Declined("The default layout is showing. / z returns to the editor graph.".to_string())];
        }
        let mut prefix = Vec::new();
        if editor.is_none() {
            let scene = scene_name(value);
            let (text, _) = bars::tree_text("editor", &scene, &base);
            if let Ok(forms) = s::parse(&text) {
                if forms.len() == 1 {
                    prefix.push(set_editor_graph(forms[0].clone()));
                }
            }
        }
        prefix.push(Change::PanelState(path.clone(), state));
        prefix
    };
    let mut updated: Option<Shell> = None;
    let mut changes: Vec<Change> = Vec::new();
    for intent in intents {
        match intent {
            chrome::Intent::Toggle(path) => {
                let state = panel_state(value, path);
                changes.extend(save_state(path, panels::State { collapsed: !state.collapsed, ..state }));
            }
            chrome::Intent::Window(path, window) => changes.extend(save_state(path, panels::State { window: *window, ..panel_state(value, path) })),
            chrome::Intent::WindowDrag(path, window, released) => {
                if *released {
                    updated.get_or_insert_with(|| workspace.clone()).window_live = None;
                    changes.extend(save_state(path, panels::State { window: Some(*window), ..panel_state(value, path) }));
                } else {
                    updated.get_or_insert_with(|| workspace.clone()).window_live = Some((path.clone(), *window));
                }
            }
            chrome::Intent::Dragging(..) | chrome::Intent::Crumb(..) => {}
            chrome::Intent::DockPanel(source, target, side) => changes.push(Change::DockPanels(source.clone(), target.clone(), *side)),
            chrome::Intent::Resize { node, size } => updated.get_or_insert_with(|| workspace.clone()).live = Some((node.clone(), *size)),
            chrome::Intent::Settled => {
                if updated.as_ref().unwrap_or(workspace).live.is_some() {
                    let next = updated.get_or_insert_with(|| workspace.clone());
                    if let Some((node, size)) = next.live.take() {
                        changes.extend(edit(&node, Rc::new(move |node: &flow_check::workspace::Path| le::Op::SetLayoutSize { node: node.clone(), size })));
                    }
                }
            }
            chrome::Intent::SplitPanel(path, axis) => {
                let axis = *axis;
                changes.extend(with_panel(beside(path), path, Rc::new(move |panel, node| le::Op::SplitPanel { node: node.clone(), axis, ratio: 0.5, panel })));
            }
            chrome::Intent::SplitPanelAt(path, axis, ratio, kind) => {
                let (axis, ratio) = (*axis, *ratio);
                changes.extend(with_panel(panel_kind(kind), path, Rc::new(move |panel, node| le::Op::SplitPanel { node: node.clone(), axis, ratio, panel })));
            }
            chrome::Intent::ClosePanel(path) => changes.extend(edit(path, Rc::new(|node: &flow_check::workspace::Path| le::Op::ClosePanel { node: node.clone() }))),
            chrome::Intent::FloatPanel(path) => {
                let st = panel_state(value, path);
                if st.window.is_some() {
                    changes.extend(save_state(path, panels::State { window: None, ..st }));
                } else {
                    let at: Vec<i64> = path.iter().map(|i| *i as i64).collect();
                    changes.extend(match &editor {
                        _ if workspace.restored => vec![Change::Declined("The default layout is showing. / z returns to the editor graph.".to_string())],
                        Some(graph) => vec![Change::LayoutEdit(le::Op::LayoutFloat { graph: graph.clone(), at })],
                        None => {
                            let scene = scene_name(value);
                            let (text, _) = bars::tree_text("editor", &scene, &base);
                            match s::parse(&text) {
                                Ok(forms) if forms.len() == 1 => vec![set_editor_graph(forms[0].clone()), Change::LayoutEdit(le::Op::LayoutFloat { graph: "editor".to_string(), at })],
                                _ => vec![Change::Declined("The layout could not be written as an editor graph.".to_string())],
                            }
                        }
                    });
                }
            }
            chrome::Intent::RetypePanel(path, kind) => {
                changes.extend(with_panel(panel_kind(kind), path, Rc::new(|panel, node| le::Op::SetPanelKind { node: node.clone(), panel })));
            }
        }
    }
    (updated.map_or(Cow::Borrowed(workspace), Cow::Owned), changes)
}

pub fn dock_panels(factories: &[Factory], doc: &Document, source: &layout::Path, target: &layout::Path, side: Side) -> Result<Document, String> {
    let states = &doc.workspace.ws.layout.panels;
    let source_key = panel_key(doc, source);
    let target_key = panel_key(doc, target);
    let saved = |key: &flow_check::workspace::Path| states.get(key).copied().unwrap_or_else(panels::default_state);
    let loop_message = "These panels are copies made by a loop: move their tile in the editor graph.";
    let (doc, node) = document_edit::panel_node(Some(factories), Some(loop_message), doc, source)?;
    let (doc, target_node) = document_edit::panel_node(Some(factories), Some(loop_message), &doc, target)?;
    let doc = document_edit::layout_op(Some(factories), &doc, &le::Op::DockPanel { node: node.clone(), target: target_node.clone(), side })?;
    let copy_pos = if matches!(side, Side::Left | Side::Top) { 3 } else { 2 };
    let copy: flow_check::workspace::Path = match fe::arg_text(&doc.workspace.ws.source, &target_node, &ArgKey::Pos(copy_pos)) {
        Some(e) => match &e.node {
            s::Node::Sym(name) => {
                let mut c = target_node.clone();
                c.pop();
                c.push(e.name(*name).into());
                c
            }
            _ => target_node.clone(),
        },
        None => target_node.clone(),
    };
    let (source_state, target_state) = (saved(&source_key), saved(&target_key));
    Ok(document_edit::layout_edit(&doc, &|layout| {
        let mut panels: PathMap<panels::State> = layout.panels.clone();
        panels.remove(&source_key);
        panels.remove(&target_key);
        panels.insert(node.clone(), panels::State { window: None, ..source_state });
        panels.insert(copy.clone(), target_state);
        let mut next = layout.clone();
        next.panels = panels;
        next
    }))
}

/// A pane's request applied to the open level's objects or layers: a parameter or name of one the
/// host made.  Text gestures (`Syntax_edit`) are applied to the whole document afterwards.
pub fn apply_change(state: (kg::T, Option<String>, param::Effects), c: &Change) -> (kg::T, Option<String>, param::Effects) {
    let (document, error, effects) = state;
    match c {
        Change::SetParameter { node, path, value } => match kg::set_fields(&document, *node, &[(path.clone(), value.clone())]) {
            Err(message) => (document, Some(message), effects),
            Ok((document, changed)) => (document, None, param::union_effects(effects, changed)),
        },
        Change::Rename { node, label } => match kg::find(&document, *node) {
            None => {
                let message = format!("no object #{node}");
                (document, Some(message), effects)
            }
            Some(_) => (
                kg::update(&document, *node, &|mut n| {
                    n.label = label.clone();
                    n
                }),
                None,
                effects,
            ),
        },
        _ => (document, error, effects),
    }
}

/// Command-C / X: the selected bindings as Lisp pairs ("name expr" per line) on the clipboard, the
/// text a let* vector or the Lisp pane takes.
pub fn copy_bindings(value: &EditorModel, paths: &[flow_check::workspace::Path]) -> Change {
    let ws = &value.doc.workspace.ws;
    let mut lines = Vec::new();
    for path in paths {
        if let Some((_, form)) = text_pane::binding(&ws.source, path) {
            let (text, _) = match lisp::print(&[form]) {
                Ok(printed) => printed,
                Err(error) => return Change::Declined(rays_diagnostic::to_string(&error)),
            };
            lines.push(format!("{} {}", path.last().map_or("", |name| name.as_str()), text.trim()));
        }
    }
    if lines.is_empty() {
        return Change::Declined("Nothing to copy".to_string());
    }
    let text = lines.join("\n");
    if let Err(error) = rays_diagnostic::check_source_len(text.len()) {
        return Change::Declined(rays_diagnostic::to_string(&error));
    }
    match rays::clipboard::set_text(&text) {
        Ok(()) => Change::Notice(format!("Copied {} binding{}", lines.len(), if lines.len() == 1 { "" } else { "s" })),
        Err(message) => Change::Declined(format!("Clipboard: {message}")),
    }
}

/// The palette's "Copy workspace as Lisp": the text Command-S writes, on the clipboard.
pub fn copy_workspace(value: &EditorModel) -> (NoticeKind, String) {
    match preset::text(&value.doc).and_then(|text| rays::clipboard::set_text(&text)) {
        Ok(()) => (NoticeKind::Info, "Copied the workspace as Lisp".to_string()),
        Err(message) => (NoticeKind::Refusal, format!("Clipboard: {message}")),
    }
}

/// Command-V: the clipboard's "name expr" pairs (or bare expressions, named by their head) become
/// `Add_node`s in the selected scope (`Text_pane::paste_ops`), one history entry.
pub fn paste_bindings<'a>(value: &ModelView<'a>) -> Vec<Change> {
    let Some((graph, _)) = add_target(value) else { return vec![Change::Declined("Open a graph to paste into".to_string())] };
    let text = match rays::clipboard::get_text() {
        Ok(text) => text,
        Err(message) => return vec![Change::Declined(format!("Clipboard: {message}"))],
    };
    let ws = &value.doc.workspace.ws;
    let selected = scope::selected(pane_view(value));
    let scope_path: flow_check::workspace::Path = match selected {
        [path] if path.len() >= 2 => path[..path.len() - 1].to_vec(),
        _ => vec![graph.clone().into()],
    };
    // one gesture: every binding lands or none does
    match text_pane::paste_ops(&ws.source, &graph, &scope_path, &text) {
        Err(message) => vec![Change::Declined(message)],
        Ok(ops) if ops.len() == 1 => vec![Change::SyntaxEdit(ops[0].clone())],
        Ok(ops) => vec![Change::SyntaxBatch("Paste".to_string(), ops)],
    }
}

/// The one node the inspector shows for the pane's selection, if exactly one (a test hook)
pub fn inspector_subject<'a>(value: &ModelView<'a>) -> Option<flow_check::workspace::Path> {
    if pane_laid(value).is_none() {
        return None;
    }
    let paths = inspector_paths(scope::selected(pane_view(value)).to_vec());
    if paths.len() == 1 { Some(paths[0].clone()) } else { None }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::cook;
    use crate::editor_host;
    use crate::editor_setup::{self, CreateOpts};
    use editor_document::workspace_doc::TextOptions;

    fn big_stack(body: fn()) {
        std::thread::Builder::new().stack_size(256 << 20).spawn(body).unwrap().join().unwrap();
    }

    fn model_of(text: &str) -> EditorModel {
        let catalog = editor_document::kinds::catalog(flow_sop::manifest::VERSION, &sop::nodes::factories()).expect("catalog");
        let ws = workspace_doc::of_text(&TextOptions::default(), &catalog, text).expect("workspace");
        let opts = CreateOpts {
            preferences: Some(std::env::temp_dir().join("rays-editor-test-no-preferences.rays").to_string_lossy().to_string()),
            presets: Some(std::env::temp_dir().join("rays-editor-test-presets").to_string_lossy().to_string()),
            ui_text_size: 11,
            await_: Some(true),
            ..CreateOpts::default()
        };
        editor_setup::create(opts, &ws, Rc::new(cook::prepare)).expect("model")
    }

    #[test]
    fn b7_toggle_while_restored_is_refused() {
        big_stack(|| {
            let mut value = model_of(
                r#"(workspace w
                    (graph g :context sop (sop/box))
                    (graph editor :context editor (ui/workspace (ui/graph "g"))))"#,
            );
            value.workspace.restored = true;
            let (_, changes) = layout_intents(&(&value).into(), &value.workspace, &[chrome::Intent::Toggle(vec![1, 0])]);
            assert!(
                !changes.iter().any(|c| matches!(c, Change::PanelState(..))),
                "B7: toggling while restored wrote PanelState"
            );
            assert!(
                changes.iter().any(|c| matches!(c, Change::Declined(m) if m.contains("default layout"))),
                "B7: toggling while restored did not decline with default-layout notice"
            );
            editor_host::close(&value);
        });
    }

    #[test]
    fn b10_resize_loop_split_gives_resize_message() {
        big_stack(|| {
            let value = model_of(
                r#"(workspace w
                    (graph g :context sop (sop/box))
                    (graph editor :context editor
                      (ui/workspace (ui/tile (for [i (range 2)] (ui/split_at "horizontal" 0.5 (ui/graph "g") (ui/inspector)))))))"#,
            );
            let shell = value.doc.shell.as_ref().expect("shell");
            let loop_split = shell
                .origins
                .iter()
                .find_map(|(path, o)| {
                    if matches!(o, Origin::Loop(..)) && matches!(panels::at_ref(path, &shell.tree), Some(panels::Panels::Split { .. })) {
                        Some(path.clone())
                    } else {
                        None
                    }
                })
                .expect("loop-made split path");
            let (_, changes) = layout_intents(
                &(&value).into(),
                &value.workspace,
                &[chrome::Intent::Resize { node: loop_split, size: panels::Size::Ratio(0.4) }, chrome::Intent::Settled],
            );
            let declined = changes.iter().find_map(|c| match c {
                Change::Declined(m) => Some(m.as_str()),
                _ => None,
            });
            let msg = declined.expect("B10: resizing loop-made split should be declined");
            assert!(
                !msg.contains("retype") && msg.contains("loop") && msg.contains("resize"),
                "B10: wrong refusal message for loop-made split resize: {msg}"
            );
            editor_host::close(&value);
        });
    }

    #[test]
    fn b13_toggle_inspector_without_inspector_shows_notice() {
        big_stack(|| {
            let value = model_of(
                r#"(workspace w
                    (graph g :context sop (sop/box))
                    (graph editor :context editor (ui/workspace (ui/graph "g"))))"#,
            );
            let changes = layout_actions(&(&value).into(), &value.workspace, None, &[Action::ToggleInspector]);
            assert!(
                changes.iter().any(|c| matches!(c, Change::Notice(m) | Change::Declined(m) if m.to_lowercase().contains("inspector"))),
                "B13: /i with no inspector should emit a notice"
            );
            editor_host::close(&value);
        });
    }

    #[test]
    fn b8_float_panel_intent_uses_layout_float_and_label() {
        big_stack(|| {
            let value = model_of(
                r#"(workspace w
                    (graph g :context sop (sop/box))
                    (graph editor :context editor
                      (let* [g1 (ui/graph "g") i1 (ui/inspector)]
                        (ui/workspace (ui/split_at "horizontal" 0.5 g1 i1)))))"#,
            );
            let (_, changes) = layout_intents(&(&value).into(), &value.workspace, &[chrome::Intent::FloatPanel(vec![0])]);
            assert_eq!(changes.len(), 1);
            assert!(matches!(&changes[0], Change::LayoutEdit(le::Op::LayoutFloat { graph, at }) if graph == "editor" && at == &vec![0]));
            assert_eq!(crate::editor_actions::intent_label(&changes[0]).as_deref(), Some("Float panel"));
            editor_host::close(&value);
        });
    }
}
