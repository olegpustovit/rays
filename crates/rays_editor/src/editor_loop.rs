//! Coordinate editor frames and resource lifetime. Inspectors return Rc<dyn Any>; frame closures use the shared Ui. Retained source/term memory accounting updates when documents change and excludes other allocator/lowering owners.

use std::borrow::Cow;
use std::any::Any;
use std::cell::RefCell;
use std::rc::Rc;
use std::sync::Arc;

use editor_core::panels::Panel;
use editor_document::document::Level;
use editor_document::lowering;
use editor_document::workspace_doc;
use flow_graph::probe;
use flow_native::drawing;
use flow_native::live_frame;
use flow_native::workspace_gpu;
use flow_native::workspace_host;
use flow_native::workspace_images;
use flow_syntax::ty::{self, Ty};
use flow_syntax::value::Value as EValue;
use input::{Event, Key, MouseButton};
use crate::p64;
use pxui::ui::Ui;
use rays_shell::layout::Bounds;
use rays::frame;
use rays::image;
use rays::scene::{self, Node as scene_node};
use rays::sketch;
use rays_diagnostic::Diagnostic;
use sop::context::dependencies::{self as deps, Fact};

use crate::cook;
use crate::editor_commands::{self, Action};
use crate::editor_frame;
use crate::editor_history as history;
use crate::editor_host;
use crate::editor_inspect;
use crate::editor_list;
use crate::editor_model::{self as m, NoticeKind, Update, PanelResult};
use crate::editor_panes;
use crate::editor_shell;
use crate::editor_status;
use crate::editor_text;
use crate::loop_model::*;
use crate::loop_source::*;
use crate::loop_view::*;
use crate::source_file;
use crate::text_pane;
use crate::timeline;
use crate::viewport as V;
use crate::world_map::*;

type Nodes = Vec<scene_node>;

type MemoryDocument = (std::sync::Weak<editor_document::document::T>, (usize, usize));

thread_local! {
    static MEMORY_DOCUMENT: RefCell<MemoryDocument> = const { RefCell::new((std::sync::Weak::new(), (0, 0))) };
}

fn document_memory(value: &Arc<editor_document::document::T>) {
    MEMORY_DOCUMENT.with(|last| {
        let mut last = last.borrow_mut();
        let previous = last.0.upgrade();
        if previous.as_ref().is_some_and(|old| Arc::ptr_eq(old, value)) { return; }
        // Edits in the same workspace usually visit mostly the same allocations. Use the
        // previous counts to size the traversal buffers and still walk each new root.
        let capacity = previous.filter(|old| {
            Arc::ptr_eq(&old.workspace.ws.checked.defs, &value.workspace.ws.checked.defs)
        }).map_or((0, 0), |_| last.1);
        let (syntax, terms) = workspace_doc::memory_allocations(&value.workspace.ws, capacity);
        let counts = (syntax.len(), terms.len());
        // Each callback owns the immutable root whose allocations its cached identities describe.
        let syntax_document = value.clone();
        mem::root(&mem::document("editor.document.syntax"), Arc::new(move |visitor| {
            std::hint::black_box(&syntax_document);
            for &(address, bytes) in &syntax { visitor.allocation(address, bytes); }
        }));
        let term_document = value.clone();
        mem::root(&mem::document("editor.document.terms"), Arc::new(move |visitor| {
            std::hint::black_box(&term_document);
            for &(address, bytes) in &terms { visitor.allocation(address, bytes); }
        }));
        *last = (Arc::downgrade(value), counts);
    });
}

fn host_gpu(value: &LoopModel) -> workspace_gpu::WorkspaceGpu {
    value.host.borrow().gpu.clone()
}
fn host_images(value: &LoopModel) -> workspace_images::WorkspaceImages {
    value.host.borrow().images.clone()
}

/// The window's input as a canvas pane sees it: the pane's size, and the pointer and every pointer
/// event measured from the pane's corner, so a sketch's picking lands under the cursor.
pub fn pane_input(input: &input::Frame, (x, y, w, h): (i64, i64, i64, i64)) -> input::Frame {
    let local = |p: (f64, f64)| (p.0 - x as f64, p.1 - y as f64);
    let events = input.events.iter().map(|event| match event {
        Event::PointerMoved(p) => Event::PointerMoved(local(*p)),
        Event::PointerPressed(b, p) => Event::PointerPressed(*b, local(*p)),
        Event::PointerReleased(b, p) => Event::PointerReleased(*b, local(*p)),
        Event::FileDragMoved(p) => Event::FileDragMoved(local(*p)),
        other => other.clone(),
    }).collect();
    input::Frame { size: (w, h), pointer: local(input.pointer), events, ..input.clone() }
}

fn reads_care_about_time(reads: &[String]) -> bool {
    reads.iter().any(|r| {
        let r = r.as_str();
        r.contains("index") || r.contains("/dt") || r == "dt" || r == "time" || r.contains("pointer") || r.contains("key") || r.contains("step")
    })
}

/// Plan-level: any arg that reads index/dt/pointer (size-only frame reads do not count).
fn plan_cares_time(plan: &flow_eval::Plan) -> bool {
    plan.nodes.iter().any(|n| n.args.iter().any(|(_, v)| reads_care_about_time(&flow_eval::frame_reads(v))))
}

fn live_stamp_of(input: &input::Frame, cares_time: bool, state: &flow_eval::State) -> (i64, i64, u64, i64) {
    let epoch = flow_eval::state_epoch(state);
    if cares_time {
        (input.frame, input.tick, input.dt.to_bits(), epoch)
    } else {
        (0, 0, 0, epoch)
    }
}

/// each canvas panel's picture: reused while its plan, size and preview stand, else rendered
pub fn canvas_pictures(
    context_error: Option<String>,
    value: &LoopModel,
    mut pictures: Vec<(String, CanvasPicture)>,
    input: &input::Frame,
    raw_frame: &frame::Frame,
    core: &m::EditorModel,
    control: &V::Control,
) -> (Vec<(String, CanvasPicture)>, Option<String>, bool) {
    let mut error = context_error;
    let geometry = editor_shell::geometry(&core.into(), &core.workspace, raw_frame);
    if !geometry.leaves.iter().any(|leaf| matches!(&leaf.panel, Panel::Canvas(_))) {
        return (Vec::new(), error, !pictures.is_empty());
    }
    let mut written = 0;
    let mut changed = false;
    let images = host_images(value);
    let gpu_t = host_gpu(value);
    for leaf in &geometry.leaves {
        let key = match &leaf.panel {
            Panel::Canvas(key) => key,
            _ => continue,
        };
        let (x, y, w, h) = if !V::ui_visible(control) && core.focus == leaf.panel { (0, 0, raw_frame.input.size.0, raw_frame.input.size.1) } else { leaf.body };
        // a picture's frame is its pane: frame/width, frame/height and the pointer read the canvas, not the window
        let input = pane_input(input, (x, y, w, h));
        let lowered = &core.doc.workspace.lowered;
        let preview = core.canvas_viewed.clone();
        workspace_images::bind(&images, lowered);
        let index = pictures[written..].iter().position(|(k, _)| k == key);
        let prior = index.map(|i| pictures.remove(written + i));
        let (mut old_key, previous) = prior.map_or((None, None), |(key, picture)| (Some(key), Some(picture)));
        let mut publish = |picture, redrawn| {
            changed |= redrawn || index != Some(0);
            pictures.insert(written, (old_key.take().unwrap_or_else(|| key.clone()), picture));
            written += 1;
        };
        let pid = workspace_images::plan_id(&lowered.plan);
        let same_plan = previous.as_ref().is_some_and(|p| p.plan == pid);
        let dynamic = match &previous {
            _ if preview.is_some() => true,
            Some(picture) if same_plan && picture.preview == preview => picture.dynamic,
            _ => !lowered.states.is_empty() || lowered.plan.nodes.iter().any(|n| n.args.iter().any(|(_, v)| flow_eval::is_live(v) || flow_eval::frame_dependent(v))),
        };
        let cares_time = match &previous {
            Some(picture) if same_plan => picture.cares_time,
            _ => plan_cares_time(&lowered.plan),
        };
        let stamp = live_stamp_of(&input, cares_time, &core.cook.state);
        let blank = |previous: Option<CanvasPicture>| -> CanvasPicture {
            previous.unwrap_or(CanvasPicture {
                size: (w, h),
                dynamic,
                plan: pid,
                scene: Vec::new(),
                prepared: None,
                preview: preview.clone(),
                live_stamp: None,
                cares_time,
            })
        };
        // Frozen / static live inputs: keep the prior scene (no re-eval, no marks rebuild).
        if previous.as_ref().is_some_and(|p| {
            same_plan && p.size == (w, h) && p.preview == preview && p.live_stamp == Some(stamp) && p.prepared.is_some()
        }) {
            publish(previous.expect("previous"), false);
            continue;
        }
        // a canvas previewing an image node
        if let Some((pty, id)) = preview.clone().filter(|(pty, _)| *pty == ty::image()) {
            let result = workspace_images::image(None, true, &images, &core.cook.state, &input, &lowered.plan, &EValue::Deferred(pty, id));
            match result {
                Ok(img) => {
                    let (iw, ih) = image::dimensions(&img);
                    let scale = (w as f64 / iw as f64).min(h as f64 / ih as f64);
                    let mut scene_: Nodes = scene::rect((0, 0), w, h, Some(rays_math::color::black()), None).ok().into_iter().collect();
                    scene_.extend(scene::image(&img, (0, 0), Some(scale), None).ok());
                    publish(CanvasPicture {
                        size: (w, h),
                        dynamic,
                        plan: pid,
                        scene: scene_,
                        prepared: None,
                        preview: preview.clone(),
                        live_stamp: Some(stamp),
                        cares_time,
                    }, true);
                }
                Err(d) => {
                    publish(blank(previous), false);
                    error = Some(rays_diagnostic::to_string(&d));
                }
            }
            continue;
        }
        if same_plan && !dynamic && previous.as_ref().is_some_and(|p| p.size == (w, h) && p.preview == preview) {
            publish(previous.expect("previous"), false);
            continue;
        }
        let fast = lowering::fast(&core.doc);
        let prepared = match &previous {
            Some(CanvasPicture { prepared: Some(p), preview: held, .. }) if same_plan && *held == preview => Ok(p.clone()),
            _ => {
                let drawing_value = match &preview {
                    Some((t, id)) if *t == ty::drawing() => Some(EValue::Deferred(t.clone(), *id)),
                    _ => match &core.doc.shell {
                        Some(shell) => shell.canvases.iter().find(|(k, _)| k == key).map(|(_, v)| v.clone()),
                        None => lowered.plan.instances.iter().find(|instance| instance.default && instance.graph == *key).map(|instance| instance.result.clone()),
                    },
                };
                let Some(drawing_value) = drawing_value else {
                    changed |= previous.is_some();
                    continue;
                };
                drawing::prepare(
                    &drawing::PrepareOptions { gpu: Some(workspace_gpu::config(&gpu_t, fast)), profile: Some(lowered.profile.clone()), approx: None, states: lowered.states.clone() },
                    &lowered.plan,
                    &drawing_value,
                ).map(Rc::new)
            }
        };
        let mut rendered: Option<Result<(Rc<drawing::Prepared>, Nodes), Diagnostic>> = None;
        match prepared {
            Err(d) => rendered = Some(Err(d)),
            Ok(p) => {
                workspace_gpu::with_backend(&gpu_t, fast, &mut |gpu: &flow_ir::flow_ir::gpu::Config| {
                    let resolver = p.uses_images().then(|| {
                        let (images, state, live, plan, gpu) = (images.clone(), core.cook.state.clone(), input.clone(), p.plan().clone(), gpu.clone());
                        Rc::new(move |v: &EValue| workspace_images::image(Some(&gpu), true, &images, &state, &live, &plan, v)) as drawing::ImageResolver
                    });
                    let options = drawing::RenderOptions {
                        state: Some(core.cook.state.clone()),
                        image: resolver,
                        gpu: Some(workspace_gpu::marks(&gpu_t)),
                        resident: workspace_gpu::resident(gpu, &gpu_t),
                    };
                    rendered = Some(drawing::render_prepared(&p, &input, (w, h), &options).map(|scene_| (p.clone(), scene_)));
                });
            }
        }
        match rendered.expect("rendered") {
            Ok((prepared, scene_)) => {
                if let Some(old) = previous {
                    if old.prepared.as_ref().is_some_and(|prior| Rc::ptr_eq(prior, &prepared)) {
                        drawing::recycle_scene(&prepared, old.scene);
                    }
                }
                publish(CanvasPicture {
                    size: (w, h),
                    dynamic,
                    plan: pid,
                    scene: scene_,
                    prepared: Some(prepared),
                    preview: preview.clone(),
                    live_stamp: Some(stamp),
                    cares_time,
                }, true);
            }
            Err(d) => {
                // the last picture stays up, unless its mark sets bind GPU outputs this failed
                // render may already have replaced
                let reset = previous.as_ref().and_then(|p| p.prepared.as_deref()).is_some_and(drawing::borrows_gpu);
                let previous = previous.map(|mut p| {
                    if reset { p.scene.clear(); }
                    p
                });
                publish(blank(previous), reset);
                error = Some(rays_diagnostic::to_string(&d));
            }
        }
    }
    changed |= pictures.len() != written;
    pictures.truncate(written);
    (pictures, error, changed)
}

/// the images the selected nodes show are prepared before the frame; what failed is reported
pub fn preview_images(value: &LoopModel, frame_: &frame::Frame) -> Vec<String> {
    let lowered = &value.core.doc.workspace.lowered;
    let images = host_images(value);
    workspace_images::bind(&images, lowered);
    let gpu = workspace_gpu::config(&host_gpu(value), lowering::fast(&value.core.doc));
    // Lazy: isogrid pan/zoom often previews nothing — skip of_frame until a selected image needs it.
    let mut live: Option<input::Frame> = None;
    let mut errors: Vec<String> = Vec::new();
    let mut preview = |image: EValue| {
        let live = live.get_or_insert_with(|| {
            let mut f = input::at_time(0.0);
            live_frame::refresh(&mut f, frame_);
            f.t = timeline::time(&editor_list::timeline(&value.core));
            f
        });
        if let Err(diagnostic) = workspace_images::image(Some(&gpu), true, &images, &value.core.cook.state, live, &lowered.plan, &image) {
            errors.push(rays_diagnostic::to_string(&diagnostic));
        }
    };
    if let Some(laid) = m::pane_laid(&(&value.core).into()) {
        if let Some(records) = &laid.records {
            let chains = m::pane_view(&(&value.core).into()).chains.clone();
            for path in rays_graph::scope_state::selected(m::pane_view(&(&value.core).into())) {
                let probes: Vec<i64> = chains.get(path).cloned().unwrap_or_default().iter().map(|zone| value.core.probes.get(zone).copied().unwrap_or(0)).collect();
                let summary = records.borrow_mut().at(path, &probes);
                match summary {
                    Some(probe::Summary::Value(v @ EValue::Deferred(Ty::Named(_), _))) if matches!(&v, EValue::Deferred(Ty::Named(n), _) if n == "image") => preview(v),
                    Some(probe::Summary::Image(image)) => preview(EValue::Deferred(ty::image(), image.node)),
                    _ => {}
                }
            }
        }
    }
    errors
}

/// The World drag of one frame, from the view pane's capture signal (the one press/capture path:
/// press point, held modifiers, motion and release point arrive per frame, a press and a far jump in
/// one frame included). The operation is latched at the press; movement and the release position
/// are reduced before sealing its history. Updates the drag and returns the input
/// with the drag's pointer events taken out, the held modifiers at the end of the frame, and the
/// pane's press and release for the camera's pointer grab.
pub fn world_drag_frame<'a>(value: &mut LoopModel, before: (Level, bool, &[Key], &[(i64, (Panel, Option<rays_shell::layout::Path>))]), loaded: bool, actions: &[Action], sent: &'a frame::Frame, area: Bounds) -> (Cow<'a, frame::Frame>, Vec<Key>, (bool, bool)) {
    let (previous_level, previous_map, held_keys, pane_keys) = before;
    let seal = |core: &mut m::EditorModel| { if history::sealable(false, &core.history) { history::seal(false, &mut core.history); } };
    let world_drag = if loaded
        || m::pane_level(&(&value.core).into()) != previous_level
        || value.core.map_view != previous_map
        || actions.iter().any(|a| matches!(a, Action::Undo | Action::Redo | Action::HideUi))
    { None } else { value.world_drag.clone() };
    let mut modifiers = Vec::new();
    if sent.input.events.iter().any(|event| matches!(event, Event::PointerReleased(MouseButton::LeftButton, _))) {
        input::keys_before_into(held_keys, &sent.input.keys, &sent.input.events, &mut modifiers);
        for event in &sent.input.events {
            input::update_keys(&mut modifiers, event);
        }
    }
    let ui = value.core.ui.clone();
    let ui = ui.borrow();
    let view = pane_keys.iter().find_map(|(key, (panel, _))| if matches!(panel, Panel::View(_)) { ui.box_of_key(pxui::Key::Resolved(*key)) } else { None });
    let signal = view.as_ref().map(|b| ui.signal(b));
    let core = Rc::make_mut(&mut value.core);
    let (world_drag, engaged) = match (&signal, &view) {
        (Some(s), Some(box_)) => {
            let drag = match world_drag {
                None if s.pressed && s.button == Some(MouseButton::LeftButton.code() as u8) => match world_operation(core, area, p64(s.press_point), ui.press_keys(box_).contains(&Key::Shift.code())) {
                    Some(operation) => { seal(core); Some(self::WorldDrag { operation, point: p64(s.press_point), area }) },
                    None => None,
                },
                drag => drag,
            };
            match drag {
                Some(drag) if s.released => { move_world(core, &drag, p64(s.release_point)); seal(core); (None, true) },
                Some(drag) if s.held => { move_world(core, &drag, p64(s.pointer)); (Some(self::WorldDrag { point: p64(s.pointer), ..drag }), true) },
                Some(drag) => { move_world(core, &drag, p64(s.pointer)); seal(core); (None, true) },
                None => (None, false),
            }
        }
        _ => {
            let engaged = world_drag.is_some();
            if engaged { seal(core); }
            (None, engaged)
        }
    };
    value.world_drag = world_drag;
    // the drag's pointer events are the drag's: the camera and picking see a cancelled press
    let input = if !engaged {
        Cow::Borrowed(sent)
    } else {
        let mut routed = sent.clone();
        routed.input.events.retain(|e| !matches!(e, Event::PointerPressed(MouseButton::LeftButton, _) | Event::PointerMoved(_) | Event::PointerReleased(MouseButton::LeftButton, _)));
        routed.input.events.push(Event::PointerCancelled(MouseButton::LeftButton));
        routed.input.buttons.retain(|button| *button != MouseButton::LeftButton);
        routed.mouse_delta = (0., 0.);
        Cow::Owned(routed)
    };
    let grab = match &signal {
        Some(s) => (s.pressed && !engaged, s.released && !engaged),
        None => (false, false),
    };
    (input, modifiers, grab)
}

/// what the panes draw over the views: header tools, the gate where a film is not the whole pane,
/// the selected object box in the focused view, and the render clock
#[allow(clippy::too_many_arguments)]
pub fn with_view_overlays(value: &mut LoopModel, now: f64, extra: &V::Extra, viewing: &Option<String>, camera: &V::Camera, cameras: &[(String, V::Camera)], pending: bool, geometry: &rays_shell::layout::Geometry) {
    // Graph pan/zoom leaves viewport bodies and cameras still: skip rebuilding gates/traces/box.
    let fp = {
        use std::hash::{Hash, Hasher};
        let mut h = std::hash::DefaultHasher::new();
        let mut n = 0usize;
        for leaf in &geometry.leaves {
            if let Panel::View(key) = &leaf.panel {
                if editor_shell::panel_state(&(&value.core).into(), &leaf.path).collapsed { continue; }
                n += 1;
                key.hash(&mut h);
                leaf.body.hash(&mut h);
                // The film keeps its image identity as samples complete. Updating the readout
                // changes the scene so the window presents the new pixels.
                V::trace(extra, look_key_of(viewing, key)).hash(&mut h);
            }
        }
        n.hash(&mut h);
        viewing.hash(&mut h);
        pending.hash(&mut h);
        for c in std::iter::once(camera).chain(cameras.iter().map(|(_, c)| c)) {
            let (bits, follow, mode) = V::section_key(c, extra);
            bits.hash(&mut h);
            follow.hash(&mut h);
            std::mem::discriminant(&mode).hash(&mut h);
        }
        for (k, _) in cameras { k.hash(&mut h); }
        h.finish()
    };
    if value.view_overlay_fp == Some(fp) {
        return;
    }
    value.view_overlay_fp = Some(fp);
    let core = Rc::make_mut(&mut value.core);
    core.view_tools = V::header_tools(extra);
    let bodies: Vec<(&str, Bounds)> = geometry
        .leaves
        .iter()
        .filter_map(|leaf| match &leaf.panel {
            Panel::View(key) if !editor_shell::panel_state(&(&*core).into(), &leaf.path).collapsed => Some((key.as_str(), leaf.body)),
            _ => None,
        })
        .collect();
    // what the panes draw over a view: the gate where it is not the whole pane, and the selected
    // object's box in the focused view
    core.gates = bodies
        .iter()
        .filter_map(|(key, bounds)| {
            let film = V::film(extra, look_key_of(viewing, key), *bounds);
            if film == *bounds || *key == "@hidden" { None } else { Some(((*key).to_owned(), film)) }
        })
        .collect();
    core.selected_box = editor_list::selected_bounds(&(&*core).into()).and_then(|(world, box_, name)| {
        let key = focus_key_of(viewing);
        bodies.iter().find(|(k, _)| *k == key).and_then(|(_, bounds)| {
            let view_ = camera_for(viewing, camera, cameras, extra, pending, key);
            V::screen_box(&view_, V::film(extra, look_key_of(viewing, key), *bounds), &world, &box_).map(|rect| (key.to_owned(), rect, name))
        })
    });
    // the render clock: a restart of the samples starts it, reaching the cap stops it
    core.traces = bodies
        .iter()
        .filter_map(|(key, _)| {
            V::trace(extra, &look_key_of(viewing, key)).map(|(film, samples, cap, bounces)| {
                let (seconds, since) = match core.traces.iter().find(|(k, _)| k == key) {
                    Some((_, t)) if samples >= t.samples && t.film == film => (if t.samples >= cap { t.seconds } else { now - t.since }, t.since),
                    _ => (0., now),
                };
                ((*key).to_owned(), m::Trace { film, samples, cap, bounces, seconds, since })
            })
        })
        .collect();
}

/// The frame's clicks pick in the view, and a payload carried over a viewport finds its surface.
/// Updates the core and the press still waiting for its release.
#[allow(clippy::too_many_arguments)]
pub fn pick_in_views(value: &mut LoopModel, focused: &Focus, camera: &V::Camera, extra: &V::Extra, area: Bounds, modifiers: &[Key], input: &frame::Frame, raw_frame: &frame::Frame) -> Option<String> {
    let mut status = None;
    // A press and release within the drag threshold is a click: the view picks.
    let mut press = value.pick_press;
    let mut clicks: Vec<(f64, f64)> = Vec::new();
    for event in &input.input.events {
        match event {
            Event::PointerPressed(MouseButton::LeftButton, point) => press = Some(*point),
            Event::PointerReleased(MouseButton::LeftButton, (qx, qy)) => {
                match press {
                    Some((px, py)) if (qx - px).hypot(qy - py) < pxui::ui::DRAG_THRESHOLD as f64 => clicks.insert(0, (*qx, *qy)),
                    _ => {}
                }
                press = None;
            }
            Event::PointerCancelled(MouseButton::LeftButton) | Event::FocusLost => press = None,
            _ => {}
        }
    }
    let pending = value.pending_render.is_some();
    let core = Rc::make_mut(&mut value.core);
    if !core.map_view {
        for at in clicks.iter().rev() {
            let film = V::film(extra, &focus_key_of(&focused.viewing), area);
            let (x, y, w, h) = film;
            let inside = (x as f64..(x + w) as f64).contains(&at.0) && (y as f64..(y + h) as f64).contains(&at.1);
            if w <= 0 || h <= 0 || (value.focus_here.is_some() && !inside) {
                continue;
            }
            let view_ = camera_for(&focused.viewing, camera, &focused.cameras, extra, pending, &focus_key_of(&focused.viewing));
            if let Some((origin, direction)) = V::pick_ray(film, &view_, *at) {
                if let Some(id) = value.focus_here.take() {
                    let focused = editor_host::focus_here(focused.viewing.as_deref(), core, id, origin, direction);
                    status = Some(if focused { "Camera focus set".into() } else { "No focus surface under the pointer".into() });
                } else {
                    editor_host::pick(focused.viewing.as_deref(), modifiers.contains(&Key::Alt), core, origin, direction);
                }
            }
        }
    }
    // a payload carried over a viewport: the surface under the pointer is the place
    if let Some(key) = editor_host::carry_viewport(&core) {
        if !core.map_view {
            if let Some((_, bounds)) = editor_shell::view_bodies(&(&*core).into(), raw_frame).iter().find(|(k, _)| *k == key) {
                let film = V::film(extra, &look_key_of(&focused.viewing, &key), *bounds);
                let (_, _, w, h) = film;
                if w > 0 && h > 0 {
                    let view_ = camera_for(&focused.viewing, camera, &focused.cameras, extra, pending, &key);
                    if let Some((origin, direction)) = V::pick_ray(film, &view_, raw_frame.input.pointer) {
                        editor_host::carry_over_surface(Some(&key), core, origin, direction);
                    }
                }
            }
        }
    }
    value.pick_press = press;
    status
}

thread_local! {
    /// the images the frame's cook may ask the dimensions of; the probe records keep the closure
    /// past the frame, so it reads the images of the latest frame (never the model)
    static FRAME_IMAGES: RefCell<Option<workspace_images::WorkspaceImages>> = const { RefCell::new(None) };
}

fn image_metadata() -> flow_sop::lower::ImageMetadata {
    use std::sync::OnceLock;
    static META: OnceLock<flow_sop::lower::ImageMetadata> = OnceLock::new();
    META.get_or_init(|| {
        Arc::new(|plan, id| {
            FRAME_IMAGES.with(|f| {
                f.borrow()
                    .as_ref()
                    .and_then(|images| workspace_images::peek(images, plan, id))
                    .map(|i| image::dimensions(&i))
            })
        })
    })
    .clone()
}

fn error_status_of(value: &LoopModel, image_errors: &[String]) -> Option<String> {
    if !image_errors.is_empty() {
        Some(image_errors.join("; "))
    } else if value.memory_error.is_some() {
        value.memory_error.clone()
    } else if value.state_error.is_some() {
        value.state_error.clone()
    } else {
        match (&value.context_error, V::render_status(&value.extra)) {
            (Some(live), Some(renderer)) => Some(format!("{live}; {renderer}")),
            (Some(e), None) => Some(e.clone()),
            (None, Some(e)) => Some(e),
            (None, None) => None,
        }
    }
}


/// `revision`: what `inspector` shows, mixed into the camera panel's revision (the editor's loop builds
/// nothing of its own: `Some(0)`); a sketch's widgets with none are built every frame.

pub fn update_with(value: &mut LoopModel, frame_: &frame::Frame, inspector: &dyn Fn(&mut Ui) -> Rc<dyn Any>, revision: Option<u64>) -> Option<Rc<dyn Any>> {
    let drawn_before = value.drawn.clone();
    apply_follow_focus(value, frame_);
    let ui = value.core.ui.clone();
    let raw_frame = frame_;
    let (extra, frame) = V::begin_frame(&value.extra, frame_);
    let visible = V::ui_visible(&value.control);
    // Extra/Control/Camera clones are free on the warm path (Rc string fields).
    let panel_control = value.control.clone();
    let panel_camera = value.camera.clone();
    let panel_extra = extra.clone();
    let panel_rev = revision.map(|own| {
        use std::hash::{Hash, Hasher};
        let mut h = std::hash::DefaultHasher::new();
        (V::panel_revision(&mut value.panel_seen, &value.control, &value.camera, &extra), own).hash(&mut h);
        h.finish()
    });
    Rc::make_mut(&mut value.core).revs.panel = panel_rev;
    let camera_panel = move |ui: &mut Ui| -> PanelResult { Rc::new(V::panel(ui, &panel_control, &panel_camera, &panel_extra, inspector)) };
    // Retain the scene graph for the handles closure without cloning nodes every frame (hover was
    // paying ~12 kind_graph String allocs here). Keyed by document Arc identity.
    let handles_scene = {
        thread_local! {
            // ponytail: one-slot; a second concurrent editor would thrash — upgrade to weak map then.
            static SCENE: std::cell::RefCell<Option<(usize, std::rc::Rc<editor_document::kind_graph::T>)>> =
                const { std::cell::RefCell::new(None) };
        }
        let ptr = std::sync::Arc::as_ptr(&value.core.doc) as usize;
        SCENE.with(|slot| {
            let mut slot = slot.borrow_mut();
            if let Some((p, rc)) = slot.as_ref()
                && *p == ptr
            {
                return std::rc::Rc::clone(rc);
            }
            let rc = std::rc::Rc::new(editor_inspect::scene(&value.core).to_vec());
            *slot = Some((ptr, std::rc::Rc::clone(&rc)));
            rc
        })
    };
    let handles_view = view_camera(&value);
    let handles_extra = extra.clone();
    let handles_key = Rc::clone(&extra.key);
    let view_handles = move |ui: &mut Ui, selected: Option<&m::Picked>, space: rays_math::mat4::T, bounds: Bounds| {
        // a handle is where the picture shows its point: in the view's film, not its pane
        V::handles(ui, selected, handles_scene.as_ref(), &space, &handles_view, &handles_extra, V::film(&handles_extra, handles_key.as_ref(), bounds))
    };
    let before_level = m::pane_level(&(&value.core).into());
    let before_map = value.core.map_view;
    let before_keys = value.core.held_keys.clone();
    let before_panes = value.core.pane_keys.clone();
    let document = value.core.doc.clone();
    let lowered = &document.workspace.lowered;
    let image_errors = preview_images(&value, &frame);
    crate::editor_volume::prepare(&(&*value.core).into());
    let images = host_images(&value);
    FRAME_IMAGES.with(|f| *f.borrow_mut() = Some(images.clone()));
    let gpu_t = host_gpu(&value);
    let text_focus = ui.borrow().text_input_focused();
    let error_status = error_status_of(&value, &image_errors);
    let view_key = V::section_key(&value.camera, &value.extra);
    let view_state = match &value.view_state {
        Some((k, f)) if *k == view_key => f.clone(),
        _ => {
            let (camera, extra) = (value.camera.clone(), value.extra.clone());
            let f: Rc<dyn Fn(Option<&PanelResult>) -> flow_syntax::syntax::Syntax> = Rc::new(move |panel| match panel.and_then(|p| (**p).downcast_ref::<V::PanelOut>()) {
                Some(p) => V::section(&p.camera, &p.extra),
                None => V::section(&camera, &extra),
            });
            value.view_state = Some((view_key, f.clone()));
            f
        }
    };
    let host_events = workspace_host::take_events(&mut value.host.borrow_mut());
    let mut updated: Option<Update> = None;
    let mut host_events = Some(host_events);
    workspace_gpu::with_backend(&gpu_t, lowering::fast(&value.core.doc), &mut |gpu| {
        let metadata = image_metadata();
        flow_sop::lower::with_images(Some(gpu.clone()), Some(metadata), workspace_images::payload(&images), &mut || {
            let pump = || {
                workspace_gpu::pump(&gpu_t, false);
                workspace_gpu::wait(&gpu_t, 0.0005);
            };
            let image = |id: i64| workspace_images::peek(&images, &lowered.plan, id);
            updated = Some(editor_frame::update(
                Rc::make_mut(&mut value.core),
                visible,
                text_focus,
                &camera_panel,
                &view_handles,
                value.render_status.clone(),
                error_status.clone(),
                view_state.clone(),
                &frame,
                Some(gpu),
                Some(&image),
                host_events.take().unwrap_or_default(),
                Some(&pump),
            ));
        });
    });
    let mut update_ = updated.expect("update ran");
    open_dialog(value, &mut update_, &frame.input.events);
    open_import(value, &mut update_);
    reload_source(value, &mut update_, frame.input.t);
    let geometry = editor_shell::geometry(&(&value.core).into(), &value.core.workspace, &frame);
    let press = frame.input.events.iter().any(|e| matches!(e, Event::PointerPressed(..)));
    let active_view = editor_shell::active_view(&(&value.core).into(), &geometry);
    let focus_moved = active_view.is_some_and(|leaf| matches!(&leaf.panel, Panel::View(key) if value.viewing.as_ref() != Some(key)));
    let has_orphan = value.cameras.iter().any(|(key, _)| !geometry.leaves.iter().any(|leaf| matches!(&leaf.panel, Panel::View(k) if k == key)));
    let focused = if focus_moved || has_orphan {
        follow_focus_in(&value, &value.core, &geometry)
    } else {
        Focus {
            viewing: std::mem::take(&mut value.viewing),
            camera: value.camera.clone(),
            cameras: std::mem::take(&mut value.cameras),
        }
    };
    let panes = editor_shell::panes_in(&(&value.core).into(), &geometry);
    let panel_out: Option<Rc<V::PanelOut>> = update_.panel.take().and_then(|p| Rc::downcast::<V::PanelOut>(p).ok());
    let (control, camera, requests, extra, inspected) = match panel_out {
        Some(p) => {
            let camera = if press || focus_moved { focused.camera.clone() } else { p.camera.clone() };
            (p.control.clone(), camera, p.requests.clone(), p.extra.clone(), Some(p.inspected.clone()))
        }
        None => (value.control.clone(), focused.camera.clone(), Vec::new(), extra, None),
    };
    // a number of the camera panel dragged on its kept section: the camera follows by its patches
    let (control, camera) = match V::dragged(&control, &mut ui.borrow_mut(), &camera) {
        Some(dragged) => (V::Control { held: true, ..control }, dragged),
        None if control.held => (V::Control { held: false, ..control }, camera),
        None => (control, camera),
    };
    let (camera, extra) = match &update_.loaded_view {
        Some(json) => V::restore(&camera, &extra, json),
        None => (camera, extra),
    };
    let previous_camera = if update_.loaded_view.is_none() { focused.camera.clone() } else { camera.clone() };
    let mut control = control;
    let mut extra = extra;
    let mut render_status = value.render_status.clone();
    for a in &update_.actions {
        match a {
            Action::HideUi => control = V::toggle_ui(&control),
            Action::OpenCamera => control = V::open_camera(&control),
            Action::RenderCamera | Action::RenderAllCameras => {
                render_status = Some(match crate::editor_render_output::start(value, matches!(a, Action::RenderAllCameras), &control) {
                    Ok(()) => "Preparing camera render…".into(),
                    Err(message) => message,
                });
            }
            Action::FocusHere => {
                value.focus_here = editor_host::selected_camera(&value.core);
                render_status = Some(if value.focus_here.is_some() {
                    "Click a surface to set camera focus · Esc cancels".into()
                } else { "Choose a camera to focus".into() });
            }
            Action::RevealRender => {
                if let Some(path) = render_status.as_deref().and_then(|s| s.strip_prefix("Saved ")) {
                    if let Err(message) = crate::editor_render_output::reveal(path) {
                        render_status = Some(message);
                    }
                }
            }
            other => {
                let (e, notice) = V::apply_action(&camera, &extra, other);
                extra = e;
                if notice.is_some() {
                    render_status = notice;
                }
            }
        }
    }
    if control.output != value.control.output && !control.output.trim().is_empty() {
        if let Err(message) = crate::editor_setup::save_preference(&value.core.preferences, "render_output",
            flow_syntax::arena::Draft::Str(control.output.trim().as_bytes().to_vec()))
        {
            render_status = Some(format!("Could not save render folder: {message}"));
        }
    }
    if let Some(request) = requests.iter().find(|r| r.filename.is_none()) {
        render_status = Some(match crate::editor_render_output::start(value, request.all, &control) {
            Ok(()) => "Preparing camera render…".into(),
            Err(message) => message,
        });
    }
    V::on_doc(&document, Rc::make_mut(&mut value.core), &camera);
    control.has_camera = crate::editor_render_output::has_camera(&value.core.doc);
    // Command-S applies drafts before writing; rejected drafts keep the save waiting.
    let source = if !update_.actions.contains(&Action::SaveSource) {
        value.source.clone()
    } else if editor_text::apply_drafts(value.refused.as_deref(), Rc::make_mut(&mut value.core)) {
        save_source(Rc::make_mut(&mut value.core), value.source.clone(), &V::section(&camera, &extra))
    } else {
        Rc::make_mut(&mut value.core).notice = Some((NoticeKind::Refusal, "Not saved: the text pane's draft does not check \u{b7} fix or discard it, then save".to_string()));
        value.source.clone()
    };
    if source != value.source {
        value.held = None;
    }
    let area = if visible { panes.view } else { (0, 0, frame.input.size.0, frame.input.size.1) };
    let (input, modifiers, grab) = world_drag_frame(value, (before_level, before_map, &before_keys, &before_panes), update_.loaded_view.is_some(), &update_.actions, &update_.input, area);
    if value.focus_here.is_some() && raw_frame.input.events.iter().any(|e| matches!(e, Event::KeyPressed(Key::Escape))) {
        value.focus_here = None;
        render_status = None;
    }
    if update_.actions.contains(&Action::FocusHere) {
        value.pick_press = None;
    } else if let Some(status) = pick_in_views(value, &focused, &camera, &extra, area, &modifiers, &input, &raw_frame) {
        render_status = Some(status);
    }
    let (camera, extra) = if value.core.map_view { (camera, V::release(&extra)) } else { V::navigate(area, grab, &control, &camera, extra, &value.core, &input) };
    let (camera, render_status) = match &update_.framed {
        Some(Some((min, max))) => {
            let (_, _, w, h) = panes.view;
            if w > 0 && h > 0 { (V::frame_bounds(*min, *max, &camera), render_status) } else { (camera, render_status) }
        }
        Some(None) => (camera, Some("Nothing to frame: no cooked points".to_string())),
        None => (camera, render_status),
    };
    let stepped = update_.actions.iter().any(|a| matches!(a, Action::Undo | Action::Redo));
    let (camera, extra) = V::on_view(Rc::make_mut(&mut value.core), &previous_camera, &focus_key_of(&focused.viewing), camera, extra, stepped, !raw_frame.input.buttons.is_empty());
    let ends_pointer = |e: &Event| matches!(e, Event::PointerReleased(MouseButton::LeftButton, _) | Event::PointerCancelled(MouseButton::LeftButton) | Event::FocusLost);
    if !frame::mouse_down(MouseButton::LeftButton, &raw_frame) || frame::has_event(&ends_pointer, &raw_frame) || frame::has_event(&ends_pointer, &update_.input) {
        if history::sealable(true, &value.core.history) {
            history::seal(true, &mut Rc::make_mut(&mut value.core).history);
        }
    }
    crate::editor_reduce::recycle_view_input(update_.input);
    let live = value.world_drag.is_some() || timeline::mode(&editor_list::timeline(&value.core)) == timeline::Mode::Playing;
    let baked_from = bake_world(None, value.baked_from.as_ref(), &value.core, live);
    let baked = baked_from.as_ref().map(|(_, b)| b.clone());
    let new_views: Vec<(String, BakedPair)> = view_keys(&value.core)
        .into_iter()
        .filter_map(|key| {
            let previous = value.baked_views.iter().find(|(k, _)| *k == key).map(|(_, p)| p.clone());
            bake_world(Some(&editor_inspect::View::Only(key.clone())), previous.as_ref(), &value.core, live).map(|bake| (key, bake))
        })
        .collect();
    // the same bakes as last frame: nothing to recompose for
    let baked_views = if new_views.len() == value.baked_views.len() && new_views.iter().zip(&value.baked_views).all(|((k, (_, b)), (k2, (_, b2)))| k == k2 && Rc::ptr_eq(b, b2)) { value.baked_views.clone() } else { new_views };
    let timeline_ = editor_list::timeline(&value.core);
    let time = timeline::time(&timeline_);
    thread_local! {
        static LIVE_SCRATCH: std::cell::RefCell<input::Frame> = std::cell::RefCell::new(input::at_time(0.));
    }
    let (scene, canvases, context_error) = {
        let mut live_input = LIVE_SCRATCH.with(|slot| slot.replace(input::at_time(0.)));
        live_frame::copy_input(&mut live_input, &value.core.live_frame);
        live_input.t = time;
        live_input.frame = timeline::frame(&timeline_);
        let reuse = match &value.resolved {
            Some((doc, at, scene, error)) if same_context(doc, &value.core.doc) && !sop::context::input_changed(lowering::scene_reads(doc), at, &live_input) => Some((Rc::clone(scene), error.clone())),
            _ => None,
        };
        let (scene, scene_error) = match reuse {
            Some(r) => r,
            None => {
                let previous = match &value.resolved {
                    Some((doc, _, scene, _)) if same_context(doc, &value.core.doc) => Some(scene.as_ref()),
                    _ => None,
                };
                let (scene, errors) = lowering::resolve_scene(previous, Some(&value.core.cook.state), Some(&live_input), &value.core.doc, time);
                (Rc::new(scene), if errors.is_empty() { None } else { Some(errors.iter().map(rays_diagnostic::to_string).collect::<Vec<_>>().join("; ")) })
            }
        };
        let context_error = if image_errors.is_empty() { scene_error.clone() } else { Some(image_errors.join("; ")) };
        let prior_canvases = std::mem::take(&mut value.canvases);
        let (canvases, context_error, _canvases_changed) = canvas_pictures(context_error, &value, prior_canvases, &live_input, &raw_frame, &value.core, &control);
        // Exchange the snapshots so both buffers retain capacity for the next frame.
        match &mut value.resolved {
            Some((doc, at, sc, err)) => {
                *doc = value.core.doc.clone();
                std::mem::swap(at, &mut live_input);
                *sc = Rc::clone(&scene);
                *err = scene_error.clone();
            }
            None => {
                let at = std::mem::replace(&mut live_input, input::at_time(0.));
                value.resolved = Some((value.core.doc.clone(), at, Rc::clone(&scene), scene_error));
            }
        }
        LIVE_SCRATCH.with(|slot| slot.replace(live_input));
        (scene, canvases, context_error)
    };
    let live_input = &value.resolved.as_ref().expect("resolved").1;
    let composed_ = compose(&value, &value.core, live_input, update_.prepared_changed || update_.scene_changed || update_.effects.view || update_.effects.export, &baked, &baked_views, &scene);
    workspace_gpu::frame(&gpu_t, if composed_.drawn_changed { Some(display_keys(&composed_.drawn)) } else { None }.as_deref());
    let context_error = if composed_.errors.is_empty() { context_error } else { Some(composed_.errors.join("; ")) };
    let rendered = composed_.rendered.clone();
    let views = composed_.views.clone();
    let pending = value.pending_render.is_some();
    let focus = focus_key_of(&focused.viewing);
    let raster_warm = !extra.renderer.custom
        && extra.renderer_request.unwrap_or(extra.renderer.mode) == crate::editor_renderer::Mode::Raster;
    let render_views = if raster_warm || value.offline {
        Vec::new()
    } else {
        let bodies = if V::ui_visible(&control) {
            editor_shell::view_bodies_in(&(&value.core).into(), &geometry)
        } else {
            std::rc::Rc::new(vec![("@hidden".to_string(), (0, 0, raw_frame.input.size.0, raw_frame.input.size.1))])
        };
        let focused_rendered = focused_image_of(&focused.viewing, &views, &rendered);
        bodies
            .iter()
            .filter_map(|(key, bounds)| {
                let scene3 = if key == "@hidden" { focused_rendered.clone() } else { views.iter().find(|(k, _)| k == key).map(|(_, s)| s.clone()).or_else(|| rendered.clone()) };
                scene3.map(|scene3| {
                    let film = V::film(&extra, look_key_of(&focused.viewing, key), *bounds);
                    let cam = camera_for(&focused.viewing, &camera, &focused.cameras, &extra, pending, key);
                    (key.clone(), film, cam, scene3)
                })
            })
            .collect()
    };
    let extra = V::render(extra, raw_frame.pixel_scale, raw_frame.input.t, Some(focus), render_views);
    with_view_overlays(value, frame.input.t, &extra, &focused.viewing, &camera, &focused.cameras, pending, &geometry);
    let map = match (&baked, &value.map) {
        (Some(b), Some((source, image_))) if Rc::ptr_eq(b, source) || !value.core.map_view => Some((source.clone(), image_.clone())),
        (Some(b), previous) if value.core.map_view => {
            let (width, height, rgba) = map_rgba(b);
            match image::upload_rgba(previous.as_ref().map(|p| &p.1), width, height, &rgba) {
                Ok(img) => Some((b.clone(), img)),
                Err(_) => previous.clone(),
            }
        }
        (_, previous) => previous.clone(),
    };
    let pending_render = requests.iter().find(|r| r.filename.is_some()).cloned();
    let render_status = if pending_render.is_some() && rendered.is_none() { Some("Render unavailable until the first cook completes".to_string()) } else { render_status };
    value.camera = camera;
    value.cameras = focused.cameras;
    value.viewing = focused.viewing;
    value.control = control;
    value.rendered = rendered;
    value.views = views;
    value.drawn = composed_.drawn.clone();
    value.composed = Some(composition_key(&value.core, &scene));
    value.context_error = context_error;
    value.canvases = canvases;
    value.baked = baked;
    value.baked_from = baked_from;
    value.baked_views = baked_views;
    value.map = map;
    value.pending_render = pending_render;
    value.render_status = render_status;
    value.extra = extra;
    value.source = source;
    refresh_hidden(value, &raw_frame);
    {
        let live_input = &value.resolved.as_ref().expect("resolved").1;
        let workspace = &value.core.doc.workspace.ws;
        let lowered = &value.core.doc.workspace.lowered;
        let result = workspace_host::update(&mut value.host.borrow_mut(), &value.core.cook.state, live_input, &workspace, &lowered.plan);
        if let Err(diagnostic) = result {
            value.context_error = Some(rays_diagnostic::to_string(&diagnostic));
        }
    }
    let mut first_draws: Vec<rdk_core::geometry::T> = Vec::new();
    for (id, entry) in value.drawn.iter() {
        match drawn_before.get(id) {
            Some(known) if Rc::ptr_eq(&known.prepared, &entry.prepared) => {}
            _ if entry.prepared.volume.is_none() => first_draws.insert(0, entry.prepared.geometry.clone()),
            _ => {}
        }
    }
    value.presenting = match (first_draws.is_empty(), value.presenting.take()) {
        (true, None) => None,
        (true, Some((_, pending))) => Some(((value.core.clock)(), pending)),
        (false, _) => Some(((value.core.clock)(), first_draws)),
    };
    // a held button defers the write to its release: the synced write is tens of ms (F_FULLFSYNC)
    // and stuttered every orbit and slider drag at 2 Hz
    if frame.input.buttons.is_empty() { autosave(value, false, frame.input.t); }
    let mut picture = std::mem::take(&mut value.picture_scratch);
    compose_scene_into(value, raw_frame, &mut picture);
    std::mem::swap(&mut value.picture, &mut picture);
    picture.clear();
    value.picture_scratch = picture;
    value.picture_size = Some(raw_frame.input.size);
    inspected
}

pub fn compose_scene(value: &LoopModel, frame_: &frame::Frame) -> Nodes {
    let mut scene = Vec::new();
    compose_scene_into(value, frame_, &mut scene);
    scene
}

fn compose_scene_into(value: &LoopModel, frame_: &frame::Frame, out: &mut Nodes) {
    let pv = |key: &str, vp: Bounds, view_: &rays::camera::Camera, r: &rays::scene3::Scene3| paint_view(value, key, vp, view_, r);
    let guides = |bounds: Bounds| -> Option<rays::scene::Node> {
        if value.core.map_view {
            None
        } else {
            Some(V::guides(
                &editor_inspect::scene(&value.core),
                editor_list::selected_node(&(&value.core).into()).as_ref(),
                &editor_list::space(&(&value.core).into()),
                &view_camera(value),
                &value.extra,
                bounds,
                V::film(&value.extra, &focus_key(value), bounds),
            ))
        }
    };
    compose_view_into(
        value.map.as_ref().map(|(_, i)| i),
        &value.canvases,
        V::ui_visible(&value.control),
        value.background,
        value.rendered.as_ref(),
        focused_image(value).as_ref(),
        &value.views,
        &view_camera(value),
        &|key| camera_of(value, key),
        &pv,
        &guides,
        value.hidden_scene_cache.as_ref(),
        &value.core,
        frame_,
        out,
    );
}

/// An idle frame is not built: with no input, no cook and a clock nothing reads, a frame is the last
/// one again and its work is only allocation (Dear ImGui's bar: an idle frame never calls malloc).
///
/// What only time moves is either declared in `may_rest`, slow enough for one full frame every
/// `rest_seconds` (the status bar's fps), or runs at rest on its own period (the source file's poll,
/// autosave), waking the frame when it has something to show. The picture must also have stood still
/// for `rest_frames` full frames, which covers what no clause names: a visible clock moving is a
/// picture changing.
pub const REST_SECONDS: f64 = 1.;
pub const REST_FRAMES: i64 = 2;

pub fn same_input(a: &frame::Frame, b: &frame::Frame) -> bool {
    a.input.size == b.input.size && a.pixel_scale == b.pixel_scale && a.input.pointer == b.input.pointer && a.input.buttons == b.input.buttons && a.input.keys == b.input.keys
}

/// a playing clock moves nothing unless a graph, the scene, the plan or a World reads it
pub fn reads_clock(value: &LoopModel) -> bool {
    let moves = |dependencies: deps::T| [Fact::Time, Fact::Frame, Fact::Step, Fact::Input].iter().any(|fact| deps::mem(*fact, dependencies));
    let core = &value.core;
    let lowered = &core.doc.workspace.lowered;
    value.baked.is_some()
        || !value.baked_views.is_empty()
        || moves(cook::dependencies(&core.cook))
        || moves(lowering::scene_reads(&core.doc))
        || !lowered.states.is_empty()
        || lowered.plan.nodes.iter().any(|n| n.args.iter().any(|(_, v)| flow_eval::frame_dependent(v)))
}

pub fn may_rest(value: &LoopModel, frame_: &frame::Frame) -> bool {
    let core = &value.core;
    // Deferred UI repaint (caret blink) and a static command HUD are fine: `rests` still
    // refuses to skip while `wants_frame` is due, and `layer::same` resets still when the HUD
    // text or chrome actually changes. Requiring hud.is_none() kept post-click idles hot.
    // A playing timeline that reads the clock still rests when dt is 0 (frozen harness) or when
    // every canvas only reads size (static source with width/height): the picture cannot move.
    // Justified by `test_timeline::playing_dt_advances_frame_index_dt_zero_does_not`: timeline
    // advances only when Playing && dt>0, so dt==0 is semantically identical to a paused clock.
    // If frame/index ever advanced at dt==0, this arm would be wrong — narrow it then.
    let clock_idle = frame_.input.dt == 0.0
        || timeline::mode(&editor_list::timeline(core)) != timeline::Mode::Playing
        || !reads_clock(value)
        || (!value.canvases.is_empty() && value.canvases.iter().all(|(_, p)| !p.cares_time));
    frame_.input.events.is_empty()
        && value.world_drag.is_none()
        && value.pending_render.is_none()
        && core.carry.is_none()
        && core.queued.is_empty()
        && (core.notice.is_none() || frame_.input.t - core.notice_at >= 3.)
        && core.traces.iter().all(|(_, t)| t.samples >= t.cap)
        && value.extra.renderer.slots.iter().all(|slot| slot.step == 1 && slot.tracer.as_ref().is_none_or(|t| {
            let t = t.borrow();
            t.building.is_none() && t.queued_mesh.is_none()
        }))
        && cook::at_rest(&core.cook)
        && clock_idle
}

pub fn settle(before_rest: &Option<Rest>, value: &mut LoopModel, frame_: &frame::Frame) {
    if !may_rest(&value, frame_) {
        value.rest = None;
        return;
    }
    let picture = Rc::new(compose_scene(&value, frame_));
    let still = match before_rest {
        Some(rest) if same_input(&rest.shown, frame_) && scene::layer::same(&rest.picture, &picture) => rest.still + 1,
        _ => 0,
    };
    value.rest = Some(Rest { picture, still, shown: frame_.clone() });
}

pub fn rests(value: &LoopModel, frame_: &frame::Frame) -> bool {
    match &value.rest {
        Some(rest_)
            if rest_.still >= REST_FRAMES
                && !rays_shell::host::wants_frame(&value.core.ui.borrow(), &frame_.input.events, frame_.input.t)
                && same_input(&rest_.shown, frame_)
                && frame_.input.t >= rest_.shown.input.t
                && frame_.input.t - rest_.shown.input.t < REST_SECONDS =>
        {
            true
        }
        _ => false,
    }
}

/// the poll a full frame would make; a change leaves it unmade, for that frame to make and act on
pub fn source_at_rest(value: &mut LoopModel, now: f64) -> bool {
    match value.source.clone() {
        None => true,
        Some(previous) => match source_file::poll(now, &previous) {
            (file, None) if file.error == previous.error => {
                if file != previous { value.source = Some(file); }
                true
            }
            _ => false,
        },
    }
}

pub fn update(value: &mut LoopModel, frame_: &frame::Frame) {
    if let Some(job) = &value.render_output
        && let Some((done, status)) = job.poll()
    {
        value.render_status = Some(status);
        if done {
            value.render_output = None;
        }
        value.picture_size = None;
        value.rest = None;
    }
    // REST_SECONDS expiry alone must not rebuild: sliding the rest window keeps idle at 0 allocs
    // while still allowing wants_frame / input / picture changes to wake (status fps stays from the
    // last full frame until something else asks for one).
    let slide_rest = value.rest.as_ref().is_some_and(|rest| {
        rest.still >= REST_FRAMES
            && !rays_shell::host::wants_frame(&value.core.ui.borrow(), &frame_.input.events, frame_.input.t)
            && same_input(&rest.shown, frame_)
    }) && source_at_rest(value, frame_.input.t);
    if slide_rest {
        if let Some(rest) = &mut value.rest {
            if frame_.input.t >= rest.shown.input.t && frame_.input.t - rest.shown.input.t >= REST_SECONDS {
                rest.shown.input.t = frame_.input.t;
                rest.shown.input.frame = frame_.input.frame;
                rest.shown.input.tick = frame_.input.tick;
            }
        }
        let before_error = value.state_error.clone();
        autosave(value, false, frame_.input.t);
        let timeline = editor_list::timeline(&value.core);
        let (moved, _) = timeline::update(&timeline, frame_);
        if moved != timeline { Rc::make_mut(&mut value.core).timeline = moved; }
        if value.state_error != before_error { value.rest = None; }
        return;
    }
    if !rests(value, frame_) || !source_at_rest(value, frame_.input.t) {
        // settle replaces it; the frame never reads it, so it is moved, not copied
        let before = value.rest.take();
        update_with(value, frame_, &|_ui| Rc::new(()), Some(0));
        settle(&before, value, frame_);
    } else {
        let before_error = value.state_error.clone();
        autosave(value, false, frame_.input.t);
        // An unread clock still runs, for whatever comes to read it.
        let timeline = editor_list::timeline(&value.core);
        let (moved, _) = timeline::update(&timeline, frame_);
        if moved != timeline { Rc::make_mut(&mut value.core).timeline = moved; }
        if value.state_error != before_error { value.rest = None; }
    }
}

/// One frame boundary of the budget (the retreat's order is `Mem::retreat`'s). Nothing an editor's
/// renderer keeps counts as a plan nothing shows: a tracer no drawn view wants is destroyed when the
/// frame is rendered, so past the caches only undo beyond 16 entries is left. The document on screen
/// and the last good frame stay; the error says so until usage is back.
pub fn memory_boundary(value: &mut LoopModel) {
    // once per crossing: a window with no eyes on its status strip still says it
    fn said(current: &Option<String>, message: String) -> Option<String> {
        match current {
            Some(_) => current.clone(),
            None => {
                eprintln!("rays: {message}");
                Some(message)
            }
        }
    }
    let gpu_t = host_gpu(&value);
    let device_bytes = workspace_gpu::device_bytes(&gpu_t);
    if !value.memory_known {
        mem::pressure_start();
        // one pool: the working set bounds the footprint. A discrete device keeps its own limit (its
        // working set), and the footprint is host RAM's alone.
        if let Some((_, working_set, unified)) = workspace_gpu::device_limits(&gpu_t) {
            if unified {
                mem::set_budget_from(mem::Source::Machine, mem::machine_budget(working_set));
            } else {
                mem::set_budget_from(mem::Source::Machine, mem::machine_budget(0));
                mem::set_device_budget_from(mem::Source::Machine, working_set);
            }
        }
        // what the device holds at the first boundary beyond any owner: the driver's own, and the
        // first frame's pipelines
        let driver = workspace_gpu::device_limits(&gpu_t).map(|(bytes, _, _)| bytes).unwrap_or(0);
        mem::charge(&mem::plan_in(mem::Pool::Device, "gpu.driver"), driver - mem::attributed_device());
        value.memory_known = true;
    }
    // Immutable ownership roots only change on edits/reloads, never on an unchanged scene's frame.
    document_memory(&value.core.doc);
    let device = match &value.device_bytes_reader {
        Some((n, arc)) if *n == device_bytes => arc.clone(),
        _ => {
            let arc: Arc<dyn Fn() -> i64 + Send + Sync> = Arc::new(move || device_bytes);
            value.device_bytes_reader = Some((device_bytes, arc.clone()));
            arc
        }
    };
    let options = || mem::RetreatOptions { device: Some(device.clone()), usage: None, later: Vec::new() };
    let mut verdict = mem::retreat_with(options());
    let mut core_changed = false;
    if matches!(verdict, mem::Verdict::Over(_)) && history::depth(&value.core.history) > 16 {
        Rc::make_mut(&mut value.core).history = history::shed(16, value.core.history.clone());
        core_changed = true;
        verdict = mem::retreat_with(options());
    }
    match verdict {
        mem::Verdict::Over(overdraft) => {
            let message = rays_diagnostic::to_string(&rays_diagnostic::error("E_MEMORY".to_string(), mem::describe(&overdraft), None, None, None, Vec::new(), Vec::new()));
            value.memory_error = said(&value.memory_error, message);
        }
        mem::Verdict::Within => {
            if cook::out_of_memory(&value.core.cook) && mem::retry_worthwhile() {
                Rc::make_mut(&mut value.core).cook = std::rc::Rc::new(cook::force(&value.core.cook));
                core_changed = true;
            }
            // a refused cook stays refused, though the process is back under: the last good frame shows
            value.memory_error = if cook::out_of_memory(&value.core.cook) { said(&value.memory_error, value.core.cook.error.clone().unwrap_or_default()) } else { None };
        }
    }
    if core_changed {
        value.rest = None;
        value.picture_size = None;
    }
}

pub fn after_present(value: &mut LoopModel, frame_: &frame::Frame) {
    observe_presented(value);
    let saved = workspace_host::save_pending(&mut value.host.borrow_mut(), &mut |path| rays::canvas::save_screen_png(path));
    if let Err(diagnostic) = saved {
        value.context_error = Some(rays_diagnostic::to_string(&diagnostic));
    }
    memory_boundary(value);
    match save_status(&V::save, &V::filename, value.pending_render.as_ref(), value.rendered.as_ref()) {
        Some(status) => {
            value.render_status = Some(status);
            value.pending_render = None;
            value.picture_size = None;
            refresh_hidden(value, frame_)
        }
        None => {},
    }
}

pub fn scene_of<'a>(value: &'a LoopModel, frame_: &frame::Frame) -> Cow<'a, [scene_node]> {
    if value.picture_size == Some(frame_.input.size) {
        return Cow::Borrowed(&value.picture);
    }
    match &value.rest {
        Some(rest) if same_input(&rest.shown, frame_) => Cow::Borrowed(rest.picture.as_slice()),
        _ => Cow::Owned(compose_scene(value, frame_)),
    }
}

/// A crash report's editor part: the document as a loadable preset and a summary of the view state
/// and undo history.
pub fn crash_dump(value: &LoopModel, directory: &str) -> Result<(), String> {
    let core = &value.core;
    let write = |name: &str, text: &str| -> Result<(), String> { editor_core::store::write_text(&format!("{directory}/{name}"), text) };
    // document.txt is the text of any document; document.rays is the loadable preset, written for
    // workspace documents
    write("document.txt", &editor_document::document::dump(&core.doc))?;
    editor_document::preset::save(directory, "document", &core.doc, &V::section(&value.camera, &value.extra))?;
    write("editor.txt", &state_text(value))?;
    // no collection: a crashing process should not start one
    let device = workspace_gpu::device_limits(&host_gpu(value)).map(|(bytes, _, _)| bytes).unwrap_or(0);
    write("memory.txt", &mem::report_with(mem::ReportOptions { walk: false, device, budget: None }).to_string())?;
    Ok(())
}

/// The editor's state, one `key: value` line each: the dump's editor.txt.
pub fn state_text(value: &LoopModel) -> String {
    let core = &value.core;
    let hist = &core.history;
    let mut editor = String::new();
    let selected = match editor_list::selected_node(&core.into()) {
        Some(node) => format!("{} (#{}, {})", node.label, node.id, node.kind),
        None => "none".to_string(),
    };
    let scope_selected = {
        let paths = rays_graph::scope_state::selected(m::pane_view(&core.into())).to_vec();
        if paths.is_empty() { "-".to_string() } else { paths.iter().map(|p| flow_syntax::symbol::join_path(&p, "/")).collect::<Vec<_>>().join(", ") }
    };
    let or_dash = |o: &Option<String>| o.clone().unwrap_or_else(|| "-".to_string());
    editor.push_str(&format!(
        "level: {}\nprojection: {}\npane graph: {}\ngraph panels: {}\nwindows: {}\npanels: {}\nroute: {}\ntext: {}\nmap view: {}\ngraph pan: {}\nguide: {}\nkey hud: {}\nselected: {}\nscope selected: {}\nfocus: {}\nprompt: {}\nundo: {} ({} entries)\nredo: {}\ncook: {}\nedit error: {}\nrenderer: {}\nlive scene: {}\nautosave: {}\nload document.rays with / b (workspace documents only) after copying it to {}\n",
        editor_status::level_name(&core.into()),
        match editor_panes::projection_of(&core.into()) {
            m::Projection::ListView => "list",
            m::Projection::GraphView => "graph",
            m::Projection::TextView => "text",
        },
        or_dash(&editor_panes::graph_name(&core.into()).map(str::to_owned)),
        editor_panes::graph_panels(&core.into()),
        editor_panes::windows(&core.into()),
        editor_panes::panels_line(&core.into()),
        editor_panes::route(&core.into()),
        text_pane::summary(&core.text),
        core.map_view,
        rays_graph::scope_frame::inspect::grabbed(m::pane_view(&core.into())),
        core.guide,
        core.hud.as_ref().map(|(h, _)| h.clone()).unwrap_or_else(|| "-".to_string()),
        selected,
        scope_selected,
        editor_commands::pane_name(&core.focus),
        editor_status::prompt_name(core),
        history::label(hist),
        history::depth(hist),
        history::redo_label(hist).unwrap_or("-"),
        editor_status::status_text(&core.into(), false),
        or_dash(&core.edit_error),
        or_dash(&V::render_status(&value.extra)),
        or_dash(&value.context_error),
        or_dash(&value.state_error),
        core.presets,
    ));
    editor.push_str(&format!("last edit: {:.3} ms\nphases: {}\n", core.edit_phases.total * 1000., flow_syntax::phase_timer::summary(&core.edit_phases)));
    editor
}

pub fn close(value: &LoopModel) {
    for name in ["editor.document.syntax", "editor.document.terms"] {
        mem::root(&mem::document(name), Arc::new(|_| {}));
    }
    MEMORY_DOCUMENT.with(|last| *last.borrow_mut() = (std::sync::Weak::new(), (0, 0)));
    let mut value = value.clone();
    let checked = value.state_checked;
    autosave(&mut value, true, checked);
    if let Some(error) = &value.state_error {
        eprintln!("{error}");
    }
    if let Some((_, image_)) = &value.map {
        let _ = image::destroy(image_);
    }
    workspace_host::close(&mut value.host.borrow_mut());
    V::close(&value.extra);
    editor_host::close(&value.core);
}

#[allow(clippy::too_many_arguments)]
pub fn run(
    options: Create,
    max_frames: Option<i64>,
    crash_dir: Option<String>,
    profile: Option<bool>,
    config: sketch::Config,
    workspace: workspace_doc::T,
    source: Option<source_file::SourceFile>,
    prepare: cook::PrepareFn,
    draw: DrawFn,
) -> Result<(), sketch::Error> {
    let Create { inputs, name, presets, factories, gpu_owner, settings, lights, camera, background, seed, grain, domains, max_entries, max_payload_bytes, await_: _, carry_budget, preferences, ui_text_size, platform, ui_font, opened } = options;
    let name = name.unwrap_or_else(|| workspace_doc::name(&workspace));
    // `opened`, the caller's document of this workspace, is handed to the editor once and not kept by
    // the loop: after an edit or a reload only the history decides how long it lives.
    let handed = Rc::new(RefCell::new(opened));
    let deterministic = matches!(config.clock, sketch::Clock::Fixed(_));
    let init: Box<dyn Fn(&frame::Frame) -> sketch::Model> = {
        let handed = handed.clone();
        let (workspace, source, prepare, draw) = (workspace.clone(), source.clone(), prepare.clone(), draw.clone());
        let slots = RefCell::new(Some((inputs, presets, factories, gpu_owner, settings, lights, camera, background, preferences, platform, ui_font)));
        Box::new(move |_frame| {
            let opened = handed.borrow_mut().take();
            let (inputs, presets, factories, gpu_owner, settings, lights, camera, background, preferences, platform, ui_font) = slots.borrow_mut().take().expect("init runs once");
            let value = create(
                Create {
                    inputs,
                    name: Some(name.clone()),
                    presets,
                    factories,
                    gpu_owner,
                    settings,
                    lights,
                    camera,
                    background,
                    seed,
                    grain,
                    domains,
                    max_entries,
                    max_payload_bytes,
                    await_: max_frames.map(|_| true),
                    carry_budget,
                    preferences,
                    ui_text_size,
                    platform,
                    ui_font,
                    opened,
                },
                &workspace,
                source.clone(),
                prepare.clone(),
                draw.clone(),
            )
            .expect("the editor opens");
            value.host.borrow_mut().deterministic = deterministic;
            Box::new(value)
        })
    };
    let program = sketch::Program {
        init,
        update: Box::new(move |model, frame_| {
            let value = model.downcast_mut::<LoopModel>().expect("editor model");
            update(value, frame_);
            // a caret blink or a delayed parse ends the quiet wait when it is due, not at the next 100 ms tick
            sketch::wake_at(value.core.ui.borrow().repaint_at());
            // A cursor the platform refuses is said in the strip; the editor runs on.
            if let Err(message) = set_ui_cursor(&value.core.ui.borrow(), V::ui_visible(&value.control)) {
                value.render_status = Some(format!("Cursor: {message}"));
            }
            None
        }),
        view: Box::new(move |model, frame_| scene_of(model.downcast_ref::<LoopModel>().expect("editor model"), frame_).into_owned()),
        after_present: Some(Box::new(move |model, frame_| {
            after_present(model.downcast_mut::<LoopModel>().expect("editor model"), frame_);
            None
        })),
        crash_dump: Some(Box::new(|model, directory| {
            if let Err(message) = crash_dump(model.downcast_ref::<LoopModel>().expect("editor model"), directory) {
                panic!("{message}");
            }
        })),
        idle: Some(Box::new(|model| {
            let value = model.downcast_ref::<LoopModel>().expect("editor model");
            workspace_gpu::pump(&host_gpu(value), true);
            cook::busy(&value.core.cook)
        })),
        on_stop: Some(Box::new(|model| close(model.downcast_ref::<LoopModel>().expect("editor model")))),
    };
    sketch::run_state(sketch::RunOptions { config: Some(config), max_frames, crash_dir, profile: profile.unwrap_or(false) }, program).map(|_| ())
}
