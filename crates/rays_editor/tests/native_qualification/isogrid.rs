//! Native IsoGrid viewport qualification.
use flow_native::workspace_gpu as gpu;
use flow_ir::flow_ir::gpu as ir_gpu;
use rdk_core::{geometry as g, packed::float3, topology};
use rays::{canvas, scene, scene3};
use rays_math::{color, vec3};
use flow_sop::lower;

pub(super) const FROZEN: &str = "df27c6082e2a3db5d3da2f188fc00ece9fb3c102838c1d557568ae0e36bf1260";
pub(super) fn ok<T>(r: Result<T, rays_diagnostic::Diagnostic>) -> T {
    r.unwrap_or_else(|d| panic!("{}", rays_diagnostic::to_string(&d)))
}
pub(super) fn text() -> String {
    let path = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("../../sketches/isogrid.rays");
    let text = std::fs::read_to_string(path).unwrap();
    assert_eq!(editor_document::lowering::sha256(&text), FROZEN);
    text
}
pub(super) fn workspace() -> editor_document::workspace_doc::T {
    rays_editor::workspace::load(None, Vec::new(), None, &text()).unwrap_or_else(|ds| panic!("{}", ds.iter().map(rays_diagnostic::to_string).collect::<Vec<_>>().join("\n")))
}
pub(super) fn recipe_node(workspace: &editor_document::workspace_doc::T, config: &ir_gpu::Config, recipe: i64) -> (lower::T, sop::node::T) {
    let catalog = ok(rays_editor::workspace_catalog(None));
    let value = ok(flow_syntax::syntax::parse(&recipe.to_string())).remove(0);
    let workspace = ok(editor_document::workspace_doc::edit(&catalog, workspace, &flow_graph::flow_edit::Op::SetArg {
        node: vec!["volume".into(), "recipe-switch".into()], key: flow_graph::flow_edit::ArgKey::Whole, sub: vec![], value,
    }));
    let lowered = ok(lower::of_checked(None, lower::Options { gpu: config.clone(), defer: true, inputs: Some((*workspace.inputs).clone()), ..Default::default() }, &workspace.checked));
    let graph = lowered.graphs.iter().find(|g| g.default && g.name == "sculpture").unwrap();
    let node = sop::edit_graph::compile_node(&graph.network.geometry, graph.root.unwrap()).unwrap();
    (lowered, node)
}
pub(super) fn cook(session: &mut sop::session::T, node: &sop::node::T, time: f64) -> g::T {
    let context = sop::context::create(sop::context::Options { domains: Some(1), time: Some(time), ..Default::default() }).unwrap();
    let output = ok(sop::session::cook(session, Some(0), &context, node));
    ok(sop::payload::geometry(&output.payload))
}
pub(super) fn resident(geometry: &g::T) -> bool {
    let attr = |name| g::find_attribute(rdk_core::attribute::Owner::Point, name, geometry).is_some_and(|a| rdk_core::attribute::resident(&a));
    float3::resident(g::positions(geometry)) && topology::resident(g::topology(geometry)) && attr("N") && attr("Cd")
}
pub(super) fn placed(session: &mut sop::session::T, node: &sop::node::T) -> g::T {
    for attempt in 0..=8 {
        let geometry = cook(session, node, 0.);
        if resident(&geometry) { return geometry; }
        assert!(attempt < 8, "IsoGrid mesh did not become wholly resident");
    }
    unreachable!()
}
pub(super) fn picture(owner: &gpu::WorkspaceGpu, geometry: &g::T) -> scene3::Scene3 {
    let surface = rdk_rays::surface::of_geometry(None, geometry).unwrap();
    let display = |g: &g::T| gpu::display(owner, g).map(|(key, count, indices, color, radii, keep)| (key, count, indices, color, radii, std::rc::Rc::from(keep)));
    rdk_rays::surface::scene3(None, Some(&display), &surface).unwrap()
}
pub(super) fn frame(camera: &rays::camera::Camera, picture: scene3::Scene3) -> scene::Scene {
    vec![scene::clear(color::black()), scene::view3d(None, camera, picture)]
}
pub(super) fn draw(canvas: &canvas::Canvas, frame: &[scene::Node]) -> Vec<color::T> {
    canvas::render(None, canvas, frame).unwrap();
    canvas::pixels(canvas).unwrap()
}
/// Equal pictures, else a panic naming how many pixels differ and the first (a 256x256 Debug diff takes
/// longer to print than the case may run).
pub(super) fn same(actual: &[color::T], expected: &[color::T], what: &str) {
    let differ = actual.iter().zip(expected).filter(|(a, b)| a != b).count();
    let first = actual.iter().zip(expected).position(|(a, b)| a != b);
    assert!(actual.len() == expected.len() && differ == 0, "{what}: {differ} of {} pixels differ, the first at {first:?}", expected.len());
}
fn run(owner: &gpu::WorkspaceGpu, config: &ir_gpu::Config, workspace: &editor_document::workspace_doc::T, recipe: i64) {
    let publication = gpu::image_stats(owner).0;
    let (_lowered, node) = recipe_node(workspace, config, recipe);
    let mut session = sop::session::create(0, 1 << 28).unwrap();
    let geometry = placed(&mut session, &node);
    let before = gpu::image_stats(owner).0;
    assert_eq!(before.payload_readback_bytes, publication.payload_readback_bytes);
    let surface = rdk_rays::surface::of_geometry(None, &geometry).unwrap();
    assert_eq!(gpu::image_stats(owner).0.payload_readback_bytes, before.payload_readback_bytes);
    let display = |g: &g::T| gpu::display(owner, g).map(|(key, count, indices, color, radii, keep)| (key, count, indices, color, radii, std::rc::Rc::from(keep)));
    let picture = rdk_rays::surface::scene3(None, Some(&display), &surface).unwrap();
    assert_eq!(gpu::display_refusal(owner), None);
    let mesh = scene3::walk::drawings(&picture)[0].mesh.clone();
    assert!(rays::mesh::view::device(&mesh).is_some());
    assert_eq!(rays::mesh::view::device_index_count(&mesh), Some(g::primitive_count(&geometry) * 6));
    assert_eq!(rays::mesh::view::device_color_width(&mesh), 3);
    let bound = gpu::image_stats(owner).0;
    assert_eq!(bound.payload_readback_bytes, before.payload_readback_bytes);
    assert_eq!(bound.input_uploaded_bytes, before.input_uploaded_bytes);
    assert_eq!(bound.validation_readback_bytes, before.validation_readback_bytes + 4);
    let camera = rays::camera::perspective(Some(36. * std::f64::consts::PI / 180.), None, None, vec3::create(10.,8.,10.), vec3::zero()).unwrap();
    let original = frame(&camera, picture.clone());
    let staged = scene::layer::stage_native(256, 256, &original).unwrap();
    let entry = &staged.scene3[0].entries[0];
    assert!(entry.draw.mesh.vertices.is_empty() && entry.draw.mesh.indices.is_empty());
    assert!(entry.vertex_attributes.as_ref().is_some_and(|(_, bytes)| bytes.is_empty()));
    let canvas = canvas::create(256, 256).unwrap();
    let host_canvas = canvas::create(256, 256).unwrap();
    canvas::render(None, &canvas, &original).unwrap();
    let warm = gpu::image_stats(owner).0;
    let renderer = canvas::private::native_stats(&canvas).unwrap();
    assert!(renderer.uploaded_bytes < 65536);
    let allocated = mem_sys::alloc_bytes_total();
    for _ in 0..3 { canvas::render(None, &canvas, &original).unwrap(); }
    let frame_allocation = (mem_sys::alloc_bytes_total() - allocated) / 3;
    assert!(frame_allocation < 131072, "{frame_allocation} allocated bytes per warm frame");
    let after = gpu::image_stats(owner).0;
    let rendered = canvas::private::native_stats(&canvas).unwrap();
    assert_eq!(rendered.uploaded_bytes, renderer.uploaded_bytes);
    assert_eq!(rendered.pipeline_cache_entries, renderer.pipeline_cache_entries);
    assert_eq!(after.payload_readback_bytes, before.payload_readback_bytes);
    assert_eq!(after.buffer_creations, warm.buffer_creations);
    assert_eq!(after.pipeline_compilations, warm.pipeline_compilations);
    assert_eq!(after.validation_readback_bytes, warm.validation_readback_bytes);
    assert!(topology::resident(g::topology(&geometry)) && float3::resident(g::positions(&geometry)));
    let pixels = canvas::pixels(&canvas).unwrap();
    assert!(pixels.iter().filter(|c| i64::from(c.r) + i64::from(c.g) + i64::from(c.b) > 0).count() > 1024);
    let bounds = rdk_rays::geometry_view::bounds(&geometry);
    assert_eq!(gpu::image_stats(owner).0.payload_readback_bytes, before.payload_readback_bytes);
    assert!(gpu::image_stats(owner).0.bounds_readback_bytes - after.bounds_readback_bytes <= 24576);
    let orbit = rays::camera::perspective(None,None,None,vec3::create(-10.,5.,7.),vec3::zero()).unwrap();
    let (lo, hi) = bounds.unwrap();
    let easy = rays::easy_camera::create(None,None,None,None,None,None).unwrap();
    let framed = rays::easy_camera::camera(&rays::easy_camera::frame_bounds(lo, hi, &easy)).unwrap();
    let mut world = rays::world::bake(Some(1), None, 32,16,&rays::world::default()).unwrap();
    world.sun = Some(rays::world::Sun { direction: vec3::normalize(vec3::create(0.3,1.,0.2)), radiance: rays::world::rgb(4.,4.,4.), angular_radius: 0.01 });
    let mut variants = Vec::new();
    for (name, camera, shadow) in [("orbit", orbit, false), ("frame", framed, false), ("shadow", camera.clone(), true)] {
        let adapted = if shadow { scene3::with_world(world.clone(), &picture) } else { picture.clone() };
        let variant = frame(&camera, adapted);
        canvas::render(None, &canvas, &variant).unwrap();
        let first = canvas::private::native_stats(&canvas).unwrap();
        canvas::render(None, &canvas, &variant).unwrap();
        let next = canvas::private::native_stats(&canvas).unwrap();
        assert_eq!(first.uploaded_bytes,next.uploaded_bytes);
        assert_eq!(first.sun_shadow_passes,next.sun_shadow_passes);
        variants.push((name,camera,shadow,canvas::pixels(&canvas).unwrap()));
    }
    assert_eq!(gpu::image_stats(owner).0.payload_readback_bytes,before.payload_readback_bytes);
    let summary = rdk_rays::geometry_view::summary(&geometry);
    assert_eq!(summary.points,g::point_count(&geometry));
    assert_eq!(summary.prims,g::primitive_count(&geometry));
    for owner in 0..4 { rdk_rays::geometry_view::count(owner,&geometry); }
    assert_eq!(gpu::image_stats(owner).0.payload_readback_bytes,before.payload_readback_bytes);
    let consumer_start = gpu::image_stats(owner).0.payload_readback_bytes;
    if recipe == 0 {
        let index = rdk_rays::geometry_view::surface(&geometry);
        assert!(index.is_some());
        assert!(!topology::resident(g::topology(&geometry)));
        assert!(!float3::resident(g::positions(&geometry)));
        let top = g::topology(&geometry);
        let (first,last) = topology::primitive_vertex_range(top,0).unwrap();
        assert_eq!(last-first,4);
        let point = |i| { let (x,y,z) = float3::get(g::positions(&geometry),topology::point_of_vertex(top,first+i).unwrap()).unwrap(); vec3::create(x,y,z) };
        let center = vec3::scale(vec3::add(vec3::add(point(0),point(1)),vec3::add(point(2),point(3))),0.25);
        let normal = vec3::normalize(vec3::cross(vec3::sub(point(1),point(0)),vec3::sub(point(2),point(0))));
        let cast = || rdk_rays::geometry_view::cast_material(index.as_ref(),&geometry,vec3::add(center,vec3::scale(normal,0.001)),vec3::scale(normal,-1.));
        let hit = cast();
        assert!(hit.as_ref().is_some_and(|(distance,_)| (distance-0.001).abs()<1e-6));
        let read = gpu::image_stats(owner).0.payload_readback_bytes;
        assert_eq!(cast(),hit);
        assert_eq!(gpu::image_stats(owner).0.payload_readback_bytes,read);
    } else {
        let cells = || (0..4).map(|owner| {
            let count = rdk_rays::geometry_view::count(owner,&geometry);
            rdk_rays::geometry_view::columns(owner,&geometry).into_iter().map(|(name,cell)| (name,if count==0 {vec![]} else {[0,count/2,count-1].into_iter().map(cell).collect::<Vec<_>>() })).collect::<Vec<_>>()
        }).collect::<Vec<_>>();
        let first = cells();
        assert!(first[0].iter().any(|(name,_)| name=="Cd.x"));
        assert!(!float3::resident(g::positions(&geometry)));
        assert!(topology::resident(g::topology(&geometry)));
        let read = gpu::image_stats(owner).0.payload_readback_bytes;
        assert_eq!(cells(),first);
        assert_eq!(gpu::image_stats(owner).0.payload_readback_bytes,read);
    }
    assert!(gpu::image_stats(owner).0.payload_readback_bytes > consumer_start);
    let trace_start = gpu::image_stats(owner).0.payload_readback_bytes;
    let material = rays_pathtracer::rays_pathtracer::material(None,None,None,None,rays_pathtracer::rays_pathtracer::Linear_color::rgb(0.8,0.7,0.6));
    rays_pathtracer::rays_pathtracer::mesh(None,None,&[(mesh.clone(),material)]).unwrap();
    assert_eq!(gpu::image_stats(owner).0.payload_readback_bytes,trace_start);
    let host_scene = rdk_rays::surface::scene3(None,None,&rdk_rays::surface::of_geometry(None,&geometry).unwrap()).unwrap();
    same(&draw(&host_canvas,&frame(&camera,host_scene.clone())),&pixels,"host picture");
    assert!(gpu::image_stats(owner).0.payload_readback_bytes > before.payload_readback_bytes);
    let read_for_trace = gpu::image_stats(owner).0.payload_readback_bytes;
    let host_mesh = scene3::walk::drawings(&host_scene)[0].mesh.clone();
    for mode in [scene3::RenderMode::Wireframe,scene3::RenderMode::Vertices] {
        let mode_frame = |mesh| frame(&camera,scene3::create(None,None,None,None,vec![scene3::mesh(None,None,Some(mode),Some(scene3::Cull::CullNone),None,mesh)]).unwrap());
        same(&draw(&canvas,&mode_frame(mesh.clone())),&draw(&host_canvas,&mode_frame(host_mesh.clone())),&format!("{mode:?}"));
    }
    assert_eq!(gpu::image_stats(owner).0.payload_readback_bytes,read_for_trace);
    for (name,camera,shadow,expected) in variants {
        let adapted = if shadow { scene3::with_world(world.clone(),&host_scene) } else {host_scene.clone()};
        same(&draw(&host_canvas,&frame(&camera,adapted)),&expected,&format!("recipe {recipe} {name}"));
    }
    assert_eq!(bounds,rdk_rays::geometry_view::bounds(&geometry));
    let read = gpu::image_stats(owner).0.payload_readback_bytes;
    same(&draw(&canvas,&original),&pixels,"device picture again");
    assert_eq!(gpu::image_stats(owner).0.payload_readback_bytes,read);
    same(&draw(&host_canvas,&frame(&camera,host_scene)),&pixels,"host picture again");
    if let Ok(directory) = std::env::var("RAYS_S9_IMAGES") {
        std::fs::create_dir_all(&directory).unwrap();
        canvas::save_png(&canvas,&std::path::Path::new(&directory).join(format!("recipe-{recipe}-device.png")).to_string_lossy()).unwrap();
        canvas::save_png(&host_canvas,&std::path::Path::new(&directory).join(format!("recipe-{recipe}-host.png")).to_string_lossy()).unwrap();
    }
    canvas::destroy(&canvas).unwrap();
    canvas::destroy(&host_canvas).unwrap();
    gpu::frame(owner,Some(&[])); gpu::frame(owner,None); gpu::frame(owner,None);
    sop::session::close(&mut session);
}
fn viewport(recipe: i64) {
    assert!(crate::common::gpu(),"native qualification requires Vulkan");
    let workspace = workspace();
    let baseline = ogpu_core::impl_::live_handles().unwrap();
    let owner = gpu::create(None);
    gpu::with_backend(&owner,true,&mut |config| {
        let config = ir_gpu::Config { policy: ir_gpu::Policy::Qualification, ..config.clone() };
        run(&owner,&config,&workspace,recipe);
    });
    gpu::close(&owner);
    assert_eq!(ogpu_core::impl_::live_handles().unwrap(),baseline);
    text();
}
fn timeline_changes_geometry() {
    use crate::support::shell::{Run, ch, editor, replace};
    use input::{Event, MouseButton};
    use rays_editor::timeline::Mode;

    assert!(crate::common::gpu(), "native GPU required");
    // Use a smaller mesh and add a time-driven SOP after its static geometry.
    let source = replace(&text(), "(resolution : int 24)", "(resolution : int 8)");
    let source = replace(&source,
        r#"(sop/with_attr shaded "Cd" (exact colors) :owner "point" :type vec3)))"#,
        r#"(sop/transform (sop/with_attr shaded "Cd" (exact colors) :owner "point" :type vec3) :translate [t 0 0])))"#);
    let mut run = Run::new(editor(&source));
    let pointer = (300., 200.);
    run.step(pointer, vec![ch('/'), ch('p')]);
    run.step(pointer, vec![ch('/'), ch('t')]);
    let sample = |run: &Run| {
        let clock = rays_editor::editor::timeline(&run.e);
        let piece = run.e.core.cook.pieces.first().expect("cooked IsoGrid geometry");
        let x = float3::get(g::positions(&piece.prepared.geometry), 0).unwrap().0;
        (clock, x)
    };
    let (initial, original_x) = sample(&run);
    assert_eq!(initial.mode, Mode::Paused);

    run.step(pointer, vec![ch('/'), ch('p')]);
    run.step(pointer, vec![]);
    let (played, played_x) = sample(&run);
    assert_eq!(played.mode, Mode::Playing);
    assert!(played.time > initial.time);

    let (x, y, w, h) = run.panes().timeline;
    assert!(w > 0 && h > 0, "timeline must be visible");
    let start = ((x + w / 2) as f64, (y + h / 2) as f64);
    let end = ((x + w - 10) as f64, start.1);
    let button = MouseButton::LeftButton;
    run.stepb(&[button], start, vec![Event::PointerPressed(button, start)]);
    run.step(end, vec![Event::PointerMoved(end), Event::PointerReleased(button, end)]);
    let (sought, sought_x) = sample(&run);
    assert_eq!(sought.mode, Mode::Paused);
    assert!(sought.time > played.time);
    run.close();

    let playback_error = ((played_x - original_x) - (played.time - initial.time)).abs();
    let scrub_error = ((sought_x - original_x) - (sought.time - initial.time)).abs();
    assert!(playback_error < 1e-4 && scrub_error < 1e-4,
        "cooked IsoGrid must follow playback and scrub: x {original_x} → {played_x} → {sought_x}, time {} → {} → {}",
        initial.time, played.time, sought.time);
}

fn animated_sketches_follow_playback() {
    use crate::support::shell::{editor, idle_frame, replace, sketch};
    use rays_editor::editor as e;

    assert!(crate::common::gpu(), "native GPU required");
    for name in ["isogrid_drift", "isogrid_city"] {
        // Keep the sketches' voxel programs and clocks, with small test grids.
        let source = replace(&sketch(name), "(side : int 128)", "(side : int 8)");
        let mut editor = editor(&source);
        let mut initial = idle_frame(1);
        initial.input.dt = 0.;
        editor = e::update(editor, &initial);
        let positions = |editor: &e::Editor| {
            assert!(editor.core.cook.error.is_none(), "{name}: {:?}", editor.core.cook.error);
            let geometry = e::prepared(editor).expect("cooked IsoGrid geometry");
            let positions = g::positions(&geometry);
            (0..float3::length(positions)).map(|i| float3::get(positions, i).unwrap()).collect::<Vec<_>>()
        };
        let before = positions(&editor);
        let mut changed = false;
        for tick in 2..=5 {
            let mut frame = idle_frame(tick);
            // A room can hold its shape for several seconds before its next wipe.
            frame.input.dt = 4.0;
            editor = e::update(editor, &frame);
            if positions(&editor) != before {
                changed = true;
                break;
            }
        }
        e::close(&editor);
        assert!(changed, "{name}: cooked geometry stayed fixed during playback");
    }
}

fn render_modes() {
    use crate::support::shell::{self, Run};
    use pxui::ui::{Key, key_of};
    use rays_editor::{editor, editor_renderer::Mode};
    use std::{cell::RefCell, time::Duration};

    assert!(crate::common::gpu(), "native GPU required");
    let mut run = Run::new(shell::editor(&text()));
    let pointer = (0., 0.);
    let size = (1440, 640);
    let frame_at = |count, buttons: &[input::MouseButton], pointer, events| {
        let mut frame = shell::frame_full(buttons, &[], (0., 0.), pointer, events, count);
        frame.input.size = size;
        frame
    };
    let step = |run: &mut Run, buttons: &[input::MouseButton], pointer, events| {
        run.count += 1;
        rays_editor::editor_loop::update(&mut run.e, &frame_at(run.count, buttons, pointer, events));
    };
    step(&mut run, &[], pointer, vec![input::Event::KeyPressed(input::Key::Space)]);
    step(&mut run, &[], pointer, vec![]);
    let frame = frame_at(run.count, &[], pointer, vec![]);
    let (x, y, w, h) = editor::panes(&run.e, &frame).view;
    assert!(w > 0 && h > 0, "IsoGrid viewport is absent");
    let (width, height) = frame.input.size;
    let output = canvas::create(width, height).unwrap();
    let shown = RefCell::new((Vec::new(), Vec::new()));
    let pixels = |run: &Run| {
        let frame = frame_at(run.count, &[], pointer, vec![]);
        let nodes = editor::scene(&run.e, &frame);
        let mut shown = shown.borrow_mut();
        // The live window keeps the previous pixels when the scene compares equal.
        if !scene::same(&shown.0, &nodes) {
            shown.1 = draw(&output, &nodes);
            shown.0 = nodes.to_vec();
        }
        let picture = &shown.1;
        (y + h / 4..y + 3 * h / 4)
            .flat_map(|row| &picture[(row * width + x + w / 4) as usize..(row * width + x + 3 * w / 4) as usize])
            .copied()
            .collect::<Vec<_>>()
    };
    let switch = |run: &mut Run, index, mode| {
        let at = {
            let ui = run.e.core.ui.borrow();
            let host_key = pxui::hash_of("workspace-view-tools");
            let host = ui.box_of_key(host_key).expect("viewport tools host");
            let mut buffer = [0; 17];
            let toolbar = key_of(host.box_key, Key::from(host_key).label(&mut buffer));
            let tab_key = Key::from(pxui::hash_of(&format!("workspace-render-{index}")));
            let tab = ui.box_of_key(Key::Resolved(key_of(toolbar, tab_key.label(&mut buffer)))).expect("render mode tab");
            let rect = ui.rect(&tab);
            (f64::from(rect.x + rect.w / 2.), f64::from(rect.y + rect.h / 2.))
        };
        let button = input::MouseButton::LeftButton;
        step(run, &[], at, vec![input::Event::PointerMoved(at)]);
        step(run, &[button], at, vec![input::Event::PointerPressed(button, at)]);
        step(run, &[], at, vec![input::Event::PointerReleased(button, at)]);
        assert_eq!(editor::renderer(&run.e), mode, "{:?}", run.e.core.edit_error);
        assert_eq!(run.e.core.view_tools.map(|(_, active)| active), Some(index));
        pixels(run)
    };
    assert_eq!(editor::renderer(&run.e), Mode::Raster);
    let solid = pixels(&run);
    let wire = switch(&mut run, 1, Mode::Wireframe);
    assert!(wire != solid, "wire and solid viewport pixels match");
    switch(&mut run, 2, Mode::PathTraced);
    let key = run.e.viewing.clone().unwrap_or_else(|| "main".into());
    let samples = |run: &Run| editor::slot_of(&run.e, &key)
        .unwrap_or_else(|| panic!("traced viewport has no slot: {:?}", run.e.extra.renderer.error))
        .samples;
    let advance = |run: &mut Run, previous| {
        for _ in 0..24 {
            if samples(run) > previous {
                break;
            }
            step(run, &[], pointer, vec![]);
            pixels(run);
            std::thread::sleep(Duration::from_millis(5));
        }
        samples(run)
    };
    let first = advance(&mut run, 0);
    assert!(first > 0, "tracing did not start");
    let traced = pixels(&run);
    assert!(traced != wire && traced != solid, "traced viewport did not replace the raster picture");
    let next = advance(&mut run, first);
    assert!(next > first, "tracing stopped accumulating");
    // The viewport readout is painted on the next frame and must wake presentation.
    step(&mut run, &[], pointer, vec![]);
    assert!(pixels(&run) != traced, "accumulation did not update the presented viewport pixels");
    assert!(run.e.core.traces.iter().any(|(k, trace)| k == &key && trace.samples >= next),
        "the viewport readout did not follow completed samples");
    assert!(switch(&mut run, 0, Mode::Raster) == solid, "solid viewport did not return to its original pixels");
    assert!(editor::slot_of(&run.e, &key).is_none());
    run.close();
    canvas::destroy(&output).unwrap();
}

pub fn cases() -> Vec<(&'static str, fn())> {
    vec![("native_isogrid_viewport_render_modes", render_modes), ("native_isogrid_animated_sketches_follow_playback", animated_sketches_follow_playback), ("native_isogrid_timeline_changes_geometry", timeline_changes_geometry), ("native_isogrid_viewport_recipe_0",|| viewport(0)),("native_isogrid_viewport_recipe_1",|| viewport(1)),("native_isogrid_viewport_recipe_2",|| viewport(2)),("native_isogrid_viewport_recipe_3",|| viewport(3)),("native_isogrid_viewport_recipe_4",|| viewport(4)),("native_isogrid_viewport_recipe_5",|| viewport(5)),("native_isogrid_viewport_recipe_6",|| viewport(6)),("native_isogrid_viewport_recipe_7",|| viewport(7))]
}
