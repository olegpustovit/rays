use std::{path::PathBuf, process::{Command, Output}};

fn root() -> PathBuf { PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..") }
fn rays(args: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_rays")).args(args).current_dir(root()).output().expect("run rays")
}
fn stdout(out: &Output) -> String { String::from_utf8(out.stdout.clone()).unwrap() }

#[cfg(windows)]
#[test]
fn cli_rejects_an_sdl_dependency_available_only_on_path() {
    let exe = PathBuf::from(env!("CARGO_BIN_EXE_rays"));
    let bin = exe.parent().unwrap();
    let dir = bin.join(format!("runtime-import-test-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    let mut names = vec!["rays.exe", "pxui.dll", "SDL3.dll", "SDL3_image.dll", "SDL3_mixer.dll"];
    names.extend(["libstdc++-6.dll", "libgcc_s_seh-1.dll", "libwinpthread-1.dll"]
        .into_iter().filter(|name| bin.join(name).is_file()));
    // With MSYS2, exercise SDL's transitive iconv import. SDKs with built-in
    // iconv can exercise the same restricted load with SDL itself missing.
    if !bin.join("libiconv-2.dll").is_file() {
        names.retain(|name| *name != "SDL3.dll");
    }
    for name in names {
        std::fs::hard_link(bin.join(name), dir.join(name)).unwrap();
    }
    let out = Command::new(dir.join("rays.exe")).arg("--help").current_dir(&dir)
        .env("PATH", bin).output().unwrap();
    std::fs::remove_dir_all(&dir).unwrap();
    let error = String::from_utf8_lossy(&out.stderr);
    assert_eq!(out.status.code(), Some(1), "{error}");
    assert!(error.contains("incompatible Windows runtime") && error.contains("bundled SDL3.dll"), "{error}");
}

#[test]
fn cli_help_errors_json_and_documentation() {
    let help = rays(&["--help"]);
    assert!(help.status.success());
    for command in ["check", "doc", "render"] { assert!(stdout(&help).contains(command)); }
    let bad = rays(&["check", "--bogus"]);
    assert_eq!(bad.status.code(), Some(1));
    assert!(String::from_utf8_lossy(&bad.stderr).contains("--bogus"));
    for command in ["fmt", "mem", "web"] {
        let bad = rays(&[command, "--bogus"]);
        assert_eq!(bad.status.code(), Some(1));
        assert!(String::from_utf8_lossy(&bad.stderr).contains("--bogus"));
    }
    let missing = rays(&["check", "--json", "absent.rays"]);
    assert_eq!(missing.status.code(), Some(1));
    assert!(missing.stderr.is_empty());
    assert!(stdout(&missing).contains("\"code\":\"E_IO\""));
    let doc = rays(&["doc", "draw/circle", "--json"]);
    assert!(doc.status.success(), "{}", String::from_utf8_lossy(&doc.stderr));
    assert!(stdout(&doc).contains("\"signature\":\"(draw/circle"));
    assert!(stdout(&doc).contains("\"arguments\":["));
    let guide = rays(&["doc", "--markdown"]);
    assert!(guide.status.success());
    assert!(stdout(&guide).lines().count() < 400);
    let guide_path = root().join("docs/lisp.md");
    if std::env::var_os("RAYS_UPDATE_FIXTURES").is_some() { std::fs::write(&guide_path, &guide.stdout).unwrap(); }
    assert_eq!(stdout(&guide), std::fs::read_to_string(guide_path).unwrap());
    for name in ["-", "->", "import", "layout", "panel", "node"] {
        let lookup = rays(&["doc", name]);
        assert!(lookup.status.success(), "{}: {}", name, String::from_utf8_lossy(&lookup.stderr));
    }
    let json = rays(&["doc", "--json"]);
    assert!(json.status.success());
    let golden = root().join("fixtures/cli/doc.json");
    if std::env::var_os("RAYS_UPDATE_FIXTURES").is_some() {
        std::fs::create_dir_all(golden.parent().unwrap()).unwrap();
        std::fs::write(&golden, &json.stdout).unwrap();
    }
    assert_eq!(stdout(&json), std::fs::read_to_string(golden).unwrap());
}

#[test]
fn diagnostic_json_probe_goldens() {
    let mut probes = std::fs::read_dir(root().join("fixtures/cli/probes")).unwrap().map(|entry| entry.unwrap().path()).collect::<Vec<_>>();
    probes.sort();
    assert_eq!(probes.len(), 10);
    let mut combined = String::new();
    for probe in probes {
        let relative = probe.strip_prefix(root()).unwrap();
        let argument = relative.to_str().unwrap().replace('\\', "/");
        let out = rays(&["check", "--json", &argument]);
        assert_eq!(out.status.code(), Some(1), "{}", relative.display());
        assert!(out.stderr.is_empty(), "{}", String::from_utf8_lossy(&out.stderr));
        assert!(stdout(&out).contains("\"span\":"));
        combined.push_str(&stdout(&out));
    }
    let golden = root().join("fixtures/cli/diagnostics.jsonl");
    if std::env::var_os("RAYS_UPDATE_FIXTURES").is_some() { std::fs::write(&golden, &combined).unwrap(); }
    assert_eq!(combined, std::fs::read_to_string(golden).unwrap());
}

#[test]
fn gpu_cli_render_canvas_fixed_clock_and_diagnostics() {
    let directory = std::env::temp_dir().join(format!("rays-cli-{}", std::process::id()));
    std::fs::create_dir_all(&directory).unwrap();
    let first = directory.join("first.png");
    let second = directory.join("second.png");
    let out = rays(&["render", "sketches/basic.rays", "-o", first.to_str().unwrap(), "--frame", "30"]);
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    let out = rays(&["render", "sketches/basic.rays", "-o", second.to_str().unwrap(), "--frame", "30"]);
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    let png = std::fs::read(&first).unwrap();
    assert_eq!(&png[..8], b"\x89PNG\r\n\x1a\n");
    assert_eq!(u32::from_be_bytes(png[16..20].try_into().unwrap()), 640);
    assert_eq!(u32::from_be_bytes(png[20..24].try_into().unwrap()), 360);
    assert_eq!(png, std::fs::read(&second).unwrap(), "fixed clock must produce identical canvas pixels");
    let broken = directory.join("bad.rays");
    std::fs::write(&broken, "(workspace bad (graph picture :context draw (draw/background (str (frame/index) \"notacolor\"))))").unwrap();
    let out = rays(&["render", broken.to_str().unwrap(), "-o", second.to_str().unwrap()]);
    assert_eq!(out.status.code(), Some(1));
    assert!(String::from_utf8_lossy(&out.stderr).contains("E_DRAW_COLOR"), "{}", String::from_utf8_lossy(&out.stderr));
    assert_eq!(png, std::fs::read(&second).unwrap(), "a failed render preserves the previous PNG");
    std::fs::remove_dir_all(directory).unwrap();
}

#[test]
fn registry_metadata_contracts() {
    let (catalog, _) = flow_check::catalog::catalog_of_manifest(include_str!("../../flow_sop/flow_manifest.sexp")).unwrap();
    let entries = flow_check::registry::entries_with_ops(&catalog, flow_sop::operators::all());
    for entry in &entries {
        assert!(!entry.doc.trim().is_empty(), "{} has no documentation", entry.name);
        assert!(!entry.example.trim().is_empty(), "{} has no example", entry.name);
    }
    for &(name, _, _, example) in flow_check::registry::DIRECTIVES {
        assert!(!flow_check::workspace::special_forms().contains(&name), "{name} belongs to host syntax");
        assert!(entries.iter().any(|entry| entry.name == name));
        if name == "import" {
            assert_eq!(editor_document::workspace_doc::import_paths(example).unwrap(), vec!["swarm_lib.rays"]);
            let imports = rays_editor::source_file::read_imports("sketches/directive_example.rays", example).unwrap();
            let source = format!("{example}\n(workspace directive_example (graph value :context value 1))");
            let (document, diagnostics, _) = web_export::check_cli::check_text(imports, &source, false).unwrap();
            assert!(document.is_some(), "{diagnostics:?}");
            assert!(!diagnostics.iter().any(|d| d.severity == rays_diagnostic::Severity::ErrorSeverity), "{diagnostics:?}");
        } else {
            let source = if name == "layout" { example.to_owned() } else { format!("(layout {example})") };
            let forms = flow_syntax::syntax::parse(&source).unwrap();
            let layout = editor_document::layout_by_path::of_syntax(&forms[0]).unwrap();
            assert!(!editor_document::layout_by_path::is_empty(&layout));
            assert_eq!(layout, editor_document::layout_by_path::of_syntax(&editor_document::layout_by_path::to_syntax(&layout)).unwrap());
        }
    }
    let mut failures = Vec::new();
    for kind in &catalog.kinds {
        assert!(!kind.description.trim().is_empty(), "{} has no description", kind.qualified);
        assert!(![" geometry operation.", " scene node.", " world node."].iter().any(|suffix| kind.description.ends_with(suffix)), "{} has a placeholder description", kind.qualified);
        assert!(entries.iter().any(|entry| entry.name == kind.qualified));
        for parameter in &kind.parameters {
            let numeric = matches!(parameter.ty.as_ref(), Some(flow_check::port_type::PortType::Float | flow_check::port_type::PortType::Vec3));
            let angle_words = ["rotate", "rotation", "angle", "fov", "azimuth", "elevation", "latitude", "longitude", "cone", "twist", "yaw", "roll"];
            let angle = parameter.name.split('_').any(|part| angle_words.contains(&part))
                || parameter.label.to_lowercase().split(|c: char| !c.is_alphanumeric()).any(|word| angle_words.contains(&word) || word == "radians");
            if numeric && angle {
                if parameter.unit.as_deref() != Some("rad") { failures.push(format!("{} :{} has no rad unit", kind.qualified, parameter.name)); }
            }
        }
    }
    // Physical positions, extents and spatial distances in the existing geometry/scene schemas.
    // UV coordinates, normal/direction vectors, scales, attribute tolerances and angular sizes are dimensionless or use rad.
    let lengths: &[(&str, &str)] = &[
        ("scene/camera", "aperture eye_x eye_y eye_z far focus_distance near target_x target_y target_z"),
        ("scene/geometry", "translate_x translate_y translate_z"),
        ("scene/light", "height target_x target_y target_z translate_x translate_y translate_z width"),
        ("sop/attribute_mirror", "distance origin_x origin_y origin_z"),
        ("sop/attribute_noise", "offset_x offset_y offset_z"),
        ("sop/attribute_transfer", "blend_width kernel_radius max_distance"),
        ("sop/attribute_transfer_all", "blend_width kernel_radius max_distance"),
        ("sop/attribute_transfer_surface", "blend_width max_distance"),
        ("sop/bend", "length origin_x origin_y origin_z"),
        ("sop/blast_by_attribute", "center width"),
        ("sop/boolean", "point_tolerance"),
        ("sop/boolean_detect", "tolerance"),
        ("sop/boolean_fracture", "point_tolerance"),
        ("sop/bound", "lower_x lower_y lower_z minimum_radius upper_x upper_y upper_z"),
        ("sop/box", "center_x center_y center_z size_x size_y size_z"),
        ("sop/circle", "center_x center_y center_z radius radius_x radius_y"),
        ("sop/circle_from_edges", "radius"),
        ("sop/clean", "consolidate_distance"),
        ("sop/clip", "distance origin_x origin_y origin_z snapping_tolerance"),
        ("sop/convert_line", "maximum_distance"),
        ("sop/distance_along_geometry", "radius"),
        ("sop/distance_from_geometry", "radius"),
        ("sop/distance_from_target", "origin_x origin_y origin_z radius"),
        ("sop/facet", "consolidate_distance inline_distance"),
        ("sop/fuse", "tolerance"),
        ("sop/grid", "center_x center_y center_z height size width"),
        ("sop/group_backface", "viewpoint_x viewpoint_y viewpoint_z"),
        ("sop/group_bounds", "center_x center_y center_z radius size_x size_y size_z"),
        ("sop/group_edges", "max_length min_length"),
        ("sop/group_transfer", "distance"),
        ("sop/intersection_analysis", "tolerance"),
        ("sop/iso_surface", "max_x max_y max_z min_x min_y min_z"),
        ("sop/join_curves", "tolerance"),
        ("sop/line", "length origin_x origin_y origin_z"),
        ("sop/match_size", "offset_x offset_y offset_z target_center_x target_center_y target_center_z target_size_x target_size_y target_size_z"),
        ("sop/mirror", "origin_x origin_y origin_z"),
        ("sop/mountain", "height offset_x offset_y offset_z"),
        ("sop/peak", "distance"),
        ("sop/platonic", "center_x center_y center_z radius"),
        ("sop/point_replicate", "center_x center_y center_z size_x size_y size_z"),
        ("sop/poly_bevel", "distance"),
        ("sop/poly_extrude", "distance"),
        ("sop/poly_path", "maximum_distance"),
        ("sop/polywire", "radius"),
        ("sop/ray", "lift max_distance min_distance"),
        ("sop/remesh", "target_length"),
        ("sop/resample", "maximum_segment_length"),
        ("sop/revolve", "origin_x origin_y origin_z"),
        ("sop/separate_pieces", "gap"),
        ("sop/snap_to_grid", "max_distance offset_x offset_y offset_z spacing_x spacing_y spacing_z"),
        ("sop/soft_transform", "pivot_x pivot_y pivot_z radius translate_x translate_y translate_z"),
        ("sop/spiral", "center_x center_y center_z end_radius height pitch radius_change start_radius"),
        ("sop/sweep_circle", "radius"),
        ("sop/torus", "center_x center_y center_z major_radius minor_radius"),
        ("sop/transform", "pivot_x pivot_y pivot_z translate_x translate_y translate_z"),
        ("sop/triangulate_2d", "minimum_edge_length plane_origin_x plane_origin_y plane_origin_z target_edge_length"),
        ("sop/tube", "bottom_radius center_x center_y center_z height top_radius"),
        ("sop/uv_project", "height origin_x origin_y origin_z"),
        ("sop/uv_sphere", "base_radius center_x center_y center_z radius_x radius_y radius_z"),
        ("world/room", "depth height width"),
    ];
    for &(name, fields) in lengths {
        let kind = catalog.kinds.iter().find(|kind| kind.qualified == name).unwrap();
        for field in fields.split_whitespace() {
            let parameter = kind.parameters.iter().find(|parameter| parameter.name == field || parameter.fields.iter().any(|(name, _, _)| name == field)).unwrap_or_else(|| panic!("{name} has no {field}"));
            if parameter.unit.as_deref() != Some("m") { failures.push(format!("{name} :{field} has no m unit")); }
        }
    }
    for entry in entries.iter().filter(|entry| catalog.kinds.iter().any(|kind| kind.qualified == entry.name) || flow_sop::operators::all().iter().any(|op| op.name == entry.name)) {
        let context = entry.context.unwrap();
        let context = if context == flow_syntax::context::value() { flow_syntax::context::host() } else { context };
        let example = if context == flow_syntax::context::sop() { format!("(let [result {}] nil)", entry.example) } else { entry.example.clone() };
        let source = if entry.example.starts_with("(workspace ") { entry.example.clone() } else { format!("(workspace example (graph result :context {} {example}))", flow_syntax::context::name(context)) };
        let forms = flow_syntax::syntax::parse(&source).unwrap();
        let (_, diagnostics) = flow_check::workspace::check(flow_sop::operators::all(), false, false, None, &catalog, &forms);
        for diagnostic in diagnostics.iter().filter(|d| d.severity == rays_diagnostic::Severity::ErrorSeverity) {
            failures.push(format!("{}: {} -> {}", entry.name, entry.example, diagnostic.message));
        }
    }
    assert!(failures.is_empty(), "Invalid registry metadata/examples:\n{}", failures.join("\n"));
    let guide = rays_bin::documentation::guide().unwrap();
    if std::env::var_os("RAYS_UPDATE_FIXTURES").is_some() { std::fs::write(root().join("docs/lisp.md"), &guide).unwrap(); }
    assert!(guide.lines().count() < 400);
    assert_eq!(guide, std::fs::read_to_string(root().join("docs/lisp.md")).unwrap());
}

#[test]
fn table_load_is_relative_typed_and_refused_by_web() {
    let directory = std::env::temp_dir().join(format!("rays-table-{}", std::process::id()));
    std::fs::create_dir_all(&directory).unwrap();
    let table = directory.join("sample.tsv");
    let sketch = directory.join("sample.rays");
    std::fs::write(&table, "x:float\tlabel:text\n2.5\tλ\\tcaption\n").unwrap();
    std::fs::write(&sketch, "(workspace w (graph data :context host (table/load \"sample.tsv\")) (graph picture :context draw (let* [d (ref data)] (draw/text [(array/nth d.x 0) 10 0] (array/nth d.label 0)))))").unwrap();
    let check = rays(&["check", "--json", sketch.to_str().unwrap()]);
    assert!(check.status.success(), "{}", stdout(&check));
    let formatted = rays(&["fmt", sketch.to_str().unwrap()]);
    assert!(formatted.status.success() && stdout(&formatted).contains("\"sample.tsv\""));
    let web = rays(&["web", sketch.to_str().unwrap(), "-o", directory.join("web").to_str().unwrap()]);
    assert_eq!(web.status.code(), Some(1));
    assert!(String::from_utf8_lossy(&web.stderr).contains("E_WEB_TABLE"));
    for (source, code) in [("broken\n1\n", "E_TABLE_HEADER"), ("x:int\n1\t2\n", "E_TABLE_ROW")] {
        std::fs::write(&table, source).unwrap();
        let check = rays(&["check", "--json", sketch.to_str().unwrap()]);
        assert_eq!(check.status.code(), Some(1));
        assert!(stdout(&check).contains(code), "{}", stdout(&check));
    }
    std::fs::remove_dir_all(directory).unwrap();
}

#[test]
fn gpu_cli_named_camera_uses_export_settings_and_locks_width_to_aspect() {
    let dir = std::env::temp_dir().join(format!("rays-take-output-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let source = dir.join("takes.rays");
    std::fs::write(&source, r#"(workspace takes
      (graph mesh :context sop (sop/box))
      (graph scene :context scene [(take : text "portrait") (preview : bool true)]
        (let* [portrait (scene/camera :name "portrait")
               square (scene/camera :name "square")
               selected (if (equal? take "square") square portrait)
               box (scene/geometry (ref mesh))]
          (scene/root (scene/merge box portrait square) :camera selected :renderer "Path traced"
            :width (if preview 12 48)
            :height (if preview 15 (if (equal? take "square") 48 60))
            :max_spp (if preview 1 9) :bounces 1))))"#).unwrap();
    let png = dir.join("output.png");
    for (camera, width_override, expected) in [("portrait", None, (48, 60)), ("square", Some("32"), (32, 32))] {
        let mut command = Command::new(env!("CARGO_BIN_EXE_rays"));
        command.current_dir(root()).env("RAYS_RENDER_PROGRESS", "1")
            .arg("render").arg(&source).args(["--camera", camera, "-o"]).arg(&png);
        if let Some(width) = width_override { command.args(["--width", width]); }
        let out = command.output().unwrap();
        let progress = String::from_utf8_lossy(&out.stderr);
        assert!(out.status.success(), "{progress}");
        assert!(progress.contains("RAYS_PROGRESS 33"), "the export must use the take's nine samples: {progress}");
        let png = std::fs::read(&png).unwrap();
        let dimensions = (u32::from_be_bytes(png[16..20].try_into().unwrap()), u32::from_be_bytes(png[20..24].try_into().unwrap()));
        assert_eq!(dimensions, expected);
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn gpu_cli_scene_checkpoint_matches_uninterrupted_render() {
    let dir = std::env::temp_dir().join(format!("rays-cli-checkpoint-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    let source = dir.join("studio.rays");
    std::fs::write(&source, r#"(workspace studio
      (graph mesh :context sop (sop/box))
      (graph scene :context scene
        (let* [camera (scene/camera :name "main")
               box (scene/geometry (ref mesh))
               key (scene/light :name "key" :translate [2.0 3.0 2.0])]
          (scene/root (scene/merge box camera key) :camera camera :renderer "Path traced" :bounces 1))))"#).unwrap();
    let png = dir.join("out.png");
    let render = |checkpoint| {
        let mut command = Command::new(env!("CARGO_BIN_EXE_rays"));
        command.current_dir(root()).arg("render").arg(&source)
            .args(["--camera", "main", "--size", "16x16", "--samples", "4", "-o"]).arg(&png)
            .env("RAYS_RENDER_MAX_BATCH", "1");
        if checkpoint { command.env("RAYS_RENDER_CHECKPOINT_EVERY", "2"); }
        let out = command.output().unwrap();
        let log = String::from_utf8_lossy(&out.stderr);
        assert!(out.status.success(), "{log}");
        (std::fs::read(&png).unwrap(), log.into_owned())
    };
    let (baseline, _) = render(false);
    let (checkpointed, log) = render(true);
    assert!(log.contains("render checkpoint_samples=2"), "{log}");
    let (resumed, log) = render(true);
    assert!(log.contains("render resumed_samples=2"), "{log}");
    assert_eq!(checkpointed, baseline);
    assert_eq!(resumed, baseline);
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn gpu_cli_tile_matches_full_film_with_depth_of_field() {
    let dir = std::env::temp_dir().join(format!("rays-cli-tile-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let source = dir.join("tile.rays");
    let sketch = r#"(workspace tile
      (graph settings :context settings (settings/config :offline_host_mib HOST_RESERVE))
      (graph mesh :context sop (sop/box))
      (graph scene :context scene
        (let* [camera (scene/camera :name "main" :eye [0.0 0.0 4.0] :target [0.0 0.0 0.0] :aperture 0.05)
               box (scene/geometry (ref mesh))
               key (scene/light :name "key" :translate [2.0 3.0 2.0])]
          (scene/root (scene/merge box camera key) :camera camera :renderer "Path traced" :bounces 1))))"#;
    let render = |name, tiled| {
        // Keep the untiled reference on the ordinary path and admit the tiny tile on loaded hosts.
        std::fs::write(&source, sketch.replace("HOST_RESERVE", if tiled { "1" } else { "0" })).unwrap();
        let png = dir.join(format!("{name}.png"));
        let mut command = Command::new(env!("CARGO_BIN_EXE_rays"));
        command.current_dir(root()).arg("render").arg(&source)
            .args(["--camera", "main", "--size", "32x32", "--samples", "2", "-o"]).arg(&png)
            .env("RAYS_RENDER_MAX_BATCH", "1").env("RAYS_RENDER_CHECKPOINT_EVERY", "1")
            .env("RAYS_PT_WAVEFRONT", "0");
        if tiled { command.args(["--tile-size", "16x16"]); }
        let out = command.output().unwrap();
        let log = String::from_utf8_lossy(&out.stderr);
        assert!(out.status.success(), "{log}");
        assert_eq!(log.contains("offline trace submissions="), tiled, "{log}");
        std::fs::read_dir(&dir).unwrap().map(Result::unwrap).filter_map(|entry| {
            let file = entry.file_name();
            let file = file.to_string_lossy();
            (file.starts_with(&format!("{name}.png.")) && file.ends_with(".1.accum"))
                .then(|| std::fs::read(entry.path()).unwrap())
        }).collect::<Vec<_>>()
    };
    let full = render("full", false);
    let mut tiles = render("tiles", true);
    let block = 16 * 16 * 16;
    assert_eq!(full.len(), 1);
    assert_eq!(full[0].len(), block * 4);
    assert_eq!(tiles.len(), 4);
    assert_ne!(&full[0][..block], &full[0][3 * block..]);
    let mut expected = full[0].chunks_exact(block).map(<[u8]>::to_vec).collect::<Vec<_>>();
    expected.sort();
    tiles.sort();
    assert!(tiles == expected, "cropped rays changed the tile's linear film");
    std::fs::remove_dir_all(dir).unwrap();
}

fn png_stored_scanlines(data: &[u8]) -> Vec<u8> {
    let mut deflate = Vec::new();
    let mut next = 8;
    while next < data.len() {
        let len = u32::from_be_bytes(data[next..next + 4].try_into().unwrap()) as usize;
        if &data[next + 4..next + 8] == b"IDAT" {
            deflate.extend_from_slice(&data[next + 8..next + 8 + len]);
        }
        next += len + 12;
    }
    let mut rows = Vec::new();
    let mut at = 2;
    loop {
        let flag = deflate[at];
        assert!(flag <= 1, "Rays PNG must use stored blocks");
        let len = u16::from_le_bytes(deflate[at + 1..at + 3].try_into().unwrap());
        let complement = u16::from_le_bytes(deflate[at + 3..at + 5].try_into().unwrap());
        assert_eq!(len, !complement);
        let end = at + 5 + len as usize;
        rows.extend_from_slice(&deflate[at + 5..end]);
        if flag == 1 { return rows; }
        at = end;
    }
}

#[test]
fn gpu_cli_offline_publishes_native_linear_layers_and_graded_images() {
    let dir = std::env::temp_dir().join(format!("rays-cli-native-outputs-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    let source = dir.join("outputs.rays");
    std::fs::write(&source, r#"(workspace outputs
      (graph settings :context settings
        (settings/config :offline_host_mib 1 :offline_png_depth "16-bit" :offline_jpeg_quality 95
          :offline_view "deep" :offline_exr "float" :offline_aovs "geometry"))
      (graph mesh :context sop (sop/box))
      (graph scene :context scene
        (let* [camera (scene/camera :name "main" :eye [0.0 0.0 4.0] :target [0.0 0.0 0.0])
               box (scene/geometry (ref mesh))
               key (scene/light :name "key" :shape "Area" :translate [1.0 1.0 3.0])]
          (scene/root (scene/merge box camera key) :camera camera :width 16 :height 12
            :renderer "Path traced" :bounces 1))))"#).unwrap();
    let delivery = dir.join("finished-offline-films-with-full-precision-beauty-and-first-surface-geometry-passes");
    std::fs::create_dir(&delivery).unwrap();
    let png = delivery.join("final-é-結果.png");
    let mut command = Command::new(env!("CARGO_BIN_EXE_rays"));
    command.current_dir(root()).arg("render").arg(&source)
        .args(["--camera", "main", "--samples", "2", "--tile-size", "13x9", "-o"]).arg(&png);
    #[cfg(windows)]
    command.env_remove("PATH");
    let out = command.output().unwrap();
    let log = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "{log}");
    assert_eq!(log.matches("offline aovs samples=16 ").count(), 4, "{log}");
    let display = std::fs::read(&png).unwrap();
    assert_eq!(&display[24..26], &[16, 6], "final PNG must retain RGBA16");
    let rows = png_stored_scanlines(&display);
    assert_eq!(rows.len(), 12 * (1 + 16 * 8));
    assert!(rows.chunks_exact(1 + 16 * 8).any(|row| row[1..].chunks_exact(8).any(|pixel| pixel[0] > 4)));
    let jpeg = std::fs::read(png.with_extension("jpg")).unwrap();
    assert_eq!(&jpeg[..2], &[0xff, 0xd8]);
    #[cfg(windows)]
    assert!(jpeg.windows(12).any(|table| table == [0xff, 0xdb, 0, 0x43, 0, 2, 1, 1, 1, 1, 1, 2]),
        "the bundled libjpeg must write the q95 luminance quantization table");
    let exr = std::fs::read(png.with_extension("exr")).unwrap();
    assert_eq!(u32::from_le_bytes(exr[..4].try_into().unwrap()), 20000630);
    let mut at = 8;
    let end_string = |from: usize| from + exr[from..].iter().position(|&byte| byte == 0).unwrap();
    let mut saw_layers = false;
    while exr[at] != 0 {
        let name_end = end_string(at);
        let size_at = end_string(name_end + 1) + 1;
        let size = u32::from_le_bytes(exr[size_at..size_at+4].try_into().unwrap()) as usize;
        let next = size_at + 4 + size;
        if &exr[at..name_end] == b"channels" {
            let bytes = &exr[size_at+4..next];
            assert!(bytes.windows(9).any(|name| name == b"albedo.R\0"));
            assert!(bytes.windows(9).any(|name| name == b"normal.Z\0"));
            saw_layers = true;
        }
        at = next;
    }
    assert!(saw_layers);
    let mut foreground = 0;
    for y in 0..12 {
        let offset = at + 1 + y * 8;
        let row = u64::from_le_bytes(exr[offset..offset+8].try_into().unwrap()) as usize;
        // A, B, G, R, Z, then the named layers.
        let depth = row + 8 + 4 * 16 * 4;
        for value in exr[depth..depth+16*4].chunks_exact(4) {
            let z = f32::from_le_bytes(value.try_into().unwrap());
            assert!(z.is_finite() && (0.0..5.0).contains(&z));
            foreground += usize::from(z > 0.);
        }
    }
    assert!(foreground > 0 && foreground < 16 * 12);
    assert_eq!(std::fs::read_dir(&delivery).unwrap().count(), 3);
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn gpu_cli_final_uses_the_sketch_and_native_completion() {
    let dir = std::env::temp_dir().join(format!("rays-cli-final-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    let source = dir.join("final.rays");
    std::fs::write(&source, r#"(workspace final_test
      (graph settings :context settings
        (settings/config :offline_host_mib 1 :offline_checkpoint_spp 1 :offline_width 13 :offline_height 9 :offline_max_spp 3 :offline_frame 2))
      (graph mesh :context sop (sop/box))
      (graph scene :context scene
        (let* [camera (scene/camera :name "main" :eye [0.0 0.0 4.0] :target [0.0 0.0 0.0])
               box (scene/geometry (ref mesh))]
          (scene/root (scene/merge box camera) :camera camera :width 12 :height 8
            :renderer "Path traced" :bounces 1 :max_spp 2))))"#).unwrap();
    let run = Command::new(env!("CARGO_BIN_EXE_rays")).current_dir(&dir)
        .args(["render", "--final"]).arg(&source).args(["--proof-crop", "3,2,7,5"]).env_remove("RAYS_RENDER_MAX_BATCH")
        .env_remove("RAYS_RENDER_CHECKPOINT_EVERY").output().unwrap();
    let log = String::from_utf8_lossy(&run.stderr);
    assert!(run.status.success(), "{log}");
    assert!(log.contains("final cook frame=2 frames=1 film=13x9 max_spp=3"), "{log}");
    assert!(log.contains("eta_max_spp_seconds="), "{log}");
    assert!(log.contains("offline checkpoint samples=1 stop=in_progress"), "{log}");
    assert!(log.contains("render frame=2 tile=0,0,13,9 samples=3 stop=samples"), "{log}");
    assert!(log.contains("final complete frame=2 film=13x9"), "{log}");
    let png = std::fs::read(dir.join("final.png")).unwrap();
    assert_eq!(&png[16..24], &[0, 0, 0, 13, 0, 0, 0, 9]);
    let crop = std::fs::read(dir.join("final-crop.png")).unwrap();
    assert_eq!(&crop[16..24], &[0, 0, 0, 7, 0, 0, 0, 5]);
    let filled = png_stored_scanlines(&png);
    let cropped = png_stored_scanlines(&crop);
    for (y, row) in cropped.chunks_exact(1 + 7 * 4).enumerate() {
        let start = (y + 2) * (1 + 13 * 4) + 1 + 3 * 4;
        assert_eq!(&row[1..], &filled[start..start + 7 * 4]);
    }
    assert_eq!(std::fs::read_dir(&dir).unwrap().count(), 3, "checkpoints must be removed after successful output");
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn gpu_cli_tile_assembles_partial_edges_without_changing_pixels() {
    let dir = std::env::temp_dir().join(format!("rays-cli-buckets-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let source = dir.join("buckets.rays");
    let sketch = r#"(workspace buckets
      (graph settings :context settings (settings/config :offline_host_mib HOST_RESERVE))
      (graph mesh :context sop (sop/box))
      (graph film :context material (material/film :vignette 0.3))
      (graph scene :context scene
        (let* [camera (scene/camera :name "main" :eye [0.0 0.0 4.0] :target [0.0 0.0 0.0] :aperture 0.05)
               box (scene/geometry (ref mesh))]
          (scene/root (scene/merge box camera) :camera camera :film (ref film) :renderer "Path traced"
            :width 23 :height 15 :bounces 1))))"#;
    let render = |name, tile: bool| {
        std::fs::write(&source, sketch.replace("HOST_RESERVE", if tile { "1" } else { "0" })).unwrap();
        let png = dir.join(format!("{name}.png"));
        let mut command = Command::new(env!("CARGO_BIN_EXE_rays"));
        command.current_dir(root()).arg("render").arg(&source).args(["--camera", "main", "--samples", "1", "-o"])
            .arg(&png).env("RAYS_PT_WAVEFRONT", "0");
        if tile { command.args(["--tile-size", "17x11"]); }
        let out = command.output().unwrap();
        let log = String::from_utf8_lossy(&out.stderr);
        assert!(out.status.success(), "{log}");
        assert_eq!(log.contains("offline trace submissions="), tile, "{log}");
        if tile {
            assert_eq!(log.matches(" tile=").count(), 4, "{log}");
        }
        let data = std::fs::read(&png).unwrap();
        assert_eq!(&data[16..24], &[0, 0, 0, 23, 0, 0, 0, 15]);
        png_stored_scanlines(&data)
    };
    let full = render("full", false);
    assert!(full[1..93].chunks_exact(4).any(|p| p != &full[1..5]));
    assert!(full == render("buckets", true), "assembled render changes display pixels");
    assert_eq!(std::fs::read_dir(&dir).unwrap().count(), 3);
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn gpu_cli_offline_noise_stops_at_the_authored_minimum() {
    let dir = std::env::temp_dir().join(format!("rays-cli-noise-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let source = dir.join("noise.rays");
    std::fs::write(&source, r#"(workspace noise
      (graph mesh :context sop (sop/box))
      (graph lighting :context world (world/gradient))
      (graph settings :context settings
        (settings/config :offline_host_mib 1 :offline_min_spp 4 :offline_noise_percent 0.1 :offline_checkpoint_spp 2 :offline_allocation "uniform"))
      (graph scene :context scene
        (let* [camera (scene/camera :name "main" :eye [0.0 0.0 4.0] :target [0.0 0.0 0.0])
               box (scene/geometry (ref mesh) :translate [100.0 0.0 0.0])
               world (scene/world (ref lighting) :background "Color" :background_color [0.2 0.2 0.2])]
          (scene/root (scene/merge world box camera) :camera camera :renderer "Path traced"
            :width 16 :height 16 :bounces 1))))"#).unwrap();
    let png = dir.join("noise.png");
    let out = Command::new(env!("CARGO_BIN_EXE_rays")).current_dir(root()).arg("render").arg(&source)
        .args(["--camera", "main", "--samples", "16", "-o"]).arg(&png).output().unwrap();
    let log = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "{log}");
    assert!(log.contains("offline noise samples=4 linear_se=0.000000 relative_display_se=0.000000"), "{log}");
    assert!(log.contains("samples=4 stop=noise"), "{log}");
    assert_eq!(std::fs::read_dir(&dir).unwrap().count(), 2, "completed checkpoints were left behind");
    std::fs::remove_dir_all(dir).unwrap();
}

// Small, bright emitters cover a fraction of each pixel. This gives the dark
// pixels enough pilot agreement to freeze while rare hits keep others active.
const OFFLINE_ALLOCATION_SKETCH: &str = r#"(workspace allocation
      (defn emitter-position :context value [(index : int)]
        [(* 0.081084 (float (int/mod index 24))) (* 0.081084 (float (int/div index 24))) 0.0])
      (graph mesh :context sop
        (let* [centers (sop/mesh :points (exact (map emitter-position (array/range 480 :type int)))
                         :vertex_points (array/int 0) :primitive_offsets (array/int 1) :kinds (array/int 0))
               emitter (sop/box :size [0.0162 0.0162 0.002] :consolidate_points true)]
          (sop/copy_to_points emitter centers)))
      (graph luminous :context material
        (material/standard :color [0.0 0.0 0.0] :emission [4.0 4.0 4.0] :roughness 1.0))
      (graph lighting :context world (world/gradient))
      (graph settings :context settings
        (settings/config :offline_host_mib 1 :offline_min_spp 4 :offline_noise_percent 21.0 :offline_checkpoint_spp CHECKPOINT_SPP :offline_allocation "pixel"))
      (graph scene :context scene
        (let* [camera (scene/camera :name "main" :eye [0.0 0.0 4.0] :target [0.0 0.0 0.0] :fov 0.4)
               emitters (scene/geometry (ref mesh) :material (ref luminous) :translate [-0.932466 -0.770298 0.0])
               world (scene/world (ref lighting) :background "Color" :background_color [0.001 0.001 0.001])]
          (scene/root (scene/merge world emitters camera) :camera camera :renderer "Path traced"
            :width 24 :height 20 :bounces 1))))"#;

#[test]
fn gpu_cli_offline_allocation_freezes_only_converged_pixels() {
    let dir = std::env::temp_dir().join(format!("rays-cli-allocation-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let source = dir.join("allocation.rays");
    std::fs::write(&source, OFFLINE_ALLOCATION_SKETCH.replace("CHECKPOINT_SPP", "0")).unwrap();
    let png = dir.join("allocation.png");
    let out = Command::new(env!("CARGO_BIN_EXE_rays")).current_dir(root()).arg("render").arg(&source)
        .args(["--camera", "main", "--samples", "24", "-o"]).arg(&png).output().unwrap();
    let log = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "{log}");
    let measurement = log.lines().find(|line| line.starts_with("offline allocation samples=16 ")).unwrap_or_else(|| panic!("{log}"));
    let frozen: usize = measurement.split_once(" frozen=").unwrap().1.split_whitespace().next().unwrap().parse().unwrap();
    assert!(frozen > 0 && frozen < 24 * 20, "{log}");
    assert!(log.contains("samples=24 stop=samples"), "{log}");
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn gpu_cli_offline_sampling_stops_at_time_limit() {
    let dir = std::env::temp_dir().join(format!("rays-cli-time-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let source = dir.join("time.rays");
    std::fs::write(&source, r#"(workspace timed
      (graph mesh :context sop (sop/box))
      (graph settings :context settings (settings/config :offline_host_mib 1 :offline_time_seconds 1))
      (graph scene :context scene
        (let* [camera (scene/camera :name "main")
               box (scene/geometry (ref mesh))]
          (scene/root (scene/merge box camera) :camera camera :renderer "Path traced"
            :width 16 :height 16 :bounces 1))))"#).unwrap();
    let png = dir.join("time.png");
    let out = Command::new(env!("CARGO_BIN_EXE_rays")).current_dir(root()).arg("render").arg(&source)
        .args(["--camera", "main", "--samples", "100000", "-o"]).arg(&png).output().unwrap();
    let log = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "{log}");
    assert!(log.contains("stop=time") && !log.contains("samples=100000 stop="), "{log}");
    assert!(png.is_file());
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn gpu_cli_offline_resume_recovers_noise_and_pixels_after_corruption() {
    let dir = std::env::temp_dir().join(format!("rays-cli-offline-resume-{}", std::process::id()));
    std::fs::create_dir(&dir).unwrap();
    let source = dir.join("resume.rays");
    std::fs::write(&source, OFFLINE_ALLOCATION_SKETCH.replace("CHECKPOINT_SPP", "8")).unwrap();
    let render = |name| {
        rays(&["render", source.to_str().unwrap(), "--camera", "main", "--samples", "24", "-o", name])
    };
    let baseline = dir.join("baseline.png");
    let uninterrupted = render(baseline.to_str().unwrap());
    let uninterrupted_log = String::from_utf8_lossy(&uninterrupted.stderr);
    assert!(uninterrupted.status.success(), "{uninterrupted_log}");
    let noise = uninterrupted_log.lines().find(|line| line.starts_with("offline noise samples=24 ")).expect("noise probe");
    let allocation = uninterrupted_log.lines().find(|line| line.starts_with("offline allocation samples=24 ")).expect("allocation probe");
    assert!(!noise.contains("relative_display_se=0.000000"), "{noise}");

    // Block the final rename so the interrupted job retains both committed checkpoints.
    let resumed = dir.join("resumed.png");
    std::fs::create_dir(&resumed).unwrap();
    let interrupted = render(resumed.to_str().unwrap());
    let interrupted_log = String::from_utf8_lossy(&interrupted.stderr);
    assert!(!interrupted.status.success(), "{interrupted_log}");
    assert!(interrupted_log.contains("offline checkpoint samples=24 stop=samples"), "{interrupted_log}");
    let checkpoint = |suffix: &str| {
        std::fs::read_dir(&dir).unwrap().map(Result::unwrap).find(|entry| {
            let name = entry.file_name();
            let name = name.to_string_lossy();
            name.starts_with("resumed.png.") && name.ends_with(suffix)
        }).expect("adaptive checkpoint").path()
    };
    let prior = std::fs::read(checkpoint(".16.film")).unwrap();
    const PIXELS: usize = 24 * 20;
    assert_eq!(prior.len(), 41 + PIXELS * 68);
    let frozen = prior[41 + PIXELS * 32..41 + PIXELS * 36].chunks_exact(4)
        .filter(|bytes| f32::from_le_bytes((*bytes).try_into().unwrap()) > 0.).count();
    assert!(frozen > 0 && frozen < PIXELS, "{frozen} pixels frozen at the checkpoint");
    let complete = checkpoint(".24.complete.film");
    let mut bytes = std::fs::read(&complete).unwrap();
    *bytes.last_mut().unwrap() ^= 1;
    std::fs::write(complete, bytes).unwrap();
    std::fs::remove_dir(&resumed).unwrap();

    let out = render(resumed.to_str().unwrap());
    let log = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "{log}");
    assert!(log.contains("offline checkpoint ignored") && log.contains("offline resumed samples=16 stop=in_progress"), "{log}");
    assert!(log.lines().any(|line| line == noise), "{log}");
    assert!(log.lines().any(|line| line == allocation), "{log}");
    assert_eq!(std::fs::read(&resumed).unwrap(), std::fs::read(&baseline).unwrap());
    assert_eq!(std::fs::read_dir(&dir).unwrap().count(), 3);
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn gpu_cli_render_scene_sequence_raster_and_traced() {
    // --frames writes numbered PNGs from one cook session; --raster uses the viewport renderer.
    let dir = std::env::temp_dir().join(format!("rays-cli-seq-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let source = dir.join("moving.rays");
    std::fs::write(&source, r#"(workspace moving
      (graph mesh :context sop (sop/transform (sop/box) :translate [(* 0.25 (float (frame/index))) 0.0 0.0]))
      (graph scene :context scene
        (let* [camera (scene/camera :name "main" :eye [0.0 0.5 4.0] :target [0.0 0.0 0.0])
               box (scene/geometry (ref mesh))
               key (scene/light :name "key" :translate [2.0 3.0 2.0])]
          (scene/root (scene/merge box camera key) :camera camera :renderer "Path traced"
            :width 64 :height 48 :max_spp 1 :bounces 1))))"#).unwrap();
    let png = dir.join("out.png");
    for raster in [true, false] {
        let mut command = Command::new(env!("CARGO_BIN_EXE_rays"));
        command.current_dir(root()).arg("render").arg(&source).args(["--camera", "main", "--size", "32x24", "--frame", "3", "--frames", "2", "-o"]).arg(&png);
        command.env("RAYS_RENDER_PROFILE", "summary").env("RAYS_RENDER_MAX_BATCH", "1")
            .args(["--samples", "2"]);
        if raster { command.arg("--raster"); }
        let out = command.output().unwrap();
        assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
        if !raster {
            let profile = String::from_utf8_lossy(&out.stderr);
            assert!(profile.contains("render samples_per_batch=1"), "{profile}");
            for frame in 0..5 {
                assert!(profile.contains(&format!("render frame={frame} cook_wall_ms=")), "{profile}");
            }
            for frame in 3..5 {
                assert!(profile.contains(&format!("render frame={frame} samples=2 trace_wall_ms=")), "{profile}");
            }
        }
        let frames: Vec<Vec<u8>> = ["out_0003.png", "out_0004.png"].iter().map(|name| std::fs::read(dir.join(name)).unwrap()).collect();
        for png in &frames {
            let dimensions = (u32::from_be_bytes(png[16..20].try_into().unwrap()), u32::from_be_bytes(png[20..24].try_into().unwrap()));
            assert_eq!(dimensions, (32, 24));
        }
        assert_ne!(frames[0], frames[1], "the box moves between frames (raster: {raster})");
        assert!(!dir.join("out.png").exists());
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn gpu_cli_traces_each_resident_solver_frame_without_readback() {
    traced_volume_sequence(true);
}

#[test]
fn gpu_cli_traces_each_host_volume_frame() {
    traced_volume_sequence(false);
}

fn traced_volume_sequence(resident: bool) {
    let dir = std::env::temp_dir().join(format!("rays-cli-volume-{}-{resident}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let source = dir.join("volume.rays");
    let body = if resident {
        r#"(sop/smoke_solve (sop/volume_pack (seed 0.0)) (sop/volume_pack (seed 1.0))
               :dt 0.25 :buoyancy 0.0 :sweeps 1)"#
    } else {
        "(sop/volume_pack (seed 0.5))"
    };
    std::fs::write(&source, format!(r#"(workspace traced_volume
      (defn seed :context value [(k : float)]
        (let* [s (volume_shape [4 4 4] [-1 -1 -1] [2 2 2]) n (grid_count s)]
          {{:nx s.nx :ny s.ny :nz s.nz :origin s.origin :size s.size
            :velocity (array/vec3 n [0.0 0.0 0.0]) :density (array/float n k)
            :temperature (array/float n 0.0)}}))
      (graph smoke :context sop {body})
      (graph scene :context scene
        (let* [cloud (scene/volume (ref smoke) :name "cloud" :absorption [0.5 0.5 0.5] :scattering [0.5 0.5 0.5])
               camera (scene/camera :name "main" :eye [0.0 0.0 4.0] :target [0.0 0.0 0.0])
               key (scene/light :name "key" :translate [2.0 3.0 2.0])]
          (scene/root (scene/merge cloud camera key) :camera camera :renderer "Path traced"
            :width 16 :height 16 :max_spp 1 :bounces 1))))"#)).unwrap();
    let out = Command::new(env!("CARGO_BIN_EXE_rays"))
        .current_dir(root()).arg("render").arg(&source)
        .args(["--camera", "main", "--frames", "3", "--samples", "1", "-o"])
        .arg(dir.join("out.png")).env("RAYS_RENDER_PROFILE", "volumes").output().unwrap();
    let profile = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success(), "{profile}");
    for frame in 0..3 {
        let device = usize::from(resident);
        let host = usize::from(!resident);
        assert!(profile.contains(&format!("render frame={frame} device_volumes={device} host_volumes={host} payload_readback_bytes=0 volume_materialisations=0")), "{profile}");
        let png = std::fs::read(dir.join(format!("out_{frame:04}.png"))).unwrap();
        assert!(png.starts_with(b"\x89PNG\r\n\x1a\n"));
    }
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn gpu_cli_mem_keeps_warm_ink_particles_resident() {
    let source = std::env::temp_dir().join(format!("rays-ink-mem-{}.rays", std::process::id()));
    std::fs::write(&source, r#"(workspace ink_mem
      (graph particles :context sop
        (let* [box (volume_shape [4 4 4] [0 0 0] [1 1 1])
               velocity (exact (grid_map box (fn [(p : vec3)] (* -0.1 p))))
               dye (exact (grid_map box (fn [(p : vec3)] (+ p [1 2 3]))))
               flow (sop/volume_pack (assoc box :velocity velocity))
               source (sop/volume_pack (assoc box :dye dye))]
          (sop/ink_particles flow source :emit 256 :history 2 :seed 7))))"#).unwrap();
    let result = Command::new(env!("CARGO_BIN_EXE_rays"))
        .current_dir(root()).arg("mem").arg(&source).args(["--frames", "4"])
        .env("RAYS_BENCH_BINDING_REJECTION", "1").env("RAYS_BENCH_BUFFER_LEDGER", "1").output();
    std::fs::remove_file(source).unwrap();
    let result = result.unwrap();
    let report = stdout(&result);
    assert!(result.status.success(), "{}", String::from_utf8_lossy(&result.stderr));
    assert!(report.lines().any(|line| line.starts_with("frames 4:") && line.ends_with("(payload 0 B)")), "{report}");
    assert!(!report.contains("left the device: particles/"), "{report}");
    assert!(!report.contains("Error ["), "{report}");
    let ledger = String::from_utf8_lossy(&result.stderr);
    for field in ["/mass", "/position"] {
        let dispatches = ledger.lines().filter(|line| line.starts_with("resident-dispatch\t") && line.ends_with(field)).count();
        assert!(dispatches >= 2, "{field} needs a cold and a warm device dispatch: {ledger}");
    }
}

#[test]
fn gpu_cli_traces_resident_sphere_points_without_readback() {
    let dir = std::env::temp_dir().join(format!("rays-cli-spheres-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let source = dir.join("spheres.rays");
    std::fs::write(&source, r#"(workspace spheres
      (graph points :context sop
        (let* [shape (volume_shape [64 16 1] [-1.28 -0.32 -0.01] [2.56 0.64 0.02])
               frame (frame/index)
               ;; Keep both maps live. The offsets are below float32 precision at these coordinates.
               offset (* 0.00000000001 (float frame))
               p0 (exact (grid_map shape (fn [(p : vec3)] (+ p [0.0 offset 0.0]))))
               cd0 (exact (grid_map shape (fn [(p : vec3)] [(+ 0.5 (* p.x 0.25)) (+ 0.3 offset) 0.7])))
               r0 (exact (grid_map shape (fn [(p : vec3)]
                            (cond (int/eq frame 1) 0.0
                                  (int/eq frame 2) (if (> p.x 0.0) 0.018 0.06)
                                  :else (if (> p.x 0.0) 0.06 0.018)))))
               staged (sop/volume_pack (exact (assoc (assoc (assoc shape :position p0) :color cd0) :radius r0)))
               p (sop/volume_grid staged "position" :type "vec3")
               cd (sop/volume_grid staged "color" :type "vec3")
               r (sop/volume_grid staged "radius" :type "float")
               mesh (sop/mesh :points p :vertex_points (array/int 0)
                    :primitive_offsets (array/int 1) :kinds (array/int 0)
                    :sphere_radii r :sphere_colors cd)]
          mesh))
      (graph scene :context scene
        (let* [camera (scene/camera :name "main" :eye [0 0 3] :target [0 0 0])
               beads (scene/geometry (ref points))]
          (scene/root (scene/merge beads camera) :camera camera :renderer "Path traced"
            :width 16 :height 12 :max_spp 1 :bounces 1))))"#).unwrap();
    let png = dir.join("spheres.png");
    let result = Command::new(env!("CARGO_BIN_EXE_rays"))
        .current_dir(root()).arg("render").arg(&source)
        .args(["--camera", "main", "--samples", "1", "--frames", "3", "-o"]).arg(&png)
        .env("RAYS_PT_WAVEFRONT", "0").env("RAYS_RENDER_PROFILE", "volumes")
        .env("RAYS_BENCH_BUFFER_LEDGER", "1").output().unwrap();
    let profile = String::from_utf8_lossy(&result.stderr);
    assert!(result.status.success(), "{profile}");
    assert_eq!(profile.matches("pass=pack_spheres sphere_count=1024 per_point=true").count(), 3, "{profile}");
    let frames: Vec<_> = (0..3).map(|frame| {
        assert!(profile.contains(&format!("render frame={frame} device_volumes=0 host_volumes=0 payload_readback_bytes=0")), "{profile}");
        let png = std::fs::read(dir.join(format!("spheres_{frame:04}.png"))).unwrap();
        assert!(png.starts_with(b"\x89PNG\r\n\x1a\n"));
        png
    }).collect();
    assert_ne!(frames[0], frames[1], "zero radii must hide the spheres");
    assert_ne!(frames[0], frames[2], "swapping the per-point radii must change the render");
    for map in ["\tpoints/p0#", "\tpoints/cd0#", "\tpoints/r0#"] {
        assert!(profile.lines().any(|line| line.starts_with("resident-dispatch\t") && line.contains(map)), "{map}: {profile}");
    }
    std::fs::remove_dir_all(dir).unwrap();
}
