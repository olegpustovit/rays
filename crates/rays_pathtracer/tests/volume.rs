//! CPU walker regressions and headless shader validation for the volume transport.
#[path = "../../../pxui/tools/t/window_harness.rs"]
mod harness;

fn release_keepalive() {}

use flow_check::{catalog::Catalog, workspace};
use flow_eval as eval;
use flow_ir::packed;
use flow_shader::emit;
use flow_syntax::{
    syntax,
    ty::{FnSignature, Ty},
    value::Value,
};
use rays_pathtracer::{lisp_kernel, volume::majorant_grid};
use std::{process::Command, sync::Arc};

fn template(body: &str, resolution: [usize; 3], density: Vec<f64>, samples: i64) -> packed::T {
    let [nx, ny, nz] = resolution;
    let majorants = majorant_grid(resolution, &density).unwrap();
    let text = format!(
        "(workspace pt {} {} (graph g :context value
           (let* [density (pt/texels) majorants (pt/cdf)
                  sample (fn [(pixel : int)]
                    (let* [s {{:nx {nx} :ny {ny} :nz {nz} :origin [0. 0. 0.] :size [2. 1. 1.]}}
                           rng (pixel-seed pixel 12)] {body}))]
             0.)))",
        lisp_kernel::SOURCE,
        lisp_kernel::VOLUME_SOURCE,
    );
    let forms = syntax::parse(&text).unwrap();
    let catalog = Catalog {
        version: 1,
        kinds: vec![],
    };
    let (ws, errors) = workspace::check(&lisp_kernel::ops(), false, true, None, &catalog, &forms);
    assert!(
        errors.is_empty(),
        "{}",
        errors
            .iter()
            .map(rays_diagnostic::to_string)
            .collect::<Vec<_>>()
            .join("\n")
    );
    let evaluated = eval::r#static(&ws.unwrap(), true, None).unwrap();
    let (_, entries) = evaluated
        .records
        .iter()
        .find(|(path, _)| path == &["g", "sample"])
        .unwrap();
    let Value::Fn(f) = entries[0].1 else {
        panic!("expected sample function")
    };
    let density = Value::Floats(1, Arc::new(density));
    let majorants = Value::Floats(1, Arc::new(majorants));
    let bound = eval::bind_captures(f, &|v| match v {
        Value::Source(s) if s.name == "pt/texels" => density.clone(),
        Value::Source(s) if s.name == "pt/cdf" => majorants.clone(),
        _ => v.clone(),
    });
    let signature = FnSignature {
        params: vec![Ty::Int],
        result: Ty::Vec4,
    };
    let Value::Residual(r) = eval::host::map_function(
        None,
        None,
        &signature,
        bound,
        &[Value::IntArray(Arc::new((0..samples).collect()))],
    )
    .unwrap() else {
        panic!("sample did not defer")
    };
    let term = eval::residual::residual_view(r).unwrap().term;
    packed::compile_template(&packed::CompileOptions::default(), r, &term)
        .expect("volume device template")
}

fn cpu(program: &packed::T) -> Arc<Vec<f64>> {
    let result = packed::force(program, &input::at_time(0.), &Default::default()).unwrap();
    let Value::Floats(4, values) = result else {
        panic!("expected vec4 samples")
    };
    values
}

const RATIO: &str = "(let* [tr (medium-transmittance s density majorants
                                 [0.25 0.6 1.2] [-1. 0.5 0.5] [1. 0. 0.] 3. rng)]
                        [tr.tr.x tr.tr.y tr.tr.z 1.])";

fn ratio_matches_beer_lambert() {
    let n = 8192;
    let program = template(RATIO, [17, 1, 1], vec![1.; 17], n);
    let actual = cpu(&program);
    let again = cpu(&program);
    assert!(
        actual
            .iter()
            .zip(again.iter())
            .all(|(a, b)| a.to_bits() == b.to_bits())
    );
    for (channel, sigma) in [0.25_f64, 0.6, 1.2].into_iter().enumerate() {
        let avg = actual.chunks_exact(4).map(|p| p[channel]).sum::<f64>() / n as f64;
        let expected = (-2. * sigma).exp();
        assert!(
            (avg - expected).abs() < 0.015,
            "channel {channel}: {avg} vs {expected}"
        );
    }
}

fn sparse_brick_crossing() {
    let n = 8192;
    let mut density = vec![0.; 17];
    density[8] = 1.;
    let program = template(
        r#"
        (let* [sigma [8. 8. 8.] forward [1. 0. 0.] reverse [-1. 0. 0.]
               front [-1. 0.5 0.5] back [3. 0.5 0.5]
               a (medium-transmittance s density majorants sigma front forward 3. rng)
               b (medium-transmittance s density majorants sigma back reverse 3. rng)
               c (medium-transmittance s density majorants sigma back reverse 2. rng)
               miss (medium-transmittance s density majorants sigma [-1. 1.5 0.5] forward 3. rng)]
          [a.tr.x b.tr.x c.tr.x miss.tr.x])
        "#,
        [17, 1, 1],
        density,
        n,
    );
    let actual = cpu(&program);
    let expected = (-8_f64 * 2. / 17.).exp();
    for (channel, target) in [expected, expected, expected.sqrt()]
        .into_iter()
        .enumerate()
    {
        let avg = actual.chunks_exact(4).map(|p| p[channel]).sum::<f64>() / n as f64;
        assert!(
            (avg - target).abs() < 0.02,
            "channel {channel}: {avg} vs {target}"
        );
    }
    assert!(actual.chunks_exact(4).all(|p| p[3] == 1.));
}

fn majorant_includes_halo() {
    let mut density = vec![0.; 17];
    density[8] = 2.;
    let bound = majorant_grid([17, 1, 1], &density).unwrap();
    assert!(bound[0] >= 2. && bound[1] >= 2.);
    assert_eq!(bound[2], 0.);
    assert!(majorant_grid([17, 1, 2], &density).is_err());
    density[8] = f64::NAN;
    assert!(majorant_grid([17, 1, 1], &density).is_err());
}

const FURNACE: &str = r#"
        (let* [env [0.25 0.5 1.]
               path (iterate 32 {:o [1. 0.5 0.5] :d [1. 0. 0.] :rng rng :left false :scatters 0}
                      (fn [a]
                        (let* [hit (medium-collision s density majorants 0.8 a.o a.d 100. a.rng)
                               u (draw hit.rng) v (draw u.next)]
                          (if hit.hit
                            {:o (+ a.o (* a.d hit.t)) :d (medium-phase-sample a.d 0.35 u.v v.v)
                             :rng v.next :left false :scatters (int/add a.scatters 1)}
                            {:o a.o :d a.d :rng hit.rng :left true :scatters a.scatters})))
                      :until (fn [prev next] next.left))
               radiance (if path.left env [0. 0. 0.])]
          [radiance.x radiance.y radiance.z (float path.scatters)])
        "#;

fn white_furnace() {
    let n = 512;
    let program = template(FURNACE, [17, 1, 1], vec![1.; 17], n);
    let actual = cpu(&program);
    assert!(actual.chunks_exact(4).all(|p| p[0..3] == [0.25, 0.5, 1.]));
    assert!(actual.chunks_exact(4).filter(|p| p[3] > 0.).count() > 200);
}

fn device_kernels() {
    validate_device(RATIO, "ratio");
    validate_device(FURNACE, "furnace");
}

fn validate_device(body: &str, name: &str) {
    let program = template(body, [17, 1, 1], vec![1.; 17], 1);
    let kernel = emit::kernel(
        &emit::Options {
            fast: true,
            spirv: true,
            ..Default::default()
        },
        &program,
    )
    .unwrap();
    assert_eq!(kernel.gathers.len(), 2);
    assert!(kernel.source.contains("log("));
    let (words, _, _) = kernel.spirv.force().unwrap();
    let path = std::env::temp_dir().join(format!("rays-volume-{name}-{}.spv", std::process::id()));
    std::fs::write(&path, words).unwrap();
    let status = Command::new("spirv-val")
        .arg("--target-env")
        .arg("vulkan1.1")
        .arg(&path)
        .status();
    std::fs::remove_file(path).unwrap();
    match status {
        Ok(status) => assert!(status.success(), "spirv-val refused volume kernel"),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
            eprintln!("spirv-val unavailable")
        }
        Err(error) => panic!("spirv-val: {error}"),
    }
}

fn facts() -> lisp_kernel::Facts {
    lisp_kernel::Facts {
        spp: 1,
        bounces: 5,
        round_samples: 4,
        panels: 0,
        lights: 1,
        world: false,
        background: 0,
        map_w: 1,
        map_h: 1,
        sun: false,
        bsdf_only: false,
        instanced: false,
        colored: false,
        textured: false,
        lone: true,
        classes: (false, false, false),
        motion: false,
        curves: None,
        spheres: false,
        volume: false,
    }
}

fn volume_free_kernel_bytes() {
    let t = lisp_kernel::compile(&facts()).unwrap();
    let hash = |bytes: &[u8]| {
        bytes.iter().fold(0xcbf29ce484222325_u64, |h, &b| {
            (h ^ u64::from(b)).wrapping_mul(0x100000001b3)
        })
    };
    // Captured at 71a844858, before the tracer had a volume specialization.
    let expected = [
        ("trace", 0x2faa1635c53a2178, 0x99260fe31a1e4f9f),
        ("geometry", 0x85ced84fc80aa7c2, 0x6c2131ad3f1a7e53),
        ("resolve", 0x938a0177c2460b97, 0x11fc67748d5a0f41),
        ("preview", 0xd9ffaccf5c0c616c, 0xf6bcbf02158e7271),
        ("preview-geometry", 0xd77aa3849fba0747, 0x9921163e6c9ceb99),
        ("preview-resolve", 0x1dd4a75dd1b4bffb, 0xc7c052b65f9a4c5a),
    ];
    for (name, msl_hash, spirv_hash) in expected {
        let (kernel, _, _) = lisp_kernel::print_kernel(&t, name).unwrap();
        let (spirv, _, _) = kernel.spirv.force().unwrap();
        assert_eq!(hash(kernel.source.as_bytes()), msl_hash, "{name} MSL");
        assert_eq!(hash(&spirv), spirv_hash, "{name} SPIR-V");
    }
}

fn volume_binding_inputs() {
    let mut scene = facts();
    let names = |f: &lisp_kernel::Facts| {
        lisp_kernel::table_types(f)
            .map(|(name, _)| name)
            .collect::<Vec<_>>()
    };
    assert!(!names(&scene).contains(&"voldensity"));
    scene.volume = true;
    assert!(names(&scene).ends_with(&["voldensity", "volmajorants"]));
    let source = lisp_kernel::text(&scene, false);
    assert!(source.contains("voldensity (pt/voldensity) volmajorants (pt/volmajorants)"));
    let mut volume = rays_pathtracer::volume::Volume {
        resolution: [9, 1, 1],
        origin: [0.; 3],
        size: [1.; 3],
        density: Arc::new(vec![1.; 9]),
        absorption: [0.2; 3],
        scattering: 0.1,
        anisotropy: 0.5,
    };
    assert_eq!(volume.majorants().unwrap().len(), 2);
    volume.anisotropy = 1.;
    assert!(volume.majorants().is_err());
    volume.anisotropy = 0.;
    volume.size[1] = 0.;
    assert!(volume.majorants().is_err());
}

fn main() {
    harness::run_groups(&[(
        "volume",
        &[
            ("majorant_includes_halo", majorant_includes_halo),
            ("ratio_matches_beer_lambert", ratio_matches_beer_lambert),
            ("sparse_brick_crossing", sparse_brick_crossing),
            ("white_furnace", white_furnace),
            ("device_kernels", device_kernels),
            ("volume_free_kernel_bytes", volume_free_kernel_bytes),
            ("volume_binding_inputs", volume_binding_inputs),
        ],
    )]);
}
