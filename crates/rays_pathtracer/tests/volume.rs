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
    template_dyed(body, resolution, density, samples, None)
}

/// As `template`, with `dye` and `dye-bounds` bound to a dye table and its brick bounds.
fn template_dyed(body: &str, resolution: [usize; 3], density: Vec<f64>, samples: i64, dye: Option<(Vec<f64>, Vec<f64>)>) -> packed::T {
    let [nx, ny, nz] = resolution;
    let majorants = majorant_grid(resolution, &density).unwrap();
    let text = format!(
        "(workspace pt {} {} (graph g :context value
           (let* [density (pt/texels) majorants (pt/cdf) dye (pt/voldye) dye-bounds (pt/voldyemajorants)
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
    let mut dyed = facts();
    dyed.volume = true;
    dyed.volume_dye = true;
    let (ws, errors) = workspace::check(&lisp_kernel::scene_ops(&dyed), false, true, None, &catalog, &forms);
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
    let (dye, dye_bounds) = dye.unwrap_or_else(|| (vec![0.; 3], vec![0.]));
    let (dye, dye_bounds) = (Value::Floats(1, Arc::new(dye)), Value::Floats(1, Arc::new(dye_bounds)));
    let bound = eval::bind_captures(f, &|v| match v {
        Value::Source(s) if s.name == "pt/texels" => density.clone(),
        Value::Source(s) if s.name == "pt/cdf" => majorants.clone(),
        Value::Source(s) if s.name == "pt/voldye" => dye.clone(),
        Value::Source(s) if s.name == "pt/voldyemajorants" => dye_bounds.clone(),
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

fn cubic_slab_suppresses_cell_frequency() {
    let n = 64;
    let density = (0..144).map(|i| f64::from((0..=1).contains(&(i % 12 - i / 12)))).collect();
    let program = template(r#"
        (let* [shape (assoc s :size [12. 12. 1.])
               along (+ 4.5 (/ (float pixel) 64.))
               p [along along 0.5]]
          [(medium-grid shape density p) (medium-grid-cubic shape density p) 0. 1.])"#,
        [12, 12, 1], density, n);
    let values = cpu(&program);
    let energy = |channel| {
        let (a, b) = values.chunks_exact(4).enumerate().fold((0., 0.), |(a, b), (i, p)| {
            let phase = std::f64::consts::TAU * i as f64 / n as f64;
            (a + p[channel] * phase.cos(), b + p[channel] * phase.sin())
        });
        (a * a + b * b) / (n * n) as f64
    };
    let (linear, cubic) = (energy(0), energy(1));
    println!("slab edge cell-frequency energy: linear {linear:.8}, cubic {cubic:.8}");
    assert!(linear > 0.002 && cubic < 0.00002, "linear {linear}, cubic {cubic}");
}

fn prefilter_suppresses_two_cell_power_on_tilted_sheet() {
    let [nx, ny, nz] = [32, 24, 1];
    let density = (0..ny).flat_map(|y| (0..nx).map(move |x| {
        let from_sheet = y as f64 - 0.5 * x as f64;
        f64::from((2. ..4.).contains(&from_sheet))
    })).collect();
    let mut volume = rays_pathtracer::volume::Volume {
        dye: None,
        resolution: [nx, ny, nz], origin: [0.; 3], size: [32., 24., 1.],
        density: Arc::new(density), absorption: [1.; 3], scattering: [0.; 3],
        spectral: false, flow: None, anisotropy: 0., temperature: None,
        look: rays::volume::Look { density_floor: 0.2, density_gamma: 0.5, ..Default::default() },
    };
    let energy = |look: rays::volume::Look, samples: &[f64]| {
        // Centre-to-centre transect follows the tilted edge. A half-cell slope
        // puts the lattice error at one cycle every two x cells.
        let amplitude = (4..28).map(|x| {
            let y = x as f64 * 0.5 + 1.75;
            let lo = y.floor() as usize;
            let w = y.fract();
            let rho = samples[x + nx * lo] * (1. - w) + samples[x + nx * (lo + 1)] * w;
            let sign = if x % 2 == 0 { 1. } else { -1. };
            sign * look.remap(rho)
        }).sum::<f64>() / 24.;
        amplitude * amplitude
    };
    let raw = energy(volume.look, &volume.density);
    let unfiltered_threshold = 0.001;
    assert!(raw > unfiltered_threshold, "unfiltered two-cell energy {raw}");
    volume.look.prefilter_density = true;
    let filtered = energy(volume.look, &rays_pathtracer::rays_pathtracer::private::prefiltered_density(&volume));
    assert!(filtered < unfiltered_threshold && filtered < raw * 0.05, "{raw} -> {filtered}");
}

fn cubic_slab_transmittance() {
    let n = 8192;
    let density = (0..17).map(|i| if i == 7 || i == 8 { 1. } else { 0. }).collect();
    let program = template(r#"
        (let* [look (assoc (medium-plain-look) :cubic true)
               tr (medium-track-look s density majorants [1. 2. 4.] 0. false density [0. 0. 0.] 0. false
                    look [-1. 0.5 0.5] [1. 0. 0.] 3. rng)]
          [tr.tr.x tr.tr.y tr.tr.z 1.])"#, [17, 1, 1], density, n);
    let samples = cpu(&program);
    for (channel, extinction) in [1_f64, 2., 4.].into_iter().enumerate() {
        // The interior spline basis integrates to one cell width per nonzero cell.
        let expected = (-extinction * 4. / 17.).exp();
        let actual = samples.chunks_exact(4).map(|p| p[channel]).sum::<f64>() / n as f64;
        assert!((actual - expected).abs() < 0.015, "channel {channel}: {actual} vs {expected}");
    }
}

fn spectral_slab() {
    let n = 16384;
    let program = template(r#"
        (let* [hero (medium-hero true rng)
               absorption (medium-packet [0.25 0.6 1.2] hero.w)
               scattering (medium-packet [0.7 0.25 0.05] hero.w)
               tr (medium-track-packet s density majorants absorption scattering true false density [0. 0. 0.] 0. false
                       (medium-plain-look) (medium-plain-flow density) (medium-plain-dye density) [-1. 0.5 0.5] [1. 0. 0.] 3. hero.next)]
          (if tr.hit [0. 0. 0. tr.tr.z] [tr.tr.x tr.tr.y tr.tr.z 0.]))"#,
        [17, 1, 1], vec![1.; 17], n);
    let samples = cpu(&program);
    let extinction = [1.25, 0.85, 0.95]; // Linear blue, green and red coefficient sums.
    let sigma = |w: f64| {
        let mix = |l: f64, r: f64, edge: f64| {
            let t = (0.5 + (w - edge) * 2.).clamp(0., 1.);
            l + (r - l) * t.powi(2) * (3. - 2. * t)
        };
        if w < 1.5 { mix(extinction[0], extinction[1], 1.) } else { mix(extinction[1], extinction[2], 2.) }
    };
    for (channel, band) in [2., 1., 0.].into_iter().enumerate() {
        let expected = (0..4096).map(|i| (-2. * sigma(band + (f64::from(i) + 0.5) / 4096.)).exp()).sum::<f64>() / 4096.;
        let actual = samples.chunks_exact(4).map(|p| p[channel]).sum::<f64>() / n as f64;
        println!("spectral slab band {channel}: {actual:.6} vs {expected:.6}");
        assert!((actual - expected).abs() < 0.01, "band {channel}: {actual} vs {expected}");
    }
    let expected = (0..4096).map(|i| {
        let w = (f64::from(i) + 0.5) / 4096.;
        let total = sigma(w);
        let t = (0.5 + (w - 1.) * 2.).clamp(0., 1.);
        let scatter = 0.05 + 0.2 * t.powi(2) * (3. - 2. * t);
        scatter / total * (1. - (-2. * total).exp())
    }).sum::<f64>() / 4096.;
    let actual = samples.chunks_exact(4).map(|p| p[3]).sum::<f64>() / n as f64;
    println!("spectral slab blue first scattering: {actual:.6} vs {expected:.6}");
    assert!((actual - expected).abs() < 0.01);
}

fn flow_detail_resets() {
    let body = r#"(let* [p [4.1 2.7 1.4] displacement [2.4 -1.5 3.1]
                         reset (if (int/eq pixel 0) 0. 0.5)
                         before (medium-flow-detail p displacement (- reset 0.000001) 1.)
                         at (medium-flow-detail p displacement reset 1.)
                         after (medium-flow-detail p displacement (+ reset 0.000001) 1.)
                         still (medium-flow-detail p [0. 0. 0.] 0.37 1.)]
                    [before at after still])"#;
    let program = template(body, [1; 3], vec![1.], 2);
    for values in cpu(&program).chunks_exact(4) {
        assert!((values[0] - values[1]).abs() < 0.00001);
        assert!((values[2] - values[1]).abs() < 0.00001);
        assert!((values[1] - 1.).abs() > 0.001);
        assert_eq!(values[3], 1.);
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

/// The look in the medium walk: a remapped density (1 -> (1 - 0.5)^2) attenuates by Beer-Lambert,
/// blackbody emission integrates scene_core's ramp, and the dual lobe samples its mean cosine.
const LOOK: &str = r#"
        (let* [look {:hardware false :cubic false :remap true :floor 0.5 :gamma 2. :blackbody true :kelvin 3000. :dual true :g2 -0.4 :mix 0.3}
               tr (medium-track-look s density majorants [0.25 0.6 1.2] 0. false density [0. 0. 0.] 0. false look
                    [-1. 0.5 0.5] [1. 0. 0.] 3. rng)
               glow (medium-track-look s density majorants [0. 0. 0.] 0. true density [1. 1. 1.] 0.5 true look
                      [-1. 0.5 0.5] [1. 0. 0.] 3. tr.rng)
               u (draw glow.rng) v (draw u.next)
               w (medium-look-sample [1. 0. 0.] 0.6 look u.v v.v)]
          [tr.tr.x glow.light.x glow.light.y w.x])
        "#;

fn look_transport() {
    let n = 8192;
    let program = template(LOOK, [17, 1, 1], vec![1.; 17], n);
    let actual = cpu(&program);
    let avg = |c: usize| actual.chunks_exact(4).map(|p| p[c]).sum::<f64>() / n as f64;
    let expected = (-0.25_f64 * 0.25 * 2.).exp();
    assert!((avg(0) - expected).abs() < 0.015, "remapped transmittance {} vs {expected}", avg(0));
    // heat 1 - 0.5 at 3000 K per unit: blackbody(1500 K) per unit length over 2 units
    let bb = rays::volume::blackbody(1500.);
    for (c, want) in [(1, 2. * bb.x), (2, 2. * bb.y)] {
        assert!((avg(c) / want - 1.).abs() < 0.03, "channel {c}: {} vs {want}", avg(c));
    }
    let mean_cos = 0.7 * 0.6 + 0.3 * -0.4;
    assert!((avg(3) - mean_cos).abs() < 0.03, "dual-lobe mean cosine {} vs {mean_cos}", avg(3));
    // remapped majorants bound the remapped density
    let mut volume = rays_pathtracer::volume::Volume {
        dye: None,
        look: rays::volume::Look { density_floor: 0.5, density_gamma: 2., ..Default::default() },
        resolution: [17, 1, 1],
        origin: [0.; 3],
        size: [2., 1., 1.],
        density: Arc::new((0..17).map(|i| i as f64 * 0.25).collect()),
        absorption: [0.2; 3],
        scattering: [0.1; 3],
        spectral: false,
        flow: None,
        anisotropy: 0.,
        temperature: None,
    };
    let remapped = volume.majorants().unwrap();
    volume.look = Default::default();
    let raw = volume.majorants().unwrap();
    for (r, m) in raw.iter().zip(&remapped) {
        assert!(*m >= (r - 0.5).max(0.).powi(2) && *m <= (r - 0.5).max(0.).powi(2) * 1.0001, "{r} -> {m}");
    }
}

fn density_cutoff_follows_trilinear_reconstruction() {
    let n = 8192;
    let program = template(
        r#"
        (let* [look {:hardware false :cubic false :remap true :floor 0.5 :gamma 0.5 :blackbody false :kelvin 0. :dual false :g2 0. :mix 0.}
               tr (medium-track-look s density majorants [1.2 1.2 1.2] 0. false density [0. 0. 0.] 0. false look
                    [-1. 0.5 0.5] [1. 0. 0.] 3. rng)]
          [tr.tr.x tr.tr.y tr.tr.z 1.])
        "#,
        [2, 1, 1],
        vec![0., 1.],
        n,
    );
    let actual = cpu(&program).chunks_exact(4).map(|p| p[0]).sum::<f64>() / n as f64;
    // Integrate sqrt(rho - 0.5) over the positive half of the unit ramp and the half-cell plateau.
    let integral = (2. / 3.) * 0.5_f64.powf(1.5) + 0.5 * 0.5_f64.sqrt();
    let expected = (-1.2 * integral).exp();
    assert!((actual - expected).abs() < 0.015, "cutoff transmittance {actual} vs {expected}");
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

    density[8] = 0.;
    density[9] = 2.;
    let mut volume = rays_pathtracer::volume::Volume {
        dye: None,
        resolution: [17, 1, 1], origin: [0.; 3], size: [1.; 3], density: Arc::new(density),
        absorption: [1.; 3], scattering: [0.; 3], anisotropy: 0., spectral: false,
        temperature: None, flow: None, look: Default::default(),
    };
    assert_eq!(volume.majorants().unwrap()[0], 0.);
    volume.look.cubic_density = true;
    assert!(volume.majorants().unwrap()[0] >= 2.);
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

/// Two dyes in a uniform slab: cell absorption is the concentration-weighted sum of each dye's RGB
/// coefficient, so ratio tracking (no scattering) and decomposition tracking (grey scattering, a
/// scattering event counted as not transmitted) both converge to exp(-tau_rgb) per channel.
fn two_dye_slab() -> (rays_pathtracer::volume::Volume, [f64; 3], [f64; 3]) {
    let cells = 17;
    let dye = Arc::new((0..cells).flat_map(|_| [0.6, 0.4, 0.]).collect::<Vec<_>>());
    let volume = rays_pathtracer::volume::Volume {
        resolution: [cells, 1, 1], origin: [0.; 3], size: [2., 1., 1.], density: Arc::new(vec![1.; cells]),
        absorption: [0.1; 3], scattering: [0.7; 3], spectral: false, flow: None, anisotropy: 0.999, temperature: None,
        look: Default::default(),
        dye: Some(rays_pathtracer::volume::Dye { grid: dye, absorption: [[0.2, 1.0, 1.5], [1.2, 0.3, 0.1], [9., 9., 9.]] }),
    };
    // per unit length: global absorption + 0.6 * dye 0 + 0.4 * dye 1 (dye 2 has no concentration)
    let absorb = [0.1 + 0.6 * 0.2 + 0.4 * 1.2, 0.1 + 0.6 * 1.0 + 0.4 * 0.3, 0.1 + 0.6 * 1.5 + 0.4 * 0.1];
    (volume, absorb, [0.7; 3])
}

fn dye_slab_matches_beer_lambert() {
    let n = 16384;
    let (volume, absorb, scatter) = two_dye_slab();
    let run = |scattering: f64| {
        let body = format!(r#"
            (let* [w (medium-track-packet s density majorants [0.1 0.1 0.1] [{scattering} {scattering} {scattering}] false false density [0. 0. 0.] 0. false
                       (medium-plain-look) (medium-plain-flow density) {{:active true :absorb dye :majorants dye-bounds}} [-1. 0.5 0.5] [1. 0. 0.] 3. rng)
                   kept (if w.hit [0. 0. 0.] w.tr)]
              [kept.x kept.y kept.z (if w.hit 1. 0.)])"#);
        cpu(&template_dyed(&body, volume.resolution, volume.density.to_vec(), n, volume.dye_tables().unwrap()))
    };
    // A sample lies in [0, 1], so 5 standard errors stay under 5 * sqrt(0.25 / n).
    let tolerance = 5. * (0.25 / n as f64).sqrt();
    let mean = |samples: &[f64], c: usize| samples.chunks_exact(4).map(|p| p[c]).sum::<f64>() / n as f64;
    let (ratio, decomposition) = (run(0.), run(scatter[0]));
    for c in 0..3 {
        let tau = 2. * absorb[c];
        for (samples, expected) in [(&ratio, (-tau).exp()), (&decomposition, (-(tau + 2. * scatter[c])).exp())] {
            let avg = mean(samples, c);
            assert!((avg - expected).abs() < tolerance, "channel {c}: {avg} vs {expected}");
        }
    }
    // Dyes only absorb: a grey scattering event ends the walk with probability 1 - exp(-2 sigma_s).
    let expected = 1. - (-2. * scatter[0]).exp();
    assert!((mean(&decomposition, 3) - expected).abs() < tolerance, "scattering {} vs {expected}", mean(&decomposition, 3));
    assert_eq!(mean(&ratio, 3), 0.);
}

/// The dye tables: binary16-exact absorption per cell and brick bounds over the largest channel.
fn dye_tables_bound_and_validate() {
    let (mut volume, absorb, _) = two_dye_slab();
    let (table, bounds) = volume.dye_tables().unwrap().unwrap();
    assert_eq!(table.len(), 3 * 17);
    for (got, want) in table[..3].iter().zip(absorb.map(|a| a - 0.1)) {
        assert!((got - want).abs() < want * 1e-3, "{got} vs {want}");
        assert_eq!(*got, rays::volume::float_of_half(rays::volume::half_of_float(*got)));
    }
    assert!(bounds.len() == 3 && bounds.iter().all(|&b| b >= table[0].max(table[1]).max(table[2])));
    volume.spectral = true;
    volume.absorption = [0.1, 0.2, 0.3];
    assert!(volume.majorants().unwrap_err().contains("E_VOLUME_DYE"));
    volume.spectral = false;
    if let Some(dye) = &mut volume.dye { dye.grid = Arc::new(vec![1.; 6]); }
    assert!(volume.dye_tables().unwrap_err().contains("E_VOLUME_DYE"));
    if let Some(dye) = &mut volume.dye { dye.grid = Arc::new(vec![1.; 51]); dye.absorption[0][0] = 70000.; }
    assert!(volume.dye_tables().unwrap_err().contains("binary16"));
}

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
    validate_spirv(&kernel, name, "vulkan1.1");
}

fn validate_spirv(kernel: &emit::Kernel, name: &str, target: &str) {
    let (words, _, _) = kernel.spirv.force().unwrap();
    let path = std::env::temp_dir().join(format!("rays-volume-{name}-{}.spv", std::process::id()));
    std::fs::write(&path, words).unwrap();
    let status = Command::new("spirv-val")
        .arg("--target-env")
        .arg(target)
        .arg(&path)
        .status();
    std::fs::remove_file(path).unwrap();
    match status {
        Ok(status) => assert!(status.success(), "spirv-val refused {name} kernel"),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => {
            eprintln!("spirv-val unavailable")
        }
        Err(error) => panic!("spirv-val: {error}"),
    }
}

fn facts() -> lisp_kernel::Facts {
    lisp_kernel::Facts {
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

/// A medium without dyes compiles to the kernels it had before dyes existed (the dye record's
/// `:active false` folds every dye branch away).
fn dyeless_volume_kernel_bytes() {
    let mut scene = facts();
    scene.volume = true;
    scene.world = true;
    scene.bounces = 4;
    scene.volume_dual = true;
    let t = lisp_kernel::compile(&scene).unwrap();
    let hash = |bytes: &[u8]| bytes.iter().fold(0xcbf29ce484222325_u64, |h, &b| (h ^ u64::from(b)).wrapping_mul(0x100000001b3));
    // Captured at 5cd9651c9, before the tracer had dyes.
    for (name, expected) in [("trace", 0x44382c72573d526e), ("wf-volume-pass", 0xfc3a242b1b1bc1f9)] {
        let (kernel, _, _) = lisp_kernel::print_kernel(&t, name).unwrap();
        assert_eq!(hash(kernel.source.as_bytes()), expected, "{name} MSL");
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
        dye: None,
        look: Default::default(),
        resolution: [9, 1, 1],
        origin: [0.; 3],
        size: [1.; 3],
        density: Arc::new(vec![1.; 9]),
        absorption: [0.2; 3],
        scattering: [0.1; 3],
        spectral: false,
        flow: None,
        anisotropy: 0.5,
        temperature: None,
    };
    assert_eq!(volume.majorants().unwrap().len(), 2);
    volume.anisotropy = 1.;
    assert!(volume.majorants().is_err());
    volume.anisotropy = 0.;
    volume.size[1] = 0.;
    assert!(volume.majorants().is_err());
}

fn trace_box(
    scene: &lisp_kernel::Facts,
    v: &rays_pathtracer::volume::Volume,
    eye: [f64; 3],
    n: i64,
    background: [f64; 3],
) -> Arc<Vec<f64>> {
    trace_box_frames(scene, v, eye, n, background, 1)
        .pop()
        .unwrap()
}

thread_local! {
    static LIGHT: std::cell::RefCell<Vec<f64>> = std::cell::RefCell::new(vec![
        -3., 0.495, 0.495, 0., 0., 0.01, 0., 0., 0., 0., 0.01, 0., 1., 1., 1., 0.0001,
    ]);
}

fn trace_box_frames(
    scene: &lisp_kernel::Facts,
    v: &rays_pathtracer::volume::Volume,
    eye: [f64; 3],
    n: i64,
    background: [f64; 3],
    count: usize,
) -> Vec<Arc<Vec<f64>>> {
    let t = lisp_kernel::compile(scene).unwrap();
    let mut words = lisp_kernel::uniforms()
        .into_iter()
        .map(|(name, ty)| {
            let values = match name {
                "eye" => eye.to_vec(),
                "fwd" => vec![1., 0., 0.],
                "rgt" => vec![0., 1., 0.],
                "up" => vec![0., 0., 1.],
                "width" | "hi" => vec![n as f64],
                "height" | "aspect" => vec![1.],
                "sky" | "ground" => background.to_vec(),
                _ if ty == Ty::Vec3 => vec![0.; 3],
                _ => vec![0.],
            };
            (name.to_owned(), values)
        })
        .collect::<Vec<_>>();
    words.extend([
        ("volres".into(), v.resolution.map(|d| d as f64).to_vec()),
        ("volorigin".into(), v.origin.to_vec()),
        ("volsize".into(), v.size.to_vec()),
        ("volabsorption".into(), v.absorption.to_vec()),
        ("volscattering".into(), v.scattering.to_vec()),
        ("volg".into(), vec![v.anisotropy]),
    ]);
    if let Some(t) = &v.temperature {
        words.extend([
            ("volemission".into(), t.emission.to_vec()),
            ("volthreshold".into(), vec![t.threshold.unwrap_or(0.)]),
            (
                "volemitdirect".into(),
                vec![if t.threshold.is_some() { 1. } else { 0. }],
            ),
        ]);
    }
    let bounds = Arc::new(v.majorants().unwrap());
    let dye = v.dye_tables().unwrap().map(|(table, bounds)| (Arc::new(table), Arc::new(bounds)));
    let mut values: Vec<_> = lisp_kernel::table_types(scene)
        .map(|(name, ty)| {
            let value = match name {
                "lights" => Value::Floats(4, Arc::new(LIGHT.with(|l| l.borrow().clone()))),
                "mats" => Value::Floats(
                    4,
                    Arc::new(vec![1., 1., 1., 0.5, 0., 0., 0., 0., 0., 0., 0., 0.]),
                ),
                "nrm" => Value::Floats(3, Arc::new(vec![1., 0., 0., 1., 0., 0., 1., 0., 0.])),
                "voldensity" => Value::Floats(1, v.density.clone()),
                "volmajorants" => Value::Floats(1, bounds.clone()),
                "voldye" => Value::Floats(1, dye.as_ref().unwrap().0.clone()),
                "voldyemajorants" => Value::Floats(1, dye.as_ref().unwrap().1.clone()),
                "voltemperature" => Value::Floats(1, v.temperature.as_ref().unwrap().grid.clone()),
                "accum" => Value::Floats(4, Arc::new(vec![0.; 4 * n as usize])),
                _ => lisp_kernel::placeholder(&ty),
            };
            (flow_syntax::symbol::intern(name), value)
        })
        .collect();
    let pixels = Value::IntArray(Arc::new((0..n).collect()));
    let frame_index = words.iter().position(|(name, _)| name == "frame").unwrap();
    let accum_index = values.iter().position(|(name, _)| name == "accum").unwrap();
    (0..count)
        .map(|frame| {
            words[frame_index].1[0] = frame as f64;
            let output =
                lisp_kernel::cpu(&t, words.clone(), values.clone(), pixels.clone(), "trace")
                    .unwrap();
            values[accum_index].1 = output.clone();
            let Value::Floats(4, film) = output else {
                panic!("expected a vec4 film")
            };
            film
        })
        .collect()
}

fn traced_medium() {
    use flow_check::ray_host;
    use std::sync::atomic::{AtomicUsize, Ordering};
    let calls = Arc::new(AtomicUsize::new(0));
    let counter = calls.clone();
    ray_host::register(
        1,
        Arc::new(move |_| {
            counter.fetch_add(1, Ordering::Relaxed);
            ray_host::MISS
        }),
    );
    let mut scene = facts();
    scene.volume = true;
    scene.lights = 0;
    scene.bounces = 24;
    let mut volume = rays_pathtracer::volume::Volume {
        dye: None,
        look: Default::default(),
        resolution: [17, 1, 1],
        origin: [0.; 3],
        size: [2., 1., 1.],
        density: Arc::new(vec![1.; 17]),
        absorption: [0.25, 0.6, 1.2],
        scattering: [0.; 3],
        spectral: false,
        flow: None,
        anisotropy: 0.35,
        temperature: None,
    };
    let n = 8192;
    let eye = [-1., 0.5, 0.5];
    let film = trace_box(&scene, &volume, eye, n, [1.; 3]);
    let sequence = || trace_box_frames(&scene, &volume, eye, 512, [1.; 3], 3);
    let first = sequence();
    let repeat = sequence();
    for (i, (a, b)) in first.iter().zip(repeat.iter()).enumerate() {
        assert!(a.chunks_exact(4).all(|p| p[3] == (i + 1) as f64));
        assert!(
            a.iter()
                .zip(b.iter())
                .all(|(a, b)| a.to_bits() == b.to_bits())
        );
    }
    for (channel, sigma) in volume.absorption.into_iter().enumerate() {
        let avg = film.chunks_exact(4).map(|p| p[channel]).sum::<f64>() / n as f64;
        let expected = (-2. * sigma).exp();
        assert!(
            (avg - expected).abs() < 0.015,
            "channel {channel}: {avg} vs {expected}"
        );
    }
    volume.absorption = [0.; 3];
    volume.scattering = [0.8; 3];
    calls.store(0, Ordering::Relaxed);
    let film = trace_box(&scene, &volume, [1., 0.5, 0.5], 512, [0.25, 0.5, 1.]);
    assert!(film.chunks_exact(4).all(|p| p == [0.25, 0.5, 1., 1.]));
    assert!(
        calls.load(Ordering::Relaxed) > 712,
        "the furnace must exercise scattering bounces"
    );
}

/// Decomposition tracking: scattering and absorption share one walk. A forward-peaked (g = 0.999)
/// scattering slab in a uniform environment keeps every path straight, so each channel sees exp(-2 sigma_a)
/// however often it scatters.
fn traced_absorbing_scatter() {
    use flow_check::ray_host;
    ray_host::register(1, Arc::new(|_| ray_host::MISS));
    let mut scene = facts();
    scene.volume = true;
    scene.lights = 0;
    scene.bounces = 32;
    let volume = rays_pathtracer::volume::Volume {
        dye: None,
        look: Default::default(),
        resolution: [17, 1, 1],
        origin: [0.; 3],
        size: [2., 1., 1.],
        density: Arc::new(vec![1.; 17]),
        absorption: [0.25, 0.6, 1.2],
        scattering: [1.5; 3],
        spectral: false,
        flow: None,
        anisotropy: 0.999,
        temperature: None,
    };
    let n = 8192;
    let film = trace_box(&scene, &volume, [-1., 0.5, 0.5], n, [1.; 3]);
    for (channel, sigma) in volume.absorption.into_iter().enumerate() {
        let avg = film.chunks_exact(4).map(|p| p[channel]).sum::<f64>() / n as f64;
        let expected = (-2. * sigma).exp();
        assert!(
            (avg - expected).abs() < 0.015,
            "channel {channel}: {avg} vs {expected}"
        );
    }
}

fn traced_medium_shadow() {
    use flow_check::ray_host::{self, Hit};
    ray_host::register(
        1,
        Arc::new(|r| {
            if r[3] > 0. && r[0] < 0. {
                Hit {
                    t: -r[0] / r[3],
                    prim: -2,
                    u: 0.,
                    v: 0.,
                    nx: -1.,
                    ny: 0.,
                    nz: 0.,
                    hit: true,
                    instance: 0,
                }
            } else {
                ray_host::MISS
            }
        }),
    );
    let mut scene = facts();
    scene.volume = true;
    scene.bounces = 1;
    let mut volume = rays_pathtracer::volume::Volume {
        dye: None,
        look: Default::default(),
        resolution: [9, 1, 1],
        origin: [-2., 0., 0.],
        size: [1., 1., 1.],
        density: Arc::new(vec![1.; 9]),
        absorption: [0.; 3],
        scattering: [0.; 3],
        spectral: false,
        flow: None,
        anisotropy: 0.,
        temperature: None,
    };
    let eye = [-0.5, 0.5, 0.5];
    let n = 8192;
    let clear = trace_box(&scene, &volume, eye, n, [0.; 3]);
    volume.absorption = [0.25, 0.6, 1.2];
    let shadowed = trace_box(&scene, &volume, eye, n, [0.; 3]);
    for (channel, sigma) in volume.absorption.into_iter().enumerate() {
        let sum = |pixels: &[f64]| pixels.chunks_exact(4).map(|p| p[channel]).sum::<f64>();
        let clear = sum(&clear);
        assert!(clear > 0.01, "the plane must receive light");
        let observed = sum(&shadowed) / clear;
        let expected = (-sigma).exp();
        assert!(
            (observed - expected).abs() < 0.015,
            "channel {channel}: {observed} vs {expected}"
        );
    }
}

/// Light reached by BSDF-sampled rays crossing the medium (the walk's legs between light crossings) agrees
/// with next-event estimation through the same absorbing slab: both estimators of one integral.
fn traced_crossing_matches_nee() {
    use flow_check::ray_host::{self, Hit};
    ray_host::register(
        1,
        Arc::new(|r| {
            if r[3] > 0. && r[0] < 0. {
                Hit { t: -r[0] / r[3], prim: -2, u: 0., v: 0., nx: -1., ny: 0., nz: 0., hit: true, instance: 0 }
            } else {
                ray_host::MISS
            }
        }),
    );
    // a 4 x 4 two-sided rect at x = -3, radiance 1
    LIGHT.with(|l| *l.borrow_mut() = vec![-3., -2., -2., 0., 0., 4., 0., 0., 0., 0., 4., 0., 1., 1., 1., 16.]);
    let mut scene = facts();
    scene.volume = true;
    scene.bounces = 2;
    let volume = rays_pathtracer::volume::Volume {
        dye: None,
        look: Default::default(),
        resolution: [9, 1, 1],
        origin: [-2., -50., -50.],
        size: [1., 100., 100.],
        density: Arc::new(vec![1.; 9]),
        absorption: [0.25, 0.6, 1.2],
        scattering: [0.; 3],
        spectral: false,
        flow: None,
        anisotropy: 0.,
        temperature: None,
    };
    let n = 16384;
    let eye = [-0.5, 0.5, 0.5];
    let nee = trace_box(&scene, &volume, eye, n, [0.; 3]);
    scene.bsdf_only = true;
    let crossing = trace_box(&scene, &volume, eye, n, [0.; 3]);
    LIGHT.with(|l| *l.borrow_mut() = vec![-3., 0.495, 0.495, 0., 0., 0.01, 0., 0., 0., 0., 0.01, 0., 1., 1., 1., 0.0001]);
    for channel in 0..3 {
        let sum = |pixels: &[f64]| pixels.chunks_exact(4).map(|p| p[channel]).sum::<f64>();
        let (a, b) = (sum(&nee), sum(&crossing));
        assert!(a > 0.01 * n as f64, "the plane must receive light");
        // BSDF-only sampling of this light: about 1.2% relative standard error at 16384 samples.
        assert!((b / a - 1.).abs() < 0.05, "channel {channel}: crossing {b} vs next-event {a}");
    }
}

fn traced_temperature_emission() {
    use flow_check::ray_host;
    ray_host::register(1, Arc::new(|_| ray_host::MISS));
    let mut scene = facts();
    scene.volume = true;
    scene.volume_emission = true;
    scene.lights = 0;
    scene.bounces = 1;
    let tint = [1., 0.5, 0.25];
    let mut volume = rays_pathtracer::volume::Volume {
        dye: None,
        look: Default::default(),
        resolution: [9, 1, 1],
        origin: [0.; 3],
        size: [2., 1., 1.],
        density: Arc::new(vec![1.; 9]),
        absorption: [0.; 3],
        scattering: [0.; 3],
        spectral: false,
        flow: None,
        anisotropy: 0.,
        temperature: Some(rays_pathtracer::volume::Temperature {
            grid: Arc::new(vec![2.; 9]),
            emission: tint,
            threshold: None,
        }),
    };
    let n = 16384;
    for absorption in [[0.; 3], [0.25, 0.6, 1.2]] {
        volume.absorption = absorption;
        let film = trace_box(&scene, &volume, [-1., 0.5, 0.5], n, [0.; 3]);
        for (channel, sigma) in absorption.into_iter().enumerate() {
            let avg = film.chunks_exact(4).map(|p| p[channel]).sum::<f64>() / n as f64;
            let length = if sigma == 0. {
                2.
            } else {
                -(-2. * sigma).exp_m1() / sigma
            };
            let expected = 2. * tint[channel] * length;
            assert!(
                (avg - expected).abs() < 0.06,
                "channel {channel}: {avg} vs {expected}"
            );
        }
    }
    volume.absorption = [0.; 3];
    volume.density = Arc::new(vec![0.; 9]);
    volume.temperature.as_mut().unwrap().threshold = Some(0.5);
    let film = trace_box(&scene, &volume, [-1., 0.5, 0.5], n, [0.; 3]);
    for (channel, tint) in tint.into_iter().enumerate() {
        let avg = film.chunks_exact(4).map(|p| p[channel]).sum::<f64>() / n as f64;
        assert!(
            (avg - 3. * tint).abs() < 0.06,
            "direct emission channel {channel}: {avg}"
        );
    }
}

fn mixed_scene_strand_shaders() {
    let mut scene = facts();
    scene.lone = false;
    scene.instanced = true;
    scene.curves = Some(emit::Curves::Mixed);
    let t = lisp_kernel::compile(&scene).unwrap();
    let (kernel, _, _) = lisp_kernel::print_kernel(&t, "trace").unwrap();
    assert!(kernel.source.contains("instance_acceleration_structure"));
    assert!(kernel.source.contains("rays_curve_intersect(r.origin"));
    validate_spirv(&kernel, "mixed_scene_tube_and_ribbon", "vulkan1.1spv1.4");

    scene.curves = Some(emit::Curves::Native);
    let t = lisp_kernel::compile(&scene).unwrap();
    let (kernel, _, _) = lisp_kernel::print_kernel(&t, "trace").unwrap();
    assert!(kernel.source.contains("instance_acceleration_structure"));
    assert!(kernel.source.contains("assume_curve_type(curve_type::round)"));

    scene.curves = Some(emit::Curves::Mixed);
    scene.instanced = false;
    scene.skip_triangles = true;
    let t = lisp_kernel::compile(&scene).unwrap();
    let (kernel, _, _) = lisp_kernel::print_kernel(&t, "trace").unwrap();
    assert!(!kernel.source.contains(" scene [[buffer("));
    assert!(kernel.source.contains("rays_curve_intersect(r.origin"));
    validate_spirv(&kernel, "strands_without_triangles", "vulkan1.1spv1.4");
}

fn triangle_strand_shaders() {
    let mut scene = facts();
    scene.curves = Some(emit::Curves::TriangleInstances);
    scene.skip_triangles = true;
    let t = lisp_kernel::compile(&scene).unwrap();
    let (kernel, _, _) = lisp_kernel::print_kernel(&t, "trace").unwrap();
    assert!(kernel.source.contains("instance_acceleration_structure scene_curves"));
    assert!(kernel.source.contains("scene_strands[2u*h.instance_id+1u].w"));
    assert!(!kernel.source.contains("rays_curve_intersect"));
    validate_spirv(&kernel, "triangle_strand_instances", "vulkan1.1spv1.4");
}

fn wavefront_shaders(volume: bool, spectral_flow: bool) {
    let mut scene = facts();
    scene.volume = volume;
    scene.volume_spectral = spectral_flow;
    scene.volume_flow = spectral_flow;
    if !volume {
        scene.curves = Some(emit::Curves::Ribbon);
        scene.skip_triangles = true;
        scene.lights = 1;
        scene.world = true;
        scene.sun = true;
        scene.panels = 1;
        scene.classes = (true, true, true);
    }
    let t = lisp_kernel::compile(&scene).unwrap();
    let mut stages = vec![("wf-gen-pass", 6), ("wf-extend-pass", 2), ("wf-shade-pass", 6),
                          ("wf-accumulate-pass", 1), ("wf-finish-pass", 1)];
    if volume {
        stages.extend([("wf-volume-pass", 5), ("wf-shade-packed-flight-pass", 6)]);
        if spectral_flow {
            stages.push(("trace", 1));
        }
    } else {
        stages.extend([("wf-propose-pass", 14), ("wf-connect-pass", 2),
            ("wf-shade-simple-pass", 6), ("wf-shade-special-pass", 6),
            ("wf-propose-simple-pass", 14), ("wf-propose-special-pass", 14)]);
    }
    for (name, planes) in stages {
        let (kernel, _, _) = lisp_kernel::print_kernel(&t, name).unwrap();
        assert_eq!(kernel.output_widths, vec![4; planes]);
        if matches!(name, "wf-extend-pass" | "wf-shade-pass" | "wf-volume-pass") {
            assert!(kernel.input_uint32[0], "{name} queue stores exact slot IDs");
            assert!(kernel.counts.is_some(), "{name} needs GPU queue count");
        }
        validate_spirv(&kernel, name, "vulkan1.1spv1.4");
    }
    if !volume {
        let (classifier, _, _) = lisp_kernel::print_kernel(&t, "wf-classify-pass").unwrap();
        assert_eq!(classifier.output_widths, [1, 1, 1]);
        assert!(classifier.input_uint32[0]);
        validate_spirv(&classifier, "wavefront_material_classifier", "vulkan1.1spv1.4");
    }
}

fn ribbon_aabb_volume() {
    use rays_math::vec3;
    use rays_pathtracer::mesh_build::strand_bounds;
    let a = [0., 0., 0.];
    let b = [0.05, 0.6, 0.02];
    let radius = 0.02;
    let (lo, hi) = strand_bounds(a, b, radius, true);
    let (tube_lo, tube_hi) = strand_bounds(a, b, radius, false);
    let volume: f64 = (0..3).map(|i| hi[i] - lo[i]).product();
    let tube_volume: f64 = (0..3).map(|i| tube_hi[i] - tube_lo[i]).product();
    assert!(volume < 0.95 * tube_volume);
    let axis = vec3::normalize(vec3::create(b[0], b[1], b[2]));
    let u = vec3::normalize(vec3::cross(axis, vec3::unit_z()));
    let v = vec3::cross(axis, u);
    for angle in 0..360 {
        let (s, c) = (angle as f64).to_radians().sin_cos();
        for endpoint in [a, b] {
            let side = vec3::add(vec3::scale(u, radius * s), vec3::scale(v, radius * c));
            for (i, off) in [side.x, side.y, side.z].into_iter().enumerate() {
                assert!((lo[i]..=hi[i]).contains(&(endpoint[i] + off)));
            }
        }
    }
}

fn strand_instance_frame() {
    use rays_pathtracer::mesh_build::cylinder_frame;
    assert_eq!(cylinder_frame([1., 2., 3.], [1., 6., 3.]), ([1., 4., 3.], [0., 0.25, 0.]));
    let (mid, y) = cylinder_frame([1., 2., 3.], [3., 5., 9.]);
    assert_eq!(mid, [2., 3.5, 6.]);
    let local_y = y[0] + 1.5 * y[1] + 3. * y[2];
    assert!((local_y - 0.5).abs() < 1e-14);
}

/// A medium with every look fact prints and validates; its kernel reads the look's uniforms.
fn volume_look_shader() {
    let mut scene = facts();
    scene.volume = true;
    scene.volume_cubic = true;
    scene.volume_emission = true;
    scene.volume_remap = true;
    scene.volume_blackbody = true;
    scene.volume_dual = true;
    let t = lisp_kernel::compile(&scene).unwrap();
    let (kernel, _, slots) = lisp_kernel::print_kernel(&t, "trace").unwrap();
    for expected in ["voldensity", "volmajorants", "voltemperature"] {
        assert!(slots.iter().flatten().any(|(name, _)| name == expected));
    }
    validate_spirv(&kernel, "trace_look", "vulkan1.1spv1.4");
}

fn volume_trace_shader() {
    let mut scene = facts();
    scene.volume = true;
    scene.volume_emission = true;
    let t = lisp_kernel::compile(&scene).unwrap();
    let (kernel, _, slots) = lisp_kernel::print_kernel(&t, "trace").unwrap();
    for expected in ["voldensity", "volmajorants", "voltemperature"] {
        assert!(slots.iter().flatten().any(|(name, _)| name == expected));
    }
    validate_spirv(&kernel, "trace", "vulkan1.1spv1.4");
}

/// The whole tracer with a two-dye slab and a forward-peaked grey scatter: each channel sees exp(-tau_rgb)
/// of the dyes' absorption however often it scatters.
fn traced_two_dye_slab() {
    use flow_check::ray_host;
    ray_host::register(1, Arc::new(|_| ray_host::MISS));
    let mut scene = facts();
    scene.volume = true;
    scene.volume_dye = true;
    scene.lights = 0;
    scene.bounces = 32;
    let (volume, absorb, _) = two_dye_slab();
    let n = 8192;
    let film = trace_box(&scene, &volume, [-1., 0.5, 0.5], n, [1.; 3]);
    for (channel, sigma) in absorb.into_iter().enumerate() {
        let avg = film.chunks_exact(4).map(|p| p[channel]).sum::<f64>() / n as f64;
        let expected = (-2. * sigma).exp();
        assert!((avg - expected).abs() < 0.015, "channel {channel}: {avg} vs {expected}");
    }
}

fn volume_dye_shader() {
    let mut scene = facts();
    scene.volume = true;
    scene.volume_dye = true;
    let t = lisp_kernel::compile(&scene).unwrap();
    // the walk with dyes (trace) and the wavefront medium pass; the shading passes reuse medium-shadow
    for name in ["trace", "wf-volume-pass"] {
        let (kernel, _, slots) = lisp_kernel::print_kernel(&t, name).unwrap();
        for expected in ["voldye", "voldyemajorants"] {
            assert!(slots.iter().flatten().any(|(n, _)| n == expected), "{name} binds {expected}");
        }
        validate_spirv(&kernel, name, "vulkan1.1spv1.4");
    }
}

fn scene_volume_adapter() {
    use rays::{scene3, volume as source};
    use rays_math::{mat4, vec3};
    use rays_pathtracer::volume::{SceneVolumeError, from_scene};

    let temp = Arc::new(vec![-1., 2.]);
    let grid = source::create(
        [2, 1, 1],
        vec3::create(1., 2., 3.),
        vec3::create(4., 5., 6.),
        Arc::new(vec![0.25, 0.75]),
        Some(temp.clone()),
    )
    .unwrap();
    let mut medium = source::default_medium();
    medium.absorption = vec3::create(0.1, 0.2, 0.3);
    medium.scattering = vec3::create(0.4, 0.4, 0.4);
    medium.phase_g = 0.25;
    medium.density_scale = 2.;
    medium.emission = source::emission(vec3::create(1., 0.5, 0.25), 3., 0.5).unwrap();
    let node = scene3::volume(Some(medium), grid.clone());
    let make = |nodes| scene3::create(None, None, None, None, nodes).unwrap();
    let placement = mat4::of_rows(
        (2., 0., 0., 10.),
        (0., 3., 0., 20.),
        (0., 0., 4., 30.),
        (0., 0., 0., 1.),
    );
    let scene = make(vec![scene3::transform(placement, vec![node.clone()])]);
    let actual = from_scene(&scene).unwrap().unwrap();
    assert_eq!(actual.resolution, [2, 1, 1]);
    assert_eq!(actual.origin, [12., 26., 42.]);
    assert_eq!(actual.size, [8., 15., 24.]);
    assert_eq!(*actual.density, [0.5, 1.5]);
    assert_eq!(actual.absorption, [0.1, 0.2, 0.3]);
    assert_eq!(actual.scattering, [0.4; 3]);
    assert_eq!(actual.anisotropy, 0.25);
    actual.majorants().unwrap();
    let t = actual.temperature.unwrap();
    assert!(Arc::ptr_eq(&t.grid, &temp));
    assert_eq!(t.emission, [3., 1.5, 0.75]);
    assert_eq!(t.threshold, Some(0.5));

    let rotation = mat4::of_rows(
        (0., -1., 0., 0.),
        (1., 0., 0., 0.),
        (0., 0., 1., 0.),
        (0., 0., 0., 1.),
    );
    let rotated = make(vec![scene3::transform(rotation, vec![node.clone()])]);
    assert_eq!(
        from_scene(&rotated).unwrap_err(),
        SceneVolumeError::Transform
    );
    assert_eq!(
        from_scene(&make(vec![node.clone(), node])).unwrap_err(),
        SceneVolumeError::Multiple
    );
    assert!(from_scene(&scene3::empty()).unwrap().is_none());
}

fn main() {
    harness::run_groups(&[(
        "volume",
        &[
            ("majorant_includes_halo", majorant_includes_halo),
            ("ratio_matches_beer_lambert", ratio_matches_beer_lambert),
            ("spectral_slab", spectral_slab),
            ("cubic_slab_suppresses_cell_frequency", cubic_slab_suppresses_cell_frequency),
            ("cubic_slab_transmittance", cubic_slab_transmittance),
            ("prefilter_suppresses_two_cell_power_on_tilted_sheet", prefilter_suppresses_two_cell_power_on_tilted_sheet),
            ("flow_detail_resets", flow_detail_resets),
            ("sparse_brick_crossing", sparse_brick_crossing),
            ("white_furnace", white_furnace),
            ("dye_slab_matches_beer_lambert", dye_slab_matches_beer_lambert),
            ("dye_tables_bound_and_validate", dye_tables_bound_and_validate),
            ("traced_two_dye_slab", traced_two_dye_slab),
            ("volume_dye_shader", volume_dye_shader),
            ("device_kernels", device_kernels),
            ("volume_free_kernel_bytes", volume_free_kernel_bytes),
            ("dyeless_volume_kernel_bytes", dyeless_volume_kernel_bytes),
            ("volume_binding_inputs", volume_binding_inputs),
            ("scene_volume_adapter", scene_volume_adapter),
            ("traced_medium", traced_medium),
            ("traced_absorbing_scatter", traced_absorbing_scatter),
            ("traced_crossing_matches_nee", traced_crossing_matches_nee),
            ("traced_medium_shadow", traced_medium_shadow),
            ("traced_temperature_emission", traced_temperature_emission),
            ("volume_trace_shader", volume_trace_shader),
            ("volume_look_shader", volume_look_shader),
            ("look_transport", look_transport),
            ("density_cutoff_follows_trilinear_reconstruction", density_cutoff_follows_trilinear_reconstruction),
            ("mixed_scene_strand_shaders", mixed_scene_strand_shaders),
            ("triangle_strand_shaders", triangle_strand_shaders),
            ("wavefront_surface_shaders", || wavefront_shaders(false, false)),
            ("wavefront_volume_shaders", || wavefront_shaders(true, false)),
            ("spectral_flow_shaders", || wavefront_shaders(true, true)),
            ("ribbon_aabb_volume", ribbon_aabb_volume),
            ("strand_instance_frame", strand_instance_frame),
        ],
    )]);
}
