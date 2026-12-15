//! Each path slot is six vec4s. Hits and flights are separate vec4 planes indexed by queue lane.
use std::fmt::Write as _;

const STAGES: &str = include_str!("../wavefront.rays");
const HIT: &str = "{:t float :prim int :u float :v float :normal vec3 :hit bool :instance int}";
const FLIGHT: &str = "{:hit bool :t float :rng int :tr vec3 :light vec3}";
const CROSSED: &str = "{:near float :seen vec3 :e vec3}";
const JOBS: [(&str, &str, &str, &str); 4] = [
    ("nee", "ls.wi", "(shadow-limit ls.dist u.robust-rays)", "sr"),
    ("wnee", "sw.d", "1000000000000.", "sr"),
    ("snee", "swi", "1000000000000.", "sr"),
    ("pnee", "wp", "1000000000000.", "sp"),
];

fn split_once<'a>(source: &'a str, marker: &str) -> Result<(&'a str, &'a str), String> {
    let (left, right) = source
        .split_once(marker)
        .ok_or_else(|| format!("wavefront source is missing {marker:?}"))?;
    if right.contains(marker) {
        return Err(format!("wavefront source repeats {marker:?}"));
    }
    Ok((left, right))
}

/// Append wavefront declarations to the already specialized tracer library, before the graph.
/// The baseline uses the original library directly, including its original bounce and trace.
pub fn stage_source(base: &str, with_volume: bool) -> Result<String, String> {
    let (_, after_name) = split_once(base, "\n(defn bounce-step :context value [")?;
    let (bounce, _) = split_once(after_name, "\n(defn firefly :context value ")?;
    let (signature, body) = split_once(bounce, "]\n  (let* [")?;
    let (state_arg, uniform_and_tables) = split_once(signature, ") (time : float) (u : ")?;
    let (uniform, tables) = split_once(uniform_and_tables, ") (lights : ")?;
    let state = state_arg
        .strip_prefix(if with_volume { "(prev : " } else { "(st : " })
        .ok_or("wavefront source and volume specialization disagree")?;
    let (preamble, after_trace) =
        split_once(body, "hit (scene/trace 1 o d minimum 1000000000000. time)\n")?;
    let (common, volume) = split_once(STAGES, "\n;@volume\n")?;
    let mut source = String::from(base);
    source.push('\n');

    let (extra_params, shade) = if with_volume {
        let (legs, _) = split_once(after_trace, "         trans flight\n")?;
        // The leg walk supplies both medium flight and crossed-light terms. Shadow walks
        // stay in shading, where their draws are interleaved with BSDF draws.
        writeln!(source, "(defn wf-flight :context value [(prev : {state}) (u : {uniform}) (lights : (array vec4)) (hit : {HIT})]\n  (let* [{preamble}{legs}]\n    {{:flight flight :crossed crossed :tmax tmax}}))").unwrap();
        (
            format!(" (flight : {FLIGHT}) (crossed : {CROSSED}) (tmax : float)"),
            &after_trace[legs.len()..],
        )
    } else {
        (String::new(), after_trace)
    };
    writeln!(source, "(defn wf-bounce :context value [{signature} (hit : {HIT}){extra_params}]\n  (let* [{preamble}{}{shade}", if with_volume { "source-sphere [0. 0. 0. 0.] " } else { "" }).unwrap();

    let (phase_pack, phase_read, phase_init, hero_pack, hero_draw, hero_rng) = if with_volume {
        (
            "(if st.phase 1. 0.)",
            " :phase (> p.p4.w 0.) :hero p.p5.w",
            " :phase false :hero hero.w",
            "st.hero",
            " hero (medium-hero u.medium.spectral cam.rng)",
            "hero.next",
        )
    } else {
        ("0.", "", "", "0.", "", "cam.rng")
    };
    source.push_str(
        &common
            .replace("$state", state)
            .replace("$uniform", uniform)
            .replace("$phase-pack", phase_pack)
            .replace("$phase-read", phase_read)
            .replace("$phase-init", phase_init)
            .replace("$hero-pack", hero_pack)
            .replace("$hero-draw", hero_draw)
            .replace("$hero-rng", hero_rng),
    );
    source.push('\n');
    if with_volume {
        source.push_str(&volume.replace("$uniform", uniform));
    }

    let (volume_params, flight_read, flight_args) = if with_volume {
        (
            " (v0 : (array vec4)) (v1 : (array vec4)) (v2 : (array vec4)) (v3 : (array vec4)) (v4 : (array vec4))",
            " fv (wf-read-flight v0 v1 v2 v3 v4 lane)",
            " fv.flight fv.crossed fv.tmax",
        )
    } else {
        ("", "", "")
    };
    writeln!(source, "(defn wf-shade :context value [(path : (array vec4)) (h0 : (array vec4)) (h1 : (array vec4)){volume_params} (u : {uniform}) (lights : {tables} (slot : int) (lane : int)]
  (let* [p (wf-read path slot)]
    (if (> p.p5.z 0.)
      (let* [hit (wf-read-hit h0 h1 lane){flight_read}
             st (wf-bounce (wf-unpack p) p.p0.w u lights mats ids inst nrm cols uvs texels pan wmap cdf hit{flight_args})]
        (wf-pack st p.p0.w))
      p)))").unwrap();
    if with_volume {
        writeln!(source, "(defn wf-shade-packed-flight :context value [(path : (array vec4)) (h0 : (array vec4)) (h1 : (array vec4)) (flight : (array vec4)) (u : {uniform}) (lights : {tables} (slot : int) (lane : int)]
          (let* [p (wf-read path slot) hit (wf-read-hit h0 h1 lane) i (int/mul lane 6)
                 fv (wf-unpack-flight (array/nth flight i) (array/nth flight (int/add i 1)) (array/nth flight (int/add i 2))
                         (array/nth flight (int/add i 3)) (array/nth flight (int/add i 4)))
                 st (wf-bounce (wf-unpack p) p.p0.w u lights mats ids inst nrm cols uvs texels pan wmap cdf hit fv.flight fv.crossed fv.tmax)]
            (wf-pack st p.p0.w)))").unwrap();
    } else {
        append_surface_connections(
            &mut source,
            signature,
            state,
            uniform,
            tables,
            preamble,
            shade,
        )?;
        append_material_class(&mut source, uniform, shade)?;
    }
    Ok(source)
}

fn append_material_class(source: &mut String, uniform: &str, shade: &str) -> Result<(), String> {
    let (_, surface) = split_once(shade, "             ; a sphere hit's prim")?;
    let (_, surface) = split_once(surface, "             sphere (int/lt hit.prim 0)")?;
    let (binding, _) = split_once(surface, "             ; the material loads")?;
    writeln!(source, "(defn wf-special-material :context value [(hit : {HIT}) (u : {uniform}) (mats : (array vec4)) (ids : (array int)) (inst : (array vec3))]
      (if hit.hit
        (let* [sphere (int/lt hit.prim 0){binding}
               material (material-at mats mid) e material.emit]
          (or (and u.metallic (not (<= (abs material.metal) 0.)))
              (or (and u.emissive (not (<= (+ (+ (abs e.x) (abs e.y)) (abs e.z)) 0.)))
                  (and (and u.round (not analytic)) (> material.round 0.)))))
        false))").unwrap();
    Ok(())
}

fn append_surface_connections(
    source: &mut String,
    signature: &str,
    state: &str,
    uniform: &str,
    tables: &str,
    preamble: &str,
    shade: &str,
) -> Result<(), String> {
    let zero = "[0. 0. 0. 0.]";
    let mut bounce = shade.to_owned();
    for (name, dir, limit, query) in JOBS {
        let trace =
            format!("{query} (if ready (scene/trace 1 lift {dir} (sphere-exit-min lift {dir} source-sphere exterior) {limit} time) (no-hit))");
        let condition = format!(":e (if (and ready (not {query}.hit))");
        let marker = format!("             {name} (if ");
        let (prefix, rest) = split_once(&bounce, &marker)?;
        let end = rest
            .find(" :e zero})")
            .ok_or("missing disabled light proposal")?
            + " :e zero})".len();
        let (body, rest) = rest.split_at(end);
        let (before, after) = split_once(body, &trace)?;
        let (visibility, energy) = split_once(after, &condition)?;
        let (energy, disabled) = split_once(energy, " :e zero})")?;
        bounce = format!(
            "{prefix}{marker}{before}{visibility}:ray (if ready (wf-shadow-row {dir} {limit}) {zero}) :ready ready :e (if ready{energy} :ray {zero} :ready false :e zero}}){disabled}{rest}"
        );
    }
    let (before, after) = split_once(&bounce, "             lit (+ (+ nee.e wnee.e) snee.e)")?;
    let (_, after) = split_once(after, "             ; dome panels:")?;
    let (panel, remainder) = split_once(after, "             rad3 (+ rad2 pnee.e)\n")?;
    let (_, sample) = split_once(remainder, "             ; BSDF sample")?;
    bounce = format!("{before}             ; dome panels:{panel}             ; BSDF sample{sample}");

    let disabled = (0..8).map(|i| format!(" :s{i} {zero}")).collect::<String>();
    writeln!(
        source,
        "(defn wf-no-proposals :context value [(st : {state})]\n  {{:st st :here false{disabled}}})"
    )
    .unwrap();
    let mut wrapped = String::new();
    let mut starts = bounce.split("{:rng st.rng :o o");
    wrapped.push_str(starts.next().unwrap());
    for fragment in starts {
        let (fields, rest) = fragment
            .split_once('}')
            .ok_or("unclosed wavefront miss state")?;
        write!(
            wrapped,
            "(wf-no-proposals {{:rng st.rng :o o{fields}}}){rest}"
        )
        .unwrap();
    }
    let (before, continuation) = split_once(&wrapped, "        {:rng (if (and ok roulette)")?;
    let (fields, closes) = split_once(continuation, " :rad final-rad :ind final-ind :diffuse-path (or st.diffuse-path (>= s3.v ps)) :cov cov}")?;
    let mut packets = String::new();
    for (i, (name, ..)) in JOBS.iter().enumerate() {
        write!(
            packets,
            " :s{} {name}.ray :s{} (wf-shadow-row {name}.e (if {name}.ready 1. 0.))",
            2 * i,
            2 * i + 1
        )
        .unwrap();
    }
    writeln!(
        source,
        "(defn wf-shadow-row :context value [(v : vec3) (w : float)] [v.x v.y v.z w])"
    )
    .unwrap();
    writeln!(source, "(defn wf-bounce-proposals :context value [{signature} (hit : {HIT})]\n  (let* [{preamble}{before}        {{:st {{:rng (if (and ok roulette){fields} :rad rad1 :ind ind1 :diffuse-path false :cov cov}} :here to-rad{packets}}}{closes}").unwrap();
    let packet_fields = (0..8).map(|i| format!(" :s{i} q.s{i}")).collect::<String>();
    writeln!(source, "(defn wf-propose :context value [(path : (array vec4)) (h0 : (array vec4)) (h1 : (array vec4)) (u : {uniform}) (lights : {tables} (slot : int) (lane : int)]
      (let* [raw (wf-read path slot) q (wf-bounce-proposals (wf-unpack raw) raw.p0.w u lights mats ids inst nrm cols uvs texels pan wmap cdf (wf-read-hit h0 h1 lane)) p (wf-pack q.st raw.p0.w)]
        {{:p0 p.p0 :p1 p.p1 :p2 p.p2 :p3 p.p3 :p4 p.p4 :p5 [p.p5.x p.p5.y p.p5.z (if q.here 1. 0.)]{packet_fields}}}))").unwrap();
    let args = (0..8)
        .map(|i| format!(" (s{i} : vec4)"))
        .collect::<String>();
    writeln!(
        source,
        "(defn wf-visible :context value [(origin : vec4) (ray : vec4) (e : vec4)]
      (if (> e.w 0.)
        (let* [hit (scene/trace 1 (xyz origin) (xyz ray) 0. ray.w origin.w)]
          (if hit.hit [0. 0. 0.] (xyz e)))
        [0. 0. 0.]))
    (defn wf-connect :context value [(o : vec4) (r : vec4) (d : vec4) (flag : vec4){args}]
      (let* [rect (wf-visible o s0 s1)
             world (wf-visible o s2 s3)
             sun (wf-visible o s4 s5)
             panel (wf-visible o s6 s7)
             lit (+ (+ rect world) sun)
             here (> flag.w 0.)
             rad (+ (if here (+ (xyz r) lit) (xyz r)) panel)
             ind (if here (xyz d) (+ (xyz d) lit))]
        {{:p3 [rad.x rad.y rad.z r.w] :p4 [ind.x ind.y ind.z d.w]}}))"
    )
    .unwrap();
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use flow_check::{catalog::Catalog, workspace};
    use flow_syntax::{syntax, value::Value};

    #[test]
    fn wavefront_variants_typecheck_and_preserve_rng() {
        std::thread::Builder::new()
            .stack_size(256 << 20)
            .spawn(|| {
                const VOLUME: &str = concat!(
                    include_str!("../pathtrace_helpers.rays"),
                    include_str!(concat!(env!("OUT_DIR"), "/pathtrace_volume.rays")),
                    include_str!("../resolve_preview.rays"),
                );
                let catalog = Catalog {
                    version: 1,
                    kinds: vec![],
                };
                for (base, library, volume) in [
                    (crate::lisp_kernel::SOURCE, "", false),
                    (VOLUME, crate::lisp_kernel::VOLUME_SOURCE, true),
                ] {
                    assert!(stage_source(base, !volume).is_err());
                    let stages = stage_source(base, volume).unwrap();
                    let generated = stages.strip_prefix(base).unwrap();
                    assert_eq!(generated.contains("(defn wf-volume "), volume);
                    assert_eq!(generated.contains("(medium-track-look "), volume);
                    let text = format!(
                        "(workspace pt {stages}{library}
                        (graph g :context value
                          (let* [rng (wf-rng (wf-rng-row 4278190335 1.))] rng)))"
                    );
                    let forms = syntax::parse(&text).unwrap();
                    let (checked, diagnostics) =
                        workspace::check(&[], true, false, None, &catalog, &forms);
                    assert!(diagnostics.is_empty(), "{diagnostics:?}");
                    let checked = checked.unwrap();
                    let evaluated = flow_eval::r#static(&checked, true, None).unwrap();
                    let (_, values) = evaluated
                        .records
                        .iter()
                        .find(|(path, _)| path == &["g", "rng"])
                        .unwrap();
                    assert!(matches!(values.as_slice(), [(_, Value::Int(4278190335))]));
                }
            })
            .unwrap()
            .join()
            .unwrap();
    }
}
