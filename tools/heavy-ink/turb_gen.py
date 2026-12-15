"""Generate heavy-ink turbulence test sketches from template_wide_mb09.rays.

Each variant is a plain Lisp sketch (one ink step per frame, dt 0.022). Levers are set by cfg keys;
see VARIANTS at the bottom for the round definitions. Writes sketches/heavy_ink_turb_<name>.rays.
"""
import pathlib, re, sys

ROOT = pathlib.Path(__file__).resolve().parents[2]
TEMPLATE = ROOT / "tools" / "heavy-ink" / "template_wide_mb09.rays"
OUT = ROOT / "sketches"

AMB_DEFS = """  ; Ambient tank motion: divergence-free curl of seeded noise, used only as the coarse velocity seed.
  (defn pot_x :context value [(p : vec3)] (- (noise3 p :seed 11 :octaves 2 :lacunarity 2.0 :gain 0.5) 0.5))
  (defn pot_y :context value [(p : vec3)] (- (noise3 p :seed 23 :octaves 2 :lacunarity 2.0 :gain 0.5) 0.5))
  (defn pot_z :context value [(p : vec3)] (- (noise3 p :seed 37 :octaves 2 :lacunarity 2.0 :gain 0.5) 0.5))
  (defn curl_v :context value [(p : vec3) (h : float)]
    (let* [cx (- (/ (- (pot_z [p.x (+ p.y h) p.z]) (pot_z [p.x (- p.y h) p.z])) (* 2.0 h))
                 (/ (- (pot_y [p.x p.y (+ p.z h)]) (pot_y [p.x p.y (- p.z h)])) (* 2.0 h)))
           cy (- (/ (- (pot_x [p.x p.y (+ p.z h)]) (pot_x [p.x p.y (- p.z h)])) (* 2.0 h))
                 (/ (- (pot_z [(+ p.x h) p.y p.z]) (pot_z [(- p.x h) p.y p.z])) (* 2.0 h)))
           cz (- (/ (- (pot_y [(+ p.x h) p.y p.z]) (pot_y [(- p.x h) p.y p.z])) (* 2.0 h))
                 (/ (- (pot_x [p.x (+ p.y h) p.z]) (pot_x [p.x (- p.y h) p.z])) (* 2.0 h)))]
      [cx cy cz]))
  (defn ambient_flow :context sop [(res : vec3) (origin : vec3) (size : vec3) (amp : float)]
    (let* [s (volume_shape res origin size)]
      (sop/volume_pack (assoc s :velocity (exact (grid_map s (fn [(p : vec3)] (* amp (curl_v p 0.02)))))))))

"""

# Single-grid helpers: velocity and dye on one grid, for sop/ink_solve (cubic velocity sampler).
SINGLE_DEFS = """  (defn still_both :context sop [(res : vec3) (origin : vec3) (size : vec3)]
    (let* [s (volume_shape res origin size)]
      (sop/volume_pack (assoc (assoc s :velocity (exact (grid_map s (fn [(p : vec3)] (* p 0.0)))))
                              :dye (exact (grid_map s (fn [(p : vec3)] (* p 0.0))))))))

"""


def _rep(t, old, new, count=1):
    n = t.count(old)
    assert n == count, ("expected %d got %d" % (count, n), old[:80])
    return t.replace(old, new)


def build(cfg):
    t = TEMPLATE.read_text(encoding="utf-8")
    nx, ny, nz = cfg["res"]
    t = _rep(t, "(nx : float 418.0) (ny : float 494.0) (nz : float 188.0)",
             "(nx : float %d.0) (ny : float %d.0) (nz : float %d.0)" % (nx, ny, nz))
    sub = cfg.get("sub", 1)  # sim sub-steps per output frame (frame/index counts sub-states)
    t = _rep(t, "(dt : float 0.00275)", "(dt : float %.6f)" % (0.022 / sub))
    t = _rep(t, "(weight : float 1.0)", "(weight : float %.3f)" % cfg.get("weight", 1.0))
    t = _rep(t, "(viscosity : float 0.0006)", "(viscosity : float %.5f)" % cfg.get("visc", 0.0006))
    imp = cfg.get("imp", False)
    R = cfg.get("R", 1.0 if imp else 8.0) * cfg.get("sub", 1)
    T = cfg.get("T", 1.5 if imp else 10.0) * cfg.get("sub", 1)
    t = _rep(t, "(/ (- frame start) 64.0)", "(/ (- frame start) %.2f)" % R)
    t = _rep(t, "(/ (- (+ start dur) frame) 80.0)", "(/ (- (+ start dur) frame) %.2f)" % T)
    pat = re.compile(r"(release p frame \[[^\]]*\] \[[^\]]*\]) ([\d.]+) ([\d.]+)\)")
    k = [0]
    smode = cfg.get("starts", "frames10")

    def sub(m):
        idx = k[0] % 32
        k[0] += 1
        s_sub = float(m.group(2))
        if cfg.get("tstart") is not None:
            start = cfg["tstart"] * s_sub / 2601.6  # releases spread over frames 0-tstart
        elif smode == "frames10":
            start = 10.0 * s_sub / 2601.6  # releases spread over frames 0-10
        else:
            start = s_sub / 8.0 * cfg.get("start_scale", 0.25)
        dur = (3 + ((idx * 5) % 6)) if imp else float(m.group(3)) / 8.0
        dur = dur * cfg.get("sub", 1)
        start = start * cfg.get("sub", 1)
        if cfg.get("keep") is not None and idx not in cfg["keep"]:
            dur = 0.0  # puff removed from this variant
        return "%s %.3f %.1f)" % (m.group(1), start, float(dur))

    t = pat.sub(sub, t)
    assert k[0] == 64, k[0]
    K = cfg.get("K", 480.0 if imp else 120.0)
    noise = cfg.get("noise", 0.0)
    if noise > 0:
        t = _rep(t, "(* 120.0 total)", "(* %.1f (* total (+ 1.0 (* %.3f (- (noise3 (* p 5.0) :seed 53 :octaves 3 :lacunarity 2.0 :gain 0.5) 0.5)))))" % (K, noise))
    else:
        t = _rep(t, "(* 120.0 total)", "(* %.1f total)" % K)
    t = _rep(t, "(* 10.0 (inlet p))", "(* %.2f (inlet p))" % cfg.get("V", 60.0 if imp else 10.0))
    single = cfg.get("single", False)
    if single:
        # rebuild ink graph around sop/ink_solve (single grid, cubic velocity, limited dye)
        head = t.index("  (graph ink :context sop")
        tail = t.index("  (graph scene")
        ink_src_start = t.index("  (defn ink_source")
        ink_src_end = t.index("  ; The fine dye grid")
        block = t[ink_src_start:ink_src_end]
        cut = block.index("(if flow")
        vel = "(exact (grid_map s (fn [(p : vec3)] (* 10.0 (inlet p)))))"
        both = block[:cut].replace("(defn ink_source", "(defn ink_both") + (
            "(sop/volume_pack (assoc (assoc s :velocity " + vel + ") :dye (exact (grid_map s dye))))))" + "\n\n")
        if cfg.get("V") is not None:
            both = both.replace("(* 10.0 (inlet p))", "(* %.2f (inlet p))" % cfg["V"])
        if noise > 0:
            pass  # noise already applied to the template text above; ink_both copies the same dye lambda
        graph = """  (graph ink :context sop [(nx : float %d.0) (ny : float %d.0) (nz : float %d.0) (weight : float %.3f) (sweeps : int 8) (dt : float 0.022) (viscosity : float 0.0)]
    (let* [res [nx ny nz]
           origin [-0.85 -1.4 -0.38]
           size [1.7 2.0 0.76]]
      (sop/ink_solve (still_both res origin size)
                     (ink_both res origin size false)
                     :dt dt
                     :weight weight
                     :sweeps sweeps
                     :tier_b true
                     :advection "cubic"
                     :confinement %.2f
                     :dye_advection "limited")))

""" % (nx, ny, nz, cfg.get("weight", 1.0), cfg.get("conf", 0.0))
        t = t[:head] + SINGLE_DEFS + both + graph + t[tail:]
    else:
        t = _rep(t, ":confinement 0.0", ":confinement %.2f" % cfg.get("conf", 0.0))
        adv = cfg.get("adv", "maccormack")
        if adv != "maccormack":
            t = _rep(t, ':dye_advection "maccormack"', ':dye_advection "%s"' % adv)
        if cfg.get("detail", 0.0) > 0:
            t = _rep(t, ":detail_strength 0.0", ":detail_strength %.2f" % cfg["detail"])
        amp = cfg.get("amp", 0.0)
        if amp > 0:
            t = _rep(t, "(still_water coarse origin size true)", "(ambient_flow coarse origin size %.4f)" % amp)
            t = _rep(t, "  (graph ink :context sop", AMB_DEFS + "  (graph ink :context sop")
    if "domain" in cfg:
        ox, oy, oz, sx, sy, sz = cfg["domain"]
        t = _rep(t, "origin [-0.85 -1.4 -0.38]", "origin [%.3f %.3f %.3f]" % (ox, oy, oz))
        t = _rep(t, "size [1.7 2.0 0.76]", "size [%.3f %.3f %.3f]" % (sx, sy, sz))
    tgt = cfg.get("target", [0.0, -0.74, 0.0])
    fov = cfg.get("fov", 0.46)
    t = _rep(t, ":target [0.0 -0.74 0.0]", ":target [%.3f %.3f %.3f]" % tuple(tgt), count=2)
    t = _rep(t, ":fov 0.46", ":fov %.3f" % fov, count=2)
    if "scat" in cfg:
        t = _rep(t, ":scattering [65.8 65.8 65.8]", ":scattering [%.2f %.2f %.2f]" % ((cfg["scat"],) * 3))
    if "absorb" in cfg:
        t = _rep(t, "[3.13 1.28 0.095]", cfg["absorb"])
    if "lights" in cfg:
        a = t.index("           key (scene/light")
        b = t.index("           sky (scene/world")
        t = t[:a] + cfg["lights"] + t[b:]
        t = _rep(t, "(scene/merge tank camera portrait key fill sky)", "(scene/merge tank camera portrait %s sky)" % cfg.get("light_names", "key fill"))
    if "bg" in cfg:
        t = _rep(t, ":background_color [0.006 0.012 0.023]", ":background_color %s" % cfg["bg"])
    if "bg_mode" in cfg:
        t = _rep(t, ':background "Color"', ':background "%s"' % cfg["bg_mode"])
    if "gradient" in cfg:
        z, h, n = cfg["gradient"]
        t = _rep(t, ":zenith [0.008 0.022 0.046]", ":zenith %s" % z)
        t = _rep(t, ":horizon [0.008 0.022 0.046]", ":horizon %s" % h)
        t = _rep(t, ":nadir [0.008 0.022 0.046]", ":nadir %s" % n)
    t = re.sub(r"\(workspace \S+", "(workspace turb_" + cfg["name"], t, count=1)
    head = "; Heavy-ink turbulence test %s. %s\n" % (cfg["name"], cfg.get("note", ""))
    return head + t


def write(cfg):
    path = OUT / ("heavy_ink_turb_%s.rays" % cfg["name"])
    path.write_text(build(cfg), encoding="utf-8")
    return path


BASE = {"res": (256, 302, 114), "target": [0.0, -0.55, 0.0], "fov": 0.62}
VARIANTS = [
    dict(BASE, name="r0", note="Round 2 base: starts 0-10 frames, wide-tank camera re-aimed mid-fall."),
    dict(BASE, name="r1", visc=0.0, note="Viscosity 0."),
    dict(BASE, name="r2", conf=8.0, note="Confinement 8."),
    dict(BASE, name="r3", conf=20.0, note="Confinement 20."),
    dict(BASE, name="r4", amp=0.3, note="Ambient curl seed 0.3."),
    dict(BASE, name="r5", amp=0.8, note="Ambient curl seed 0.8."),
    dict(BASE, name="r6", weight=2.0, note="Dye weight x2 (buoyancy)."),
    dict(BASE, name="r7", weight=4.0, note="Dye weight x4 (buoyancy)."),
    dict(BASE, name="r8", imp=True, V=60.0, note="Impulses 3-8 frames, inlet 60, dye x480."),
    dict(BASE, name="r9", single=True, note="Single grid sop/ink_solve: cubic velocity advection, limited dye, MacCormack via multigrid."),
]

if __name__ == "__main__":
    names = sys.argv[1:]
    for v in VARIANTS:
        if names and v["name"] not in names:
            continue
        print(write(v))
