
import re, sys, pathlib
SRC = pathlib.Path("C:/Users/snowbear/projects/rays-vol-heavyink/sketches/wide_mb_09.rays")
OUT = pathlib.Path("C:/Users/snowbear/projects/rays-vol-heavyink/sketches")

AMB = """  ; Ambient tank motion: divergence-free curl of seeded noise, used only as the coarse velocity seed.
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

def make(name, imp=False, conf=0.0, amp=0.0, noise=0.0, start_scale=0.25, K=None, V=None, R=None, T=None, note=""):
    t = SRC.read_text(encoding="utf-8")
    def rep1(old, new):
        nonlocal t
        assert t.count(old) == 1, ("expected one", old, t.count(old))
        t = t.replace(old, new)
    rep1("(nx : float 418.0) (ny : float 494.0) (nz : float 188.0)", "(nx : float 256.0) (ny : float 302.0) (nz : float 114.0)")
    rep1("(dt : float 0.00275)", "(dt : float 0.022)")
    R = R if R is not None else (1.0 if imp else 8.0)
    T = T if T is not None else (1.5 if imp else 10.0)
    rep1("(/ (- frame start) 64.0)", "(/ (- frame start) %.2f)" % R)
    rep1("(/ (- (+ start dur) frame) 80.0)", "(/ (- (+ start dur) frame) %.2f)" % T)
    # puff timing: sub-step units -> frames, starts compressed for the short test clip
    pat = re.compile(r"(release p frame \[[^\]]*\] \[[^\]]*\]) ([\d.]+) ([\d.]+)\)")
    k = [0]
    def sub(m):
        idx = k[0] % 32
        k[0] += 1
        start = float(m.group(2)) / 8.0 * start_scale
        dur = (3 + ((idx * 5) % 6)) if imp else float(m.group(3)) / 8.0
        return "%s %.3f %.1f)" % (m.group(1), start, float(dur))
    t = pat.sub(sub, t)
    assert k[0] == 64, k[0]
    K = K if K is not None else (480.0 if imp else 120.0)
    V = V if V is not None else (25.0 if imp else 10.0)
    rep1("(* 120.0 total)", "(* %.1f total)" % K if noise == 0 else
         "(* %.1f (* total (+ 1.0 (* %.3f (- (noise3 (* p 5.0) :seed 53 :octaves 3 :lacunarity 2.0 :gain 0.5) 0.5)))))" % (K, noise))
    rep1("(* 10.0 (inlet p))", "(* %.2f (inlet p))" % V)
    rep1(":confinement 0.0", ":confinement %.2f" % conf)
    if amp > 0:
        rep1("(still_water coarse origin size true)", "(ambient_flow coarse origin size %.4f)" % amp)
        rep1("  (graph ink :context sop", AMB + "  (graph ink :context sop")
    t = re.sub(r"\(workspace \S+", "(workspace turb_" + name, t, count=1)
    head = "; Turbulence test %s. %s\n" % (name, note)
    OUT.joinpath("heavy_ink_turb_%s.rays" % name).write_text(head + t, encoding="utf-8")
    print("wrote", name, "imp", imp, "conf", conf, "amp", amp, "noise", noise, "R", R, "T", T, "K", K, "V", V)

if __name__ == "__main__":
    make("a", note="Baseline: wide puffs, frame units, 1 step per frame, starts x0.25.")
    make("b", imp=True, note="Impulse puffs 3-8 frames, sharp taper, inlet 25, dye x480.")
    make("c", conf=3.0, note="Baseline plus vorticity confinement 3.")
    make("d", amp=0.05, note="Baseline plus ambient curl-noise velocity seed, amp 0.05.")
    make("e", noise=0.5, note="Baseline plus seeded dye noise at release, amp 0.5.")
