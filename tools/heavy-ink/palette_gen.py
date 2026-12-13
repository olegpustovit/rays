"""Palette round: build heavy-ink sketches with three per-voxel dye colours (scene/volume :dye0/1/2_absorption).

Puffs are split across the solver's three dye channels (puff k -> channel k % 3), so each channel is one ink
colour and colliding puffs mix subtractively in the path tracer. Builds on turb_gen.build(cfg).
"""
import pathlib, re, sys
HERE = pathlib.Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import turb_gen as g

PALETTES = {
    # name: (dye0 absorption, dye1 absorption, dye2 absorption)  (channel 0/1/2 = puffs k%3 == 0/1/2)
    "mgc": ([7.0, 0.9, 0.4], [0.5, 7.0, 1.2], [0.4, 1.2, 7.0]),   # cyan, magenta, gold
    "bo":  ([6.0, 4.0, 0.6], [0.3, 2.5, 7.0], [0.4, 1.2, 7.0]),   # deep blue, orange, (unused third)
    "rt":  ([0.4, 7.0, 7.0], [7.0, 1.2, 1.0], [0.4, 1.2, 7.0]),   # red, teal, (unused third)
}

def _sum(names):
    expr = names[0]
    for n in names[1:]:
        expr = "(+ %s %s)" % (expr, n)
    return expr

def _vec(a):
    return "[%.2f %.2f %.2f]" % tuple(a)

def split_dyes(t, K):
    """Replace the single-colour dye vector with one dye channel per puff group (k % 3)."""
    groups = [[], [], []]
    for k in range(32):
        groups[k % 3].append("d%d" % k)
    pat = re.compile(r"\(\* \(\* ([\d.]+) total\) \[0\.15 0\.55 0\.95\]\)")
    m = pat.search(t)
    assert m, "dye vector not found"
    Kv = m.group(1)
    new = "[(* %s %s) (* %s %s) (* %s %s)]" % (Kv, _sum(groups[0]), Kv, _sum(groups[1]), Kv, _sum(groups[2]))
    return pat.sub(lambda _: new, t, count=1)

def scene_dyes(t, pal):
    a0, a1, a2 = PALETTES[pal]
    t = g._rep(t, ":absorption (* extinction_gain [3.13 1.28 0.095])",
               ":absorption [0.0 0.0 0.0] :dye0_absorption %s :dye1_absorption %s :dye2_absorption %s"
               % (_vec(a0), _vec(a1), _vec(a2)))
    return t

def build_palette(cfg, pal):
    t = g.build(cfg)
    K = cfg.get("K", 480.0 if cfg.get("imp", False) else 120.0)
    t = split_dyes(t, K)
    t = scene_dyes(t, pal)
    return t

def write_palette(cfg, pal):
    name = "%s_%s" % (cfg["name"], pal)
    cfg = dict(cfg, name=name, note=cfg.get("note", "") + " Palette %s, three dye channels." % pal)
    path = g.OUT / ("heavy_ink_turb_%s.rays" % name)
    path.write_text(build_palette(cfg, pal), encoding="utf-8")
    return path

if __name__ == "__main__":
    print("palette_gen: import and call write_palette(cfg, pal)")
