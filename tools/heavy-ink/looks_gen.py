"""Lighting/colour looks for the K combo (single RGB absorption per volume, no dye channels).

Four looks: (1) deep magenta, strong backlight + dim front key; (2) gold/amber with warm key + cool cyan rim;
(3) cyan on near-black with a top-down light; (4) blue-violet on a light gradient with a backlight.
"""
import pathlib, sys
HERE = pathlib.Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import turb_gen as g

def _light(name, translate, target, color, intensity, w=1.0, h=1.0, shape="Directional"):
    return ('           %s (scene/light :name "%s" :shape "%s" :translate [%s] :target [%s] :color "%s" :intensity %.3f :width %.2f :height %.2f)\n'
            % (name, name, shape, " ".join("%.2f" % x for x in translate), " ".join("%.2f" % x for x in target), color, intensity, w, h))

def looks(kc):
    """kc: base K-combo cfg. Returns list of (name, cfg)."""
    tgt = [0.0, -0.6, 0.0]
    L1 = (_light("key", [0.4, 0.6, 2.5], tgt, "#ffffff", 0.12)
          + _light("back", [0.3, 0.5, -2.5], tgt, "#ff9ad5", 1.4, 2.0, 2.0))
    L2 = (_light("key", [-1.6, 0.9, 1.4], tgt, "#ffb868", 0.6)
          + _light("rim", [2.2, 0.4, -1.8], tgt, "#6fe6ff", 1.1, 1.5, 1.5))
    L3 = _light("top", [0.0, 3.0, 0.01], tgt, "#ffffff", 1.6, 1.2, 1.2)
    L4 = _light("back", [0.2, 0.3, -2.4], tgt, "#c9b8ff", 1.3, 2.0, 2.0)
    return [
        ("look1_magenta", dict(kc, name="look1", absorb="[3.0 22.0 3.0]", lights=L1, light_names="key back",
                              note="Look 1: deep magenta, strong backlight, dim front key.")),
        ("look2_gold", dict(kc, name="look2", absorb="[1.0 3.5 22.0]", lights=L2, light_names="key rim",
                           note="Look 2: gold/amber, warm key, cool cyan rim.")),
        ("look3_cyan", dict(kc, name="look3", absorb="[22.0 3.5 2.0]", lights=L3, light_names="top",
                           bg="[0.004 0.006 0.010]", note="Look 3: cyan on near-black, top-down light, hard shadows.")),
        ("look4_violet", dict(kc, name="look4", absorb="[7.0 14.0 1.5]", lights=L4, light_names="back",
                             bg_mode="Environment", gradient=("[0.92 0.93 0.97]", "[0.80 0.82 0.92]", "[0.55 0.56 0.68]"),
                             note="Look 4: blue-violet on a light gradient, backlight.")),
    ]

if __name__ == "__main__":
    kc = dict(g.BASE, name="k", imp=True, V=60.0, conf=8.0, amp=0.3, visc=0.0, weight=2.0,
              note="K combo: impulses, confinement 8, ambient 0.3, dye weight 2, viscosity 0.")
    for nm, cfg in looks(kc):
        print(g.write(cfg))
