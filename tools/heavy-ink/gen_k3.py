"""K3 combo: 12 staggered impulse puffs (frames 0-60), inlet 60, dye K 240, conf 8, ambient 0.5, weight 1,
default viscosity, domain ~30% wider in x and z (nothing reaches a wall by frame 120). Writes K3 sketches,
palette variants (puff k -> dye channel k % 3), the 0.8x grid, and the four lighting looks.
"""
import sys, pathlib
HERE = pathlib.Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import turb_gen as g, palette_gen as p, looks_gen as L

KEEP = [0, 2, 5, 8, 10, 13, 16, 18, 21, 24, 26, 29]
DOMAIN = (-1.105, -1.4, -0.495, 2.21, 2.0, 0.99)  # 1.7 x 0.76 -> 2.21 x 0.99 (+30%); y unchanged
K3 = dict(g.BASE, name="k3", imp=True, V=60.0, K=240.0, conf=8.0, amp=0.5, weight=1.0,
          keep=KEEP, tstart=60.0, res=(334, 302, 148), domain=DOMAIN,
          note="K3: 12 impulse puffs staggered over frames 0-60, inlet 60, dye K 240, confinement 8, ambient 0.5, weight 1.")

if __name__ == "__main__":
    print(g.write(K3))
    print(g.write(dict(K3, name="k3_8", res=(484, 438, 192), note="K3 at 0.8x of the wide grid (484x438x192).")))
    for pal in ("mgc", "bo", "rt"):
        print(p.write_palette(K3, pal))
    for nm, cfg in L.looks(K3):
        print(g.write(cfg))
