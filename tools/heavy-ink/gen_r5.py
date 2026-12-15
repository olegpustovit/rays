"""Round 5 finals-track: CMY looks at 0.8x grid, 16 evenly spread puffs, dye x5, scattering 38, FOV 0.85.
"""
import pathlib, sys
HERE = pathlib.Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import turb_gen as g
import palette_gen as p
import gen_k4 as G

KEEP16 = list(range(0, 32, 2))  # 16 puffs, evenly spread (every other release), CMY split by k % 3
p.PALETTES["cmy5"] = ([35.0, 4.5, 2.0], [2.5, 35.0, 6.0], [2.0, 6.0, 35.0])  # dye x5 over round-4 base

CAM = dict(target=[0.22, -0.05, 0.0], fov=0.85)

def build(name, look):
    cfg = dict(G.K3, name=name, res=(484, 438, 192), keep=KEEP16, scat=38.0,
               target=CAM["target"], fov=CAM["fov"], note="Round 5 final-track CMY, look %s, 16 puffs, 0.8x grid, scat 38, dye x5." % look,
               **G.LOOKS[look])
    cfg.pop("name", None) if False else None
    return p.write_palette(cfg, "cmy5")

if __name__ == "__main__":
    print(build("r5a", "A"))
    print(build("r5b", "B"))
