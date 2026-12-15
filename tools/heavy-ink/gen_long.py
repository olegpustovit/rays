"""Long render (round 8): B navy look, CMY x5 palette, 0.8x grid, 16 puffs over output frames 0-170,
4 sub-steps per output frame (all traced; sub-state n = time n/4 frames), scattering 38, FOV 0.85.
"""
import pathlib, sys
HERE = pathlib.Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import turb_gen as g
import palette_gen as p
import gen_k4 as G
import gen_r5 as R5

SUB = 4
LONG = dict(G.K3, name="longb", res=(484, 438, 192), keep=R5.KEEP16, scat=38.0, sub=SUB,
            tstart=170.0, target=[0.22, -0.27, 0.0], fov=1.0,  # round 8: wider FOV and lower target so the late plume stays in frame
            note="Long render B: 16 puffs over output frames 0-170, 4 sub-steps per frame, 0.8x grid, navy CMY x5.",
            **G.LOOKS["B"])

if __name__ == "__main__":
    print(p.write_palette(LONG, "cmy5"))
