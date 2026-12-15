"""Memory probe: the long-render sketch on the K3 base grid (334x302x148) instead of 0.8x (484x438x192)."""
import pathlib, sys
HERE = pathlib.Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import palette_gen as p
import gen_long as L

if __name__ == "__main__":
    print(p.write_palette(dict(L.LONG, name="longlo", res=(334, 302, 148)), "cmy5"))
