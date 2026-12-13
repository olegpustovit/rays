
import sys, pathlib
sys.path.insert(0, "C:/Users/snowbear/scratch-heavyink")
import gen_turb as g

def make2(name, visc=None, detail=0.0, adv=None, note="", **kw):
    g.make(name, note=note, **kw)
    p = g.OUT / ("heavy_ink_turb_%s.rays" % name)
    t = p.read_text(encoding="utf-8")
    if visc is not None:
        assert t.count("(viscosity : float 0.0006)") == 1
        t = t.replace("(viscosity : float 0.0006)", "(viscosity : float %.5f)" % visc)
    if adv is not None:
        assert t.count(':dye_advection "maccormack"') == 1
        t = t.replace(':dye_advection "maccormack"', ':dye_advection "%s"' % adv)
    if detail:
        assert t.count(":detail_strength 0.0") == 1
        t = t.replace(":detail_strength 0.0", ":detail_strength %.2f" % detail)
    p.write_text(t, encoding="utf-8")

make2("f", imp=True, V=60.0, note="Stronger impulses: inlet 60, dye x480, 3-8 frames.")
make2("g", conf=8.0, note="Baseline plus vorticity confinement 8.")
make2("h", amp=0.3, note="Baseline plus ambient curl-noise seed, amp 0.3.")
make2("i", noise=1.0, note="Baseline plus seeded dye noise at release, amp 1.0.")
make2("j", visc=0.0002, note="Baseline with viscosity 0.0002.")
make2("k", imp=True, V=60.0, conf=8.0, amp=0.3, noise=1.0, visc=0.0002, note="Combined: impulses 60, confinement 8, ambient 0.3, dye noise 1.0, viscosity 0.0002.")
make2("l", adv="limited", detail=0.4, note="Baseline with limited dye advection and dye detail strength 0.4 (seeded).")
