"""Round 4: K3 base with new camera, CMY/CM palettes at 3-5x dye absorption and lower grey scattering,
and two looks (light gradient, navy). Writes sketches/heavy_ink_turb_<name>.rays.
"""
import pathlib, sys
HERE = pathlib.Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import turb_gen as g
import palette_gen as p

K3 = dict(g.BASE, name="k3", imp=True, V=60.0, K=240.0, conf=8.0, amp=0.5, weight=1.0,
          keep=[0, 2, 5, 8, 10, 13, 16, 18, 21, 24, 26, 29], tstart=60.0, res=(334, 302, 148),
          domain=(-1.105, -1.4, -0.495, 2.21, 2.0, 0.99))

# camera candidates (target, fov) -- chosen from stills
CAM_A = dict(target=[-0.20, -0.30, 0.0], fov=0.85)
CAM_B = dict(target=[-0.20, -0.35, 0.0], fov=1.00)
CAM_C = dict(target=[0.22, -0.05, 0.0], fov=1.02)   # round 4 candidate: cluster centred, ~60% height
CAM_D = dict(target=[0.22, -0.05, 0.0], fov=1.32)   # round 4 candidate: more margin

# dye palettes: 3-5x the round-3 absorption (x4), CMY primaries
p.PALETTES["cmy"] = ([28.0, 3.6, 1.6], [2.0, 28.0, 4.8], [1.6, 4.8, 28.0])   # cyan, magenta, yellow
p.PALETTES["cm"] = ([28.0, 3.6, 1.6], [2.0, 28.0, 4.8], [1.6, 4.8, 28.0])    # same colours, 2-channel keep set

KEEP_CM = [0, 18, 21, 24, 10, 13, 16]  # channels 0 (cyan) and 1 (magenta) only

LIGHTS_A = (  # light gradient look: soft key + backlight
    '           key (scene/light :name "key" :shape "Directional" :translate [-1.5 1.2 1.8] :target [0.0 -0.6 0.0] :color "#ffffff" :intensity 0.55 :width 1.0 :height 1.0)\n'
    '           back (scene/light :name "back" :shape "Directional" :translate [-3.5 4.5 -3.5] :target [0.0 -0.6 0.0] :color "#ffffff" :intensity 1.6 :width 1.0 :height 1.0)\n')
LIGHTS_B = (  # dark navy look: strong backlight/rim + dim key
    '           key (scene/light :name "key" :shape "Directional" :translate [0.4 0.6 2.5] :target [0.0 -0.6 0.0] :color "#ffffff" :intensity 0.12 :width 1.0 :height 1.0)\n'
    '           back (scene/light :name "back" :shape "Directional" :translate [-3.5 4.5 -3.5] :target [0.0 -0.6 0.0] :color "#ffffff" :intensity 2.2 :width 1.0 :height 1.0)\n')
LOOKS = {
    "A": dict(lights=LIGHTS_A, light_names="key back", bg_mode="Environment",
              gradient=("[0.92 0.93 0.97]", "[0.80 0.82 0.92]", "[0.55 0.56 0.68]")),
    "B": dict(lights=LIGHTS_B, light_names="key back", bg="[0.020 0.030 0.070]"),
}

def cam(name, c):
    return dict(K3, name=name, target=c["target"], fov=c["fov"], note="Camera test " + name)

def palette_variant(name, pal, look, cam_cfg, keep=None, scat=20.0):
    cfg = dict(K3, name=name, target=cam_cfg["target"], fov=cam_cfg["fov"], scat=scat,
               note="Round 4 palette %s, look %s." % (pal, look), **LOOKS[look])
    if keep is not None:
        cfg["keep"] = keep
    return p.write_palette(cfg, pal)

if __name__ == "__main__":
    print(g.write(cam("cama", CAM_A)))
    print(g.write(cam("camb", CAM_B)))
    print(g.write(cam("camc", CAM_C)))
    print(g.write(cam("camd", CAM_D)))
