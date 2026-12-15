"""Display grade for light-background ink: gamma (exposure in display space), linear saturation, vignette.

usage: python grade.py SRC DST GAMMA SAT VIG   (or import grade())
"""
import sys
import numpy as np
from PIL import Image

def to_lin(a): return np.where(a <= 0.04045, a / 12.92, ((a + 0.055) / 1.055) ** 2.4)
def to_srgb(a): return np.where(a <= 0.0031308, a * 12.92, 1.055 * np.power(a, 1 / 2.4) - 0.055)

def grade(a, gamma, sat, vig):
    """a: sRGB float in [0,1]. Returns graded sRGB float."""
    a = np.power(a, gamma)
    lin = to_lin(a)
    lum = lin @ np.array([0.2126, 0.7152, 0.0722])
    lin = np.clip(lum[..., None] + sat * (lin - lum[..., None]), 0.0, 1.0)
    h, w = a.shape[:2]
    y, x = np.mgrid[0:h, 0:w]
    r2 = ((x - w / 2) / (w / 2)) ** 2 + ((y - h / 2) / (h / 2)) ** 2
    lin = lin * (1.0 - vig * np.clip(r2 / 2.0, 0, 1))[..., None]
    return np.clip(to_srgb(lin), 0.0, 1.0)

if __name__ == "__main__":
    src, dst, g, s, v = sys.argv[1], sys.argv[2], float(sys.argv[3]), float(sys.argv[4]), float(sys.argv[5])
    a = np.asarray(Image.open(src).convert("RGB")).astype(np.float64) / 255.0
    assert abs(grade(np.full((2, 2, 3), 0.5), 1.0, 1.0, 0.0)[0, 0, 0] - 0.5) < 1e-6  # identity check
    Image.fromarray((grade(a, g, s, v) * 255 + 0.5).astype(np.uint8)).save(dst)
