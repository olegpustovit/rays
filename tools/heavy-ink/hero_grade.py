"""Still grade for dark-background ink heroes: filmic shoulder, tinted toe, linear saturation, highlight bloom, vignette, crop.

usage: python hero_grade.py SRC DST LOOK [--crop x,y,w,h] [--width W] [--fine-sharpen PX]
LOOK is one of the names in LOOKS.
"""
import argparse
import math
import numpy as np
from PIL import Image, ImageFilter

def to_lin(a): return np.where(a <= 0.04045, a / 12.92, ((a + 0.055) / 1.055) ** 2.4)
def to_srgb(a): return np.where(a <= 0.0031308, a * 12.92, 1.055 * np.power(np.maximum(a, 0), 1 / 2.4) - 0.055)
W = np.array([0.2126, 0.7152, 0.0722])

# exposure (stops), shoulder white point, toe power, toe tint (linear rgb added in shadows),
# saturation, bloom strength, bloom radius (fraction of width), vignette
LOOKS = {
    "deep":  dict(ev=0.45, white=2.0, toe=1.20, tint=(0.0, 0.0, 0.0), sat=1.45, bloom=0.15, radius=0.010, vig=0.40, clarity=45),
    "silk":  dict(ev=0.55, white=1.4, toe=1.10, tint=(0.0, 0.0, 0.0), sat=1.30, bloom=0.24, radius=0.020, vig=0.35, clarity=25),
    "split": dict(ev=0.45, white=1.8, toe=1.20, tint=(0.0, 0.0, 0.0), sat=1.40, bloom=0.15, radius=0.010, vig=0.40, clarity=40, warm=0.08),
}

def grade(img, look):
    p = LOOKS[look]
    lin = to_lin(np.asarray(img.convert("RGB")).astype(np.float64) / 255.0) * 2.0 ** p["ev"]
    lum = lin @ W
    lin = np.maximum(lum[..., None] + p["sat"] * (lin - lum[..., None]), 0.0)
    if p["bloom"] > 0:
        hi = np.clip(lin - 0.35, 0, None)
        r = max(1, int(p["radius"] * img.width))
        b = Image.fromarray((np.clip(hi, 0, 1) * 255).astype(np.uint8)).filter(ImageFilter.GaussianBlur(r))
        lin = lin + p["bloom"] * np.asarray(b).astype(np.float64) / 255.0
    w2 = p["white"] ** 2
    lin = lin * (1 + lin / w2) / (1 + lin)              # extended Reinhard shoulder
    lin = np.power(lin, p["toe"])                       # toe: deepen shadows
    if p.get("warm"):
        t = np.clip(lin @ W, 0, 1)[..., None]
        lin = lin * (1 + p["warm"] * (t * np.array([1, 0.3, -0.8]) - (1 - t) * np.array([0.4, 0, -0.4])))
    lin = lin + np.array(p["tint"]) * (1 - np.clip(lin @ W / 0.05, 0, 1))[..., None]
    h, w = lin.shape[:2]
    y, x = np.mgrid[0:h, 0:w]
    r2 = ((x - w / 2) / (w / 2)) ** 2 + ((y - h / 2) / (h / 2)) ** 2
    lin = lin * (1 - p["vig"] * np.clip(r2 / 2, 0, 1) ** 1.5)[..., None]
    out = Image.fromarray((np.clip(to_srgb(np.clip(lin, 0, 1)), 0, 1) * 255 + 0.5).astype(np.uint8))
    if p.get("clarity"):  # large-radius unsharp mask: local contrast that defines the folds
        out = out.filter(ImageFilter.UnsharpMask(radius=max(2, int(0.008 * img.width)), percent=p["clarity"], threshold=2))
    return out

def fine_sharpen(img, radius):
    """Apply a thresholded unsharp mask at the specified output-pixel radius."""
    return img.filter(ImageFilter.UnsharpMask(radius=radius, percent=35, threshold=2))


def positive_radius(value):
    radius = float(value)
    if not math.isfinite(radius) or radius <= 0:
        raise argparse.ArgumentTypeError("radius must be finite and positive")
    return radius


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("src")
    parser.add_argument("dst")
    parser.add_argument("look", choices=LOOKS)
    parser.add_argument("--crop", metavar="X,Y,W,H")
    parser.add_argument("--width", type=int, metavar="PX")
    parser.add_argument("--fine-sharpen", type=positive_radius, metavar="PX",
                        help="unsharp-mask radius in output pixels, applied after resizing")
    args = parser.parse_args()

    with Image.open(args.src) as src:
        im = src.convert("RGB")
    if args.crop:
        x, y, w, h = map(int, args.crop.split(","))
        im = im.crop((x, y, x + w, y + h))
    out = grade(im, args.look)
    if args.width is not None:
        height = round(out.height * args.width / out.width)
        out = out.resize((args.width, height), Image.LANCZOS)
    if args.fine_sharpen is not None:
        out = fine_sharpen(out, args.fine_sharpen)
    out.save(args.dst, quality=95)


if __name__ == "__main__":
    main()
