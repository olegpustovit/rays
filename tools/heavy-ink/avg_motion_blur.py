import sys, os
import numpy as np
from PIL import Image
# Centred 180-degree shutter: output frame k averages sub-steps 8k-2, 8k-1, 8k, 8k+1 in linear light.
seq, out, k0, k1 = sys.argv[1], sys.argv[2], int(sys.argv[3]), int(sys.argv[4])
os.makedirs(out, exist_ok=True)
def to_lin(a):
    return np.where(a <= 0.04045, a / 12.92, ((a + 0.055) / 1.055) ** 2.4)
def to_srgb(a):
    a = np.clip(a, 0.0, 1.0)
    return np.where(a <= 0.0031308, a * 12.92, 1.055 * a ** (1 / 2.4) - 0.055)
made = 0
for k in range(k0, k1 + 1):
    dst = os.path.join(out, "avg_%04d.png" % k)
    if os.path.exists(dst):
        continue
    subs = [8 * k - 2, 8 * k - 1, 8 * k, 8 * k + 1]
    paths = [os.path.join(seq, "frame_%04d.png" % s) for s in subs]
    if not all(os.path.exists(p) for p in paths):
        continue
    acc = None
    for p in paths:
        a = np.asarray(Image.open(p).convert("RGB")).astype(np.float64) / 255.0
        lin = to_lin(a)
        acc = lin if acc is None else acc + lin
    res = to_srgb(acc / len(paths))
    Image.fromarray((res * 255.0 + 0.5).astype(np.uint8)).save(dst)
    made += 1
print("made", made)

