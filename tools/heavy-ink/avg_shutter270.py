"""Average sub-states into output frames for a 270-degree shutter with 4 sub-steps per output frame.

Output frame f averages sub-states 4f-1, 4f, 4f+1, 4f+2 in linear light (4f-1 clamped to 0 for f=0).
The four samples are 1/4 frame apart and span 3/4 frame (270 degrees); the window sits 1/8 frame late.
usage: python avg_shutter270.py SEQ_DIR OUT_DIR F0 F1 [--sub 4]
"""
import os, sys
import numpy as np
from PIL import Image

def to_lin(a):
    return np.where(a <= 0.04045, a / 12.92, ((a + 0.055) / 1.055) ** 2.4)

def to_srgb(a):
    a = np.clip(a, 0.0, 1.0)
    return np.where(a <= 0.0031308, a * 12.92, 1.055 * a ** (1 / 2.4) - 0.055)

def states_for(f):
    return [max(0, 4 * f - 1), 4 * f, 4 * f + 1, 4 * f + 2]

def main():
    seq, out, f0, f1 = sys.argv[1], sys.argv[2], int(sys.argv[3]), int(sys.argv[4])
    os.makedirs(out, exist_ok=True)
    made = 0
    for f in range(f0, f1 + 1):
        dst = os.path.join(out, "avg_%04d.png" % f)
        if os.path.exists(dst):
            continue
        paths = [os.path.join(seq, "frame_%04d.png" % s) for s in states_for(f)]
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

if __name__ == "__main__":
    main()
