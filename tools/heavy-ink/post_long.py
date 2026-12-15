"""Post-process a long render: 270-degree shutter average, centre of the ink, three encodes, stills.

usage: python post_long.py SEQ_DIR WORK_DIR OUT_DIR TAG NL [--frames 288]
  SEQ_DIR: sub-state PNGs (frame_NNNN.png). WORK_DIR: averaged frames. OUT_DIR: encodes and stills.
  NL: nlmeans s value for the denoise chain (8 or 10).
"""
import os, subprocess, sys
import numpy as np
from PIL import Image

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import avg_shutter270 as A

FFMPEG = "D:/rays-vol-out/ffmpeg-portable/ffmpeg-master-latest-win64-gpl/bin/ffmpeg.exe"
PYTHON = "C:/Python310/python.exe"
TOJPG = "C:/Users/snowbear/scratch-heavyink/tojpg.py"

def centre_x(avg_dir, frames):
    xs = []
    bg = None
    for f in frames:
        a = np.asarray(Image.open(os.path.join(avg_dir, "avg_%04d.png" % f)).convert("RGB")).astype(np.float32)
        if bg is None:
            bg = a[5:15, 5:15].reshape(-1, 3).mean(axis=0)
        mask = np.abs(a - bg).sum(axis=2) > 120
        cols = np.nonzero(mask.any(axis=0))[0]
        if cols.size:
            xs.append(cols.mean())
    return float(np.mean(xs))

def main():
    seq, work, out, tag, nl = sys.argv[1], sys.argv[2], sys.argv[3], sys.argv[4], int(sys.argv[5])
    frames = int(sys.argv[sys.argv.index("--frames") + 1]) if "--frames" in sys.argv else 288
    os.makedirs(work, exist_ok=True)
    os.makedirs(out, exist_ok=True)
    # 1) 270-degree shutter average
    made = 0
    for f in range(frames):
        dst = os.path.join(work, "avg_%04d.png" % f)
        if os.path.exists(dst):
            continue
        paths = [os.path.join(seq, "frame_%04d.png" % s) for s in A.states_for(f)]
        if not all(os.path.exists(p) for p in paths):
            raise SystemExit("missing sub-state for output frame %d" % f)
        acc = None
        for p in paths:
            a = np.asarray(Image.open(p).convert("RGB")).astype(np.float64) / 255.0
            acc = A.to_lin(a) if acc is None else acc + A.to_lin(a)
        Image.fromarray((A.to_srgb(acc / len(paths)) * 255.0 + 0.5).astype(np.uint8)).save(dst)
        made += 1
    print("averaged", made, flush=True)
    # 2) ink centre (average over frames 60-287 to keep the crop steady)
    cx = centre_x(work, range(60, frames))
    print("centre_x", round(cx, 1), flush=True)
    W, H = 1920, 1080
    x_sq = int(min(max(round(cx - 540), 0), W - 1080))
    x_45 = int(min(max(round(cx - 432), 0), W - 864))
    common = "nlmeans=s=%d:p=7:r=15,unsharp=5:5:0.25:5:5:0,noise=alls=1:allf=t" % nl
    fades = "fade=t=in:st=0:d=0.5,fade=t=out:st=11.25:d=0.75"
    inp = ["-framerate", "24", "-start_number", "0", "-i", os.path.join(work, "avg_%04d.png")]
    enc = ["-c:v", "libx264", "-preset", "slow", "-crf", "17", "-profile:v", "high",
           "-pix_fmt", "yuv420p", "-movflags", "+faststart", "-r", "24"]
    jobs = [
        ("%s_16x9_1920x1080.mp4" % tag, common + "," + fades),
        ("%s_1x1_1080x1080.mp4" % tag, common + ",crop=1080:1080:%d:0,%s" % (x_sq, fades)),
        ("%s_4x5_864x1080.mp4" % tag, common + ",crop=864:1080:%d:0,%s" % (x_45, fades)),
    ]
    for name, vf in jobs:
        dst = os.path.join(out, name)
        subprocess.run([FFMPEG, "-y", "-hide_banner", "-loglevel", "error"] + inp + ["-vf", vf] + enc + [dst], check=True)
        print("encoded", name, os.path.getsize(dst), flush=True)
    # 3) three 1920 stills from the 16:9 cut (frames 60, 150, 250)
    src = os.path.join(out, jobs[0][0])
    for n in (60, 150, 250):
        png = os.path.join(out, "%s_still_%03d.png" % (tag, n))
        subprocess.run([FFMPEG, "-y", "-hide_banner", "-loglevel", "error", "-ss", "%.4f" % (n / 24.0), "-i", src,
                        "-frames:v", "1", png], check=True)
        subprocess.run([PYTHON, "-I", TOJPG, png, os.path.join(out, "%s_still_%03d.jpg" % (tag, n))], check=True)
    print("done", flush=True)

if __name__ == "__main__":
    main()
