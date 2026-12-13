
import sys, os
from PIL import Image, ImageDraw
# usage: sheet.py OUT_PNG FRAMES(comma) LABEL=DIR ...
out = sys.argv[1]
frames = [int(x) for x in sys.argv[2].split(",")]
rows = []
for spec in sys.argv[3:]:
    label, d = spec.split("=", 1)
    rows.append((label, d))
W, H, PAD, LABW = 480, 270, 8, 170
sheet = Image.new("RGB", (LABW + len(frames) * (W + PAD) + PAD, len(rows) * (H + PAD) + PAD + 24), (18, 18, 20))
dr = ImageDraw.Draw(sheet)
for j, f in enumerate(frames):
    dr.text((LABW + PAD + j * (W + PAD), 6), "frame %d" % f, fill=(220, 220, 220))
for i, (label, d) in enumerate(rows):
    y = 24 + PAD + i * (H + PAD)
    dr.text((PAD, y + H // 2), label, fill=(240, 240, 240))
    for j, f in enumerate(frames):
        p = os.path.join(d, "frame_%04d.png" % f)
        x = LABW + PAD + j * (W + PAD)
        if os.path.exists(p):
            im = Image.open(p).convert("RGB").resize((W, H), Image.LANCZOS)
            sheet.paste(im, (x, y))
        else:
            dr.rectangle([x, y, x + W, y + H], outline=(120, 40, 40))
            dr.text((x + 10, y + 10), "missing", fill=(255, 120, 120))
sheet.save(out)
jpg = out[:-4] + ".jpg"
q = 90
while True:
    sheet.save(jpg, "JPEG", quality=q, optimize=True)
    if os.path.getsize(jpg) <= 600 * 1024 or q <= 60:
        break
    q -= 5
print(out, jpg, os.path.getsize(jpg), "quality", q)
