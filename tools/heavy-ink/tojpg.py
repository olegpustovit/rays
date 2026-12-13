import sys, os
from PIL import Image
src, dst = sys.argv[1], sys.argv[2]
q = 90
while True:
    Image.open(src).convert("RGB").save(dst, "JPEG", quality=q, optimize=True, progressive=True)
    if os.path.getsize(dst) <= 600 * 1024 or q <= 60:
        break
    q -= 5
print("jpg", dst, os.path.getsize(dst), "quality", q)
