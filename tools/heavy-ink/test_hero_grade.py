import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

from PIL import Image, ImageChops, ImageDraw

from hero_grade import fine_sharpen, grade


class FineSharpenTest(unittest.TestCase):
    def test_cli_sharpens_the_resized_grade_only_when_requested(self):
        img = Image.new("RGB", (64, 32), (40, 35, 40))
        ImageDraw.Draw(img).rectangle((32, 0, 63, 31), fill=(170, 125, 125))
        expected = grade(img, "deep").resize((48, 24), Image.Resampling.LANCZOS)

        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "src.png"
            dst = Path(tmp) / "dst.png"
            img.save(src)
            command = [sys.executable, str(Path(__file__).with_name("hero_grade.py")),
                       str(src), str(dst), "deep", "--width", "48"]
            subprocess.run(command, check=True)
            with Image.open(dst) as plain:
                self.assertIsNone(ImageChops.difference(plain, expected).getbbox())
            subprocess.run([*command, "--fine-sharpen", "3"], check=True)
            with Image.open(dst) as sharpened:
                self.assertIsNotNone(ImageChops.difference(sharpened, expected).getbbox())
                self.assertIsNone(ImageChops.difference(sharpened, fine_sharpen(expected, 3)).getbbox())
                self.assertEqual(sharpened.getpixel((4, 12)), expected.getpixel((4, 12)))


if __name__ == "__main__":
    unittest.main()
