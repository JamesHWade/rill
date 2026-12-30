"""Cut the reading otter out of its ivory square for browser tabs."""

from pathlib import Path

from PIL import Image, ImageDraw, ImageFilter

ROOT = Path(__file__).resolve().parents[2]
SOURCE = ROOT / "tools/app-brand/otter-mark-source.png"
TARGET = ROOT / "inst/app/www/favicon-32.png"
OUTSIDE = (255, 0, 255)

art = Image.open(SOURCE).convert("RGB")

# The dark outline is closed, so filling from the corners stops at the otter.
filled = art.copy()
right, bottom = art.width - 1, art.height - 1
for corner in ((0, 0), (right, 0), (0, bottom), (right, bottom)):
    ImageDraw.floodfill(filled, corner, OUTSIDE, thresh=60)
mask = Image.new("L", art.size)
mask.putdata([0 if p == OUTSIDE else 255 for p in filled.get_flattened_data()])

# Trim the pixels where the outline blends into the ivory.
art.putalpha(mask.filter(ImageFilter.MinFilter(5)))
art = art.crop(art.getchannel("A").getbbox())

side = max(art.size)
icon = Image.new("RGBA", (side, side))
icon.paste(art, ((side - art.width) // 2, (side - art.height) // 2))
icon.resize((32, 32), Image.Resampling.LANCZOS).save(TARGET, optimize=True)
