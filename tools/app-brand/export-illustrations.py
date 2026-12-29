from pathlib import Path
from PIL import Image

root = Path(__file__).resolve().parents[2]
out = root / 'inst/app/www'
reading = Image.open(root / 'tools/app-brand/otter-reading-source.png').convert('RGBA')
reading.resize((600, 600), Image.Resampling.LANCZOS).save(out / 'rill-otter-reading.png', optimize=True)

# The choosing otter isn't square.
choosing = Image.open(root / 'tools/app-brand/otter-choosing-source.png').convert('RGBA')
choosing.resize((524, 544), Image.Resampling.LANCZOS).save(out / 'rill-otter-choosing.png', optimize=True)
