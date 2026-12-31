# Rill app artwork

## App icon

The reading otter comes from the Field guide set. `otter-mark-source.png`
is the original illustration. The finished 180, 192, 512 and 1024 px PNGs are
in `inst/app/www`. Keep their ivory background and square corners. iPhones
fill transparent areas with black, and the operating system masks the 192 and
512 px icons. Rill rounds the smaller marks in CSS. The 1024 px export is the
large logo in `_brand.yml`.

A web app can't give iOS a separate dark icon. In the Dark look, iOS separates
the art from its background and puts it on black. If any large area is too
close to the ivory, iOS can't separate them and the icon stays light. The
finished PNGs differ from the illustration for that reason:

- The background is exactly `#FDF5E7`, with no paper texture.
- The face and book are a deeper cream.
- The 512 and 1024 px files have the painted grain smoothed out.

Before changing these files, run `check-dark-icon.m` on a Mac. It uses the
converter built into macOS and prints whether each icon turns dark. Its first
lines show how to build it. Check the result on an iPhone too, because the
converter is private and Apple can change it.

Browser tabs get the otter alone, so it fills the tab and leaves no ivory box
on dark ones. Regenerate `favicon-32.png` with
`uv run --with 'pillow>=12.1' tools/app-brand/export-tab-icon.py`.

## Reading and choosing illustrations

These use `tools/hex-sticker/artwork.png` as their reference. Regenerate
them with `uv run --with 'pillow>=9.1' tools/app-brand/export-illustrations.py`.
The script leaves the app icons alone.

### Reading illustration

Extract this same full reading otter on its back with its curved tail and open book, preserve its face, colors, pose and charming illustration style. Retain just two or three short teal ripples immediately under the otter; remove the background stream, banks, plants, rock and all background color. Center the complete character on a genuinely transparent square canvas, with comfortable margin. No text, no hexagon, no border.

### Choosing illustration

Shown where a Reader decides whether to turn on Orientation. Drawn on plain paper with the reading illustration as the character and style reference, then cut out.

The otter sits upright, tail curling around its side. In its left forepaw it holds a small fan of four cream article cards. With its right forepaw it deliberately selects ONE card from the fan, lifting it clearly away. A second already-chosen card rests on the ground beside a closed teal booklet. The otter looks thoughtfully at the card it is selecting. The clear visual contrast is a small choice from a larger set; do not turn this into a pile of paper or a busy scene. Distinct article cards have only a few muted lines and a small teal block. No stars, compass, floating symbols, arrows, or lettering.
