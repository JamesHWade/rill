# PROTOTYPE. Writes try.html: the story on its own, to try in a browser.
import base64, re, sys, urllib.request
here, app, css_path, otter, out = sys.argv[1:]
css = open(css_path).read()
def font(package, file, family, weight):
    data = urllib.request.urlopen(f"{app}/{package}/{file}").read()
    return f"@font-face{{font-family:'{family}';font-weight:{weight};src:url(data:font/woff2;base64,{base64.b64encode(data).decode()}) format('woff2')}}"
fonts = "".join([
    font("Literata-0.5.0", "dbf2bb6d80773c5053b37165d6e02172.woff2", "Literata", "400 700"),
    font("Atkinson_Hyperlegible-0.5.0", "20a60af0ffa92157d7e834e0c0fa567f.woff2", "Atkinson Hyperlegible", 400),
    font("Atkinson_Hyperlegible-0.5.0", "e729bcb2e14530ff1a1b64e821e5821c.woff2", "Atkinson Hyperlegible", 700)])
def between(a, b):
    i = css.index(a); return css[i:css.index(b, i)]
tokens = between(":root {", "/* The Reader's text settings") + between('[data-bs-theme="dark"] {', "/* Base")
notes = between("/* Rill's notes on a story it picked.", ".pick-rating {")
menu = between(".reader-document ::selection", ".evidence-show {")
img = "data:image/png;base64," + base64.b64encode(open(otter, "rb").read()).decode()
read = lambda f: open(f"{here}/{f}").read()
html = f"""<!doctype html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width"><title>Try highlights</title><style>{fonts}
{tokens}{notes}{menu}
{read('prototype.css')}
* {{ box-sizing: border-box; }} button {{ cursor: pointer; font-family: var(--ui-font); }} [hidden] {{ display: none !important; }}
body {{ margin: 0; font-family: var(--ui-font); }}
.reader-surface {{ position: relative; border-radius: 12px; border: 1px solid var(--line); color: var(--ink); background: var(--paper); overflow: hidden; }}
.reader-scroll {{ position: relative; padding: 0 0 72px; }}
.bar {{ display: flex; justify-content: space-between; align-items: center; gap: 12px; padding: 8px 20px; border-bottom: 1px solid var(--line); font-size: 0.875rem; color: var(--muted); }}
.bar button {{ min-height: 2rem; padding: 0 12px; border: 1px solid var(--line); border-radius: 6px; color: var(--green-deep); background: none; font-size: 0.875rem; }}
header.article-header, .reader-document {{ max-width: 42rem; margin: 0 auto; padding: 0 20px; }}
.article-header h1 {{ margin: 22px 0 4px; font-family: var(--reading-font); font-weight: 500; font-size: clamp(1.6rem, 5vw, 2.1rem); line-height: 1.15; letter-spacing: -0.02em; }}
.article-header p {{ margin: 0 0 18px; color: var(--muted); font-size: 0.875rem; }}
.reader-document > p {{ margin: 0 0 1.1em; font-family: var(--reading-font); font-size: 1.0625rem; line-height: 1.7; color: var(--reader-copy); }}
.story-note p {{ font-family: var(--ui-font); }}
.story-note-label img {{ width: 20px; height: 20px; }}
</style></head><body><section class="reader-surface"><div class="bar"><span>Select some text, or click a yellow passage.</span><button type="button" id="toggle" aria-pressed="true">Hide notes</button></div><div class="reader-scroll"><header class="article-header"><h1></h1><p></p></header><article id="reader-document" class="reader-document"></article><div id="passage-actions" class="passage-actions" role="toolbar" aria-label="Selected passage" hidden></div></div></section>
<script>window.OTTER = "{img}"; document.documentElement.dataset.bsTheme = matchMedia("(prefers-color-scheme: dark)").matches ? "dark" : "light";</script>
<script>{read('story.js')}</script><script>{read('prototype.js')}</script>
<script>document.querySelector("h1").textContent = STORY.title; document.querySelector(".article-header p").textContent = STORY.source + " · " + STORY.author + " · A made-up story"; document.getElementById("reader-document").innerHTML = storyHtml();
proto.start({{ rills: STORY.rills, mine: STORY.mine }}); document.fonts.ready.then(proto.draw);
document.getElementById("toggle").onclick = e => {{ const hidden = proto.toggle() === "hidden"; e.target.textContent = hidden ? "Show notes" : "Hide notes"; e.target.setAttribute("aria-pressed", String(!hidden)); }};</script></body></html>"""
open(out, "w").write(html)
