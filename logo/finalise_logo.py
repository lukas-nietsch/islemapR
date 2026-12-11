"""Finalise the islemapR logo.

Reads the editable logo (logo/islemapR_logo_draft1_spilhaus_square.svg),
replaces the <text> element by vector outlines of the letters (font:
Liberation Sans Bold, SIL Open Font License), and writes

  man/figures/logo.svg  - final logo, no font needed
  man/figures/logo.png  - 480 x 554 px raster for README / pkgdown

Run from the package root:  python3 logo/finalise_logo.py
Needs: fontTools and PyGObject with Rsvg 2.0 (librsvg).
"""

import re
from pathlib import Path

from fontTools.ttLib import TTFont
from fontTools.pens.svgPathPen import SVGPathPen
from fontTools.pens.transformPen import TransformPen

SRC = Path("logo/islemapR_logo_draft1_spilhaus_square.svg")
OUT_SVG = Path("man/figures/logo.svg")
OUT_PNG = Path("man/figures/logo.png")
FONT = "/usr/share/fonts/truetype/liberation/LiberationSans-Bold.ttf"
PNG_WIDTH = 480


def text_to_path(text, x, y, size, spacing, anchor, font_file):
    """SVG path data of `text` with its baseline at y, like an SVG <text>."""
    font = TTFont(font_file)
    cmap = font.getBestCmap()
    glyphs = font.getGlyphSet()
    hmtx = font["hmtx"]
    scale = size / font["head"].unitsPerEm
    kern = {}
    if "kern" in font:
        for table in font["kern"].kernTables:
            kern.update(table.kernTable)

    names = [cmap[ord(c)] for c in text]
    advances = []
    for i, name in enumerate(names):
        adv = hmtx[name][0] * scale + spacing
        if i + 1 < len(names):
            adv += kern.get((name, names[i + 1]), 0) * scale
        advances.append(adv)
    width = sum(advances) - spacing  # no spacing after the last letter
    start = {"start": x, "middle": x - width / 2, "end": x - width}[anchor]

    pen = SVGPathPen(glyphs)
    pos = start
    for name, adv in zip(names, advances):
        # font units, y up  ->  SVG units, y down
        glyphs[name].draw(TransformPen(pen, (scale, 0, 0, -scale, pos, y)))
        pos += adv
    return pen.getCommands()


svg = SRC.read_text()
m = re.search(r"<text\b(?P<attrs>[^>]*)>(?P<label>[^<]*)</text>", svg, re.S)
attrs = dict(re.findall(r'([\w-]+)="([^"]*)"', m.group("attrs")))
d = text_to_path(
    m.group("label"),
    x=float(attrs["x"]),
    y=float(attrs["y"]),
    size=float(attrs["font-size"]),
    spacing=float(attrs.get("letter-spacing", 0)),
    anchor=attrs.get("text-anchor", "start"),
    font_file=FONT,
)
path = f'<path fill="{attrs["fill"]}" d="{d}"/>'
svg = svg[: m.start()] + path + svg[m.end():]
svg = svg.replace(
    "<!-- package name -->",
    "<!-- package name (Liberation Sans Bold, converted to outlines) -->",
)

OUT_SVG.parent.mkdir(parents=True, exist_ok=True)
OUT_SVG.write_text(svg)

# raster version
import gi  # noqa: E402

gi.require_version("Rsvg", "2.0")
from gi.repository import Rsvg  # noqa: E402

vb_w, vb_h = 520, 600
width = PNG_WIDTH
height = round(PNG_WIDTH * vb_h / vb_w)
# render at the target size by changing the intrinsic size of the document
sized = re.sub(r'width="\d+" height="\d+"', f'width="{width}" height="{height}"',
               svg, count=1)
handle = Rsvg.Handle.new_from_data(sized.encode("utf-8"))
handle.get_pixbuf().savev(str(OUT_PNG), "png", [], [])
print(f"wrote {OUT_SVG} and {OUT_PNG} ({width} x {height})")
