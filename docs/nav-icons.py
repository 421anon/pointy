"""Inline the nav's Material Symbols as CSS masks, without a runtime icon font."""

import re
import sys
from pathlib import Path
from urllib.parse import quote

from fontTools.pens.svgPathPen import SVGPathPen
from fontTools.pens.transformPen import TransformPen
from fontTools.ttLib import TTFont

font = TTFont(sys.argv[1])
glyphs = font.getGlyphSet()
em = font["head"].unitsPerEm
ascent = font["hhea"].ascent


def symbol(match):
    pen = SVGPathPen(glyphs)
    # Font coordinates start at the baseline and point up; SVG points down.
    glyphs[match[1]].draw(TransformPen(pen, (1, 0, 0, -1, 0, ascent)))
    svg = (f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 {em} {em}">'
           f'<path d="{pen.getCommands()}"/></svg>')
    return f'url("data:image/svg+xml,{quote(svg)}")'


css = Path(sys.argv[2])
css.write_text(re.sub(r"symbol\((\w+)\)", symbol, css.read_text()))
