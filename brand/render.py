"""Render the Kairos lockups and preview card from the master mark and local fonts."""
from io import BytesIO
from pathlib import Path
from subprocess import check_output
from xml.etree import ElementTree as ET

from fontTools.pens.svgPathPen import SVGPathPen
from fontTools.pens.transformPen import TransformPen
from fontTools.ttLib import TTFont
from fontTools.varLib.instancer import instantiateVariableFont
from PIL import Image, ImageChops

HERE = Path(__file__).resolve().parent
ASSETS = HERE.parent / 'site' / 'static'
NS = 'http://www.w3.org/2000/svg'
ET.register_namespace('', NS)
mark = ET.tostring(ET.parse(HERE / 'mark.svg').find(f'{{{NS}}}g'), encoding='unicode')


def outline(text, font, weight, size, spacing):
    face = TTFont(ASSETS / f'{font}-normal.woff2')
    instantiateVariableFont(face, {'wght': weight}, inplace=True)
    scale = size / face['head'].unitsPerEm
    glyphs = face.getGlyphSet()
    pen = SVGPathPen(glyphs, ntos=lambda n: f'{n:.2f}')
    x = 0
    for char in text:
        glyph = glyphs[face.getBestCmap()[ord(char)]]
        glyph.draw(TransformPen(pen, (scale, 0, 0, -scale, x, 0)))
        x += glyph.width * scale + spacing
    return pen.getCommands()


def svg(w, h, content):
    return (f'<svg xmlns="{NS}" viewBox="0 0 {w} {h}" width="{w}" height="{h}" '
            f'role="img" aria-label="Kairos"><title>Kairos</title>{content}</svg>\n')


def png(source, width):
    rendered = check_output(['rsvg-convert', '-w', str(width)], input=source.encode())
    return Image.open(BytesIO(rendered)).convert('RGBA')


name = outline('Kairos', 'newsreader', 535, 103, -3.1)
ink = '#121215'
ivory = '#fff6e5'
dark = mark + f'<path transform="translate(119 84)" fill="{ivory}" d="{name}"/>'
light = dark.replace(ivory, ink).replace('#ffce84', '#a65a10').replace('#ffc474', '#b87525')
for filename, art in [('kairos.svg', light), ('kairos-dark.svg', dark)]:
    (HERE / filename).write_text(svg(401, 100, art))

tile = f'<rect width="120" height="120" rx="24" fill="{ink}"/><g transform="translate(12 12)">{mark}</g>'
png(svg(120, 120, tile), 512).save(HERE / 'icon.png')
badge = f'<rect width="463" height="156" rx="22" fill="{ink}"/><g transform="translate(30 28)">{dark}</g>'
png(svg(463, 156, badge), 320).save(HERE / 'github.png')

base = Image.new('RGB', (1280, 640), '#0c0d10')
sky = Image.new('RGB', base.size)
sky.paste(Image.open(ASSETS / 'epoch.webp').resize((992, 761), Image.Resampling.LANCZOS), (425, -66))
card = ImageChops.screen(base, sky)
caption = outline('An immutable database for Common Lisp', 'manrope', 500, 23, 0)
art = (f'<g transform="translate(91 218) scale(1.28)">{dark}</g>'
       f'<path transform="translate(97 409)" fill="#ffcb86" d="{caption}"/>')
overlay = png(svg(1280, 640, art), 1280)
card.paste(overlay, mask=overlay)
card.save(HERE / 'social.png')
