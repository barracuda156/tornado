#!/usr/bin/env python3
"""icon.py OUT.png: draws the application icon (needs Pillow)"""
import math, sys
from PIL import Image, ImageDraw, ImageFilter
S = 2048
im = Image.new("RGBA", (S, S), (0, 0, 0, 0))
def ring(cx, cy, rx, ry, w, top, bottom):
    m = Image.new("L", (S, S), 0); d = ImageDraw.Draw(m)
    d.ellipse([cx - rx, cy - ry, cx + rx, cy + ry], fill=255)
    g = Image.new("RGBA", (1, S))
    for y in range(S):
        t = min(1, max(0, (y - cy + ry) / (2 * ry)))
        g.putpixel((0, y), tuple(int(a + (b - a) * t) for a, b in zip(top, bottom)) + (255,))
    return Image.composite(g.resize((S, S)), Image.new("RGBA", (S, S), (0, 0, 0, 0)), m), m
sh = Image.new("RGBA", (S, S), (0, 0, 0, 0))
ImageDraw.Draw(sh).ellipse([760, 1800, 1300, 1930], fill=(0, 0, 0, 110))
im = Image.alpha_composite(im, sh.filter(ImageFilter.GaussianBlur(30)))
N = 8
for k in range(N - 1, -1, -1):
    t = k / (N - 1)
    rx = 860 * (1 - t) ** 1.25 + 90
    ry = rx * .27 + 14
    cx = S / 2 + 90 * math.sin(t * 4.2) * (0.3 + t)
    cy = 330 + 1440 * t
    dark, light = (28 + int(30 * t), 74, 130), (150, 196 - int(20 * t), 236)
    band, m = ring(cx, cy, rx, ry, rx * .42 + 20, dark, light)
    e = m.filter(ImageFilter.GaussianBlur(16))
    im = Image.alpha_composite(im, Image.composite(Image.new("RGBA", (S, S), (10, 30, 60, 90)), Image.new("RGBA", (S, S), (0, 0, 0, 0)), e))
    im = Image.alpha_composite(im, band)
im.resize((512, 512), Image.LANCZOS).save(sys.argv[1])
