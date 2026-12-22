"""Pixel analysis of FmxProbe captures. Usage: python3 analyze.py <dir> [tagfilter]"""
import json, math, sys, pathlib
from PIL import Image

def load(base):
    for suffix in (".window.bmp", ".blt.bmp", ".shot.png"):
        p = pathlib.Path(str(base) + suffix)
        if not p.exists():
            continue
        im = Image.open(p)
        if im.mode == "RGBA":
            bg = Image.new("RGBA", im.size, (255, 255, 255, 255)); bg.alpha_composite(im); im = bg
        im = im.convert("RGB")
        lo, hi = im.convert("L").getextrema()
        if hi - lo > 50:          # not an all-black / blank capture
            return im, suffix
    return None, None

def g(im, x, y):
    r, gg, b = im.getpixel((x, y)); return round(0.299 * r + 0.587 * gg + 0.114 * b)


def row(im, y, x0, x1): return [g(im, x, y) for x in range(max(0, x0), min(im.width, x1))]
def col(im, x, y0, y1): return [g(im, x, y) for y in range(max(0, y0), min(im.height, y1))]

def runs(vals):
    """compact: dark pixel count (<64), partial (64..191)"""
    return f"{vals}  dark={sum(v < 64 for v in vals)} partial={sum(64 <= v < 192 for v in vals)}"

def glyph(im, s, x, y, w, h):
    X0, Y0, X1, Y1 = int(x * s), int(y * s), min(im.width, int((x + w) * s)), min(im.height, int((y + h) * s))
    if X1 <= X0 or Y1 <= Y0: return "clipped"
    L = im.convert("L").load()
    dcols = [xx for xx in range(X0, X1) if any(L[xx, yy] < 128 for yy in range(Y0, Y1))]
    if not dcols: return "no glyph"
    dset = set(dcols); first = last = dcols[0]
    while last + 1 in dset: last += 1
    drows = [yy for yy in range(Y0, Y1) if any(L[xx, yy] < 128 for xx in range(first, last + 1))]
    mid = (drows[0] + drows[-1]) // 2
    stem = [L[xx, mid] for xx in range(max(0, first - 1), first + 5)]
    partial = sum(1 for xx in range(first, last + 1) for yy in range(Y0, Y1) if 40 < L[xx, yy] < 215)
    return f"H cap height={drows[-1] - drows[0] + 1}px width={last - first + 1}px stemProfile={stem} partialPx={partial}"

def image_stats(im, s, x, y, size):
    X0, Y0, X1, Y1 = round(x * s) + 1, round(y * s) + 1, round((x + size) * s) - 1, min(im.height, round((y + size) * s) - 1)
    if Y1 <= Y0: return "clipped"
    px = [im.getpixel((xx, yy)) for yy in range(Y0, Y1) for xx in range(X0, X1)]
    pure = sum(1 for p in px if all(c < 30 or c > 225 for c in p))
    red = sum(1 for p in px if p[0] > 200 and p[2] < 100 and p[1] < 100)
    blue = sum(1 for p in px if p[2] > 200 and p[0] < 100)
    r = [g(im, xx, Y0 + 2) for xx in range(X0, X0 + 10)]
    return f"pure={pure * 100 // len(px)}% red={red * 100 // len(px)}% blue={blue * 100 // len(px)}% row={r}"

def analyze(base):
    meta = json.loads(pathlib.Path(str(base) + ".json").read_text(encoding="utf-8-sig"))
    im, src = load(base)
    s = meta["handleScale"]
    print(f"== {meta['tag']}  src={src} scale={s} canvas={meta['canvasClass']} quality={meta['formQuality']} "
          f"client={meta['clientWidth']}x{meta['clientHeight']} phys={meta['physClientWidth']}x{meta['physClientHeight']} "
          f"dpiWnd={meta['getDpiForWindow']} aware={meta['windowAwareness']} img={im.size if im else None}")
    if im is None: return
    ctl = {c["name"]: c for c in meta["controls"]}
    P = lambda v: int(math.floor(v * s))
    print(" RectInt   left edge row :", runs(row(im, P(20), P(10) - 2, P(11) + 3)))
    print(" RectHalf  left edge row :", runs(row(im, P(20.5), P(60.5) - 2, P(61.5) + 3)))
    print(" RectRadius top edge col :", runs(col(im, P(130), P(10) - 2, P(11) + 3)))
    print(" FillInt   left edge row :", row(im, P(20), P(160) - 2, P(160) + 3))
    print(" FillFrac  left edge row :", row(im, P(20), P(210.25) - 2, P(210.25) + 3), " top col:",
          col(im, P(230), P(10.25) - 2, P(10.25) + 3))
    print(" LineInt   col           :", runs(col(im, P(60), P(40) - 2, P(41) + 3)))
    print(" LineHalf  col           :", runs(col(im, P(60), P(45.5) - 2, P(46.5) + 3)))
    for b in (100 / 3, 200 / 3):
        xs = range(P(10 + b) - 2, P(10 + b) + 3)
        print(f" Cols boundary@{10 + b:.2f}  :", [im.getpixel((x, P(70))) for x in xs])
    for name in ("LabelStyledSize", "LabelOwnSize", "LabelAuto", "TextPlain"):
        c = ctl[name]; x0, y0, x1, y1 = c["absoluteRect"]
        extra = f" resultingFontSize={c.get('resultingFontSize')} size={x1 - x0:.2f}x{y1 - y0:.2f}"
        print(f" {name:16}:", glyph(im, s, x0, y0, x1 - x0, y1 - y0), extra)
    for name, x, size in (("ImageSingle", 10, 32), ("ImageSingleNoInterp", 50, 32), ("ImageMulti", 90, 32),
                          ("GlyphIcon", 130, 16)):
        print(f" {name:19}:", image_stats(im, s, x, 215, size))

if __name__ == "__main__":
    d = pathlib.Path(sys.argv[1]); flt = sys.argv[2] if len(sys.argv) > 2 else ""
    for j in sorted(d.glob("*.json")):
        if flt in j.name:
            analyze(j.with_suffix(""))
