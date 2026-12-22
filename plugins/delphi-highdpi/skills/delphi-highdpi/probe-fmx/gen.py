"""Writes FmxProbe.Designed.fmx (hand-written, DIP coordinates) and fixes BOM/CRLF of all Pascal sources."""
import pathlib
OUT = pathlib.Path(__file__).parent
F = lambda v: f"{v:.18f}"   # IDE writes Single as 18 decimals; plain numbers load too

def rect(name, x, y, w, h, extra="", pd=True, fill_none=True):
    s = f"    object {name}: TRectangle\n"
    if fill_none: s += "      Fill.Kind = None\n"
    s += f"      Position.X = {F(x)}\n      Position.Y = {F(y)}\n"
    s += f"      Size.Width = {F(w)}\n      Size.Height = {F(h)}\n"
    if pd: s += "      Size.PlatformDefault = False\n"
    return s + extra + "    end\n"

def line(name, y):
    return (f"    object {name}: TLine\n      LineType = Top\n      Position.X = {F(10)}\n      Position.Y = {F(y)}\n"
            f"      Size.Width = {F(100)}\n      Size.Height = {F(1)}\n      Size.PlatformDefault = False\n    end\n")

def label(name, text, y, own, size, auto=False):
    s = f"    object {name}: TLabel\n"
    if auto: s += "      AutoSize = True\n"
    if own: s += "      StyledSettings = [Family, Style, FontColor]\n"
    s += f"      Position.X = {F(10)}\n      Position.Y = {F(y)}\n      Size.Width = {F(380)}\n      Size.Height = {F(30)}\n"
    s += f"      Size.PlatformDefault = False\n      TextSettings.Font.Size = {F(size)}\n      Text = '{text}'\n    end\n"
    return s

cols = ""
for i in (1, 2, 3):
    color = "claRed" if i % 2 else "claBlue"
    cols += (f"      object RectCol{i}: TRectangle\n        Align = Left\n        Fill.Color = {color}\n"
             f"        Position.X = {F((i-1)*100/3)}\n        Size.Width = {F(100/3)}\n        Size.Height = {F(20)}\n"
             f"        Size.PlatformDefault = False\n        Stroke.Kind = None\n      end\n")

fmx = f"""object FormDesigned: TFormDesigned
  Left = 0
  Top = 0
  Caption = 'FmxDesigned'
  ClientHeight = 300
  ClientWidth = 400
  FormFactor.Width = 320
  FormFactor.Height = 480
  FormFactor.Devices = [Desktop]
  DesignerMasterStyle = 0
  object LayoutRoot: TLayout
    Align = Client
    Size.Width = {F(400)}
    Size.Height = {F(300)}
    Size.PlatformDefault = False
    TabOrder = 0
    object RectBg: TRectangle
      Align = Client
      Fill.Color = claWhite
      Size.Width = {F(400)}
      Size.Height = {F(300)}
      Size.PlatformDefault = False
      Stroke.Kind = None
    end
""" + rect("RectInt", 10, 10, 40, 20) + rect("RectHalf", 60.5, 10.5, 40, 20) \
  + rect("RectRadius", 110, 10, 40, 20, "      XRadius = 4.000000000000000000\n      YRadius = 4.000000000000000000\n") \
  + rect("RectFillInt", 160, 10, 40, 20, "      Fill.Color = claBlack\n      Stroke.Kind = None\n", fill_none=False) \
  + rect("RectFillFrac", 210.25, 10.25, 40.5, 20.5, "      Fill.Color = claBlack\n      Stroke.Kind = None\n", fill_none=False) \
  + rect("RectNoPD", 260, 10, 40, 20, pd=False) \
  + line("LineInt", 40) + line("LineHalf", 45.5) \
  + f"""    object LayoutCols: TLayout
      Position.X = {F(10)}
      Position.Y = {F(60)}
      Size.Width = {F(100)}
      Size.Height = {F(20)}
      Size.PlatformDefault = False
      TabOrder = 1
{cols}    end
""" + label("LabelStyledSize", "HHHH Size24 default StyledSettings", 90, False, 24) \
  + label("LabelOwnSize", "HHHH Size24 StyledSettings-Size", 125, True, 24) \
  + label("LabelAuto", "HHHH auto 12", 160, True, 12, auto=True) \
  + f"""    object TextPlain: TText
      Position.X = {F(10)}
      Position.Y = {F(185)}
      Size.Width = {F(380)}
      Size.Height = {F(20)}
      Size.PlatformDefault = False
      Text = 'HHHH TText 12'
      TextSettings.Font.Size = {F(12)}
      TextSettings.HorzAlign = Leading
    end
  end
end
"""

def write(path, text, bom):
    data = text.replace("\r\n", "\n").replace("\n", "\r\n").encode("utf-8")
    path.write_bytes((b"\xef\xbb\xbf" if bom else b"") + data)

write(OUT / "FmxProbe.Designed.fmx", fmx, False)
for p in list(OUT.glob("*.pas")) + list(OUT.glob("*.dpr")):
    raw = p.read_bytes()
    write(p, raw.decode("utf-8-sig"), True)
print("ok")
