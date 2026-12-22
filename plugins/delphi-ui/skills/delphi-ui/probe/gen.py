"""Generates the DFM variants of the DPI probe (one unit + form file each) and the manifest resource."""
import struct, pathlib

OUT = pathlib.Path(__file__).parent

VARIANTS = {
    # name: (design ppi, TextHeight or None, write PixelsPerInch line, form font as Size, Scaled)
    "Dfm96":            (96, 15, True, False, True),
    "Dfm192":           (192, 32, True, False, True),
    "Dfm144":           (144, 23, True, False, True),
    "DfmBadTextHeight": (96, 13, True, False, True),
    "DfmNoPPI":         (96, 15, False, False, True),
    "DfmFontSize":      (96, 15, True, True, True),
    "DfmUnscaled":      (96, 15, True, False, False),
}

def dfm(name, ppi, text_height, write_ppi, font_size, scaled):
    s = lambda v: round(v * ppi / 96)
    font = "  Font.Size = 9\n" if font_size else f"  Font.Height = {-s(12)}\n"
    lines = f"""object Form{name}: TForm{name}
  Left = 0
  Top = 0
  Caption = '{name}'
  ClientHeight = {s(400)}
  ClientWidth = {s(640)}
  Color = clWhite
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
{font}  Font.Name = 'Segoe UI'
  Font.Style = []
  Position = poDesigned
{'' if scaled else '  Scaled = False' + chr(10)}{f'  PixelsPerInch = {ppi}' + chr(10) if write_ppi else ''}  TextHeight = {text_height}
  object LabelBody: TLabel
    Left = {s(16)}
    Top = {s(16)}
    Width = {s(150)}
    Height = {s(15)}
    Caption = 'Body 12px Hamburgefonstiv'
  end
  object LabelTitle: TLabel
    Left = {s(16)}
    Top = {s(40)}
    Width = {s(90)}
    Height = {s(28)}
    Caption = 'Title 20px'
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = {-s(20)}
    Font.Name = 'Segoe UI'
    Font.Style = []
    ParentFont = False
  end
  object LabelTitleSize: TLabel
    Left = {s(220)}
    Top = {s(40)}
    Width = {s(90)}
    Height = {s(28)}
    Caption = 'Title 15pt'
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Size = 15
    Font.Name = 'Segoe UI'
    Font.Style = []
    ParentFont = False
  end
  object EditName: TEdit
    Left = {s(16)}
    Top = {s(76)}
    Width = {s(200)}
    Height = {s(23)}
    TabOrder = 0
    Text = 'Edit'
  end
  object ButtonOk: TButton
    Left = {s(232)}
    Top = {s(75)}
    Width = {s(75)}
    Height = {s(25)}
    Caption = 'OK'
    TabOrder = 1
  end
  object PanelHairline: TPanel
    Left = {s(16)}
    Top = {s(112)}
    Width = {s(608)}
    Height = {s(1)}
    BevelOuter = bvNone
    Color = clBlack
    ParentBackground = False
    TabOrder = 2
  end
  object PanelCard: TPanel
    Left = {s(16)}
    Top = {s(124)}
    Width = {s(300)}
    Height = {s(100)}
    BevelOuter = bvNone
    Color = 15790320
    Constraints.MinHeight = {s(50)}
    Constraints.MinWidth = {s(100)}
    Padding.Left = {s(12)}
    Padding.Top = {s(12)}
    Padding.Right = {s(12)}
    Padding.Bottom = {s(12)}
    ParentBackground = False
    TabOrder = 3
    object PanelInner: TPanel
      AlignWithMargins = True
      Left = {s(20)}
      Top = {s(20)}
      Width = {s(260)}
      Height = {s(60)}
      Margins.Left = {s(8)}
      Margins.Top = {s(8)}
      Margins.Right = {s(8)}
      Margins.Bottom = {s(8)}
      Align = alClient
      BevelOuter = bvNone
      Color = clSilver
      ParentBackground = False
      TabOrder = 0
    end
  end
  object GridData: TStringGrid
    Left = {s(332)}
    Top = {s(124)}
    Width = {s(292)}
    Height = {s(100)}
    ColCount = 3
    DefaultColWidth = {s(80)}
    DefaultRowHeight = {s(24)}
    FixedCols = 0
    RowCount = 3
    TabOrder = 4
  end
  object ListBoxItems: TListBox
    Left = {s(16)}
    Top = {s(236)}
    Width = {s(200)}
    Height = {s(100)}
    Style = lbOwnerDrawFixed
    ItemHeight = {s(28)}
    Items.Strings = (
      'Alpha'
      'Beta'
      'Gamma')
    TabOrder = 5
    OnDrawItem = ListBoxItemsDrawItem
  end
  object ListViewData: TListView
    Left = {s(232)}
    Top = {s(236)}
    Width = {s(392)}
    Height = {s(100)}
    Columns = <
      item
        Caption = 'Name'
        Width = {s(120)}
      end
      item
        Caption = 'Wert'
        Width = {s(80)}
      end>
    TabOrder = 6
    ViewStyle = vsReport
  end
  object ShapeBox: TShape
    Left = {s(16)}
    Top = {s(348)}
    Width = {s(40)}
    Height = {s(40)}
  end
  object PaintBoxRaw: TPaintBox
    Left = {s(72)}
    Top = {s(348)}
    Width = {s(120)}
    Height = {s(40)}
    OnPaint = PaintBoxRawPaint
  end
  object PaintBoxScaled: TPaintBox
    Left = {s(208)}
    Top = {s(348)}
    Width = {s(120)}
    Height = {s(40)}
    OnPaint = PaintBoxScaledPaint
  end
  object ComboBoxKind: TComboBox
    Left = {s(344)}
    Top = {s(348)}
    Width = {s(145)}
    Height = {s(23)}
    TabOrder = 7
    Text = 'Combo'
  end
  object CheckBoxOpt: TCheckBox
    Left = {s(504)}
    Top = {s(350)}
    Width = {s(97)}
    Height = {s(17)}
    Caption = 'Option'
    TabOrder = 8
  end
  object ImageListClassic: TImageList
    Left = {s(560)}
    Top = {s(16)}
  end
  object VirtualImageListIcons: TVirtualImageList
    Images = <>
    Left = {s(600)}
    Top = {s(16)}
  end
end
"""
    return lines

def unit(name):
    return f"""/// <summary>
/// DpiProbe.{name}
/// Generated DFM variant of the DPI probe (see gen.py); all behaviour lives in TProbeFormBase.
/// </summary>
///
/// <copyright>
/// Copyright © 2026 Olaf Monien
/// Licensed under MIT
/// </copyright>

unit DpiProbe.{name};

interface

uses
  DpiProbe.Base;

type
  TForm{name} = class(TProbeFormBase)
  end;

implementation

{{$R *.dfm}}

end.
"""

def write(path, text, bom):
    data = text.replace("\r\n", "\n").replace("\n", "\r\n").encode("utf-8")
    path.write_bytes((b"\xef\xbb\xbf" if bom else b"") + data)

for n, v in VARIANTS.items():
    write(OUT / f"DpiProbe.{n}.dfm", dfm(n, *v), False)
    write(OUT / f"DpiProbe.{n}.pas", unit(n), True)

# Manifest without a dpiAwareness element: Common Controls 6 only, the awareness is chosen at run time.
manifest = b"""<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<assembly xmlns="urn:schemas-microsoft-com:asm.v1" manifestVersion="1.0">
  <dependency><dependentAssembly>
    <assemblyIdentity type="win32" name="Microsoft.Windows.Common-Controls" version="6.0.0.0" processorArchitecture="*" publicKeyToken="6595b64144ccf1df" language="*"/>
  </dependentAssembly></dependency>
  <compatibility xmlns="urn:schemas-microsoft-com:compatibility.v1"><application>
    <supportedOS Id="{8e0f7a12-bfb3-4fe8-b9a5-48fd50a15a9a}"/>
  </application></compatibility>
</assembly>
"""
def res_entry(rtype, rid, data, flags=0x1030, lang=0x0409):
    head = struct.pack("<II", len(data), 32) + struct.pack("<HH", 0xFFFF, rtype) + struct.pack("<HH", 0xFFFF, rid) \
        + struct.pack("<IHHII", 0, flags, lang, 0, 0)
    return head + data + b"\0" * (-len(data) % 4)
(OUT / "DpiProbe.Manifest.res").write_bytes(res_entry(0, 0, b"", 0, 0) + res_entry(24, 1, manifest))

for p in list(OUT.glob("DpiProbe.*.pas")) + [OUT / "DpiProbe.dpr"]:
    if p.exists():
        raw = p.read_bytes()
        if not raw.startswith(b"\xef\xbb\xbf") or b"\r\n" not in raw:
            write(p, raw.decode("utf-8-sig"), True)
print("generated", len(VARIANTS), "variants")
