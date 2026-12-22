# VCL scaling — measurements

Part of the `delphi-highdpi` skill ([`../SKILL.md`](../SKILL.md)); read when a rule needs its
evidence or a case is not covered by the rules.

Measured 2026-12-22 with `probe/` (Win64, Delphi 13 / BDS 37.0, process Per Monitor V2):

| Machine | System / monitor PPI | Note |
|---|---|---|
| Build host, SSH session | 96 / 96 | no visible desktop, classic (unthemed) look |
| Windows 10 22H2 VM | 192 / 192 (200 %) | interactive session |
| both, `--simulate-dpi=336` | form receives `WM_DPICHANGED` → 336 | genuine VCL per-monitor path; 350 % |

Design values in all cases: body font 12 px, title font 20 px (once as `Font.Height = -20`,
once as `Font.Size = 15`), edit 200×23, button 75×25, hairline panel 1 px, grid row 24,
list item 28, margins 8, padding 12, constraints 100×50, `TVirtualImageList` 16.

## DFM variants

| DFM | at 96 | at 192 | → 336 |
|---|---|---|---|
| `PixelsPerInch = 96`, `Font.Height` | exact | all geometry ×2, fonts −24/−40, grid row 48, item 56, columns ×2, margins 16, padding 24, constraints 200×100, virtual image list 32 | ×3.5: fonts −42/−70, hairline 4, grid row 84, item 98, image list 56 |
| label with `Font.Size = 15` in the DFM | −20 ✔ | **−80** (expected −40) | **−140** on the 192-PPI system; −70 on the 96-PPI system |
| form font as `Font.Size = 9` | −12 ✔ | **every control −48** (expected −24) | −84 |
| `PixelsPerInch = 192`, doubled values | geometry ✔; `Font.Size` label −10; virtual image list **8** | geometry ✔; virtual image list **16**; default margins 3 (= 1.5 design px) | image list 28 |
| `PixelsPerInch = 144` | as above, image list 11 | image list 21, margins 4 | — |
| no `PixelsPerInch` line | = 96 | = 96 variant | = 96 variant |
| wrong `TextHeight` (13 instead of 15) | no effect | no effect | no effect |
| `Scaled = False` | 640×400 | **640×400**, font −12 | unchanged |

`TextHeight` is read but no longer used for scaling in this version. A plain `TImageList`
stays 16×16 in every case.

Auto-sized controls follow font metrics instead of the factor: label 15 → 32 high (not 30),
edit 23 → 40 (not 46), combo 23 → 40.

## Controls created in code (on a correctly scaled parent, 192 PPI)

| Order | Bounds (design 16,·,200,23) | `Font.Height := -20` | `Font.Size := 15` |
|---|---|---|---|
| values → Parent | 32,·,400,· ✔ | −40 ✔ | **−80 ✘** |
| unparented container filled, then parented | ✔ | −40 ✔ | **−80 ✘** |
| Parent → raw values | **16,·,200,23 ✘** | **−20 ✘** | −40 ✔ |
| Parent → `ScaleValue` | ✔ | −40 ✔ (`-ScaleValue(20)`) | −40 ✔ |

On the 96-PPI machine all four orders give identical, correct results — the defect is
invisible there. After a change to 336 PPI all rows scale ×3.5 from whatever they had
(a wrong value stays wrong).

Why `Font.Size` before the Parent doubles: a new `TFont` takes `Screen.PixelsPerInch`
(system PPI, 192) → `Size := 15` stores −40; the Parent assignment then scales the control
from 96 to 192 and multiplies the font height again. `Font.Height` carries no PPI assumption.

## Forms without a DFM (192 PPI)

| Construction | Form | Children |
|---|---|---|
| `CreateNew`, design values | **not scaled**: client 640×368, font −12, `ScaleValue(100) = 100`, although `CurrentPPI` reports 192 | all unscaled; only `Font.Size` texts are "right" |
| `CreateNew` + `ScaleForCurrentDPI` at the end | font −24, `ScaleValue(100) = 200`; client size **still 640×368** | all orders ✔ (form was at 96 while they were built) |
| … + `ClientWidth := ScaleValue(640)` afterwards | 1280×736 ✔ | ✔ |
| `CreateScaledNew`, then raw values | scale factor 2 at once; raw font −12 and raw client size stay raw | values → Parent ✔, but parent font tiny |
| any of them → `WM_DPICHANGED` 336 | scaled ×3.5 from the current state | ditto |

## Process DPI awareness (192-PPI system, DFM form)

| Mode | `Screen.PixelsPerInch` | Window DPI | Form | `TFont.Create; Size := 9` |
|---|---|---|---|---|
| Per Monitor V2 before the first unit initializes (= manifest) | 192 | 192 | 1280×800 ✔ | −24 ✔ |
| System aware | 192 | 192 | ✔ (no per-monitor change) | −24 |
| Unaware / no manifest | 96 | 96 | 640×400, bitmap-stretched by Windows (blurry) | −12 |
| Per Monitor V2 set in the program block (after `Vcl.Forms` initialized) | **96** | 192 | DFM form 1280×800 ✔, `CreateNew` form unscaled | **−12 ✘** |

The last row is the dangerous one: DFM forms look right, everything built in code or drawn
with a fresh `TFont` is half size.

## Painting (192 PPI)

- `Canvas.Font` of a control's canvas on entry: −24, PPI 192 (the scaled control font).
- `Canvas.Font.Height := -12` → 12 device px (half-size text); `Canvas.Rectangle(4, 4, 116, 36)`
  fills the upper-left quarter of the 240×80 box.
- `Canvas.Font.Size := 9` inside the paint handler → −24 (canvas font keeps the control PPI).
- Owner-draw list box: item rect height 56 for `ItemHeight = 28`.

## Rounding

VCL uses `MulDiv` (round half away from zero) and scales the far edge, not the width:
`W = MulDiv(Left + Width, M, D) - MulDiv(Left, M, D)`, so neighbours stay gap-free.
`ScaleValue(n) = MulDiv(n, Round(ScaleFactor * 100), 100)`. At 350 %: 1 → 4, 2 → 7, 3 → 11,
4 → 14; at 125 %: 1 → 1, 2 → 3, 3 → 4, 4 → 5. Multiples of 4 are exact at every common factor.
