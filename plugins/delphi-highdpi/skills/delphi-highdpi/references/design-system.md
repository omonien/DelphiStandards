# A design system that carries across HTML, VCL, FMX and DX.FireUI

Part of the `delphi-highdpi` skill ([`../SKILL.md`](../SKILL.md)); read when defining or
reviewing a design system, design tokens or an HTML prototype that Delphi UIs are built from.

A design system is portable when every value in it can be reproduced *exactly* by each
target. The rules below remove the values that cannot.

## 1. One unit

**The token unit is the pixel at 96 PPI.** It is the CSS `px`, the VCL design pixel
(DFM at `PixelsPerInch = 96`), the FMX unit and the FireUI DIP. Tokens carry no `pt`, `em`,
`rem`, `%` or `vw` — in the HTML layer such units may appear only as a derived value of a
px token (`rem` with a fixed 16-px root), never as the definition.

## 2. Integers on a grid

- Every metric token is a **whole number**. No 10.5 / 12.5 px fonts, no 0.5-px borders.
- Spacing and control sizes are multiples of **4** (2 as the only smaller step): exact at
  125 %, 150 %, 175 %, 200 % and 350 %. Other values round differently per scale and per
  framework.
- Border and hairline widths are 1 or 2. State per token whether it *scales* (default,
  becomes 4 device px at 350 %) or is a *device hairline* (always 1 physical pixel); HTML
  can only do the first.

## 3. Typography as (size, weight, box height)

A text style is three numbers plus a face — never a size with a relative line height:

| Token | Meaning | Why |
|---|---|---|
| `size` | font size in px (em height) | VCL `Font.Height = -size`, FMX/FireUI font size = `size`, CSS `font-size` |
| `weight` | 400 / 600 / 700, each mapped to a **named face** | VCL and GDI select a face (`Segoe UI Semibold`), not a numeric weight |
| `box` | height in px of a single-line text box | VCL labels and edits size themselves from font metrics; only an explicit box height is reproducible. CSS `line-height: <box>px` |

- Sizes from a short scale (for example 11, 12, 13, 14, 18, 24). 13 px is 9.75 pt: a
  point-based tool cannot express it — which is why tokens are never transcribed to points.
- One font family that exists on every target, with a named fallback; the family is a token.
- Multi-line text: line height = `box`; the HTML layer must use the same px value, not `1.4`.
- Control height (edit, button, combo, table row) is its own token, not `box + padding`.

## 4. Layout rules a prototype may use

The HTML prototype is a *drawing of the tokens*, so it may only use what all targets can do:

- Fixed-size tracks and flow/stack/dock layouts with token gaps and paddings; one flexible
  ("fill") track per axis. No percentage columns, no fractional `fr` splits that produce
  sub-pixel widths, no negative margins, no transforms, no `calc()` mixing units.
- Radii, shadows and gradients only from tokens; anything a native control cannot draw
  (blur, backdrop filters) is not part of the system.
- Icons are vector (SVG on a 24-unit grid), used at token sizes (16/20/24).
  Raster images ship at 1×, 2× and 4×.
- States (hover, focus, disabled, selected) are tokens too — colours and focus-ring width.

## 5. One source, generated targets

Keep the tokens in **one machine-readable file** (JSON/YAML/CSS custom properties) and
generate, never retype:

| Target | Generated artefact | Mapping |
|---|---|---|
| HTML | CSS custom properties | `--font-body: 13px; --box-body: 18px; --space-2: 8px` |
| VCL | a constants unit in design px | `cFontBody = 13` → `Font.Height := -cFontBody`; DFM literals are the same numbers at `PixelsPerInch = 96` |
| FMX | a constants unit (Single) and/or a style | `Font.Size := cFontBody` (FMX font size is in px units, not points); see [`fmx.md`](fmx.md) |
| DX.FireUI | the token unit of the app | whole DIP; see [`fireui.md`](fireui.md) |

A token that is missing in one generated artefact is a defect of the generator, not a reason
for a literal in a view.

## 6. Acceptance

A design system is accepted when a reference screen built from it passes, per target:

1. **Numbers**: every measured control size, position and font height equals
   `Round(token × scale)` within 1 device pixel at scales 1, 1.25, 1.5, 2 and 3.5.
2. **Pixels**: hairlines are fully opaque rows/columns of the expected width with no
   intermediate colours at each of those scales.
3. **Overlay**: the HTML rendering and the native screenshot at scale 1 and 2 are compared
   side by side; differences are limited to font rasterisation.

Review checklist for an incoming design: any `pt`/`em`/`%`, any fractional number, any size
outside the scale, any text style without a box height, any weight without a face, any
raster icon, any layout that needs sub-pixel tracks → back to the designer before a line of
Delphi is written.
