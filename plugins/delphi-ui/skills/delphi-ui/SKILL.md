---
name: delphi-ui
description: Use when building, migrating, restyling or fixing a Delphi user interface - VCL forms and DFM files, controls created in code, owner-draw and custom controls, FMX forms, DX.FireUI screens - or when defining or implementing a design system / design tokens / an HTML prototype for a Delphi app. Also use when a Delphi UI looks wrong on a scaled display (HighDPI, 125-350 %, per-monitor DPI) - tiny or oversized fonts, clipped text, overlapping controls, sizes off from the design system, blurry icons or hairlines, "fine on the build machine, broken on the customer's 4K screen".
---

# Delphi UI — design-system-true and pixel-precise at every scale

Every rule below was measured with the probe in `probe/` on Delphi 13 (BDS 37.0): a 96-PPI
build host, a 192-PPI Windows 10 machine, and the 336-PPI (350 %) path through `WM_DPICHANGED`.
Evidence: [`references/vcl-measurements.md`](references/vcl-measurements.md). FMX was measured with `probe-fmx/`.

## The model: one unit, one scaler

- **Design unit = pixel at 96 PPI** (identical to a CSS px / design-system token).
  A token "13 px" is the number 13 everywhere in the source. Never keep sizes in points.
- **The framework scales, exactly once.** VCL multiplies design pixels by `PPI / 96` when it
  loads a DFM, when a control gets its Parent, and on every monitor change. FMX and DX.FireUI
  work in device-independent units all the way down. Your code never owns a second scale
  system (no global `Dpi` variable, no `MulDiv(x, Screen.PixelsPerInch, 96)` helper).
- **Two worlds, never mixed in one statement.** A value is either a *design value* (96-based,
  given to a control the framework will still scale) or a *device value* (already multiplied,
  given to a control that is already scaled). Every "crooked" layout is a design value used
  as a device value or the reverse.

## 1. Process setup (do this first, verify in the binary)

| Rule | Why (measured) |
|---|---|
| DPI awareness comes from the **manifest**: project option *Application → Manifest → DPI awareness = Per Monitor V2* (`<AppDPIAwarenessMode>PerMonitorV2</AppDPIAwarenessMode>` in the `.dproj`). | — |
| The `.dpr` contains **`{$R *.res}`**. | Without it the generated resource (manifest, icon, version) is not linked: the EXE has no manifest at all — DPI-unaware *and* unthemed. |
| **Never** call `SetProcessDpiAwarenessContext` / `SetProcessDPIAware` in the program block or a form unit. | `Vcl.Forms` reads the screen DPI in its initialization. Set later, `Screen.PixelsPerInch` stays 96 on a 192-PPI system: every `TFont.Create` + `Size := 9` yields 12 device px (half size), code-built forms stay unscaled. |
| Verify the **built EXE**, not the `.dproj`: the file must contain the string `PerMonitorV2` (`Select-String -Path app.exe -Pattern PerMonitorV2 -Encoding ascii -Quiet`). At run time `Screen.PixelsPerInch = GetDpiForSystem` must hold. | A green build proves nothing here. |

Keep `Scaled = True` (default) on every form. `Scaled = False` leaves the form at design pixels.

## 2. VCL forms in a DFM (the default — prefer this)

Author every DFM for **96 PPI** and let the VCL scale:

```
object FormCustomer: TFormCustomer
  ClientHeight = 400
  ClientWidth = 640
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -13
  Font.Name = 'Segoe UI'
  Font.Style = []
  PixelsPerInch = 96
  TextHeight = 17
```

- `Font.Height = -13` is the 13-px body token; `PixelsPerInch = 96` is always present in a
  hand-written DFM (a DFM has no comment syntax — keep such notes out of the file).
- Every coordinate, size, `Margins`, `Padding`, `Constraints`,
  `DefaultRowHeight`, `DefaultColWidth`, `ItemHeight`, column `Width` in design pixels.
  All of these are scaled automatically (measured: ×2 at 192, ×3.5 at 336).
- **Fonts: `Font.Height = -<token px>` only.** Never write `Font.Size` into a DFM: the reader
  converts points with the *system* PPI and the form scaling multiplies again — correct on a
  96-PPI machine, **double size** on a 192-PPI machine (measured −80 instead of −40).
- Do not hand-write a DFM at another PPI (192, 144): unstored defaults (`Margins` 3,
  `TVirtualImageList` 16) are then read as *that* PPI and come out half size.
- Font weight comes from the face (`Font.Name = 'Segoe UI Semibold'`, `Font.Style = []`) when
  the design system names a weight; `fsBold` is the bold face, not semibold.
- Controls that keep the form font use `ParentFont = True` (no font block at all); only
  deviating text styles carry a font block with `ParentFont = False`.
- A form saved by the IDE on a HighDPI machine has `PixelsPerInch = 192` and doubled values.
  That is valid; do not "fix" single values in it as if they were 96-based — convert the
  whole file or edit in the IDE. (`Font.Height` there = `-MulDiv(px, 192, 96)`.)

## 3. Controls created in code

The scaling state of the **parent at the moment of `Parent :=`** decides which world applies.

**Pattern A — design values first, Parent last (preferred):**

```pascal
LLabel := TLabel.Create(Self);
LLabel.SetBounds(16, 40, 120, 28);   // design px
LLabel.Font.Height := -20;           // design px (token), never Font.Size here
LLabel.Parent := PanelHost;          // VCL scales bounds and font to the parent's PPI
```

A whole unparented container (panel, frame, view) filled with children works the same way:
build everything in design pixels, assign the container's Parent last.

**Pattern B — already parented: every pixel through `ScaleValue`:**

```pascal
LLabel.Parent := PanelHost;
LLabel.SetBounds(PanelHost.ScaleValue(16), PanelHost.ScaleValue(40),
  PanelHost.ScaleValue(120), PanelHost.ScaleValue(28));
LLabel.Font.Height := -PanelHost.ScaleValue(20);
```

| Order | Geometry | `Font.Height := -20` | `Font.Size := 15` |
|---|---|---|---|
| A: values, then Parent | scaled ✔ | scaled ✔ | **double-scaled ✘** on a HighDPI system |
| Parent, then raw values | **unscaled ✘** | **unscaled ✘** | ✔ (by accident) |
| B: Parent, then `ScaleValue` | ✔ | ✔ with `ScaleValue` | ✔ |

So: **`Font.Height` in design px with pattern A, never `Font.Size` before the Parent.**
Use one pattern per unit. Positions that depend on other controls (`Other.Left + Other.Width`)
are device values — only valid in pattern B.

**Every pixel-valued property is a geometry value — not only `Left/Top/Width/Height`.**
`VertScrollBar.Range`, `TSplitter.MinSize`, `DefaultRowHeight`, `ColWidths[]`, `ItemHeight`,
`Constraints.Min*`, `Margins`, `Padding`, tab stops and indents follow the same table: set
after the Parent they need `ScaleValue`. `ScrollBox.VertScrollBar.Range := Y + 20` with `Y`
counted in design px gives half the range at 200 % — the lower content is unreachable and no
scroll bar appears. Whether the VCL rescales such a property on a later DPI change differs
per property: compute it from a stored design value in `ChangeScale`, or measure it.

**Layout code runs again after a DPI change.** Positions computed from `ClientWidth` (right-
aligned button rows, overflow toolbars, last-column fill) are only multiplied by the VCL on
`WM_DPICHANGED` while the window gets a new size: call the layout routine from `Resize` /
`OnResize` and from `ChangeScale`, or use `Align` / `Anchors` / `TFlowPanel` so there is
nothing to recompute. A layout that is called once from the constructor is a defect.

**Controls whose height follows the font** (`TComboBox`, `TEdit` with `AutoSize`,
`TDateTimePicker`): assigning `Height` has no effect, and the result is not
`token × scale` (measured: an `AutoSize` edit with a 20-px font is 40 px at 192 PPI, not 46).
That is not an "exception" to wave through: a combo box that is lower than the edit next to
it is a visible defect. Either turn the automatism off (`AutoSize := False` on edits), or give
the control a style whose height you own (owner-draw combo with `ItemHeight`), or derive the
design system's control height from what the native control really renders — and then
measure that all controls in a row have the same height at every PPI.

**Forms without a DFM.** `TForm.CreateNew` is *not scaled at all* (measured: 640×368 design
px stay 640×368 device px at 192 PPI; a later monitor change then scales it, so it differs
per monitor). Build it in design pixels and scale once:

```pascal
constructor TDialogConfirm.Create(AOwner: TComponent);
begin
  inherited CreateNew(AOwner);
  Font.Name := 'Segoe UI';
  Font.Height := -13;
  BuildControls;                       // pattern A, design px, form still at 96
  ScaleForCurrentDPI;                  // scales controls, fonts, margins, constraints
  ClientWidth := ScaleValue(480);      // the client size is not scaled by the call above
  ClientHeight := ScaleValue(220);
end;
```

`CreateScaledNew` puts the form into the device world immediately: after it, every value
(including the form font and client size) needs `ScaleValue`. Prefer the pattern above.
Until `ScaleForCurrentDPI` runs, the form is still at 96: inside `BuildControls` every order
is valid and positions may be computed from other controls' design values. After the call
the form is in the device world (pattern B for anything added later), and later monitor
changes scale it correctly. Better still: use a DFM (rule 2).

**Sizes that depend on text** (chips, badges, buttons sized to their caption) are device
values by nature: let the VCL measure (`AutoSize`, `Align`, `TFlowPanel`) instead of storing
`Canvas.TextWidth` results. A stored measured width is only multiplied on a DPI change while
the text is re-rasterised — it clips. If you must measure, do it with the control's own font
after it has its Parent and repeat it in `ChangeScale`.

## 4. Drawing and custom controls

- In `Paint` / `OnPaint` / `OnDrawItem` / `OnDrawCell` every literal pixel goes through
  `ScaleValue(n)` of the control being painted — offsets, paddings, radii, pen widths, icon sizes.
- Fonts while painting: `Canvas.Font := Font` (the control's font is already scaled).
  `Canvas.Font.Height := -12` is a raw device value (tiny at 200 %). `TFont.Create` belongs to
  no control and uses the *system* PPI, not the monitor's.
- Row and item heights come from the token through the framework (`DefaultRowHeight`,
  `ItemHeight` in the DFM, or pattern A/B in code). Do not re-assign scaled values in `Loaded`
  — the DFM values are already scaled (double scaling).
- A custom control that stores its own pixel values (column widths, paddings, icon size)
  keeps them in **design pixels** and overrides
  `procedure ChangeScale(M, D: Integer; isDpiChange: Boolean); override;` to rescale any
  cached device values, or converts with `ScaleValue` at paint time. That also covers a
  window dragged to a monitor with another DPI.
- Icons: `TImageCollection` + `TVirtualImageList` (scales 16 → 32 → 56 automatically);
  source images as SVG or at least at 3.5× the design size. A plain `TImageList` stays 16 px.
  Never stretch one small PNG with `Draw(Rect…)`.
  Hand-rolled size tables are where this breaks: every colour/state variant must exist in
  **every** size the lookup can return (16-px icon: 20 at 125 %, 24, 28, 32, 40 at 250 %,
  56 at 350 %), and a missing variant must fail loudly instead of falling back to another
  colour — a dark icon on a dark bar is invisible, and only at the factors nobody tested.
- A `ChangeScale` override recomputes from the stored design values and must not reset what
  callers or the user changed (a caller's own row height, column widths the user dragged).
- **Symbols are icons, never text glyphs.** A caption of `<`, `>`, `×`, `…`, `▼` or `⌫` is
  drawn at the *text* size, so it scales with the font token instead of the icon token and
  looks tiny next to real icons. Chevrons, close, back-space, drop-down arrows come from the
  icon set at an icon token.
- **Text in a fixed-height row is centred explicitly.** A `TLabel` with `AutoSize = False`
  draws at the top (`Layout = tlTop`); in a bar that is taller than the text it hangs too high,
  and the offset grows with the factor. Set `Layout := tlCenter` (or `DT_VCENTER or
  DT_SINGLELINE` when painting) on every single-line label, status-bar cell and caption of
  fixed height.
- **Equal cells are divided, not auto-fitted.** A raster of equivalent columns (calendar week,
  key pad, tile grid) gets `Width div N` with the remainder spread over the last columns;
  content-based auto-sizing belongs to data tables and makes such a raster ragged.

## 5. Design-system tokens

- One unit holds the tokens as named integer constants in design px: font sizes
  (`cFontBody = 13`), line/row heights, control heights, spacing steps, radii, hairline.
  No scattered literals, no fractional sizes (10.5, 12.5).
- VCL font from a token: `Font.Height := -cFontBody` (13 px = 9.75 pt — not expressible as
  `Font.Size`, which is why points drift from the design).
- A 1-px hairline scales like everything else (`ScaleValue(1)`: 2 px at 200 %, 4 px at 350 %),
  which keeps its visual weight. Use a literal 1 only where the design system explicitly asks
  for a device hairline, and name that constant accordingly.
- A DFM cannot reference constants: its literals are checked against the token unit by
  measurement (rule 7), not by reading.
- Spacing on a **4-px grid** (2 px minimum step): ×1.25, ×1.5, ×1.75 and ×3.5 then land on
  whole pixels. Odd values round (1 px → 4 px at 350 %, 3 px → 11 px), which is where
  off-by-one gaps come from. Half-pixel results (13 px × 3.5 = 45.5 → 46) are expected and correct.
- Defining or reviewing the design system itself (units, grid, typography, HTML prototype,
  one token source for HTML/VCL/FMX/FireUI): [`references/design-system.md`](references/design-system.md).
- Auto-sized controls (`TEdit`, `TLabel`, `TComboBox`) derive their height from font metrics,
  not from `token × factor` (measured: 23 → 40 at 200 %, not 46). Where the design system
  fixes a control height, set `AutoSize = False` and the token height.

## 6. FMX and DX.FireUI

Both work in device-independent units (px at 96) end to end: nothing is rescaled, no code
multiplies by a scale, and precision comes from **whole-unit values** because neither snaps
fractional coordinates for you.

- **FMX**: `Font.Size` is in units, not points, and is ignored while `StyledSettings` still
  contains `Size`; `MultiResBitmap` for images. Read [`references/fmx.md`](references/fmx.md).
- **DX.FireUI**: integer DIP scene, tokens instead of literals, measured text. Read
  [`references/fireui.md`](references/fireui.md).

## 7. Verify by measurement (mandatory for UI work)

A build, a smoke test and a 96-PPI screenshot do not show scaling defects.

1. Run the real EXE at **96 PPI and at a real scaled display** (≥ 200 %). A service or SSH
   session on a build host is 96 PPI and unthemed — good for geometry, not for appearance.
2. For further factors send the form a real **`WM_DPICHANGED`** (`probe/` does this with
   `--simulate-dpi=336`): it runs the genuine VCL per-monitor path. Multiplying
   `Left/Top/Width/Height` yourself is not a test of anything.
3. Compare **numbers, not impressions**: dump each control's bounds and `Font.Height` and
   assert `actual = Round(token × PPI / 96)` (±1 px), as `probe/analyze.py` does.
4. The expected value belongs to **the control**, from a specification (control → token):
   "any token ± 1" passes almost every number at 200 % and proves nothing. Compare the whole
   bounds (left, top, width, height), not only heights and fonts, and also assert that
   - no visible child lies outside its parent's client rectangle (lost buttons after a
     DPI change),
   - no two siblings overlap, and no non-wrapping label is narrower than its text,
   - a scroll box's range reaches the bottom edge of its lowest child,
   - controls that sit in one row have the same height,
   - single-line text in a fixed-height label or bar is vertically centred (dump the label's
     `Layout`),
   - columns of an equal-cell raster differ by at most 1 px,
   - the icon resource actually loaded has the requested size and colour variant.
5. **Look at the screenshots** at each PPI before reporting — clipped text, doubled header
   rows, missing icons and overlaps are found by eye in seconds. A report of "0 deviations"
   next to a screenshot that shows a defect means the analyzer is wrong, not the screenshot.
   Never file a visible defect as a "known exception".
6. **Dialogs, popups and drop-down menus are part of the matrix.** Main views alone leave
   every modal form unmeasured; give the dump/screenshot mode a switch that opens each one.
7. Expected font heights for a 13-px body token: 96 → −13, 120 → −16, 144 → −20, 168 → −23,
   192 → −26, 336 → −46.

The probe (`probe/README.md`) is a ready-made reference: build it, run it on the target
machine, read the deviations.

## Red flags — stop and fix the cause

- A global DPI/scale variable or an own `Px()` helper based on `Screen.PixelsPerInch`.
- `Font.Size` in a `.dfm`, or `Font.Size :=` before a control has its Parent.
- `SetProcessDpiAwarenessContext` anywhere in the application; a `.dpr` without `{$R *.res}`.
- `TForm.CreateNew` without `ScaleForCurrentDPI`.
- Pixel literals in paint code without `ScaleValue`.
- "Verified at 150 %" by a home-made simulation, or only on the build host.
- A pixel literal assigned to *any* property after the Parent is set (`Range`, `MinSize`,
  `DefaultRowHeight`, …) without `ScaleValue`.
- A layout routine that runs only once; `OnResize := nil`.
- A button whose caption is a symbol character instead of an icon.
- A fixed-height label or status-bar cell without `tlCenter`.
- A measurement matrix that covers the main views but no dialog.
- An analyzer that reports 0 errors while a screenshot shows clipping, overlap or missing icons;
  a deviation relabelled as "exception".
- The UI looks right on one machine and wrong on another → a design/device value mix (rule 3)
  or a missing manifest (rule 1); do not compensate with per-machine correction factors.
