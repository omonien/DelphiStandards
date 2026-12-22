# FMX — precise rendering at every scale (Windows)

Part of the `delphi-highdpi` skill ([`../SKILL.md`](../SKILL.md)); read when building or
hand-writing FireMonkey forms. Measured with `probe-fmx/` on Delphi 13: 96 PPI and a real
192-PPI window (Direct2D, GDI+ and Skia canvases); fractional scales only emulated
(`SetForcedScale`, offscreen) — treat those rows as indicative.

## Model

FMX works in device-independent units throughout: a form with `ClientWidth = 400` has
400 physical pixels at 96 PPI and 800 at 192 (`Handle.Scale = 2`). An `.fmx` has no design
PPI and nothing is ever rescaled — so the VCL rules about `PixelsPerInch`, `Font.Height` and
`ScaleValue` do not apply, and no code may multiply by a scale.

## Rules

1. **Manifest: Per Monitor V2** (`AppDPIAwarenessMode` in the `.dproj`, `{$R *.res}` in the
   `.dpr`). FMX never sets the awareness itself. Unaware, Windows pixel-doubles the window:
   scale 1, 400 px client, blocky text.
2. **Whole units only.** No `Position.X = 10.5`, no `Width := Parent.Width / 3`. FMX does not
   snap: `AbsoluteRect` keeps 60.5 or 43.3333 and the edge is drawn as mixed pixels.

   | 1-unit stroke | integer position | x.5 position | column edge at 43.33 |
   |---|---|---|---|
   | scale 1 | 1 px opaque | two half-grey px | mixed pixel |
   | scale 2 | 2 px opaque | 2 px opaque | mixed pixel |
   | 1.25 / 1.5 / 1.75 / 3.5 (emulated) | partly mixed | mixed | mostly mixed |

   Split columns into integer widths and let one `Align = Client` column take the rest.
   At fractional scales a 1-unit line cannot be crisp; when you draw yourself, place it with
   `Canvas.AlignToPixel…` and use a thickness of `Round(1 * Scale) / Scale`.
3. **`Font.Size` is in units (px at 96), not points**: size 12 gives a 9-px cap height at
   scale 1 and 17 px at scale 2 (rasterised at full resolution). A 13-px design token is
   `Font.Size = 13`; VCL "9 pt" is FMX 12.
4. **A font size only takes effect without `TStyledSetting.Size`.** With the default
   `StyledSettings` a label with `TextSettings.Font.Size = 24` renders at 12 (measured, in
   `.fmx` and in code alike):

   ```pascal
   LabelTitle.StyledSettings := LabelTitle.StyledSettings - [TStyledSetting.Size];
   LabelTitle.TextSettings.Font.Size := 18;
   ```

   In an `.fmx`: `StyledSettings = [Family, Style, FontColor]` next to
   `TextSettings.Font.Size = 18.000000000000000000`. The same holds for `Family`, `Style`
   and `FontColor`: remove the setting you override.
5. **Fixed heights for text controls.** The height of an auto-sized label depends on canvas
   and scale (16 with Direct2D/Skia, 18 or 17.5 with GDI+). Give text boxes the token height.
6. **Images**: `MultiResBitmap` (or `TImageList` + `TGlyph`) with at least the 1.0 and 2.0
   entries — at scale 2 the 2.0 entry is used pixel-exact; a 1×-only bitmap is interpolated.
   Fractional scales always interpolate, so prefer vector (paths, SVG via Skia) for icons.
   `DisableInterpolation` keeps a 1× bitmap sharp on Direct2D/GDI+ but not on Skia.
7. **Hand-written `.fmx`**: only units; `Size.Width` / `Size.Height` with
   `Size.PlatformDefault = False`; decimal point, never comma; non-ASCII text as `#nnn`
   code points; `FormFactor.*` and `DesignerMasterStyle` are designer data, not scaling.
   Always load the form once in a smoke test.
8. A monitor change (`WM_DPICHANGED`) only changes the scale and recreates resources; the
   layout in units stays as it is. Nothing to handle unless you cache bitmaps yourself.

## Verify

- `Control.MakeScreenshot` equals the window pixel for pixel on Direct2D and Skia (measured at
  scale 2), so it is a valid capture in automated runs.
- A session without a desktop (service, SSH) silently falls back to the **GDI+ canvas** even
  with `GlobalUseDirect2D = True`: geometry is representative, text pixels are not. Log the
  canvas class name with every capture.
- Not measured: real monitors at 125/150/175/350 % and Direct2D at fractional scales.
