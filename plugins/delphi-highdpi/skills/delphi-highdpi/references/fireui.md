# DX.FireUI — precise rendering at every scale

Part of the `delphi-highdpi` skill ([`../SKILL.md`](../SKILL.md)); read when working on a
[DX.FireUI](https://github.com/omonien/DX.FireUI) application or on its Windows host.

DX.FireUI has no VCL/FMX back end: a view builds a scene (draw list of box, frame, line,
text, path) in **integer device-independent pixels (DIP, 1/96 inch)**; the Windows host
renders it with Direct2D/DirectWrite at the DPI of the window (Per Monitor V2, set by the host
at start; `WM_DPICHANGED` rebuilds target and scene). There is nothing to scale in
application code — and nothing may be scaled there.

## Rules for application code

1. **Only DIP, only integers.** No `GetDpiForWindow`, `MulDiv` or scale factors in views.
   Coordinates, sizes and stroke widths are whole DIP; no `div 2` centring that yields
   half values for odd differences — compute the split so both parts are integers.
2. **Font sizes are tokens, whole DIP** (11/12/13/18 …), taken from the token unit.
   Fractional sizes (10.5, 11.5, 12.5) are not design-system values and rasterise differently
   at every scale. The size of a native editor overlay equals the drawn field text size.
3. **Tokens instead of literals**: font size *and* box height per text style (a text box is
   at least the font's line height — a 13-DIP box around 10.5-DIP text clips), control
   heights, spacing steps, radii, hairline. Colour and metric literals in views are defects.
4. **Measure text, do not estimate it.** Widths come from `FireUI.TextMeasure`
   (DirectWrite, same factory as drawing), never from `Length(S) * 6.4`.
5. **Lay out with rows/flows**, not with sums of literals
   (`AX + AW - 12 - 104 - 8 - 112 …`): one changed token must not require editing offsets.
6. Icons are vector paths (24-unit grid) drawn at whole-DIP sizes and positions.

## Pixel grid (host)

Measured on the offscreen renderer (`RenderToPng`, same `DrawScene` path as the window) at
100/125/150/175/200/350 %. *Opaque + intermediate* pixel rows of a 1-DIP line:

| Scale | without snapping | with snapping (`FireUI.PixelSnap`) |
|---|---|---|
| 100 % | 0 + 2 (two half-grey rows) | 1 + 0 |
| 125 % | 1 + 2 | 1 + 0 |
| 150 % | 0 + 2 | 2 + 0 |
| 175 % | 1 + 2 | 2 + 0 |
| 200 % | 2 + 0 | 2 + 0 |
| 350 % | 2 + 2 | 4 + 0 |

Without snapping a 1-DIP line is centred on the integer coordinate, so it is blurred even at
100 %; frames and box edges are soft at every fractional scale. The fix (branch
`fix/win32-pixel-snapping`, check whether it is merged in the revision you build against):

- every edge of an axis-parallel box is rounded to the device grid on its own
  (`Floor(v * S + 0.5)`, never x and width separately) — neighbours neither gap nor overlap;
- frame and axis-parallel line widths are whole device pixels, at least 1, the frame stroke
  lies entirely inside the snapped outer edge; such lines are drawn as filled rectangles;
- text, slanted lines and paths stay anti-aliased and unsnapped;
- the logical client size is truncated (`pixels * 96 div dpi`) and every edge on the logical
  outer edge is put on the last device pixel of the target, so no strip of clear colour
  remains; native editor overlays use the same snapped edges as the drawn field;
- empty or negative sizes and zero-width lines draw nothing.

A back end for another platform has to provide the same guarantees.

## Verify

- Render the screens with the host's `--screenshot <png> --size WxH --scale N` at
  N = 1, 1.25, 1.5, 1.75, 2, 3.5 and check pixels, not impressions: `spike/tests/check-pixel-snap.py`
  asserts that every hairline covers exactly `max(1, round(t × S))` opaque device pixels with
  no intermediate colours.
- The offscreen target renders text in greyscale; ClearType appearance and the real
  per-monitor change need a look at the window on a scaled display.
