# VCL Font.Height vs Font.Size (HighDPI trap)

Part of the `delphi` skill ([`../SKILL.md`](../SKILL.md)); read on demand.

Verified in Delphi 13 (`Vcl.Graphics.TFont`, BDS 37.0). The typical confusion:
the Object Inspector shows `Height = -20` and `Size = 8` on the same control —
the text is 8 pt, not “20 px large”.

**They are one value, two units. Size does not win.**

| Property | Unit | DFM | Role |
|---|---|---|---|
| `Font.Height` | pixels at the font’s `PixelsPerInch` | **stored** | only persisted field |
| `Font.Size` | points (1/72″) | `stored False` | computed view / setter |

```pascal
function TFont.GetSize: Integer;
begin
  Result := -MulDiv(Height, 72, FPixelsPerInch);
end;

procedure TFont.SetSize(const Value: Integer);
begin
  if GetSize <> Value then
    Height := -MulDiv(Value, FPixelsPerInch, 72);
end;
```

Object Inspector `Size` is `Abs(Height) * 72 / PixelsPerInch`, rounded.
On a form saved at `PixelsPerInch = 192`, `Height = -20` **is** 8 pt
(`20 * 72 / 192 = 7.5`). There is no conflict and no precedence — the
text is small because −20 was authored as if the DFM were 96 DPI
(where −20 ≈ 15 pt).

**Rules**

1. **VCL DFM: write `Font.Height` only.** Never add `Font.Size` to a
   `.dfm`. `stored False` keeps the IDE from writing it; a hand-added
   `Font.Size` would still be applied by `TReader` and recompute
   `Height` from *screen* PPI at load time, fighting form scaling.
2. **Compute Height from the desired point size and the form’s
   `PixelsPerInch`:**
   `Height = -MulDiv(Points, PixelsPerInch, 72)`
3. **Never treat `Height` as “96-DPI pixels”** when the DFM header is
   `PixelsPerInch = 192` (or any value ≠ 96). That is the agent default
   mistake: `Height = -20` looks “a bit larger than 11” and is 8 pt.
4. **Runtime code:** set `Font.Size := 11` (points, uses the font’s
   current PPI after scaling). Set `Font.Height` only when you already
   know the target PPI.

**192 PPI cheat sheet** (a form saved on a 200 % display):

| Points | `Font.Height` |
|---|---|
| 8 | −21 |
| 9 | −24 |
| 10 | −27 |
| 11 | −29 |
| 12 | −32 |
| 14 | −37 |
| 16 | −43 |
| 18 | −48 |

Negative `Height` = character cell without internal leading (GDI
convention). Positive `Height` includes leading — do not use that in
DFMs.

#### FMX

`FMX.Graphics.TFont` has **no `Height`**. Only `Size: Single` (default
12.0), stored, device-independent. Set `Font.Size` in the `.fmx` / in
code. Do not invent a `Height` property or apply the VCL pixel formula.
