# DpiProbe — measuring VCL scaling

A small VCL program that creates a set of forms (DFM variants and code-built forms), then
writes one JSON dump (bounds, fonts, PPI of every control) and two PNGs per form
(`<name>.png` via `PaintTo`, `<name>.screen.png` copied from the screen).

Use it to check a claim about scaling before relying on it, and as a template for the same
dump in an application's own test mode.

## Build

```
python3 gen.py                      # writes the DFM variant units and DpiProbe.Manifest.res
dcc64 -B -NSSystem;Winapi;Vcl;System.Win DpiProbe.dpr
```

`gen.py` also normalises the sources to UTF-8 with BOM and CRLF. The manifest resource has no
DPI entry on purpose: the probe chooses the awareness at start so that one EXE can be measured
in every mode. A real application declares it in the manifest (see the skill, rule 1).

## Run

```
DpiProbe.exe --out=<dir> [--simulate-dpi=336] [--awareness=pmv2|pm|system|unaware|none]
             [--late=1] [--only=<form>]
```

- `--simulate-dpi` sends `WM_DPICHANGED` after the first dump and dumps again (`<name>@sim336`).
- `--late=1` sets the awareness in the program block instead of before `Vcl.Forms` — the
  mistake described in the skill.
- Run it once on a 96-PPI machine (baseline) and once on the scaled machine, then:

```
python3 analyze.py <baseline-dir> <dir> [@sim336]
```

prints every control whose geometry or font deviates by more than 1 px from
`baseline × PPI / 96`, and the rows of the code-built forms side by side.

Deviations that are expected: auto-sized labels, edits and combo boxes (font metrics), the
`Font.Size` label and the `DfmFontSize`, `DfmUnscaled`, `Dfm192`, `Dfm144` variants (they
exist to show the defects).

`../probe-fmx/` is the FireMonkey counterpart (form from an `.fmx` and the same form built in
code; `gen.py` writes the manifest resource, `analyze.py` evaluates lines, text and images in
the captures).
