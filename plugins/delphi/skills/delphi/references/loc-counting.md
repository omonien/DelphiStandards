# Lines of Code — Counting Rule

Part of the `delphi` skill ([`../SKILL.md`](../SKILL.md)); read on demand.

When asked for the LOC of a Delphi project, report **application code** and **test code** separately, and report both **total LOC** (`wc -l`) and **effective LOC** (excluding blank lines and comments).

### Files counted

| Bucket | Files |
|---|---|
| Application | `src/**/*.pas`, `src/**/*.fmx`, `*.dpr` at project root |
| Tests | `tests/**/*.pas`, `tests/**/*.dpr` |

### Files NOT counted

- `.dproj` (MSBuild XML config — generated, not source)
- `.res`, `.dcu`, `.exe`, `.app` (binaries)
- `libs/**` (third-party / submodules — DUnitX, etc.)
- `build/**` (output dir), `build-scripts/**` (build scripts)
- `docs/**` (markdown, PRDs, plans)
- IDE local files (`*.local`, `*.dsk`, `__history/`, `__recovery/`)

### Effective-LOC stripper (bash awk)

Strips blank lines, `//` line comments, and `{ ... }` block comments (the standard XML doc header form). `(* ... *)` block comments aren't stripped — Delphi codebases under these rules don't use them.

```bash
code_only() {
  LC_ALL=C awk '
    NR == 1 { sub(/^\357\273\277/, "") }
    { sub(/\r$/, "") }
    /^[[:space:]]*$/ { next }
    /^[[:space:]]*\/\// { next }
    /^[[:space:]]*{[^$]/ { in_brace = 1 }
    in_brace && /}/ { in_brace = 0; next }
    in_brace { next }
    { print }
  ' "$1" | wc -l
}
```

Delphi sources are UTF-8 with BOM and CRLF (SKILL.md §1); the first two lines of the script exist for that:

- **BOM:** it sits in front of the first line, so a unit starting with its `/// <summary>` header would not match the `//` rule and the comment would count as code. `LC_ALL=C` makes awk compare bytes, so the octal BOM pattern matches in gawk too.
- **CR:** a CRLF blank line is a lone `\r`. macOS awk (one-true-awk) does not know `\s`, so the former `/^\s*$/` counted every blank line of a CRLF file as code. Hence `[[:space:]]` throughout, and the CR is stripped first so no rule has to think about it.

The `unit` line and `end.` are code: an empty unit `unit Foo; end.` counts as at least one effective line. Verified 2026-11-11 against hand-counted CRLF+BOM samples and a Python counter (identical totals on a 4,300-line project).

### Standard report shape

Two tables (per-bucket totals + per-file breakdown), plus the **tests-to-app ratio** (effective LOC). A healthy ratio for a test-first project sits around 0.7–1.2:1.
