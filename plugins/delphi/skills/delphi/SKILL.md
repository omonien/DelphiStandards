---
name: delphi
description: >
  Use when creating, editing or reviewing Delphi / RAD Studio code or project files (.pas, .dpr, .dpk, .dfm, .fmx,
  .dproj, .groupproj), scaffolding a new Delphi project, or running a Delphi build or test - invoke BEFORE touching
  such a file. Also for questions about encoding (UTF-8 BOM, CRLF), naming and coding style, scoped enums, project
  layout, build output paths, DPROJ editing and normalization, VersionInfo, unit headers, DUnitX,
  DelphiBuildDPROJ.ps1, FireDAC, threading, Linux64 / WSL builds, rdbg debugging, LOC counting.
  Triggers: "Delphi", "RAD Studio", "Embarcadero", "Object Pascal", "FireMonkey", "FMX", "VCL", "DPROJ", "DUnitX",
  "FireDAC", ".pas file".
---

# Delphi Project Rules

These are the normative rules for all Delphi work. The
[Delphi Style Guide](https://github.com/omonien/DelphiStandards/blob/master/Delphi%20Style%20Guide%20EN.md)
([DE](https://github.com/omonien/DelphiStandards/blob/master/Delphi%20Style%20Guide%20DE.md)) is the readable
version of §2 for people. Where the two disagree, this skill wins and the guide gets corrected.

Sections marked **→ reference** carry only the rule here; the details are in `references/` and are read on demand
(table at the end). Section numbers are stable and referenced from other files — append, never renumber.

**Precedence.** A project's own instructions (`CLAUDE.md`, `AGENTS.md`) may override the style defaults in §2, the
layout in §3 and the output root folder in §5 (`bin\$(Platform)\$(Config)` instead of `build\…`). They cannot
override the fixed rules: file encoding (§1), `$(Platform)\$(Config)` in every output path and no absolute paths in
a shared `.dproj` (§5).

**Site-specific companion.** If a skill named `delphi-local` is installed, load it right after this one. It holds
what does not belong in a public skill: the build hosts and personal defaults such as the copyright holder.

**Project decisions** (license, copyright holder, company name, project type, UI framework, tests yes/no) are
looked up in this order: the project's own instructions, then `delphi-local`, then ask the user. Never invent one.

> **Ignore `__history/` and `__recovery/` folders!** The IDE fills them with old file versions. The current code always
> lives in the parent directory — never read code from `__history/` or use it as a reference.

## Agent Behavior on Existing Projects

Before any modification of an existing Delphi project, scan for deviations from the rule set:
- Wrong encoding/BOM/line endings
- Missing or non-Delphi `.gitignore`/`.gitattributes`
- Output paths without `$(Platform)\$(Config)`, absolute paths in a shared `.dproj`
- Naming or style violations
- Incomplete VersionInfo

If deviations are found: **do not modify autonomously.** Ask the user — (a) auto-correct or (b) only document and
report? Modify only after explicit confirmation.

Not a deviation: output next to the project file (`.\$(Platform)\$(Config)`, the IDE default) instead of the root
`build\` folder, DCUs without their own `dcu` subfolder (§5), and a pure-ASCII `.dpr`/`.dpk` without BOM (§1).

### Scope of Rule Checks (Project vs. Submodules)

Rule checks apply by default **only to the current project/repository itself** (tracked source, project files,
build/test assets that belong to this repo). Git submodules are external dependencies and **out of default compliance
scope**.

- Do **not** report submodule violations as project rule violations during standard audits.
- Do **not** auto-correct files inside submodules.
- If work explicitly requires editing inside a submodule, stop and ask the user first: (a) enforce this rule set in
  the submodule changes, or (b) follow the submodule's own conventions and only document deviations.

## 1. File Encoding

| File | Encoding | Note |
|---|---|---|
| `.pas` | UTF-8 with BOM (`EF BB BF`) | Without BOM the IDE reads the file in the system code page and corrupts non-ASCII characters |
| `.dpr`, `.dpk` | UTF-8 with BOM as soon as the file contains a non-ASCII character; write new ones with BOM | The IDE writes pure-ASCII project sources without BOM — leave those alone |
| `.dfm`, `.fmx` | Text format, pure ASCII, no BOM; non-ASCII characters in codepoint syntax `#<n>` | `Caption = 'Stra'#223'e'`; never raw UTF-8 bytes. Leave binary form files as they are |
| `.dproj`, `.groupproj` | UTF-8 with at most **one** BOM; the IDE writes one, write new files with one | A doubled BOM breaks MSBuild (MSB4025). A missing BOM is not a deviation |
| All of the above | CRLF | LF causes parser/build errors |

### 1.1 Agent-written files: verify bytes after every Write

Agent Write tools default to **LF without BOM** — every newly written or freshly created `.pas` file silently
violates the table above unless fixed. After writing, **verify at byte level** and convert if needed:

```bash
python3 <skill-dir>/scripts/encoding_check.py <dir-or-file>   # report; add --fix to convert
head -c 3 file.pas | od -An -tx1                       # must be "ef bb bf" (UTF-8 BOM)
# CRLF: count bytes, not lines — `grep -c $'\r$'` is unreliable on some Windows/Git-Bash setups.
python -c "d=open('file.pas','rb').read(); print(d.count(b'\r\n'), d.count(b'\n'))"
```

`--fix` adds the BOM and converts line endings. It never changes the encoding: a source that is not valid UTF-8
(legacy ANSI) gets its line endings fixed but no BOM, and a form file keeps its raw non-ASCII bytes. Both are
reported as needing manual work, and the exit code stays 1.

Editing an existing correctly-encoded file with Edit preserves its encoding; the risk is `Write` (new files / full
rewrites). Files written without BOM and with LF still compile, so a green build proves nothing here.

**Running the scripts.** They are in this skill's `scripts/` folder and need Python 3.10+ (`python3`, on Windows
`python`). Call them by their full path with the project as working directory:
`python3 <skill-dir>/scripts/<name>.py <path-in-project>`. The shorter `python scripts/…` below means exactly that.

## 2. Coding Style

§2.1–§2.7 are the rules. Rationale and longer examples:
[`references/coding-style.md`](references/coding-style.md) for agents, the Style Guide (links above) for people.
Do not copy the Style Guide into projects — link it.

### 2.1 Naming Conventions

PascalCase throughout.

**Units**
- Hierarchical dot notation
- Forms: `*.Form.pas` · Data Modules: `*.DM.pas`
- Filename = unit name
- Example: `Customer.Details.Form.pas`

**Projects / programs (`.dpr`/`.dproj`)**
- Hierarchical dot names like units: `<Prefix>.<Product>[.<Part>].dproj`, tests `<Prefix>.<Product>.Tests.dproj`
  (`program DX.HttpSys.Tests;`). Dots in project names work in the IDE, MSBuild and `.groupproj` files.

**Types**

| Kind | Prefix | Example |
|---|---|---|
| Class | `T` | `TCustomer` |
| Interface | `I` | `ILogger` |
| Record | `T` | `TPoint3D` |
| Exception | `E` | `EInvalidOperation` |
| Enum | `T` | `TOrderStatus` |

**Variables**

| Scope | Prefix | Example |
|---|---|---|
| Local | `L` | `LUserName` |
| Field | `F` | `FConnectionString` |
| Global | `G` | `GAppConfig` (avoid; fine as unit-internal state in `implementation`) |
| Loop counter | – | `i`, `j`, `k` |
| Record field | – | `X`, `ModuleName` (always public, no prefix) |

**Constants**

| Kind | Prefix | Example |
|---|---|---|
| General | `c` | `cMaxRetries` |
| String | `sc` | `scErrorMessage` |
| Resource string | `rs` | `rsWelcomeText` |
| System-level | ALL_CAPS | `APP_VERSION` |

**Parameters**
- `A` + PascalCase: `AValue`, `AUserID`
- `const` for parameters that are not modified; `var`/`out` explicit for output — `out` when the routine always
  sets the value, `var` when it reads it first

**Methods**
- Procedures: verb prefix (`SaveDocument`, `ValidateUserInput`)
- Functions: `Get`/`Is`/`Can` prefix (`GetUserName`, `IsValid`, `CanExecute`)
- Events are named `On…`; a handler delegates to a `Do…` method that holds the logic (`ButtonLoginClick` → `DoLogin`)

**Components**
- Component-type prefix: `ButtonLogin`, `EditUserName`, `GridCustomers`
- No `F`/`L`/`G` on component instances

**Forms / Data Modules**

| Kind | Class name | Instance name |
|---|---|---|
| Form | `TForm` + context (`TFormMain`) | without `T` (`FormMain`) |
| Data Module | `TDM` + context (`TDMCustomerDetails`) | without `T` (`DMCustomerDetails`) |

**Utility classes and helpers**
- Stateless utility class: `class sealed` with `class` methods only, named `T…Utils` (`TPathUtils`)
- The suffix `Helper` is reserved for real `class helper` / `record helper` types: `T<TypeName>Helper`

### 2.2 Enums — Scoped Only

All enums MUST be scoped:

```pascal
{$SCOPEDENUMS ON}
type
  TOrderStatus = (Created, Confirmed, Shipped, Delivered, Cancelled);
{$SCOPEDENUMS OFF}

// Usage: always fully qualified
var LStatus := TOrderStatus.Confirmed;
```

Forbidden:

```pascal
type
  TOrderStatus = (osCreated, osConfirmed, osShipped);  // unscoped + prefix
```

### 2.3 Form Design — Prefer DFM/FMX

Forms for VCL and FireMonkey applications MUST be designed via `.dfm` / `.fmx` files in the IDE designer.
Manipulating form elements in source code is only permitted for **dynamic content** (e.g. variable-length lists,
data-driven controls).

**Rationale:** Creating forms entirely in source bypasses the DFM/FMX scaling system and regularly causes layout and
scaling problems under HighDPI.

**Any UI work — forms, `.dfm`/`.fmx` files, controls created in code, paint code, DX.FireUI screens, design
systems/tokens — follows the `delphi-ui` skill** (invoke it before touching such a file): measured rules for
scaling, fonts, tokens and verification at 100 % and on scaled displays. Source:
[omonien/DelphiStandards `plugins/delphi-ui`](https://github.com/omonien/DelphiStandards/tree/master/plugins/delphi-ui).

### 2.4 Char-in-set tests: use `CharInSet`, not `Ch in [...]`

`SomeChar in ['a'..'z', '.', '#']` compiles but warns **W1050 "WideChar reduced to byte char in set expressions"** —
`Char` is a 2-byte `WideChar`, the set literal is a byte set, so the compiler silently narrows and the test is only
correct for the low 256 code points. Use `CharInSet(SomeChar, [...])` (from `System.SysUtils`) instead:

```pascal
if CharInSet(Peek, ['A'..'Z', 'a'..'z', '_']) then …   // no W1050, Unicode-safe
```

### 2.5 VCL Font.Height vs Font.Size — → reference

`Font.Height` (pixels at the font's PPI, stored) and `Font.Size` (points, `stored False`) are one value in two units;
`Height = -MulDiv(Points, PixelsPerInch, 72)`. In a VCL DFM write `Font.Height` only and compute it from the form's
`PixelsPerInch` (192-PPI form: 11 pt = −29). FMX has no `Height`, only `Size`. Details and cheat sheet:
[`references/vcl-fonts.md`](references/vcl-fonts.md). Hand-written DFMs are authored at 96 PPI with
`Font.Height = -<px token>`; why `Font.Size` double-scales and the code-built cases: `delphi-ui` skill.

### 2.6 Formatting

- **2 spaces** per block, no tabs. **120 characters** maximum line length.
- One statement per line. `begin` and `end` each on their own line — for methods and for control structures.
- Use `begin..end` even around a single statement. Only a lone `raise`, `Exit`, `Continue` or `Break` may follow
  `then`/`do` directly.
- Compiler directives in upper case inside braces (`{$IFDEF DEBUG}`), not indented; nested ones may be.
- Comments: `//` single line, `{ }` multi-line, `(* *)` only for temporarily disabled code, `///` XML documentation.
- `uses`: group by origin (RTL, framework, third party, own units); units needed only by the implementation go into
  the `implementation` uses clause.

```pascal
procedure TCustomer.Save;
begin
  if not IsValid then
    Exit;

  if FIsNew then
  begin
    InsertRecord;
  end
  else
  begin
    UpdateRecord;
  end;
end;
```

### 2.7 Language Rules

Use only language features the project's **oldest** target compiler supports (inline variables need 10.3, custom
managed records 10.4, multiline strings 12).

| Topic | Rule |
|---|---|
| Freeing objects | `try..finally` with **`FreeAndNil(LObj)`**, not `.Free`. Several objects: set all to `nil` before `try`, create inside, free all in one `finally`. Not for objects another object frees: components with an `Owner`, items of an owning list. |
| `try..except` | Only when the error can be handled meaningfully; catch specific classes; re-raise with a bare `raise;`. **Never an empty `except` block** — the one exception is code that must not fail (logging, exception handlers, `finalization`), and then with a comment saying why. |
| `with` | Never. |
| Inline variables | Prefer declaring at the point of use (`for var i := …`, `var LResult := …`). |
| Collections | Fixed size or return value: `TArray<T>`. Growing list of values: `TList<T>`. Objects with ownership: `TObjectList<T>.Create(True)`. Lookup: `TDictionary<K,V>`. |
| Records | Plain data structures (DTOs, value types); fields are public and unprefixed. Behaviour-only code belongs in a `class sealed` utility class instead. |
| Helpers | A helper cannot add fields, only one helper per type is active in a scope, and since 10.1 Berlin a helper **cannot reach `private` or `strict private` members** of the extended type — only `protected` and `public`. Do not rely on the `with Self do` loophole. |
| Anonymous methods | For short local logic and `reference to` callback types (`TProc`, `TFunc<T>`, `TThread.Queue`). They are **not** assignable to `of object` events such as `TNotifyEvent` (`OnClick`) — E2010. |
| Numerics | No `=` on floats — compare with an epsilon (`SameValue`). Money in `Currency` or `TBcd`, never `Double`. `Variant` only where a technology requires it (COM). |
| Properties | Fields `private`. Add a getter/setter only when it carries logic; getters/setters `protected` if overriding is intended. |
| Locking | `TMonitor.Enter(Self)` … `finally TMonitor.Exit(Self)` for simple cases; threading gotchas → [`references/threading.md`](references/threading.md). |
| Multiline strings | With Delphi 12+: `'''` on its own lines; the closing delimiter's indentation is stripped from every line. |
| Documentation | XML doc comments (`/// <summary>`) on every public type, method, property and constant; add `<param>`, `<returns>`, `<exception>`, `<remarks>` where they tell the reader something. Comment the why, not the what. |

## 3. Project Layout

### 3.1 Project type decides the optional parts — ask first

Clarify the **project type** at project start and propose the optional layout parts accordingly:

| Project type | `demo/` | Packages (`.dpk`) |
|---|---|---|
| **App** (end-user application) | propose **no** — the app itself is the runnable showcase | propose **no** |
| **Library** | propose **yes** | propose **no** — consumed as source units via search path |
| **IDE plugin** | propose **no** | **yes** — the design-time package IS the deliverable (§5.1, §8.1 apply) |

Both are **ask-first features** — never scaffold them silently:

- **Demos are a library feature.** Only libraries need a `demo/` folder; never create one for an app-type project.
  Even for libraries, create demos only after the user confirms.
- **Packages only for IDE plugins.** Libraries ship **no** runtime or design-time packages by default — consumers add
  `src/` to their search path. Offer packages as an optional extra and create them only on explicit request.

The **UI framework** is a second, independent ask-first axis: project type decides `demo/` and packages, the
framework decides `src/FMX/` / `src/VCL/` (§3.2).

### 3.2 Layout

Full layout — a library with all optional parts agreed. Omit what was not agreed: the **project type** decides
`demo/` and packages (§3.1), the **UI framework** decides `src/FMX/` / `src/VCL/` (an app typically has neither
`demo/` nor `.dpk` files, and a headless project has neither framework folder):

```
<project>/
├── src/                        # Source units; an app's or package's project files (.dpr/.dpk + .dproj)
│   ├── FMX/                    # FMX units — only if the project uses FMX
│   └── VCL/                    # VCL units — only if the project uses VCL
├── demo/                       # Demo apps (libraries only, after confirmation)
│   ├── FMX/
│   └── VCL/
├── tests/                      # DUnitX test project
├── build/                      # Build artifacts (git-ignored)
│   └── $(Platform)/$(Config)/
│       ├── *.exe, *.bpl
│       └── dcu/                # DCU + DCP
├── build-scripts/              # Build scripts (version-controlled)
│   └── DelphiBuildDPROJ.ps1
├── docs/                       # Documentation
├── libs/                       # External deps (Git submodules)
├── <Project>.groupproj         # Project group
├── .gitignore                  # Delphi-optimized
└── .gitattributes              # Delphi-optimized
```

Principles:
- **UI framework decided at project start** — FMX, VCL, both, or none (headless). There is **no silent
  dual-framework default**, not even for libraries — ask, the same way `demo/` and packages are ask-first (§3.1)
- **`src/FMX/` / `src/VCL/` folders are created only when** the app or library actually contains such units/forms
- **Core framework-agnostic** (RTL only) — UI-free, testable headless; the UI layer lives in its framework folder as
  a separate app/package, never in the core
- **FMX/VCL separated at unit level** (`src/FMX`, `src/VCL`); separate FMX/VCL packages only when packages were
  agreed at all (§3.1)
- **Build output** lives exclusively under `/build/...`, never in the source tree
- **External deps** as Git submodules under `/libs`
- **Project files sit next to their main source**: an app's or package's `.dpr`/`.dpk` and `.dproj` in `src/`, the
  test project in `tests/`, each demo in its `demo/` folder. A library consumed as source units has **no** project
  file in `src/` — its projects are the test project and, if agreed, demos and packages
- **One `.groupproj`** covers all projects present (app/library projects, packages, demos, tests)

### 3.3 New project — checklist

1. Settle the project decisions: name, project type (§3.1), UI framework (§3.2), tests yes/no (§7), license and
   copyright holder (§8), target Delphi version (default: the newest installed).
2. Create the layout from §3.2, only with the agreed parts, and `git init` if it is not a repository yet.
3. `.gitignore` and `.gitattributes` from the templates (§4), then `git add --renormalize .`.
4. Project files from [`references/project-templates.md`](references/project-templates.md) (fresh GUID each,
   VersionInfo per §6): the app or package project in `src/`, the test project in `tests/`, the `.groupproj` in the
   root. A source-only library gets no project in `src/` (§3.2).
5. `build-scripts/DelphiBuildDPROJ.ps1` (§9).
6. If tests were agreed: DUnitX submodule and test project (§7).
7. Verify: `python scripts/encoding_check.py <project>`, `python scripts/dproj_validate.py <file.dproj>`, then a
   build (§11). Where an IDE is at hand, open the project once and adopt what it saves (§5.2).
8. Record the decisions and the build/test commands in the project's own instructions file. Do not copy this
   skill's rules or the Style Guide into the project.
9. Initial commit.

## 4. Git

Mandatory files in the project root (content from omonien/DelphiStandards):

| File | Source |
|---|---|
| `.gitignore` | [Delphi GitIgnore.txt](https://raw.githubusercontent.com/omonien/DelphiStandards/master/Delphi%20GitIgnore.txt) |
| `.gitattributes` | [Delphi GitAttributes.txt](https://raw.githubusercontent.com/omonien/DelphiStandards/master/Delphi%20GitAttributes.txt) |

Ensures: no DCU/EXE/temp files in the repo, CRLF normalization, correct text/binary handling. `*.dproj.user`,
`*.local` and the generated `*.res` stay untracked.

## 5. Build & Output Paths (DPROJ)

Set in every new `.dproj`:

| Output | Path from the repository root |
|---|---|
| EXE / BPL | `build\$(Platform)\$(Config)` |
| DCU | `build\$(Platform)\$(Config)\dcu` |
| DCP (packages only) | `build\$(Platform)\$(Config)\dcu` |

The `.dproj` stores the path relative to its own folder: `..\build\$(Platform)\$(Config)` for a project in `src\`
or `tests\`, `..\..\build\…` one level deeper.

**Fixed:** every output path contains `$(Platform)\$(Config)`, in every PropertyGroup — a hard-coded `bin\` or
`output\` breaks multi-platform and multi-config builds. The only exception is §5.1. Search paths in the shared `.dproj` are relative; machine-specific absolute
paths belong in `.dproj.user`.

**Default, for new projects:** the root `build\` folder, so the source tree stays clean. Existing projects that
build to `.\$(Platform)\$(Config)` next to the project file are valid, with or without a `dcu` subfolder — do not migrate them unasked.

### 5.1 Exception: IDE-Loaded Packages

For design-time packages and their runtime deps loaded by the IDE:

| Output | Path |
|---|---|
| BPL | `$(BDSCOMMONDIR)\Bpl` for Win32, `$(BDSCOMMONDIR)\Bpl\$(Platform)` for every other platform |
| DCP | `$(BDSCOMMONDIR)\Dcp` for Win32, `$(BDSCOMMONDIR)\Dcp\$(Platform)` for every other platform |
| DCU | `build\$(Platform)\$(Config)\dcu` (unchanged) |

Reason: these are the IDE's own default package folders (`EnvOptions.proj` of Delphi 13), and the installer puts
`Bpl` and `Bpl\Win64` on the Windows `PATH` — no Library Path entry needed. The platform subfolder keeps a Win64
BPL from overwriting the Win32 one. Set the paths in the `Base_<Plat>` groups.

### 5.2 Project & group files MUST use the real IDE format — → reference

MSBuild-green is not enough: the IDE needs `<Borland.Personality>Delphi.Personality.12</Borland.Personality>` first in
`<ProjectExtensions>`, the full `Base`/`Base_<Plat>`/`Cfg_n`/`Cfg_n_<Plat>` matrix, `<TargetedPlatforms>` and
`<SanitizedProjectName>`; a `.groupproj` needs `Default.Personality.12`, **empty** `<Dependencies/>` per project and
exactly one BOM.
The reliable method: let the IDE write the file once, adopt it, re-verify the command-line build. Rules and verified
examples: [`references/dproj-ide-format.md`](references/dproj-ide-format.md); starting templates:
[`references/project-templates.md`](references/project-templates.md); property reference:
[`references/dproj-format.md`](references/dproj-format.md).

### 5.3 Editing, validating and normalizing a `.dproj`

Read the file first, then make targeted edits — never regenerate an existing `.dproj`.

```xml
<DCCReference Include="Customer.Repository.pas"/>                 <!-- plain unit -->
<DCCReference Include="VCL\Main.Form.pas">                        <!-- form: instance name, FormType dfm or fmx -->
    <Form>FormMain</Form>
    <FormType>dfm</FormType>
</DCCReference>
<DCCReference Include="Customer.DM.pas">                          <!-- data module -->
    <Form>DMCustomer</Form>
    <FormType>dfm</FormType>
    <DesignClass>TDataModule</DesignClass>
</DCCReference>
```

- A unit added to the `.dproj` also goes into the `uses … in '…'` list of the `.dpr`.
- Search path: append to `DCC_UnitSearchPath` **in the group that already sets it** (a path in `Base_Win64`
  overrides one you add to `Base`); in a new project that is the `Base` settings group. Relative paths only, and
  `$(DCC_UnitSearchPath)` stays last.
- Version change: every place listed in §6.3.

```bash
python scripts/dproj_validate.py  <file.dproj>              # structure, output paths, VersionInfo consistency
python scripts/dproj_normalize.py <file.dproj> --in-place   # stable element order, duplicates removed
```

Exit codes: the validator returns 1 on ERRORs. The normalizer returns **1 when it changed the file** and 0 when
there was nothing to do — 1 is not a failure there, so do not chain it with `&&`.

Validate after every hand edit and fix all ERRORs. Normalize a `.dproj` the IDE has saved before committing it:
since Delphi 10 the IDE reshuffles elements on every save, which buries the real change in the diff. Running the
normalizer twice must give no further diff. Rules, the optional pre-commit hook and ProjectMagician compatibility:
[`references/dproj-normalization.md`](references/dproj-normalization.md).

How to call the scripts: §1.1. Copy them into a project's `build-scripts/` only when a git hook or CI job needs
them.

## 6. VersionInfo (DPROJ)

`IncludeVerInfo` MUST be `True`. VersionInfo MUST be set in both MSBuild PropertyGroups **and** BorlandProject
sections.

### 6.1 Required Keys

| Key | Rule | Example |
|---|---|---|
| `CompanyName` | From the project decisions | `Example Corp` |
| `FileDescription` | Module description | `DX.Scribe Code Editor Engine` |
| `FileVersion` | = `MajorVer.MinorVer.Release.Build` | `1.0.0.0` |
| `InternalName` | Project name without extension | `DX.Scribe.Engine` |
| `LegalCopyright` | `Copyright © <year> <copyright holder>` | `Copyright © 2026 Example Corp` |
| `LegalTrademarks` | empty (default) | |
| `OriginalFilename` | Output filename | `DX.Scribe.Engine.bpl` |
| `ProductName` | Product name | `DX.Scribe` |
| `ProductVersion` | Consistent across all packages | `1.0.0.0` |
| `Comments` | Optional, e.g. license | `MIT License` |

Company and copyright holder come from the project decisions (or `delphi-local`). If neither names one, ask — do
not invent a company and do not leave the keys empty.

### 6.2 BorlandProject Block — → reference

The `<VersionInfo>` block with all keys (`IncludeVerInfo`, `MajorVer`…`Locale`, `CodePage`) is in
[`references/dproj-ide-format.md`](references/dproj-ide-format.md).

### 6.3 Rules

- Version numbers consistent: `MajorVer.MinorVer.Release.Build` = `FileVersion` = `ProductVersion`
- A version change touches **all** of these: `VerInfo_MajorVer` / `VerInfo_MinorVer` / `VerInfo_Release` /
  `VerInfo_Build` (the IDE omits them while the version is 1.0.0.0 — add them), `FileVersion` and `ProductVersion`
  in **every** Windows `VerInfo_Keys` (platform groups can carry their own and override `Base`), and the
  `<VersionInfo>` / `<VersionInfoKeys>` entries of the BorlandProject block. `dproj_validate.py` reports drift.
- `Locale`: the project's language — `1033` (English, US) unless the project decisions say otherwise, e.g. `1031`
  (German)
- `DLL`: `True` for `.bpl`, `False` for `.exe`
- New projects start at `1.0.0.0`

### 6.4 VersionInfo is inert without `{$R *.res}` in the program

VersionInfo configured in the `.dproj` (both sections, all keys) produces **nothing in the EXE** unless the
`.dpr`/`.dpk` links the build-generated version resource. The build step emits `<project>.res` from the VersionInfo
keys, but only a `{$R *.res}` directive in the program actually links it in:

```pascal
program MyApp;
{$APPTYPE CONSOLE}
{$R *.res}   // <-- without this the version resource is never embedded
uses …
```

Symptom of the omission: the build is green, the `.dproj` looks complete, but the compiled binary carries no
FileVersion/CompanyName/… (verify by reading the built file's properties, not just the `.dproj`). Every
`.dpr`/`.dpk` that must carry VersionInfo needs `{$R *.res}` — the generated `.res` is a build artifact and stays
git-ignored. (The IDE adds `{$R *.res}` automatically; hand-written project files often miss it.)

## 7. Unit Tests

- Framework: **DUnitX**, as a Git submodule: `git submodule add https://github.com/VSoftTechnologies/DUnitX.git libs/DUnitX`
- Create tests only after the user confirms (project decision)
- Test project `tests/<Project>.Tests.dproj` (console), search path `..\src;..\libs\DUnitX\Source`; template in
  [`references/project-templates.md`](references/project-templates.md)
- One naming scheme for test methods per project; keep the one already in use. Arrange / Act / Assert inside.
- **`Assert.WillRaise` checks exact class equality**, not inheritance — asserting a base exception class (e.g.
  expecting `EXDataHttpException` while the code raises the subclass `EXDataHttpForbidden`) fails. Use
  **`Assert.WillRaiseDescendant`** whenever the raised type may be a subclass of the expected one.
- The attribute form is **`[WillRaise(EMyError)]`** (optional second argument `exDescendant`). DUnitX has no
  `[ExpectedException]` attribute.

### 7.1 Form Smoke Test (VCL/FMX projects with `.dfm`/`.fmx` files) — → reference

A build does not validate form text: invalid property names surface only at runtime as `EReadError`. Every project
with hand-written or hand-edited `.dfm`/`.fmx` files gets a small console smoke test that constructs each form once
(exit 0 / 1), wired into the `.groupproj` `Build` target. Add it whenever you generate or substantially edit such a
file. Recipe, plus the C++Builder `FrameworkType` link trap (§7.2):
[`references/form-smoke-test.md`](references/form-smoke-test.md).

## 8. Unit Header (Mandatory)

Ask the user first: which license (MIT or other) and which copyright holder — unless the project decisions already
say so.

The header MUST be the first thing in the file, followed by one blank line and `unit <name>;` (template:
`assets/unit-header-template.txt`):

```pascal
/// <summary>
/// <unit-name>
/// <short-description>
/// </summary>
///
/// <remarks>
/// <detailed-description>
/// </remarks>
///
/// <copyright>
/// Copyright © <year> <copyright-holder>
/// Licensed under <license>
/// </copyright>

unit <unit-name>;
```

| Placeholder | Meaning |
|---|---|
| `<unit-name>` | Fully qualified unit name |
| `<short-description>` | One-line summary |
| `<detailed-description>` | Multi-line explanation |
| `<year>` | Current year (4-digit) |
| `<copyright-holder>` | From the project decisions |
| `<license>` | From the project decisions, e.g. `MIT` |

No author, created or modified lines — version control records those.

### 8.1 Applies to `unit` and `program`, NOT to `package` (`.dpk`)

The header rule covers **`.pas` (`unit …`)** and **`.dpr` (`program …`)** — the IDE preserves a comment block placed
before `program`.

It does **NOT** apply to **`.dpk` (`package …`)**. The IDE's project manager rewrites a `.dpk` on every save and
**discards everything before `package …;`**, so a `///`-doc header there is silently lost on the next IDE save and
only creates churn. For a package, put the "speaking" description in the compiler directive instead — it survives
IDE saves and shows up in the BPL:

```pascal
package DX.Html.Core;

{$R *.res}
{ ... standard IMPLICITBUILDING block ... }
{$DESCRIPTION 'DX.Html core rendering engine (RTL)'}
{$IMPLICITBUILD ON}
```

(Verified against Delphi 13: stock packages like `IndyCore.dpk` start directly with `package …;` +
`{$DESCRIPTION '…'}`, no comment header. Hand-maintained RTL build packages that the IDE does not manage as projects
may still carry a block header, but IDE-managed packages must not.)

## 9. Build & Verification

After generating code, attempt to compile autonomously.

- Tool: `DelphiBuildDPROJ.ps1` from [omonien/DelphiStandards](https://github.com/omonien/DelphiStandards)
  ([raw](https://raw.githubusercontent.com/omonien/DelphiStandards/master/DelphiBuildDPROJ.ps1))
- Local placement: `/build-scripts/DelphiBuildDPROJ.ps1`
- The script auto-selects the newest installed Delphi version (typically Delphi 13)
- If a specific version is required: ask the user

## 10. Toolchain — Installation Paths

Delphi installs at `C:\Program Files (x86)\Embarcadero\Studio\<version>\`:

| Delphi | Version folder |
|---|---|
| 10.3 Rio | `20.0` |
| 10.4 Sydney | `21.0` |
| 11 Alexandria | `22.0` |
| 12 Athens | `23.0` |
| 13 Florence | `37.0` |

`rsvars.bat` is at `<install>\bin\rsvars.bat`.

`DelphiBuildDPROJ.ps1` wraps `rsvars.bat` + `msbuild` — direct invocation is normally not needed.

## 11. Build & Test Recipe

Delphi compiles only on Windows; the machine you are on decides what you can verify. The recipe below is the "test
command" a workflow asks for (baseline before a change, verification before completion) — there is no `npm test`.

- **On a machine without Delphi** (macOS, Linux, a Windows box without RAD Studio) you can check encoding, read
  code and use git. **Never claim a build or test result there** — report "unverified — needs a build on a Delphi
  host", or run the build on a remote Windows host if one is available.
- **Which hosts exist** and how to reach them is site-specific: `delphi-local` skill or the project's own
  instructions. If neither names a host, ask.
- UI runs (FMX/VCL) need an interactive desktop session, not a service or plain SSH session.

```powershell
# Build (from the project root; the script auto-selects the newest installed Delphi)
build-scripts\DelphiBuildDPROJ.ps1 -ProjectFile src\<Project>.dproj -Config Debug -Platform Win64
# Tests: build the DUnitX project the same way, then run it — exit code <> 0 means failures
build-scripts\DelphiBuildDPROJ.ps1 -ProjectFile tests\<Project>.Tests.dproj -Config Debug -Platform Win64
build\Win64\Debug\<Project>.Tests.exe
```

Pass `-DelphiVersion` when the project targets an older compiler than the newest one installed.

TDD on Delphi: every red/green step is a full compile. Batch per slice — write the tests for the slice, one build to
watch them fail, implement, one build to watch them pass. The failing run is not optional.

Project-specific search paths, framework dependencies and extra build steps belong in the project's own
instructions (`## Build`, `## Test`), not here.

## 12.–14. Debugging, FireDAC, Threading — → reference

| § | Topic | Reference |
|---|---|---|
| 12 | Debugging a compiled EXE with the rdbg plugin | [`references/debugging-rdbg.md`](references/debugging-rdbg.md) |
| 13 | FireDAC: data module architecture, parameter types, migrations, old server versions | [`references/firedac.md`](references/firedac.md) |
| 14 | `TThread.Queue`/`Synchronize` in console tools, shutdown deadlocks | [`references/threading.md`](references/threading.md) |

## 15. Linux64 — → reference

- Headless build without an IDE-registered SDK: `/p:Platform=Linux64` plus `/p:Profile_sysroot=<SDK>` and
  `/p:Profile_LibraryPath=…`; without them the link fails with `unable to find library -lgcc_s, -lc, …`.
- WSL on the build machine runs the ELF straight from the build output — no PAServer needed for build, run and test.
- FMXLinux: give parallel instances their own `HOME`.

Command lines, the SDK layout and known issues: [`references/linux64.md`](references/linux64.md).

## 16. Related Skills

| Skill | Use when |
|---|---|
| [`delphi-ui`](https://github.com/omonien/DelphiStandards/blob/master/plugins/delphi-ui/skills/delphi-ui/SKILL.md) | Any work on forms, `.dfm`/`.fmx` files, controls created in code, paint code, DX.FireUI screens or a design system — and whenever a UI must look right on scaled (HighDPI) displays (§2.3). |
| [`delphi-android-r8`](https://github.com/omonien/DelphiStandards/blob/master/plugins/delphi-android-r8/skills/delphi-android-r8/SKILL.md) | A Delphi FMX Android app ships to Google Play as an AAB and Play Console warns about missing DEX optimization or obfuscation, the DEX is over 10 MB, or the app crashes on start because `classes.dex` is incomplete. |
| `delphi-local` (private, optional) | Always, if installed: build hosts and personal defaults. |

## References (read on demand)

| File | Read when |
|---|---|
| [`references/coding-style.md`](references/coding-style.md) | a §2 rule needs its rationale or a longer example: error handling patterns, collections, records vs. classes, helpers, documentation |
| [`references/project-templates.md`](references/project-templates.md) | creating a `.dpr`, `.dproj`, `.dpk`, DUnitX project or `.groupproj` from scratch |
| [`references/dproj-ide-format.md`](references/dproj-ide-format.md) | hand-editing a `.dproj`/`.groupproj`, VersionInfo block, IDE refuses to load a project |
| [`references/dproj-format.md`](references/dproj-format.md) | looking up a DPROJ property, `TargetedPlatforms` bitmask or `ProjectVersion` value |
| [`references/dproj-normalization.md`](references/dproj-normalization.md) | what the normalizer changes, pre-commit hook, exit codes |
| [`references/vcl-fonts.md`](references/vcl-fonts.md) | setting fonts in a VCL DFM, HighDPI font sizes |
| [`references/form-smoke-test.md`](references/form-smoke-test.md) | adding the form smoke test; C++Builder test project fails to link RTL symbols |
| [`references/firedac.md`](references/firedac.md) | any FireDAC/Firebird/InterBase code: data modules, parameter types, migrations, threading, old server versions |
| [`references/threading.md`](references/threading.md) | `TThread.Queue`/`Synchronize`, console tools reusing VCL-era units, shutdown deadlocks |
| [`references/debugging-rdbg.md`](references/debugging-rdbg.md) | debugging a compiled Delphi EXE with the rdbg plugin |
| [`references/linux64.md`](references/linux64.md) | Linux64 builds, the Linux SDK, WSL test runs, FMXLinux |
| [`references/loc-counting.md`](references/loc-counting.md) | asked for lines of code |
