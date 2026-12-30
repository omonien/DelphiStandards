# Form Smoke Test and C++Builder FrameworkType

Part of the `delphi` skill ([`../SKILL.md`](../SKILL.md)); read on demand.

### 7.1 Form Smoke Test (VCL/FMX projects with `.dfm`/`.fmx` files)

A successful build does **not** prove that every property in a `.dfm`/`.fmx` form is valid. The resource compiler embeds the form text as binary verbatim — invalid property names are only caught at runtime when `TForm.Create` invokes the streaming system, which raises `EReadError: Property X does not exist`. The IDE designer surfaces the same errors when opening the form.

For any project with hand-written or hand-edited `.dfm`/`.fmx` files, add a **form smoke test** that constructs each form once:

- A small console executable per form-heavy project, with `FrameworkType=VCL` or `FMX` and `AppType=Console`.
- Calls `Application.Initialize` (or omits it for VCL) and `TMyForm.Create(nil); .Free`.
- Wraps the call in `try/except`, prints `E.ClassName + E.Message` on failure, exits 0 on success / 1 on exception.
- Wired into the `.groupproj` `Build` target so a full build runs it automatically.

Catches: invalid property names, missing event handlers, removed published members after framework upgrades, AI-introduced typos in form text.

**Why:** AI-generated `.fmx`/`.dfm` files frequently contain invented properties (e.g. `AutoCapture`, `Stroke.Cap`, made-up TBrushKind values) that compile cleanly but blow up the moment the IDE or the running program tries to load the form. A 30-line smoke test catches the entire class of bug at CI time.

**How to apply:** Whenever generating or substantially editing a `.dfm`/`.fmx` for a project that does not already have such a test, add one alongside the form. Skip only if the project already runs the form via existing integration / UI tests.

### 7.2 C++Builder: an RTL-using console/test project needs `FrameworkType` VCL or FMX (not None)

**C++Builder only** (`.cbproj`; not Pascal `.dproj` — a Delphi program always links the RTL). A console **test** project (or any non-GUI tool) that starts out compiling only plain standard C++ (`<cmath>`, `<vector>`, …) is typically generated with `<FrameworkType>None</FrameworkType>`. The moment it pulls in **Delphi RTL** types — `UnicodeString`, `TStringList`, `TPath`, `TMemIniFile`, `TFormatSettings`, `FloatToStr`, … — the **compile still succeeds** but the **link fails** with undefined `System::*` symbols (`TStringList::TStringList()`, `_DynArrayRelease`, `FloatToStr`, …).

**Why:** In `CodeGear.Cpp.Targets` (RAD 37.0) the flag `UsingDelphiRTL` — which gates passing `rtl.bpi` + the RTL helper libs (`rtlhelper;cgcrtl;rtle`) to `ld.lld` — is set **only** when `FrameworkType` is `VCL` or `FMX`:

```xml
<UsingDelphiRTL Condition="'$(FrameworkType)'=='VCL' Or '$(FrameworkType)'=='FMX'">true</UsingDelphiRTL>
```

With `None`, the `UsePackages` / `DynamicRTL` / `PackageImports=rtl.bpi` properties are all present but **inert**, so the RTL is never linked.

**Fix:** set `<FrameworkType>` to `VCL` or `FMX` — and **match the host project** (`FMX` in an FMX project, `VCL` in a VCL project) for consistency, even though the test itself is UI-less. Neither pulls in the GUI package as long as `PackageImports` / `LinkPackageImports` stay explicit (e.g. only `rtl.bpi`): `FrameworkType` decides *whether* the RTL links, `PackageImports` decides *which* packages link. `FRAMEWORK_VCL` / `FRAMEWORK_FMX` is then merely a preprocessor define; no `vcl.bpi` / `fmx.bpi` is added, and the linked output is identical either way (verified: FMX vs. VCL differed only by that define, both link only `rtl.bpi`).

**How to apply:** When a previously std-C++-only `.cbproj` test/tool suddenly reports undefined `System::*` symbols **at link time** (compile clean), check `FrameworkType` first. Same "green compile ≠ working link" class as §7.1 — and the same reason it slips through: an unbuilt/unverified test target looks fine until something first links the RTL.
