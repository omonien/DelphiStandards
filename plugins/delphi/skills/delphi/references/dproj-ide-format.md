# DPROJ / GROUPPROJ — real IDE format and VersionInfo block

Part of the `delphi` skill ([`../SKILL.md`](../SKILL.md)); read on demand.

### 5.2 Project & group files MUST use the real IDE format (MSBuild-green is not enough)

A hand-written `.dproj`/`.groupproj` can build fine from the command line (MSBuild
only needs the `<Import>` + the compiler switches) yet be **broken in the IDE**.
The IDE identifies and lays out projects through metadata MSBuild ignores. When a
project or group won't load or shows empty, it is almost always a missing/wrong
piece of that metadata, not a compile problem. Verified on Delphi 13 Florence:

**`.dproj` — required for the IDE to load it:**

1. **Personality.** `<ProjectExtensions>` MUST start with
   `<Borland.Personality>Delphi.Personality.12</Borland.Personality>` +
   `<Borland.ProjectType>Application|Package</Borland.ProjectType>` **before**
   `<BorlandProject>`. Missing it → *"required personality Generic.Personality is
   not available"* and the project refuses to open.
2. **Full config×platform matrix.** Use the real marker scheme the IDE writes —
   `Base` / `Base_<Plat>` / `Cfg_1` / `Cfg_1_<Plat>` / `Cfg_2` / `Cfg_2_<Plat>`
   PropertyGroups (conditions like `('$(Platform)'=='Win64' and '$(Base)'=='true')
   or '$(Base_Win64)'!=''`), plus `<TargetedPlatforms>` and
   `<SanitizedProjectName>`. `DCC_UnitSearchPath`/`DCC_Namespace` belong in the `Base`
   settings group (all platforms) or a `Base_<Plat>` group (one platform) — never under
   an invented marker. A simplified `Platform_Win64` marker loads but the IDE **rewrites
   the file on open and drops the search path**, silently breaking the cmd-line
   build.

**`.groupproj` — required for the IDE to show its sub-projects:**

- `<ProjectExtensions>` uses `<Borland.Personality>Default.Personality.12</…>` +
  `<Borland.ProjectType/>` + `<BorlandProject><Default.Personality/></BorlandProject>`
  (NOT a `<BorlandGroup>` block).
- Each `<Projects Include="…">` carries **empty** `<Dependencies/>`. GUID
  dependencies leave the group **empty** in the IDE; build order then follows the
  ItemGroup declaration order, so list Core → VCL → consumers.
- Import `$(BDS)\Bin\CodeGear.Group.Targets`. Exactly **one** UTF-8 BOM — a doubled
  BOM triggers `MSB4025 "invalid data at root level"`.
- **Dots in project names are fine** (`DX.HttpSys.Core.dproj`, verified with IDE-written groups). If a
  project is missing in the IDE group, suspect the group file's metadata first (personality,
  `<Dependencies/>`, BOM), not the name.
- Per-project Targets should mirror the IDE form (`Name`, `Name:Clean`, `Name:Make`; the name is the
  sanitized project name, `.` becomes `_`; full example in [`project-templates.md`](project-templates.md))
  and `Build`/`Clean`/`Make` CallTargets list all of them.

Starting templates that already follow these rules: [`project-templates.md`](project-templates.md).

**The reliable method: let the IDE write it, then adopt that.** Rather than
reconstruct the format by hand, add the projects / build once in the IDE and take
the file it saves as authoritative (it also auto-fixes real issues — e.g. it added
`requires vclimg` to clear the `pngimage` W1033 implicit-import warnings). After
adopting the IDE version, re-verify the command-line build still passes and the
output paths still match §5.

**Concrete reference — `.groupproj` (verified working):**

```xml
<Project xmlns="http://schemas.microsoft.com/developer/msbuild/2003">
    <PropertyGroup>
        <ProjectGuid>{A1B2C3D4-...}</ProjectGuid>
    </PropertyGroup>
    <ItemGroup>
        <Projects Include="src\App\App.dproj">
            <Dependencies/>   <!-- empty Dependencies, or the group appears empty -->
        </Projects>
        <Projects Include="tests\App.Tests.dproj">
            <Dependencies/>
        </Projects>
    </ItemGroup>
    <ProjectExtensions>
        <Borland.Personality>Default.Personality.12</Borland.Personality>
        <Borland.ProjectType/>
        <BorlandProject>
            <Default.Personality/>
        </BorlandProject>
    </ProjectExtensions>
    <Target Name="App">
        <MSBuild Projects="src\App\App.dproj"/>
    </Target>
    <Target Name="App_Tests">
        <MSBuild Projects="tests\App.Tests.dproj"/>
    </Target>
    <Target Name="Build">
        <CallTarget Targets="App;App_Tests"/>   <!-- Build order follows these -->
    </Target>
    <Import Project="$(BDS)\Bin\CodeGear.Group.Targets"
            Condition="Exists('$(BDS)\Bin\CodeGear.Group.Targets')"/>
</Project>
```

**Concrete reference — `.dproj` IDE-metadata that MUST match (order matters):**

```xml
<PropertyGroup Condition="'$(Base)'!=''">
    <!-- Settings PropertyGroups use non-empty check (!=''), not ='true' -->
    <DCC_ExeOutput>..\..\build\$(Platform)\$(Config)</DCC_ExeOutput>
    <DCC_DcuOutput>..\..\build\$(Platform)\$(Config)\dcu</DCC_DcuOutput>
    <DCC_DcpOutput>..\..\build\$(Platform)\$(Config)\dcu</DCC_DcpOutput>
</PropertyGroup>
...
<ProjectExtensions>
    <Borland.Personality>Delphi.Personality.12</Borland.Personality>  <!-- FIRST -->
    <Borland.ProjectType>Application</Borland.ProjectType>
    <BorlandProject>
        ...  <!-- VersionInfo + Platforms sections must be complete here too -->
    </BorlandProject>
</ProjectExtensions>
```

VersionInfo (§6) must live in **both** the MSBuild PropertyGroups **and** the
`BorlandProject` section — the IDE edits one and rebuilds from it, so they drift.

### 6.2 BorlandProject Block

```xml
<VersionInfo>
    <VersionInfo Name="IncludeVerInfo">True</VersionInfo>
    <VersionInfo Name="AutoIncBuild">False</VersionInfo>
    <VersionInfo Name="MajorVer">1</VersionInfo>
    <VersionInfo Name="MinorVer">0</VersionInfo>
    <VersionInfo Name="Release">0</VersionInfo>
    <VersionInfo Name="Build">0</VersionInfo>
    <VersionInfo Name="Debug">False</VersionInfo>
    <VersionInfo Name="PreRelease">False</VersionInfo>
    <VersionInfo Name="Special">False</VersionInfo>
    <VersionInfo Name="Private">False</VersionInfo>
    <VersionInfo Name="DLL">False</VersionInfo>
    <VersionInfo Name="Locale">1033</VersionInfo>   <!-- the project's locale, SKILL.md §6.3 -->
    <VersionInfo Name="CodePage">1252</VersionInfo>
</VersionInfo>
```
