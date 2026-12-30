# Project Templates

Part of the `delphi` skill ([`../SKILL.md`](../SKILL.md)); read on demand.

Starting points for new project files. They follow the layout in SKILL.md §3.2: an app's or package's project
files live in `src\`, the test project in `tests\`, output goes to the root `build\` folder (§5), the `.groupproj`
sits in the repository root. A library consumed as source units has no project in `src\` — only the test project
(and demos, if agreed).

**Status.** The console and VCL `.dproj` below were built with `DelphiBuildDPROJ.ps1` on Delphi 13 (Debug/Win64 and
Release/Win32): Debug/Release defines apply, VersionInfo is embedded, the VCL EXE carries the PerMonitorV2 manifest.
The FMX, package, test and library variants are described as differences and are not build-verified. None of the
templates has been round-tripped through the IDE — open a new project there once and adopt what it saves
([`dproj-ide-format.md`](dproj-ide-format.md)).

**Placeholders**

| Placeholder | Value |
|---|---|
| `{{GUID}}` | fresh GUID, upper case, in braces: `python -c "import uuid; print('{'+str(uuid.uuid4()).upper()+'}')"` |
| `{{PROJECT_NAME}}` | project name without extension, dots allowed: `DX.Sample.App` |
| `{{SANITIZED_NAME}}` | project name with every non-identifier character replaced by `_`: `DX_Sample_App` |
| `{{PROJECT_VERSION}}` | `ProjectVersion` of the target Delphi, see [`dproj-format.md`](dproj-format.md) |
| `{{COMPANY}}`, `{{COPYRIGHT_HOLDER}}`, `{{PRODUCT}}`, `{{DESCRIPTION}}`, `{{YEAR}}` | VersionInfo values, SKILL.md §6 |
| `{{EXT}}` | `exe`, `bpl` or `dll` |

Write every file as UTF-8 with BOM and CRLF (the `.dfm`/`.fmx` without BOM) and check with
`python scripts/encoding_check.py`.

Every `.dpr` and `.pas` made from these templates starts with the unit header (SKILL.md §8), and its public types
and methods get XML doc comments (§2.7). Both are left out below to keep the templates short. A `.dpk` gets no
header (§8.1).

---

## Console application

**`src\{{PROJECT_NAME}}.dpr`**

```pascal
program {{PROJECT_NAME}};

{$APPTYPE CONSOLE}

{$R *.res}

uses
  System.SysUtils;

begin
  try
    Writeln('{{PROJECT_NAME}}');
  except
    on E: Exception do
    begin
      Writeln(E.ClassName, ': ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
```

**`src\{{PROJECT_NAME}}.dproj`** — the full template; the other project types are differences to it.

```xml
<Project xmlns="http://schemas.microsoft.com/developer/msbuild/2003">
    <PropertyGroup>
        <ProjectGuid>{{GUID}}</ProjectGuid>
        <ProjectVersion>{{PROJECT_VERSION}}</ProjectVersion>
        <FrameworkType>None</FrameworkType>
        <Base>True</Base>
        <Config Condition="'$(Config)'==''">Debug</Config>
        <Platform Condition="'$(Platform)'==''">Win64</Platform>
        <ProjectName Condition="'$(ProjectName)'==''">{{PROJECT_NAME}}</ProjectName>
        <TargetedPlatforms>3</TargetedPlatforms>
        <AppType>Console</AppType>
        <MainSource>{{PROJECT_NAME}}.dpr</MainSource>
    </PropertyGroup>
    <PropertyGroup Condition="'$(Config)'=='Base' or '$(Base)'!=''">
        <Base>true</Base>
    </PropertyGroup>
    <PropertyGroup Condition="('$(Platform)'=='Win32' and '$(Base)'=='true') or '$(Base_Win32)'!=''">
        <Base_Win32>true</Base_Win32>
        <CfgParent>Base</CfgParent>
        <Base>true</Base>
    </PropertyGroup>
    <PropertyGroup Condition="('$(Platform)'=='Win64' and '$(Base)'=='true') or '$(Base_Win64)'!=''">
        <Base_Win64>true</Base_Win64>
        <CfgParent>Base</CfgParent>
        <Base>true</Base>
    </PropertyGroup>
    <PropertyGroup Condition="'$(Config)'=='Debug' or '$(Cfg_1)'!=''">
        <Cfg_1>true</Cfg_1>
        <CfgParent>Base</CfgParent>
        <Base>true</Base>
    </PropertyGroup>
    <PropertyGroup Condition="('$(Platform)'=='Win32' and '$(Cfg_1)'=='true') or '$(Cfg_1_Win32)'!=''">
        <Cfg_1_Win32>true</Cfg_1_Win32>
        <CfgParent>Cfg_1</CfgParent>
        <Cfg_1>true</Cfg_1>
        <Base>true</Base>
    </PropertyGroup>
    <PropertyGroup Condition="('$(Platform)'=='Win64' and '$(Cfg_1)'=='true') or '$(Cfg_1_Win64)'!=''">
        <Cfg_1_Win64>true</Cfg_1_Win64>
        <CfgParent>Cfg_1</CfgParent>
        <Cfg_1>true</Cfg_1>
        <Base>true</Base>
    </PropertyGroup>
    <PropertyGroup Condition="'$(Config)'=='Release' or '$(Cfg_2)'!=''">
        <Cfg_2>true</Cfg_2>
        <CfgParent>Base</CfgParent>
        <Base>true</Base>
    </PropertyGroup>
    <PropertyGroup Condition="'$(Base)'!=''">
        <SanitizedProjectName>{{SANITIZED_NAME}}</SanitizedProjectName>
        <DCC_DcuOutput>..\build\$(Platform)\$(Config)\dcu</DCC_DcuOutput>
        <DCC_ExeOutput>..\build\$(Platform)\$(Config)</DCC_ExeOutput>
        <DCC_Namespace>System;Xml;Data;Datasnap;Web;Soap;$(DCC_Namespace)</DCC_Namespace>
        <VerInfo_IncludeVerInfo>true</VerInfo_IncludeVerInfo>
        <VerInfo_Locale>1033</VerInfo_Locale>
        <VerInfo_Keys>CompanyName={{COMPANY}};FileDescription={{DESCRIPTION}};FileVersion=1.0.0.0;InternalName={{PROJECT_NAME}};LegalCopyright=Copyright © {{YEAR}} {{COPYRIGHT_HOLDER}};LegalTrademarks=;OriginalFilename={{PROJECT_NAME}}.{{EXT}};ProductName={{PRODUCT}};ProductVersion=1.0.0.0;Comments=</VerInfo_Keys>
    </PropertyGroup>
    <PropertyGroup Condition="'$(Base_Win32)'!=''">
        <DCC_Namespace>Winapi;System.Win;Data.Win;Datasnap.Win;Web.Win;Soap.Win;Xml.Win;Bde;$(DCC_Namespace)</DCC_Namespace>
        <DCC_ConsoleTarget>true</DCC_ConsoleTarget>
    </PropertyGroup>
    <PropertyGroup Condition="'$(Base_Win64)'!=''">
        <DCC_Namespace>Winapi;System.Win;Data.Win;Datasnap.Win;Web.Win;Soap.Win;Xml.Win;$(DCC_Namespace)</DCC_Namespace>
        <DCC_ConsoleTarget>true</DCC_ConsoleTarget>
    </PropertyGroup>
    <PropertyGroup Condition="'$(Cfg_1)'!=''">
        <DCC_Define>DEBUG;$(DCC_Define)</DCC_Define>
        <DCC_DebugDCUs>true</DCC_DebugDCUs>
        <DCC_Optimize>false</DCC_Optimize>
        <DCC_GenerateStackFrames>true</DCC_GenerateStackFrames>
        <DCC_DebugInfoInExe>true</DCC_DebugInfoInExe>
        <DCC_RemoteDebug>true</DCC_RemoteDebug>
    </PropertyGroup>
    <PropertyGroup Condition="'$(Cfg_1_Win32)'!=''">
        <DCC_RemoteDebug>false</DCC_RemoteDebug>
    </PropertyGroup>
    <PropertyGroup Condition="'$(Cfg_2)'!=''">
        <DCC_Define>RELEASE;$(DCC_Define)</DCC_Define>
        <DCC_LocalDebugSymbols>false</DCC_LocalDebugSymbols>
        <DCC_SymbolReferenceInfo>0</DCC_SymbolReferenceInfo>
        <DCC_DebugInformation>0</DCC_DebugInformation>
    </PropertyGroup>
    <ItemGroup>
        <DelphiCompile Include="$(MainSource)">
            <MainSource>MainSource</MainSource>
        </DelphiCompile>
        <BuildConfiguration Include="Base">
            <Key>Base</Key>
        </BuildConfiguration>
        <BuildConfiguration Include="Debug">
            <Key>Cfg_1</Key>
            <CfgParent>Base</CfgParent>
        </BuildConfiguration>
        <BuildConfiguration Include="Release">
            <Key>Cfg_2</Key>
            <CfgParent>Base</CfgParent>
        </BuildConfiguration>
    </ItemGroup>
    <ProjectExtensions>
        <Borland.Personality>Delphi.Personality.12</Borland.Personality>
        <Borland.ProjectType>Application</Borland.ProjectType>
        <BorlandProject>
            <Delphi.Personality>
                <Source>
                    <Source Name="MainSource">{{PROJECT_NAME}}.dpr</Source>
                </Source>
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
                    <VersionInfo Name="Locale">1033</VersionInfo>
                    <VersionInfo Name="CodePage">1252</VersionInfo>
                </VersionInfo>
                <VersionInfoKeys>
                    <VersionInfoKeys Name="CompanyName">{{COMPANY}}</VersionInfoKeys>
                    <VersionInfoKeys Name="FileDescription">{{DESCRIPTION}}</VersionInfoKeys>
                    <VersionInfoKeys Name="FileVersion">1.0.0.0</VersionInfoKeys>
                    <VersionInfoKeys Name="InternalName">{{PROJECT_NAME}}</VersionInfoKeys>
                    <VersionInfoKeys Name="LegalCopyright">Copyright © {{YEAR}} {{COPYRIGHT_HOLDER}}</VersionInfoKeys>
                    <VersionInfoKeys Name="LegalTrademarks"/>
                    <VersionInfoKeys Name="OriginalFilename">{{PROJECT_NAME}}.{{EXT}}</VersionInfoKeys>
                    <VersionInfoKeys Name="ProductName">{{PRODUCT}}</VersionInfoKeys>
                    <VersionInfoKeys Name="ProductVersion">1.0.0.0</VersionInfoKeys>
                    <VersionInfoKeys Name="Comments"/>
                </VersionInfoKeys>
            </Delphi.Personality>
            <Platforms>
                <Platform value="Win32">True</Platform>
                <Platform value="Win64">True</Platform>
            </Platforms>
        </BorlandProject>
        <ProjectFileVersion>12</ProjectFileVersion>
    </ProjectExtensions>
    <Import Project="$(BDS)\Bin\CodeGear.Delphi.Targets" Condition="Exists('$(BDS)\Bin\CodeGear.Delphi.Targets')"/>
    <Import Project="$(APPDATA)\Embarcadero\$(BDSAPPDATABASEDIR)\$(PRODUCTVERSION)\UserTools.proj" Condition="Exists('$(APPDATA)\Embarcadero\$(BDSAPPDATABASEDIR)\$(PRODUCTVERSION)\UserTools.proj')"/>
</Project>
```

Points that are easy to get wrong:

- The `Cfg_1` / `Cfg_2` marker groups (`'$(Config)'=='Debug' or '$(Cfg_1)'!=''`) must exist. Without them the
  settings groups never apply and a "Debug" build compiles without `DEBUG`.
- `<Form>` in a `DCCReference` holds the **instance** name (`FormMain`), not the class name.
- Version numbers: the IDE leaves out `VerInfo_MajorVer` / `VerInfo_MinorVer` / `VerInfo_Release` /
  `VerInfo_Build` while they are at their defaults (1.0.0.0). Add them to the `Base` group as soon as the version
  changes, and keep `VerInfo_Keys` and the `BorlandProject` block in step (SKILL.md §6).
- `VerInfo_Locale` / `Locale`: `1033` is English (US); set the project's own (SKILL.md §6.3).
- Default `Platform` is `Win64`; change the condition line if the project is Win32-first.

---

## VCL application

**`src\{{PROJECT_NAME}}.dpr`**

```pascal
program {{PROJECT_NAME}};

uses
  Vcl.Forms,
  Main.Form in 'VCL\Main.Form.pas' {FormMain};

{$R *.res}

begin
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TFormMain, FormMain);
  Application.Run;
end.
```

**`.dproj` — differences to the console template**

| Where | Change |
|---|---|
| first group | `<FrameworkType>VCL</FrameworkType>`, `<AppType>Application</AppType>` |
| `Base` settings group | `DCC_Namespace`: `System;Xml;Data;Datasnap;Web;Soap;Vcl;Vcl.Imaging;Vcl.Touch;Vcl.Samples;Vcl.Shell;$(DCC_Namespace)` |
| `Base_Win32`, `Base_Win64` | replace `DCC_ConsoleTarget` with `<AppDPIAwarenessMode>PerMonitorV2</AppDPIAwarenessMode>` and `<Manifest_File>$(BDS)\bin\default_app.manifest</Manifest_File>` |
| source `ItemGroup` | one `DCCReference` per form, see below |

```xml
<DCCReference Include="VCL\Main.Form.pas">
    <Form>FormMain</Form>
    <FormType>dfm</FormType>
</DCCReference>
```

Form and `.dfm` themselves follow the `delphi-ui` skill.

---

## FMX application

**`src\{{PROJECT_NAME}}.dpr`**

```pascal
program {{PROJECT_NAME}};

uses
  System.StartUpCopy,
  FMX.Forms,
  Main.Form in 'FMX\Main.Form.pas' {FormMain};

{$R *.res}

begin
  Application.Initialize;
  Application.CreateForm(TFormMain, FormMain);
  Application.Run;
end.
```

**`.dproj` — differences to the console template:** `FrameworkType` `FMX`, `AppType` `Application`, no
`DCC_ConsoleTarget`, `FormType` `fmx` in the `DCCReference`. `DCC_Namespace` stays as it is — FMX units are
referenced by their full names.

An FMX project that targets more than Windows needs per-platform groups, deployment entries and SDK settings that
only the IDE writes correctly. Create a cross-platform FMX project in the IDE and adopt its file; use this section
for Windows-only FMX tools at most.

---

## Package (BPL) — IDE plugins only (SKILL.md §3.1)

**`src\{{PROJECT_NAME}}.dpk`** — no comment header before `package` (SKILL.md §8.1):

```pascal
package {{PROJECT_NAME}};

{$R *.res}
{$IFDEF IMPLICITBUILDING This IFDEF should not be used by users}
{$ALIGN 8}
{$ASSERTIONS ON}
{$BOOLEVAL OFF}
{$DEBUGINFO OFF}
{$EXTENDEDSYNTAX ON}
{$IMPORTEDDATA ON}
{$IOCHECKS ON}
{$LOCALSYMBOLS ON}
{$LONGSTRINGS ON}
{$OPENSTRINGS ON}
{$OPTIMIZATION OFF}
{$OVERFLOWCHECKS OFF}
{$RANGECHECKS OFF}
{$REFERENCEINFO ON}
{$SAFEDIVIDE OFF}
{$STACKFRAMES ON}
{$TYPEDADDRESS OFF}
{$VARSTRINGCHECKS ON}
{$WRITEABLECONST OFF}
{$MINENUMSIZE 1}
{$IMAGEBASE $400000}
{$DEFINE DEBUG}
{$ENDIF IMPLICITBUILDING}
{$DESCRIPTION '{{DESCRIPTION}}'}
{$IMPLICITBUILD ON}

requires
  rtl;

contains
  My.Unit in 'My.Unit.pas';

end.
```

**`.dproj` — differences to the console template:** `AppType` `Package`, `MainSource` `{{PROJECT_NAME}}.dpk`,
`Borland.ProjectType` `Package`, `{{EXT}}` `bpl`, `DLL` `True` in the VersionInfo block, no `DCC_ConsoleTarget`.
The IDE also writes package metadata into the `Base` settings group: `<GenPackage>true</GenPackage>`,
`<GenDll>true</GenDll>` and, for a design-time-only package, `<DesignOnlyPackage>true</DesignOnlyPackage>`
(`<RuntimeOnlyPackage>` for a runtime-only one). A design-time package that uses the ToolsAPI lists `designide`
under `requires`. These differences are not build-verified — create the package in the IDE where you can.

Output for an IDE-loaded package (SKILL.md §5.1): Win32 in the base folders, every other platform in its own
subfolder, so the BPLs do not overwrite each other.

```xml
<!-- Base settings group -->
<DCC_DcuOutput>..\build\$(Platform)\$(Config)\dcu</DCC_DcuOutput>
<!-- Base_Win32 settings group -->
<DCC_BplOutput>$(BDSCOMMONDIR)\Bpl</DCC_BplOutput>
<DCC_DcpOutput>$(BDSCOMMONDIR)\Dcp</DCC_DcpOutput>
<!-- Base_Win64 settings group -->
<DCC_BplOutput>$(BDSCOMMONDIR)\Bpl\$(Platform)</DCC_BplOutput>
<DCC_DcpOutput>$(BDSCOMMONDIR)\Dcp\$(Platform)</DCC_DcpOutput>
```

---

## DUnitX test project

**`tests\{{PROJECT_NAME}}.Tests.dpr`**

```pascal
program {{PROJECT_NAME}}.Tests;

{$APPTYPE CONSOLE}

{$R *.res}

uses
  System.SysUtils,
  DUnitX.Loggers.Console,
  DUnitX.Loggers.Xml.NUnit,
  DUnitX.TestFramework,
  {{PROJECT_NAME}}.Sample.Tests in '{{PROJECT_NAME}}.Sample.Tests.pas';

var
  LRunner: ITestRunner;
  LResults: IRunResults;
begin
  try
    TDUnitX.CheckCommandLine;
    LRunner := TDUnitX.CreateRunner;
    LRunner.UseRTTI := True;
    LRunner.FailsOnNoAsserts := False;
    LRunner.AddLogger(TDUnitXConsoleLogger.Create(True));
    LRunner.AddLogger(TDUnitXXmlNUnitFileLogger.Create(TDUnitX.Options.XMLOutputFile));

    LResults := LRunner.Execute;
    if not LResults.AllPassed then
    begin
      System.ExitCode := EXIT_ERRORS;
    end;
  except
    on E: Exception do
    begin
      System.Writeln(E.ClassName, ': ', E.Message);
      System.ExitCode := EXIT_ERRORS;
    end;
  end;
end.
```

The runner never waits for a key press: it is run unattended, and the exit code is the result.

**`tests\{{PROJECT_NAME}}.Sample.Tests.pas`**

```pascal
unit {{PROJECT_NAME}}.Sample.Tests;

interface

uses
  DUnitX.TestFramework;

type
  [TestFixture]
  TSampleTests = class
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
    [Test]
    procedure TestAdditionReturnsSum;
  end;

implementation

procedure TSampleTests.Setup;
begin
  // create the objects under test
end;

procedure TSampleTests.TearDown;
begin
  // free them
end;

procedure TSampleTests.TestAdditionReturnsSum;
begin
  // Arrange / Act / Assert
  Assert.AreEqual(4, 2 + 2);
end;

initialization
  TDUnitX.RegisterTestFixture(TSampleTests);

end.
```

**`.dproj` — differences to the console template:** `MainSource` and names end in `.Tests`, plus in the `Base`
settings group:

```xml
<DCC_UnitSearchPath>..\src;..\libs\DUnitX\Source;$(DCC_UnitSearchPath)</DCC_UnitSearchPath>
```

---

## DLL library

```pascal
library {{PROJECT_NAME}};

{$R *.res}

uses
  System.SysUtils,
  System.Classes;

function AddNumbers(AFirst, ASecond: Integer): Integer; stdcall;
begin
  Result := AFirst + ASecond;
end;

exports
  AddNumbers;

begin
end.
```

**`.dproj` — differences to the console template:** `AppType` `Library`, `{{EXT}}` `dll`, `DLL` `True` in the
VersionInfo block, no `DCC_ConsoleTarget`. The IDE also writes `<GenDll>true</GenDll>` into the `Base` settings
group.

---

## Project group (`<Project>.groupproj`, repository root)

IDE format; one `Target` triple per project is what the IDE writes, the `Build` target alone is enough for the
command line. For a source-only library leave out the `src\…` project: its `Projects` entry, its three targets and
its names in the `CallTarget` lists. Target names are the sanitized project names. More on the rules:
[`dproj-ide-format.md`](dproj-ide-format.md).

```xml
<Project xmlns="http://schemas.microsoft.com/developer/msbuild/2003">
    <PropertyGroup>
        <ProjectGuid>{{GUID}}</ProjectGuid>
    </PropertyGroup>
    <ItemGroup>
        <Projects Include="src\{{PROJECT_NAME}}.dproj">
            <Dependencies/>
        </Projects>
        <Projects Include="tests\{{PROJECT_NAME}}.Tests.dproj">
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
    <Target Name="{{SANITIZED_NAME}}">
        <MSBuild Projects="src\{{PROJECT_NAME}}.dproj"/>
    </Target>
    <Target Name="{{SANITIZED_NAME}}:Clean">
        <MSBuild Projects="src\{{PROJECT_NAME}}.dproj" Targets="Clean"/>
    </Target>
    <Target Name="{{SANITIZED_NAME}}:Make">
        <MSBuild Projects="src\{{PROJECT_NAME}}.dproj" Targets="Make"/>
    </Target>
    <Target Name="{{SANITIZED_NAME}}_Tests">
        <MSBuild Projects="tests\{{PROJECT_NAME}}.Tests.dproj"/>
    </Target>
    <Target Name="{{SANITIZED_NAME}}_Tests:Clean">
        <MSBuild Projects="tests\{{PROJECT_NAME}}.Tests.dproj" Targets="Clean"/>
    </Target>
    <Target Name="{{SANITIZED_NAME}}_Tests:Make">
        <MSBuild Projects="tests\{{PROJECT_NAME}}.Tests.dproj" Targets="Make"/>
    </Target>
    <Target Name="Build">
        <CallTarget Targets="{{SANITIZED_NAME}};{{SANITIZED_NAME}}_Tests"/>
    </Target>
    <Target Name="Clean">
        <CallTarget Targets="{{SANITIZED_NAME}}:Clean;{{SANITIZED_NAME}}_Tests:Clean"/>
    </Target>
    <Target Name="Make">
        <CallTarget Targets="{{SANITIZED_NAME}}:Make;{{SANITIZED_NAME}}_Tests:Make"/>
    </Target>
    <Import Project="$(BDS)\Bin\CodeGear.Group.Targets" Condition="Exists('$(BDS)\Bin\CodeGear.Group.Targets')"/>
</Project>
```
