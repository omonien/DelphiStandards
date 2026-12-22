/// <summary>
/// FmxProbe
/// Measures how FMX forms scale on Windows: dumps scale facts as JSON and captures each form in physical pixels.
/// </summary>
///
/// <remarks>
/// Usage: FmxProbe.exe [--out=dir] [--tag=prefix] [--awareness=pmv2|pm|system|unaware|none]
///                     [--canvas=d2d|gdip|skia] [--quality=sys|perf|high] [--forcescale=n.nn]
///                     [--simulate-dpi=n] [--hold=ms]
/// --forcescale calls TWinWindowHandle.SetForcedScale (renders fractional scales on a 96-DPI machine).
/// --simulate-dpi sends WM_DPICHANGED after the first dump and dumps again.
/// </remarks>
///
/// <copyright>
/// Copyright © 2026 Olaf Monien
/// Licensed under MIT
/// </copyright>

program FmxProbe;

{$APPTYPE CONSOLE}

{$R 'FmxProbe.Manifest.res'}

uses
  FmxProbe.Awareness in 'FmxProbe.Awareness.pas',
  System.SysUtils,
  System.StrUtils,
  System.Classes,
  System.IOUtils,
  System.UITypes,
  FMX.Types,
  FMX.Graphics,
  FMX.Forms,
  FMX.Platform.Win,
  FMX.Skia,
  FMX.Skia.Canvas,
  FmxProbe.Kit in 'FmxProbe.Kit.pas',
  FmxProbe.Designed in 'FmxProbe.Designed.pas';

var
  GOutDir: string;
  GTag: string;
  GSimulateDpi: Integer;
  GHoldMs: Integer;
  GQuality: TCanvasQuality;
  GKit: TProbeKit;

procedure Pump;
var
  i: Integer;
begin
  for i := 1 to 10 do
  begin
    Application.ProcessMessages;
    Sleep(40);
  end;
end;

procedure Emit(AForm: TForm; const AName: string);
var
  LBase: string;
begin
  AForm.Invalidate;
  Pump;
  LBase := TPath.Combine(GOutDir, GTag + AName);
  GKit.Capture(AForm, LBase);
  TFile.WriteAllText(LBase + '.json', GKit.DumpJson(AForm, GTag + AName), TEncoding.UTF8);
end;

procedure Run(AForm: TForm; const AName: string);
begin
  try
    AForm.Quality := GQuality;
    AForm.Left := 20;
    AForm.Top := 20;
    GKit.Attach(AForm);
    GKit.AddImages(AForm);
    AForm.Show;
    Pump;
    Emit(AForm, AName);
    while GHoldMs > 0 do
    begin
      Pump;
      Dec(GHoldMs, 400);
    end;
    if GSimulateDpi > 0 then
    begin
      GKit.SimulateDpiChange(AForm, GSimulateDpi);
      Pump;
      Emit(AForm, AName + '@sim' + GSimulateDpi.ToString);
    end;
  finally
    AForm.Free;
  end;
end;

var
  LCanvas, LQuality: string;
  LCodeForm: TForm;
  LForce: Single;
begin
  try
    GOutDir := ArgValue('out', TPath.Combine(ExtractFilePath(ParamStr(0)), 'out'));
    GSimulateDpi := StrToIntDef(ArgValue('simulate-dpi', '0'), 0);
    GHoldMs := StrToIntDef(ArgValue('hold', '0'), 0);
    LCanvas := ArgValue('canvas', 'd2d').ToLower;
    LQuality := ArgValue('quality', 'sys').ToLower;
    LForce := StrToFloatDef(ArgValue('forcescale', '0'), 0, TFormatSettings.Invariant);
    GTag := ArgValue('tag', ArgValue('awareness', 'pmv2') + '-' + LCanvas + '-' + LQuality +
      IfThen(LForce > 0, '-f' + ArgValue('forcescale', ''), '') + '-');
    if LQuality = 'perf' then
      GQuality := TCanvasQuality.HighPerformance
    else if LQuality = 'high' then
      GQuality := TCanvasQuality.HighQuality
    else
      GQuality := TCanvasQuality.SystemDefault;
    GlobalUseDirect2D := LCanvas <> 'gdip';
    GlobalUseSkia := LCanvas = 'skia';
    if LForce > 0 then
      TWinWindowHandle.SetForcedScale(LForce);
    ForceDirectories(GOutDir);
    Application.Initialize;
    GKit := TProbeKit.Create(nil);
    try
      Run(TFormDesigned.Create(nil), 'Designed');
      LCodeForm := TForm.CreateNew(nil);
      GKit.BuildContent(LCodeForm);
      Run(LCodeForm, 'Code');
    finally
      GKit.Free;
    end;
    Writeln('FmxProbe done: ', GOutDir, ' tag=', GTag);
  except
    on E: Exception do
    begin
      Writeln('FmxProbe FAILED: ', E.ClassName, ': ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
