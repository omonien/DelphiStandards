/// <summary>
/// DpiProbe
/// Measures how VCL forms scale: runs every probe form, writes a JSON dump and a PNG per form.
/// </summary>
///
/// <remarks>
/// Usage: DpiProbe.exe [--out=dir] [--awareness=pmv2|pm|system|unaware|gdiscaled|none]
///                     [--simulate-dpi=n] [--only=name]
/// --simulate-dpi sends WM_DPICHANGED to each form after the first dump and dumps again
/// (the "window moved to another monitor" path).
/// </remarks>
///
/// <copyright>
/// Copyright © 2026 Olaf Monien
/// Licensed under MIT
/// </copyright>

program DpiProbe;

{$APPTYPE CONSOLE}

{$R 'DpiProbe.Manifest.res'}

uses
  DpiProbe.Awareness in 'DpiProbe.Awareness.pas',
  Winapi.Windows,
  System.SysUtils,
  System.Classes,
  System.IOUtils,
  Vcl.Forms,
  DpiProbe.Base in 'DpiProbe.Base.pas',
  DpiProbe.Code in 'DpiProbe.Code.pas',
  DpiProbe.Dfm96 in 'DpiProbe.Dfm96.pas',
  DpiProbe.Dfm192 in 'DpiProbe.Dfm192.pas',
  DpiProbe.Dfm144 in 'DpiProbe.Dfm144.pas',
  DpiProbe.DfmBadTextHeight in 'DpiProbe.DfmBadTextHeight.pas',
  DpiProbe.DfmNoPPI in 'DpiProbe.DfmNoPPI.pas',
  DpiProbe.DfmFontSize in 'DpiProbe.DfmFontSize.pas',
  DpiProbe.DfmUnscaled in 'DpiProbe.DfmUnscaled.pas';

var
  GOutDir: string;
  GSimulateDpi: Integer;
  GOnly: string;

procedure Pump;
var
  i: Integer;
begin
  for i := 1 to 5 do
  begin
    Application.ProcessMessages;
    Sleep(40);
  end;
end;

procedure Emit(AForm: TProbeFormBase; const ATag: string);
begin
  AForm.Update;
  Pump;
  AForm.Capture(TPath.Combine(GOutDir, ATag + '.png'));
  TFile.WriteAllText(TPath.Combine(GOutDir, ATag + '.json'), AForm.DumpJson(ATag), TEncoding.UTF8);
end;

procedure Run(const ATag: string; AForm: TProbeFormBase; ARowsAfterShow: Integer);
begin
  try
    AForm.Show;
    Pump;
    if ARowsAfterShow >= 0 then
      AForm.BuildRows(ARowsAfterShow);
    Emit(AForm, ATag);
    if GSimulateDpi > 0 then
    begin
      AForm.SimulateDpiChange(GSimulateDpi);
      Emit(AForm, ATag + '@sim' + GSimulateDpi.ToString);
    end;
  finally
    AForm.Free;
  end;
end;

function Wanted(const ATag: string): Boolean;
begin
  Result := (GOnly = '') or SameText(GOnly, ATag);
end;

procedure RunDfm(const ATag: string; AClass: TProbeFormClass);
begin
  if Wanted(ATag) then
    Run(ATag, AClass.Create(nil), -1);
end;

begin
  try
    if ArgValue('late', '0') = '1' then
      ApplyAwareness;
    GOutDir := ArgValue('out', TPath.Combine(ExtractFilePath(ParamStr(0)), 'out'));
    GSimulateDpi := StrToIntDef(ArgValue('simulate-dpi', '0'), 0);
    GOnly := ArgValue('only', '');
    ForceDirectories(GOutDir);
    Application.Initialize;
    RunDfm('Dfm96', TFormDfm96);
    RunDfm('Dfm192', TFormDfm192);
    RunDfm('Dfm144', TFormDfm144);
    RunDfm('DfmBadTextHeight', TFormDfmBadTextHeight);
    RunDfm('DfmNoPPI', TFormDfmNoPPI);
    RunDfm('DfmFontSize', TFormDfmFontSize);
    RunDfm('DfmUnscaled', TFormDfmUnscaled);
    if Wanted('Dfm96Rows') then
      Run('Dfm96Rows', TFormDfm96.Create(nil), 400);
    if Wanted('CodeNew') then
      Run('CodeNew', TFormCode.CreateProbe(TFormKind.New, True), -1);
    if Wanted('CodeScaledNew') then
      Run('CodeScaledNew', TFormCode.CreateProbe(TFormKind.ScaledNew, True), -1);
    if Wanted('CodeNewThenScale') then
      Run('CodeNewThenScale', TFormCode.CreateProbe(TFormKind.NewThenScale, True), -1);
    if Wanted('CodeNewThenScaleRowsLater') then
      Run('CodeNewThenScaleRowsLater', TFormCode.CreateProbe(TFormKind.NewThenScale, False), 0);
    Writeln('DpiProbe done: ', GOutDir);
  except
    on E: Exception do
    begin
      Writeln('DpiProbe FAILED: ', E.ClassName, ': ', E.Message);
      ExitCode := 1;
    end;
  end;
end.
