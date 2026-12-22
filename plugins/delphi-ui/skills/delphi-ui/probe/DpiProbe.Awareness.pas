/// <summary>
/// DpiProbe.Awareness
/// Sets the process DPI awareness before any VCL window exists.
/// </summary>
///
/// <remarks>
/// Must be the first unit in the program's uses clause: Vcl.Forms creates the
/// application window and reads Screen.PixelsPerInch in its initialization, and
/// the awareness of a process can only be chosen before its first window.
/// A real application declares the awareness in its manifest instead
/// (project option "DPI awareness"); the probe uses the API so that one
/// executable can be measured in every mode (--awareness=pmv2|pm|system|unaware|gdiscaled|none).
/// </remarks>
///
/// <copyright>
/// Copyright © 2026 Olaf Monien
/// Licensed under MIT
/// </copyright>

unit DpiProbe.Awareness;

interface

/// <summary>Value of the command-line switch --AName=value, or ADefault.</summary>
function ArgValue(const AName, ADefault: string): string;

/// <summary>Applies the awareness chosen on the command line (called late with --late=1).</summary>
procedure ApplyAwareness;

var
  /// <summary>The awareness mode the process runs in (as requested on the command line).</summary>
  GAwarenessName: string;

implementation

uses
  Winapi.Windows,
  System.SysUtils;

function ProbeSetProcessDpiAwarenessContext(AValue: NativeInt): BOOL; stdcall;
  external user32 name 'SetProcessDpiAwarenessContext' delayed;

function ArgValue(const AName, ADefault: string): string;
var
  i: Integer;
  LPrefix: string;
begin
  Result := ADefault;
  LPrefix := '--' + AName + '=';
  for i := 1 to ParamCount do
    if ParamStr(i).StartsWith(LPrefix, True) then
      Exit(ParamStr(i).Substring(LPrefix.Length));
end;

procedure ApplyAwareness;
var
  LContext: NativeInt;
begin
  GAwarenessName := ArgValue('awareness', 'pmv2').ToLower;
  if GAwarenessName = 'pmv2' then
    LContext := -4
  else if GAwarenessName = 'pm' then
    LContext := -3
  else if GAwarenessName = 'system' then
    LContext := -2
  else if GAwarenessName = 'unaware' then
    LContext := -1
  else if GAwarenessName = 'gdiscaled' then
    LContext := -5
  else
    Exit;
  if not ProbeSetProcessDpiAwarenessContext(LContext) then
    GAwarenessName := GAwarenessName + '(failed:' + GetLastError.ToString + ')';
end;

initialization
  // --late=1 reproduces the mistake of setting the awareness in the program block, after Vcl.Forms initialised
  if ArgValue('late', '0') <> '1' then
    ApplyAwareness;

end.
