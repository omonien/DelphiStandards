/// <summary>
/// DpiProbe.Code
/// Forms without a DFM, created in the three ways a code-built form can come to life.
/// </summary>
///
/// <remarks>
/// TFormKind.New: CreateNew and nothing else. TFormKind.ScaledNew: CreateScaledNew, rows are added to the
/// already scaled form. TFormKind.NewThenScale: CreateNew, everything at design-time (96 PPI) values, one
/// ScaleForCurrentDPI call at the end. ARowsInCtor = False leaves the rows to the caller (after Show).
/// </remarks>
///
/// <copyright>
/// Copyright © 2026 Olaf Monien
/// Licensed under MIT
/// </copyright>

unit DpiProbe.Code;

interface

uses
  System.SysUtils,
  System.Classes,
  Vcl.Graphics,
  Vcl.Controls,
  Vcl.Forms,
  DpiProbe.Base;

type
{$SCOPEDENUMS ON}
  TFormKind = (New, ScaledNew, NewThenScale);
{$SCOPEDENUMS OFF}

  TFormCode = class(TProbeFormBase)
  public
    constructor CreateProbe(AKind: TFormKind; ARowsInCtor: Boolean);
  end;

implementation

constructor TFormCode.CreateProbe(AKind: TFormKind; ARowsInCtor: Boolean);
begin
  if AKind = TFormKind.ScaledNew then
    inherited CreateScaledNew(nil)
  else
    inherited CreateNew(nil);
  Position := poDesigned;
  Left := 0;
  Top := 0;
  Color := clWhite;
  Font.Name := 'Segoe UI';
  Font.Height := -12;
  ClientWidth := 640;
  ClientHeight := 16 + 4 * 88;
  SetExtra('ctor.scaleValue100', ScaleValue(100));
  SetExtra('ctor.currentPPI', CurrentPPI);
  SetExtra('ctor.pixelsPerInch', PixelsPerInch);
  if ARowsInCtor then
    BuildRows(0);
  if AKind = TFormKind.NewThenScale then
  begin
    ScaleForCurrentDPI;
    // ScaleForCurrentDPI scales the controls and fonts of a CreateNew form but not its client size
    ClientWidth := ScaleValue(640);
    ClientHeight := ScaleValue(16 + 4 * 88);
  end;
end;

end.
