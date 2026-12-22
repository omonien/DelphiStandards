/// <summary>
/// DpiProbe.Base
/// Base form of the DPI probe: dumps the geometry and fonts of every control and captures the client area.
/// </summary>
///
/// <remarks>
/// All probe forms (DFM variants and the code-built form) derive from TProbeFormBase so that one dump routine
/// measures them all. The published fields exist only so that the DFM reader finds the component classes;
/// forms that are built in code leave them nil.
/// </remarks>
///
/// <copyright>
/// Copyright © 2026 Olaf Monien
/// Licensed under MIT
/// </copyright>

unit DpiProbe.Base;

interface

uses
  Winapi.Windows,
  Winapi.Messages,
  System.SysUtils,
  System.Classes,
  System.Types,
  Vcl.Graphics,
  Vcl.Controls,
  Vcl.Forms,
  Vcl.StdCtrls,
  Vcl.ExtCtrls,
  Vcl.Grids,
  Vcl.ComCtrls,
  Vcl.ImgList,
  Vcl.VirtualImageList;

type
{$SCOPEDENUMS ON}
  /// <summary>Order of parenting and property assignment for one row of code-built controls.</summary>
  TBuildMode = (PropsThenParent, ParentThenRaw, ParentThenScaled, ContainerThenParent);
{$SCOPEDENUMS OFF}

  TProbeFormBase = class(TForm)
    LabelBody: TLabel;
    LabelTitle: TLabel;
    LabelTitleSize: TLabel;
    EditName: TEdit;
    ButtonOk: TButton;
    PanelHairline: TPanel;
    PanelCard: TPanel;
    PanelInner: TPanel;
    GridData: TStringGrid;
    ListBoxItems: TListBox;
    ListViewData: TListView;
    ShapeBox: TShape;
    PaintBoxRaw: TPaintBox;
    PaintBoxScaled: TPaintBox;
    ComboBoxKind: TComboBox;
    CheckBoxOpt: TCheckBox;
    ImageListClassic: TImageList;
    VirtualImageListIcons: TVirtualImageList;
    procedure PaintBoxRawPaint(Sender: TObject);
    procedure PaintBoxScaledPaint(Sender: TObject);
    procedure ListBoxItemsDrawItem(Control: TWinControl; Index: Integer; Rect: TRect; State: TOwnerDrawState);
  private
    FExtras: TStringList;
    function ControlJson(AControl: TControl; const APath: string): string;
    procedure CollectControls(AParent: TWinControl; const APath: string; AList: TStrings);
    procedure BuildRow(AMode: TBuildMode; ATopOffset: Integer);
  protected
    /// <summary>Records a named measurement that is taken while painting (written into the dump).</summary>
    procedure SetExtra(const AName: string; AValue: Integer);
  public
    constructor Create(AOwner: TComponent); override;
    constructor CreateNew(AOwner: TComponent; Dummy: Integer = 0); override;
    destructor Destroy; override;
    /// <summary>
    /// Adds four rows of code-built controls, one per TBuildMode, below ATopOffset (design-time pixels).
    /// Every row uses the same design-time (96 PPI) values; only the order of "assign Parent" and
    /// "assign geometry/font" differs.
    /// </summary>
    procedure BuildRows(ATopOffset: Integer);
    /// <summary>JSON document with the DPI state of the form and one entry per control.</summary>
    function DumpJson(const ATag: string): string;
    /// <summary>Saves the client area as PNG (PaintTo, so it also works without a visible desktop) plus a copy of the screen content.</summary>
    procedure Capture(const AFileName: string);
    /// <summary>Sends WM_DPICHANGED as Windows does when the window moves to a monitor with another DPI.</summary>
    procedure SimulateDpiChange(ANewDpi: Integer);
  end;

  TProbeFormClass = class of TProbeFormBase;

implementation

uses
  Vcl.Imaging.pngimage,
  DpiProbe.Awareness;

const
  cRowHeight = 88;
  cModeNames: array[TBuildMode] of string = ('PTP', 'PRaw', 'PScaled', 'Cont');

type
  TControlAccess = class(TControl);
  TWinControlAccess = class(TWinControl);

function JsonStr(const AValue: string): string;
begin
  Result := '"' + AValue.Replace('\', '\\').Replace('"', '\"') + '"';
end;

function Fmt(const AFormat: string; const AArgs: array of const): string;
begin
  Result := Format(AFormat, AArgs, TFormatSettings.Invariant);
end;

{ TProbeFormBase }

constructor TProbeFormBase.Create(AOwner: TComponent);
begin
  FExtras := TStringList.Create;
  inherited Create(AOwner);
end;

constructor TProbeFormBase.CreateNew(AOwner: TComponent; Dummy: Integer);
begin
  if FExtras = nil then
    FExtras := TStringList.Create;
  inherited CreateNew(AOwner, Dummy);
end;

destructor TProbeFormBase.Destroy;
begin
  inherited;
  FExtras.Free;
end;

procedure TProbeFormBase.SetExtra(const AName: string; AValue: Integer);
begin
  // lazy: CreateScaledNew bypasses both constructors of this class
  if FExtras = nil then
    FExtras := TStringList.Create;
  FExtras.Values[AName] := AValue.ToString;
end;

procedure TProbeFormBase.PaintBoxRawPaint(Sender: TObject);
var
  LCanvas: TCanvas;
begin
  // Deliberately wrong: design-time pixel constants used as device pixels.
  LCanvas := (Sender as TPaintBox).Canvas;
  SetExtra('paintRaw.fontHeightOnEntry', LCanvas.Font.Height);
  SetExtra('paintRaw.fontPPIOnEntry', LCanvas.Font.PixelsPerInch);
  LCanvas.Pen.Color := clRed;
  LCanvas.Pen.Width := 1;
  LCanvas.Brush.Style := bsClear;
  LCanvas.Rectangle(4, 4, 116, 36);
  LCanvas.Font.Height := -12;
  LCanvas.TextOut(10, 12, 'raw 12px');
  LCanvas.Font.Size := 9;
  SetExtra('paintRaw.heightAfterSize9', LCanvas.Font.Height);
end;

procedure TProbeFormBase.PaintBoxScaledPaint(Sender: TObject);
var
  LBox: TPaintBox;
  LCanvas: TCanvas;
begin
  // Correct: every design-time pixel goes through ScaleValue, the font is the control's (already scaled) font.
  LBox := Sender as TPaintBox;
  LCanvas := LBox.Canvas;
  LCanvas.Pen.Color := clGreen;
  LCanvas.Pen.Width := LBox.ScaleValue(1);
  LCanvas.Brush.Style := bsClear;
  LCanvas.Rectangle(LBox.ScaleValue(4), LBox.ScaleValue(4), LBox.ScaleValue(116), LBox.ScaleValue(36));
  LCanvas.Font := LBox.Font;
  LCanvas.TextOut(LBox.ScaleValue(10), LBox.ScaleValue(12), 'scaled 12px');
  SetExtra('paintScaled.fontHeight', LCanvas.Font.Height);
end;

procedure TProbeFormBase.ListBoxItemsDrawItem(Control: TWinControl; Index: Integer; Rect: TRect;
  State: TOwnerDrawState);
var
  LList: TListBox;
begin
  LList := Control as TListBox;
  LList.Canvas.FillRect(Rect);
  LList.Canvas.TextOut(Rect.Left + LList.ScaleValue(8), Rect.Top + LList.ScaleValue(6), LList.Items[Index]);
  SetExtra('listBox.itemRectHeight', Rect.Height);
end;

function TProbeFormBase.ControlJson(AControl: TControl; const APath: string): string;
var
  LFont: TFont;
  LDC: HDC;
  LOld: HGDIOBJ;
  LMetric: TTextMetric;
  LSize: TSize;
  LText: string;
  LSpecific: string;
  i: Integer;
begin
  LFont := TControlAccess(AControl).Font;
  LText := '';
  if (AControl is TLabel) or (AControl is TButton) or (AControl is TCheckBox) then
    LText := TControlAccess(AControl).Text;
  FillChar(LMetric, SizeOf(LMetric), 0);
  LSize := TSize.Create(0, 0);
  LDC := GetDC(0);
  try
    LOld := SelectObject(LDC, LFont.Handle);
    GetTextMetrics(LDC, LMetric);
    if LText <> '' then
      GetTextExtentPoint32(LDC, PChar(LText), Length(LText), LSize);
    SelectObject(LDC, LOld);
  finally
    ReleaseDC(0, LDC);
  end;

  LSpecific := '';
  if AControl is TStringGrid then
    LSpecific := Fmt(',"defaultRowHeight":%d,"defaultColWidth":%d,"colWidth0":%d,"rowHeight0":%d',
      [TStringGrid(AControl).DefaultRowHeight, TStringGrid(AControl).DefaultColWidth,
       TStringGrid(AControl).ColWidths[0], TStringGrid(AControl).RowHeights[0]])
  else if AControl is TListBox then
    LSpecific := Fmt(',"itemHeight":%d', [TListBox(AControl).ItemHeight])
  else if AControl is TComboBox then
    LSpecific := Fmt(',"itemHeight":%d', [TComboBox(AControl).ItemHeight])
  else if AControl is TListView then
  begin
    LSpecific := ',"columnWidths":[';
    for i := 0 to TListView(AControl).Columns.Count - 1 do
    begin
      if i > 0 then
        LSpecific := LSpecific + ',';
      LSpecific := LSpecific + IntToStr(TListView(AControl).Columns[i].Width);
    end;
    LSpecific := LSpecific + ']';
  end;
  if AControl is TWinControl then
    LSpecific := LSpecific + Fmt(',"padding":[%d,%d,%d,%d]',
      [TWinControlAccess(AControl).Padding.Left, TWinControlAccess(AControl).Padding.Top,
       TWinControlAccess(AControl).Padding.Right, TWinControlAccess(AControl).Padding.Bottom]);

  Result := Fmt('{"path":%s,"class":%s,"l":%d,"t":%d,"w":%d,"h":%d,"ppi":%d,"scaleFactor":%.4f,' +
    '"fontHeight":%d,"fontSize":%d,"fontPPI":%d,"parentFont":%s,"tmHeight":%d,"tmAscent":%d,' +
    '"tmInternalLeading":%d,"textW":%d,"textH":%d,"margins":[%d,%d,%d,%d],"constraints":[%d,%d,%d,%d]%s}',
    [JsonStr(APath), JsonStr(AControl.ClassName), AControl.Left, AControl.Top, AControl.Width, AControl.Height,
     AControl.CurrentPPI, AControl.ScaleFactor, LFont.Height, LFont.Size, LFont.PixelsPerInch,
     BoolToStr(TControlAccess(AControl).ParentFont, True).ToLower, LMetric.tmHeight, LMetric.tmAscent,
     LMetric.tmInternalLeading, LSize.cx, LSize.cy, AControl.Margins.Left, AControl.Margins.Top,
     AControl.Margins.Right, AControl.Margins.Bottom, AControl.Constraints.MinWidth,
     AControl.Constraints.MinHeight, AControl.Constraints.MaxWidth, AControl.Constraints.MaxHeight, LSpecific]);
end;

procedure TProbeFormBase.CollectControls(AParent: TWinControl; const APath: string; AList: TStrings);
var
  i: Integer;
  LControl: TControl;
  LPath: string;
begin
  for i := 0 to AParent.ControlCount - 1 do
  begin
    LControl := AParent.Controls[i];
    LPath := APath + LControl.Name;
    AList.Add(ControlJson(LControl, LPath));
    if LControl is TWinControl then
      CollectControls(TWinControl(LControl), LPath + '/', AList);
  end;
end;

function TProbeFormBase.DumpJson(const ATag: string): string;
var
  LControls: TStringList;
  LComponents: string;
  LExtras: string;
  LFree: TFont;
  LFreeHeight, LFreePPI: Integer;
  i: Integer;
begin
  LControls := TStringList.Create;
  try
    CollectControls(Self, '', LControls);
    LComponents := '';
    for i := 0 to ComponentCount - 1 do
      if Components[i] is TCustomImageList then
      begin
        if LComponents <> '' then
          LComponents := LComponents + ',';
        LComponents := LComponents + Fmt('{"name":%s,"class":%s,"w":%d,"h":%d}',
          [JsonStr(Components[i].Name), JsonStr(Components[i].ClassName),
           TCustomImageList(Components[i]).Width, TCustomImageList(Components[i]).Height]);
      end;
    LExtras := '';
    SetExtra('dump.scaleValue100', ScaleValue(100));
    for i := 0 to FExtras.Count - 1 do
    begin
      if i > 0 then
        LExtras := LExtras + ',';
      LExtras := LExtras + JsonStr(FExtras.Names[i]) + ':' + FExtras.ValueFromIndex[i];
    end;
    // A font that belongs to no control: which PPI does Size refer to?
    LFree := TFont.Create;
    try
      LFree.Size := 9;
      LFreeHeight := LFree.Height;
      LFreePPI := LFree.PixelsPerInch;
    finally
      LFree.Free;
    end;
    Result := Fmt('{"tag":%s,"class":%s,"awareness":%s,"systemDpi":%d,"windowDpi":%d,"screenPPI":%d,' +
      '"monitorPPI":%d,"formPixelsPerInch":%d,"currentPPI":%d,"scaleFactor":%.4f,"scaled":%s,' +
      '"client":[%d,%d],"bounds":[%d,%d,%d,%d],"fontHeight":%d,"fontSize":%d,"fontPPI":%d,' +
      '"freeFontSize9Height":%d,"freeFontPPI":%d,"extras":{%s},"components":[%s],"controls":[' + sLineBreak + '%s]}',
      [JsonStr(ATag), JsonStr(ClassName), JsonStr(GAwarenessName), GetDpiForSystem, GetDpiForWindow(Handle),
       Screen.PixelsPerInch, Monitor.PixelsPerInch, PixelsPerInch, CurrentPPI, ScaleFactor,
       BoolToStr(Scaled, True).ToLower, ClientWidth, ClientHeight, Left, Top, Width, Height, Font.Height,
       Font.Size, Font.PixelsPerInch, LFreeHeight, LFreePPI, LExtras, LComponents,
       string.Join(',' + sLineBreak, LControls.ToStringArray)]);
  finally
    LControls.Free;
  end;
end;

procedure TProbeFormBase.Capture(const AFileName: string);

  procedure Save(ABitmap: TBitmap; const AName: string);
  var
    LPng: TPngImage;
  begin
    LPng := TPngImage.Create;
    try
      LPng.Assign(ABitmap);
      LPng.SaveToFile(AName);
    finally
      LPng.Free;
    end;
  end;

var
  LBitmap: TBitmap;
  LDC: HDC;
begin
  LBitmap := TBitmap.Create;
  try
    LBitmap.PixelFormat := pf24bit;
    LBitmap.SetSize(ClientWidth, ClientHeight);
    // WM_PRINT based: deterministic, needs neither a visible desktop nor the compositor
    LBitmap.Canvas.Lock;
    try
      PaintTo(LBitmap.Canvas.Handle, 0, 0);
    finally
      LBitmap.Canvas.Unlock;
    end;
    Save(LBitmap, AFileName);
    // What is really on screen (only meaningful in an interactive session)
    LDC := GetDC(Handle);
    try
      BitBlt(LBitmap.Canvas.Handle, 0, 0, ClientWidth, ClientHeight, LDC, 0, 0, SRCCOPY);
    finally
      ReleaseDC(Handle, LDC);
    end;
    Save(LBitmap, ChangeFileExt(AFileName, '.screen.png'));
  finally
    LBitmap.Free;
  end;
end;

procedure TProbeFormBase.BuildRows(ATopOffset: Integer);
var
  LMode: TBuildMode;
begin
  for LMode := Low(TBuildMode) to High(TBuildMode) do
    BuildRow(LMode, ATopOffset);
end;

procedure TProbeFormBase.BuildRow(AMode: TBuildMode; ATopOffset: Integer);
var
  LHost: TWinControl;
  LSuffix: string;
  LTop: Integer;
  LContainer: TPanel;

  // X/Y/W/H are design-time pixels (96 PPI); AFontPx/AFontPt = 0 keeps the parent font.
  procedure Place(AControl: TControl; const AName: string; AX, AY, AW, AH, AFontPx, AFontPt: Integer);
  var
    LFont: TFont;
  begin
    AControl.Name := AName + '_' + LSuffix;
    LFont := TLabel(AControl).Font; // protected in TControl, published in the classes used here
    case AMode of
      TBuildMode.PropsThenParent, TBuildMode.ContainerThenParent:
        begin
          // design-time values first; the Parent assignment has to scale them
          AControl.SetBounds(AX, AY, AW, AH);
          if AFontPx > 0 then
            LFont.Height := -AFontPx;
          if AFontPt > 0 then
            LFont.Size := AFontPt;
          AControl.Parent := LHost;
        end;
      TBuildMode.ParentThenRaw:
        begin
          AControl.Parent := LHost;
          AControl.SetBounds(AX, AY, AW, AH);
          if AFontPx > 0 then
            LFont.Height := -AFontPx;
          if AFontPt > 0 then
            LFont.Size := AFontPt;
        end;
      TBuildMode.ParentThenScaled:
        begin
          AControl.Parent := LHost;
          AControl.SetBounds(LHost.ScaleValue(AX), LHost.ScaleValue(AY), LHost.ScaleValue(AW),
            LHost.ScaleValue(AH));
          if AFontPx > 0 then
            LFont.Height := -LHost.ScaleValue(AFontPx);
          if AFontPt > 0 then
            LFont.Size := AFontPt;
        end;
    end;
  end;

var
  LLabel: TLabel;
  LEdit: TEdit;
  LButton: TButton;
  LLine: TPanel;
begin
  LSuffix := cModeNames[AMode];
  LTop := ATopOffset + 16 + Ord(AMode) * cRowHeight;
  LContainer := nil;
  if AMode = TBuildMode.ContainerThenParent then
  begin
    // An unparented container that is filled first and parented last (the "frame/view" pattern).
    LContainer := TPanel.Create(Self);
    LContainer.Name := 'Container_' + LSuffix;
    LContainer.Caption := '';
    LContainer.BevelOuter := bvNone;
    LContainer.SetBounds(0, LTop, 640, cRowHeight);
    LHost := LContainer;
    LTop := 0;
  end
  else
    LHost := Self;

  LLabel := TLabel.Create(Self);
  LLabel.Caption := 'Body 12px Hamburgefonstiv ' + LSuffix;
  Place(LLabel, 'LabelBody', 16, LTop, 200, 15, 0, 0);

  LLabel := TLabel.Create(Self);
  LLabel.Caption := 'Title 20px';
  Place(LLabel, 'LabelTitleH', 16, LTop + 20, 120, 28, 20, 0);

  LLabel := TLabel.Create(Self);
  LLabel.Caption := 'Title 15pt';
  Place(LLabel, 'LabelTitleS', 220, LTop + 20, 120, 28, 0, 15);

  LEdit := TEdit.Create(Self);
  Place(LEdit, 'EditName', 16, LTop + 52, 200, 23, 0, 0);
  LEdit.Text := 'Edit';

  LButton := TButton.Create(Self);
  LButton.Caption := 'OK';
  Place(LButton, 'ButtonOk', 232, LTop + 51, 75, 25, 0, 0);

  LLine := TPanel.Create(Self);
  LLine.Caption := '';
  LLine.BevelOuter := bvNone;
  LLine.ParentBackground := False;
  LLine.Color := clBlack;
  Place(LLine, 'PanelHairline', 320, LTop + 60, 300, 1, 0, 0);

  if LContainer <> nil then
    LContainer.Parent := Self;
end;

procedure TProbeFormBase.SimulateDpiChange(ANewDpi: Integer);
var
  LRect: TRect;
  LOld: Integer;
begin
  LOld := CurrentPPI;
  LRect := Rect(Left, Top, Left + MulDiv(Width, ANewDpi, LOld), Top + MulDiv(Height, ANewDpi, LOld));
  SendMessage(Handle, WM_DPICHANGED, MakeWParam(ANewDpi, ANewDpi), LPARAM(@LRect));
end;

end.
