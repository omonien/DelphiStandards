/// <summary>
/// FmxProbe.Kit
/// Shared probe logic: builds the probe content in code, adds the image probes, dumps and captures a form.
/// </summary>
///
/// <remarks>
/// The same visual content exists twice: hand-written in FmxProbe.Designed.fmx and built here in
/// BuildContent. Every coordinate is in DIP (device independent pixels, 1/96 inch).
/// </remarks>
///
/// <copyright>
/// Copyright © 2026 Olaf Monien
/// Licensed under MIT
/// </copyright>

unit FmxProbe.Kit;

interface

uses
  System.Classes,
  System.Types,
  FMX.Types,
  FMX.Graphics,
  FMX.Forms;

type
  /// <summary>Collects paint-time facts (canvas scale and class) through an OnPaint hook.</summary>
  TProbeKit = class(TComponent)
  private
    FCanvasScale: Single;
    FCanvasClass: string;
    procedure PaintSpy(ASender: TObject; ACanvas: TCanvas; const ARect: TRectF);
  public
    /// <summary>Hooks the paint spy into the control named RectBg of AForm.</summary>
    procedure Attach(AForm: TCommonCustomForm);
    /// <summary>Builds the probe content (identical to FmxProbe.Designed.fmx) on a CreateNew form.</summary>
    procedure BuildContent(AForm: TForm);
    /// <summary>Adds TImage/TGlyph probes (bitmaps are created in code for both forms).</summary>
    procedure AddImages(AForm: TForm);
    /// <summary>JSON dump of scale facts and control geometry.</summary>
    function DumpJson(AForm: TForm; const ATag: string): string;
    /// <summary>Saves the window client area (PrintWindow, physical pixels) as BMP and an offscreen MakeScreenshot as PNG.</summary>
    procedure Capture(AForm: TForm; const ABaseFileName: string);
    /// <summary>Sends a synthetic WM_DPICHANGED (the "moved to another monitor" path).</summary>
    procedure SimulateDpiChange(AForm: TForm; ANewDpi: Integer);
  end;

implementation

uses
  Winapi.Windows,
  Winapi.Messages,
  System.SysUtils,
  System.UITypes,
  System.JSON,
  System.Rtti,
  FMX.Platform,
  FMX.Platform.Win,
  FMX.Controls,
  FMX.Objects,
  FMX.Layouts,
  FMX.StdCtrls,
  FMX.ImgList,
  FMX.MultiResBitmap;

function PrintWindow(AWnd: HWND; ADC: HDC; AFlags: UINT): BOOL; stdcall; external user32;
function ProbeGetDpiForWindow(AWnd: HWND): UINT; stdcall; external user32 name 'GetDpiForWindow' delayed;
function ProbeGetWindowDpiAwarenessContext(AWnd: HWND): NativeInt; stdcall;
  external user32 name 'GetWindowDpiAwarenessContext' delayed;
function ProbeGetAwarenessFromDpiAwarenessContext(AContext: NativeInt): Integer; stdcall;
  external user32 name 'GetAwarenessFromDpiAwarenessContext' delayed;

{ TProbeKit }

procedure TProbeKit.PaintSpy(ASender: TObject; ACanvas: TCanvas; const ARect: TRectF);
begin
  FCanvasScale := ACanvas.Scale;
  FCanvasClass := ACanvas.ClassName;
end;

procedure TProbeKit.Attach(AForm: TCommonCustomForm);
var
  LBg: TComponent;
begin
  LBg := AForm.FindComponent('RectBg');
  if LBg is TRectangle then
    TRectangle(LBg).OnPaint := PaintSpy;
end;

procedure TProbeKit.BuildContent(AForm: TForm);

  function Rect(AParent: TFmxObject; const AName: string; AX, AY, AW, AH: Single): TRectangle;
  begin
    Result := TRectangle.Create(AForm);
    Result.Name := AName;
    Result.Parent := AParent;
    Result.Position.Point := TPointF.Create(AX, AY);
    Result.Size.Size := TSizeF.Create(AW, AH);
    Result.Fill.Kind := TBrushKind.None;
  end;

  function Line(AParent: TFmxObject; const AName: string; AX, AY: Single): TLine;
  begin
    Result := TLine.Create(AForm);
    Result.Name := AName;
    Result.Parent := AParent;
    Result.LineType := TLineType.Top;
    Result.Position.Point := TPointF.Create(AX, AY);
    Result.Size.Size := TSizeF.Create(100, 1);
  end;

  function Lbl(AParent: TFmxObject; const AName, AText: string; AX, AY: Single; AOwnSize: Boolean;
    ASize: Single): TLabel;
  begin
    Result := TLabel.Create(AForm);
    Result.Name := AName;
    Result.Parent := AParent;
    Result.Position.Point := TPointF.Create(AX, AY);
    Result.Size.Size := TSizeF.Create(380, 30);
    if AOwnSize then
      Result.StyledSettings := [TStyledSetting.Family, TStyledSetting.Style, TStyledSetting.FontColor];
    Result.TextSettings.Font.Size := ASize;
    Result.Text := AText;
  end;

var
  LRoot: TLayout;
  LCols: TLayout;
  LBg, LRect: TRectangle;
  LLabel: TLabel;
  LText: TText;
  i: Integer;
begin
  AForm.Caption := 'FmxCode';
  AForm.ClientWidth := 400;
  AForm.ClientHeight := 300;
  LRoot := TLayout.Create(AForm);
  LRoot.Name := 'LayoutRoot';
  LRoot.Parent := AForm;
  LRoot.Align := TAlignLayout.Client;
  LBg := TRectangle.Create(AForm);
  LBg.Name := 'RectBg';
  LBg.Parent := LRoot;
  LBg.Align := TAlignLayout.Client;
  LBg.Fill.Color := TAlphaColors.White;
  LBg.Stroke.Kind := TBrushKind.None;

  Rect(LRoot, 'RectInt', 10, 10, 40, 20);
  Rect(LRoot, 'RectHalf', 60.5, 10.5, 40, 20);
  LRect := Rect(LRoot, 'RectRadius', 110, 10, 40, 20);
  LRect.XRadius := 4;
  LRect.YRadius := 4;
  LRect := Rect(LRoot, 'RectFillInt', 160, 10, 40, 20);
  LRect.Fill.Kind := TBrushKind.Solid;
  LRect.Fill.Color := TAlphaColors.Black;
  LRect.Stroke.Kind := TBrushKind.None;
  LRect := Rect(LRoot, 'RectFillFrac', 210.25, 10.25, 40.5, 20.5);
  LRect.Fill.Kind := TBrushKind.Solid;
  LRect.Fill.Color := TAlphaColors.Black;
  LRect.Stroke.Kind := TBrushKind.None;
  Rect(LRoot, 'RectNoPD', 260, 10, 40, 20);
  Line(LRoot, 'LineInt', 10, 40);
  Line(LRoot, 'LineHalf', 10, 45.5);

  LCols := TLayout.Create(AForm);
  LCols.Name := 'LayoutCols';
  LCols.Parent := LRoot;
  LCols.Position.Point := TPointF.Create(10, 60);
  LCols.Size.Size := TSizeF.Create(100, 20);
  for i := 1 to 3 do
  begin
    LRect := TRectangle.Create(AForm);
    LRect.Name := 'RectCol' + i.ToString;
    LRect.Parent := LCols;
    LRect.Position.X := i * 40;
    LRect.Align := TAlignLayout.Left;
    LRect.Width := 100 / 3;
    LRect.Stroke.Kind := TBrushKind.None;
    if Odd(i) then
      LRect.Fill.Color := TAlphaColors.Red
    else
      LRect.Fill.Color := TAlphaColors.Blue;
  end;

  Lbl(LRoot, 'LabelStyledSize', 'HHHH Size24 default StyledSettings', 10, 90, False, 24);
  Lbl(LRoot, 'LabelOwnSize', 'HHHH Size24 StyledSettings-Size', 10, 125, True, 24);
  LLabel := Lbl(LRoot, 'LabelAuto', 'HHHH auto 12', 10, 160, True, 12);
  LLabel.AutoSize := True;

  LText := TText.Create(AForm);
  LText.Name := 'TextPlain';
  LText.Parent := LRoot;
  LText.Position.Point := TPointF.Create(10, 185);
  LText.Size.Size := TSizeF.Create(380, 20);
  LText.TextSettings.Font.Size := 12;
  LText.TextSettings.HorzAlign := TTextAlign.Leading;
  LText.Text := 'HHHH TText 12';
end;

/// <summary>Checkerboard with 1-px cells in the given color and white.</summary>
procedure FillChecker(ABitmap: FMX.Graphics.TBitmap; ASize: Integer; AColor: TAlphaColor);
var
  LData: TBitmapData;
  x, y: Integer;
begin
  ABitmap.SetSize(ASize, ASize);
  if ABitmap.Map(TMapAccess.Write, LData) then
  try
    for y := 0 to ASize - 1 do
      for x := 0 to ASize - 1 do
        if Odd(x + y) then
          LData.SetPixel(x, y, AColor)
        else
          LData.SetPixel(x, y, TAlphaColors.White);
  finally
    ABitmap.Unmap(LData);
  end;
end;

/// <summary>Returns the item of AMulti with exactly AScale, creating it when missing.</summary>
function ScaleItem(AMulti: TCustomMultiResBitmap; AScale: Single): TCustomBitmapItem;
begin
  Result := AMulti.ItemByScale(AScale, True, True);
  if Result = nil then
  begin
    Result := AMulti.Add;
    Result.Scale := AScale;
  end;
end;

procedure TProbeKit.AddImages(AForm: TForm);
var
  LRoot: TFmxObject;

  function Img(const AName: string; AX: Single): TImage;
  begin
    Result := TImage.Create(AForm);
    Result.Name := AName;
    Result.Parent := LRoot;
    Result.Position.Point := TPointF.Create(AX, 215);
    Result.Size.Size := TSizeF.Create(32, 32);
    Result.WrapMode := TImageWrapMode.Stretch;
  end;

  procedure AddItem(AImage: TImage; AScale: Single; ASize: Integer; AColor: TAlphaColor);
  var
    LItem: TCustomBitmapItem;
  begin
    LItem := ScaleItem(AImage.MultiResBitmap, AScale);
    FillChecker(LItem.Bitmap, ASize, AColor);
  end;

var
  LImage: TImage;
  LList: TImageList;
  LSource: TCustomSourceItem;
  LSourceItem: TCustomBitmapItem;
  LDest: TCustomDestinationItem;
  LLayer: TLayer;
  LGlyph: TGlyph;
begin
  LRoot := AForm.FindComponent('LayoutRoot') as TFmxObject;
  LImage := Img('ImageSingle', 10);
  AddItem(LImage, 1, 32, TAlphaColors.Black);
  LImage := Img('ImageSingleNoInterp', 50);
  LImage.DisableInterpolation := True;
  AddItem(LImage, 1, 32, TAlphaColors.Black);
  LImage := Img('ImageMulti', 90);
  AddItem(LImage, 1, 32, TAlphaColors.Red);
  AddItem(LImage, 2, 64, TAlphaColors.Blue);

  LList := TImageList.Create(AForm);
  LList.Name := 'ImageListIcons';
  LSource := LList.Source.Add;
  LSource.Name := 'Square';
  LSourceItem := ScaleItem(LSource.MultiResBitmap, 1);
  FillChecker(LSourceItem.Bitmap, 16, TAlphaColors.Red);
  LSourceItem := ScaleItem(LSource.MultiResBitmap, 2);
  FillChecker(LSourceItem.Bitmap, 32, TAlphaColors.Blue);
  LDest := LList.Destination.Add;
  LLayer := LDest.Layers.Add;
  LLayer.Name := 'Square';
  LLayer.SourceRect.Rect := TRectF.Create(0, 0, 16, 16);

  LGlyph := TGlyph.Create(AForm);
  LGlyph.Name := 'GlyphIcon';
  LGlyph.Parent := LRoot;
  LGlyph.Position.Point := TPointF.Create(130, 215);
  LGlyph.Size.Size := TSizeF.Create(16, 16);
  LGlyph.Images := LList;
  LGlyph.ImageIndex := 0;
end;

function TProbeKit.DumpJson(AForm: TForm; const ATag: string): string;

  function Num(AValue: Single): TJSONNumber;
  begin
    Result := TJSONNumber.Create(Round(AValue * 10000) / 10000);
  end;

  function RectJson(const ARect: TRectF): TJSONArray;
  begin
    Result := TJSONArray.Create;
    Result.AddElement(Num(ARect.Left));
    Result.AddElement(Num(ARect.Top));
    Result.AddElement(Num(ARect.Right));
    Result.AddElement(Num(ARect.Bottom));
  end;

var
  LRoot, LCtl: TJSONObject;
  LControls, LDisplays: TJSONArray;
  LHandle: TWinWindowHandle;
  LClient: TRect;
  LScreenService: IFMXScreenService;
  i: Integer;
  LControl: TControl;
  LLabel: TLabel;
begin
  LRoot := TJSONObject.Create;
  try
    LRoot.AddPair('tag', ATag);
    LHandle := WindowHandleToPlatform(AForm.Handle);
    LRoot.AddPair('handleScale', Num(AForm.Handle.Scale));
    LRoot.AddPair('nearestIntegerMultiple', TJSONNumber.Create(LHandle.NearestIntegerMultiple));
    LRoot.AddPair('canvasScale', Num(FCanvasScale));
    LRoot.AddPair('canvasClass', FCanvasClass);
    LRoot.AddPair('defaultCanvasClass', TCanvasManager.DefaultCanvas.ClassName);
    LRoot.AddPair('formQuality', TRttiEnumerationType.GetName<TCanvasQuality>(AForm.Quality));
    LRoot.AddPair('clientWidth', TJSONNumber.Create(AForm.ClientWidth));
    LRoot.AddPair('clientHeight', TJSONNumber.Create(AForm.ClientHeight));
    LRoot.AddPair('width', TJSONNumber.Create(AForm.Width));
    LRoot.AddPair('height', TJSONNumber.Create(AForm.Height));
    Winapi.Windows.GetClientRect(LHandle.Wnd, LClient);
    LRoot.AddPair('physClientWidth', TJSONNumber.Create(LClient.Width));
    LRoot.AddPair('physClientHeight', TJSONNumber.Create(LClient.Height));
    LRoot.AddPair('wndClientSize', TJSONNumber.Create(LHandle.WndClientSize.Width));
    LRoot.AddPair('getDpiForWindow', TJSONNumber.Create(ProbeGetDpiForWindow(LHandle.Wnd)));
    LRoot.AddPair('windowAwareness', TJSONNumber.Create(
      ProbeGetAwarenessFromDpiAwarenessContext(ProbeGetWindowDpiAwarenessContext(LHandle.Wnd))));
    LRoot.AddPair('systemDpi', TJSONNumber.Create(GetDeviceCaps(GetDC(0), LOGPIXELSX)));
    if TPlatformServices.Current.SupportsPlatformService(IFMXScreenService, LScreenService) then
      LRoot.AddPair('screenServiceScale', Num(LScreenService.GetScreenScale));
    LDisplays := TJSONArray.Create;
    for i := 0 to Screen.DisplayCount - 1 do
    begin
      LCtl := TJSONObject.Create;
      LCtl.AddPair('scale', Num(Screen.Displays[i].Scale));
      LCtl.AddPair('bounds', RectJson(Screen.Displays[i].Bounds));
      LCtl.AddPair('physicalBounds', RectJson(TRectF.Create(Screen.Displays[i].PhysicalBounds)));
      LDisplays.AddElement(LCtl);
    end;
    LRoot.AddPair('displays', LDisplays);

    LControls := TJSONArray.Create;
    for i := 0 to AForm.ComponentCount - 1 do
      if AForm.Components[i] is TControl then
      begin
        LControl := TControl(AForm.Components[i]);
        LCtl := TJSONObject.Create;
        LCtl.AddPair('name', LControl.Name);
        LCtl.AddPair('class', LControl.ClassName);
        LCtl.AddPair('pos', RectJson(TRectF.Create(LControl.Position.Point, LControl.Width, LControl.Height)));
        LCtl.AddPair('absoluteRect', RectJson(LControl.AbsoluteRect));
        LCtl.AddPair('sizePlatformDefault', TJSONBool.Create(LControl.Size.PlatformDefault));
        if LControl is TLabel then
        begin
          LLabel := TLabel(LControl);
          LCtl.AddPair('fontSize', Num(LLabel.TextSettings.Font.Size));
          LCtl.AddPair('fontFamily', LLabel.TextSettings.Font.Family);
          LCtl.AddPair('resultingFontSize', Num(LLabel.ResultingTextSettings.Font.Size));
          LCtl.AddPair('resultingFontFamily', LLabel.ResultingTextSettings.Font.Family);
          LCtl.AddPair('styledSettingsHasSize', TJSONBool.Create(TStyledSetting.Size in LLabel.StyledSettings));
          LCtl.AddPair('autoSize', TJSONBool.Create(LLabel.AutoSize));
        end;
        if LControl is TText then
          LCtl.AddPair('fontSize', Num(TText(LControl).TextSettings.Font.Size));
        LControls.AddElement(LCtl);
      end;
    LRoot.AddPair('controls', LControls);
    Result := LRoot.Format(2);
  finally
    LRoot.Free;
  end;
end;

procedure SaveBmp32(const AFileName: string; ABits: Pointer; AWidth, AHeight: Integer);
var
  LFile: TFileStream;
  LFileHeader: TBitmapFileHeader;
  LInfo: TBitmapInfoHeader;
  LSize: Integer;
begin
  LSize := AWidth * AHeight * 4;
  FillChar(LFileHeader, SizeOf(LFileHeader), 0);
  LFileHeader.bfType := $4D42;
  LFileHeader.bfOffBits := SizeOf(LFileHeader) + SizeOf(LInfo);
  LFileHeader.bfSize := LFileHeader.bfOffBits + Cardinal(LSize);
  FillChar(LInfo, SizeOf(LInfo), 0);
  LInfo.biSize := SizeOf(LInfo);
  LInfo.biWidth := AWidth;
  LInfo.biHeight := -AHeight;
  LInfo.biPlanes := 1;
  LInfo.biBitCount := 32;
  LInfo.biCompression := BI_RGB;
  LFile := TFileStream.Create(AFileName, fmCreate);
  try
    LFile.WriteBuffer(LFileHeader, SizeOf(LFileHeader));
    LFile.WriteBuffer(LInfo, SizeOf(LInfo));
    LFile.WriteBuffer(ABits^, LSize);
  finally
    LFile.Free;
  end;
end;

procedure TProbeKit.Capture(AForm: TForm; const ABaseFileName: string);
const
  cPwClientOnly = 1;
  cPwRenderFullContent = 2;
var
  LWnd: HWND;
  LClient: TRect;
  LInfo: TBitmapInfo;
  LBits: Pointer;
  LDib: HBITMAP;
  LDC, LWndDC: HDC;
  LOld: HGDIOBJ;
  LShot: FMX.Graphics.TBitmap;
  LRoot: TControl;
begin
  LWnd := WindowHandleToPlatform(AForm.Handle).Wnd;
  Winapi.Windows.GetClientRect(LWnd, LClient);
  FillChar(LInfo, SizeOf(LInfo), 0);
  LInfo.bmiHeader.biSize := SizeOf(TBitmapInfoHeader);
  LInfo.bmiHeader.biWidth := LClient.Width;
  LInfo.bmiHeader.biHeight := -LClient.Height;
  LInfo.bmiHeader.biPlanes := 1;
  LInfo.bmiHeader.biBitCount := 32;
  LInfo.bmiHeader.biCompression := BI_RGB;
  LDC := CreateCompatibleDC(0);
  LDib := CreateDIBSection(LDC, LInfo, DIB_RGB_COLORS, LBits, 0, 0);
  try
    LOld := SelectObject(LDC, LDib);
    if not PrintWindow(LWnd, LDC, cPwClientOnly or cPwRenderFullContent) then
      PrintWindow(LWnd, LDC, cPwClientOnly);
    GdiFlush;
    SaveBmp32(ABaseFileName + '.window.bmp', LBits, LClient.Width, LClient.Height);
    // Second capture: what the window DC shows (on an interactive desktop this is the composed window content).
    LWndDC := GetDC(LWnd);
    try
      BitBlt(LDC, 0, 0, LClient.Width, LClient.Height, LWndDC, 0, 0, SRCCOPY);
    finally
      ReleaseDC(LWnd, LWndDC);
    end;
    GdiFlush;
    SaveBmp32(ABaseFileName + '.blt.bmp', LBits, LClient.Width, LClient.Height);
    SelectObject(LDC, LOld);
  finally
    DeleteObject(LDib);
    DeleteDC(LDC);
  end;

  LRoot := AForm.FindComponent('LayoutRoot') as TControl;
  LShot := LRoot.MakeScreenshot;
  try
    LShot.SaveToFile(ABaseFileName + '.shot.png');
  finally
    LShot.Free;
  end;
end;

procedure TProbeKit.SimulateDpiChange(AForm: TForm; ANewDpi: Integer);
var
  LWnd: HWND;
  LRect: TRect;
  LOldDpi: Integer;
begin
  LWnd := WindowHandleToPlatform(AForm.Handle).Wnd;
  GetWindowRect(LWnd, LRect);
  LOldDpi := Round(AForm.Handle.Scale * 96);
  LRect.Right := LRect.Left + MulDiv(LRect.Width, ANewDpi, LOldDpi);
  LRect.Bottom := LRect.Top + MulDiv(LRect.Height, ANewDpi, LOldDpi);
  SendMessage(LWnd, WM_DPICHANGED, MakeWParam(ANewDpi, ANewDpi), LPARAM(@LRect));
end;

end.
