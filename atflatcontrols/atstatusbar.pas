{
ATStatusBar component for Delphi/Lazarus
Copyright (c) Alexey Torgashin (UVViewSoft)
License: MPL 2.0 or LGPL
}

unit ATStatusBar;

interface

{$ifndef FPC}
{$define windows}
{$endif}

uses
  {$ifdef windows}
  Windows,
  Messages,
  {$endif}
  {$ifdef FPC}
  InterfaceBase,
  LCLIntf,
  LCLType,
  {$endif}
  Classes, Types, Graphics,
  Controls, ExtCtrls,
  ATCanvasPrimitives,
  ATFlatThemes;

type

  { TATStatusData }

  TATStatusData = class(TCollectionItem)
  private
    FWidth: integer;
    FAlign: TAlignment;
    FCaption: TCaption;
    FHint: string;
    FOverlayText: string;
    FImageIndex: integer;
    FAutoSize: boolean;
    FAutoStretch: boolean;
    FColorFont: TColor;
    FColorBack: TColor;
    FColorBackOver: TColor;
    FColorLine: TColor;
    FColorLine2: TColor;
    FFontName: string;
    FFontSize: integer;
    FFontBold: boolean;
    FTag: Int64;
    FHotTrack: boolean;
    FCallback: string;
  public
    constructor Create(ACollection: TCollection); override;
    property Callback: string read FCallback write FCallback;
    property OverlayText: string read FOverlayText write FOverlayText;
  published
    property Width: integer read FWidth write FWidth;
    property Align: TAlignment read FAlign write FAlign default taLeftJustify;
    property Caption: TCaption read FCaption write FCaption;
    property Hint: string read FHint write FHint;
    property ImageIndex: integer read FImageIndex write FImageIndex default -1;
    property AutoSize: boolean read FAutoSize write FAutoSize default false;
    property AutoStretch: boolean read FAutoStretch write FAutoStretch default false;
    property ColorFont: TColor read FColorFont write FColorFont default clNone;
    property ColorBack: TColor read FColorBack write FColorBack default clNone;
    property ColorBackOver: TColor read FColorBackOver write FColorBackOver default clNone;
    property ColorLine: TColor read FColorLine write FColorLine default clNone;
    property ColorLine2: TColor read FColorLine2 write FColorLine2 default clNone;
    property FontName: string read FFontName write FFontName;
    property FontSize: integer read FFontSize write FFontSize default 0;
    property FontBold: boolean read FFontBold write FFontBold default false;
    property Tag: Int64 read FTag write FTag default 0;
    property HotTrack: boolean read FHotTrack write FHotTrack default false;
  end;

type
  TATStatusClickEvent = procedure (Sender: TObject; AIndex: integer) of object;
  TATStatusDrawEvent = procedure (Sender: TObject; AIndex: integer;
    ACanvas: TCanvas; const ARect: TRect; var ACanDraw: boolean) of object;

const
  cDefaultStatusbarPadding = 5;
  cDefaultStatusbarColorBack = clBtnFace;
  cDefaultStatusbarColorBorderTop = clGray;
  cDefaultStatusbarColorBorderR = clGray;
  cDefaultStatusbarColorBorderL = clNone;
  cDefaultStatusbarColorBorderU = clNone;
  cDefaultStatusbarColorBorderD = clNone;

type
  { TATStatus }

  TATStatus = class(TCustomControl)
  private
    FColorBorderTop: TColor;
    FColorBorderBottom: TColor;
    FColorBorderR: TColor;
    FColorBorderL: TColor;
    FColorBorderU: TColor;
    FColorBorderD: TColor;
    FHeightInitial: integer;
    FPadding: integer;
    FClickedIndex: integer;
    FPrevPanelMouseOver: integer;
    FScaleFromFont: boolean;
    FInResize: boolean;
    FLastResizeW: integer; //issue #6730: LCL autosize passes call Resize even without a real size change
    FLastResizeH: integer;

    FItems: TCollection;
    FBitmap: TBitmap;
    FImages: TImageList;
    FTheme: PATFlatTheme;
    FPanelRects: array of TRect;
    FSeparatorString: string;
    FOverflowLeft: boolean;
    FOverflowScrollX: integer;
    FCompositedEnabled: boolean;

    FOnPanelClick: TATStatusClickEvent;
    FOnPanelDrawBefore: TATStatusDrawEvent;
    FOnPanelDrawAfter: TATStatusDrawEvent;

    procedure DoPaintTo(C: TCanvas);
    procedure DoPaintPanelSeparators(C: TCanvas; ARect: TRect);
    procedure DoPaintPanelTo(C: TCanvas; ARect: TRect; AData: TATStatusData; AMouseOver: boolean);
    function DoDrawBefore(AIndex: integer; ACanvas: TCanvas; const ARect: TRect): boolean;
    function DoDrawAfter(AIndex: integer; ACanvas: TCanvas; const ARect: TRect): boolean;
    function GetCaption(AIndex: integer): TCaption;
    function GetHint(AIndex: integer): string;
    function IsHotTrackUsed: boolean;
    procedure SetCaption(AIndex: integer; const AValue: TCaption);
    procedure SetHint(AIndex: integer; const AValue: string); reintroduce;
    procedure UpdateCanvasFont(C: TCanvas; D: TATStatusData);
    procedure UpdatePanelRects;
  public
    constructor Create(AOnwer: TComponent); override;
    destructor Destroy; override;
    function CanFocus: boolean; override;
    function GetPanelAt(X, Y: integer): integer;
    function GetPanelRect(AIndex: integer): TRect;
    function GetPanelData(AIndex: integer): TATStatusData;
    function PanelCount: integer;
    function IsIndexOk(AIndex: integer): boolean;
    procedure AddPanel(
      APanelIndex: integer;
      AWidth: integer;
      AAlign: TAlignment;
      const ACaption: TCaption= '';
      AImageIndex: integer= - 1;
      ATag: IntPtr= 0;
      AAutoSize: boolean= false;
      AAutoStretch: boolean= false;
      AFontColor: TColor=clNone;
      AHotTrack: boolean=false);
    procedure DeletePanel(AIndex: integer);
    procedure DeletePanels;
    property Theme: PATFlatTheme read FTheme write FTheme;
    property Captions[AIndex: integer]: TCaption read GetCaption write SetCaption;
    property Hints[AIndex: integer]: string read GetHint write SetHint;
    procedure DoPanelStretch(AIndex: integer);
    procedure DoPanelAutoWidth(C: TCanvas; AIndex: integer);
    function FindPanel(ATag: IntPtr): integer;
    //issue #6730: invalidate only the rect of one panel - for custom-drawn
    //panels whose state is not stored in Caption (they used to rely on the
    //whole-bar Invalidate of DoStatusbarTextByTag)
    procedure InvalidatePanelByTag(ATag: IntPtr);
    function MovePanel(AFromIndex, AToIndex: integer): boolean;
    property HeightInitial: integer read FHeightInitial write FHeightInitial;
    property SeparatorString: string read FSeparatorString write FSeparatorString;
    property OverflowLeft: boolean read FOverflowLeft write FOverflowLeft;
    property OverflowScrollX: integer read FOverflowScrollX;
    procedure AutoSize;
  protected
    procedure Paint; override;
    procedure Resize; override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: integer); override;
    procedure MouseLeave; {$ifdef fpc}override;{$endif}
    procedure Click; override;
    {$ifdef windows}
    procedure EnableWinStyleComposited;
    procedure WMEraseBkgnd(var Message: TWMEraseBkgnd); message WM_ERASEBKGND;
    {$endif}

  published
    property Align;
    property Anchors;
    {$ifdef FPC}
    property BorderSpacing;
    {$endif}
    property DoubleBuffered;
    property Enabled;
    property Visible;
    property Color default cDefaultStatusbarColorBack;
    property ColorBorderTop: TColor read FColorBorderTop write FColorBorderTop default cDefaultStatusbarColorBorderTop;
    property ColorBorderBottom: TColor read FColorBorderBottom write FColorBorderBottom default clNone;
    property ColorBorderR: TColor read FColorBorderR write FColorBorderR default cDefaultStatusbarColorBorderR;
    property ColorBorderL: TColor read FColorBorderL write FColorBorderL default cDefaultStatusbarColorBorderL;
    property ColorBorderU: TColor read FColorBorderU write FColorBorderU default cDefaultStatusbarColorBorderU;
    property ColorBorderD: TColor read FColorBorderD write FColorBorderD default cDefaultStatusbarColorBorderD;
    property Padding: integer read FPadding write FPadding default cDefaultStatusbarPadding;
    property Panels: TCollection read FItems write FItems;
    property Images: TImageList read FImages write FImages;
    property ScaleFromFont: boolean read FScaleFromFont write FScaleFromFont default false;
    property ShowHint;
    property ParentShowHint;
    property OnClick;
    property OnContextPopup;
    property OnDblClick;
    property OnResize;
    property OnPanelClick: TATStatusClickEvent read FOnPanelClick write FOnPanelClick;
    property OnPanelDrawBefore: TATStatusDrawEvent read FOnPanelDrawBefore write FOnPanelDrawBefore;
    property OnPanelDrawAfter: TATStatusDrawEvent read FOnPanelDrawAfter write FOnPanelDrawAfter;
  end;

implementation

uses
  SysUtils, Forms, Math;

function IsDoubleBufferedNeeded: boolean;
begin
  {$ifdef FPC}
  Result:= WidgetSet.GetLCLCapability(lcCanDrawOutsideOnPaint) = LCL_CAPABILITY_YES;
  {$else}
  Result:= true;
  {$endif}
end;

{ TATStatusData }

constructor TATStatusData.Create(ACollection: TCollection);
begin
  inherited;
  FAlign:= taLeftJustify;
  FImageIndex:= -1;
  FAutoSize:= false;
  FAutoStretch:= false;
  FWidth:= 100;
  FColorFont:= clNone;
  FColorBack:= clNone;
  FColorBackOver:= clNone;
  FColorLine:= clNone;
  FColorLine2:= clNone;
  FFontName:= '';
  FFontSize:= 0;
  FTag:= 0;
  FHotTrack:= false;
end;

{ TATStatus }

function TATStatus.IsIndexOk(AIndex: integer): boolean;
begin
  Result:= (AIndex>=0) and (AIndex<FItems.Count);
end;

function TATStatus.PanelCount: integer;
begin
  Result:= FItems.Count;
end;

constructor TATStatus.Create(AOnwer: TComponent);
begin
  inherited;

  Align:= alBottom;
  Caption:= '';
  {$ifdef FPC}
  BorderStyle:= bsNone;
  {$endif}
  ControlStyle:= ControlStyle+[csOpaque {$ifdef FPC}, csNoFocus{$endif}];
  DoubleBuffered:= IsDoubleBufferedNeeded;

  Width:= 400;
  Height:= 24;

  FTheme:= @ATFlatTheme;
  FHeightInitial:= Height;
  FPadding:= cDefaultStatusbarPadding;

  Color:= cDefaultStatusbarColorBack;
  FColorBorderTop:= cDefaultStatusbarColorBorderTop;
  FColorBorderBottom:= clNone;
  FColorBorderR:= cDefaultStatusbarColorBorderR;
  FColorBorderL:= cDefaultStatusbarColorBorderL;
  FColorBorderU:= cDefaultStatusbarColorBorderU;
  FColorBorderD:= cDefaultStatusbarColorBorderD;

  FBitmap:= TBitmap.Create;
  FBitmap.PixelFormat:= pf24bit;
  BitmapResize(FBitmap, 1600, 50);

  FItems:= TCollection.Create(TATStatusData);
  FPrevPanelMouseOver:= -1;
  FSeparatorString:= '';
end;

destructor TATStatus.Destroy;
begin
  FItems.Clear;
  FreeAndNil(FItems);

  FreeAndNil(FBitmap);
  inherited;
end;

procedure TATStatus.Paint;
begin
  {$ifdef windows}
  EnableWinStyleComposited;
  {$endif}

  if DoubleBuffered then
  begin
    if Assigned(FBitmap) then
    begin
      DoPaintTo(FBitmap.Canvas);
      Canvas.Draw(0, 0, FBitmap);
    end;
  end
  else
    DoPaintTo(Canvas);
end;

procedure TATStatus.UpdateCanvasFont(C: TCanvas; D: TATStatusData);
begin
  if D.FontName<>'' then
    C.Font.Name:= D.FontName
  else
    C.Font.Name:= Theme^.FontName;

  if D.FontSize>0 then
    C.Font.Size:= Theme^.DoScaleFont(D.FontSize)
  else
    C.Font.Size:= Theme^.DoScaleFont(Theme^.FontSize);

  if D.ColorFont<>clNone then
    C.Font.Color:= ColorToRGB(D.ColorFont)
  else
    C.Font.Color:= ColorToRGB(Theme^.ColorFont);

  if D.FontBold then
    C.Font.Style:= [fsBold]
  else
    C.Font.Style:= [];

  C.Font.Quality:= Theme^.FontQuality;
end;

procedure TATStatus.DoPaintPanelTo(C: TCanvas; ARect: TRect;
  AData: TATStatusData; AMouseOver: boolean);
var
  RectBg, RectText: TRect;
  PosIcon: TPoint;
  iconWidth, iconHeight, FontSize: Integer;
  TextSize: TSize;
  NOffsetLeft, NPad: integer;
  NColor: TColor;
begin
  if AMouseOver then
  begin
    if AData.ColorBackOver<>clNone then
      NColor:= ColorToRGB(AData.ColorBackOver)
    else
      NColor:= ColorToRGB(Theme^.ColorBgOver);
  end
  else
  begin
    if AData.ColorBack<>clNone then
      NColor:= ColorToRGB(AData.ColorBack)
    else
      NColor:= ColorToRGB(Color);
  end;

  RectBg:= ARect;
  Inc(RectBg.Right); //to fill the right border filled with Color
  C.Brush.Color:= NColor;
  C.FillRect(RectBg);

  NPad:= Theme^.DoScale(FPadding);
  RectText:= Rect(ARect.Left+NPad, ARect.Top, ARect.Right-NPad, ARect.Bottom);

  if Assigned(FImages) then
    if AData.ImageIndex>=0 then
    begin
      {$ifdef FPC}
      iconWidth:= Theme^.DoScale(FImages.Width);
      iconHeight:= Theme^.DoScale(FImages.Height);
      {$else}
      iconWidth:= FImages.Width;
      iconHeight:= FImages.Height;
      {$endif}

      if AData.Caption='' then
        case AData.Align of
          taLeftJustify:
            PosIcon.x:= ARect.Left+NPad;
          taRightJustify:
            PosIcon.x:= (ARect.Right-iconWidth-NPad);
          taCenter:
            PosIcon.x:= (ARect.Left+ARect.Right-iconWidth) div 2
        end
      else
        PosIcon.x:= ARect.Left+NPad;

      PosIcon.y:= (ARect.Top+ARect.Bottom-iconHeight) div 2;

      {$ifdef FPC}
      if Theme^.ScalePercents<150 then
        FImages.Draw(C,
          PosIcon.X,
          PosIcon.Y,
          AData.ImageIndex)
      else
        FImages.StretchDraw(C,
          AData.ImageIndex,
          Rect(
            PosIcon.X,
            PosIcon.Y,
            PosIcon.X+iconWidth,
            PosIcon.Y+iconHeight));
      {$else}
      FImages.Draw(C,
        PosIcon.X,
        PosIcon.Y,
        AData.ImageIndex);
      {$endif}

      Inc(RectText.Left, iconWidth);
    end;

  if AData.Caption<>'' then
  begin
    C.FillRect(RectText);
    UpdateCanvasFont(C, AData);
    TextSize:= C.TextExtent(AData.Caption);

    case AData.Align of
      taLeftJustify:
        NOffsetLeft:= 0;
      taRightJustify:
        NOffsetLeft:= RectText.Right-RectText.Left-TextSize.cx;
      taCenter:
        NOffsetLeft:= Max(0, (RectText.Right-RectText.Left-TextSize.cx) div 2);
    end;

    ExtTextOut(C.Handle,
      RectText.Left+NOffsetLeft,
      (ARect.Top+ARect.Bottom-TextSize.cy) div 2,
      ETO_CLIPPED+ETO_OPAQUE,
      @RectText,
      PChar(AData.Caption),
      Length(AData.Caption),
      nil);
  end;

  if AData.ColorLine<>clNone then
  begin
    C.Brush.Color:= AData.ColorLine;
    C.FillRect(Rect(
      ARect.Left,
      ARect.Top,
      ARect.Right,
      ARect.Top+FTheme^.DoScale(FTheme^.ColoredLineWidth)
      ));
  end;

  if AData.ColorLine2<>clNone then
  begin
    C.Brush.Color:= AData.ColorLine2;
    C.FillRect(Rect(
      ARect.Left,
      ARect.Bottom-FTheme^.DoScale(FTheme^.ColoredLineWidth),
      ARect.Right,
      ARect.Bottom
      ));
  end;

  if AData.OverlayText<>'' then
  begin
    TextSize:= C.TextExtent(AData.OverlayText);
    FontSize:= C.Font.Size;

    //auto-decrease font size if OverlayText is wide
    while (TextSize.cx>ARect.Width div 2) and (C.Font.Size>7) do
    begin
      C.Font.Size:= C.Font.Size-1;
      TextSize:= C.TextExtent(AData.OverlayText);
    end;

    C.Brush.Color:= Theme^.ColorBgOverlay;
    C.Font.Color:= Theme^.ColorFontOverlay;

    case Theme^.TextOverlayPosition of
      bopLeftTop:
        begin
          PosIcon.x:= 0;
          PosIcon.y:= 0;
        end;
      bopRightTop:
        begin
          PosIcon.x:= ARect.Width-TextSize.cx;
          PosIcon.y:= 0;
        end;
      bopLeftBottom:
        begin
          PosIcon.x:= 0;
          PosIcon.y:= ARect.Height-TextSize.cy;
        end;
      bopRightBottom:
        begin
          PosIcon.x:= ARect.Width-TextSize.cx;
          PosIcon.y:= ARect.Height-TextSize.cy;
        end;
    end;

    C.TextOut(
      ARect.Left+PosIcon.x,
      ARect.Top+PosIcon.y,
      AData.OverlayText);
    C.Font.Size:= FontSize;
  end;
end;

procedure TATStatus.UpdatePanelRects;
var
  Data: TATStatusData;
  NCount, NSize, i: integer;
  R: TRect;
begin
  NCount:= PanelCount;
  SetLength(FPanelRects, NCount);

  R.Left:= 0;
  R.Right:= -1;
  R.Top:= 1;
  R.Bottom:= Height;

  for i:= 0 to NCount-1 do
  begin
    Data:= GetPanelData(i);
    R.Left:= R.Right + 1;

    NSize:= Data.Width;
    if not Data.AutoSize and not Data.AutoStretch then
      NSize:= Theme^.DoScale(NSize);

    R.Right:= R.Left + NSize - 1;

    FPanelRects[i]:= R;
    if FOverflowLeft then
      OffsetRect(FPanelRects[i], -FOverflowScrollX, 0);
  end;
end;

procedure TATStatus.DoPaintTo(C: TCanvas);
var
  PanelRect: TRect;
  D: TATStatusData;
  PntMouse: TPoint;
  bHottrackUsed, bHottrack: boolean;
  {bHasAutoSize,} bHasAutoStretch: boolean;
  Size: Types.TSize;
  NTotalWidth: integer;
  i: integer;
begin
  //bHasAutoSize:= false;
  bHasAutoStretch:= false;
  NTotalWidth:= 0;
  FOverflowScrollX:= 0;

  C.Brush.Color:= ColorToRGB(Color);
  C.FillRect(ClientRect);

  bHottrackUsed:= IsHotTrackUsed;
  if bHottrackUsed then
    PntMouse:= ScreenToClient(Mouse.CursorPos)
  else
    PntMouse:= Point(-1, -1);

  //consider AutoSize
  for i:= 0 to PanelCount-1 do
  begin
    D:= GetPanelData(i);
    if Assigned(D) and D.AutoSize then
    begin
      //bHasAutoSize:= true;
      DoPanelAutoWidth(C, i);
    end;
  end;

  //consider AutoStretch
  for i:= 0 to PanelCount-1 do
  begin
    D:= GetPanelData(i);
    if Assigned(D) and not D.AutoSize and D.AutoStretch then
    begin
      bHasAutoStretch:= true;
      DoPanelStretch(i);
      Break; //allowed for single panel
    end;
  end;

  if FOverflowLeft and not bHasAutoStretch then
  begin
    for i:= 0 to PanelCount-1 do
    begin
      D:= GetPanelData(i);
      if Assigned(D) then
        Inc(NTotalWidth, D.Width);
    end;
    if Width<NTotalWidth then
      FOverflowScrollX:= NTotalWidth-Width;
  end;

  UpdatePanelRects;

  //paint panels
  for i:= 0 to PanelCount-1 do
  begin
    PanelRect:= FPanelRects[i];

    if DoDrawBefore(i, C, PanelRect) then
    begin
      D:= GetPanelData(i);
      bHottrack:= bHottrackUsed and D.HotTrack and PtInRect(PanelRect, PntMouse);
      DoPaintPanelTo(C, PanelRect, D, bHottrack);
      DoDrawAfter(i, C, PanelRect);
    end;

    DoPaintPanelSeparators(C, PanelRect);

    if FSeparatorString<>'' then
      if i>0 then
      begin
        Size:= C.TextExtent(FSeparatorString);
        C.Font.Color:= FTheme^.ColorFontDisabled;
        C.Brush.Style:= bsClear;
        C.TextOut(
          PanelRect.Left - Size.cx div 2 - 1,
          (PanelRect.Top + PanelRect.Bottom - Size.cy) div 2,
          FSeparatorString);
        C.Brush.Style:= bsSolid;
      end;
  end;

  C.Pen.Color:= ColorToRGB(FColorBorderTop);
  C.MoveTo(0, 0);
  C.LineTo(Width, 0);

  if FColorBorderBottom<>clNone then
  begin
    C.Pen.Color:= ColorToRGB(FColorBorderBottom);
    C.MoveTo(0, Height-1);
    C.LineTo(Width, Height-1);
  end;
end;

procedure TATStatus.DoPaintPanelSeparators(C: TCanvas; ARect: TRect);
begin
  if FSeparatorString='' then
    if FColorBorderR<>clNone then
    begin
      C.Pen.Color:= ColorToRGB(FColorBorderR);
      C.MoveTo(ARect.Right, ARect.Top);
      C.LineTo(ARect.Right, ARect.Bottom);
    end;

  if FSeparatorString='' then
    if FColorBorderL<>clNone then
    begin
      C.Pen.Color:= ColorToRGB(FColorBorderL);
      C.MoveTo(ARect.Left, ARect.Top);
      C.LineTo(ARect.Left, ARect.Bottom);
    end;

  if FColorBorderU<>clNone then
  begin
    C.Pen.Color:= ColorToRGB(FColorBorderU);
    C.MoveTo(ARect.Left, ARect.Top);
    C.LineTo(ARect.Right, ARect.Top);
  end;

  if FColorBorderD<>clNone then
  begin
    C.Pen.Color:= ColorToRGB(FColorBorderD);
    C.MoveTo(ARect.Left, ARect.Bottom-1);
    C.LineTo(ARect.Right, ARect.Bottom-1);
  end;
end;


function TATStatus.GetPanelAt(X, Y: integer): integer;
var
  i: integer;
  Pnt: TPoint;
  R: TRect;
begin
  Result:= -1;
  Pnt:= Point(X, Y);

  for i:= 0 to High(FPanelRects) do
  begin
    R:= FPanelRects[i];
    if PtInRect(R, Pnt) then exit(i);
  end;
end;

function TATStatus.GetPanelRect(AIndex: integer): TRect;
begin
  if (AIndex>=0) and (AIndex<=High(FPanelRects)) then
    Result:= FPanelRects[AIndex]
  else
    Result:= Rect(0, 0, 0, 0);
end;

procedure TATStatus.MouseDown(Button: TMouseButton; Shift: TShiftState;
  X, Y: integer);
begin
  inherited;
  FClickedIndex:= GetPanelAt(X, Y);
end;

procedure TATStatus.MouseLeave;
begin
  inherited;
  FPrevPanelMouseOver:= -1;
  if IsHotTrackUsed then
    Invalidate;
end;

function TATStatus.CanFocus: boolean;
begin
  Result:= false;
end;

procedure TATStatus.AutoSize;
begin
  if Align in [alNone, alTop, alBottom] then
   if FHeightInitial>0 then
    if FScaleFromFont then
      Height:= Theme^.DoScaleFont(FHeightInitial)
    else
      Height:= Theme^.DoScale(FHeightInitial);
end;

procedure TATStatus.Resize;
begin
  if FInResize then exit;
  FInResize:= true;
  inherited;

  try
    //issue #6730 (same fix as TATButton.Resize in atbuttons.pas): LCL's
    //DoAllAutoSize->CallAllOnResize calls Resize on every child of the
    //autosized subtree even when its bounds did NOT change (fired e.g. by
    //every caption change of any AutoSized label in the same window).
    //Only a real size change must repaint all panels.
    if (FLastResizeW<>Width) or (FLastResizeH<>Height) then
    begin
      FLastResizeW:= Width;
      FLastResizeH:= Height;

      if Assigned(FBitmap) then
        BitmapResizeBySteps(FBitmap, Width, Height);

      Invalidate;
    end;
  finally
    FInResize:= false;
  end;
end;

procedure TATStatus.MouseMove(Shift: TShiftState; X, Y: Integer);
var
  NPanel: integer;
begin
  inherited;

  NPanel:= GetPanelAt(X, Y);
  if NPanel<0 then
  begin
    Hint:= '';
    Application.HideHint;

    FPrevPanelMouseOver:= -1;
    if IsHotTrackUsed then
      Invalidate;

    exit;
  end;

  Hint:= Hints[NPanel];

  if NPanel<>FPrevPanelMouseOver then
  begin
    FPrevPanelMouseOver:= NPanel;
    Application.HideHint;
    if ShowHint and (Hint<>'') then
      Application.ActivateHint(ClientToScreen(Point(X, Y)));

    if IsHotTrackUsed then
      Invalidate;
  end;
end;


procedure TATStatus.AddPanel(
  APanelIndex: integer;
  AWidth: integer;
  AAlign: TAlignment;
  const ACaption: TCaption='';
  AImageIndex: integer=-1;
  ATag: IntPtr= 0;
  AAutoSize: boolean=false;
  AAutoStretch: boolean=false;
  AFontColor: TColor=clNone;
  AHotTrack: boolean=false);
var
  Data: TATStatusData;
begin
  if APanelIndex<0 then
    Data:= FItems.Add as TATStatusData
  else
    Data:= FItems.Insert(APanelIndex) as TATStatusData;

  Data.Width:= AWidth;
  Data.Align:= AAlign;
  Data.Caption:= ACaption;
  Data.ColorFont:= AFontColor;
  Data.ImageIndex:= AImageIndex;
  Data.AutoSize:= AAutoSize;
  Data.AutoStretch:= AAutoStretch;
  Data.Tag:= ATag;
  Data.HotTrack:= AHotTrack;

  Invalidate;
end;

procedure TATStatus.DeletePanel(AIndex: integer);
begin
  if IsIndexOk(AIndex) then
  begin
    FItems.Delete(AIndex);
    Invalidate;
  end;
end;

procedure TATStatus.DeletePanels;
begin
  while PanelCount>0 do
    DeletePanel(PanelCount-1);
end;

function TATStatus.GetPanelData(AIndex: integer): TATStatusData;
begin
  if IsIndexOk(AIndex) then
    Result:= TATStatusData(FItems.Items[AIndex])
  else
    Result:= nil;
end;

{$ifdef windows}
procedure TATStatus.EnableWinStyleComposited;
begin
  //fix CudaText issue #6267 regression: setting WS_EX_COMPOSITED in
  //CreateParams made the redirected surface white before the first WM_PAINT
  //(visible white flash on startup, dark theme + maximized window), same as
  //TATButton. Enable the style lazily after the first correct Paint, so the
  //startup frame is painted by the normal path, and all later repaints
  //(typing, IME, autocomplete, editor scrolling) are flicker-free.
  if FCompositedEnabled then exit;
  FCompositedEnabled:= true;
  if HandleAllocated then
    SetWindowLongPtrW(Handle, GWL_EXSTYLE,
      GetWindowLongPtrW(Handle, GWL_EXSTYLE) or WS_EX_COMPOSITED);
end;

procedure TATStatus.WMEraseBkgnd(var Message: TWMEraseBkgnd);
var
  R: TRect;
begin
  //to avoid flickering with white on app startup
  if Message.DC<>0 then
  begin
    if ParentColor and Assigned(Parent) then
      Brush.Color:= Parent.Brush.Color
    else
      Brush.Color:= Color;
    R.Left:= 0;
    R.Top:= 0;
    R.Width:= Width;
    R.Height:= Height;
    Windows.FillRect(Message.DC, R, Brush.Reference.Handle);
  end;

  //to remove flickering on resize and mouse-over
  Message.Result:= 1;
end;
{$endif}

procedure TATStatus.Click;
begin
  inherited;
  if Assigned(FOnPanelClick) then
    FOnPanelClick(Self, FClickedIndex);
end;

function TATStatus.DoDrawBefore(AIndex: integer; ACanvas: TCanvas; const ARect: TRect): boolean;
begin
  Result:= true;
  if Assigned(FOnPanelDrawBefore) then
    FOnPanelDrawBefore(Self, AIndex, ACanvas, ARect, Result);
end;

function TATStatus.DoDrawAfter(AIndex: integer; ACanvas: TCanvas; const ARect: TRect): boolean;
begin
  Result:= true;
  if Assigned(FOnPanelDrawAfter) then
    FOnPanelDrawAfter(Self, AIndex, ACanvas, ARect, Result);
end;

function TATStatus.GetCaption(AIndex: integer): TCaption;
var
  D: TATStatusData;
begin
  D:= GetPanelData(AIndex);
  if Assigned(D) then
    Result:= D.Caption
  else
    Result:= '';
end;

procedure TATStatus.SetCaption(AIndex: integer; const AValue: TCaption);
var
  D: TATStatusData;
begin
  D:= GetPanelData(AIndex);
  if Assigned(D) then
  begin
    D.Caption:= AValue;
    Invalidate;
  end;
end;

function TATStatus.GetHint(AIndex: integer): string;
var
  D: TATStatusData;
begin
  D:= GetPanelData(AIndex);
  if Assigned(D) then
    Result:= D.Hint
  else
    Result:= '';
end;

procedure TATStatus.SetHint(AIndex: integer; const AValue: string);
var
  D: TATStatusData;
begin
  D:= GetPanelData(AIndex);
  if Assigned(D) then
  begin
    D.Hint:= AValue;
    Invalidate;
  end;
end;

procedure TATStatus.DoPanelStretch(AIndex: integer);
var
  NSize, NCell, i: integer;
  D: TATStatusData;
begin
  if not IsIndexOk(AIndex) then exit;

  NSize:= 0;
  for i:= 0 to PanelCount-1 do
    if i<>AIndex then
    begin
      D:= GetPanelData(i);
      NCell:= D.Width;
      if not D.AutoSize then
        NCell:= Theme^.DoScale(NCell);
      if Assigned(D) then
        Inc(NSize, NCell);
    end;

  D:= GetPanelData(AIndex);
  if Assigned(D) then
    D.Width:= Max(0, Width-NSize);
end;


procedure TATStatus.DoPanelAutoWidth(C: TCanvas; AIndex: integer);
var
  NSize, NPad: integer;
  D: TATStatusData;
begin
  D:= GetPanelData(AIndex);
  if Assigned(D) then
  begin
    NPad:= Theme^.DoScale(FPadding);
    NSize:= NPad*2+2;
    if D.ImageIndex>=0 then
      Inc(NSize, Images.Width+NPad);

    if D.Caption<>'' then
    begin
      UpdateCanvasFont(C, D);
      Inc(NSize, C.TextWidth(D.Caption));
    end;

    D.Width:= NSize;
  end;
end;


function TATStatus.FindPanel(ATag: IntPtr): integer;
var
  D: TATStatusData;
  i: integer;
begin
  Result:= -1;
  for i:= 0 to PanelCount-1 do
  begin
    D:= GetPanelData(i);
    if Assigned(D) and (D.Tag=ATag) then exit(i);
  end;
end;

procedure TATStatus.InvalidatePanelByTag(ATag: IntPtr);
var
  NIndex: integer;
begin
  NIndex:= FindPanel(ATag);
  if NIndex<0 then exit;

  //FPanelRects is filled only in Paint (UpdatePanelRects), so it is EMPTY
  //before the first paint of the bar (UpdateStatusbar_ForFrame can run that
  //early, e.g. during the app startup): indexing it then is out-of-bounds.
  //In that case (and on non-Windows) fall back to the whole-bar invalidate.
  if NIndex>High(FPanelRects) then
  begin
    Invalidate;
    exit;
  end;

  {$ifdef windows}
  InvalidateRect(Handle, @FPanelRects[NIndex], false);
  {$else}
  Invalidate;
  {$endif}
end;

function TATStatus.MovePanel(AFromIndex, AToIndex: integer): boolean;
begin
  Result:= false;
  if AFromIndex=AToIndex then exit;
  if not IsIndexOk(AFromIndex) then exit;
  if not IsIndexOk(AToIndex) then exit;
  FItems.Items[AFromIndex].Index:= AToIndex;
  Invalidate;
  Result:= true;
end;

function TATStatus.IsHotTrackUsed: boolean;
var
  i: integer;
begin
  Result:= false;
  for i:= 0 to PanelCount-1 do
    if GetPanelData(i).HotTrack then
      exit(true);
end;

end.
