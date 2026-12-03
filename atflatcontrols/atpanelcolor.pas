{
Copyright (C) Alexey Torgashin, uvviewsoft.com
License: MPL 2.0 or LGPL
}

unit ATPanelColor;

{$ifdef FPC}
{$mode objfpc}{$H+}
{$endif}

interface

uses
  Classes, SysUtils, Graphics, Controls, ExtCtrls, Types;

type
  { TATPanelColor }

  TATPanelColor = class(TCustomControl)
  private
    FBorderWidth: integer; //new
    FBorderColor: TColor;
    FLastResizeW: integer; //issue #6730: LCL autosize passes call Resize even without a real size change
    FLastResizeH: integer;
    procedure SetBorderColor(AValue: TColor);
    procedure SetBorderWidth(AValue: integer);
  public
    constructor Create(AOwner: TComponent); override;
    function CanFocus: boolean; override;
  protected
    procedure Paint; override;
    procedure Resize; override;
    {$ifdef FPC}
    procedure TextChanged; override;
    {$endif}
  published
    property Align;
    property Caption;
    property Color;
    property ParentColor;
    property Enabled;
    property Font;
    property Visible;
    property BorderColor: TColor read FBorderColor write SetBorderColor default clBlack;
    property BorderWidth: integer read FBorderWidth write SetBorderWidth default 0;
    property OnClick;
    property OnDblClick;
    property OnResize;
  end;


implementation

{ TATPanelColor }

constructor TATPanelColor.Create(AOwner: TComponent);
begin
  inherited;
  Width:= 150;
  Height:= 100;
  Caption:= '';
  Color:= clWhite;
  {$ifdef FPC}
  BorderStyle:= bsNone;
  {$endif}
  BorderWidth:= 0;
  BorderColor:= clBlack;
end;

function TATPanelColor.CanFocus: boolean;
begin
  Result:= false;
end;

procedure TATPanelColor.SetBorderColor(AValue: TColor);
begin
  if FBorderColor=AValue then Exit;
  FBorderColor:= AValue;
  //repaint the border ring (the old Resize storm hid the missing
  //invalidation of a runtime border change too)
  Invalidate;
end;

procedure TATPanelColor.SetBorderWidth(AValue: integer);
begin
  if FBorderWidth=AValue then Exit;
  FBorderWidth:= AValue;
  Invalidate;
end;

procedure TATPanelColor.Paint;
var
  R: TRect;
  Pnt: TPoint;
  Size: TSize;
  i: integer;
begin
  //inherited;
  R:= ClientRect;

  Canvas.Brush.Style:= bsSolid;
  Canvas.Brush.Color:= Color;
  Canvas.FillRect(R);

  Canvas.Pen.Color:= BorderColor;
  for i:= 1 to BorderWidth do
  begin
    Canvas.Rectangle(R);
    InflateRect(R, -1, -1);
  end;

  if Caption<>'' then
  begin
    Canvas.Font.Assign(Self.Font);
    Size:= Canvas.TextExtent(Caption);
    Pnt.X:= (R.Right-Size.cx) div 2;
    Pnt.Y:= (R.Bottom-Size.cy) div 2;
    Canvas.TextOut(Pnt.X, Pnt.Y, Caption);
  end;
end;

procedure TATPanelColor.Resize;
begin
  inherited Resize;

  //issue #6730 (same fix as TATButton.Resize in atbuttons.pas): LCL's
  //DoAllAutoSize->CallAllOnResize calls Resize even when bounds did NOT
  //change. Only a real size change must repaint.
  if (FLastResizeW=Width) and (FLastResizeH=Height) then exit;
  FLastResizeW:= Width;
  FLastResizeH:= Height;

  Invalidate;
end;

{$ifdef FPC}
procedure TATPanelColor.TextChanged;
begin
  inherited;
  //issue #6730: with the guarded Resize above, a caption change alone
  //does not repaint the panel anymore. It repainted before only as a
  //side effect of the WM_PAINT storm: TWinControl.RealSetText calls
  //AdjustSize, which climbs to the top form and DoAllAutoSize->
  //CallAllOnResize fires Resize on ALL controls of the form even
  //without a real size change (and the old Resize invalidated
  //unconditionally). Repaint when OUR OWN caption changes, exactly
  //like TATButton (atbuttons.pas) and TCustomLabel do.
  Invalidate; //paint caption
end;
{$endif}

end.
