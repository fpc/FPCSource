{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2003 by the Free Pascal development team

    Basic canvas definitions.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$mode objfpc}{$h+}
{$IFNDEF FPC_DOTTEDUNITS}
unit ftfont;
{$ENDIF FPC_DOTTEDUNITS}

interface

{$DEFINE DYNAMIC}

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Classes, FpImage.Canvas, FpImage.Common, System.Math,
  {$IFDEF DYNAMIC}Api.Freetypehdyn{$ELSE} Api.Freetypeh{$ENDIF},
  Api.Freetype;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Classes, FPCanvas, fpimgcmn, math,
  {$IFDEF DYNAMIC}freetypehdyn{$ELSE} freetypeh{$ENDIF},
  freetype;
{$ENDIF FPC_DOTTEDUNITS}

type

  FreeTypeFontException = class (TFPFontException);

  TFreeTypeFont = class (TFPCustomDrawFont, IFPObserver)
  private
    FFontManager : TFontManager;
    FResolution : longword;
    FAntiAliased : boolean;
    FLastText : TBaseStringBitmaps;
    FIndex, FFontID : integer;
    FFace : PFT_Face;
    FRealSize: real;
    FAngle : real;
    FSettingAngle : boolean;
    procedure ClearLastText;
    function GetManager : TFontManager;
    procedure SetFontManager (AValue : TFontManager);
    procedure CheckFontID;
    procedure FPOObservedChanged (ASender : TObject; Operation : TFPObservedOperation; Data : Pointer);
  protected
    procedure DrawLastText (atX,atY:integer);
    procedure DrawChar (x,y:integer; data:PByteArray; pitch, width, height:integer); virtual;
    procedure DrawCharBW (x,y:integer; data:PByteArray; pitch, width, height:integer); virtual;
    procedure SetAngle(const aAngle: real); virtual;
    procedure SetOrientation (AValue:integer); override;
    procedure SetName (AValue:string); override;
    procedure SetIndex (AValue : integer);
    procedure SetSize (AValue : integer); override;
    procedure SetRealSize(ARealSize : real); virtual;
    function GetFlags (index:integer) : boolean; override;
    procedure SetFlags (index:integer; AValue:boolean); override;
    procedure DoAllocateResources; override;
    procedure DoDeAllocateResources; override;
    procedure DoCopyProps (From:TFPCanvasHelper); override;
    procedure DoDrawText (atx,aty:integer; atext:Ansistring); override;
    procedure DoGetTextSize (text:ansistring; var w,h:integer); override;
    function DoGetTextHeight (text:ansistring) : integer; override;
    function DoGetTextWidth (text:ansistring) : integer; override;
    procedure DoDrawText (atx,aty:integer; atext: unicodestring); override;
    procedure DoGetTextSize (text:unicodestring; var w,h:integer); override;
    function DoGetTextHeight (text:unicodestring) : integer; override;
    function DoGetTextWidth (text: unicodestring) : integer; override;
    function DoGetTextMetrics (out aMetrics: TFPTextMetric) : boolean; override;
    function DoGetTextAdvance (text:ansistring) : integer; override;
    function DoGetTextAdvance (text: unicodestring) : integer; override;
    // Returns the length of the pen movement over the glyphs of FLastText.
    function LastTextAdvance : integer;
    procedure GetText (aText:ansistring);
    procedure GetText (aText:unicodestring);
    procedure GetFace;
  public
    constructor Create; override;
    destructor Destroy; override;
    property FontIndex : integer read FIndex write SetIndex;
    property FontID : integer read FFontID;
    property Resolution : longword read FResolution write FResolution;
    property AntiAliased : boolean read FAntiAliased write FAntiAliased;
    // The manager loading and rendering the font, owned by the caller; nil uses the global FontMgr.
    property FontManager : TFontManager read FFontManager write SetFontManager;
    property Size : real read FRealSize write SetRealSize;
    // The rotation of the text in radians, counter-clockwise; Orientation follows it in tenths of a degree.
    property Angle : real read FAngle write SetAngle;
  end;

var
  FontMgr : TFontManager = nil;

procedure InitEngine;
procedure DoneEngine;


implementation

{$IFDEF FPC_DOTTEDUNITS}
uses FpImage;
{$ELSE FPC_DOTTEDUNITS}
uses fpimage;
{$ENDIF FPC_DOTTEDUNITS}

procedure InitEngine;

begin
  if not assigned (FontMgr) then
    FontMgr := TFontManager.create;
end;

procedure DoneEngine;
begin
  FreeAndNil(FontMgr);
end;

constructor TFreeTypeFont.Create;
begin
  inherited;
  FFontID := -1;
  FAntiAliased := True;
  FResolution := DefaultResolution;
  FRealSize := Size;
end;

destructor TFreeTypeFont.Destroy;
begin
  ClearLastText;
  if assigned(FFontManager) then
    FFontManager.FPODetachObserver(Self);
  inherited Destroy;
end;

// Returns the manager of the font: its own, or the global FontMgr.
function TFreeTypeFont.GetManager : TFontManager;
begin
  if assigned(FFontManager) then
    result := FFontManager
  else
    begin
    InitEngine;
    result := FontMgr;
    end;
end;

procedure TFreeTypeFont.SetFontManager (AValue : TFontManager);
begin
  if AValue = FFontManager then
    exit;
  if assigned(FFontManager) then
    FFontManager.FPODetachObserver(Self);
  FFontManager := AValue;
  if assigned(FFontManager) then
    FFontManager.FPOAttachObserver(Self);
  ClearLastText;
  FFace := nil;
  FFontID := -1;
end;

// Requests the font from the manager when it has no font ID yet.
procedure TFreeTypeFont.CheckFontID;
begin
  if (FFontID < 0) and allocated and (Name <> '') then
    FFontID := GetManager.RequestFont(Name, FIndex);
end;

procedure TFreeTypeFont.FPOObservedChanged (ASender : TObject; Operation : TFPObservedOperation; Data : Pointer);
begin
  if (Operation = ooFree) and (ASender = FFontManager) then
    begin
    FFontManager := nil;
    ClearLastText;
    FFace := nil;
    FFontID := -1;
    end;
end;

procedure TFreeTypeFont.DoCopyProps (From:TFPCanvasHelper);
var f : TFreeTypeFont;
begin
  inherited;
  FRealSize := inherited Size;
  if from is TFreeTypeFont then
    begin
    f := TFreeTypeFont(from);
    FIndex := F.Findex;
    FAntiAliased := f.FAntiAliased;
    FResolution := f.FResolution;
    FAngle := f.FAngle;
    FRealSize := f.FRealSize;
    FontManager := f.FFontManager;
    end;
  ClearLastText;
  FFace := nil;
  FFontID := -1;
end;

procedure TFreeTypeFont.SetName (AValue:string);
begin
  inherited;
  ClearLastText;
  FFace := nil;
  if allocated then
    FFontID := GetManager.RequestFont(Name, FIndex);
end;

procedure TFreeTypeFont.SetRealSize(ARealSize: real);
begin
  if SameValue(FRealSize, ARealSize) then Exit;
  ClearLastText;
  inherited Size := Round(ARealSize);
  FRealSize := ARealSize;
end;

procedure TFreeTypeFont.SetIndex (AValue : integer);
begin
  FIndex := AValue;
  ClearLastText;
  FFace := nil;
  if allocated then
    FFontID := GetManager.RequestFont(Name, FIndex);
end;

procedure TFreeTypeFont.SetSize (AValue : integer);
begin
  ClearLastText;
  inherited;
  FRealSize := inherited Size;
end;

procedure TFreeTypeFont.ClearLastText;
begin
  if assigned(FLastText) then
    begin
    FLastText.Free;
    FlastText := nil;
    end;
end;

procedure TFreeTypeFont.DoAllocateResources;
begin
  FFontID := GetManager.RequestFont(Name, FIndex);
end;

procedure TFreeTypeFont.DoDeAllocateResources;
begin
end;

procedure TFreeTypeFont.DoGetTextSize (text:ansistring; var w,h:integer);
var r : TRect;
begin
  GetText (text);
  FLastText.GetBoundRect (r);
  with r do
    begin
    w := right;
    h := top - bottom;
    end;
end;

function TFreeTypeFont.DoGetTextHeight (text:ansistring) : integer;
var r : TRect;
begin
  GetText (text);
  FLastText.GetBoundRect (r);
  with r do
    result := top - bottom;
end;

function TFreeTypeFont.DoGetTextWidth (text:ansistring) : integer;
var r : TRect;
begin
  GetText (text);
  FLastText.GetBoundRect (r);
  with r do
    result := right;
end;

procedure TFreeTypeFont.DoGetTextSize (text:unicodestring; var w,h:integer);
var r : TRect;
begin
  GetText (text);
  FLastText.GetBoundRect (r);
  with r do
    begin
    w := right;
    h := top - bottom;
    end;
end;

function TFreeTypeFont.DoGetTextHeight (text:unicodestring) : integer;
var r : TRect;
begin
  GetText (text);
  FLastText.GetBoundRect (r);
  with r do
    result := top - bottom;
end;

function TFreeTypeFont.DoGetTextWidth (text:unicodestring) : integer;
var r : TRect;
begin
  GetText (text);
  FLastText.GetBoundRect (r);
  with r do
    result := right;
end;

procedure TFreeTypeFont.SetFlags (index:integer; AValue:boolean);
begin
  if not (index in [5,6]) then   // bold,italic
    inherited SetFlags (index, AValue);
end;

procedure TFreeTypeFont.GetFace;
begin
  CheckFontID;
  if not assigned(FFace) then
    FFace := GetManager.GetFreeTypeFont (FFontID);
end;

function TFreeTypeFont.GetFlags (index:integer) : boolean;
begin
  if index in [5, 6] then
    GetFace;
  if (index = 5) and assigned(FFace) then        //bold
    result := (FFace^.style_flags and FT_STYLE_FLAG_BOLD) <> 0
  else if (index = 6) and assigned(FFace) then   //italic
    result := (FFace^.style_flags and FT_STYLE_FLAG_ITALIC) <> 0
  else
    result := inherited GetFlags (index);
end;

procedure TFreeTypeFont.GetText (aText:AnsiString);
var b : boolean;
begin
  if assigned (FLastText) then
    begin
    if not (FLastText.InheritsFrom(TStringBitMaps) and (CompareStr(TStringBitMaps(FLastText).Text,aText) = 0)) then
      begin
      FLastText.Free;
      b := true;
      end
    else
      begin
      if FAntiAliased then
        b := (FLastText.mode <> bt256Gray)
      else
        b := (FLastText.mode <> btBlackWhite);
      if b then
        FLastText.Free;
      end;
    end
  else
    b := true;
  if b then
    begin
    CheckFontID;
    GetManager.Resolution := FResolution;
    if FAntiAliased then
      FLastText := GetManager.GetStringGray (FFontId, aText, FRealSize, Angle)
    else
      FLastText := GetManager.GetString (FFontId, aText, FRealSize, Angle);
    end;
end;

procedure TFreeTypeFont.GetText (aText:Unicodestring);
var b : boolean;
begin
  if assigned (FLastText) then
    begin
    if not (FLastText.InheritsFrom(TUnicodeStringBitMaps) and (TUnicodeStringBitMaps(FLastText).Text=aText)) then
      begin
      FLastText.Free;
      b := true;
      end
    else
      begin
      if FAntiAliased then
        b := (FLastText.mode <> bt256Gray)
      else
        b := (FLastText.mode <> btBlackWhite);
      if b then
        FLastText.Free;
      end;
    end
  else
    b := true;
  if b then
    begin
    CheckFontID;
    GetManager.Resolution := FResolution;
    if FAntiAliased then
      FLastText := GetManager.GetStringGray (FFontId, aText, FRealSize, Angle)
    else
      FLastText := GetManager.GetString (FFontId, aText, FRealSize, Angle);
    end;
end;

procedure TFreeTypeFont.SetAngle(const aAngle: real);
begin
  if FAngle = aAngle then Exit;
  ClearLastText;
  FAngle := aAngle;
  FSettingAngle := True;
  try
    Orientation := Round(RadToDeg(aAngle) * 10);
  finally
    FSettingAngle := False;
  end;
end;

procedure TFreeTypeFont.SetOrientation (AValue:integer);
begin
  inherited SetOrientation(AValue);
  if not FSettingAngle then
    begin
    ClearLastText;
    FAngle := DegToRad(AValue / 10);
    end;
end;

function TFreeTypeFont.DoGetTextMetrics (out aMetrics: TFPTextMetric) : boolean;
var
  lScale: double;
begin
  aMetrics := Default(TFPTextMetric);
  Result := False;
  CheckFontID;
  if FFontID < 0 then
    exit;
  GetFace;
  if not assigned(FFace) or (FFace^.units_per_EM = 0) then
    exit;
  lScale := FRealSize * FResolution / 72 / FFace^.units_per_EM;
  aMetrics.Ascender := Round(FFace^.ascender * lScale);
  aMetrics.Descender := Round(-FFace^.descender * lScale);
  aMetrics.Height := aMetrics.Ascender + aMetrics.Descender;
  Result := True;
end;

function TFreeTypeFont.LastTextAdvance : integer;
var
  lFirst, lLast: PFontBitmap;
begin
  Result := 0;
  if FLastText.Count = 0 then
    exit;
  lFirst := FLastText.Bitmaps[0];
  lLast := FLastText.Bitmaps[FLastText.Count - 1];
  Result := Round(Sqrt(Sqr(lLast^.x + lLast^.advanceX - lFirst^.x) + Sqr(lLast^.y + lLast^.advanceY - lFirst^.y)));
end;

function TFreeTypeFont.DoGetTextAdvance (text:ansistring) : integer;
begin
  GetText (text);
  Result := LastTextAdvance;
end;

function TFreeTypeFont.DoGetTextAdvance (text: unicodestring) : integer;
begin
  GetText (text);
  Result := LastTextAdvance;
end;

procedure TFreeTypeFont.DoDrawText (atX,atY:integer; atext:unicodestring);

begin
  GetText (atext);
  DrawLastText(atX,atY);
end;

procedure TFreeTypeFont.DoDrawText (atX,atY:integer; atext:AnsiString);

begin
  GetText (atext);
  DrawLastText(atX,atY);
end;

procedure TFreeTypeFont.DrawLastText (atX,atY:integer);

var r : integer;

begin
  with FLastText do
    for r := 0 to count-1 do
      with Bitmaps[r]^ do
        begin
        if mode = btBlackWhite then
          DrawCharBW (atX+x+bearingX, atY+y-bearingY, data, pitch, width, height)
        else
          DrawChar (atX+x+bearingX, atY+y-bearingY, data, pitch, width, height);
        end;
end;

const
  //bits : array[0..7] of byte = (1,2,4,8,16,32,64,128);
  bits : array[0..7] of byte = (128,64,32,16,8,4,2,1);

procedure TFreeTypeFont.DrawChar (x,y:integer; data:PByteArray; pitch, width, height:integer);

  procedure Combine (canv:TFPCustomCanvas; x,y:integer; const c : TFPColor; t:longword);
  var
    pixelcolor: TFPColor;
  begin
    if t = 0 then exit;
    case canv.DrawingMode of
      dmOpaque:
      begin
        pixelcolor := FpImage.FPColor(c.red, c.green,c.blue, (t+1) shl 8 - 1); // opaque: ignore c.Alpha
        canv.colors[x,y] := AlphaBlend(canv.colors[x,y], pixelcolor);
      end;
    else
      pixelcolor := FpImage.FPColor(c.red, c.green,c.blue, ((t+1) shl 8 - 1) * c.Alpha div $ffff); // apply c.Alpha
      canv.DrawPixel(x,y,pixelcolor);
    end;
  end;

var b,rx,ry : integer;
begin
  b := 0;
  for ry := 0 to height-1 do
    begin
    for rx := 0 to width-1 do
      combine (canvas, x+rx, y+ry, FPColor, data^[b+rx]);
    inc (b, pitch);
    end;
end;

procedure TFreeTypeFont.DrawCharBW (x,y:integer; data:PByteArray; pitch, width, height:integer);
var rb : byte;
    rx,ry,b,l : integer;
begin
  b := 0;
  for ry := 0 to height-1 do
    begin
    l := 0;
    for rx := 0 to width-1 do
      begin
      rb := rx mod 8;
      if (data^[b+l] and bits[rb]) <> 0 then
        canvas.DrawPixel(x+rx,y+ry, FPColor);
      if rb = 7 then
        inc (l);
      end;
    inc (b, pitch);
    end;
end;


finalization
  DoneEngine;
end.
