{ NSImageResizingMode and NSTextAlignment constants of CocoaAll do in AppKit what their names say }
unit UTCCocoaConstants;

{$mode objfpc}{$H+}
{$modeswitch objectivec2}

interface

uses
  SysUtils, CocoaAll, fpcunit, testregistry;

type

  { TTestCocoaConstants }

  TTestCocoaConstants = class(TTestCase)
  private
    FPool: NSAutoreleasePool;
    function DrawResized(aMode: NSImageResizingMode): String;
    function AlignmentRTF(aAlignment: NSTextAlignment): AnsiString;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // NSImageResizingModeStretch stretches the centre of an image with cap insets.
    procedure TestResizingModeStretch;
    // NSImageResizingModeTile tiles the centre of an image with cap insets.
    procedure TestResizingModeTile;
    // NSCenterTextAlignment is written as \qc in RTF.
    procedure TestCenterAlignment;
    // NSRightTextAlignment is written as \qr in RTF.
    procedure TestRightAlignment;
    // NSLeftTextAlignment is neither centred nor right aligned in RTF.
    procedure TestLeftAlignment;
  end;

implementation

// An RGBA bitmap of aWidth by 1 pixels
function NewBitmap(aWidth: Integer): NSBitmapImageRep;

begin
  Result:=NSBitmapImageRep.alloc.initWithBitmapDataPlanes_pixelsWide_pixelsHigh_bitsPerSample_samplesPerPixel_hasAlpha_isPlanar_colorSpaceName_bytesPerRow_bitsPerPixel(
    nil,aWidth,1,8,4,True,False,NSDeviceRGBColorSpace,0,0);
end;


// Set the RGBA bytes of the pixel at aX of aRep to aR, aG, aB, 255
procedure SetPixel(aRep: NSBitmapImageRep; aX: Integer; aR, aG, aB: Byte);

var
  lPixel: PByte;

begin
  lPixel:=PByte(aRep.bitmapData)+aX*4;
  lPixel[0]:=aR;
  lPixel[1]:=aG;
  lPixel[2]:=aB;
  lPixel[3]:=255;
end;


// R, B, K (black) or ? for the RGBA bytes of the pixel at aX of aRep
function PixelChar(aRep: NSBitmapImageRep; aX: Integer): Char;

var
  lPixel: PByte;

begin
  lPixel:=PByte(aRep.bitmapData)+aX*4;
  if lPixel[3]<200 then
    Result:='?'
  else if (lPixel[0]>180) and (lPixel[2]<80) then
    Result:='R'
  else if (lPixel[2]>180) and (lPixel[0]<80) then
    Result:='B'
  else if (lPixel[0]<80) and (lPixel[2]<80) then
    Result:='K'
  else
    Result:='?';
end;


// The RGBA bytes of the first aCount pixels of aRep as text
function PixelBytes(aRep: NSBitmapImageRep; aCount: Integer): String;

var
  lPixel: PByte;
  lI: Integer;

begin
  Result:='';
  lPixel:=PByte(aRep.bitmapData);
  for lI:=0 to aCount-1 do
    Result:=Result+Format(' %d,%d,%d,%d',[lPixel[lI*4],lPixel[lI*4+1],lPixel[lI*4+2],lPixel[lI*4+3]]);
end;


procedure TTestCocoaConstants.SetUp;

begin
  FPool:=NSAutoreleasePool.alloc.init;
  NSApplication.sharedApplication;
end;


procedure TTestCocoaConstants.TearDown;

begin
  FPool.release;
  FPool:=nil;
end;


function TTestCocoaConstants.DrawResized(aMode: NSImageResizingMode): String;

var
  lSource, lTarget: NSBitmapImageRep;
  lImage: NSImage;
  lInsets: NSEdgeInsets;
  lContext: NSGraphicsContext;
  lI: Integer;

begin
  lSource:=NewBitmap(4);
  lImage:=nil;
  lTarget:=nil;
  try
    SetPixel(lSource,0,0,0,0);
    SetPixel(lSource,1,255,0,0);
    SetPixel(lSource,2,0,0,255);
    SetPixel(lSource,3,0,0,0);
    AssertEquals('Source image',
      'KRBK',PixelChar(lSource,0)+PixelChar(lSource,1)+PixelChar(lSource,2)+PixelChar(lSource,3));
    lImage:=NSImage.alloc.initWithSize(NSMakeSize(4,1));
    lImage.addRepresentation(lSource);
    lInsets.top:=0;
    lInsets.bottom:=0;
    lInsets.left:=1;
    lInsets.right:=1;
    lImage.setCapInsets(lInsets);
    lImage.setResizingMode(aMode);
    lTarget:=NewBitmap(8);
    lContext:=NSGraphicsContext.graphicsContextWithBitmapImageRep(lTarget);
    NSGraphicsContext.classSaveGraphicsState;
    NSGraphicsContext.setCurrentContext(lContext);
    lContext.setImageInterpolation(NSImageInterpolationNone);
    lImage.drawInRect(NSMakeRect(0,0,8,1));
    lContext.flushGraphics;
    NSGraphicsContext.classRestoreGraphicsState;
    Result:='';
    for lI:=1 to 6 do
      Result:=Result+PixelChar(lTarget,lI);
    if (Result<>'RRRBBB') and (Result<>'RBRBRB') then
      Result:=Result+' (target RGBA bytes:'+PixelBytes(lTarget,8)+')';
  finally
    if Assigned(lImage) then
      lImage.release;
    if Assigned(lTarget) then
      lTarget.release;
    lSource.release;
  end;
end;


function TTestCocoaConstants.AlignmentRTF(aAlignment: NSTextAlignment): AnsiString;

var
  lStyle: NSMutableParagraphStyle;
  lText: NSAttributedString;
  lData: NSData;

begin
  Result:='';
  lStyle:=NSMutableParagraphStyle.alloc.init;
  lStyle.setAlignment(aAlignment);
  lText:=NSAttributedString.alloc.initWithString_attributes(NSSTR('x'),
    NSDictionary.dictionaryWithObject_forKey(lStyle,NSParagraphStyleAttributeName));
  try
    lData:=lText.RTFFromRange_documentAttributes(NSMakeRange(0,1),nil);
    SetLength(Result,lData.length);
    if lData.length>0 then
      Move(lData.bytes^,Result[1],lData.length);
  finally
    lText.release;
    lStyle.release;
  end;
end;


procedure TTestCocoaConstants.TestResizingModeStretch;

begin
  AssertEquals('Centre pixels with NSImageResizingModeStretch','RRRBBB',DrawResized(NSImageResizingModeStretch));
end;


procedure TTestCocoaConstants.TestResizingModeTile;

begin
  AssertEquals('Centre pixels with NSImageResizingModeTile','RBRBRB',DrawResized(NSImageResizingModeTile));
end;


procedure TTestCocoaConstants.TestCenterAlignment;

begin
  AssertTrue('NSCenterTextAlignment is written as \qc in RTF',Pos('\qc',AlignmentRTF(NSCenterTextAlignment))>0);
end;


procedure TTestCocoaConstants.TestRightAlignment;

begin
  AssertTrue('NSRightTextAlignment is written as \qr in RTF',Pos('\qr',AlignmentRTF(NSRightTextAlignment))>0);
end;


procedure TTestCocoaConstants.TestLeftAlignment;

var
  lRTF: AnsiString;

begin
  lRTF:=AlignmentRTF(NSLeftTextAlignment);
  AssertTrue('NSLeftTextAlignment is neither centred nor right aligned in RTF',
    (Pos('\qc',lRTF)=0) and (Pos('\qr',lRTF)=0));
end;


initialization
  RegisterTest(TTestCocoaConstants);
end.
