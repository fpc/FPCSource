{ %norun }
{ %TARGET=win32,win64 }
{ Windows graph unit: changing palette entries after drawing changes the RGB values of existing pixels }
unit TCWinGraphPalette;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Windows, Graph, fpcunit, testregistry;

type

  { TTestWinGraphPalette }

  TTestWinGraphPalette = class(TTestCase)
  private
    function PaletteRGB(aColor: SmallInt): COLORREF;
    function CountTextPixels(aBack: COLORREF): LongInt;
    procedure CheckPixel(const aWhat: String; aX, aY: LongInt; aColor: COLORREF);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // Draws text and a red pixel, then changes the background colour and the red palette entry.
    procedure TestPaletteChanges;
  end;

implementation

const
  cBackX = 400;
  cBackY = 300;
  cRedX = 200;
  cRedY = 200;


procedure TTestWinGraphPalette.SetUp;

var
  lDriver, lMode: SmallInt;

begin
  lDriver:=VGA;
  lMode:=VGAHi;
  InitGraph(lDriver,lMode,'');
  AssertEquals('InitGraph result',grOk,GraphResult);
end;


procedure TTestWinGraphPalette.TearDown;

begin
  CloseGraph;
end;


function TTestWinGraphPalette.PaletteRGB(aColor: SmallInt): COLORREF;

var
  lRed, lGreen, lBlue: SmallInt;

begin
  GetRGBPalette(aColor,lRed,lGreen,lBlue);
  Result:=RGB(lRed,lGreen,lBlue);
end;


function TTestWinGraphPalette.CountTextPixels(aBack: COLORREF): LongInt;

var
  lX, lY: LongInt;

begin
  Result:=0;
  for lY:=10 to 10+TextHeight('Hello')-1 do
    for lX:=10 to 10+TextWidth('Hello')-1 do
      if Windows.GetPixel(bitmapdc,lX,lY)<>aBack then
        Inc(Result);
end;


procedure TTestWinGraphPalette.CheckPixel(const aWhat: String; aX, aY: LongInt; aColor: COLORREF);

begin
  AssertEquals(aWhat+' in bitmap','$'+HexStr(aColor,6),'$'+HexStr(Windows.GetPixel(bitmapdc,aX,aY),6));
  AssertEquals(aWhat+' in window','$'+HexStr(aColor,6),'$'+HexStr(Windows.GetPixel(windc,aX,aY),6));
end;


procedure TTestWinGraphPalette.TestPaletteChanges;

var
  lTextPixels: LongInt;

begin
  ClearDevice;
  SetColor(White);
  OutTextXY(10,10,'Hello');
  PutPixel(cRedX,cRedY,Red);
  lTextPixels:=CountTextPixels(PaletteRGB(Black));
  AssertTrue('OutTextXY draws text pixels',lTextPixels>0);
  CheckPixel('Background before SetBkColor',cBackX,cBackY,PaletteRGB(Black));
  SetBkColor(Blue);
  CheckPixel('Background after SetBkColor(Blue)',cBackX,cBackY,PaletteRGB(Blue));
  CheckPixel('Red pixel after SetBkColor(Blue)',cRedX,cRedY,PaletteRGB(Red));
  AssertEquals('SetBkColor recolours only the background around the text',lTextPixels,CountTextPixels(PaletteRGB(Blue)));
  AssertEquals('GetPixel of the background',0,Graph.GetPixel(cBackX,cBackY));
  SetRGBPalette(Red,0,255,0);
  CheckPixel('Red pixel after SetRGBPalette(Red, green)',cRedX,cRedY,RGB(0,255,0));
  CheckPixel('Background after SetRGBPalette(Red, green)',cBackX,cBackY,PaletteRGB(Blue));
  SetBkColor(Black);
  CheckPixel('Background after SetBkColor(Black)',cBackX,cBackY,PaletteRGB(Black));
end;


initialization
  RegisterTest(TTestWinGraphPalette);
end.
