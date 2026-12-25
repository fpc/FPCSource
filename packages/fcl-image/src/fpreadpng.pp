{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2003 by the Free Pascal development team

    PNG reader implementation

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$mode objfpc}{$h+}
{$IFNDEF FPC_DOTTEDUNITS}
unit FPReadPNG;
{$ENDIF FPC_DOTTEDUNITS}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils,System.Classes, FpImage, FpImage.Common, FpImage.Common.PNG, System.ZLib.Zstream,
  FpImage.ImageList, FpImage.Exif;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils,Classes, FpImage, FPImgCmn, PNGComn, ZStream, FPImageList, fpimgexif;
{$ENDIF FPC_DOTTEDUNITS}

Type
  { TFPReaderPNG }

  TSetPixelProc = procedure (x,y:integer; CD : TColordata) of object;
  TConvertColorProc = function (CD:TColorData) : TFPColor of object;

  TFPReaderPNG = class (TFPCustomImageReader)
    private

      FHeader : THeaderChunk;
      ZData : TMemoryStream;  // holds compressed data until all blocks are read
      Decompress : TDeCompressionStream; // decompresses the data
      FPltte : boolean;     // if palette is used
      FCountScanlines : EightLong; //Number of scanlines to process for each pass
      FScanLineLength : EightLong; //Length of scanline for each pass
      FCurrentPass : byte;
      ByteWidth : byte;          // number of bytes to read for pixel information
      BitsUsed : EightLong; // bitmasks to use to split a byte into smaller parts
      BitShift : byte;  // shift right to do of the bits extracted with BitsUsed for 1 element
      CountBitsUsed : byte;  // number of bit groups (1 pixel) per byte (when bytewidth = 1)
      //CFmt : TColorFormat; // format of the colors to convert from
      StartX,StartY, DeltaX,DeltaY, StartPass,EndPass : integer;  // number and format of passes
      FSwitchLine, FCurrentLine, FPreviousLine : PPNGByteArray;
      FPalette : TFPPalette;
      FGamma : Single;      // from gAMA, 0 when the file declares none
      FSetPixel : TSetPixelProc;
      FConvertColor : TConvertColorProc;
      FAnimated : boolean;       // an acTL chunk stands before the image data
      FFramesEnded : boolean;
      FFramePending : boolean;   // FPending was read as the end of the frame before
      FPending : TAPNGFrameControl;
      FFrameIndex : integer;
      FCompositor : TFPFrameCompositor;
      FApplyOrientation : boolean;
      procedure ReadMetadataChunk;
      function ReadFrameControl : TAPNGFrameControl;
      procedure DecodeFrame (Img : TFPCustomImage; const AControl : TAPNGFrameControl);
      function GetGrayScale: Boolean;
      function GetHeaderByte(AIndex: Integer): Byte;
      function GetIndexed: Boolean;
      function GetUseAlpha: Boolean;
      function GetWordSized: Boolean;
      procedure ReadChunk;
      procedure HandleData;
      procedure HandleUnknown;
      function ColorGray1 (CD:TColorData) : TFPColor;
      function ColorGray2 (CD:TColorData) : TFPColor;
      function ColorGray4 (CD:TColorData) : TFPColor;
      function ColorGray8 (CD:TColorData) : TFPColor;
      function ColorGray16 (CD:TColorData) : TFPColor;
      function ColorGrayAlpha8 (CD:TColorData) : TFPColor;
      function ColorGrayAlpha16 (CD:TColorData) : TFPColor;
      function ColorColor8 (CD:TColorData) : TFPColor;
      function ColorColor16 (CD:TColorData) : TFPColor;
      function ColorColorAlpha8 (CD:TColorData) : TFPColor;
      function ColorColorAlpha16 (CD:TColorData) : TFPColor;
    protected
      Chunk : TChunk;
      UseTransparent, EndOfFile : boolean;
      TransparentDataValue : TColorData;
      UsingBitGroup : byte;
      DataIndex : longword;
      DataBytes : TColorData;
      function CurrentLine(x:longword) : byte;
      function PrevSample (x:longword): byte;
      function PreviousLine (x:longword) : byte;
      function PrevLinePrevSample (x:longword): byte;
      procedure HandleChunk; virtual;
      procedure HandlePalette; virtual;
      procedure HandleAlpha; virtual;
      procedure PredefinedResolutionValues; virtual;
      procedure ReadResolutionValues; virtual;
      procedure ReadGamma; virtual;
      function CalcX (relX:integer) : integer;
      function CalcY (relY:integer) : integer;
      function CalcColor: TColorData;
      procedure HandleScanLine (const y : integer; const ScanLine : PByteArray); virtual;
      procedure DoDecompress; virtual;
      function  DoFilter(LineFilter:byte;index:longword; b:byte) : byte; virtual;
      procedure SetPalettePixel (x,y:integer; CD : TColordata);
      procedure SetPalColPixel (x,y:integer; CD : TColordata);
      procedure SetColorPixel (x,y:integer; CD : TColordata);
      procedure SetColorTrPixel (x,y:integer; CD : TColordata);
      function DecideSetPixel : TSetPixelProc; virtual;
      procedure InternalRead  (Str:TStream; Img:TFPCustomImage); override;
      function  InternalCheck (Str:TStream) : boolean; override;
      class function InternalSize(Str:TStream): TPoint; override;
      function InternalBeginFrames(Str: TStream): TFPFramesInfo; override;
      function InternalReadFrame(Str: TStream; Img: TFPCustomImage; var aInfo: TFPFrameInfo): Boolean; override;
      procedure InternalEndFrames(Str: TStream); override;
      //property ColorFormat : TColorformat read CFmt;
      property ConvertColor : TConvertColorProc read FConvertColor;
      property CurrentPass : byte read FCurrentPass;
      property Pltte : boolean read FPltte;
      property ThePalette : TFPPalette read FPalette;
      property Header : THeaderChunk read FHeader;
      property CountScanlines : EightLong read FCountScanlines;
      property ScanLineLength : EightLong read FScanLineLength;
    public
      constructor create; override;
      destructor destroy; override;
      // These 2 match writer properties. Calculated from header values
      Property GrayScale : Boolean Read GetGrayScale;
      Property WordSized : Boolean Read GetWordSized;
      Property Indexed : Boolean Read GetIndexed;
      Property UseAlpha : Boolean Read GetUseAlpha;
      // Raw reader values
      Property BitDepth : Byte Index 0 Read GetHeaderByte;
      Property ColorType : Byte Index 1 Read GetHeaderByte;
      Property Compression : Byte Index 2 Read GetHeaderByte;
      Property Filter : Byte Index 3 Read GetHeaderByte;
      // Whether a still image is turned upright as the orientation of its EXIF data asks, which is then set to 1.
      Property ApplyOrientation : Boolean Read FApplyOrientation Write FApplyOrientation;
      // Gamma the gAMA chunk of the file - zero when there is no such chunk.
      // The gamma is not applied, needs to be applied later when displaying.
      Property Gamma : Single Read FGamma;
      Property Interlace : Byte Index 4 Read GetHeaderByte;
  end;

implementation



const StartPoints : array[0..7, 0..1] of word =
         ((0,0),(0,0),(4,0),(0,4),(2,0),(0,2),(1,0),(0,1));
      Delta : array[0..7,0..1] of word =
         ((1,1),(8,8),(8,8),(4,8),(4,4),(2,4),(2,2),(1,2));
      BitsUsed1Depth : EightLong = ($80,$40,$20,$10,$08,$04,$02,$01);
      BitsUsed2Depth : EightLong = ($C0,$30,$0C,$03,0,0,0,0);
      BitsUsed4Depth : EightLong = ($F0,$0F,0,0,0,0,0,0);

constructor TFPReaderPNG.create;
begin
  inherited;
  chunk.acapacity := 0;
  chunk.data := nil;
  UseTransparent := False;
  FApplyOrientation := True;
end;

destructor TFPReaderPNG.destroy;
begin
  FCompositor.Free;
  with chunk do
    if acapacity > 0 then
      freemem (data);
  inherited;
end;

procedure TFPReaderPNG.ReadChunk;

const
  ChunkReadStep = 1024*1024;

var ChunkHeader : TChunkHeader;
    readCRC : longword;
    l, lStep, lCap : longword;
    lNew : PPNGByteArray;
begin
  if TheStream.Read (ChunkHeader,sizeof(ChunkHeader)) <> sizeof(ChunkHeader) then
    raise PNGImageException.Create ('Unexpected end of PNG stream');
  with chunk do
    begin
    // chunk header
    with ChunkHeader do
      begin
      {$IFDEF ENDIAN_LITTLE}
      alength := swap(CLength);
      {$ELSE}
      alength := CLength;
      {$ENDIF}
      ReadType := CType;
      end;
    aType := low(TChunkTypes);
    while (aType < high(TChunkTypes)) and (ChunkTypes[aType] <> ReadType) do
      inc (aType);
    if alength > MaxChunkLength then
      raise PNGImageException.Create ('Invalid chunklength');
    // Read in steps, growing the buffer only as far as the data received
    l := 0;
    while l < alength do
      begin
      lStep := alength - l;
      if lStep > ChunkReadStep then
        lStep := ChunkReadStep;
      if l + lStep > acapacity then
        begin
        lCap := acapacity * 2;
        if lCap < l + lStep then
          lCap := l + lStep;
        if lCap > alength then
          lCap := alength;
        GetMem (lNew, lCap);
        if l > 0 then
          Move (data^, lNew^, l);
        if acapacity > 0 then
          FreeMem (data);
        data := lNew;
        acapacity := lCap;
        end;
      if TheStream.Read (data^[l], lStep) <> lStep then
        raise PNGImageException.Create ('Chunk length exceeds stream length');
      inc (l, lStep);
      end;
    if TheStream.Read (readCRC, sizeof(readCRC)) <> sizeof(readCRC) then
      raise PNGImageException.Create ('Unexpected end of PNG stream');
    l := CalculateCRC (All1Bits, ReadType, sizeOf(ReadType));
    l := CalculateCRC (l, data^, alength);
    {$IFDEF ENDIAN_LITTLE}
    l := swap(l xor All1Bits);
    {$ELSE}
    l := l xor All1Bits;
    {$ENDIF}
    if ReadCRC <> l then
      raise PNGImageException.Create ('CRC check failed');
    end;
end;

function TFPReaderPNG.GetHeaderByte(AIndex: Integer): Byte;
begin
  With FHeader do
  Case aIndex of
     0 : Result:=BitDepth;
     1 : Result:=ColorType;
     2 : Result:=Compression;
     3 : Result:=Filter;
     4 : Result:=Interlace;
  else
    Result:=0;
  end;
end;

function TFPReaderPNG.GetIndexed: Boolean;
begin
  Result:=ColorType=3;
end;

function TFPReaderPNG.GetUseAlpha: Boolean;
begin
  Result:=ColorType in [4,6]; // Can also be in 3, but that would require scanning the palette
end;

function TFPReaderPNG.GetWordSized: Boolean;
begin
  Result:=BitDepth=16;
end;

function TFPReaderPNG.GetGrayScale: Boolean;
begin
  Result:=ColorType in [0,4];
end;

procedure TFPReaderPNG.HandleData;
begin
  // TMemoryStream auto increases allocation on write. Bug 42137
  ZData.Write (chunk.Data^, chunk.aLength);
end;

procedure TFPReaderPNG.HandleAlpha;
  procedure PaletteAlpha;
    var r : integer;
        a : word;
        c : TFPColor;
    begin
      if not assigned(ThePalette) then
        raise PNGImageException.Create('tRNS chunk before PLTE chunk');
      with chunk do
        begin
        if alength > longword(ThePalette.count) then
          raise PNGImageException.create ('To much alpha values for palette');
        for r := 0 to alength-1 do
          begin
          c := ThePalette[r];
          a := data^[r];
          c.alpha := (a shl 8) + a;
          ThePalette[r] := c;
          end;
        end;
    end;
  procedure TransparentGray;
    var a : word;
    begin
      move (chunk.data^[0], a, 2);
      {$IFDEF ENDIAN_LITTLE}
      a := swap (a);
      {$ENDIF}
      TransparentDataValue := a;
      UseTransparent := True;
    end;
  procedure TransparentColor;
    var d : byte;
        r,g,b : word;
        a : TColorData;
    begin
      with chunk do
        begin
        move (data^[0], r, 2);
        move (data^[2], g, 2);
        move (data^[4], b, 2);
        end;
      {$IFDEF ENDIAN_LITTLE}
      r := swap (r);
      g := swap (g);
      b := swap (b);
      {$ENDIF}
      d := header.bitdepth;
      a := (TColorData(b) shl d) shl d;
      a := a + (TColorData(g) shl d) + r;
      TransparentDataValue := a;
      UseTransparent := True;
    end;
begin
  case header.ColorType of
    3 : PaletteAlpha;
    0 : TransparentGray;
    2 : TransparentColor;
  end;
end;

procedure TFPReaderPNG.PredefinedResolutionValues;
begin
  //According with Standard: If the pHYs chunk is not present, pixels are assumed to be square
  TheImage.ResolutionUnit :=ruNone;
  TheImage.ResolutionX :=1;
  TheImage.ResolutionY :=1;
end;

procedure TFPReaderPNG.ReadResolutionValues;
begin
  if (chunk.alength<>sizeof(TPNGPhysicalDimensions))
  then raise FPImageException.Create('ctpHYs Chunk Size not Valid for TPNGPhysicalDimensions');
  if (PPNGPhysicalDimensions(chunk.data)^.Unit_Specifier = 1) then
    begin
    TheImage.ResolutionUnit :=ruPixelsPerCentimeter;
    TheImage.ResolutionX :=BEtoN(PPNGPhysicalDimensions(chunk.data)^.X_Pixels)/100;
    TheImage.ResolutionY :=BEtoN(PPNGPhysicalDimensions(chunk.data)^.Y_Pixels)/100;
    end
  else
    begin
    TheImage.ResolutionUnit :=ruNone;
    TheImage.ResolutionX :=BEtoN(PPNGPhysicalDimensions(chunk.data)^.X_Pixels);
    TheImage.ResolutionY :=BEtoN(PPNGPhysicalDimensions(chunk.data)^.Y_Pixels);
    end;
end;

// gAMA holds the gamma of the file times 100000, in one big-endian
// longword.
procedure TFPReaderPNG.ReadGamma;

var
  lValue : longword;

begin
  if (chunk.alength <> sizeof(longword)) then
    raise PNGImageException.Create('ctgAMA chunk size not valid for a gamma');
  lValue := BEtoN(plongword(chunk.data)^);
  if lValue = 0 then
    FGamma := 0
  else
    FGamma := lValue / 100000;
end;

procedure TFPReaderPNG.HandlePalette;
var r : longword;
    c : TFPColor;
    t : word;
begin
  if header.colortype = 3 then
    with chunk do
      begin
      if TheImage.UsePalette then
        FPalette := TheImage.Palette
      else
        FPalette := TFPPalette.Create(0);
      c.Alpha := AlphaOpaque;
      if (aLength mod 3) > 0 then
        raise PNGImageException.Create ('Impossible length for PLTE-chunk');
      r := 0;
      ThePalette.count := 0;
      while r < alength do
        begin
        t := data^[r];
        c.red := t + (t shl 8);
        inc (r);
        t := data^[r];
        c.green := t + (t shl 8);
        inc (r);
        t := data^[r];
        c.blue := t + (t shl 8);
        inc (r);
        ThePalette.Add (c);
        end;
      end;
end;

procedure TFPReaderPNG.SetPalettePixel (x,y:integer; CD : TColordata);
begin  // both PNG and palette have palette
  TheImage.Pixels[x,y] := CD;
end;

procedure TFPReaderPNG.SetPalColPixel (x,y:integer; CD : TColordata);
begin  // PNG with palette, Img without
  TheImage.Colors[x,y] := ThePalette[CD];
end;

procedure TFPReaderPNG.SetColorPixel (x,y:integer; CD : TColordata);
var c : TFPColor;
begin  // both PNG and Img work without palette, and no transparency colordata
  // c := ConvertColor (CD,CFmt);
  c := ConvertColor (CD);
  TheImage.Colors[x,y] := c;
end;

procedure TFPReaderPNG.SetColorTrPixel (x,y:integer; CD : TColordata);
var c : TFPColor;
begin  // both PNG and Img work without palette, and there is a transparency colordata
  //c := ConvertColor (CD,CFmt);
  c := ConvertColor (CD);
  if TransparentDataValue = CD then
    c.alpha := alphaTransparent;
  TheImage.Colors[x,y] := c;
end;

function TFPReaderPNG.CurrentLine(x:longword):byte;
begin
  result := FCurrentLine^[x];
end;

function TFPReaderPNG.PrevSample (x:longword): byte;
begin
  if x < byteWidth then
    result := 0
  else
    result := FCurrentLine^[x - bytewidth];
end;

function TFPReaderPNG.PreviousLine (x:longword) : byte;
begin
  result := FPreviousline^[x];
end;

function TFPReaderPNG.PrevLinePrevSample (x:longword): byte;
begin
  if x < byteWidth then
    result := 0
  else
    result := FPreviousLine^[x - bytewidth];
end;

function TFPReaderPNG.DoFilter(LineFilter:byte;index:longword; b:byte) : byte;
var diff : byte;
  procedure FilterSub;
  begin
    diff := PrevSample(index);
  end;
  procedure FilterUp;
  begin
    diff := PreviousLine(index);
  end;
  procedure FilterAverage;
  var l, p : word;
  begin
    l := PrevSample(index);
    p := PreviousLine(index);
    diff := (l + p) div 2;
  end;
  procedure FilterPaeth;
  var dl, dp, dlp : word; // index for previous and distances for:
      l, p, lp : byte;  // r:predictor, Left, Previous, LeftPrevious
      r : integer;
  begin
    l := PrevSample(index);
    lp := PrevLinePrevSample(index);
    p := PreviousLine(index);
    r := integer(l) + integer(p) - integer(lp);
    dl := abs (r - l);
    dlp := abs (r - lp);
    dp := abs (r - p);
    if (dl <= dp) and (dl <= dlp) then
      diff := l
    else if dp <= dlp then
      diff := p
    else
      diff := lp;
  end;
begin
  case LineFilter of
    0 : diff := 0;
    1 : FilterSub;
    2 : FilterUp;
    3 : FilterAverage;
    4 : FilterPaeth;
  end;
  result := (b + diff) mod $100;
end;

function TFPReaderPNG.DecideSetPixel : TSetPixelProc;
begin
  if Pltte and not assigned(ThePalette) then
    raise PNGImageException.Create('PNG of colour type 3 without PLTE chunk');
  if Pltte then
    if TheImage.UsePalette then
      result := @SetPalettePixel
    else
      result := @SetPalColPixel
  else
    if UseTransparent then
      result := @SetColorTrPixel
    else
      result := @SetColorPixel;
end;

function TFPReaderPNG.CalcX (relX:integer) : integer;
begin
  result := StartX + (relX * deltaX);
end;

function TFPReaderPNG.CalcY (relY:integer) : integer;
begin
  result := StartY + (relY * deltaY);
end;

function TFPReaderPNG.CalcColor: TColorData;
var cd : longword;
    r : word;
    b : pbyte;
begin
  if UsingBitGroup = 0 then
    begin
    Databytes := 0;
    if Header.BitDepth = 16 then
      begin
        b := @Databytes;
        b^ := 0;
        r := 0;
        while (r < ByteWidth-1) do
        begin
          b^ := FCurrentLine^[DataIndex+r+1];
          inc (b);
          b^ := FCurrentLine^[DataIndex+r];
          inc (b);
          inc (r,2);
        end;
      end
    else move (FCurrentLine^[DataIndex], Databytes, bytewidth);
    {$IFDEF ENDIAN_BIG}
    Databytes:=swap(Databytes);
    {$ENDIF}
    inc (DataIndex,bytewidth);
    end;
  if bytewidth = 1 then
    begin
    cd := (Databytes and BitsUsed[UsingBitGroup]);
    result := cd shr ((CountBitsUsed-UsingBitGroup-1) * BitShift);
    inc (UsingBitgroup);
    if UsingBitGroup >= CountBitsUsed then
      UsingBitGroup := 0;
    end
  else
    result := Databytes;
end;

procedure TFPReaderPNG.HandleScanLine (const y : integer; const ScanLine : PByteArray);
var x, rx : integer;
    c : TColorData;
begin
  UsingBitGroup := 0;
  DataIndex := 0;
  for rx := 0 to ScanlineLength[CurrentPass]-1 do
    begin
    X := CalcX(rx);
    c := CalcColor;
    FSetPixel (x,y,c);
    end
end;

function TFPReaderPNG.ColorGray1(CD: TColorData): TFPColor;
begin
  if CD = 0 then
    result := colBlack
  else
    result := colWhite;
end;

function TFPReaderPNG.ColorGray2(CD: TColorData): TFPColor;
var c : word;
begin
  c := CD and 3;
  c := c + (c shl 2);
  c := c + (c shl 4);
  c := c + (c shl 8);
  with result do
    begin
    red := c;
    green := c;
    blue := c;
    alpha := alphaOpaque;
    end;
end;

function TFPReaderPNG.ColorGray4(CD: TColorData): TFPColor;
var c : word;
begin
  c := CD and $F;
  c := c + (c shl 4);
  c := c + (c shl 8);
  with result do
    begin
    red := c;
    green := c;
    blue := c;
    alpha := alphaOpaque;
    end;
end;

function TFPReaderPNG.ColorGray8(CD: TColorData): TFPColor;
var c : word;
begin
  c := CD and $FF;
  c := c + (c shl 8);
  with result do
    begin
    red := c;
    green := c;
    blue := c;
    alpha := alphaOpaque;
    end;
end;

function TFPReaderPNG.ColorGray16(CD: TColorData): TFPColor;
var c : word;
begin
  c := CD and $FFFF;
  with result do
    begin
    red := c;
    green := c;
    blue := c;
    alpha := alphaOpaque;
    end;
end;

function TFPReaderPNG.ColorGrayAlpha8 (CD:TColorData) : TFPColor;
var c : word;
begin
  {$ifdef FPC_LITTLE_ENDIAN}
  c := CD and $00FF;
  {$else}
  c:=(CD shr 8) and $FF;
  {$endif}
  c := c + (c shl 8);
  with result do
    begin
    red := c;
    green := c;
    blue := c;
    {$ifdef FPC_LITTLE_ENDIAN}
     c := CD and $FF00;
     alpha := c + (c shr 8);
    {$else}
     c := CD and $00FF;
     alpha := c + (c shl 8);
    {$endif}
    end;
end;

function TFPReaderPNG.ColorGrayAlpha16 (CD:TColorData) : TFPColor;
var c : word;
begin
  {$ifdef FPC_LITTLE_ENDIAN}
  c := CD and $FFFF;
  {$else}
  c := (CD shr 16) and $FFFF;
  {$endif}
  with result do
    begin
    red := c;
    green := c;
    blue := c;
  {$ifdef FPC_LITTLE_ENDIAN}
    alpha := (CD shr 16) and $FFFF;
  {$else}
    alpha := CD and $FFFF;
  {$endif}
    end;
end;

function TFPReaderPNG.ColorColor8 (CD:TColorData) : TFPColor;
var c : word;
begin
  with result do
    begin
    c := CD and $FF;
    red := c + (c shl 8);
    CD:=CD shr 8;
    c := CD and $FF;
    green := c + (c shl 8);
    CD:=CD shr 8;
    c := CD and $FF;
    blue := c + (c shl 8);
    alpha := alphaOpaque;
    end;
end;

function TFPReaderPNG.ColorColor16 (CD:TColorData) : TFPColor;
begin
  with result do
    begin
    red := CD and $FFFF;
    CD:=CD shr 16;
    green := CD and $FFFF;
    CD:=CD shr 16;
    blue := CD and $FFFF;
    alpha := alphaOpaque;
    end;
end;

function TFPReaderPNG.ColorColorAlpha8 (CD:TColorData) : TFPColor;
var c : word;
begin
  with result do
    begin
    c := CD and $FF;
    red := c + (c shl 8);
    CD:=CD shr 8;
    c := CD and $FF;
    green := c + (c shl 8);
    CD:=CD shr 8;
    c := CD and $FF;
    blue := c + (c shl 8);
    CD:=CD shr 8;
    c := CD and $FF;
    alpha := c + (c shl 8);
    end;
end;

function TFPReaderPNG.ColorColorAlpha16 (CD:TColorData) : TFPColor;
begin
  with result do
    begin
    red := CD and $FFFF;
    CD:=CD shr 16;
    green := CD and $FFFF;
    CD:=CD shr 16;
    blue := CD and $FFFF;
    CD:=CD shr 16;
    alpha := CD and $FFFF;
    end;
end;

procedure TFPReaderPNG.DoDecompress;

  procedure initVars;
  var r,d : integer;
  begin
    with Header do
      begin
      if interlace=0 then
        begin
        StartPass := 0;
        EndPass := 0;
        FCountScanlines[0] := Height;
        FScanLineLength[0] := Width;
        end
      else
        begin
        StartPass := 1;
        EndPass := 7;
        for r := 1 to 7 do
          begin
          d := Height div delta[r,1];
          if (height mod delta[r,1]) > startpoints[r,1] then
            inc (d);
          FCountScanlines[r] := d;
          d := width div delta[r,0];
          if (width mod delta[r,0]) > startpoints[r,0] then
            inc (d);
          FScanLineLength[r] := d;
          end;
        end;
      Fpltte := (ColorType = 3);
      case colortype of
        0 : case Bitdepth of
              1  : begin
                   FConvertColor := @ColorGray1; //CFmt := cfMono;
                   ByteWidth := 1;
                   end;
              2  : begin
                   FConvertColor := @ColorGray2; //CFmt := cfGray2;
                   ByteWidth := 1;
                   end;
              4  : begin
                   FConvertColor := @ColorGray4; //CFmt := cfGray4;
                   ByteWidth := 1;
                   end;
              8  : begin
                   FConvertColor := @ColorGray8; //CFmt := cfGray8;
                   ByteWidth := 1;
                   end;
              16 : begin
                   FConvertColor := @ColorGray16; //CFmt := cfGray16;
                   ByteWidth := 2;
                   end;
            end;
        2 : if BitDepth = 8 then
              begin
              FConvertColor := @ColorColor8; //CFmt := cfBGR24
              ByteWidth := 3;
              end
            else
              begin
              FConvertColor := @ColorColor16; //CFmt := cfBGR48;
              ByteWidth := 6;
              end;
        3 : if BitDepth = 16 then
              ByteWidth := 2
            else
              ByteWidth := 1;
        4 : if BitDepth = 8 then
              begin
              FConvertColor := @ColorGrayAlpha8; //CFmt := cfGrayA16
              ByteWidth := 2;
              end
            else
              begin
              FConvertColor := @ColorGrayAlpha16; //CFmt := cfGrayA32;
              ByteWidth := 4;
              end;
        6 : if BitDepth = 8 then
              begin
              FConvertColor := @ColorColorAlpha8; //CFmt := cfABGR32
              ByteWidth := 4;
              end
            else
              begin
              FConvertColor := @ColorColorAlpha16; //CFmt := cfABGR64;
              ByteWidth := 8;
              end;
      else
        raise PNGImageException.Create('Invalid PNG color type');
      end;
      //ByteWidth := BytesNeeded[CFmt];
      case BitDepth of
        1 : begin
            CountBitsUsed := 8;
            BitShift := 1;
            BitsUsed := BitsUsed1Depth;
            end;
        2 : begin
            CountBitsUsed := 4;
            BitShift := 2;
            BitsUsed := BitsUsed2Depth;
            end;
        4 : begin
            CountBitsUsed := 2;
            BitShift := 4;
            BitsUsed := BitsUsed4Depth;
            end;
        8 : begin
            CountBitsUsed := 1;
            BitShift := 0;
            BitsUsed[0] := $FF;
            end;
        end;
      end;
  end;

  procedure Decode;
  var y, rp, ry, rx, l : integer;
      l64 : int64;
      lf : byte;
      bytesRead : integer;
  begin
    FSetPixel := DecideSetPixel;
    for rp := StartPass to EndPass do
      begin
      FCurrentPass := rp;
      StartX := StartPoints[rp,0];
      StartY := StartPoints[rp,1];
      DeltaX := Delta[rp,0];
      DeltaY := Delta[rp,1];
      if bytewidth = 1 then
        begin
        l64 := (Int64(ScanLineLength[rp]) div CountBitsUsed);
        if (Int64(ScanLineLength[rp]) mod CountBitsUsed) > 0 then
          inc (l64);
        end
      else
        l64 := Int64(ScanLineLength[rp]) * Int64(ByteWidth);
      if (l64 < 0) or (l64 > High(Integer)) then
        raise PNGImageException.Create ('Scanline length exceeds limit');
      l := Integer(l64);
      if (l>0) then
        begin
        GetMem (FPreviousLine, l);
        GetMem (FCurrentLine, l);
        fillchar (FCurrentLine^,l,0);
        try
          for ry := 0 to CountScanlines[rp]-1 do
            begin
            FSwitchLine := FCurrentLine;
            FCurrentLine := FPreviousLine;
            FPreviousLine := FSwitchLine;
            Y := CalcY(ry);
            Decompress.Read (lf, sizeof(lf));
            bytesRead := Decompress.Read (FCurrentLine^, l);
            if bytesRead < l then
              fillchar (FCurrentLine^[bytesRead], l - bytesRead, 0);
            if lf <> 0 then  // Do nothing when there is no filter used
              for rx := 0 to l-1 do
                FCurrentLine^[rx] := DoFilter (lf, rx, FCurrentLine^[rx]);
            HandleScanLine (y, PByteArray(FCurrentLine));
            end;
        finally
          freemem (FPreviousLine);
          freemem (FCurrentLine);
        end;
        end;
      end;
  end;

begin
  InitVars;
  DeCode;
end;

procedure TFPReaderPNG.HandleChunk;
begin
  case chunk.AType of
    ctIHDR : raise PNGImageException.Create ('Second IHDR chunk found');
    ctPLTE : HandlePalette;
    ctIDAT : HandleData;
    ctIEND : EndOfFile := True;
    cttRNS : HandleAlpha;
    ctgAMA : ReadGamma;
    ctpHYs : ReadResolutionValues;
    cteXIf, ctiCCP, ctiTXt : ReadMetadataChunk;
    else HandleUnknown;
  end;
end;

// Reads eXIf, iCCP and the iTXt of an XMP packet into the metadata of the image.
procedure TFPReaderPNG.ReadMetadataChunk;
var
  Data, Profile : TBytes;
  Zero, Start, i : Integer;
  Compressed : TMemoryStream;
  Inflate : TDecompressionStream;
  Buffer : array[0..4095] of Byte;
  Count : Integer;

  // Returns the position of the zero byte ending the text starting at aFrom, or -1.
  function ZeroFrom(aFrom : Integer) : Integer;
  begin
    Result := aFrom;
    while (Result < Length(Data)) and (Data[Result] <> 0) do
      Inc(Result);
    if Result >= Length(Data) then
      Result := -1;
  end;

  function Uncompress(aFrom : Integer) : TBytes;
  begin
    Result := nil;
    Compressed := TMemoryStream.Create;
    try
      if aFrom < Length(Data) then
        Compressed.WriteBuffer(Data[aFrom], Length(Data) - aFrom);
      Compressed.Position := 0;
      Inflate := TDecompressionStream.Create(Compressed);
      try
        repeat
          Count := Inflate.Read(Buffer, SizeOf(Buffer));
          if Count > 0 then
            begin
            SetLength(Result, Length(Result) + Count);
            Move(Buffer, Result[Length(Result) - Count], Count);
            end;
        until Count <= 0;
      finally
        Inflate.Free;
      end;
    finally
      Compressed.Free;
    end;
  end;

begin
  Data := nil;
  SetLength(Data, chunk.alength);
  if chunk.alength > 0 then
    Move(chunk.data^, Data[0], chunk.alength);
  case chunk.aType of
    cteXIf :
      TheImage.Metadata[MetaExif] := ExifWithoutHeader(Data);
    ctiCCP :
      begin
      Zero := ZeroFrom(0);
      if (Zero > 0) and (Zero + 1 < Length(Data)) and (Data[Zero + 1] = 0) then
        try
          Profile := Uncompress(Zero + 2);
          TheImage.Metadata[MetaICC] := Profile;
        except
          on E : EDecompressionError do
            raise PNGImageException.Create('Invalid iCCP chunk: ' + E.Message);
        end;
      end;
    ctiTXt :
      begin
      Zero := ZeroFrom(0);
      if (Zero = Length(PNGXMPKeyword)) and CompareMem(@Data[0], @PNGXMPKeyword[1], Zero)
         and (Zero + 2 < Length(Data)) then
        begin
        Start := Zero + 3;
        for i := 1 to 2 do
          begin
          Start := ZeroFrom(Start);
          if Start < 0 then
            exit;
          Inc(Start);
          end;
        if Data[Zero + 1] = 0 then
          TheImage.Metadata[MetaXMP] := Copy(Data, Start, Length(Data) - Start)
        else
          TheImage.Metadata[MetaXMP] := Uncompress(Start);
        end;
      end;
  else
    ;
  end;
end;

procedure TFPReaderPNG.HandleUnknown;
begin
  if (chunk.readtype[0] in ['A'..'Z']) then
    raise PNGImageException.Create('Critical chunk '+chunk.readtype+' not recognized');
end;

// NOTE: It is assumed that signature and IDHDR chunk already have been read.
procedure TFPReaderPNG.InternalRead (Str:TStream; Img:TFPCustomImage);
begin
  {$ifdef FPC_Debug_Image}
  if Str<>TheStream then
    writeln('WARNING: TFPReaderPNG.InternalRead Str<>TheStream');
  {$endif}
  with Header do
    Img.SetSize (Width, Height);
  ZData := TMemoryStream.Create;
  try
    //Resolution: If the pHYs chunk is not present, pixels are assumed to be square
    PredefinedResolutionValues;

    EndOfFile := false;
    while not EndOfFile do
      begin
      ReadChunk;
      HandleChunk;
      end;
    ZData.position:=0;
    Decompress := TDecompressionStream.Create (ZData);
    try
      DoDecompress;
    finally
      Decompress.Free;
    end;
    if FApplyOrientation then
      ExifApplyImageOrientation(Img);
  finally
    ZData.Free;
    if not img.UsePalette and assigned(FPalette) then
      begin
      FreeAndNil(FPalette);
      end;
  end;
end;

// Reads the fcTL chunk just read, checking that the frame lies on the canvas.
function TFPReaderPNG.ReadFrameControl : TAPNGFrameControl;
begin
  if chunk.alength <> SizeOf(Result) then
    raise PNGImageException.Create('Invalid fcTL chunk length');
  move (chunk.data^, Result, SizeOf(Result));
  with Result do
    begin
    SequenceNumber := BEtoN(SequenceNumber);
    Width := BEtoN(Width);
    Height := BEtoN(Height);
    XOffset := BEtoN(XOffset);
    YOffset := BEtoN(YOffset);
    DelayNum := BEtoN(DelayNum);
    DelayDen := BEtoN(DelayDen);
    if (Width = 0) or (Height = 0) or (Int64(XOffset) + Width > Header.Width)
       or (Int64(YOffset) + Height > Header.Height) then
      raise PNGImageException.Create('APNG frame outside the canvas');
    if (DisposeOp > APNGDisposePrevious) or (BlendOp > APNGBlendOver) then
      raise PNGImageException.Create('Invalid APNG frame operation');
    end;
end;

// Decodes the image data collected in ZData as a frame of the size AControl gives.
procedure TFPReaderPNG.DecodeFrame (Img : TFPCustomImage; const AControl : TAPNGFrameControl);
var
  Saved : THeaderChunk;
begin
  Saved := FHeader;
  try
    FHeader.Width := AControl.Width;
    FHeader.Height := AControl.Height;
    Img.SetSize (AControl.Width, AControl.Height);
    ZData.Position := 0;
    Decompress := TDecompressionStream.Create (ZData);
    try
      DoDecompress;
    finally
      FreeAndNil(Decompress);
    end;
  finally
    FHeader := Saved;
  end;
end;

function TFPReaderPNG.InternalBeginFrames(Str: TStream): TFPFramesInfo;
var
  Start : Int64;
  Control : TAPNGAnimationControl;
begin
  FAnimated := False;
  FFramesEnded := False;
  FFramePending := False;
  FFrameIndex := 0;
  UseTransparent := False;
  FreeAndNil(FCompositor);
  Result := DefaultFramesInfo;
  Result.Width := Header.Width;
  Result.Height := Header.Height;
  Result.FrameCount := 1;
  Start := Str.Position;
  try
    repeat
      ReadChunk;
      if (chunk.aType = ctacTL) and (chunk.alength = SizeOf(Control)) then
        begin
        move (chunk.data^, Control, SizeOf(Control));
        FAnimated := True;
        Result.FrameCount := BEtoN(Control.NumFrames);
        Result.LoopCount := BEtoN(Control.NumPlays);
        end;
    until chunk.aType in [ctIDAT, ctIEND, ctacTL];
  finally
    Str.Position := Start;
  end;
end;

function TFPReaderPNG.InternalReadFrame(Str: TStream; Img: TFPCustomImage; var aInfo: TFPFrameInfo): Boolean;
var
  Frame : TAPNGFrameControl;
  HaveFrame, Done : boolean;
  Place : TFPFrameInfo;
begin
  Result := False;
  if FFramesEnded then
    exit;
  Img.UsePalette := False;
  if FFrameIndex = 0 then
    PredefinedResolutionValues;
  ZData := TMemoryStream.Create;
  try
    HaveFrame := FFramePending;
    if HaveFrame then
      Frame := FPending;
    FFramePending := False;
    Done := False;
    while not Done do
      begin
      ReadChunk;
      case chunk.aType of
        ctfcTL :
          if HaveFrame then
            begin
            FPending := ReadFrameControl;
            FFramePending := True;
            Done := True;
            end
          else
            begin
            Frame := ReadFrameControl;
            HaveFrame := True;
            end;
        ctIDAT :
          if FAnimated then
            begin
            // Image data without a frame control before it is not part of the animation.
            if HaveFrame then
              HandleData;
            end
          else
            begin
            if not HaveFrame then
              begin
              FillChar(Frame, SizeOf(Frame), 0);
              Frame.Width := Header.Width;
              Frame.Height := Header.Height;
              HaveFrame := True;
              end;
            HandleData;
            end;
        ctfdAT :
          if HaveFrame and (chunk.alength > 4) then
            ZData.Write (chunk.data^[4], chunk.alength - 4);
        ctIEND :
          begin
          FFramesEnded := True;
          Done := True;
          end;
        ctacTL : ;
      else
        HandleChunk;
      end;
      end;
    if not HaveFrame or (ZData.Size = 0) then
      exit;
    DecodeFrame (Img, Frame);
  finally
    FreeAndNil(ZData);
  end;
  if not FAnimated and FApplyOrientation then
    ExifApplyImageOrientation(Img);
  if FAnimated then
    begin
    aInfo.Kind := fkAnimation;
    if Frame.DelayDen = 0 then
      aInfo.Delay := (Frame.DelayNum * 1000 + 50) div 100
    else
      aInfo.Delay := (Frame.DelayNum * 1000 + Frame.DelayDen div 2) div Frame.DelayDen;
    case Frame.DisposeOp of
      APNGDisposeBackground : aInfo.Disposal := fdBackground;
      APNGDisposePrevious : aInfo.Disposal := fdPrevious;
    else
      aInfo.Disposal := fdNone;
    end;
    // The first frame cannot restore what was before it.
    if (FFrameIndex = 0) and (aInfo.Disposal = fdPrevious) then
      aInfo.Disposal := fdBackground;
    if Frame.BlendOp = APNGBlendOver then
      aInfo.Blend := fbOver;
    aInfo.Left := Frame.XOffset;
    aInfo.Top := Frame.YOffset;
    if FComposite then
      begin
      if FCompositor = nil then
        FCompositor := TFPFrameCompositor.Create(Header.Width, Header.Height, colTransparent);
      Place := aInfo;
      FCompositor.Add(Img, Place, Img);
      aInfo.Left := 0;
      aInfo.Top := 0;
      aInfo.Disposal := fdNone;
      aInfo.Blend := fbSource;
      end;
    end;
  Inc(FFrameIndex);
  Result := True;
end;

procedure TFPReaderPNG.InternalEndFrames(Str: TStream);
begin
  FreeAndNil(FCompositor);
  FreeAndNil(FPalette);
end;

class function TFPReaderPNG.InternalSize(Str: TStream): TPoint;
var
  SigCheck: array[0..7] of byte;
  r: Integer;
  Width, Height: LongWord;
  StartPos: Int64;
begin
  Result.X := 0;
  Result.Y := 0;

  StartPos := Str.Position;
  // Check Signature
  Str.Read(SigCheck, SizeOf(SigCheck));
  for r := Low(SigCheck) to High(SigCheck) do
  begin
    If SigCheck[r] <> Signature[r] then
      Exit;
  end;
  if not(
        (Str.Seek(8, soFromCurrent)=StartPos+16)
    and (Str.Read(Width, 4)=4)
    and (Str.Read(Height, 4)=4))
  then
    Exit;
  Width := BEtoN(Width);
  Height := BEtoN(Height);

  Result.X := Width;
  Result.Y := Height;
end;

// NOTE: Stream does not rewind here!
function  TFPReaderPNG.InternalCheck (Str:TStream) : boolean;
var SigCheck : array[0..7] of byte;
    r : integer;
begin
  Result:=False;
  if Str=Nil then
    exit;
  // Check Signature
  if Str.Read(SigCheck, SizeOf(SigCheck)) <> SizeOf(SigCheck) then
    Exit;
  for r := 0 to 7 do
    begin
    If SigCheck[r] <> Signature[r] then
      Exit;
    end;
  // Check IHDR
  ReadChunk;
  if chunk.alength <> 13 then  // IHDR is always 13 bytes (2*longword + 5*byte)
    exit;
  if chunk.aType <> ctIHDR then
    exit;
  move (chunk.data^, FHeader, 13);  // copy exactly IHDR data size, not sizeof(record) which may have padding
  // FHeader, Header is read-only. Bug in compiler.
  with fheader do
    begin
    {$IFDEF ENDIAN_LITTLE}
    Width := swap(width);
    height := swap (height);
    {$ENDIF}
    result :=(width > 0) and (height > 0) and (compression = 0)
              and (filter = 0) and (Interlace in [0,1]);
    case ColorType of
      0 : result := result and (BitDepth in [1,2,4,8,16]);
      3 : result := result and (BitDepth in [1,2,4,8]);
      2,4,6 : result := result and (BitDepth in [8,16]);
    else
      result := false;
    end;
    end;
end;

initialization
  ImageHandlers.RegisterImageReader ('Portable Network Graphics', 'png', TFPReaderPNG);
end.

