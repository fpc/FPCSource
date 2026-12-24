{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2026 by the Free Pascal development team

    Tests for reading the frames of an animated GIF.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit utcgifread;

{$mode objfpc}{$H+}

interface

uses sysutils, classes, fpcunit, testregistry, fpimage, fpimgtests, fpreadgif,
     fpwritegif;

type
  { The frames of an animation, written by the writer of the package and
    read back by the reader of it. }
  TTestGIFFrames = class(TTestCase)
  private
    FFrames: array of TFPCustomImage;
    FReader: TFPReaderGif;
    FStream: TMemoryStream;
    FMade: Integer;
    // Makes that many frames of that size, each of one colour.
    procedure BuildFrames(aCount, aWidth, aHeight: Integer);
    // Writes the frames held, at the delays given.
    procedure Write(const aDelays: array of Word; aLoopCount: Word);
    // Reads what was written back into the reader.
    procedure ReadBack;
    // Hands the reader an image of its own for every frame.
    procedure GiveImage(Sender: TFPReaderGif; var NewImage: TFPCustomImage);
    // The colour of the pixel, as a triple of 8-bit channels.
    function ColorAt(aFrame, aX, aY: Integer): String;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestEveryFrameIsRead;
    procedure TestEveryFrameHasItsOwnPicture;
    procedure TestTheDelaysAreRead;
    procedure TestHowOftenToPlayIsRead;
    procedure TestNothingSaidAboutPlayingIsNought;
    procedure TestTheDisposalOfAFrameIsRead;
    procedure TestAFrameIsTheSizeOfTheScreen;
    procedure TestASmallerFrameIsLaidOverTheOneBefore;
    procedure TestAHoleInAFrameShowsWhatTheDisposalLeaves;
    procedure TestTheReaderOwnsTheImagesItMakes;
    procedure TestImagesGivenToItAreNotOwnedByIt;
    procedure TestClearForgetsTheFramesRead;
    procedure TestReadingTwiceForgetsTheFirstRead;
    procedure TestWithoutCompositingAFrameIsWhatTheFileHolds;
  end;

  { Reading one image, which is what every reader of the package does. }
  TTestGIFSingleImage = class(TTestCase)
  private
    FImage: TFPMemoryImage;
    FReader: TFPReaderGif;
    FStream: TMemoryStream;
    // Puts a GIF of one frame at that place of a screen of that size in
    // FStream, written byte by byte rather than by the writer, which
    // places every frame at the corner.
    procedure BuildPlacedFrame(aScreenWidth, aScreenHeight, aLeft,
      aTop: Integer);
    // Puts aText in FStream.
    procedure BuildRaw(const aText: String);
    // Calls LoadFromStream of the reader on FStream.
    procedure LoadDirectly;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestOneImageStillReadsIntoTheImageGiven;
    procedure TestTheFrameOfASingleImageIsThereToBeRead;
    procedure TestAPlacedFrameIsReadOntoTheScreen;
    procedure TestAPlacedFrameWithoutCompositingKeepsItsOwnSize;
    // A screen of more than 256 megapixels
    procedure TestAScreenTooLargeIsRefused;
    // A screen of more than 256 megapixels, read without compositing
    procedure TestAScreenTooLargeWithoutCompositingIsNotMade;
    procedure TestLoadingAnEmptyStreamIsRefused;
    procedure TestLoadingATruncatedHeaderIsRefused;
    procedure TestLoadingAWrongSignatureIsRefused;
    procedure TestLoadingAShortStreamAfterAGoodOneIsRefused;
    procedure TestClearForgetsTheScreenSize;
  end;

  { LZW data written code by code: data that ends early, says too much or
    fills the code table. }
  TTestGIFLZWData = class(TTestCase)
  private
    FImage: TFPMemoryImage;
    FReader: TFPReaderGif;
    FStream: TMemoryStream;
    FData: array of Byte;
    FBits: Cardinal;
    FBitCount: Integer;
    // Appends a code of aSize bits to the LZW data, low bit first.
    procedure AddCode(aCode: Cardinal; aSize: Integer);
    // Puts a GIF of one frame of that size with a table of red, green,
    // blue and yellow and the LZW data added in FStream.
    procedure BuildFrame(aWidth, aHeight: Integer; aMinCodeSize: Byte);
    // Reads FStream into FImage and returns the message of the exception
    // raised, or an empty string.
    function ReadFrame: String;
    // The colour of the pixel of FImage, as a triple of 8-bit channels.
    function ColorAt(aX, aY: Integer): String;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // The data of issue 42244: a code past the table, then codes that are not in it yet
    procedure TestACodeNotInTheTableEndsTheData;
    // The first code after a clear code is a code that is not in the table yet
    procedure TestAFirstCodeNotInTheTableEndsTheData;
    // Codes that make more pixels than the frame holds
    procedure TestPixelsPastTheFrameAreDropped;
    // Codes after the end of information code
    procedure TestNothingIsReadAfterTheEnd;
    // The code table is full and its last code is used again (issue 42241)
    procedure TestAFullCodeTableStaysAsItIs;
    // LZW code sizes outside 2..11
    procedure TestAWrongCodeSizeIsRefused;
    // A clear code followed by the end of information code
    procedure TestAnEndRightAfterTheClearLeavesTheFirstColour;
    // A frame larger than its LZW data can make
    procedure TestDataTooShortForTheSizeIsRefused;
    // A comment extension cut off by the end of the file
    procedure TestATruncatedExtensionEndsTheFile;
  end;

implementation

const
  Red = '255,0,0,255';
  Green = '0,255,0,255';
  Blue = '0,0,255,255';
  Yellow = '255,255,0,255';


// A colour of 8-bit channels, opaque.
function RGB(aRed, aGreen, aBlue: Byte): TFPColor;

begin
  Result.Red := aRed * 257;
  Result.Green := aGreen * 257;
  Result.Blue := aBlue * 257;
  Result.Alpha := alphaOpaque;
end;


// The colour as a triple of 8-bit channels and its alpha.
function ColorText(const aColor: TFPColor): String;

begin
  Result := Format('%d,%d,%d,%d', [aColor.Red shr 8, aColor.Green shr 8,
    aColor.Blue shr 8, aColor.Alpha shr 8]);
end;


{ TTestGIFFrames }

procedure TTestGIFFrames.SetUp;

begin
  inherited SetUp;
  FReader := TFPReaderGif.Create;
  FStream := TMemoryStream.Create;
end;


procedure TTestGIFFrames.TearDown;

var
  I: Integer;

begin
  FreeAndNil(FReader);
  FreeAndNil(FStream);
  for I := 0 to High(FFrames) do
    FFrames[I].Free;
  FFrames := nil;
  inherited TearDown;
end;


procedure TTestGIFFrames.BuildFrames(aCount, aWidth, aHeight: Integer);

const
  Colors: array[0..2] of array[0..2] of Byte =
    ((255, 0, 0), (0, 255, 0), (0, 0, 255));

var
  I, X, Y: Integer;

begin
  for I := 0 to High(FFrames) do
    FFrames[I].Free;
  SetLength(FFrames, aCount);
  for I := 0 to aCount - 1 do
    begin
    FFrames[I] := TFPMemoryImage.Create(aWidth, aHeight);
    for Y := 0 to aHeight - 1 do
      for X := 0 to aWidth - 1 do
        FFrames[I].Colors[X, Y] := RGB(Colors[I mod 3][0],
          Colors[I mod 3][1], Colors[I mod 3][2]);
    end;
end;


procedure TTestGIFFrames.Write(const aDelays: array of Word;
  aLoopCount: Word);

var
  lWriter: TFPWriterGIF;

begin
  lWriter := TFPWriterGIF.Create;
  try
    lWriter.LoopCount := aLoopCount;
    FStream.Clear;
    lWriter.ImagesWrite(FStream, FFrames, aDelays);
  finally
    lWriter.Free;
  end;
end;


procedure TTestGIFFrames.ReadBack;

begin
  FStream.Position := 0;
  FReader.LoadFromStream(FStream);
end;


procedure TTestGIFFrames.GiveImage(Sender: TFPReaderGif;
  var NewImage: TFPCustomImage);

begin
  NewImage := TFPMemoryImage.Create(0, 0);
  Inc(FMade);
end;


function TTestGIFFrames.ColorAt(aFrame, aX, aY: Integer): String;

begin
  AssertTrue(Format('the read holds a frame %d', [aFrame]),
    aFrame < FReader.ImageCount);
  Result := ColorText(FReader.Images[aFrame].Img.Colors[aX, aY]);
end;


procedure TTestGIFFrames.TestEveryFrameIsRead;

begin
  BuildFrames(3, 8, 6);
  Write([10, 20, 30], 0);
  ReadBack;
  AssertEquals('the three frames written are the three read', 3,
    FReader.ImageCount);
end;


procedure TTestGIFFrames.TestEveryFrameHasItsOwnPicture;

begin
  BuildFrames(3, 8, 6);
  Write([10, 20, 30], 0);
  ReadBack;
  AssertEquals('the first frame', '255,0,0,255', ColorAt(0, 0, 0));
  AssertEquals('the second', '0,255,0,255', ColorAt(1, 4, 3));
  AssertEquals('the third', '0,0,255,255', ColorAt(2, 7, 5));
end;


procedure TTestGIFFrames.TestTheDelaysAreRead;

begin
  BuildFrames(3, 8, 6);
  Write([10, 20, 30], 0);
  ReadBack;
  AssertEquals('the delay of the first frame, in hundredths', 10,
    FReader.Images[0].Delay);
  AssertEquals('of the second', 20, FReader.Images[1].Delay);
  AssertEquals('and of the third', 30, FReader.Images[2].Delay);
end;


procedure TTestGIFFrames.TestHowOftenToPlayIsRead;

begin
  BuildFrames(2, 8, 6);
  Write([10, 10], 7);
  ReadBack;
  AssertEquals('the count of the application extension', 7,
    FReader.LoopCount);
end;


procedure TTestGIFFrames.TestNothingSaidAboutPlayingIsNought;

begin
  BuildFrames(1, 8, 6);
  Write([10], 0);
  ReadBack;
  AssertEquals('one image holds no extension that says how often to play '
    + 'it', 0, FReader.LoopCount);
end;


procedure TTestGIFFrames.TestTheDisposalOfAFrameIsRead;

begin
  BuildFrames(2, 8, 6);
  Write([10, 10], 0);
  ReadBack;
  AssertTrue('a frame of opaque pixels is left where it is',
    FReader.Images[0].Disposal = gdKeep);
end;


procedure TTestGIFFrames.TestAFrameIsTheSizeOfTheScreen;

begin
  BuildFrames(2, 9, 5);
  Write([10, 10], 0);
  ReadBack;
  AssertEquals('the screen of the file', 9, FReader.ScreenWidth);
  AssertEquals('and of the frame read', 9, FReader.Images[1].Img.Width);
  AssertEquals('as tall as the screen too', 5,
    FReader.Images[1].Img.Height);
end;


procedure TTestGIFFrames.TestASmallerFrameIsLaidOverTheOneBefore;

var
  lSmall: TFPMemoryImage;
  X, Y: Integer;

begin
  BuildFrames(1, 10, 8);
  lSmall := TFPMemoryImage.Create(4, 4);
  for Y := 0 to 3 do
    for X := 0 to 3 do
      lSmall.Colors[X, Y] := RGB(0, 0, 255);
  SetLength(FFrames, 2);
  FFrames[1] := lSmall;
  Write([10, 10], 0);
  ReadBack;
  AssertEquals('the second frame covers the corner it was written at',
    '0,0,255,255', ColorAt(1, 1, 1));
  AssertEquals('and the first frame shows through where it does not reach',
    '255,0,0,255', ColorAt(1, 9, 7));
end;


procedure TTestGIFFrames.TestAHoleInAFrameShowsWhatTheDisposalLeaves;

var
  X, Y: Integer;
  lColor: TFPColor;

begin
  BuildFrames(2, 8, 6);
  lColor := RGB(0, 0, 0);
  lColor.Alpha := alphaTransparent;
  for Y := 0 to 2 do
    for X := 0 to 3 do
      FFrames[1].Colors[X, Y] := lColor;
  Write([10, 10], 0);
  ReadBack;
  AssertTrue('a frame of the file has transparent pixels, so what is '
    + 'under a frame is taken away before the next is drawn',
    FReader.Images[0].Disposal = gdBackground);
  AssertEquals('so the hole of the second frame shows nothing at all',
    '0,0,0,0', ColorAt(1, 0, 0));
  AssertEquals('and the rest of it is the colour it was written with',
    '0,255,0,255', ColorAt(1, 7, 5));
end;


procedure TTestGIFFrames.TestTheReaderOwnsTheImagesItMakes;

begin
  BuildFrames(2, 8, 6);
  Write([10, 10], 0);
  ReadBack;
  AssertTrue('without a handler to give it one, the reader makes the image '
    + 'of a frame and frees it with the frame',
    FReader.Images[0].OwnsImage);
end;


procedure TTestGIFFrames.TestImagesGivenToItAreNotOwnedByIt;

var
  I: Integer;
  lImages: array of TFPCustomImage;

begin
  BuildFrames(2, 8, 6);
  Write([10, 10], 0);
  FMade := 0;
  FReader.OnCreateImage := @GiveImage;
  ReadBack;
  AssertEquals('the handler was asked for an image for each frame', 2,
    FMade);
  AssertFalse('and what it gave is not the readers to free',
    FReader.Images[0].OwnsImage);
  AssertEquals('the frames hold what it gave', '0,255,0,255',
    ColorAt(1, 0, 0));
  SetLength(lImages, FReader.ImageCount);
  for I := 0 to FReader.ImageCount - 1 do
    lImages[I] := FReader.Images[I].Img;
  FReader.Clear;
  for I := 0 to High(lImages) do
    begin
    AssertEquals('an image of its own stands after the reader forgot it',
      8, lImages[I].Width);
    lImages[I].Free;
    end;
end;


procedure TTestGIFFrames.TestClearForgetsTheFramesRead;

begin
  BuildFrames(2, 8, 6);
  Write([10, 10], 0);
  ReadBack;
  FReader.Clear;
  AssertEquals('nothing is left of the read', 0, FReader.ImageCount);
end;


procedure TTestGIFFrames.TestReadingTwiceForgetsTheFirstRead;

begin
  BuildFrames(3, 8, 6);
  Write([10, 10, 10], 0);
  ReadBack;
  BuildFrames(2, 8, 6);
  Write([10, 10], 0);
  ReadBack;
  AssertEquals('the frames of the second read are all that is held', 2,
    FReader.ImageCount);
end;


procedure TTestGIFFrames.TestWithoutCompositingAFrameIsWhatTheFileHolds;

var
  lSmall: TFPMemoryImage;
  X, Y: Integer;

begin
  BuildFrames(1, 10, 8);
  lSmall := TFPMemoryImage.Create(4, 4);
  for Y := 0 to 3 do
    for X := 0 to 3 do
      lSmall.Colors[X, Y] := RGB(0, 0, 255);
  SetLength(FFrames, 2);
  FFrames[1] := lSmall;
  Write([10, 10], 0);
  FReader.Composite := False;
  ReadBack;
  AssertEquals('the second frame is the picture the file holds, four wide',
    4, FReader.Images[1].Img.Width);
  AssertEquals('and four tall', 4, FReader.Images[1].Img.Height);
  AssertEquals('the whole of it is the colour it was written with',
    '0,0,255,255', ColorAt(1, 3, 3));
end;


{ TTestGIFSingleImage }

procedure TTestGIFSingleImage.SetUp;

begin
  inherited SetUp;
  FReader := TFPReaderGif.Create;
  FStream := TMemoryStream.Create;
  FImage := TFPMemoryImage.Create(0, 0);
end;


procedure TTestGIFSingleImage.TearDown;

begin
  FreeAndNil(FImage);
  FreeAndNil(FReader);
  FreeAndNil(FStream);
  inherited TearDown;
end;


procedure TTestGIFSingleImage.BuildPlacedFrame(aScreenWidth, aScreenHeight,
  aLeft, aTop: Integer);

const
  { Two pixels by two, of the four colours of the table: a clear, four
    literals and an end, packed from the low bit of each byte up. The
    third literal fills the code table to the width it starts at, so the
    last two codes are four bits wide where the first four are three. }
  Pixels: array[0..2] of Byte = ($44, $34, $05);

var
  lText: String;

begin
  FStream.Clear;
  lText := 'GIF89a';
  FStream.WriteBuffer(lText[1], 6);
  FStream.WriteByte(aScreenWidth and $FF);
  FStream.WriteByte((aScreenWidth shr 8) and $FF);
  FStream.WriteByte(aScreenHeight and $FF);
  FStream.WriteByte((aScreenHeight shr 8) and $FF);
  // A global table of four colours, and no background or aspect ratio.
  FStream.WriteByte($81);
  FStream.WriteByte(0);
  FStream.WriteByte(0);
  FStream.WriteByte(255); FStream.WriteByte(0); FStream.WriteByte(0);
  FStream.WriteByte(0); FStream.WriteByte(255); FStream.WriteByte(0);
  FStream.WriteByte(0); FStream.WriteByte(0); FStream.WriteByte(255);
  FStream.WriteByte(255); FStream.WriteByte(255); FStream.WriteByte(0);
  // The descriptor of the one frame, at the place asked for.
  FStream.WriteByte($2C);
  FStream.WriteByte(aLeft and $FF);
  FStream.WriteByte((aLeft shr 8) and $FF);
  FStream.WriteByte(aTop and $FF);
  FStream.WriteByte((aTop shr 8) and $FF);
  FStream.WriteByte(2); FStream.WriteByte(0);
  FStream.WriteByte(2); FStream.WriteByte(0);
  FStream.WriteByte(0);
  FStream.WriteByte(2);
  FStream.WriteByte(Length(Pixels));
  FStream.WriteBuffer(Pixels[0], Length(Pixels));
  FStream.WriteByte(0);
  FStream.WriteByte($3B);
  FStream.Position := 0;
end;


procedure TTestGIFSingleImage.BuildRaw(const aText: String);

begin
  FStream.Clear;
  if aText <> '' then
    FStream.WriteBuffer(aText[1], Length(aText));
  FStream.Position := 0;
end;


procedure TTestGIFSingleImage.LoadDirectly;

begin
  FReader.LoadFromStream(FStream);
end;


procedure TTestGIFSingleImage.TestLoadingAnEmptyStreamIsRefused;

begin
  BuildRaw('');
  AssertRaises('An empty stream is refused', FPImageException, @LoadDirectly);
end;


procedure TTestGIFSingleImage.TestLoadingATruncatedHeaderIsRefused;

begin
  BuildRaw('GIF89a');
  AssertRaises('A header that ends after the signature is refused', FPImageException, @LoadDirectly);
end;


procedure TTestGIFSingleImage.TestLoadingAWrongSignatureIsRefused;

begin
  BuildPlacedFrame(2, 2, 0, 0);
  FStream.WriteBuffer(AnsiString('XYZ')[1], 3);
  FStream.Position := 0;
  AssertRaises('A file without the GIF signature is refused', FPImageException, @LoadDirectly);
end;


procedure TTestGIFSingleImage.TestLoadingAShortStreamAfterAGoodOneIsRefused;

begin
  BuildPlacedFrame(4, 3, 0, 0);
  LoadDirectly;
  AssertEquals('The good file is read', 1, FReader.ImageCount);
  BuildRaw('XYZ');
  AssertRaises('A short stream after a good one is refused', FPImageException, @LoadDirectly);
end;


procedure TTestGIFSingleImage.TestClearForgetsTheScreenSize;

begin
  BuildPlacedFrame(4, 3, 0, 0);
  LoadDirectly;
  AssertEquals('Screen width read', 4, FReader.ScreenWidth);
  FReader.Clear;
  AssertEquals('Screen width after Clear', 0, FReader.ScreenWidth);
  AssertEquals('Screen height after Clear', 0, FReader.ScreenHeight);
end;


procedure TTestGIFSingleImage.TestOneImageStillReadsIntoTheImageGiven;

var
  lWriter: TFPWriterGIF;
  lSource: TFPMemoryImage;
  X, Y: Integer;

begin
  lSource := TFPMemoryImage.Create(5, 4);
  try
    for Y := 0 to 3 do
      for X := 0 to 4 do
        lSource.Colors[X, Y] := RGB(10, 20, 30);
    lWriter := TFPWriterGIF.Create;
    try
      lWriter.ImageWrite(FStream, lSource);
    finally
      lWriter.Free;
    end;
  finally
    lSource.Free;
  end;
  FStream.Position := 0;
  FImage.LoadFromStream(FStream, FReader);
  AssertEquals('the width of the image the caller gave', 5, FImage.Width);
  AssertEquals('its height', 4, FImage.Height);
  AssertEquals('and the colour read into it', '10,20,30,255',
    ColorText(FImage.Colors[2, 2]));
end;


procedure TTestGIFSingleImage.TestTheFrameOfASingleImageIsThereToBeRead;

begin
  BuildPlacedFrame(2, 2, 0, 0);
  FImage.LoadFromStream(FStream, FReader);
  AssertEquals('reading one image leaves its frame to be looked at', 1,
    FReader.ImageCount);
  AssertTrue('and the frame holds the image the caller gave',
    FReader.Images[0].Img = FImage);
end;


procedure TTestGIFSingleImage.TestAPlacedFrameIsReadOntoTheScreen;

begin
  BuildPlacedFrame(6, 5, 3, 2);
  FImage.LoadFromStream(FStream, FReader);
  AssertEquals('the image is as wide as the screen of the file', 6,
    FImage.Width);
  AssertEquals('and as tall', 5, FImage.Height);
  AssertEquals('the first pixel of the frame is at the place the file '
    + 'gives it', '255,0,0,255', ColorText(FImage.Colors[3, 2]));
  AssertEquals('the last of it, a pixel along and a pixel down',
    '255,255,0,255', ColorText(FImage.Colors[4, 3]));
  AssertEquals('and the screen around it is nothing at all', '0,0,0,0',
    ColorText(FImage.Colors[0, 0]));
end;


procedure TTestGIFSingleImage.TestAPlacedFrameWithoutCompositingKeepsItsOwnSize;

begin
  BuildPlacedFrame(6, 5, 3, 2);
  FReader.Composite := False;
  FImage.LoadFromStream(FStream, FReader);
  AssertEquals('the image is the two pixels the frame holds', 2,
    FImage.Width);
  AssertEquals('and two tall', 2, FImage.Height);
  AssertEquals('drawn from its own corner', '255,0,0,255',
    ColorText(FImage.Colors[0, 0]));
  AssertEquals('the place of it on the screen is the frames to tell', 3,
    FReader.Images[0].Left);
  AssertEquals('and down', 2, FReader.Images[0].Top);
end;


procedure TTestGIFSingleImage.TestAScreenTooLargeIsRefused;

const
  cSizes: array[0..1, 0..1] of Integer = ((65535, 65535), (16385, 16384));

var
  I: Integer;
  lMessage: String;

begin
  for I := 0 to High(cSizes) do
    begin
    BuildPlacedFrame(cSizes[I, 0], cSizes[I, 1], 0, 0);
    lMessage := '';
    try
      FImage.LoadFromStream(FStream, FReader);
    except
      on E: Exception do
        lMessage := E.Message;
    end;
    AssertEquals(Format('a screen of %d by %d', [cSizes[I, 0], cSizes[I, 1]]),
      'GIF screen too large (>268435456)', lMessage);
    end;
end;


procedure TTestGIFSingleImage.TestAScreenTooLargeWithoutCompositingIsNotMade;

begin
  BuildPlacedFrame(65535, 65535, 0, 0);
  FReader.Composite := False;
  FImage.LoadFromStream(FStream, FReader);
  AssertEquals('the image is the two pixels the frame holds', 2,
    FImage.Width);
  AssertEquals('and two tall', 2, FImage.Height);
end;


{ TTestGIFLZWData }

procedure TTestGIFLZWData.SetUp;

begin
  inherited SetUp;
  FReader := TFPReaderGif.Create;
  FStream := TMemoryStream.Create;
  FImage := TFPMemoryImage.Create(0, 0);
  FData := nil;
  FBits := 0;
  FBitCount := 0;
end;


procedure TTestGIFLZWData.TearDown;

begin
  FreeAndNil(FImage);
  FreeAndNil(FReader);
  FreeAndNil(FStream);
  inherited TearDown;
end;


procedure TTestGIFLZWData.AddCode(aCode: Cardinal; aSize: Integer);

begin
  FBits := FBits or (aCode shl FBitCount);
  Inc(FBitCount, aSize);
  while FBitCount >= 8 do
    begin
    SetLength(FData, Length(FData) + 1);
    FData[High(FData)] := FBits and $FF;
    FBits := FBits shr 8;
    Dec(FBitCount, 8);
    end;
end;


procedure TTestGIFLZWData.BuildFrame(aWidth, aHeight: Integer;
  aMinCodeSize: Byte);

var
  lText: String;
  lPos, lCount: Integer;

begin
  if FBitCount > 0 then
    AddCode(0, 8 - FBitCount);
  FStream.Clear;
  lText := 'GIF89a';
  FStream.WriteBuffer(lText[1], 6);
  FStream.WriteWord(NtoLE(Word(aWidth)));
  FStream.WriteWord(NtoLE(Word(aHeight)));
  FStream.WriteByte($81);
  FStream.WriteByte(0);
  FStream.WriteByte(0);
  FStream.WriteByte(255); FStream.WriteByte(0); FStream.WriteByte(0);
  FStream.WriteByte(0); FStream.WriteByte(255); FStream.WriteByte(0);
  FStream.WriteByte(0); FStream.WriteByte(0); FStream.WriteByte(255);
  FStream.WriteByte(255); FStream.WriteByte(255); FStream.WriteByte(0);
  FStream.WriteByte($2C);
  FStream.WriteWord(0);
  FStream.WriteWord(0);
  FStream.WriteWord(NtoLE(Word(aWidth)));
  FStream.WriteWord(NtoLE(Word(aHeight)));
  FStream.WriteByte(0);
  FStream.WriteByte(aMinCodeSize);
  lPos := 0;
  while lPos < Length(FData) do
    begin
    lCount := Length(FData) - lPos;
    if lCount > 255 then
      lCount := 255;
    FStream.WriteByte(lCount);
    FStream.WriteBuffer(FData[lPos], lCount);
    Inc(lPos, lCount);
    end;
  FStream.WriteByte(0);
  FStream.WriteByte($3B);
  FStream.Position := 0;
end;


function TTestGIFLZWData.ReadFrame: String;

begin
  Result := '';
  try
    FImage.LoadFromStream(FStream, FReader);
  except
    on E: Exception do
      Result := E.Message;
  end;
end;


function TTestGIFLZWData.ColorAt(aX, aY: Integer): String;

begin
  Result := ColorText(FImage.Colors[aX, aY]);
end;


procedure TTestGIFLZWData.TestACodeNotInTheTableEndsTheData;

begin
  FData := [$B7, $01];
  BuildFrame(1, 1, 2);
  AssertEquals('the frame is read', '', ReadFrame);
  AssertEquals('of one pixel', 1, FImage.Width);
  AssertEquals('which nothing was decoded into', Red, ColorAt(0, 0));
end;


procedure TTestGIFLZWData.TestAFirstCodeNotInTheTableEndsTheData;

begin
  AddCode(4, 3);
  AddCode(2, 3);
  AddCode(4, 3);
  AddCode(6, 3);
  AddCode(1, 3);
  BuildFrame(3, 1, 2);
  AssertEquals('the frame is read', '', ReadFrame);
  AssertEquals('the pixel before the clear code', Blue, ColorAt(0, 0));
  AssertEquals('nothing is decoded from the code after it', Red, ColorAt(1, 0));
  AssertEquals('nor from the codes after that', Red, ColorAt(2, 0));
end;


procedure TTestGIFLZWData.TestPixelsPastTheFrameAreDropped;

begin
  // Clear, 1, then codes 6 to 9 that each make one pixel more than the one before: 15 pixels
  AddCode(4, 3);
  AddCode(1, 3);
  AddCode(6, 3);
  AddCode(7, 3);
  AddCode(8, 4);
  AddCode(9, 4);
  AddCode(5, 4);
  BuildFrame(2, 1, 2);
  AssertEquals('the frame is read', '', ReadFrame);
  AssertEquals('the first pixel', Green, ColorAt(0, 0));
  AssertEquals('the second', Green, ColorAt(1, 0));
end;


procedure TTestGIFLZWData.TestNothingIsReadAfterTheEnd;

var
  I: Integer;

begin
  AddCode(4, 3);
  AddCode(3, 3);
  AddCode(5, 3);
  for I := 1 to 4 do
    AddCode(2, 3);
  BuildFrame(3, 1, 2);
  AssertEquals('the frame is read', '', ReadFrame);
  AssertEquals('the pixel before the end', Yellow, ColorAt(0, 0));
  AssertEquals('the codes after the end are not read', Red, ColorAt(1, 0));
  AssertEquals('none of them', Red, ColorAt(2, 0));
end;


procedure TTestGIFLZWData.TestAFullCodeTableStaysAsItIs;

const
  cLiterals = 4091;
  cRepeats = 3;
  cColors: array[0..3] of String = (Red, Green, Blue, Yellow);

var
  I, lSize: Integer;
  lFree, lMask: Cardinal;

begin
  // Literals i mod 4 fill codes 6..4095; code 4095 is then literal 4089 followed by literal 4090
  lSize := 3;
  lFree := 6;
  lMask := 7;
  AddCode(4, lSize);
  for I := 0 to cLiterals - 1 do
    begin
    AddCode(I mod 4, lSize);
    if (I > 0) and (lFree < 4096) then
      begin
      if (lFree = lMask) and (lSize < 12) then
        begin
        Inc(lSize);
        lMask := (1 shl lSize) - 1;
        end;
      Inc(lFree);
      end;
    end;
  AssertEquals('the literals fill the table', 4096, lFree);
  for I := 1 to cRepeats do
    AddCode(4095, lSize);
  AddCode(5, lSize);
  BuildFrame(cLiterals + 2 * cRepeats, 1, 2);
  AssertEquals('the frame is read', '', ReadFrame);
  AssertEquals('the last literal', cColors[(cLiterals - 1) mod 4],
    ColorAt(cLiterals - 1, 0));
  for I := 0 to cRepeats - 1 do
    begin
    AssertEquals(Format('code 4095 number %d, first pixel', [I + 1]),
      cColors[(cLiterals - 2) mod 4], ColorAt(cLiterals + 2 * I, 0));
    AssertEquals(Format('code 4095 number %d, second pixel', [I + 1]),
      cColors[(cLiterals - 1) mod 4], ColorAt(cLiterals + 2 * I + 1, 0));
    end;
end;


procedure TTestGIFLZWData.TestAWrongCodeSizeIsRefused;

const
  cSizes: array[0..4] of Byte = (0, 1, 12, 13, 200);

var
  I: Integer;

begin
  for I := 0 to High(cSizes) do
    begin
    FData := [$FF, $FF, $FF];
    FBitCount := 0;
    BuildFrame(1, 1, cSizes[I]);
    AssertEquals(Format('LZW code size %d', [cSizes[I]]),
      Format('Invalid GIF LZW code size %d', [cSizes[I]]), ReadFrame);
    end;
end;


procedure TTestGIFLZWData.TestAnEndRightAfterTheClearLeavesTheFirstColour;

var
  X, Y: Integer;

begin
  AddCode(4, 3);
  AddCode(5, 3);
  BuildFrame(4, 4, 2);
  AssertEquals('the frame is read', '', ReadFrame);
  for Y := 0 to 3 do
    for X := 0 to 3 do
      AssertEquals(Format('pixel %d,%d has the first colour', [X, Y]), Red, ColorAt(X, Y));
end;


procedure TTestGIFLZWData.TestDataTooShortForTheSizeIsRefused;

const
  cMessage = 'GIF image data too short for its size';

begin
  // Clear, 0, end: 2 bytes of 3-bit codes, at most 5 codes of 4096 pixels
  FData := [$44, $01];
  BuildFrame(20480, 1, 2);
  AssertEquals('a frame of as many pixels as 5 codes can make is read', '', ReadFrame);
  BuildFrame(20481, 1, 2);
  AssertEquals('a frame of one pixel more is refused', cMessage, ReadFrame);
  BuildFrame(16383, 16383, 2);
  AssertEquals('a frame of 16383 by 16383 is refused', cMessage, ReadFrame);
end;


procedure TTestGIFLZWData.TestATruncatedExtensionEndsTheFile;

const
  cHeader: array[0..23] of Byte = (
    $47, $49, $46, $38, $39, $61, $01, $00, $01, $00, $81, $00, $00,
    $FF, $00, $00, $00, $FF, $00, $00, $00, $FF, $FF, $FF);
  cBlockInside: array[0..10] of Byte = (
    $00, $21, $FE, $08, $70, $61, $72, $74, $69, $61, $6C);
  cSizeOnly: array[0..4] of Byte = ($00, $21, $FE, $40, $41);

begin
  FStream.WriteBuffer(cHeader, SizeOf(cHeader));
  FStream.WriteBuffer(cBlockInside, SizeOf(cBlockInside));
  FStream.Position := 0;
  AssertEquals('a file ending inside a comment block is read', '', ReadFrame);
  AssertEquals('without a frame', 0, FImage.Width);
  FStream.Clear;
  FStream.WriteBuffer(cHeader, SizeOf(cHeader));
  FStream.WriteBuffer(cSizeOnly, SizeOf(cSizeOnly));
  FStream.Position := 0;
  AssertEquals('a file ending after the size of a comment block is read', '', ReadFrame);
  AssertEquals('without a frame either', 0, FImage.Width);
end;


initialization
  RegisterTest('gifread', TTestGIFFrames);
  RegisterTest('gifread', TTestGIFSingleImage);
  RegisterTest('gifread', TTestGIFLZWData);
end.
