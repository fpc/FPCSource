{ Tests for the LZX decompressor of unit paslzx }
unit UTCPasLZX;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, fpcunit, testregistry, paslzx;

type

  { TBitWriter }

  // Writes bits most significant first into little endian 16-bit words, as LZX reads them.
  TBitWriter = record
    Buf: array[0..255] of Byte;
    BytePos: Integer;
    WordVal: Word;
    BitsUsed: Integer;
  end;

  { TTestLZX }

  TTestLZX = class(TTestCase)
  private
    FState: PLZXState;
    FOutput: array[0..4095] of Byte;
    // Decompresses an uncompressed block of 16 bytes 'A'..'P' with the repeated offsets aR0, aR1, aR2.
    function DecompressUncompressed(aR0, aR1, aR2: DWord): LongInt;
    // Decompresses a block of aBlockType with one match of 2 bytes at the repeated offset R0.
    function DecompressRepeatedMatch(aBlockType: Integer): LongInt;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestAValidUncompressedBlockIsRead;
    procedure TestAShortUncompressedHeaderIsRejected;
    procedure TestARepeatedOffsetBeyondTheWindowIsRejected;
    procedure TestAZeroRepeatedOffsetIsRejected;
    procedure TestARepeatedOffsetOfAVerbatimBlockIsCopied;
    procedure TestARepeatedOffsetOfAnAlignedBlockIsCopied;
  end;

implementation

const
  cWindowBits = 15;

// Writes the last partial word of aWriter.
procedure FlushBits(var aWriter: TBitWriter);

begin
  if aWriter.BitsUsed>0 then
    begin
    aWriter.Buf[aWriter.BytePos]:=Lo(aWriter.WordVal);
    aWriter.Buf[aWriter.BytePos+1]:=Hi(aWriter.WordVal);
    Inc(aWriter.BytePos,2);
    aWriter.WordVal:=0;
    aWriter.BitsUsed:=0;
    end;
end;


// Appends the aCount lowest bits of aValue to aWriter.
procedure PutBits(var aWriter: TBitWriter; aValue: Cardinal; aCount: Integer);

var
  I: Integer;

begin
  for I:=aCount-1 downto 0 do
    begin
    aWriter.WordVal:=aWriter.WordVal or (Word((aValue shr I) and 1) shl (15-aWriter.BitsUsed));
    Inc(aWriter.BitsUsed);
    if aWriter.BitsUsed=16 then
      FlushBits(aWriter);
    end;
end;


// Appends a pretree giving length 2 to the symbols in aSymbols.
procedure PutPreTree(var aWriter: TBitWriter; const aSymbols: array of Integer);

var
  I, J: Integer;
  lUsed: Boolean;

begin
  for I:=0 to 19 do
    begin
    lUsed:=False;
    for J:=0 to High(aSymbols) do
      if aSymbols[J]=I then
        lUsed:=True;
    if lUsed then
      PutBits(aWriter,2,4)
    else
      PutBits(aWriter,0,4);
    end;
end;


procedure TTestLZX.SetUp;

begin
  inherited SetUp;
  FillChar(FOutput,SizeOf(FOutput),0);
  FState:=LZXinit(cWindowBits);
end;


procedure TTestLZX.TearDown;

begin
  LZXteardown(FState);
  inherited TearDown;
end;


function TTestLZX.DecompressUncompressed(aR0, aR1, aR2: DWord): LongInt;

var
  lInput: array[0..31] of Byte;
  I: Integer;

begin
  FillChar(lInput,SizeOf(lInput),0);
  lInput[1]:=$30;
  lInput[3]:=$01;
  PDWord(@lInput[4])^:=NtoLE(aR0);
  PDWord(@lInput[8])^:=NtoLE(aR1);
  PDWord(@lInput[12])^:=NtoLE(aR2);
  for I:=0 to 15 do
    lInput[16+I]:=Ord('A')+I;
  Result:=LZXdecompress(FState,@lInput[0],@FOutput[0],SizeOf(lInput),16);
end;


function TTestLZX.DecompressRepeatedMatch(aBlockType: Integer): LongInt;

var
  lWriter: TBitWriter;
  I: Integer;

begin
  FillChar(lWriter,SizeOf(lWriter),0);
  PutBits(lWriter,aBlockType,3);
  PutBits(lWriter,2,24);
  if aBlockType=2 then
    for I:=0 to 7 do
      PutBits(lWriter,3,3);
  // First 256 main tree lengths: symbols 0 and 1 of length 2
  PutPreTree(lWriter,[0,1,18,19]);
  for I:=1 to 5 do
    begin
    PutBits(lWriter,2,2);
    PutBits(lWriter,31,5);
    end;
  PutBits(lWriter,0,2);
  // Remaining main tree lengths: the match symbol of slot 0, length 2
  PutPreTree(lWriter,[0,16,18,19]);
  PutBits(lWriter,1,2);
  PutBits(lWriter,1,2);
  for I:=1 to 4 do
    begin
    PutBits(lWriter,2,2);
    PutBits(lWriter,31,5);
    end;
  PutBits(lWriter,2,2);
  PutBits(lWriter,14,5);
  // Length tree
  PutPreTree(lWriter,[0,1,18,19]);
  for I:=1 to 4 do
    begin
    PutBits(lWriter,2,2);
    PutBits(lWriter,31,5);
    end;
  PutBits(lWriter,2,2);
  PutBits(lWriter,25,5);
  PutBits(lWriter,0,1);
  PutBits(lWriter,0,15);
  FlushBits(lWriter);
  Result:=LZXdecompress(FState,@lWriter.Buf[0],@FOutput[0],lWriter.BytePos,2);
end;


procedure TTestLZX.TestAValidUncompressedBlockIsRead;

begin
  AssertEquals('A valid uncompressed block is accepted',DECR_OK,DecompressUncompressed(1,1,1));
  AssertEquals('The first byte of the block','A',Chr(FOutput[0]));
  AssertEquals('The last byte of the block','P',Chr(FOutput[15]));
end;


procedure TTestLZX.TestAShortUncompressedHeaderIsRejected;

var
  lInput: array[0..63] of Byte;

begin
  FillChar(lInput,SizeOf(lInput),$41);
  lInput[0]:=0;
  lInput[1]:=$30;
  lInput[2]:=0;
  lInput[3]:=$01;
  AssertEquals('An uncompressed block header cut short is rejected',DECR_ILLEGALDATA,
    LZXdecompress(FState,@lInput[0],@FOutput[0],4,16));
end;


procedure TTestLZX.TestARepeatedOffsetBeyondTheWindowIsRejected;

begin
  AssertEquals('A repeated offset beyond the window is rejected',DECR_ILLEGALDATA,
    DecompressUncompressed($10000000,1,1));
end;


procedure TTestLZX.TestAZeroRepeatedOffsetIsRejected;

begin
  AssertEquals('A repeated offset of 0 is rejected',DECR_ILLEGALDATA,DecompressUncompressed(1,0,1));
end;


procedure TTestLZX.TestARepeatedOffsetOfAVerbatimBlockIsCopied;

begin
  AssertEquals('The uncompressed block is accepted',DECR_OK,DecompressUncompressed(16,1,1));
  AssertEquals('A verbatim block matching at R0 is accepted',DECR_OK,DecompressRepeatedMatch(1));
  AssertEquals('The first byte copied from 16 bytes back','A',Chr(FOutput[0]));
  AssertEquals('The second byte copied from 16 bytes back','B',Chr(FOutput[1]));
end;


procedure TTestLZX.TestARepeatedOffsetOfAnAlignedBlockIsCopied;

begin
  AssertEquals('The uncompressed block is accepted',DECR_OK,DecompressUncompressed(16,1,1));
  AssertEquals('An aligned block matching at R0 is accepted',DECR_OK,DecompressRepeatedMatch(2));
  AssertEquals('The first byte copied from 16 bytes back','A',Chr(FOutput[0]));
  AssertEquals('The second byte copied from 16 bytes back','B',Chr(FOutput[1]));
end;


initialization
  RegisterTest(TTestLZX);
end.
