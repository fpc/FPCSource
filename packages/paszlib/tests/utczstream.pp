{ Tests for TCompressionStream and TDecompressionStream of unit zstream }
unit UTCZStream;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, zstream;

type

  { TTestZStream }

  TTestZStream = class(TTestCase)
  published
    // Reads part of a decompressed stream and checks the position and the data.
    procedure TestPositionAfterPartialRead;
    // Seeks in a decompressed stream, backwards to the start and past the end.
    procedure TestSeek;
    // Seeks back to the start after a part and after all of the data, with and without bytes behind the compressed data.
    procedure TestSeekBack;
    // Seeks back when the source cannot seek: nothing changes, and the next try works.
    procedure TestSeekBackRefused;
    // Reads at the end of the data: the source is not read again.
    procedure TestReadAtEnd;
    // Seeks in a TGZipDecompressionStream, which is possible forward only.
    procedure TestGZipSeek;
  end;

implementation

type

  { TCountingStream }

  TCountingStream = class(TMemoryStream)
    Reads: Integer;
    SeekMode: (smSeek, smRaise, smFail);
    function Read(var Buffer; Count: LongInt): LongInt; override;
    function Seek(const Offset: Int64; Origin: TSeekOrigin): Int64; override;
  end;

function TCountingStream.Read(var Buffer; Count: LongInt): LongInt;

begin
  Inc(Reads);
  Result:=inherited Read(Buffer,Count);
end;


function TCountingStream.Seek(const Offset: Int64; Origin: TSeekOrigin): Int64;

begin
  if SeekMode=smRaise then
    raise EStreamError.Create('Seek refused');
  if SeekMode=smFail then
    Result:=-1
  else
    Result:=inherited Seek(Offset,Origin);
end;


{ Compresses aData to aStream, adds aBehind other bytes, and goes back to the start. }
procedure MakeCompressed(aStream: TStream; aLevel: TCompressionLevel; const aData: TBytes; aBehind: Integer);

var
  lEncoder: TCompressionStream;

begin
  lEncoder:=TCompressionStream.Create(aLevel,aStream);
  try
    lEncoder.WriteBuffer(aData[0],Length(aData));
  finally
    lEncoder.Free;
  end;
  while aBehind>0 do
  begin
    aStream.WriteByte($55);
    Dec(aBehind);
  end;
  aStream.Position:=0;
end;


procedure TTestZStream.TestPositionAfterPartialRead;

const
  cText = 'test me test me I hope this is compressible test me compressible is test me';

var
  lCompressed: TMemoryStream;
  lEncoder: TCompressionStream;
  lDecoder: TDecompressionStream;
  lText, lBuffer: AnsiString;

begin
  lText:=cText;
  lBuffer:='';
  lDecoder:=nil;
  lCompressed:=TMemoryStream.Create;
  try
    lEncoder:=TCompressionStream.Create(clMax,lCompressed);
    try
      lEncoder.WriteBuffer(lText[1],Length(lText));
    finally
      lEncoder.Free;
    end;
    lCompressed.Position:=0;
    lDecoder:=TDecompressionStream.Create(lCompressed);
    SetLength(lBuffer,10);
    AssertEquals('Bytes read',10,lDecoder.Read(lBuffer[1],10));
    AssertEquals('Position',10,lDecoder.Position);
    AssertEquals('Data',Copy(lText,1,10),lBuffer);
  finally
    lDecoder.Free;
    lCompressed.Free;
  end;
end;


procedure TTestZStream.TestSeek;

const
  cValue: UInt32 = $123456;

var
  lCompressed: TMemoryStream;
  lEncoder: TCompressionStream;
  lDecoder: TDecompressionStream;
  lRaised: Boolean;

begin
  lDecoder:=nil;
  lCompressed:=TMemoryStream.Create;
  try
    lEncoder:=TCompressionStream.Create(clMax,lCompressed);
    try
      lEncoder.WriteDWord(cValue);
    finally
      lEncoder.Free;
    end;
    lCompressed.Position:=0;
    lDecoder:=TDecompressionStream.Create(lCompressed);
    AssertEquals('First read',cValue,lDecoder.ReadDWord);
    AssertEquals('Position after first read',SizeOf(cValue),lDecoder.Position);
    lDecoder.Seek(0,soFromBeginning);
    AssertEquals('Position after seek to start',0,lDecoder.Position);
    AssertEquals('Read after seek to start',cValue,lDecoder.ReadDWord);
    lDecoder.Seek(-SizeOf(cValue),soFromCurrent);
    AssertEquals('Position after seek back',0,lDecoder.Position);
    AssertEquals('Read after seek back',cValue,lDecoder.ReadDWord);
    lDecoder.Seek(0,soFromBeginning);
    lRaised:=False;
    try
      lDecoder.Seek(-SizeOf(cValue),soFromCurrent);
    except
      on EDecompressionError do
        lRaised:=True;
    end;
    AssertTrue('Seek before the start raises EDecompressionError',lRaised);
    lDecoder.Seek(SizeOf(cValue),soFromBeginning);
    AssertEquals('Position after seek forward',SizeOf(cValue),lDecoder.Position);
    lRaised:=False;
    try
      lDecoder.Seek(40,soFromBeginning);
    except
      on EDecompressionError do
        lRaised:=True;
    end;
    AssertTrue('Seek past the end raises EDecompressionError',lRaised);
  finally
    lDecoder.Free;
    lCompressed.Free;
  end;
end;


procedure TTestZStream.TestSeekBack;

  procedure Check(aSize, aBehind, aFirst: Integer);

  var
    lCompressed: TMemoryStream;
    lDecoder: TDecompressionStream;
    lData, lRead: TBytes;
    lName, lResult: string;
    i: Integer;

  begin
    lName:=Format('%d bytes, %d behind, back after %d',[aSize,aBehind,aFirst]);
    lData:=nil;
    SetLength(lData,aSize);
    for i:=0 to aSize-1 do
      lData[i]:=(i*7) and $FF;
    lRead:=nil;
    SetLength(lRead,aSize+1);
    lDecoder:=nil;
    lCompressed:=TMemoryStream.Create;
    try
      // Not compressed, so that a large size needs more than one buffer.
      MakeCompressed(lCompressed,clNone,lData,aBehind);
      lDecoder:=TDecompressionStream.Create(lCompressed);
      lDecoder.Read(lRead[0],aFirst);
      lDecoder.Position:=0;
      lResult:='';
      try
        AssertEquals(lName+': bytes read again',aSize,lDecoder.Read(lRead[0],aSize+1));
      except
        on E: EDecompressionError do
          lResult:=E.Message;
      end;
      AssertEquals(lName,'',lResult);
      AssertTrue(lName+': data',CompareMem(@lData[0],@lRead[0],aSize));
    finally
      lDecoder.Free;
      lCompressed.Free;
    end;
  end;

begin
  Check(1000,0,1001);
  Check(1000,0,1000);
  Check(1000,0,100);
  Check(1000,7,1001);
  Check(1000,7,1000);
  Check(1000,7,100);
  Check(100000,0,60000);
  Check(100000,30000,60000);
  Check(100000,30000,100001);
end;


procedure TTestZStream.TestSeekBackRefused;

var
  lCompressed: TCountingStream;
  lDecoder: TDecompressionStream;
  lData, lRead: TBytes;
  lRate: Single;

  procedure CheckRefused(const aName, aClassName: string);

  var
    lResult: string;

  begin
    lResult:='';
    try
      lDecoder.Position:=0;
    except
      on E: Exception do
        lResult:=E.ClassName;
    end;
    AssertEquals(aName,aClassName,UpperCase(lResult));
    AssertEquals(aName+': position',1000,lDecoder.Position);
    AssertEquals(aName+': compression rate',lRate,lDecoder.get_compressionrate,0);
  end;

begin
  lData:=nil;
  SetLength(lData,1000);
  FillChar(lData[0],1000,65);
  lRead:=nil;
  SetLength(lRead,1001);
  lDecoder:=nil;
  lCompressed:=TCountingStream.Create;
  try
    MakeCompressed(lCompressed,clDefault,lData,7);
    lDecoder:=TDecompressionStream.Create(lCompressed);
    AssertEquals('Bytes read',1000,lDecoder.Read(lRead[0],1001));
    lRate:=lDecoder.get_compressionrate;
    lCompressed.SeekMode:=smRaise;
    CheckRefused('A source that raises','ESTREAMERROR');
    lCompressed.SeekMode:=smFail;
    CheckRefused('A source that returns -1','EDECOMPRESSIONERROR');
    lCompressed.SeekMode:=smSeek;
    lDecoder.Position:=0;
    AssertEquals('Bytes read again',1000,lDecoder.Read(lRead[0],1001));
  finally
    lDecoder.Free;
    lCompressed.Free;
  end;
end;


procedure TTestZStream.TestReadAtEnd;

var
  lCompressed: TCountingStream;
  lDecoder: TDecompressionStream;
  lData, lRead: TBytes;
  lReads: Integer;
  lRate: Single;

begin
  lData:=nil;
  SetLength(lData,1000);
  FillChar(lData[0],1000,65);
  lRead:=nil;
  SetLength(lRead,1001);
  lDecoder:=nil;
  lCompressed:=TCountingStream.Create;
  try
    MakeCompressed(lCompressed,clDefault,lData,0);
    lCompressed.Reads:=0;
    lDecoder:=TDecompressionStream.Create(lCompressed);
    AssertEquals('Bytes read',1000,lDecoder.Read(lRead[0],1001));
    lReads:=lCompressed.Reads;
    AssertEquals('Bytes read at the end',0,lDecoder.Read(lRead[0],1));
    AssertEquals('Reads of the source at the end',lReads,lCompressed.Reads);
  finally
    lDecoder.Free;
    lCompressed.Free;
  end;
  lDecoder:=nil;
  lCompressed:=TCountingStream.Create;
  try
    MakeCompressed(lCompressed,clDefault,lData,7);
    lDecoder:=TDecompressionStream.Create(lCompressed);
    AssertEquals('Bytes read, with bytes behind',1000,lDecoder.Read(lRead[0],1001));
    lRate:=lDecoder.get_compressionrate;
    AssertEquals('Bytes read at the end, with bytes behind',0,lDecoder.Read(lRead[0],1));
    AssertEquals('Compression rate',lRate,lDecoder.get_compressionrate,0);
  finally
    lDecoder.Free;
    lCompressed.Free;
  end;
end;


procedure TTestZStream.TestGZipSeek;

const
  cText = 'test me test me';

var
  lCompressed, lCopy: TMemoryStream;
  lEncoder: TGZipCompressionStream;
  lDecoder: TGZipDecompressionStream;
  lText: AnsiString;

  procedure CheckRefused(const aName: string; aOffset: Int64; aOrigin: TSeekOrigin; aPosition: Int64);

  var
    lRaised: Boolean;

  begin
    lRaised:=False;
    try
      lDecoder.Seek(aOffset,aOrigin);
    except
      on EStreamError do
        lRaised:=True;
    end;
    AssertTrue(aName+' raises EStreamError',lRaised);
    AssertEquals(aName+': position',aPosition,lDecoder.Position);
  end;

begin
  lText:=cText;
  lDecoder:=nil;
  lCopy:=nil;
  lCompressed:=TMemoryStream.Create;
  try
    lEncoder:=TGZipCompressionStream.Create(lCompressed);
    try
      lEncoder.WriteBuffer(lText[1],Length(lText));
    finally
      lEncoder.Free;
    end;
    lCompressed.Position:=0;
    lDecoder:=TGZipDecompressionStream.Create(lCompressed);
    AssertEquals('Position at the start',0,lDecoder.Position);
    AssertEquals('First byte',Ord('t'),lDecoder.ReadByte);
    AssertEquals('Position after one byte',1,lDecoder.Position);
    lDecoder.Position:=5;
    AssertEquals('Position after a seek forward',5,lDecoder.Position);
    CheckRefused('Back to the start',0,soBeginning,5);
    CheckRefused('One byte back',-1,soCurrent,5);
    CheckRefused('The end',0,soEnd,5);
    AssertEquals('Byte after a seek forward',Ord('m'),lDecoder.ReadByte);
    AssertEquals('Seek to the last position',Length(lText),lDecoder.Seek(Length(lText),soBeginning));
    CheckRefused('Behind the last position',1,soCurrent,Length(lText));
    FreeAndNil(lDecoder);
    lCompressed.Position:=0;
    lDecoder:=TGZipDecompressionStream.Create(lCompressed);
    lCopy:=TMemoryStream.Create;
    AssertEquals('Bytes copied',Length(lText),lCopy.CopyFrom(lDecoder,0));
    AssertTrue('Data copied',CompareMem(@lText[1],lCopy.Memory,Length(lText)));
  finally
    lCopy.Free;
    lDecoder.Free;
    lCompressed.Free;
  end;
end;


initialization
  RegisterTest(TTestZStream);
end.
