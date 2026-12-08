{ %norun }
{ Tests for TCompressionStream and TDecompressionStream of unit zstream }
unit TCZStream;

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
  end;

implementation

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


initialization
  RegisterTest(TTestZStream);
end.
