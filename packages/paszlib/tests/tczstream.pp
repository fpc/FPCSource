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


initialization
  RegisterTest(TTestZStream);
end.
