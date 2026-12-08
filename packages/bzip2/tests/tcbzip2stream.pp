{ %norun }
{ Tests for TDecompressBzip2Stream of unit bzip2stream }
unit TCBzip2Stream;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, bzip2stream, md5;

type

  { TTestBzip2Stream }

  TTestBzip2Stream = class(TTestCase)
  published
    // Decompresses a bzip2 compressed text and compares its MD5 hash.
    procedure TestDecompress;
  end;

implementation

{$i bzip2data.inc}

const
  cExpectedHash = '4ab247ef61f1f9a6fec26493aab823cd';
  cBufferSize = $2000;

procedure TTestBzip2Stream.TestDecompress;

var
  lSource: TMemoryStream;
  lDecompress: TDecompressBzip2Stream;
  lOutput: TMemoryStream;
  lBuffer: array of Byte;
  lCount: Integer;

begin
  lDecompress:=nil;
  lOutput:=TMemoryStream.Create;
  lSource:=TMemoryStream.Create;
  try
    lSource.WriteBuffer(cCompressed,SizeOf(cCompressed));
    lSource.Position:=0;
    lDecompress:=TDecompressBzip2Stream.Create(lSource);
    SetLength(lBuffer,cBufferSize);
    repeat
      lCount:=lDecompress.Read(lBuffer[0],cBufferSize);
      if lCount>0 then
        lOutput.WriteBuffer(lBuffer[0],lCount);
    until lCount<cBufferSize;
    AssertEquals('MD5 of the decompressed text',cExpectedHash,MD5Print(MD5Buffer(lOutput.Memory^,lOutput.Size)));
  finally
    lDecompress.Free;
    lSource.Free;
    lOutput.Free;
  end;
end;


initialization
  RegisterTest(TTestBzip2Stream);
end.
