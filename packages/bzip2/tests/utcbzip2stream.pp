{ Tests for TDecompressBzip2Stream of unit bzip2stream }
unit UTCBzip2Stream;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, bzip2comn, bzip2stream, md5;

type

  { TTestBzip2Stream }

  TTestBzip2Stream = class(TTestCase)
  private
    // Returns the error code of the EBzip2 raised for a stream header with block size digit aDigit, -1 if none is raised.
    function HeaderError(aDigit: AnsiChar): Integer;
  published
    // Decompresses a bzip2 compressed text and compares its MD5 hash.
    procedure TestDecompress;
    procedure TestHeaderDigitsOutsideOneToNineRaise;
    procedure TestHeaderDigitsOneToNineAreAccepted;
    procedure TestABlockLongerThanItsSizeRaises;
  end;

implementation

{$i bzip2data.inc}

const
  cExpectedHash = '4ab247ef61f1f9a6fec26493aab823cd';
  cBufferSize = $2000;

function TTestBzip2Stream.HeaderError(aDigit: AnsiChar): Integer;

var
  lSource: TMemoryStream;
  lHeader: AnsiString;

begin
  Result:=-1;
  lHeader:='BZh'+aDigit;
  lSource:=TMemoryStream.Create;
  try
    lSource.WriteBuffer(lHeader[1],Length(lHeader));
    lSource.Position:=0;
    try
      TDecompressBzip2Stream.Create(lSource).Free;
    except
      on E: EBzip2 do
        Result:=E.ErrCode;
    end;
  finally
    lSource.Free;
  end;
end;


procedure TTestBzip2Stream.TestHeaderDigitsOutsideOneToNineRaise;

const
  cDigits: array[0..4] of AnsiChar = ('0','/',':',#0,#255);

var
  i: Integer;

begin
  for i:=Low(cDigits) to High(cDigits) do
    AssertEquals('A block size digit of #'+IntToStr(Ord(cDigits[i]))+' is a bad header',
      bzip2_bad_header_magic,HeaderError(cDigits[i]));
end;


procedure TTestBzip2Stream.TestHeaderDigitsOneToNineAreAccepted;

var
  c: AnsiChar;

begin
  for c:='1' to '9' do
    AssertEquals('A block size digit of '+c+' is accepted',-1,HeaderError(c));
end;


procedure TTestBzip2Stream.TestABlockLongerThanItsSizeRaises;

var
  lSource: TMemoryStream;
  lDecompress: TDecompressBzip2Stream;
  lBuffer: array of Byte;
  lCode: Integer;

begin
  lCode:=-1;
  lDecompress:=nil;
  lSource:=TMemoryStream.Create;
  try
    lSource.WriteBuffer(cOversizedBlock,SizeOf(cOversizedBlock));
    lSource.Position:=0;
    SetLength(lBuffer,cBufferSize);
    try
      lDecompress:=TDecompressBzip2Stream.Create(lSource);
      while lDecompress.Read(lBuffer[0],cBufferSize)=cBufferSize do;
    except
      on E: EBzip2 do
        lCode:=E.ErrCode;
    end;
  finally
    lDecompress.Free;
    lSource.Free;
  end;
  AssertEquals('A block of more symbols than its header allows is a data error',bzip2_data_error,lCode);
end;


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
