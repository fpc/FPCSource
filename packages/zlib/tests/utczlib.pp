{ Tests for the import unit of the zlib shared library }
unit UTCZLib;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, zlib, fpcunit, testregistry;

type

  { TTestZLib }

  TTestZLib = class(TTestCase)
  published
    // The library has the same major version as the import unit.
    procedure TestVersion;
    // Uncompressing a compressed text gives the same text.
    procedure TestCompress;
  end;

implementation

procedure TTestZLib.TestVersion;

var
  lVersion: AnsiString;

begin
  lVersion:=zlibVersion();
  AssertEquals('Major version',Copy(ZLIB_VERSION,1,2),Copy(lVersion,1,2));
end;


procedure TTestZLib.TestCompress;

var
  lText, lCompressed, lResult: AnsiString;
  lSize: uLongf;

begin
  lText:=StringOfChar('a',1000)+StringOfChar('b',1000);
  lSize:=compressBound(Length(lText));
  SetLength(lCompressed,lSize);
  AssertEquals('compress',Z_OK,compress(@lCompressed[1],@lSize,@lText[1],Length(lText)));
  AssertTrue('Compressed text is shorter',lSize<Length(lText));
  SetLength(lCompressed,lSize);
  lSize:=Length(lText);
  SetLength(lResult,lSize);
  AssertEquals('uncompress',Z_OK,uncompress(@lResult[1],@lSize,@lCompressed[1],Length(lCompressed)));
  AssertEquals('Uncompressed size',Int64(Length(lText)),Int64(lSize));
  AssertEquals('Uncompressed text',lText,lResult);
end;


initialization
  RegisterTest(TTestZLib);
end.
