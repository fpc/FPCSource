{ crc32, crc64 and crc128 of the crc unit against known values for two protein sequences }
unit UTCCrc;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, crc, fpcunit, testregistry;

type

  { TTestCrc }

  TTestCrc = class(TTestCase)
  published
    // crc32 of both sequences.
    procedure TestCrc32;
    // crc64 of both sequences.
    procedure TestCrc64;
    // crc128 of both sequences.
    procedure TestCrc128;
  end;

implementation

const
  Seq1: RawByteString = 'MNIIQGNLVGTGLKIGIVVGRFNDFITSKLLSGAEDALLRHGVDTNDIDVAWVPGAFEIPFAAKKMAETKKYDAIITLGTVIRGATTSYDYVCNEAAKGIAQAANTTGVPVIFGIVTTENIEQAIERAGTKAGNKGVDCAVSAIEMANLNRSFE';
  Seq2: RawByteString = 'MNIIQGNLVGTGLKIGIVVGRFNDFITSKLLSGAEDALLRHGVDTNDIDVAWVPGAFEIPFAAKKMAETKKYDAIITLGDVIRGATTHYDYVCNEAAKGIAQAANTTGVPVIFGIVTTENIEQAIERAGTKAGNKGVDCAVSAIEMANLNRSFE';

  Seq1Crc128: u128 = (lo:7787709990548801016; hi:8484981956151821693);
  Seq2Crc128: u128 = (lo:17574279593289983859; hi:10166839289973635932);
  Seq1Crc64: QWord = 14444300186948028230;
  Seq2Crc64: QWord = 3310614217963326015;
  Seq1Crc32: LongWord = 3405150022;
  Seq2Crc32: LongWord = 1264209917;

// aValue as a 32-digit hexadecimal string
function Hex128(const aValue: u128): string;

begin
  Result:='$'+HexStr(aValue.hi, 16)+HexStr(aValue.lo, 16);
end;


// crc32 of aData, starting from the initial value
function Crc32Of(const aData: RawByteString): LongWord;

begin
  Result:=crc32(crc32(0, nil, 0), @aData[1], Length(aData));
end;


// crc64 of aData, starting from the initial value
function Crc64Of(const aData: RawByteString): QWord;

begin
  Result:=crc64(crc64(0, nil, 0), @aData[1], Length(aData));
end;


// crc128 of aData, starting from the initial value
function Crc128Of(const aData: RawByteString): u128;

begin
  Result:=crc128(crc128(0, nil, 0), @aData[1], Length(aData));
end;


procedure TTestCrc.TestCrc32;

begin
  AssertEquals('crc32 of sequence 1', Int64(Seq1Crc32), Int64(Crc32Of(Seq1)));
  AssertEquals('crc32 of sequence 2', Int64(Seq2Crc32), Int64(Crc32Of(Seq2)));
end;


procedure TTestCrc.TestCrc64;

begin
  AssertEquals('crc64 of sequence 1', Seq1Crc64, Crc64Of(Seq1));
  AssertEquals('crc64 of sequence 2', Seq2Crc64, Crc64Of(Seq2));
end;


procedure TTestCrc.TestCrc128;

begin
  AssertEquals('crc128 of sequence 1', Hex128(Seq1Crc128), Hex128(Crc128Of(Seq1)));
  AssertEquals('crc128 of sequence 2', Hex128(Seq2Crc128), Hex128(Crc128Of(Seq2)));
end;


initialization
  RegisterTest(TTestCrc);
end.
