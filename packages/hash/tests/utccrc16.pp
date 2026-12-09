{ CRC-16 variants of the crc unit against the catalogue check values and a bitwise computation }
unit UTCCrc16;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, crc, fpcunit, testregistry;

type
  TCrc16Func = function(aBuf: PByte; aLen: Cardinal): Word;

  { TTestCrc16 }

  TTestCrc16 = class(TTestCase)
  private
    procedure CheckString(const aName: string; aFunc: TCrc16Func; const aData: RawByteString; aExpected: Word);
    procedure CheckTable(const aName: string; const aTable: TCrc16Table; aPoly: Word; aReflected: Boolean);
  published
    // Each variant gives its catalogue check value for '123456789'.
    procedure TestCheckValues;
    // ARC, XMODEM and DNP of a sentence.
    procedure TestSentence;
    // ARC, MODBUS and DNP of the empty string.
    procedure TestEmpty;
    // The four tables match their polynomials.
    procedure TestTables;
    // Chained updates with the generic routines give the one-call result.
    procedure TestChained;
  end;

implementation

const
  Sentence = 'The quick brown fox jumps over the lazy dog';

// The table entry for aByte, computed bit by bit from aPoly
function BitEntry(aByte: Byte; aPoly: Word; aReflected: Boolean): Word;

var
  lBit: Integer;

begin
  if aReflected then
    begin
      Result:=aByte;
      for lBit:=0 to 7 do
        if (Result and 1)<>0 then
          Result:=(Result shr 1) xor aPoly
        else
          Result:=Result shr 1;
    end
  else
    begin
      Result:=Word(aByte shl 8);
      for lBit:=0 to 7 do
        if (Result and $8000)<>0 then
          Result:=Word(Result shl 1) xor aPoly
        else
          Result:=Word(Result shl 1);
    end;
end;


procedure TTestCrc16.CheckString(const aName: string; aFunc: TCrc16Func; const aData: RawByteString; aExpected: Word);

begin
  AssertEquals(aName+' of '''+aData+'''', '$'+HexStr(aExpected, 4), '$'+HexStr(aFunc(PByte(PAnsiChar(aData)), Length(aData)), 4));
end;


procedure TTestCrc16.CheckTable(const aName: string; const aTable: TCrc16Table; aPoly: Word; aReflected: Boolean);

var
  lByte: Integer;
  lBad: Integer;

begin
  lBad:=0;
  for lByte:=0 to 255 do
    if aTable[lByte]<>BitEntry(lByte, aPoly, aReflected) then
      Inc(lBad);
  AssertEquals(aName+' entries that differ from polynomial $'+HexStr(aPoly, 4), 0, lBad);
end;


procedure TTestCrc16.TestCheckValues;

begin
  CheckString('CRC-16/ARC', @crc16_arc, '123456789', $BB3D);
  CheckString('CRC-16/MODBUS', @crc16_modbus, '123456789', $4B37);
  CheckString('CRC-16/XMODEM', @crc16_xmodem, '123456789', $31C3);
  CheckString('CRC-16/KERMIT', @crc16_kermit, '123456789', $2189);
  CheckString('CRC-16/CCITT-FALSE', @crc16_ccitt_false, '123456789', $29B1);
  CheckString('CRC-16/AUG-CCITT', @crc16_aug_ccitt, '123456789', $E5CC);
  CheckString('CRC-16/DNP', @crc16_dnp, '123456789', $EA82);
end;


procedure TTestCrc16.TestSentence;

begin
  CheckString('CRC-16/ARC', @crc16_arc, Sentence, $FCDF);
  CheckString('CRC-16/XMODEM', @crc16_xmodem, Sentence, $F0C8);
  CheckString('CRC-16/DNP', @crc16_dnp, Sentence, $667C);
end;


procedure TTestCrc16.TestEmpty;

begin
  CheckString('CRC-16/ARC', @crc16_arc, '', $0000);
  CheckString('CRC-16/MODBUS', @crc16_modbus, '', $FFFF);
  CheckString('CRC-16/DNP', @crc16_dnp, '', $FFFF);
end;


procedure TTestCrc16.TestTables;

begin
  CheckTable('crc16_table_a001', crc16_table_a001, $A001, True);
  CheckTable('crc16_table_1021', crc16_table_1021, $1021, False);
  CheckTable('crc16_table_8408', crc16_table_8408, $8408, True);
  CheckTable('crc16_table_a6bc', crc16_table_a6bc, $A6BC, True);
end;


procedure TTestCrc16.TestChained;

const
  Data: RawByteString = Sentence;

var
  lBuf: PByte;
  lLen, lSplit: Cardinal;
  lCrc: Word;

begin
  lBuf:=PByte(PAnsiChar(Data));
  lLen:=Length(Data);
  lSplit:=lLen div 3;
  lCrc:=crc16_reflected($FFFF, lBuf, lSplit, crc16_table_a001);
  lCrc:=crc16_reflected(lCrc, lBuf+lSplit, lLen-lSplit, crc16_table_a001);
  AssertEquals('chained MODBUS update equals crc16_modbus', crc16_modbus(lBuf, lLen), lCrc);
  lCrc:=crc16_normal($FFFF, lBuf, lSplit, crc16_table_1021);
  lCrc:=crc16_normal(lCrc, lBuf+lSplit, lLen-lSplit, crc16_table_1021);
  AssertEquals('chained CCITT-FALSE update equals crc16_ccitt_false', crc16_ccitt_false(lBuf, lLen), lCrc);
  lCrc:=crc16_reflected(0, lBuf, lSplit, crc16_table_a6bc);
  lCrc:=crc16_reflected(lCrc, lBuf+lSplit, lLen-lSplit, crc16_table_a6bc);
  AssertEquals('chained DNP update equals crc16_dnp', crc16_dnp(lBuf, lLen), lCrc xor $FFFF);
  AssertEquals('Update without data returns the CRC unchanged', $1234, crc16_reflected($1234, nil, 0, crc16_table_a001));
end;


initialization
  RegisterTest(TTestCrc16);
end.
