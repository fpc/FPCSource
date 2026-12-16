{ %skiptarget=qnx,wdosx,palmos,macosclassic,embedded,zxspectrum,msxdos,amstradcpc,ps1 }
{ VariantCopyInd of a decimal held by reference copies the decimal into a decimal held directly, as on
  win32 and win64. Elsewhere it answered VAR_BADVARTYPE. }
program tvarcopyinddecimal;

{$mode objfpc}{$H+}

uses
  SysUtils, Variants, varutils;

var
  gFailed: Integer = 0;

procedure Check(aOk: Boolean; const aWhat: string);
begin
  if not aOk then
    begin
      WriteLn('FAILED: ', aWhat);
      Inc(gFailed);
    end;
end;

{ a decimal as Windows lays it out: a reserved word, the scale, the sign, the high 32 bits, the low 64 bits }
procedure MakeDecimal(out aD: TVarData; aFirstWord: Word; aScale, aSign: Byte; aHi: LongWord; aLo: QWord);
begin
  FillChar(aD, SizeOf(aD), 0);
  PWord(@aD)^ := aFirstWord;
  PByte(@aD)[2] := aScale;
  PByte(@aD)[3] := aSign;
  Move(aHi, PByte(@aD)[4], 4);
  Move(aLo, PByte(@aD)[8], 8);
end;

procedure CopyRef(const aTag: string; aFirstWord: Word; aScale, aSign: Byte; aHi: LongWord; aLo: QWord);
var
  lBuf, lKeep, lRef, lDest: TVarData;
  lR: HRESULT;
begin
  MakeDecimal(lBuf, aFirstWord, aScale, aSign, aHi, aLo);
  lKeep := lBuf;
  FillChar(lRef, SizeOf(lRef), 0);
  lRef.VType := varDecimal or varByRef;
  lRef.VPointer := @lBuf;
  { every byte the copy has to write starts as $AA }
  FillChar(lDest, SizeOf(lDest), $AA);
  lDest.VType := varEmpty;
  lR := VariantCopyInd(lDest, lRef);
  Check(lR = VAR_OK, aTag + ': result $' + IntToHex(lR, 8));
  Check(lDest.VType = varDecimal, aTag + ': VType $' + IntToHex(lDest.VType, 4));
  Check(CompareByte(PByte(@lDest)[2], PByte(@lBuf)[2], 14) = 0, aTag + ': the decimal''s bytes differ');
  Check(CompareByte(lBuf, lKeep, 16) = 0, aTag + ': the decimal referred to changed');
end;

{ VariantChangeTypeEx starts with VariantCopyInd. Off win32 and win64 it converts no decimal, so either it converts
  7.5 or it refuses; the copy must never be read as another type }
procedure ChangeRef(aTo: Word);
var
  lBuf, lRef, lDest: TVarData;
  lR: HRESULT;
begin
  MakeDecimal(lBuf, 0, 1, 0, 0, 75);
  FillChar(lRef, SizeOf(lRef), 0);
  lRef.VType := varDecimal or varByRef;
  lRef.VPointer := @lBuf;
  VariantInit(lDest);
  lR := VariantChangeTypeEx(lDest, lRef, 0, 0, aTo);
  if lR = VAR_OK then
    begin
      Check(lDest.VType = aTo, 'change to $' + IntToHex(aTo, 4) + ': VType $' + IntToHex(lDest.VType, 4));
{$ifndef FPUNONE}
      if aTo = varDouble then
        Check(lDest.VDouble = 7.5, 'change to a double: not 7.5')
      else
{$endif}
        Check(UnicodeString(lDest.VUString) = '7.5', 'change to a UnicodeString: not 7.5');
    end
  else
    Check((lR = VAR_TYPEMISMATCH) or (lR = VAR_BADVARTYPE),
      'change to $' + IntToHex(aTo, 4) + ': result $' + IntToHex(lR, 8));
  VariantClear(lDest);
end;

begin
  { 7.5 }
  CopyRef('7.5', 0, 1, 0, 0, 75);
  { -79228162514264337593543950.335: every byte after the first word is used }
  CopyRef('negative', 0, 3, $80, $FFFFFFFF, QWord($FFFFFFFFFFFFFFFF));
  { the first word of a decimal referred to is not a type }
  CopyRef('first word', $1234, 2, 0, 1, 5);
  ChangeRef(varUString);
{$ifndef FPUNONE}
  ChangeRef(varDouble);
{$endif}
  if gFailed <> 0 then
    Halt(1);
  WriteLn('ok');
end.
