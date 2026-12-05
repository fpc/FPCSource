{ Val() of a UnicodeString or a WideString reads only ASCII: where a reader
  reaches a character outside it, that character is the error, whatever a code
  page would convert it to (on Windows a fullwidth digit used to be read as the
  digit); an ASCII text of at most 255 characters gives what Val() of the same
  AnsiString gives; and an enumeration is read by its names }
program tval8;

{$mode objfpc}{$H+}

type
  TEnum8 = (enOne, enTwo);

var
  ErrCount: LongInt = 0;

function U(const aCodes: array of Word): UnicodeString;
var
  i: LongInt;
begin
  SetLength(Result, Length(aCodes));
  for i := 0 to High(aCodes) do
    Result[i + 1] := WideChar(aCodes[i]);
end;

procedure Check(const aName: string; aCode, aExpCode: ValSInt; aValue, aExpValue: Int64);
begin
  if (aCode <> aExpCode) or ((aExpCode = 0) and (aValue <> aExpValue)) then
    begin
      WriteLn('FAIL ', aName, ': code ', aCode, ' value ', aValue, ', expected code ', aExpCode, ' value ', aExpValue);
      Inc(ErrCount);
    end;
end;

procedure Texts(const aName: string; const aText: UnicodeString; aExpCode: ValSInt; aExpValue: Int64);
var
  lWide: WideString;
  lLong: LongInt;
  lInt64: Int64;
  lQWord: QWord;
  lSmall: SmallInt;
  lLongWord: LongWord;
  lCode: ValSInt;
begin
  lWide := aText;
  Val(aText, lLong, lCode);
  Check(aName + ' longint', lCode, aExpCode, lLong, aExpValue);
  Val(lWide, lLong, lCode);
  Check(aName + ' longint, widestring', lCode, aExpCode, lLong, aExpValue);
  Val(aText, lInt64, lCode);
  Check(aName + ' int64', lCode, aExpCode, lInt64, aExpValue);
  Val(lWide, lInt64, lCode);
  Check(aName + ' int64, widestring', lCode, aExpCode, lInt64, aExpValue);
  if aExpValue >= 0 then
    begin
      Val(aText, lQWord, lCode);
      Check(aName + ' qword', lCode, aExpCode, Int64(lQWord), aExpValue);
      Val(lWide, lQWord, lCode);
      Check(aName + ' qword, widestring', lCode, aExpCode, Int64(lQWord), aExpValue);
      Val(aText, lLongWord, lCode);
      Check(aName + ' longword', lCode, aExpCode, lLongWord, aExpValue);
      Val(lWide, lLongWord, lCode);
      Check(aName + ' longword, widestring', lCode, aExpCode, lLongWord, aExpValue);
    end;
  Val(aText, lSmall, lCode);
  Check(aName + ' smallint', lCode, aExpCode, lSmall, aExpValue);
  Val(lWide, lSmall, lCode);
  Check(aName + ' smallint, widestring', lCode, aExpCode, lSmall, aExpValue);
end;

procedure Reals(const aName: string; const aText: UnicodeString; aExpCode: ValSInt; aExpTenths: Int64);
var
  lWide: WideString;
  lDouble: Double;
  lSingle: Single;
  lReal: Real;
  lCurr: Currency;
  lCode: ValSInt;
begin
  lWide := aText;
  Val(aText, lDouble, lCode);
  Check(aName + ' double', lCode, aExpCode, Round(lDouble * 10), aExpTenths);
  Val(lWide, lDouble, lCode);
  Check(aName + ' double, widestring', lCode, aExpCode, Round(lDouble * 10), aExpTenths);
  Val(aText, lSingle, lCode);
  Check(aName + ' single', lCode, aExpCode, Round(lSingle * 10), aExpTenths);
  Val(lWide, lSingle, lCode);
  Check(aName + ' single, widestring', lCode, aExpCode, Round(lSingle * 10), aExpTenths);
  Val(aText, lReal, lCode);
  Check(aName + ' real', lCode, aExpCode, Round(lReal * 10), aExpTenths);
  Val(lWide, lReal, lCode);
  Check(aName + ' real, widestring', lCode, aExpCode, Round(lReal * 10), aExpTenths);
  Val(aText, lCurr, lCode);
  Check(aName + ' currency', lCode, aExpCode, Round(lCurr * 10), aExpTenths);
  Val(lWide, lCurr, lCode);
  Check(aName + ' currency, widestring', lCode, aExpCode, Round(lCurr * 10), aExpTenths);
end;

procedure Enums(const aName: string; const aText: UnicodeString; aExpCode: ValSInt; aExpValue: TEnum8);
var
  lWide: WideString;
  lEnum: TEnum8;
  lCode: ValSInt;
begin
  lWide := aText;
  Val(aText, lEnum, lCode);
  Check(aName + ' enum', lCode, aExpCode, Ord(lEnum), Ord(aExpValue));
  Val(lWide, lEnum, lCode);
  Check(aName + ' enum, widestring', lCode, aExpCode, Ord(lEnum), Ord(aExpValue));
end;

{ an ASCII text: the code and value of Val() of the same AnsiString }
procedure SameAsAnsi(const aName: string; const aText: AnsiString);
var
  lUni: UnicodeString;
  lWide: WideString;
  lLongA, lLong: LongInt;
  lQWordA, lQWord: QWord;
  lDoubleA, lDouble: Double;
  lEnumA, lEnum: TEnum8;
  lCodeA, lCode: ValSInt;
begin
  lUni := UnicodeString(aText);
  lWide := WideString(aText);
  Val(aText, lLongA, lCodeA);
  Val(lUni, lLong, lCode);
  Check(aName + ' longint', lCode, lCodeA, lLong, lLongA);
  Val(lWide, lLong, lCode);
  Check(aName + ' longint, widestring', lCode, lCodeA, lLong, lLongA);
  Val(aText, lQWordA, lCodeA);
  Val(lUni, lQWord, lCode);
  Check(aName + ' qword', lCode, lCodeA, Int64(lQWord), Int64(lQWordA));
  Val(lWide, lQWord, lCode);
  Check(aName + ' qword, widestring', lCode, lCodeA, Int64(lQWord), Int64(lQWordA));
  Val(aText, lDoubleA, lCodeA);
  Val(lUni, lDouble, lCode);
  Check(aName + ' double', lCode, lCodeA, Round(lDouble * 10), Round(lDoubleA * 10));
  Val(lWide, lDouble, lCode);
  Check(aName + ' double, widestring', lCode, lCodeA, Round(lDouble * 10), Round(lDoubleA * 10));
  Val(aText, lEnumA, lCodeA);
  Val(lUni, lEnum, lCode);
  Check(aName + ' enum', lCode, lCodeA, Ord(lEnum), Ord(lEnumA));
  Val(lWide, lEnum, lCode);
  Check(aName + ' enum, widestring', lCode, lCodeA, Ord(lEnum), Ord(lEnumA));
end;

{ aCount characters: zeros, then aLast }
function Zeros(aCount: LongInt; aLast: Word): UnicodeString;
var
  i: LongInt;
begin
  SetLength(Result, aCount);
  for i := 1 to aCount - 1 do
    Result[i] := '0';
  Result[aCount] := WideChar(aLast);
end;

begin
  { ASCII, as before }
  Texts('12', U([$31, $32]), 0, 12);
  Texts(' 12', U([$20, $31, $32]), 0, 12);
  Texts('-1', U([$2D, $31]), 0, -1);
  Texts('$A', U([$24, $41]), 0, 10);
  Texts('1 #0 U+4E2D', U([$31, 0, $4E2D]), 0, 1);
  Reals('1.5', U([$31, $2E, $35]), 0, 15);
  Enums('enTwo', U([$65, $6E, $54, $77, $6F]), 0, enTwo);
  Enums('ENTWO', U([$45, $4E, $54, $57, $4F]), 0, enTwo);
  Enums('  enTwo', U([$20, $20, $65, $6E, $54, $77, $6F]), 0, enTwo);
  Enums('1, a number, not a name', U([$31]), 1, enOne);
  SameAsAnsi('empty', '');
  SameAsAnsi('-1', '-1');
  SameAsAnsi('ENTWO', 'ENTWO');
  SameAsAnsi('1', '1');
  SameAsAnsi('255 characters', AnsiString(Zeros(255, $31)));
  Texts('256 characters', Zeros(256, $31), 256, 0);
  Enums('256 characters', Zeros(256, $31), 256, enOne);
  Texts('255 characters, U+FF11 last', Zeros(255, $FF11), 255, 0);
  { a character outside ASCII is refused where it stands }
  Texts('U+FF11', U([$FF11]), 1, 0);
  Texts('1 U+FF10', U([$31, $FF10]), 2, 0);
  Texts('U+3000 1', U([$3000, $31]), 1, 0);
  Texts('U+FF0D 1', U([$FF0D, $31]), 1, 0);
  Texts('U+2081', U([$2081]), 1, 0);
  Texts('U+00B9', U([$00B9]), 1, 0);
  Texts('$ U+FF41', U([$24, $FF41]), 2, 0);
  Texts('1 U+00E9', U([$31, $00E9]), 2, 0);
  Texts('U+D835 U+DFCF', U([$D835, $DFCF]), 1, 0);
  Texts('U+0131', U([$0131]), 1, 0);
  Texts('U+D800', U([$D800]), 1, 0);
  Texts('1 U+DC00', U([$31, $DC00]), 2, 0);
  Reals('U+D835 U+DFCF', U([$D835, $DFCF]), 1, 0);
  Enums('en U+D835 U+DFCF wo', U([$65, $6E, $D835, $DFCF, $77, $6F]), 3, enOne);
  Texts('1 U+2030', U([$31, $2030]), 2, 0);
  Reals('U+FF11', U([$FF11]), 1, 0);
  Reals('U+FF11 .5', U([$FF11, $2E, $35]), 1, 0);
  Reals('1 U+FF0E 5', U([$31, $FF0E, $35]), 2, 0);
  Reals('1 U+0131', U([$31, $0131]), 2, 0);
  Enums('en U+FF34 wo', U([$65, $6E, $FF34, $77, $6F]), 3, enOne);
  if ErrCount <> 0 then
    begin
      WriteLn(ErrCount, ' failures');
      Halt(1);
    end;
  WriteLn('ok');
end.
