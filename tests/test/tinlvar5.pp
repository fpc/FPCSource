{ inline variables in mode delphiunicode: a string or char constant, also one folded from
  characters, infers the mode's string and Char types; an explicit typecast keeps its type }
program tinlvar5;

{$mode delphiunicode}
{$modeswitch inlinevars}
{$modeswitch implicitfunctionspecialization}

uses
  TypInfo;

const
  CAB = 'a' + 'b';

type
  TLetter = type WideChar;
  TALetter = type AnsiChar;

function TI<T>(const aValue: T): PTypeInfo;
begin
  Result := TypeInfo(T);
end;

procedure Check(aOk: Boolean; aCode: Integer);
begin
  if not aOk then
    begin
      Writeln('check ', aCode, ' failed');
      Halt(aCode);
    end;
end;

procedure Inference;
begin
  var S := 'abc';
  Check(TI(S) = TypeInfo(UnicodeString), 1);
  var S2 := 'a' + 'b';
  Check(TI(S2) = TypeInfo(UnicodeString), 2);
  var C := 'a';
  Check(TI(C) = TypeInfo(WideChar), 3);
  var C2 := #65;
  Check(TI(C2) = TypeInfo(WideChar), 4);
  var A := ['ab', 'c'];
  Check(TI(A[0]) = TypeInfo(UnicodeString), 5);
  var N := 0;
  for var Ch in 'xy' do
    begin
      Check(TI(Ch) = TypeInfo(WideChar), 6);
      Inc(N);
    end;
  Check(N = 2, 7);
  var I := 5;
  Check(TI(I) = TypeInfo(Longint), 8);
  { characters folded into a string are a string constant, as 'ab' is }
  var S3 := #65 + #66;
  Check((TI(S3) = TypeInfo(UnicodeString)) and (S3 = 'AB'), 10);
  var S4 := 'a' + #66;
  Check(TI(S4) = TypeInfo(UnicodeString), 11);
  var S5 := CAB;
  Check(TI(S5) = TypeInfo(UnicodeString), 12);
  var C3 := 'abc'[2];
  Check((TI(C3) = TypeInfo(WideChar)) and (C3 = 'b'), 13);
  { an explicit typecast keeps its type }
  var S6 := ShortString('ab');
  Check(TI(S6) = TypeInfo(ShortString), 14);
  var C4 := AnsiChar('a');
  Check(TI(C4) = TypeInfo(AnsiChar), 15);
  var C5 := Char(66);
  Check((TI(C5) = TypeInfo(WideChar)) and (C5 = 'B'), 16);
  N := 0;
  for var Ch in 'a' + 'b' do
    begin
      Check(TI(Ch) = TypeInfo(WideChar), 17);
      Inc(N);
    end;
  Check(N = 2, 31);
  { a character of an explicitly typecast string constant is of that string's type }
  var C6 := ShortString('ab')[1];
  Check(TI(C6) = TypeInfo(AnsiChar), 18);
  { a character of a string literal longer than 255 characters }
  var C7 := '012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789'[2];
  Check((TI(C7) = TypeInfo(WideChar)) and (C7 = '1'), 19);
  { the characters of an explicitly typecast string constant }
  N := 0;
  for var Ch2 in AnsiString('ab') do
    begin
      Check(TI(Ch2) = TypeInfo(AnsiChar), 20);
      Inc(N);
    end;
  Check(N = 2, 32);
  N := 0;
  for var Ch3 in ShortString('ab') do
    begin
      Check(TI(Ch3) = TypeInfo(AnsiChar), 21);
      Inc(N);
    end;
  Check(N = 2, 33);
  N := 0;
  for var Ch4 in '012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789012345678901234567890123456789' do
    begin
      Check(TI(Ch4) = TypeInfo(WideChar), 22);
      Inc(N);
    end;
  Check(N = 300, 34);
  { FPC's Chr is an AnsiChar, also in this mode }
  var C8 := Chr(65);
  Check((TI(C8) = TypeInfo(AnsiChar)) and (C8 = 'A'), 23);
  { a one-character string constant is a character constant typecast to a string }
  var S7 := ShortString('a');
  Check(TI(S7) = TypeInfo(ShortString), 24);
  var C9 := ShortString('a')[1];
  Check(TI(C9) = TypeInfo(AnsiChar), 25);
  N := 0;
  for var Ch6 in AnsiString('a') do
    begin
      Check((TI(Ch6) = TypeInfo(AnsiChar)) and (Ch6 = 'a'), 26);
      Inc(N);
    end;
  Check(N = 1, 35);
  { a string constant folded from wide characters, typecast explicitly }
  var S8 := ShortString(WideChar('a') + WideChar('b'));
  { the value character by character: this checks the inferred type, not string comparison }
  Check((TI(S8) = TypeInfo(ShortString)) and (Length(S8) = 2) and (S8[1] = 'a') and (S8[2] = 'b'), 27);
  var C10 := ShortString(WideChar('a') + WideChar('b'))[1];
  Check((TI(C10) = TypeInfo(AnsiChar)) and (C10 = 'a'), 28);
  { a char constant typecast to a distinct char type, of the other width too }
  var C11 := TLetter(AnsiChar('a'));
  Check((TI(C11) = TypeInfo(TLetter)) and (Ord(C11) = 97), 36);
  var C12 := TLetter('a');
  Check(TI(C12) = TypeInfo(TLetter), 37);
  var C13 := TLetter(#65);
  Check((TI(C13) = TypeInfo(TLetter)) and (Ord(C13) = 65), 38);
  var C14 := TALetter(WideChar('a'));
  Check((TI(C14) = TypeInfo(TALetter)) and (Ord(C14) = 97), 39);
  var C15 := TALetter('a');
  Check(TI(C15) = TypeInfo(TALetter), 40);
end;

begin
  Inference;
  { the same in the main block, where an inline variable is static }
  var MS := 'xyz';
  Check(TI(MS) = TypeInfo(UnicodeString), 9);
  Writeln('ok');
end.
