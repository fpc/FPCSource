{ lengths, counts and indexes of dynamic arrays and ansistrings must not be
  limited by the size of the integer registers (8 bit on e.g. avr) }

program tarray26;

{$mode objfpc}{$h+}

type
  TSmallArray = array of SmallInt;
  TBigElement = array[0..149] of Byte;

const
  LongConst = '12345678901234567890123456789012345678901234567890' +
    '12345678901234567890123456789012345678901234567890' +
    '12345678901234567890123456789012345678901234567890';

var
  a, b: TSmallArray;
  big, big2: array of TBigElement;
  two: array of array of Byte;
  s, t: AnsiString;
  c: AnsiChar;
  i, n, count: SmallInt;
begin
  { length in a variable, the high byte must be passed as well }
  n := 300;
  SetLength(a, n);
  if Length(a) <> 300 then
    Halt(1);
  for i := 0 to n - 1 do
    a[i] := i;

  b := Copy(a);
  if (Length(b) <> 300) or (b[299] <> 299) then
    Halt(2);
  b := Copy(a, 10);
  if (Length(b) <> 290) or (b[0] <> 10) or (b[289] <> 299) then
    Halt(3);
  b := Copy(a, 130, 160);
  if (Length(b) <> 160) or (b[0] <> 130) or (b[159] <> 289) then
    Halt(4);

  { element size above 127 }
  SetLength(big, 2);
  big[1][149] := 42;
  big2 := Copy(big);
  if (Length(big2) <> 2) or (big2[1][149] <> 42) then
    Halt(5);

  n := 2;
  i := 200;
  SetLength(two, n, i);
  if (Length(two) <> 2) or (Length(two[0]) <> 200) or (Length(two[1]) <> 200) then
    Halt(6);

  b := TSmallArray.Create(1, 2, 3);
  if (Length(b) <> 3) or (b[2] <> 3) then
    Halt(7);
  b := [4, 5];
  if (Length(b) <> 2) or (b[1] <> 5) then
    Halt(8);

  n := 300;
  SetLength(s, n);
  for i := 1 to n do
    s[i] := AnsiChar(Ord('a') + i mod 26);
  if (Length(s) <> 300) or (s[1] <> 'b') or (s[300] <> AnsiChar(Ord('a') + 300 mod 26)) then
    Halt(9);
  t := Copy(s, 2);
  if (Length(t) <> 299) or (t[299] <> s[300]) then
    Halt(10);

  count := 0;
  for c in s do
    begin
      Inc(count);
      if c <> AnsiChar(Ord('a') + count mod 26) then
        Halt(11);
    end;
  if count <> 300 then
    Halt(12);

  { length of a constant }
  n := Length(LongConst);
  if n <> 150 then
    Halt(13);
end.
