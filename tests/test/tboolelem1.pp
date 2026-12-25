{ %cpu=riscv32,riscv64,loongarch64 }
{ The result of a comparison and of a not has the size and the value of its type:
  as an element of an open array it leaves the memory behind the array alone, and
  a not on a C boolean gives 0 or -1. }
program tboolelem1;

{$mode objfpc}

var
  Errors: LongInt = 0;

{ fills the stack below the caller }
procedure Paint; noinline;
var
  Buffer: array[0..2047] of Byte;
  i: LongInt;
begin
  for i := 0 to High(Buffer) do
    Buffer[i] := $A5;
  if Buffer[7] = 0 then
    writeln;
end;

procedure Check(const a: array of Boolean; const aName: ShortString); noinline;
var
  p: PByte;
  i: LongInt;
begin
  for i := 0 to High(a) do
    if a[i] <> not Odd(i) then
    begin
      writeln(aName, ': element ', i);
      Inc(Errors);
    end;
  { Paint filled the unused stack behind the nine elements; a result stored with
    the size of a register clears it }
  p := @a[High(a)];
  if (p[1] = 0) and (p[2] = 0) and (p[3] = 0) then
  begin
    writeln(aName, ': the bytes behind the array were cleared');
    Inc(Errors);
  end;
end;

procedure Compared(a: LongInt); noinline;
begin
  Check([a = 5, a <> 5, a > 4, a < 5, a >= 5, a <= 4, a > 1, a < 1, a = 5], 'compared');
end;

procedure Negated(a, b: Boolean); noinline;
begin
  Check([not b, not a, not b, not a, not b, not a, not b, not a, not b], 'negated');
end;

type
  TBools = set of (bByte, bWord, bLong, bQWord);

procedure CheckValue(aValue, aWanted: Int64; const aName: ShortString);
begin
  if aValue <> aWanted then
  begin
    writeln(aName, ' is ', aValue, ', want ', aWanted);
    Inc(Errors);
  end;
end;

procedure SmallSets(a, b: TBools); noinline;
begin
  Check([a = b, a <> b, a <= b, not (a <= b), a >= b, not (a >= b), a = b, a <> b, a = b], 'small sets');
end;

procedure Unsigned(a, b: QWord); noinline;
begin
  Check([a > b, a < b, a >= b, a <= b, a <> b, a = b, b < a, b > a, a > b], 'unsigned');
end;

procedure Cardinals(a, b: Cardinal); noinline;
begin
  Check([a > b, a < b, a >= b, a <= b, a <> b, a = b, b < a, b > a, a > b], 'cardinals');
end;

procedure Subsets(a, b: TBools); noinline;
begin
  Check([a <= b, a >= b, b >= a, b <= a, a <> b, a = b, a <= b, a >= b, b >= a], 'subsets');
end;

procedure CBooleans(aByte: ByteBool; aWord: WordBool; aLong: LongBool; aQWord: QWordBool; a64: Boolean64); noinline;
var
  b: ByteBool;
  w: WordBool;
  l: LongBool;
  q: QWordBool;
  p: Boolean64;
begin
  b := not aByte;
  w := not aWord;
  l := not aLong;
  q := not aQWord;
  p := not a64;
  CheckValue(PShortInt(@b)^, -1, 'not ByteBool(False)');
  CheckValue(PSmallInt(@w)^, -1, 'not WordBool(False)');
  CheckValue(PLongInt(@l)^, -1, 'not LongBool(False)');
  CheckValue(PInt64(@q)^, -1, 'not QWordBool(False)');
  CheckValue(PInt64(@p)^, 1, 'not Boolean64(False)');
  aByte := b;
  aQWord := QWordBool(Int64(1) shl 32);
  a64 := p;
  b := not aByte;
  q := not aQWord;
  p := not a64;
  CheckValue(PShortInt(@b)^, 0, 'not ByteBool(True)');
  CheckValue(PInt64(@q)^, 0, 'not QWordBool(1 shl 32)');
  CheckValue(PInt64(@p)^, 0, 'not Boolean64(True)');
end;

begin
  Paint;
  Compared(5);
  Paint;
  Negated(True, False);
  Paint;
  SmallSets([bByte, bLong], [bByte, bLong]);
  Paint;
  Subsets([bByte], [bByte, bQWord]);
  Paint;
  Unsigned(QWord($F000000000000000), 5);
  Paint;
  Cardinals(Cardinal($F0000000), 5);
  CBooleans(False, False, False, False, False);
  if Errors <> 0 then
    Halt(1);
  writeln('ok');
end.
