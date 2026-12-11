{ %OPT=-O2 }
{ "if p^ > x then p^ := x" must not store when the condition is false: p can
  point at read-only memory, as a typed constant under $J- does on targets
  that write-protect constant data }
program tminmaxstore1;

{$mode objfpc}
{$J-}
{$inline on}

const
  ZeroLongWord: longword = 0;
  ZeroLongInt: longint = 0;
  ZeroQWord: qword = 0;
  ZeroInt64: int64 = 0;
  ZeroSingle: single = 0;
  ZeroDouble: double = 0;

var
  StoreLongWord: longword = 7;
  StoreInt64: int64 = 7;
  StoreDouble: double = 7;
  ZeroAt: plongword;
  ZeroTable: array[0..1] of plongword;

procedure MinLongWord(p: plongword; x: longword);
begin
  if p^ > x then
    p^ := x;
end;

procedure MaxLongWord(p: plongword; x: longword);
begin
  if p^ < x then
    p^ := x;
end;

procedure MinLongWordReversed(p: plongword; x: longword);
begin
  if x < p^ then
    p^ := x;
end;

procedure MinLongInt(p: plongint; x: longint);
begin
  if p^ >= x then
    p^ := x;
end;

procedure MaxLongInt(p: plongint; x: longint);
begin
  if p^ <= x then
    p^ := x;
end;

procedure MinQWord(p: pqword; x: qword);
begin
  if p^ > x then
    p^ := x;
end;

procedure MinInt64(p: pint64; x: int64);
begin
  if p^ > x then
    p^ := x;
end;

procedure MinSingle(p: psingle; x: single);
begin
  if p^ > x then
    p^ := x;
end;

procedure MinDouble(p: pdouble; x: double);
begin
  if p^ > x then
    p^ := x;
end;

procedure MinVarInline(var v: longword; x: longword); inline;
begin
  if v > x then
    v := x;
end;

function Index0: longint;
begin
  result := 0;
end;

function LocalMin(a, b: longint): longint;
var
  r: longint;
begin
  r := a;
  if r > b then
    r := b;
  result := r;
end;

function ParamMax(a, b: int64): int64;
begin
  if a < b then
    a := b;
  result := a;
end;

procedure Check(ok: boolean; row: longint);
begin
  if not ok then
    begin
      writeln('row ', row, ' failed');
      halt(row);
    end;
end;

begin
  MinLongWord(@ZeroLongWord, 0);
  Check(ZeroLongWord = 0, 1);
  MaxLongWord(@ZeroLongWord, 0);
  Check(ZeroLongWord = 0, 2);
  MinLongWordReversed(@ZeroLongWord, 0);
  Check(ZeroLongWord = 0, 3);
  MinLongInt(@ZeroLongInt, 1);
  Check(ZeroLongInt = 0, 4);
  MaxLongInt(@ZeroLongInt, -1);
  Check(ZeroLongInt = 0, 5);
  MinQWord(@ZeroQWord, 0);
  Check(ZeroQWord = 0, 6);
  MinInt64(@ZeroInt64, 0);
  Check(ZeroInt64 = 0, 7);
  MinSingle(@ZeroSingle, 0);
  Check(ZeroSingle = 0, 8);
  MinDouble(@ZeroDouble, 0);
  Check(ZeroDouble = 0, 9);
  MinLongWord(@StoreLongWord, 3);
  Check(StoreLongWord = 3, 10);
  MinLongWord(@StoreLongWord, 9);
  Check(StoreLongWord = 3, 11);
  MinInt64(@StoreInt64, -2);
  Check(StoreInt64 = -2, 12);
  MinDouble(@StoreDouble, 1.5);
  Check(StoreDouble = 1.5, 13);
  Check(LocalMin(5, 3) = 3, 14);
  Check(LocalMin(2, 3) = 2, 15);
  Check(ParamMax(5, 3) = 5, 16);
  Check(ParamMax(2, 3) = 3, 17);
  ZeroAt := @ZeroLongWord;
  MinVarInline(ZeroAt^, 0);
  Check(ZeroLongWord = 0, 18);
  ZeroTable[0] := @ZeroLongWord;
  MinVarInline(ZeroTable[Index0]^, 0);
  Check(ZeroLongWord = 0, 19);
  writeln('ok');
end.
