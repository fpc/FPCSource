{ %OPT=-O2 }
program tsubmerge1;

{ two constant subtractions merged into one whose total is negative: x := a + b - 1
  followed by a range test becomes sub $1; sub $-1080, i.e. an addition of 1079 }

{$mode objfpc}

function InRange(a, b: Int64): Boolean;
var
  x: Int64;
begin
  Result := False;
  x := a + b - 1;
  if (x < -1080) or (x > 1025) then
    Exit;
  Result := True;
end;

function InRangeStored(a, b, c: Int64; out d: Int64): Boolean;
var
  x: Int64;
begin
  Result := False;
  d := a - 4 * b;
  x := d + c - 1;
  if (x < -1080) or (x > 1025) then
    Exit;
  Result := True;
end;

{ two comparisons with constants, the constant of the second one stands first }

function OrInside(x: LongInt): Boolean; noinline;
begin
  Result := (x > 5) or (10 > x);
end;

function OrOutside(x: LongWord): Boolean; noinline;
begin
  Result := (x > 10) or (5 > x);
end;

function AndInside(x: LongInt): Boolean; noinline;
begin
  Result := (x > 5) and (10 > x);
end;

function AndNone(x: LongInt): Boolean; noinline;
begin
  Result := (x >= 10) and (5 >= x);
end;

{ inlined with constants, both comparisons have constant operands }
function ClampSum(a, b: QWord): QWord; inline;
begin
  if (a > High(Cardinal)) or (b > High(Cardinal)) then
    Result := High(Int64)
  else
    Result := a + b;
end;

{ on 32-bit processors, the upper half needs the borrow of the last subtraction }
{$push}
{$optimization level3}
function Remainder(l: LongWord): Int64; noinline;
begin
  Result := l mod 10 - 9;
end;
{$pop}

var
  d: Int64;
begin
  if not OrInside(7) then
    Halt(7);
  if OrOutside(7) or OrOutside(5) or OrOutside(10) or not OrOutside($FFFFFFFF) or not OrOutside(4) then
    Halt(8);
  if AndInside(5) or not AndInside(6) or not AndInside(9) or AndInside(10) then
    Halt(9);
  if AndNone(7) then
    Halt(10);
  if ClampSum(1, 2) <> 3 then
    Halt(11);
  if not InRange(0, 1) then
    Halt(1);
  if not InRange(-1080, 1) then
    Halt(2);
  if not InRange(1025, 1) then
    Halt(3);
  if InRange(-1081, 1) then
    Halt(4);
  if InRange(1026, 1) then
    Halt(5);
  if not InRangeStored(0, 0, 1, d) or (d <> 0) then
    Halt(6);
  if Remainder(4) <> -5 then
    Halt(12);
  WriteLn('ok');
end.
