{ %OPT=-O2 }
program taddmerge1;

{ two constant additions merged into one whose total is negative: add $-3; add $-4
  becomes add $-7, which is written as sub $7 }

{$mode objfpc}
{$R-,Q-}

var
  failures: longint = 0;

procedure Check(row: longint; got, expected: Int64);
begin
  if got <> expected then
    begin
      WriteLn('row ', row, ': got ', got, ', expected ', expected);
      Inc(failures);
    end;
end;

function AddTwice(x: Int64): Int64; noinline;
begin
  Inc(x, -3);
  Inc(x, -4);
  Result := x;
end;

function AddThenSub(x: Int64): Int64; noinline;
begin
  Inc(x, 3);
  Dec(x, 10);
  Result := x;
end;

{ the total is the lowest 32-bit immediate, which has no positive counterpart }
function AddToLowest(x: Int64): Int64; noinline;
begin
  Inc(x, -$7FFFFFF0);
  Inc(x, -$10);
  Result := x;
end;

function AddNearLowest(x: Int64): Int64; noinline;
begin
  Inc(x, -$7FFFFFF0);
  Inc(x, -$F);
  Result := x;
end;

{ the total does not fit a 32-bit immediate, so nothing is merged }
function AddPastLowest(x: Int64): Int64; noinline;
begin
  Inc(x, -$7FFFFFFF);
  Inc(x, -2);
  Result := x;
end;

function AddTwice32(x: LongInt): LongInt; noinline;
begin
  Inc(x, -3);
  Inc(x, -4);
  Result := x;
end;

function AddTwice16(x: SmallInt): SmallInt; noinline;
begin
  Inc(x, -3);
  Inc(x, -4);
  Result := x;
end;

function AddTwice8(x: ShortInt): ShortInt; noinline;
begin
  Inc(x, -3);
  Inc(x, -4);
  Result := x;
end;

{ a constant added to a pointer is merged with the offset of the field, the
  totals are around the limits of a signed 12-bit offset }

type
  PPair = ^TPair;
  TPair = record
    a, b: Int64;
  end;

var
  buf: array[0..1023] of Int64;

function LoadBelow(p: PByte): Int64; noinline;
begin
  Inc(p, 2032);
  Result := PPair(p)^.b;
end;

function LoadAbove(p: PByte): Int64; noinline;
begin
  Inc(p, 2040);
  Result := PPair(p)^.b;
end;

function LoadNegative(p: PByte): Int64; noinline;
begin
  Dec(p, 2048);
  Result := PPair(p)^.b;
end;

procedure StoreBelow(p: PByte; v: Int64); noinline;
begin
  Inc(p, 2032);
  PPair(p)^.b := v;
end;

{ the pointer is still needed after the access }
function LoadBoth(p: PByte): Int64; noinline;
begin
  Inc(p, 16);
  Result := PPair(p)^.b;
  Result := Result * 10000 + PPair(p)^.a;
end;

var
  i: longint;

begin
  for i := 0 to 1023 do
    buf[i] := i;
  Check(11, LoadBelow(@buf), 2040 div 8);
  Check(12, LoadAbove(@buf), 2048 div 8);
  Check(13, LoadNegative(@buf[512]), 512 - 2040 div 8);
  StoreBelow(@buf, -5);
  Check(14, buf[2040 div 8], -5);
  Check(15, LoadBoth(@buf), 30002);
  Check(1, AddTwice(10), 3);
  Check(2, AddThenSub(10), 3);
  Check(3, AddToLowest(0), -$80000000);
  Check(4, AddNearLowest(0), -$7FFFFFFF);
  Check(5, AddPastLowest(0), -$80000001);
  Check(6, AddTwice32(10), 3);
  Check(7, AddTwice16(10), 3);
  Check(8, AddTwice8(10), 3);
  if failures <> 0 then
    Halt(1);
  WriteLn('ok');
end.
