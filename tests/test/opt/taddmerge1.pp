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

begin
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
