{ comparisons with the lowest value of a 32-bit or 64-bit integer, negative
  imm12/imm12-lsl-12 boundaries, small sets, and case statements whose labels
  start at low(longint)/low(int64) }
{$mode objfpc}
type
  TSmallSet32 = set of 0..31;

var
  Failed: longint = 0;

function Arm32(v: longint): longint;
begin
  result:=-99;
  case v of
    low(longint)..-1: result:=-1;
    0: result:=0;
    1..high(longint): result:=1;
  end;
end;

function Arm64(v: int64): longint;
begin
  result:=-99;
  case v of
    low(int64)..-1: result:=-1;
    0: result:=0;
    1..high(int64): result:=1;
  end;
end;

function AboveLow32(v: longint): boolean;
begin
  result:=v>low(longint);
end;

function AtLow32(v: longint): boolean;
begin
  result:=v<=low(longint);
end;

function AboveLow64(v: int64): boolean;
begin
  result:=v>low(int64);
end;

function AtLow64(v: int64): boolean;
begin
  result:=v<=low(int64);
end;

function NegBounds32(v: longint): longint;
begin
  if v < -$1000000 then
    result:=0
  else if v < -$fff000 then
    result:=1
  else if v < -4097 then
    result:=2
  else if v < -4096 then
    result:=3
  else if v < -4095 then
    result:=4
  else
    result:=5;
end;

function NegBounds64(v: int64): longint;
begin
  if v < -$1000000 then
    result:=0
  else if v < -$fff000 then
    result:=1
  else if v < -4097 then
    result:=2
  else if v < -4096 then
    result:=3
  else if v < -4095 then
    result:=4
  else
    result:=5;
end;

function IsBit31Set(s: TSmallSet32): boolean;
begin
  result:=s=[31];
end;

function IsFullSet32(s: TSmallSet32): boolean;
begin
  result:=s=[0..31];
end;

procedure Check(row: longint; ok: boolean);
begin
  if not ok then
    begin
      writeln('row ', row, ' wrong');
      inc(Failed);
    end;
end;

const
  vals32: array[0..6] of longint = (low(longint), low(longint)+1, -1, 0, 1, high(longint)-1, high(longint));
  vals64: array[0..6] of int64 = (low(int64), low(int64)+1, -1, 0, 1, high(int64)-1, high(int64));
  arms: array[0..6] of longint = (-1, -1, -1, 0, 1, 1, 1);
  negvals: array[0..5] of longint = (-$1000001, -$1000000, -$fff000, -4097, -4096, -4095);
var
  i: longint;
begin
  for i:=low(vals32) to high(vals32) do
    begin
      Check(i, Arm32(vals32[i])=arms[i]);
      Check(10+i, Arm64(vals64[i])=arms[i]);
      Check(20+i, AboveLow32(vals32[i])=(i>0));
      Check(30+i, AtLow32(vals32[i])=(i=0));
      Check(40+i, AboveLow64(vals64[i])=(i>0));
      Check(50+i, AtLow64(vals64[i])=(i=0));
    end;
  for i:=low(negvals) to high(negvals) do
    begin
      Check(60+i, NegBounds32(negvals[i])=i);
      Check(70+i, NegBounds64(negvals[i])=i);
    end;
  Check(80, IsBit31Set([31]));
  Check(81, not IsBit31Set([30]));
  Check(82, IsFullSet32([0..31]));
  Check(83, not IsFullSet32([0..30]));
  if Failed<>0 then
    halt(1);
  writeln('ok');
end.
