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

var
  d: Int64;
begin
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
  WriteLn('ok');
end.
