{ %CPU=i386,x86_64 }
{ %OPT=-O2 -Os }
{ with -Os, the code generator uses inc/dec, so the peephole optimizer sees
  jcc/inc/dec; also included by tjccincdec2.pp }
{$mode objfpc}
program tjccincdec1;

{ a conditional inc/dec of memory must stay conditional: when the condition
  is false, the memory must not be accessed at all; a conditional inc/dec of
  a register must give the right value }

var
  x: longint = 0;

{ jcc/inc/dec of memory, carry forms (cmc and adc/sbb) and others }
procedure IncIfAbove(p: plongint; i, n: longword);
begin
  if n > i then
    Inc(p^);
end;

procedure DecIfAbove(p: plongint; i, n: longword);
begin
  if n > i then
    Dec(p^);
end;

procedure IncIfBelowOrEqual(p: plongint; i, n: longword);
begin
  if n <= i then
    Inc(p^);
end;

procedure IncIfAssigned(p: plongint);
begin
  if Assigned(p) then
    Inc(p^);
end;

procedure DecIfAssigned(p: plongint);
begin
  if Assigned(p) then
    Dec(p^);
end;

{ jcc/inc/dec of a register }
function IncIfZero(a, b: longint): longint;
begin
  result:=a;
  if b=0 then
    Inc(result);
end;

function DecIfZero(a, b: longint): longint;
begin
  result:=a;
  if b=0 then
    Dec(result);
end;

function IncRegIfAbove(a: longint; i, n: longword): longint;
begin
  result:=a;
  if n > i then
    Inc(result);
end;

function DecRegIfBelowOrEqual(a: longint; i, n: longword): longint;
begin
  result:=a;
  if n <= i then
    Dec(result);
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
  { the false cases get nil and must not touch it }
  IncIfAbove(@x, 0, 1);
  IncIfAbove(nil, 1, 0);
  Check(x = 1, 1);
  DecIfAbove(@x, 0, 1);
  DecIfAbove(nil, 1, 1);
  Check(x = 0, 2);
  IncIfBelowOrEqual(@x, 1, 1);
  IncIfBelowOrEqual(nil, 0, 1);
  Check(x = 1, 3);
  IncIfAssigned(@x);
  IncIfAssigned(nil);
  Check(x = 2, 4);
  DecIfAssigned(@x);
  DecIfAssigned(nil);
  Check(x = 1, 5);
  Check(IncIfZero(5, 0) = 6, 6);
  Check(IncIfZero(5, 1) = 5, 7);
  Check(DecIfZero(5, 0) = 4, 8);
  Check(DecIfZero(5, 1) = 5, 9);
  Check(IncRegIfAbove(5, 0, 1) = 6, 10);
  Check(IncRegIfAbove(5, 1, 0) = 5, 11);
  Check(DecRegIfBelowOrEqual(5, 1, 1) = 4, 12);
  Check(DecRegIfBelowOrEqual(5, 0, 1) = 5, 13);
  writeln('ok');
end.
