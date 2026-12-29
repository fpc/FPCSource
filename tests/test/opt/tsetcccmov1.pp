{ %OPT=-O2 }
{ "Result := x = c; if Result then x := 0": the jump that tests Result reads the
  flags of the comparison once the TEST of Result is removed; when the branch
  then becomes a CMOV of zero, the zero must not be made by an instruction that
  changes those flags; nor may the test be done in the register of an operand
  that is stored before it }
program tsetcccmov1;

{$mode objfpc}

function EndScope(var aCount: longint): boolean;
var
  lOld, lNew: longint;
begin
  repeat
    lOld := aCount;
    lNew := lOld - 4;
    Result := lNew = 1;
    if Result then
      lNew := 0;
  until InterlockedCompareExchange(aCount, lNew, lOld) = lOld;
end;

function EndScopeInverted(var aCount: longint): boolean;
var
  lOld, lNew: longint;
begin
  repeat
    lOld := aCount;
    lNew := lOld - 4;
    Result := lNew <> 1;
    if not Result then
      lNew := 0;
  until InterlockedCompareExchange(aCount, lNew, lOld) = lOld;
end;

{$push}{$optimization level3}
function StoreFactor(p, q: plongint; a, b: longint): longint;
var
  x, y: longint;
begin
  x := p^;
  y := q^;
  x := x * y;
  p^ := y;
  if x = 0 then
    x := a
  else
    x := b;
  Result := x;
end;
{$pop}

var
  Count, Factor: longint;
begin
  { rows 1 and 2: no reset is due, so the count must keep its new value }
  Count := 9;
  if EndScope(Count) or (Count <> 5) then
    begin
      writeln('row 1: ', Count);
      halt(1);
    end;
  Count := 9;
  if not EndScopeInverted(Count) or (Count <> 5) then
    begin
      writeln('row 2: ', Count);
      halt(2);
    end;
  { rows 3 and 4: the reset is due and still happens }
  Count := 5;
  if not EndScope(Count) or (Count <> 0) then
    begin
      writeln('row 3: ', Count);
      halt(3);
    end;
  Count := 5;
  if EndScopeInverted(Count) or (Count <> 0) then
    begin
      writeln('row 4: ', Count);
      halt(4);
    end;
  { rows 5 and 6: the factor is stored, not the product }
  Count := 2;
  Factor := 5;
  if (StoreFactor(@Count, @Factor, 77, 40) <> 40) or (Count <> 5) then
    begin
      writeln('row 5: ', Count);
      halt(5);
    end;
  Count := 0;
  if (StoreFactor(@Count, @Factor, 77, 40) <> 77) or (Count <> 5) then
    begin
      writeln('row 6: ', Count);
      halt(6);
    end;
  writeln('ok');
end.
