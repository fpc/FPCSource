{ %OPT=-O2 }
{ "Result := x = c; if Result then x := 0": the jump that tests Result reads the
  flags of the comparison once the TEST of Result is removed; when the branch
  then becomes a CMOV of zero, the zero must not be made by an instruction that
  changes those flags }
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

var
  Count: longint;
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
  writeln('ok');
end.
