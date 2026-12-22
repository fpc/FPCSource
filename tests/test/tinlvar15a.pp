{ inline variables: outside the TP and Delphi modes a procedural variable without
  parentheses is not called, so an inferred variable takes its procedural type }
program tinlvar15a;

{$mode objfpc}
{$modeswitch inlinevars}

type
  TCheck = function: LongInt of object;

  TCounter = class
    Calls: LongInt;
    function Check: LongInt;
  end;

function TCounter.Check: LongInt;
begin
  Inc(Calls);
  Result := 7;
end;

var
  gCounter: TCounter;
  lCheck: TCheck;
begin
  gCounter := TCounter.Create;
  lCheck := @gCounter.Check;
  var lA := lCheck;
  if (gCounter.Calls <> 0) or (SizeOf(lA) <> SizeOf(TCheck)) then
    Halt(1);
  if lA() <> 7 then
    Halt(2);
  gCounter.Free;
  WriteLn('ok');
end.
