{ %FAIL }
{ %EXPECTMSGS=3026 }
{ inline variables: a function variable that needs an argument is called without one when it
  initializes an inferred variable, which is refused, as Delphi refuses it }
program tinlvar15b;

{$mode delphi}
{$modeswitch inlinevars}

type
  TWithParam = function(aValue: LongInt): LongInt of object;

  TCounter = class
    function Twice(aValue: LongInt): LongInt;
  end;

function TCounter.Twice(aValue: LongInt): LongInt;
begin
  Result := 2 * aValue;
end;

var
  gCounter: TCounter;
  lF: TWithParam;
begin
  gCounter := TCounter.Create;
  lF := gCounter.Twice;
  var lA := lF;
  gCounter.Free;
end.
