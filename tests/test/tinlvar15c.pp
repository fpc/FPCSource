{ %FAIL }
{ %EXPECTMSGS=4001 }
{ inline variables: an upper "for var" bound that is a procedural variable whose function
  returns a procedural type is not called twice to make an ordinal; it is refused, as Delphi
  refuses it }
program tinlvar15c;

{$mode delphi}
{$modeswitch inlinevars}

type
  TCheck = function: LongInt of object;
  TMaker = function: TCheck of object;

  TCounter = class
    function Check: LongInt;
    function MakeCheck: TCheck;
  end;

function TCounter.Check: LongInt;
begin
  Result := 7;
end;

function TCounter.MakeCheck: TCheck;
begin
  Result := Check;
end;

var
  gCounter: TCounter;
  lMaker: TMaker;
begin
  gCounter := TCounter.Create;
  lMaker := gCounter.MakeCheck;
  for var lI := 1 to lMaker do
    ;
  gCounter.Free;
end.
