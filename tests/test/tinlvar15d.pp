{ %FAIL }
{ %EXPECTMSGS=4001 }
{ inline variables: as tinlvar15c, for a "downto" bound }
program tinlvar15d;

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
  for var lI := 10 downto lMaker do
    ;
  gCounter.Free;
end.
