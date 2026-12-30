{ %fail }
{ %expectmsgs=5002 }

{ an inline variable cannot have the name of a local constant }
program tinlvarf51;

{$mode delphi}
{$modeswitch inlinevars}

procedure Run;
const
  Num = 2;
begin
  var Num := 1;
end;

begin
  Run;
end.
