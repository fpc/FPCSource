{ %fail }
{ %expectmsgs=5002 }

{ an inline variable cannot have the name of a local label }
program tinlvarf52;

{$mode delphi}
{$modeswitch inlinevars}
{$goto on}

procedure Run;
label
  Again;
begin
Again:
  var Again := 1;
end;

begin
  Run;
end.
