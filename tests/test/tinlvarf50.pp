{ %fail }
{ %expectmsgs=5002 }

{ an inline variable cannot have the name of a local type }
program tinlvarf50;

{$mode delphi}
{$modeswitch inlinevars}

procedure Run;
type
  TNum = longint;
begin
  var TNum := 1;
end;

begin
  Run;
end.
