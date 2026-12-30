{ %fail }
{ %expectmsgs=5002 }

{ an inline variable cannot have the name of a nested routine }
program tinlvarf49;

{$mode delphi}
{$modeswitch inlinevars}

procedure Run;

  procedure Nested;
  begin
  end;

begin
  Nested;
  var Nested := 1;
end;

begin
  Run;
end.
