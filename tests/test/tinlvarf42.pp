{ %fail }
{ %expectmsgs=2003 }

{ an inline constant needs a value }

{$mode objfpc}
{$modeswitch inlinevars}

procedure test;
begin
  const x;
end;

begin
  test;
end.
