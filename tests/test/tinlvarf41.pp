{ %fail }
{ %expectmsgs=2003 }

{ an inline variable needs a type or an initial value }

{$mode objfpc}
{$modeswitch inlinevars}

procedure test;
begin
  var x;
end;

begin
  test;
end.
