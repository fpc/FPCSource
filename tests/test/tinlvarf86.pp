{ %fail }
{ %expectmsgs=2003 }

{ an inline constant takes no hint directive }
program tinlvarf86;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Test;
begin
  const c = 1 deprecated;
end;

begin
  Test;
end.
