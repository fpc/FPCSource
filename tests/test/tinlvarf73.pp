{ %fail }
{ %expectmsgs=2003 }

{ an inline variable takes no "cvar" }
program tinlvarf73;

{$mode objfpc}
{$modeswitch inlinevars}
{$modeswitch cvar}

procedure Test;
begin
  var x: LongInt cvar;
end;

begin
  Test;
end.
