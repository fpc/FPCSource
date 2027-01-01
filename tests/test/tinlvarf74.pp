{ %fail }
{ %expectmsgs=5000 }

{ an inline variable takes no "cvar", also not after the semicolon }
program tinlvarf74;

{$mode objfpc}
{$modeswitch inlinevars}
{$modeswitch cvar}

procedure Test;
begin
  var x: LongInt;
  cvar;
end;

begin
  Test;
end.
