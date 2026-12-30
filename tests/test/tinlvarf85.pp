{ %fail }
{ %expectmsgs=2003 }

{ an inline variable with an initial value takes no hint directive }
program tinlvarf85;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Test;
begin
  var x := 1 deprecated;
end;

begin
  Test;
end.
