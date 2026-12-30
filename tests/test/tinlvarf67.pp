{ %fail }
{ %expectmsgs=2003 }

{ an inline variable cannot be absolute }
program tinlvarf67;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Test;
var
  g: LongInt;
begin
  var x: LongInt absolute g;
end;

begin
  Test;
end.
