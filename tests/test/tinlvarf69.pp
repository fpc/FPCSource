{ %fail }
{ %expectmsgs=2003 }

{ an inline variable takes no "deprecated" }
program tinlvarf69;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Test;
begin
  var x: LongInt deprecated;
end;

begin
  Test;
end.
