{ %fail }
{ %expectmsgs=5000 }

{ an inline variable takes no "deprecated", also not after the semicolon }
program tinlvarf70;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Test;
begin
  var x: LongInt;
  deprecated;
end;

begin
  Test;
end.
