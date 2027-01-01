{ %fail }
{ %expectmsgs=2003 }

{ an inline variable takes no "volatile", also not after the semicolon }
program tinlvarf84;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Test;
begin
  var x: LongInt;
  volatile;
end;

begin
  Test;
end.
