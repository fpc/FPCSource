{ %fail }
{ %expectmsgs=2003 }

{ an inline variable takes no "platform" }
program tinlvarf71;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Test;
begin
  var x: LongInt platform;
end;

begin
  Test;
end.
