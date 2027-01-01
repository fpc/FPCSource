{ %fail }
{ %expectmsgs=5000 }

{ an inline variable takes no "platform", also not after the semicolon }
program tinlvarf72;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Test;
begin
  var x: LongInt;
  platform;
end;

begin
  Test;
end.
