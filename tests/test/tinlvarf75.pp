{ %fail }
{ %expectmsgs=2003 }

{ an inline variable takes no "external" }
program tinlvarf75;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Test;
begin
  var x: LongInt external name 'foo';
end;

begin
  Test;
end.
