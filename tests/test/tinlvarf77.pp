{ %fail }
{ %expectmsgs=2003 }

{ an inline variable takes no "public name" }
program tinlvarf77;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Test;
begin
  var x: LongInt public name 'foo';
end;

begin
  Test;
end.
