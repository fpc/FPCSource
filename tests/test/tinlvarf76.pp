{ %fail }
{ %expectmsgs=5000 }

{ an inline variable takes no "external", also not after the semicolon }
program tinlvarf76;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Test;
begin
  var x: LongInt;
  external name 'foo';
end;

begin
  Test;
end.
