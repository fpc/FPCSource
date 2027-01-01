{ %fail }
{ %expectmsgs=2003 }

{ an inline variable takes no "section" }
program tinlvarf81;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Test;
begin
  var x: LongInt section '.foo';
end;

begin
  Test;
end.
