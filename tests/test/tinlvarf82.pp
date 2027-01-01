{ %fail }
{ %expectmsgs=5000 }

{ an inline variable takes no "section", also not after the semicolon }
program tinlvarf82;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Test;
begin
  var x: LongInt;
  section '.foo';
end;

begin
  Test;
end.
