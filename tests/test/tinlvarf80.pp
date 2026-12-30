{ %fail }
{ %expectmsgs=5000 }

{ an inline variable takes no "export", also not after the semicolon }
program tinlvarf80;

{$mode objfpc}
{$modeswitch inlinevars}

procedure Test;
begin
  var x: LongInt;
  export;
end;

begin
  Test;
end.
