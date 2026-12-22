{ %fail }
{ %expectmsgs=3203 }

{ for var loops need the inlinevars modeswitch }
program tinlvarf30;

{$mode delphi}

begin
  for var i := 1 to 2 do
    writeln(i);
end.
