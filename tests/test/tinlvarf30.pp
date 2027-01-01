{ %fail }
{ %expectmsgs=3203 }

{ for var loops need the inlinevars modeswitch, which mode objfpc does not enable }
program tinlvarf30;

{$mode objfpc}

begin
  for var i := 1 to 2 do
    writeln(i);
end.
