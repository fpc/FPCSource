{ %fail }
{ %expectmsgs=5000 }

{ the variable of a for var loop is not visible after the loop }
program tinlvarf20;

{$mode delphi}
{$modeswitch inlinevars}

begin
  for var i := 1 to 3 do
    writeln(i);
  writeln(i);
end.
