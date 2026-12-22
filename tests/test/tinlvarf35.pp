{ %fail }
{ %expectmsgs=5000 }

{ an inline variable declared as the single statement of a for is not visible after it }
program tinlvarf35;

{$mode delphi}
{$modeswitch inlinevars}

var
  k: longint;

begin
  for k := 1 to 2 do
    var i := k;
  writeln(i);
end.
