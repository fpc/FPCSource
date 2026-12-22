{ %fail }
{ %expectmsgs=5000 }

{ an inline variable declared as the single statement of a while is not visible after it }
program tinlvarf34;

{$mode delphi}
{$modeswitch inlinevars}

begin
  while paramcount > 0 do
    var i := 1;
  writeln(i);
end.
