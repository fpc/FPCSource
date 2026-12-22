{ %fail }
{ %expectmsgs=5000 }

{ an inline variable declared as the single statement of an else is not visible after it }
program tinlvarf33;

{$mode delphi}
{$modeswitch inlinevars}

begin
  if paramcount > 0 then
    writeln
  else
    var i := 1;
  writeln(i);
end.
