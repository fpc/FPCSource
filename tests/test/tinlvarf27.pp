{ %fail }
{ %expectmsgs=5000 }

{ an inline variable declared as the single statement of an if is not visible after it }
program tinlvarf27;

{$mode delphi}
{$modeswitch inlinevars}

begin
  if paramcount = 0 then
    var i := 1;
  writeln(i);
end.
