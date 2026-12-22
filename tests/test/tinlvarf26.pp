{ %fail }
{ %expectmsgs=5002 }

{ an inline variable cannot redeclare the variable of an enclosing for var loop }
program tinlvarf26;

{$mode delphi}
{$modeswitch inlinevars}

begin
  for var i := 1 to 2 do
    begin
      var i := 5;
      writeln(i);
    end;
end.
