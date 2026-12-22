{ %fail }
{ %expectmsgs=5000 }

{ a variable of a try part is not visible in its except part }
program tinlvarf28;

{$mode delphi}
{$modeswitch inlinevars}

begin
  try
    var i := 1;
  except
    writeln(i);
  end;
end.
