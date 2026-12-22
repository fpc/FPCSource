{ %fail }
{ %expectmsgs=5000 }

{ a variable of a try part is not visible in its finally part }
program tinlvarf16;

{$mode delphi}
{$modeswitch inlinevars}

begin
  try
    var i := 1;
  finally
    writeln(i);
  end;
end.
