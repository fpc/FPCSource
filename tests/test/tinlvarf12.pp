{ %fail }
{ %expectmsgs=5000 }

{ an inline variable is not visible after the end of its block }
program tinlvarf12;

{$mode delphi}
{$modeswitch inlinevars}

begin
  begin
    var i := 1;
    writeln(i);
  end;
  writeln(i);
end.
