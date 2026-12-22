{ %fail }
{ %expectmsgs=5000 }

{ an inline variable declared as a case arm is not visible after it }
program tinlvarf37;

{$mode delphi}
{$modeswitch inlinevars}

begin
  case paramcount of
    0: var i := 1;
  end;
  writeln(i);
end.
