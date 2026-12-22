{ %fail }
{ %expectmsgs=4052 }

{ an inline constant is not a constant expression: not a case label (as in Delphi) }
program tinlvarf31;

{$mode delphi}
{$modeswitch inlinevars}

begin
  const n = 5;
  case paramcount of
    n: writeln(n);
  end;
end.
