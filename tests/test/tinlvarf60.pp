{ %fail }
{ %expectmsgs=4052 }

{ an inline constant with a run time value is not a constant expression: not a case label }
program tinlvarf60;

{$mode objfpc}
{$modeswitch inlinevars}

begin
  const n = paramcount * 2;
  case paramcount of
    n: writeln(n);
  end;
end.
