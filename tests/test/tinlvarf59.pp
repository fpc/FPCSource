{ %fail }
{ %expectmsgs=5002 }

{ two inline constants of one name in one block }
program tinlvarf59;

{$mode objfpc}
{$modeswitch inlinevars}

begin
  const K = 50;
  const K = 51;
  writeln(K);
end.
