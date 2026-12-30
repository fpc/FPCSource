{ %FAIL }
program tinlvarf55;

{ mode objfpc: "for var x in [..]" over characters iterates over a set, which has no duplicates }

{$mode objfpc}
{$modeswitch inlinevars}

begin
  for var c in ['c', 'a', 'a'] do
    Writeln(c);
end.
