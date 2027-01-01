{ %fail }
{ %expectmsgs=5000 }

{ an inline constant without storage is visible in its block only }
program tinlvarf58;

{$mode objfpc}
{$modeswitch inlinevars}

begin
  begin
    const K = 50;
    writeln(K);
  end;
  writeln(K);
end.
