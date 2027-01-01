{ %fail }
{ %expectmsgs=4004 }

{ an inline constant without storage cannot be assigned }
program tinlvarf56;

{$mode objfpc}
{$modeswitch inlinevars}

begin
  const K = 50;
  K := 51;
end.
