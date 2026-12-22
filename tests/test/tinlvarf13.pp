{ %fail }
{ %expectmsgs=4032 }

{ an inline constant cannot be assigned }
program tinlvarf13;

{$mode delphi}
{$modeswitch inlinevars}

begin
  const c: longint = 1;
  c := 2;
end.
