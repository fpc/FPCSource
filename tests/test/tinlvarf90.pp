{ %fail }
{ %expectmsgs=3383 }

{ outside the Delphi modes an inline variable cannot be the single statement of a for }
program tinlvarf90;

{$mode objfpc}
{$modeswitch inlinevars}

var
  k: longint;

begin
  for k := 1 to 2 do var i := k;
end.
