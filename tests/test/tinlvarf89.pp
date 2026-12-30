{ %fail }
{ %expectmsgs=3383 }

{ outside the Delphi modes an inline variable cannot be the single statement of a while }
program tinlvarf89;

{$mode objfpc}
{$modeswitch inlinevars}

begin
  while paramcount > 0 do var i := 1;
end.
