{ %fail }
{ %expectmsgs=3383 }

{ outside the Delphi modes an inline variable cannot be the single statement of an "else" }
program tinlvarf88;

{$mode objfpc}
{$modeswitch inlinevars}

begin
  if paramcount = 0 then writeln else var i := 1;
end.
