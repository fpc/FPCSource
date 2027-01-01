{ %fail }
{ %expectmsgs=3383 }

{ outside the Delphi modes an inline variable cannot be the single statement of a "then" with an "else" }
program tinlvarf87;

{$mode objfpc}
{$modeswitch inlinevars}

begin
  if paramcount = 0 then var i := 1 else writeln;
end.
