{ %fail }
{ %expectmsgs=3383 }

{ outside the Delphi modes an inline variable cannot be the single statement of an if }
program tinlvarf96;

{$mode tp}
{$modeswitch inlinevars}

begin
  if paramcount = 0 then var i := 1;
end.
