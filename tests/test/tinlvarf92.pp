{ %fail }
{ %expectmsgs=3383 }

{ outside the Delphi modes an inline variable cannot be the single statement of a case arm }
program tinlvarf92;

{$mode objfpc}
{$modeswitch inlinevars}

begin
  case paramcount of
    0: var i := 1;
  end;
end.
