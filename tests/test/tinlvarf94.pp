{ %fail }
{ %expectmsgs=3383 }

{ outside the Delphi modes an inline constant cannot be the single statement of an if }
program tinlvarf94;

{$mode objfpc}
{$modeswitch inlinevars}

begin
  if paramcount = 0 then const c = 1;
end.
