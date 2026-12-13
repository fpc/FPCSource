{ %FAIL }
{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %EXPECTMSGS=7153 }
{ nor can the frame pseudo-ops follow SEH directives }
program tasmpseudod;

{$mode delphi}
{$asmmode intel}

procedure p;
asm
  .seh_endprologue
  .PARAMS 4
end;

begin
  p;
end.
