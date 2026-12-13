{ %FAIL }
{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %EXPECTMSGS=7152 }
{ .PARAMS in a nostackframe routine: no prologue allocates the area }
program tasmpseudop;

{$mode delphi}
{$asmmode intel}

procedure p; assembler; nostackframe;
asm
  .PARAMS 4
end;

begin
  p;
end.
