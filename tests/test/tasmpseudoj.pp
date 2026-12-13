{ %FAIL }
{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %EXPECTMSGS=7152 }
{ .SAVENV in a nostackframe routine: no prologue saves it }
program tasmpseudoj;

{$mode delphi}
{$asmmode intel}

procedure p; assembler; nostackframe;
asm
  .SAVENV XMM6
end;

begin
  p;
end.
