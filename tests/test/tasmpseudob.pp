{ %FAIL }
{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %EXPECTMSGS=7152 }
{ a nostackframe routine has no prologue for .PUSHNV to describe }
program tasmpseudob;

{$mode delphi}
{$asmmode intel}

procedure p; assembler; nostackframe;
asm
  .PUSHNV RBX
end;

begin
  p;
end.
