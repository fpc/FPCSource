{ %FAIL }
{ %CPU=x86_64 }
{ %SKIPTARGET=win64 }
{ %EXPECTMSGS=7076 }
{ the frame pseudo-ops describe Win64 unwind data: on another x86_64 target they are not directives }
program tasmpseudot;

{$mode delphi}
{$asmmode intel}

procedure p; assembler;
asm
  .NOFRAME
end;

begin
  p;
end.
