{ %FAIL }
{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %EXPECTMSGS=7153 }
{ the compiler writes the unwind data of a routine using the frame pseudo-ops itself, so SEH directives cannot follow them }
program tasmpseudoc;

{$mode delphi}
{$asmmode intel}

procedure p;
asm
  .PUSHNV RBX
  .seh_pushreg rsi
end;

begin
  p;
end.
