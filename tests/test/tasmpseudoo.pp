{ %FAIL }
{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %EXPECTMSGS=6043 }
{ the frame with its pushes and the return address must fit the 32-bit displacements that address it }
program tasmpseudoo;

{$mode delphi}
{$asmmode intel}

procedure p;
var
  l: array[0..$7FFFFFDF] of byte;
asm
  .PUSHNV RBX
  .PUSHNV RSI
  .PUSHNV RDI
  .PUSHNV R12
  .PUSHNV R13
  .PUSHNV R14
  lea rax, l
end;

begin
  p;
end.
