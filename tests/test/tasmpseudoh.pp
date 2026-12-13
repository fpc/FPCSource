{ %FAIL }
{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %EXPECTMSGS=7113 }
{ .PUSHNV takes a 64-bit register }
program tasmpseudoh;

{$mode delphi}
{$asmmode intel}

procedure p;
asm
  .PUSHNV EBX
end;

begin
  p;
end.
