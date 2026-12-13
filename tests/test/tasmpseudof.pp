{ %FAIL }
{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %EXPECTMSGS=7113 }
{ .SAVENV saves an XMM register, not a YMM one (Delphi refuses it too) }
program tasmpseudof;

{$mode delphi}
{$asmmode intel}

procedure p;
asm
  .SAVENV YMM6
end;

begin
  p;
end.
