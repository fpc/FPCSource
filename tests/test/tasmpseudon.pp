{ %FAIL }
{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %EXPECTMSGS=6043 }
{ the saved XMM registers and the padding come on top of locals at the largest size allowed }
program tasmpseudon;

{$mode delphi}
{$asmmode intel}

procedure p;
var
  l: array[0..$7FFFFFEF] of byte;
asm
  .SAVENV XMM6
  lea rax, l
end;

begin
  p;
end.
