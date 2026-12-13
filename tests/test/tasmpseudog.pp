{ %FAIL }
{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %EXPECTMSGS=2003 }
{ one register to a line }
program tasmpseudog;

{$mode delphi}
{$asmmode intel}

procedure p;
asm
  .PUSHNV RBX, RSI
end;

begin
  p;
end.
