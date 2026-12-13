{ %FAIL }
{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %EXPECTMSGS=7112 }
{ a .PARAMS count past the reader's guard against overflowing the area's size }
program tasmpseudos;

{$mode delphi}
{$asmmode intel}

procedure p;
asm
  .PARAMS 33554432
end;

begin
  p;
end.
