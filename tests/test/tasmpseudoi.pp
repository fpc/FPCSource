{ %FAIL }
{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %EXPECTMSGS=7013 }
{ .PARAMS takes a constant expression }
program tasmpseudoi;

{$mode delphi}
{$asmmode intel}

var
  n: longint;

procedure p;
asm
  .PARAMS n
end;

begin
  p;
end.
