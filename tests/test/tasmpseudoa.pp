{ %FAIL }
{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %EXPECTMSGS=7151 }
{ a frame pseudo-op belongs to a pure assembler routine: an assembler block in a Pascal routine has no prologue of its own for it to describe }
program tasmpseudoa;

{$mode delphi}
{$asmmode intel}

procedure p;
begin
  asm
    .PUSHNV RBX
  end;
end;

begin
  p;
end.
