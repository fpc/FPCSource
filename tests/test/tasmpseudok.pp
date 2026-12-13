{ %FAIL }
{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %EXPECTMSGS=7151 }
{ .PARAMS in an assembler block of a Pascal routine }
program tasmpseudok;

{$mode delphi}
{$asmmode intel}

procedure p;
begin
  asm
    .PARAMS 4
  end;
end;

begin
  p;
end.
