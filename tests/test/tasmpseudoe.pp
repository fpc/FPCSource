{ %FAIL }
{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %EXPECTMSGS=7113 }
{ pushing RSP is no way to save it (Delphi accepts it and writes a meaningless unwind code) }
program tasmpseudoe;

{$mode delphi}
{$asmmode intel}

procedure p;
asm
  .PUSHNV RSP
end;

begin
  p;
end.
