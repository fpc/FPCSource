{ %FAIL }
{ %CPU=x86_64 }
{ %TARGET=win64 }
{ %EXPECTMSGS=7012 }
{ .PARAMS needs its count: an empty one is not 0 }
program tasmpseudom;

{$mode delphi}
{$asmmode intel}

procedure p;
asm
  .PARAMS
end;

begin
  p;
end.
