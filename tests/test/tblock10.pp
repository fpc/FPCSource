{ %target=darwin,iphonesim}
{ %skipcpu=powerpc,powerpc64 }

{ the program symbol is hidden (Delphi mode) and the routine has a parameter
  with its own name: the block invoke wrapper can call it only if it is
  qualified with the program name }
program tblock10;

{$mode delphi}
{$modeswitch cblocks}

type
  TMyBlock = reference to procedure(l: longint); cdecl; cblock;

var
  tblock10: longint;

procedure Foo(Foo: longint); cdecl;
  begin
    tblock10:=Foo;
  end;

var
  b: TMyBlock;
begin
  b:=Foo;
  b(5);
  if tblock10<>5 then
    halt(1);
  writeln('ok');
end.
