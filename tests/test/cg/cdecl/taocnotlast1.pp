{ %FAIL }
{ %EXPECTMSGS=3188 }
{ %cpu=i386,x86_64,arm,aarch64,powerpc,powerpc64,riscv32,riscv64,loongarch64 }

{ mwpascal passes an array of const as C does, so it must be the last
  parameter, as with cdecl (it was accepted, and on i386 and x86_64 a call
  through it stopped the compiler with an internal error) }

program taocnotlast1;

{$mode delphi}

type
  tproc = procedure(a: longint; const b: array of const; c: longint); mwpascal;

var
  p: tproc;

begin
  p := nil;
  if assigned(p) then
    p(1, [2], 3);
end.
