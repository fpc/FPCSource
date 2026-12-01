{ %FAIL }
{ %EXPECTMSGS=3188 }
{ %target=linux }
{ %cpu=i386,x86_64,m68k,sparc,sparc64 }

{ on these targets safecall clears the stack as C does and passes an array of
  const as C's, so it must be the last parameter, as with cdecl (it was accepted,
  and on x86_64 a call through it stopped the compiler with an internal error) }

program taocnotlast2;

{$mode delphi}

type
  tproc = procedure(a: longint; const b: array of const; c: longint); safecall;

var
  p: tproc;

begin
  p := nil;
  if assigned(p) then
    p(1, [2], 3);
end.
