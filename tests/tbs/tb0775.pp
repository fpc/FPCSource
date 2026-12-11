{ %OPT=-O3 }
{ a global variable kept in a register must be initialized with zero even if
  only a part of it is written before it is read }
program tb0775;

type
  trec64 = record
    lo, hi : longint;
  end;

var
  x, y : int64;

begin
  { y occupies a register before x is used for the first time }
  y:=int64(paramcount+$12345678) shl 32;
  if y=0 then
    halt(1);
  trec64(x).lo:=paramcount+3;
  if x<>3 then
    halt(2);
  writeln('ok');
end.
