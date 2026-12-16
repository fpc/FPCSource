{ %OPT=-O2 }

{ OptPass2Movx reduced the chain below to byte size and removed the
  first movzbl, but kept the final movzwl:

    xorb   $85,%al
    movzwl %ax,%eax    <- reads the undefined upper byte of %ax

  (see #42036, part 6) }

program tmovzx1;

{$mode objfpc}

function f1(a: Cardinal): Cardinal; noinline;
begin
  a := Byte(a);
  a := a xor $55;
  a := Word(a);
  result := a;
end;

function f2(a: Cardinal): Cardinal; noinline;
begin
  a := Byte(a);
  a := a and $7f;
  a := a or $1;
  a := Word(a);
  result := a;
end;

begin
  if f1($12345678) <> $2D then
    halt(1);
  if f2($123456F8) <> $79 then
    halt(2);
  writeln('ok');
end.
