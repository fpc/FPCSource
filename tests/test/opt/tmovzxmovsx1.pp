{ %OPT=-O2 }

{ OptPass2Movx (MovzMovsxd2MovzNop) removed the movslq in

    movzbl %dil,%eax
    shll   $6,%eax
    subl   $1,%eax
    movslq %eax,%rax

  although the value might be negative (see #42036, part 7) }

program tmovzxmovsx1;

{$mode objfpc}

{ Explicitly disable range and overflow checking }
{$R-}
{$Q-}

function f1(a: Byte): Int64; noinline;
var
  x: LongInt;
begin
  x := a;
  x := x shl 6;
  x := x - 1;
  result := x;
end;

function f2(a: Byte): Int64; noinline;
var
  x: LongInt;
begin
  x := a;
  x := x - 1;
  result := x;
end;

function f3(a: Byte): Int64; noinline;
var
  x: LongInt;
begin
  x := a;
  x := x + $7FFFFF80;
  result := x;
end;

function f4(a: Byte): LongInt; noinline;
var
  x: SmallInt;
begin
  x := a;
  x := x - 1;
  result := x;
end;

{ the value is never negative, the sign extension can be removed }
function f5(a: Byte): Int64; noinline;
var
  x: LongInt;
begin
  x := a;
  x := x shl 6;
  result := x;
end;

procedure check(got, expected: Int64; nr: LongInt);
begin
  if got <> expected then
    begin
      writeln('error ', nr, ': got ', got, ', expected ', expected);
      halt(nr);
    end;
end;

begin
  check(f1(0), -1, 1);
  check(f1(1), 63, 2);
  check(f1($FF), 16319, 3);

  check(f2(0), -1, 4);
  check(f2(5), 4, 5);

  check(f3($FF), -2147483521, 6);
  check(f3(0), 2147483520, 7);

  check(f4(0), -1, 8);
  check(f4(5), 4, 9);

  check(f5($FF), 16320, 10);
  check(f5(1), 64, 11);

  writeln('ok');
end.
