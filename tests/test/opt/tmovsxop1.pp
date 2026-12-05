{ %OPT=-O2 }

{ MovxOp2Op 2 turned

    movsbl %al,%eax
    orl    $128,%eax

  into

    orb    $128,%al
    movsbl %al,%eax

  which gives different upper bits (see #42036, part 3) }

program tmovsxop1;

{$mode objfpc}

function f1(a: ShortInt): LongInt; noinline;
var
  x: LongInt;
begin
  x := a;
  x := x and $FF;
  result := x;
end;

function f2(a: ShortInt): LongInt; noinline;
var
  x: LongInt;
begin
  x := a;
  x := x xor $80;
  result := x;
end;

function f3(a: ShortInt): LongInt; noinline;
var
  x: LongInt;
begin
  x := a;
  x := x or $80;
  result := x;
end;

function f4(a: SmallInt): LongInt; noinline;
var
  x: LongInt;
begin
  x := a;
  x := x xor $FFFF;
  result := x;
end;

function f5(a: SmallInt): LongInt; noinline;
var
  x: LongInt;
begin
  x := a;
  x := x or $8000;
  result := x;
end;

{ the highest bit of the constant is clear, this can be done with a byte operation }
function f6(a: ShortInt): LongInt; noinline;
var
  x: LongInt;
begin
  x := a;
  x := x or $41;
  result := x;
end;

procedure check(got, expected: LongInt; nr: LongInt);
begin
  if got <> expected then
    begin
      writeln('error ', nr, ': got ', got, ', expected ', expected);
      halt(nr);
    end;
end;

begin
  check(f1(-1), 255, 1);
  check(f1(5), 5, 2);
  check(f1(-128), 128, 3);

  check(f2(-1), -129, 4);
  check(f2(5), 133, 5);
  check(f2(-128), -256, 6);
  check(f2(127), 255, 7);

  check(f3(-1), -1, 8);
  check(f3(5), 133, 9);
  check(f3(127), 255, 10);

  check(f4(-1), -65536, 11);
  check(f4(5), 65530, 12);
  check(f4(-32768), -32769, 13);

  check(f5(-1), -1, 14);
  check(f5(5), 32773, 15);

  check(f6(-1), -1, 16);
  check(f6(5), 69, 17);
  check(f6(-128), -63, 18);

  writeln('ok');
end.
