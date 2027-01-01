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

{ the 32 bit result of an operation or a load is used as a 64 bit value }
{$push}
{$Q-,R-}
function g1(a, b, op: LongInt): Int64; noinline;
var
  x: LongInt;
begin
  case op of
    0: x := a + b;
    1: x := a - b;
    2: x := a * b;
    3: x := a shl b;
    4: x := -a;
    5: x := a + 100000;
    6: x := a shl 4;
    7: x := a shr b;
  else
    x := not a;
  end;
  result := x;
end;

function g2(p: PLongInt; i: LongInt): Int64; noinline;
begin
  i := i - p[0];
  result := Int64(p[i]) + i;
end;

function g3(p: PCardinal): Int64; noinline;
var
  c: Cardinal;
  x: LongInt;
begin
  c := p^;
  x := LongInt(c);
  result := Int64(c) * 2 + x;
end;

{ the extended value and the operand are both used afterwards }
function g4(a, b: LongInt): Int64; noinline;
var
  x: LongInt;
  y: Int64;
begin
  x := a + b;
  y := x;
  x := x + b;
  result := y * 3 + x;
end;
{$pop}

procedure check64(got, expected: Int64; nr: LongInt);
begin
  if got <> expected then
    begin
      writeln('error ', nr, ': got ', got, ', expected ', expected);
      halt(nr);
    end;
end;

procedure check(got, expected: LongInt; nr: LongInt);
begin
  if got <> expected then
    begin
      writeln('error ', nr, ': got ', got, ', expected ', expected);
      halt(nr);
    end;
end;

const
  values: array[0..1] of LongInt = (LongInt($7FFFFFFF), 5);
  card: Cardinal = $FFFFFFFF;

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

  check64(g1(high(LongInt), 1, 0), low(LongInt), 20);
  check64(g1(low(LongInt), 1, 1), high(LongInt), 21);
  check64(g1($10001, $10001, 2), $20001, 22);
  check64(g1($C0000, 12, 3), LongInt($C0000000), 23);
  check64(g1(low(LongInt), 0, 4), low(LongInt), 24);
  check64(g1(high(LongInt), 0, 5), -2147383649, 25);
  check64(g1($18000000, 0, 6), LongInt($80000000), 26);
  check64(g1(-1, 1, 7), high(LongInt), 27);
  check64(g1(5, 0, 8), -6, 28);
  check64(g2(@values[0], low(LongInt)), 6, 29);
  check64(g3(@card), 8589934589, 30);
  check64(g4(high(LongInt), 1), -8589934591, 31);

  writeln('ok');
end.
