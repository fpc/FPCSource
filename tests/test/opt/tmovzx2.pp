{ %OPT=-O2 }

{ OptPass2Movx narrowed the chains below to byte (or word) size although
  a right shift moves bits from above that size down, e.g. (Movzx2Mov 1a)

    movb   %dil,%al
    shlb   $4,%al        <- loses the upper bits
    shrb   $2,%al
    movzbl %al,%eax

  (see #42036, part 9), or turned a sar on a zero-extended value into a sar
  on a byte that might have its sign bit set }

program tmovzx2;

{$mode objfpc}

{ shl followed by shr }
function f1(a: Cardinal): Cardinal; noinline;
var
  x: Cardinal;
begin
  x := Byte(a);
  x := x shl 4;
  x := x shr 2;
  result := Byte(x);
end;

{ the same with word size }
function f2(a: Cardinal): Cardinal; noinline;
var
  x: Cardinal;
begin
  x := Word(a);
  x := x shl 4;
  x := x shr 6;
  result := Word(x);
end;

{ add carrying beyond the byte, followed by shr }
function f3(a: Cardinal): Cardinal; noinline;
var
  x: Cardinal;
begin
  x := Byte(a);
  x := x + $F0;
  x := x shr 4;
  result := Byte(x);
end;

{ sar on the zero-extended value: the value is not negative, but its lower
  byte might be }
function f4(a: Cardinal): Cardinal; noinline;
var
  x: LongInt;
begin
  x := Byte(a);
  x := SarLongint(x, 1);
  result := Byte(x);
end;

{ shl followed by sar }
function f5(a: Cardinal): Cardinal; noinline;
var
  x: LongInt;
begin
  x := Byte(a);
  x := x shl 4;
  x := SarLongint(x, 2);
  result := Byte(x);
end;

procedure check(got, expected: Cardinal; nr: LongInt);
begin
  if got <> expected then
    begin
      writeln('error ', nr, ': got $', hexstr(got, 8), ', expected $', hexstr(expected, 8));
      halt(nr);
    end;
end;

begin
  check(f1($FF), $FC, 1);
  check(f1($80), $00, 2);
  check(f1($41), $04, 3);
  check(f1($12345678), $E0, 4);

  check(f2($FFFF), $3FFF, 5);
  check(f2($8001), $2000, 6);
  check(f2($12345678), $159E, 7);

  check(f3($FF), $1E, 8);
  check(f3($80), $17, 9);
  check(f3($12345678), $16, 10);

  check(f4($FF), $7F, 11);
  check(f4($80), $40, 12);
  check(f4($12345678), $3C, 13);

  check(f5($FF), $FC, 14);
  check(f5($80), $00, 15);
  check(f5($12345678), $E0, 16);

  writeln('ok');
end.
