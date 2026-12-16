{ %OPT=-O2 }

{ OptPass2Movx narrowed the chains below to byte (or word) size without
  truncating the constants, e.g.

    xorb   $511,%al

  which the internal assembler rejects with "byte value exceeds bounds"
  (see #42036, part 1) }

program tmovzx3;

{$mode objfpc}

{ Explicitly disable range check }
{$R-}

var
  gr: Cardinal;

{ shr followed by shl, becomes an and with $fffffffc }
function f1(a: Cardinal): Cardinal; noinline;
var
  x: Cardinal;
begin
  x := Byte(a);
  x := x shr 2;
  x := x shl 4;
  result := Byte(x);
end;

function f2(a: Cardinal): Cardinal; noinline;
var
  x: Cardinal;
begin
  x := Byte(a);
  x := x and $1F0;
  result := Byte(x);
end;

function f3(a: Cardinal): Cardinal; noinline;
var
  x: Cardinal;
begin
  x := Byte(a);
  x := x xor $1FF;
  result := Byte(x);
end;

function f4(a: Cardinal): Cardinal; noinline;
var
  x: Cardinal;
begin
  x := Byte(a);
  x := x or $F01;
  result := Byte(x);
end;

function f5(a: Cardinal): Cardinal; noinline;
var
  x: Cardinal;
begin
  x := Byte(a);
  x := x + $301;
  result := Byte(x);
end;

function f6(a: Cardinal): Cardinal; noinline;
var
  x: Cardinal;
begin
  x := Byte(a);
  x := x - $301;
  result := Byte(x);
end;

function f7(a: Cardinal): Cardinal; noinline;
var
  x: Cardinal;
begin
  x := Word(a);
  x := x + $12345;
  result := Word(x);
end;

function f8(a: Cardinal): Cardinal; noinline;
var
  x: Cardinal;
begin
  x := Word(a);
  x := x and $FFFF0FF0;
  result := Word(x);
end;

function f9(a: Cardinal): Cardinal; noinline;
var
  x: Cardinal;
begin
  x := Word(a);
  x := x shr 4;
  x := x shl 8;
  result := Word(x);
end;

{ the chain ends with a comparison }
function f10(a: Cardinal): Cardinal; noinline;
var
  x: Cardinal;
begin
  x := Byte(a);
  x := x and $FFFFFF7F;
  if x = 0 then
    gr := 1;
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
  check(f1($FF), $F0, 1);
  check(f1($80), $00, 2);
  check(f1($12345678), $E0, 3);

  check(f2($FF), $F0, 4);
  check(f2($80), $80, 5);
  check(f2($12345678), $70, 6);

  check(f3($FF), $00, 7);
  check(f3($80), $7F, 8);
  check(f3($12345678), $87, 9);

  check(f4($FF), $FF, 10);
  check(f4($80), $81, 11);
  check(f4($12345678), $79, 12);

  check(f5($FF), $00, 13);
  check(f5($80), $81, 14);
  check(f5($12345678), $79, 15);

  check(f6($FF), $FE, 16);
  check(f6($80), $7F, 17);
  check(f6($12345678), $77, 18);

  check(f7($FF), $2444, 19);
  check(f7($80), $23C5, 20);
  check(f7($12345678), $79BD, 21);

  check(f8($FF), $F0, 22);
  check(f8($80), $80, 23);
  check(f8($12345678), $670, 24);

  check(f9($FF), $F00, 25);
  check(f9($80), $800, 26);
  check(f9($12345678), $6700, 27);

  gr := 0;
  check(f10($FF), $7F, 28);
  check(gr, 0, 29);
  check(f10($80), $00, 30);
  check(gr, 1, 31);

  writeln('ok');
end.
