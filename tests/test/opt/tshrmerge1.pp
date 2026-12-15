{ %OPT=-O2 }
{ constant right shifts in a row: whatever the optimizer makes of them, each row gives what the
  shifts give one after the other }
program tshrmerge1;

{$mode objfpc}
{$R-}{$Q-}

var
  errors: longint;

procedure check(got, expected: qword; const row: string);
begin
  if got <> expected then
    begin
      writeln('row ', row, ': ', got, ', expected ', expected);
      inc(errors);
    end;
end;

function d16_16(a: longword): longword; noinline;
begin
  result := (a shr 16) shr 16;
end;

function d20_20(a: longword): longword; noinline;
begin
  result := (a shr 20) shr 20;
end;

function d16_15(a: longword): longword; noinline;
begin
  result := (a shr 16) shr 15;
end;

function d8_8(a: longword): longword; noinline;
begin
  result := (a shr 8) shr 8;
end;

function i16_16(a: longint): longint; noinline;
begin
  result := (a shr 16) shr 16;
end;

function d10_10_10(a: longword): longword; noinline;
begin
  result := ((a shr 10) shr 10) shr 10;
end;

function d16_16_1(a: longword): longword; noinline;
begin
  result := ((a shr 16) shr 16) shr 1;
end;

{ the same as separate statements, which the front end leaves as separate shifts }
function s20_20(a: longword): longword; noinline;
begin
  result := a shr 20;
  result := result shr 20;
end;

function s16_15(a: longword): longword; noinline;
begin
  result := a shr 16;
  result := result shr 15;
end;

function s16_16_1(a: longword): longword; noinline;
begin
  result := a shr 16;
  result := result shr 16;
  result := result shr 1;
end;

{ byte and word operands: a count of their width or more, below 32, clears them }
function b4_4(a: byte): byte; noinline;
begin
  result := a shr 4;
  result := result shr 4;
end;

function w8_10(a: word): word; noinline;
begin
  result := a shr 8;
  result := result shr 10;
end;

function w10_3(a: word): word; noinline;
begin
  result := a shr 10;
  result := result shr 3;
end;

function q32_32(a: qword): qword; noinline;
begin
  result := (a shr 32) shr 32;
end;

function q40_30(a: qword): qword; noinline;
begin
  result := (a shr 40) shr 30;
end;

function q32_31(a: qword): qword; noinline;
begin
  result := (a shr 32) shr 31;
end;

function sq32_31(a: qword): qword; noinline;
begin
  result := a shr 32;
  result := result shr 31;
end;

begin
  errors := 0;
  check(d16_16($12345678), 0, 'longword 16+16');
  check(d20_20($12345678), 0, 'longword 20+20');
  check(d16_15($92345678), 1, 'longword 16+15');
  check(d8_8($12345678), $1234, 'longword 8+8');
  check(longword(i16_16($12345678)), 0, 'longint 16+16');
  check(d10_10_10($92345678), 2, 'longword 10+10+10');
  check(d16_16_1($92345678), 0, 'longword 16+16+1');
  check(s20_20($92345678), 0, 'longword 20; 20');
  check(s16_15($92345678), 1, 'longword 16; 15');
  check(s16_16_1($92345678), 0, 'longword 16; 16; 1');
  check(b4_4($FF), 0, 'byte 4; 4');
  check(w8_10($FFFF), 0, 'word 8; 10');
  check(w10_3($FFFF), 7, 'word 10; 3');
  check(q32_32($1234567812345678), 0, 'qword 32+32');
  check(q40_30($9234567812345678), 0, 'qword 40+30');
  check(q32_31($9234567812345678), 1, 'qword 32+31');
  check(sq32_31($9234567812345678), 1, 'qword 32; 31');
  if errors <> 0 then
    halt(1);
  writeln('ok');
end.
