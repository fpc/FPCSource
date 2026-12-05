{ %OPT=-O2 }

{ The AND/CMP -> CMP optimisation turned

    andl  $255,%eax
    cmpl  $100,%eax
    jle   ...

  into "cmpb $100,%al", which gives a different result for a signed condition
  if bit 7 of %al is set (see #42036, part 2) }

program tandcmp1;

{$mode objfpc}

function f1(a: LongInt): LongInt; noinline;
begin
  if (a and $ff) > 100 then
    result := 1
  else
    result := 2;
end;

function f2(a: LongInt): LongInt; noinline;
begin
  if (a and $ff) < 100 then
    result := 1
  else
    result := 2;
end;

function f3(a: LongInt): LongInt; noinline;
begin
  if (a and $ffff) >= 1000 then
    result := 1
  else
    result := 2;
end;

function f4(a: LongInt): Boolean; noinline;
begin
  result := (a and $ff) <= 100;
end;

{ unsigned condition, this can be done with a byte comparison }
function f5(a: Cardinal): LongInt; noinline;
begin
  if (a and $ff) > 100 then
    result := 1
  else
    result := 2;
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
  check(f1(200), 1, 1);
  check(f1($1C8), 1, 2);
  check(f1(50), 2, 3);
  check(f1($FF), 1, 4);

  check(f2(200), 2, 5);
  check(f2(50), 1, 6);
  check(f2($180), 2, 7);

  check(f3(40000), 1, 8);
  check(f3($18000), 1, 9);
  check(f3(500), 2, 10);

  check(ord(f4(200)), 0, 11);
  check(ord(f4(50)), 1, 12);

  check(f5(200), 1, 13);
  check(f5(50), 2, 14);

  writeln('ok');
end.
