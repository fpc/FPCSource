{ %OPT=-O2 }

{ MovxMovxTest2MovxTest turned

    movzbl %al,%eax
    movsbl (%edx),%edx
    orl    %edx,%eax

  into

    orb    (%edx),%al
    movzbl %al,%eax

  which loses the upper bits of the sign extension (see #42036, part 5) }

program tmovxmovx1;

{$mode objfpc}

function f1(a: LongInt; p: PShortInt): LongInt; noinline;
begin
  result := Byte(a) or p^;
end;

function f2(a: LongInt; p: PShortInt): LongInt; noinline;
begin
  result := Byte(a) xor p^;
end;

function f3(a: LongInt; p: PSmallInt): LongInt; noinline;
begin
  result := Word(a) or p^;
end;

{ zero extension and sign extension combined by and are never negative }
function f4(a: LongInt; p: PShortInt): Boolean; noinline;
begin
  result := (Byte(a) and p^) < 0;
end;

{ two sign extensions, this can be done with a byte operation }
function f5(a: LongInt; p: PShortInt): LongInt; noinline;
begin
  result := ShortInt(a) or p^;
end;

procedure check(got, expected: LongInt; nr: LongInt);
begin
  if got <> expected then
    begin
      writeln('error ', nr, ': got ', got, ', expected ', expected);
      halt(nr);
    end;
end;

var
  s: ShortInt;
  si: SmallInt;
begin
  s := -128;
  check(f1($12, @s), -110, 1);
  s := 1;
  check(f1($80, @s), 129, 2);

  s := -1;
  check(f2($12, @s), -19, 3);
  s := 1;
  check(f2($80, @s), 129, 4);

  si := -32768;
  check(f3($1234, @si), -28108, 5);
  si := 1;
  check(f3($8000, @si), $8001, 6);

  s := -1;
  check(ord(f4($80, @s)), 0, 7);

  s := -128;
  check(f5($12, @s), -110, 8);
  s := 1;
  check(f5($80, @s), -127, 9);

  writeln('ok');
end.
