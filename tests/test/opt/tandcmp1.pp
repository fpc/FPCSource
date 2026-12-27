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

type
  TWordRec = record
    w1, w2, w3, w4: Word;
  end;

var
  grec: TWordRec;

function getwordrec: TWordRec; noinline;
begin
  result := grec;
end;

function f6(a: Cardinal): LongInt; noinline;
begin
  if Byte(a and $ffff) = $E3 then
    result := 1
  else
    result := 2;
end;

function f7(a: Cardinal): LongInt; noinline;
begin
  if ShortInt(a and $ffff) < 0 then
    result := 1
  else
    result := 2;
end;

function f8: LongInt; noinline;
begin
  if Byte(getwordrec.w2) <> $E3 then
    result := 1
  else
    result := 2;
end;

{ the comparison needs the flags of the low byte, not those of the addition }
function f9(var a: LongInt): Boolean; noinline;
begin
  inc(a);
  result := (a and $ff) = 0;
end;

function f10(var a: Word): Boolean; noinline;
begin
  inc(a);
  result := (a and $ff) <> 0;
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
  l: LongInt;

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

  check(f6($ABE3), 1, 15);
  check(f6($1234ABE3), 1, 16);
  check(f6($AB00), 2, 17);

  check(f7($0080), 1, 18);
  check(f7($017F), 2, 19);

  grec.w1 := $1234;
  grec.w2 := $ABE3;
  grec.w3 := $2D57;
  grec.w4 := $5678;
  check(f8, 2, 20);
  grec.w2 := $AB00;
  check(f8, 1, 21);

  l := 255;
  check(ord(f9(l)), 1, 22);
  check(ord(f9(l)), 0, 23);
  grec.w1 := 511;
  check(ord(f10(grec.w1)), 0, 24);
  check(ord(f10(grec.w1)), 1, 25);

  writeln('ok');
end.
