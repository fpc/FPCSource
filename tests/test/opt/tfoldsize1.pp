{ %OPT=-O2 -OoCONSTPROP }

{ a calculation in 32 bits keeps this size when it is simplified: its result wraps around, also on a
  CPU with 64-bit registers }

{$mode objfpc}
{$inline on}
{$q-,r-}

var
  errors: longint = 0;

procedure check(const name: string; value, expected: int64);
  begin
    if value <> expected then
      begin
        writeln(name, ': ', value, ', expected ', expected);
        inc(errors);
      end;
  end;

{ (x +/- const) +/- const }

function addsub(l: longint): int64; noinline;
  begin
    addsub := longint(longint(l + 10) - 3);
  end;

function subsub(l: longint): int64; noinline;
  begin
    subsub := longint(longint(l - 10) - 3);
  end;

function subadd(l: longint): int64; noinline;
  begin
    subadd := longint(longint(l - 10) + 3);
  end;

function addsubsame(l: longint): int64; noinline;
  begin
    addsubsame := longint(longint(l + 10) - 10);
  end;

{ the sum of the constants is the largest or the smallest value of the type, or one outside }

function submax(l: longint): int64; noinline;
  begin
    submax := longint(longint(l - (-high(longint) + 1)) - (-1));
  end;

function submaxplus1(l: longint): int64; noinline;
  begin
    submaxplus1 := longint(longint(l - (-high(longint) + 1)) - (-2));
  end;

function submin(l: longint): int64; noinline;
  begin
    submin := longint(longint(l - high(longint)) - 1);
  end;

function subminminus1(l: longint): int64; noinline;
  begin
    subminminus1 := longint(longint(l - high(longint)) - 2);
  end;

function subsubpositive(l: longint): boolean; noinline;
  begin
    subsubpositive := longint(longint(l - 10) - 3) > 0;
  end;

function subsubnested(l, m: longint): int64; noinline;
  begin
    subsubnested := longint(longint(longint(l - 10) - 3) + m);
  end;

{ x div -1, where the divisor is known only after inlining or after constant propagation }

function divide(l, m: longint): int64; inline;
  begin
    divide := longint(l div m);
  end;

function divideinlined(l: longint): int64; noinline;
  begin
    divideinlined := divide(l, -1);
  end;

function dividepropagated(l: longint): int64; noinline;
  var
    m: longint;
  begin
    m := -1;
    dividepropagated := longint(l div m);
  end;

function divideadd(l, m, n: longint): longint; inline;
  begin
    divideadd := longint(longint(l div m) + n);
  end;

function divideaddinlined(l: longint): longint; noinline;
  begin
    divideaddinlined := divideadd(l, -1, 5);
  end;

{$q+}
{ the division is checked, and its result fits in 64 bits; the cast is not }
function dividechecked(l, m: longint): int64; inline;
  begin
    dividechecked := longint((l div m) {$q-});
  end;

{ x - x mod const, where the constant is known only after inlining }

function multipleadd(l, m, n: longint): longint; inline;
  begin
    multipleadd := longint(longint(l - l mod m) + n);
  end;

function multipleaddinlined(l: longint): longint; noinline;
  begin
    multipleaddinlined := multipleadd(l, 8, 5);
  end;

{ sqr, abs and sqrt of a value that is known after constant propagation }

function sumofsquares(x: double): double; noinline;
  var
    y: double;
  begin
    y := 2;
    sumofsquares := x * x + y * y;
  end;

function sumofroots(x: single): single; noinline;
  var
    y: single;
  begin
    y := 0.25;
    sumofroots := x + sqrt(y) + abs(y);
  end;

function sqrminus(y, x: single): longint; noinline;
  begin
    sqrminus := trunc(sqr(y) - x);
  end;

function sqrminusknown(x: single): longint; noinline;
  var
    y: single;
  begin
    y := 4097;
    sqrminusknown := trunc(sqr(y) - x);
  end;

{$push}{$ieeeerrors on}
function bigsquare(big: boolean): double; noinline;
  var
    y: single;
  begin
    y := 1e20;
    if big then
      bigsquare := sqr(y)
    else
      bigsquare := 1;
  end;
{$pop}

{ x - const + const and x + const - const in a loop that is unrolled }

{$push}{$optimization fastmath}{$optimization loopunroll}
function addsubreal(x: double): double; noinline;
  var
    i: longint;
  begin
    addsubreal := 0;
    for i := 0 to 3 do
      addsubreal := (x - 0.5 + 2.0) * 10 + (x + 0.5 - 2.0);
  end;
{$pop}

begin
  check('sumofsquares', trunc(sumofsquares(1)), 5);
  check('sumofroots', trunc(4 * sumofroots(1)), 7);
  check('sqr of 4097 as calculated', sqrminusknown(16785408), sqrminus(4097, 16785408));
  check('bigsquare', trunc(bigsquare(false)), 1);
  check('x - 0.5 + 2 and x + 0.5 - 2', trunc(2 * addsubreal(8)), 203);
  check('l - l mod 8 + 5', multipleaddinlined(-13), -3);
  check('l + 10 - 3', addsub(high(longint)), low(longint) + 6);
  check('l + 10 - 3, no overflow', addsub(5), 12);
  check('l - 10 - 3', subsub(low(longint)), high(longint) - 12);
  check('l - 10 - 3, no overflow', subsub(5), -8);
  check('l - 10 + 3', subadd(low(longint)), high(longint) - 6);
  check('l + 10 - 10', addsubsame(high(longint)), high(longint));
  check('constants high(longint)', submax(1), low(longint));
  check('constants high(longint) + 1', submaxplus1(1), low(longint) + 1);
  check('constants low(longint)', submin(-1), high(longint));
  check('constants low(longint) - 1', subminminus1(-1), high(longint) - 1);
  check('l - 10 - 3 > 0', ord(subsubpositive(low(longint))), 1);
  check('l - 10 - 3 + m', subsubnested(low(longint), 20), low(longint) + 7);
  check('l div -1, inlined', divideinlined(low(longint)), low(longint));
  check('l div -1, inlined, no overflow', divideinlined(5), -5);
  check('l div -1, propagated', dividepropagated(low(longint)), low(longint));
  check('l div -1, propagated, no overflow', dividepropagated(-7), 7);
  check('l div -1, all inlined', divide(low(longint), -1), low(longint));
{$ifdef CPU64}
  check('l div -1, checked, cast unchecked', dividechecked(low(longint), -1), low(longint));
{$endif CPU64}
  check('l div -1 + 5',divideaddinlined(-7), 12);
  if errors <> 0 then
    halt(1);
end.
