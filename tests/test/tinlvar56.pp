{ inline constants with a constant value are true constants outside the Delphi modes }
program tinlvar56;

{$mode objfpc}{$H+}
{$modeswitch inlinevars}
{$modeswitch functionreferences}
{$modeswitch anonymousfunctions}

type
  TColor = (red, green, blue);
  TIntFunc = reference to function: longint;

procedure Check(ok: boolean; nr: longint);
begin
  if not ok then
  begin
    writeln('failed: ', nr);
    halt(nr);
  end;
end;

procedure ConstExpressions(n: longint);
begin
  const K = 50;
  const K2 = K * 2 + 1;
  const C = green;
  var a: array[0..K] of byte;
  var s: set of byte := [K, K2];
  Check(high(a) = 50, 1);
  Check(sizeof(a) = 51, 2);
  Check((50 in s) and (101 in s) and not (51 in s), 3);
  var r := 0;
  case n of
    K: r := 1;
    K + 1..K2: r := 2;
  end;
  Check(r = 1, 4);
  case green of
    C: r := 5;
  end;
  Check(r = 5, 5);
  Check(isconstvalue(K), 6);
end;

procedure OtherTypes;
begin
  const S = 'abc';
  const Ch = 'x';
  const W = S + Ch;
  const R = 1.5;
  const P = nil;
  const B = true;
  const Big = high(int64);
  Check(W = 'abcx', 10);
  Check(length(S) = 3, 11);
  Check(R * 2 = 3, 12);
  Check(pointer(@Check) <> P, 13);
  Check(B, 14);
  Check(Big = 9223372036854775807, 15);
  var str := S;
  str := str + Ch;
  Check(str = 'abcx', 16);
end;

{ each block has its own; a constant can be the only declaration of its block }
procedure Scopes;
begin
  var sum := 0;
  begin
    const K = 1;
    sum := sum + K;
  end;
  begin
    const K = 'four';
    sum := sum + length(K);
  end;
  for var i := 1 to 2 do
  begin
    const K = 10;
    sum := sum + K * i;
  end;
  begin
    var K := 100;
    inc(K);
    sum := sum + K;
  end;
  repeat
    const K = 1000;
    sum := sum + K;
  until sum >= 1000;
  if sum > 0 then
    const Alone = 1;
  Check(sum = 1136, 20);
end;

procedure Captured;
begin
  const K = 7;
  var f: TIntFunc := function: longint
    begin
      const L = K + 1;
      var a: array[1..L] of byte;
      result := K * 10 + high(a);
    end;
  Check(f() = 78, 30);
end;

generic function SizeTwice<T>: longint;
begin
  const Size = sizeof(T);
  var a: array[1..Size] of word;
  result := sizeof(a);
end;

generic function Param<const N: longint>: longint;
begin
  const M = N;
  result := M;
  case result of
    M: inc(result);
  end;
end;

{ any other value, or a type, makes a read-only variable }
procedure Variables(n: longint);
begin
  const V = n * 2;
  const T: longint = 5;
  Check(not isconstvalue(V), 40);
  Check(not isconstvalue(T), 41);
  Check(V + T = 25, 42);
  Check(sizeof(T) = 4, 43);
end;

begin
  ConstExpressions(50);
  OtherTypes;
  Scopes;
  Captured;
  Check(specialize SizeTwice<int64> = 16, 50);
  Check(specialize SizeTwice<byte> = 2, 51);
  Check(specialize Param<6> = 7, 52);
  Variables(10);
  const M = 3;
  var a: array[1..M] of longint;
  Check(length(a) = 3, 60);
  writeln('ok');
end.
