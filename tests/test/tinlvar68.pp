{ inline variables: an inline routine with a for loop that declares its loop variable }
program tinlvar68;

{$mode objfpc}{$H+}
{$modeswitch inlinevars}

type
  TIntArray = array[0..3] of longint;
  TStrArray = array[0..2] of ansistring;

const
  Ints: TIntArray = (3, 5, 7, 11);
  Strs: TStrArray = ('a', 'bcd', 'ef');

var
  NextCalls: longint = 0;

function Next(n: longint): longint; noinline;
begin
  inc(NextCalls);
  result := n;
end;

function SumTo(n: longint): longint; inline;
begin
  result := 0;
  for var i := 1 to n do
    result := result + i;
end;

{ the digits in the order of the loop }
function DigitsDown(n: longint): longint; inline;
begin
  result := 0;
  for var i: longint := n downto 1 do
    result := result * 10 + i;
end;

{ sibling loops declare the same name with another type }
function Siblings(n: longint): longint; inline;
begin
  result := 0;
  for var i := 1 to n do
    result := result + i;
  for var i: byte := 1 to 3 do
    result := result * 10 + i;
  for var i := 'a' to 'c' do
    result := result * 10 + ord(i) - ord('a');
end;

{ the body declares a variable too, and the inner loop is bounded by the outer variable }
function Nested(n: longint): longint; inline;
begin
  result := 0;
  for var i := 1 to n do
    begin
      var k := i * 10;
      for var j := 1 to i do
        result := result + k + j;
    end;
end;

function Jumps(n: longint): longint; inline;
begin
  result := 0;
  for var i := 1 to n do
    begin
      if i = 2 then
        continue;
      if i = 5 then
        break;
      result := result * 10 + i;
    end;
end;

function SumIn(const a: TIntArray): longint; inline;
begin
  result := 0;
  for var v in a do
    result := result * 2 + v;
end;

{ a managed loop variable }
function JoinIn(const a: TStrArray): ansistring; inline;
begin
  result := '';
  for var s in a do
    result := result + s + ';';
end;

procedure Check(const aName: string; aValue, aExpected: longint);
begin
  if aValue <> aExpected then
    begin
      writeln(aName, ': expected ', aExpected, ', but got ', aValue);
      halt(1);
    end;
end;

{ a call that is not inlined is an error here }
{$warn 6058 error}
procedure TestCalls(n: longint);
var
  i, r: longint;
begin
  { several inlined copies in one expression }
  r := SumTo(n) * 1000 + SumTo(n + 1);
  Check('SumTo', r, 10015);
  Check('SumTo constant', SumTo(3), 6);
  Check('SumTo empty', SumTo(n - 4), 0);

  { the argument is evaluated once }
  r := SumTo(Next(n));
  Check('SumTo(Next)', r, 10);
  Check('NextCalls', NextCalls, 1);

  r := DigitsDown(n);
  Check('DigitsDown', r, 4321);
  r := Siblings(n);
  Check('Siblings', r, 10123012);
  r := Nested(n - 1);
  { 11 + 21+22 + 31+32+33 }
  Check('Nested', r, 150);
  r := Jumps(n + 5);
  Check('Jumps', r, 134);
  r := SumIn(Ints);
  { ((3*2+5)*2+7)*2+11 }
  Check('SumIn', r, 69);

  { inlined into a loop whose variable has the same name }
  r := 0;
  for i := 1 to n do
    r := r * 100 + SumTo(i);
  Check('SumTo in loop', r, 1030610);
end;

{ on Windows a try..finally is a routine of its own, and one with such a routine is not inlined }
{$ifdef windows}
{$warn 6058 on}
{$endif windows}
procedure TestManaged;
var
  s: ansistring;
begin
  s := JoinIn(Strs);
  if s <> 'a;bcd;ef;' then
    begin
      writeln('JoinIn: got ', s);
      halt(1);
    end;
end;
{$warn 6058 on}

begin
  TestCalls(4);
  TestManaged;
  writeln('ok');
end.
