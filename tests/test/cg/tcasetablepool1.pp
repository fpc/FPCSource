{ %cpu=arm }
{ %target=linux,android }
{ %opt=-CIARM -Cg -O2 }

{ A literal pool must not be placed between the table load of a pic case
  jump table and the add that jumps through it.  The pool is placed where the
  distance to its first reference reaches a limit, so the functions below put
  that limit at each instruction around the dispatch in turn: each statement
  of the filler is one instruction.  In the f functions the first reference
  is a load of a word, in the v functions a load of a double }

program tcasetablepool1;

{$mode objfpc}
{$macro on}
{$define s:=a := a xor (a shr 1);}
{$define s10:=s s s s s s s s s s}
{$define s100:=s10 s10 s10 s10 s10 s10 s10 s10 s10 s10}

var
  g: longint;
  errors: longint;

function f0(i: longint): longint;
var
  a: longint;
begin
  g := 1;
  a := i;
  s100 s100 s100 s100 s100 s100 s100 s100 s100 s10 s10 s10 s10 s10 s10 s10 s10 s10 s s s s s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
end;

function f1(i: longint): longint;
var
  a: longint;
begin
  g := 1;
  a := i;
  s100 s100 s100 s100 s100 s100 s100 s100 s100 s10 s10 s10 s10 s10 s10 s10 s10 s10 s s s s s s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
end;

function f2(i: longint): longint;
var
  a: longint;
begin
  g := 1;
  a := i;
  s100 s100 s100 s100 s100 s100 s100 s100 s100 s100
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
end;

function f3(i: longint): longint;
var
  a: longint;
begin
  g := 1;
  a := i;
  s100 s100 s100 s100 s100 s100 s100 s100 s100 s100 s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
end;

function f4(i: longint): longint;
var
  a: longint;
begin
  g := 1;
  a := i;
  s100 s100 s100 s100 s100 s100 s100 s100 s100 s100 s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
end;

function f5(i: longint): longint;
var
  a: longint;
begin
  g := 1;
  a := i;
  s100 s100 s100 s100 s100 s100 s100 s100 s100 s100 s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
end;

function f6(i: longint): longint;
var
  a: longint;
begin
  g := 1;
  a := i;
  s100 s100 s100 s100 s100 s100 s100 s100 s100 s100 s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
end;

function f7(i: longint): longint;
var
  a: longint;
begin
  g := 1;
  a := i;
  s100 s100 s100 s100 s100 s100 s100 s100 s100 s100 s s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
end;

function f8(i: longint): longint;
var
  a: longint;
begin
  g := 1;
  a := i;
  s100 s100 s100 s100 s100 s100 s100 s100 s100 s100 s s s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
end;

function f9(i: longint): longint;
var
  a: longint;
begin
  g := 1;
  a := i;
  s100 s100 s100 s100 s100 s100 s100 s100 s100 s100 s s s s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
end;

function f10(i: longint): longint;
var
  a: longint;
begin
  g := 1;
  a := i;
  s100 s100 s100 s100 s100 s100 s100 s100 s100 s100 s s s s s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
end;

function f11(i: longint): longint;
var
  a: longint;
begin
  g := 1;
  a := i;
  s100 s100 s100 s100 s100 s100 s100 s100 s100 s100 s s s s s s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
end;

function f12(i: longint): longint;
var
  a: longint;
begin
  g := 1;
  a := i;
  s100 s100 s100 s100 s100 s100 s100 s100 s100 s100 s10
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
end;

function f13(i: longint): longint;
var
  a: longint;
begin
  g := 1;
  a := i;
  s100 s100 s100 s100 s100 s100 s100 s100 s100 s100 s10 s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
end;

function f14(i: longint): longint;
var
  a: longint;
begin
  g := 1;
  a := i;
  s100 s100 s100 s100 s100 s100 s100 s100 s100 s100 s10 s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
end;

function f15(i: longint): longint;
var
  a: longint;
begin
  g := 1;
  a := i;
  s100 s100 s100 s100 s100 s100 s100 s100 s100 s100 s10 s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
end;

function f16(i: longint): longint;
var
  a: longint;
begin
  g := 1;
  a := i;
  s100 s100 s100 s100 s100 s100 s100 s100 s100 s100 s10 s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
end;

function v0(i: longint): longint;
var
  a: longint;
  d: double;
begin
  d := i * 0.1;
  a := i;
  s100 s100 s10 s10 s10 s s s s s s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
  if d = -12345.0 then
    result := -2;
end;

function v1(i: longint): longint;
var
  a: longint;
  d: double;
begin
  d := i * 0.1;
  a := i;
  s100 s100 s10 s10 s10 s10
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
  if d = -12345.0 then
    result := -2;
end;

function v2(i: longint): longint;
var
  a: longint;
  d: double;
begin
  d := i * 0.1;
  a := i;
  s100 s100 s10 s10 s10 s10 s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
  if d = -12345.0 then
    result := -2;
end;

function v3(i: longint): longint;
var
  a: longint;
  d: double;
begin
  d := i * 0.1;
  a := i;
  s100 s100 s10 s10 s10 s10 s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
  if d = -12345.0 then
    result := -2;
end;

function v4(i: longint): longint;
var
  a: longint;
  d: double;
begin
  d := i * 0.1;
  a := i;
  s100 s100 s10 s10 s10 s10 s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
  if d = -12345.0 then
    result := -2;
end;

function v5(i: longint): longint;
var
  a: longint;
  d: double;
begin
  d := i * 0.1;
  a := i;
  s100 s100 s10 s10 s10 s10 s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
  if d = -12345.0 then
    result := -2;
end;

function v6(i: longint): longint;
var
  a: longint;
  d: double;
begin
  d := i * 0.1;
  a := i;
  s100 s100 s10 s10 s10 s10 s s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
  if d = -12345.0 then
    result := -2;
end;

function v7(i: longint): longint;
var
  a: longint;
  d: double;
begin
  d := i * 0.1;
  a := i;
  s100 s100 s10 s10 s10 s10 s s s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
  if d = -12345.0 then
    result := -2;
end;

function v8(i: longint): longint;
var
  a: longint;
  d: double;
begin
  d := i * 0.1;
  a := i;
  s100 s100 s10 s10 s10 s10 s s s s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
  if d = -12345.0 then
    result := -2;
end;

function v9(i: longint): longint;
var
  a: longint;
  d: double;
begin
  d := i * 0.1;
  a := i;
  s100 s100 s10 s10 s10 s10 s s s s s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
  if d = -12345.0 then
    result := -2;
end;

function v10(i: longint): longint;
var
  a: longint;
  d: double;
begin
  d := i * 0.1;
  a := i;
  s100 s100 s10 s10 s10 s10 s s s s s s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
  if d = -12345.0 then
    result := -2;
end;

function v11(i: longint): longint;
var
  a: longint;
  d: double;
begin
  d := i * 0.1;
  a := i;
  s100 s100 s10 s10 s10 s10 s10
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
  if d = -12345.0 then
    result := -2;
end;

function v12(i: longint): longint;
var
  a: longint;
  d: double;
begin
  d := i * 0.1;
  a := i;
  s100 s100 s10 s10 s10 s10 s10 s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
  if d = -12345.0 then
    result := -2;
end;

function v13(i: longint): longint;
var
  a: longint;
  d: double;
begin
  d := i * 0.1;
  a := i;
  s100 s100 s10 s10 s10 s10 s10 s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
  if d = -12345.0 then
    result := -2;
end;

function v14(i: longint): longint;
var
  a: longint;
  d: double;
begin
  d := i * 0.1;
  a := i;
  s100 s100 s10 s10 s10 s10 s10 s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
  if d = -12345.0 then
    result := -2;
end;

function v15(i: longint): longint;
var
  a: longint;
  d: double;
begin
  d := i * 0.1;
  a := i;
  s100 s100 s10 s10 s10 s10 s10 s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
  if d = -12345.0 then
    result := -2;
end;

function v16(i: longint): longint;
var
  a: longint;
  d: double;
begin
  d := i * 0.1;
  a := i;
  s100 s100 s10 s10 s10 s10 s10 s s s s s
  case i of
    0: result := 1;
    1: result := 2;
    2: result := 3;
    3: result := 4;
    4: result := 5;
    5: result := 6;
    6: result := 7;
    7: result := 8;
  else
    result := 0;
  end;
  if a = -12345 then
    result := -1;
  if d = -12345.0 then
    result := -2;
end;

procedure check(const f: string; i, got: longint);
var
  expected: longint;
begin
  if (i >= 0) and (i < 8) then
    expected := i + 1
  else
    expected := 0;
  if got <> expected then
    begin
      writeln(f, '(', i, ') = ', got, ', expected ', expected);
      inc(errors);
    end;
end;

var
  i: longint;
begin
  errors := 0;
  for i := -1 to 8 do
    begin
      check('f0', i, f0(i));
      check('f1', i, f1(i));
      check('f2', i, f2(i));
      check('f3', i, f3(i));
      check('f4', i, f4(i));
      check('f5', i, f5(i));
      check('f6', i, f6(i));
      check('f7', i, f7(i));
      check('f8', i, f8(i));
      check('f9', i, f9(i));
      check('f10', i, f10(i));
      check('f11', i, f11(i));
      check('f12', i, f12(i));
      check('f13', i, f13(i));
      check('f14', i, f14(i));
      check('f15', i, f15(i));
      check('f16', i, f16(i));
      check('v0', i, v0(i));
      check('v1', i, v1(i));
      check('v2', i, v2(i));
      check('v3', i, v3(i));
      check('v4', i, v4(i));
      check('v5', i, v5(i));
      check('v6', i, v6(i));
      check('v7', i, v7(i));
      check('v8', i, v8(i));
      check('v9', i, v9(i));
      check('v10', i, v10(i));
      check('v11', i, v11(i));
      check('v12', i, v12(i));
      check('v13', i, v13(i));
      check('v14', i, v14(i));
      check('v15', i, v15(i));
      check('v16', i, v16(i));
    end;
  if (errors <> 0) or (g <> 1) then
    halt(1);
  writeln('ok');
end.
