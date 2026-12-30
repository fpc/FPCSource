{ goto and inline variables: over an inline constant, out of and inside a "for var" loop, forward over
  an unmanaged declaration, and into and out of a block with only unmanaged inline variables }
program tinlvar57;

{$mode delphi}
{$modeswitch inlinevars}
{$goto on}

procedure Check(aCode: Integer; aOk: Boolean);
begin
  if not aOk then
    begin
      Writeln('check ', aCode, ' failed');
      Halt(aCode);
    end;
end;

{ the constant gets its value each time its declaration is reached }
procedure ConstBack;
label
  L;
var
  N: Integer;
begin
  N := 0;
L:
  const C: Integer = N * 2;
  const K = 5;
  Inc(N);
  if N < 3 then
    goto L;
  Check(1, C = 4);
  Check(2, K = 5);
end;

procedure OutOfForTo;
label
  L;
var
  N: Integer;
begin
  N := 0;
  for var I := 1 to 10 do
    begin
      N := I;
      if I = 4 then
        goto L;
    end;
  N := -1;
L:
  Check(3, N = 4);
end;

procedure OutOfForIn;
label
  L;
var
  A: array[0..2] of Integer;
  N: Integer;
begin
  A[0] := 10;
  A[1] := 20;
  A[2] := 30;
  N := 0;
  for var E in A do
    begin
      N := N + E;
      if E = 20 then
        goto L;
    end;
  N := -1;
L:
  Check(4, N = 30);
end;

procedure InsideFor;
label
  L;
var
  N: Integer;
begin
  N := 0;
  for var I := 1 to 4 do
    begin
      if Odd(I) then
        goto L;
      N := N + I;
    L:
    end;
  Check(5, N = 6);
end;

{ the skipped variable has no defined value, but it can be assigned }
procedure UnmanagedForward;
label
  L;
var
  N: Integer;
begin
  N := 0;
  if N = 0 then
    goto L;
  var U: Integer := 7;
  N := U;
L:
  U := 3;
  Check(6, (N = 0) and (U = 3));
end;

procedure OutOfBlock;
label
  L;
var
  N: Integer;
begin
  N := 0;
  begin
    var U: Integer := 7;
    N := U;
    if U = 7 then
      goto L;
    N := -1;
  end;
  N := -2;
L:
  Check(7, N = 7);
end;

procedure IntoBlock;
label
  L;
var
  N: Integer;
begin
  N := 0;
  if N = 0 then
    goto L;
  begin
    var U: Integer := 7;
    N := U;
  L:
    U := 3;
    N := N + U;
  end;
  Check(8, N = 3);
end;

begin
  ConstBack;
  OutOfForTo;
  OutOfForIn;
  InsideFor;
  UnmanagedForward;
  OutOfBlock;
  IntoBlock;
  Writeln('ok');
end.
