{ %OPT=-O3 -Si }

{ an operation computed in the type of an inferred declaration keeps this type when its operands become
  constants later, by inlining or by constant propagation. Each value beside the one variables give }

{$mode delphi}
{$modeswitch inlinevars}
{$q-,r-}

var
  Failed: LongInt = 0;

procedure Check(const aRow: string; aValue, aExpected: Int64);
begin
  if aValue <> aExpected then
    begin
      Inc(Failed);
      Writeln(aRow, ': ', aValue, ', expected ', aExpected);
    end;
end;

function Calc(aRow, N, C, D: LongInt): Int64; inline;
begin
  Result := 0;
  case aRow of
    1: begin var x := Int64(N div C); Result := x end;
    2: begin var x := Int64(N - N mod C + D); Result := x end;
    3: begin var x := Int64((N + C) + D); Result := x end;
    4: begin var x := Int64((N * C) * D); Result := x end;
    5: begin var x := Int64(C - N); Result := x end;
    6: begin var x := Int64((N - C) - D); Result := x end;
    7: begin var x := Int64(C * (N + D)); Result := x end;
    8: begin var x := Int64((N div C) div D); Result := x end;
    9: begin var x := Int64(-(N + C) - D); Result := x end;
  end;
end;

function CalcVar(aRow, N, C, D: LongInt): Int64; noinline;
begin
  Result := Calc(aRow, N, C, D);
end;

function CalcCard(aRow: LongInt; N, C, D: Cardinal): Int64; inline;
begin
  Result := 0;
  case aRow of
    1: begin var x := Int64(N div C); Result := x end;
    2: begin var x := Int64(N - N mod C + D); Result := x end;
    3: begin var x := Int64((N + C) + D); Result := x end;
    4: begin var x := Int64((N * C) * D); Result := x end;
    5: begin var x := Int64(C - N); Result := x end;
    6: begin var x := Int64((N - C) - D); Result := x end;
    7: begin var x := Int64(C * (N + D)); Result := x end;
  end;
end;

function CalcCardVar(aRow: LongInt; N, C, D: Cardinal): Int64; noinline;
begin
  Result := CalcCard(aRow, N, C, D);
end;

procedure Rows(N: LongInt); noinline;
begin
  { a division of Low(LongInt) by a variable that holds -1 is an exception on x86 }
  Check('N div -1', Calc(1, N, -1, 1), CalcVar(5, N, 0, 1));
  Check('N - N mod 4 + 1', Calc(2, N, 4, 1), CalcVar(2, N, 4, 1));
  Check('N + 1 + 1', Calc(3, N, 1, 1), CalcVar(3, N, 1, 1));
  Check('N * 3 * 5', Calc(4, N, 3, 5), CalcVar(4, N, 3, 5));
  Check('N * -1 * 5', Calc(4, N, -1, 5), CalcVar(4, N, -1, 5));
  Check('N * -1 * 1', Calc(4, N, -1, 1), CalcVar(4, N, -1, 1));
  Check('-1 - N', Calc(5, N, -1, 1), CalcVar(5, N, -1, 1));
  Check('0 - N', Calc(5, N, 0, 1), CalcVar(5, N, 0, 1));
  Check('N - 1 - 1', Calc(6, N, 1, 1), CalcVar(6, N, 1, 1));
  Check('3 * (N + 5)', Calc(7, N, 3, 5), CalcVar(7, N, 3, 5));
  Check('N div 3 div 5', Calc(8, N, 3, 5), CalcVar(8, N, 3, 5));
  Check('-(N + 1) - 1', Calc(9, N, 1, 1), CalcVar(9, N, 1, 1));
end;

procedure RowsCard(N: Cardinal); noinline;
begin
  Check('Cardinal N div 3', CalcCard(1, N, 3, 1), CalcCardVar(1, N, 3, 1));
  Check('Cardinal N - N mod 4 + 1', CalcCard(2, N, 4, 1), CalcCardVar(2, N, 4, 1));
  Check('Cardinal N + 1 + 1', CalcCard(3, N, 1, 1), CalcCardVar(3, N, 1, 1));
  Check('Cardinal N * 3 * 5', CalcCard(4, N, 3, 5), CalcCardVar(4, N, 3, 5));
  Check('Cardinal 0 - N', CalcCard(5, N, 0, 1), CalcCardVar(5, N, 0, 1));
  Check('Cardinal N - 1 - 1', CalcCard(6, N, 1, 1), CalcCardVar(6, N, 1, 1));
  Check('Cardinal 3 * (N + 5)', CalcCard(7, N, 3, 5), CalcCardVar(7, N, 3, 5));
end;

procedure RowsPropagated(N: LongInt); noinline;
var
  C, M: LongInt;
begin
  C := 1;
  M := -1;
  begin var x := Int64(N div M); Check('propagated N div -1', x, CalcVar(5, N, 0, 1)) end;
  begin var x := Int64((N + C) + C); Check('propagated N + 1 + 1', x, CalcVar(3, N, 1, 1)) end;
  begin var x := Int64((N - C) - C); Check('propagated N - 1 - 1', x, CalcVar(6, N, 1, 1)) end;
  begin var x := Int64(M - N); Check('propagated -1 - N', x, CalcVar(5, N, -1, 1)) end;
end;

begin
  { the values themselves, once }
  Check('0 - Low', CalcVar(5, Low(LongInt), 0, 1), Low(LongInt));
  Check('Low - 1 - 1', CalcVar(6, Low(LongInt), 1, 1), High(LongInt) - 1);
  Check('Cardinal 0 - 1 - 1', CalcCardVar(6, 0, 1, 1), High(Cardinal) - 1);
  Rows(Low(LongInt));
  Rows(High(LongInt));
  Rows(1717986918);
  Rows(-7);
  RowsCard(0);
  RowsCard(High(Cardinal));
  RowsCard(3000000001);
  RowsPropagated(Low(LongInt));
  RowsPropagated(High(LongInt));
  RowsPropagated(-7);
  if Failed <> 0 then
    Halt(1);
end.
