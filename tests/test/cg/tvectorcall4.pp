{ %CPU=x86_64 }
{ vectorcall: the results that are records. Win64 returns one in memory if it is
  no homogeneous aggregate of floating point numbers and its size is not 1, 2, 4
  or 8 bytes }

{$mode objfpc}

type
  TPair = record
    I, J: LongInt;
  end;
  TMixed = record
    S: Single;
    P: TPair;
  end;
  TTwoInts = record
    A, B: Int64;
  end;
  TThreeBytes = packed record
    B: array[0..2] of Byte;
  end;
  TNested = record
    S: Single;
    T: array[0..1] of Single;
  end;
  TDeep = record
    M: TMixed;
    L: LongInt;
  end;
  TSingles = record
    A, B, C: Single;
  end;
  TDoubles = record
    A, B: Double;
  end;
{$ifdef win64}
  { how a caller sees a function that returns its result in memory, and one that
    gets the address of a record }
  TInMemory = procedure(Res: Pointer; V: LongInt); vectorcall;
  TByAddress = function(P: Pointer; N: LongInt): Int64; vectorcall;
  { one that gets two Doubles in registers, and one that returns the first there }
  TInRegisters = function(A, B: Double): Double; vectorcall;
  TFirst = function(V: LongInt): Double; vectorcall;
{$endif win64}
  TEvent = procedure of object;

var
  Failed: Boolean;

procedure Check(OK: Boolean; const What: string);
begin
  if not OK then
    begin
      Writeln('wrong: ', What);
      Failed := True;
    end;
end;

function Pair(V: LongInt): TPair; vectorcall; noinline;
begin
  Result.I := V;
  Result.J := V + 1;
end;

function Mixed(V: LongInt): TMixed; vectorcall; noinline;
begin
  Result.S := V;
  Result.P.I := V + 1;
  Result.P.J := V + 2;
end;

function TwoInts(V: LongInt): TTwoInts; vectorcall; noinline;
begin
  Result.A := V;
  Result.B := V + 1;
end;

function ThreeBytes(V: LongInt): TThreeBytes; vectorcall; noinline;
begin
  Result.B[0] := V;
  Result.B[1] := V + 1;
  Result.B[2] := V + 2;
end;

function Nested(V: LongInt): TNested; vectorcall; noinline;
begin
  Result.S := V;
  Result.T[0] := V + 1;
  Result.T[1] := V + 2;
end;

function Deep(V: LongInt): TDeep; vectorcall; noinline;
begin
  Result.M.S := V;
  Result.M.P.I := V + 1;
  Result.M.P.J := V + 2;
  Result.L := V + 3;
end;

function Singles(V: LongInt): TSingles; vectorcall; noinline;
begin
  Result.A := V;
  Result.B := V + 1;
  Result.C := V + 2;
end;

function Doubles(V: LongInt): TDoubles; vectorcall; noinline;
begin
  Result.A := V;
  Result.B := V + 1;
end;

function SumMixed(M: TMixed; N: LongInt): Int64; vectorcall; noinline;
begin
  Result := Trunc(M.S) * 1000 + M.P.I * 100 + M.P.J * 10 + N;
end;

function SumInts(I: TTwoInts; N: LongInt): Int64; vectorcall; noinline;
begin
  Result := I.A * 100 + I.B * 10 + N;
end;

function SumBytes(B: TThreeBytes; N: LongInt): Int64; vectorcall; noinline;
begin
  Result := B.B[0] * 1000 + B.B[1] * 100 + B.B[2] * 10 + N;
end;

function SumFloats(S: TSingles; D: TDoubles): Double; vectorcall; noinline;
begin
  Result := S.A * 10000 + S.B * 1000 + S.C * 100 + D.A * 10 + D.B;
end;

function SumDoubles(D: TDoubles): Double; vectorcall; noinline;
begin
  Result := D.A * 10 + D.B;
end;

function MakeEvent(V: LongInt): TEvent; vectorcall; noinline;
begin
  TMethod(Result).Code := Pointer(PtrInt(V));
  TMethod(Result).Data := Pointer(PtrInt(V + 1));
end;

function SumEvent(V: TEvent; N: LongInt): Int64; vectorcall; noinline;
begin
  Result := PtrInt(TMethod(V).Code) * 100 + PtrInt(TMethod(V).Data) * 10 + N;
end;

var
  V: TMethod;
  P: TPair;
  M: TMixed;
  I: TTwoInts;
  B: TThreeBytes;
  N: TNested;
  E: TDeep;
  S: TSingles;
  D: TDoubles;
begin
  P := Pair(1);
  Check((P.I = 1) and (P.J = 2), 'result of eight bytes');
  M := Mixed(3);
  Check((M.S = 3) and (M.P.I = 4) and (M.P.J = 5), 'result of twelve bytes');
  I := TwoInts(6);
  Check((I.A = 6) and (I.B = 7), 'result of two integers');
  B := ThreeBytes(7);
  Check((B.B[0] = 7) and (B.B[1] = 8) and (B.B[2] = 9), 'result of three bytes');
  N := Nested(11);
  Check((N.S = 11) and (N.T[0] = 12) and (N.T[1] = 13), 'result with an array');
  E := Deep(21);
  Check((E.M.S = 21) and (E.M.P.I = 22) and (E.M.P.J = 23) and (E.L = 24), 'result with a record');
  S := Singles(1);
  Check((S.A = 1) and (S.B = 2) and (S.C = 3), 'result of three singles');
  D := Doubles(4);
  Check((D.A = 4) and (D.B = 5), 'result of two doubles');

  Check(SumMixed(M, 6) = 3456, 'argument of twelve bytes');
  Check(SumInts(I, 8) = 678, 'argument of two integers');
  Check(SumBytes(B, 1) = 7891, 'argument of three bytes');
  Check(SumFloats(S, D) = 12345, 'arguments of floating point numbers');
  V := TMethod(MakeEvent(3));
  Check((V.Code = Pointer(3)) and (V.Data = Pointer(4)), 'result of a method pointer');
  Check(SumEvent(TEvent(V), 5) = 345, 'argument of a method pointer');

{$ifdef win64}
  FillChar(M, SizeOf(M), 0);
  TInMemory(@Mixed)(@M, 1);
  Check((M.S = 1) and (M.P.I = 2) and (M.P.J = 3), 'memory for twelve bytes');
  FillChar(I, SizeOf(I), 0);
  TInMemory(@TwoInts)(@I, 23);
  Check((I.A = 23) and (I.B = 24), 'memory for two integers');
  FillChar(B, SizeOf(B), 0);
  TInMemory(@ThreeBytes)(@B, 25);
  Check((B.B[0] = 25) and (B.B[1] = 26) and (B.B[2] = 27), 'memory for three bytes');
  FillChar(E, SizeOf(E), 0);
  TInMemory(@Deep)(@E, 31);
  Check((E.M.S = 31) and (E.M.P.J = 33) and (E.L = 34), 'memory for a record in a record');

  Check(TByAddress(@SumMixed)(@M, 4) = 1234, 'address of twelve bytes');
  Check(TByAddress(@SumInts)(@I, 5) = 2545, 'address of two integers');
  Check(TByAddress(@SumBytes)(@B, 1) = 27871, 'address of three bytes');
  FillChar(V, SizeOf(V), 0);
  TInMemory(@MakeEvent)(@V, 5);
  Check((V.Code = Pointer(5)) and (V.Data = Pointer(6)), 'memory for a method pointer');
  Check(TByAddress(@SumEvent)(@V, 6) = 566, 'address of a method pointer');

  { a homogeneous aggregate stays in registers: the memory is not written }
  FillChar(S, SizeOf(S), 0);
  TInMemory(@Singles)(@S, 1);
  Check((S.A = 0) and (S.B = 0) and (S.C = 0), 'registers for three singles');
  FillChar(D, SizeOf(D), 0);
  TInMemory(@Doubles)(@D, 1);
  Check((D.A = 0) and (D.B = 0), 'registers for two doubles');
  Check(TFirst(@Doubles)(8) = 8, 'the first of two doubles in a register');
  Check(TInRegisters(@SumDoubles)(6, 7) = 67, 'two doubles from registers');
{$endif win64}

  if Failed then
    Halt(1);
  Writeln('ok');
end.
