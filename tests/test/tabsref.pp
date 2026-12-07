{ %OPT=-O3 -CpPENTIUM -OpPENTIUM }
{ %CPU=i386 }
program tabsref;
{$mode objfpc}
{$inline off}
type
  TPair = record A, B: SmallInt; end;
  TValues = array[0..31] of LongInt;

function PlusConstant(V: LongInt): LongInt;
begin
  Result := Abs(V) + 3;
end;

function PairSum(const P: TPair): LongInt;
begin
  Result := Abs(LongInt(P.A)) + Abs(LongInt(P.B));
end;

function Lookup(V: LongInt; const Values: TValues): LongInt;
begin
  Result := Values[Abs(V)];
end;

function Twice(V: LongInt): LongInt;
begin
  Result := 2*Abs(V) + 3;
end;

var
  I, J, A, B: LongInt;
  P: TPair;
  Values: TValues;
begin
  for I := 0 to High(Values) do
    Values[I] := 100 + I*7;
  for I := -15 to 15 do
    begin
      if I < 0 then A := -I else A := I;
      if PlusConstant(I) <> A+3 then Halt(1);
      if Lookup(I, Values) <> 100+A*7 then Halt(2);
      if Twice(I) <> 2*A+3 then Halt(3);
      for J := -15 to 15 do
        begin
          if J < 0 then B := -J else B := J;
          P.A := I;
          P.B := J;
          if PairSum(P) <> A+B then Halt(4);
        end;
    end;
  WriteLn('ok');
end.
