{ %OPT=-Os }

{ mod and div by a constant whose absolute value is a power of 2, in
  particular a negative one, when optimising for size }

program tmoddiv7;

{$mode objfpc}
{$q-}
{$r-}

{ the divisor is a variable here, so these use the division instruction }
function Quotient(AValue, ADivisor: Int64): Int64;
begin
  Result := AValue div ADivisor;
end;

function Remainder(AValue, ADivisor: Int64): Int64;
begin
  Result := AValue mod ADivisor;
end;

procedure Check(AActual, AValue, AExpected: Int64);
begin
  if AActual <> AExpected then
    begin
      writeln('value ', AValue, ': got ', AActual, ', expected ', AExpected);
      Halt(1);
    end;
end;

generic procedure CheckLongIntDivisor<const CDivisor: LongInt>(AValue: LongInt);
var
  LQuotient: LongInt;
  LRemainder: LongInt;
begin
  LQuotient := AValue div CDivisor;
  Check(LQuotient, AValue, Quotient(AValue, CDivisor));
  LRemainder := AValue mod CDivisor;
  Check(LRemainder, AValue, Remainder(AValue, CDivisor));
end;

procedure CheckLongIntValue(AValue: LongInt);
begin
  specialize CheckLongIntDivisor<-2>(AValue);
  specialize CheckLongIntDivisor<-4>(AValue);
  specialize CheckLongIntDivisor<-1024>(AValue);
  specialize CheckLongIntDivisor<-1073741824>(AValue);
  specialize CheckLongIntDivisor<Low(LongInt)>(AValue);
  specialize CheckLongIntDivisor<2>(AValue);
  specialize CheckLongIntDivisor<4>(AValue);
  specialize CheckLongIntDivisor<1073741824>(AValue);
end;

generic procedure CheckInt64Divisor<const CDivisor: Int64>(AValue: Int64);
var
  LQuotient: Int64;
  LRemainder: Int64;
begin
  LQuotient := AValue div CDivisor;
  Check(LQuotient, AValue, Quotient(AValue, CDivisor));
  LRemainder := AValue mod CDivisor;
  Check(LRemainder, AValue, Remainder(AValue, CDivisor));
end;

procedure CheckInt64Value(AValue: Int64);
begin
  specialize CheckInt64Divisor<-2>(AValue);
  specialize CheckInt64Divisor<-4>(AValue);
  specialize CheckInt64Divisor<-4294967296>(AValue);
  specialize CheckInt64Divisor<-4611686018427387904>(AValue);
  specialize CheckInt64Divisor<2>(AValue);
  specialize CheckInt64Divisor<4>(AValue);
  specialize CheckInt64Divisor<4611686018427387904>(AValue);
end;

const
  CEdgeCount = 1000;

var
  LOffset: LongInt;
begin
  for LOffset := 0 to CEdgeCount do
    begin
      CheckLongIntValue(LongInt(Low(LongInt) + LOffset));
      CheckLongIntValue(LongInt(High(LongInt) - LOffset));
      CheckLongIntValue(LongInt(LOffset - CEdgeCount div 2));
      CheckInt64Value(Int64(Low(Int64) + LOffset));
      CheckInt64Value(Int64(High(Int64) - LOffset));
      CheckInt64Value(Int64(LOffset - CEdgeCount div 2));
    end;
  writeln('ok');
end.
