{ %OPT=-O2 }

{ signed division by a negative constant returned a wrong result }

program tw41956;

{$mode objfpc}
{$q-}
{$r-}

const
  CEdgeCount = 2000;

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

{ the type of the result selects the width of the division by the constant }
generic procedure CheckShortIntDivisor<const CDivisor: ShortInt>(AValue: ShortInt);
var
  LQuotient: ShortInt;
  LRemainder: ShortInt;
begin
  LQuotient := AValue div CDivisor;
  Check(LQuotient, AValue, Quotient(AValue, CDivisor));
  LRemainder := AValue mod CDivisor;
  Check(LRemainder, AValue, Remainder(AValue, CDivisor));
end;

procedure CheckShortIntValue(AValue: ShortInt);
begin
  specialize CheckShortIntDivisor<-3>(AValue);
  specialize CheckShortIntDivisor<-7>(AValue);
  specialize CheckShortIntDivisor<-125>(AValue);
  specialize CheckShortIntDivisor<7>(AValue);
end;

{ the type of the result selects the width of the division by the constant }
generic procedure CheckSmallIntDivisor<const CDivisor: SmallInt>(AValue: SmallInt);
var
  LQuotient: SmallInt;
  LRemainder: SmallInt;
begin
  LQuotient := AValue div CDivisor;
  Check(LQuotient, AValue, Quotient(AValue, CDivisor));
  LRemainder := AValue mod CDivisor;
  Check(LRemainder, AValue, Remainder(AValue, CDivisor));
end;

procedure CheckSmallIntValue(AValue: SmallInt);
begin
  specialize CheckSmallIntDivisor<-7>(AValue);
  specialize CheckSmallIntDivisor<-641>(AValue);
  specialize CheckSmallIntDivisor<-32767>(AValue);
  specialize CheckSmallIntDivisor<7>(AValue);
end;

{ the type of the result selects the width of the division by the constant }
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
  specialize CheckLongIntDivisor<-3>(AValue);
  specialize CheckLongIntDivisor<-5>(AValue);
  specialize CheckLongIntDivisor<-7>(AValue);
  specialize CheckLongIntDivisor<-641>(AValue);
  specialize CheckLongIntDivisor<-1000000007>(AValue);
  specialize CheckLongIntDivisor<-2147483647>(AValue);
  specialize CheckLongIntDivisor<3>(AValue);
  specialize CheckLongIntDivisor<7>(AValue);
  specialize CheckLongIntDivisor<641>(AValue);
end;

{ the type of the result selects the width of the division by the constant }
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
  specialize CheckInt64Divisor<-3>(AValue);
  specialize CheckInt64Divisor<-7>(AValue);
  specialize CheckInt64Divisor<-1000000000039>(AValue);
  specialize CheckInt64Divisor<7>(AValue);
end;

procedure CheckShortInts;
var
  LOffset: LongInt;
begin
  for LOffset := 0 to CEdgeCount do
    begin
      CheckShortIntValue(ShortInt(Low(ShortInt) + LOffset));
      CheckShortIntValue(ShortInt(High(ShortInt) - LOffset));
      CheckShortIntValue(ShortInt(LOffset - CEdgeCount div 2));
    end;
end;

procedure CheckSmallInts;
var
  LOffset: LongInt;
begin
  for LOffset := 0 to CEdgeCount do
    begin
      CheckSmallIntValue(SmallInt(Low(SmallInt) + LOffset));
      CheckSmallIntValue(SmallInt(High(SmallInt) - LOffset));
      CheckSmallIntValue(SmallInt(LOffset - CEdgeCount div 2));
    end;
end;

procedure CheckLongInts;
var
  LOffset: LongInt;
begin
  for LOffset := 0 to CEdgeCount do
    begin
      CheckLongIntValue(LongInt(Low(LongInt) + LOffset));
      CheckLongIntValue(LongInt(High(LongInt) - LOffset));
      CheckLongIntValue(LongInt(LOffset - CEdgeCount div 2));
    end;
end;

procedure CheckInt64s;
var
  LOffset: LongInt;
begin
  for LOffset := 0 to CEdgeCount do
    begin
      CheckInt64Value(Int64(Low(Int64) + LOffset));
      CheckInt64Value(Int64(High(Int64) - LOffset));
      CheckInt64Value(Int64(LOffset - CEdgeCount div 2));
    end;
end;

begin
  CheckShortInts;
  CheckSmallInts;
  CheckLongInts;
  CheckInt64s;
end.
