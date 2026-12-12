{ %skipcpu=jvm }
{ A Currency constant multiplied by a 32-bit integer, its product used in a larger expression, without overflow
  checking: the expression around the product must take it for a scaled Currency value, whatever code computes
  the product. }
program tcurrmulconst;

{$mode objfpc}
{$Q-}

var
  gRow: Integer = 0;
  gFailed: Integer = 0;

procedure Check(aValue: Currency; aExpected: Int64; const aWhat: string);
var
  lRaw: Int64;
begin
  Inc(gRow);
  lRaw := PInt64(@aValue)^;
  if lRaw <> aExpected then
    begin
      Writeln('row ', gRow, ', ', aWhat, ': ', lRaw, ', expected ', aExpected);
      Inc(gFailed);
    end;
end;

procedure CheckDouble(aValue, aExpected: Double; const aWhat: string);
begin
  Inc(gRow);
  if aValue <> aExpected then
    begin
      Writeln('row ', gRow, ', ', aWhat, ': ', aValue, ', expected ', aExpected);
      Inc(gFailed);
    end;
end;

function ConstTimesAdd(aI: LongInt; aD: Currency): Currency;
begin
  Result := Currency(1.5) * aI + aD;
end;

function TimesConstAdd(aI: LongInt; aD: Currency): Currency;
begin
  Result := aI * Currency(1.5) + aD;
end;

function SmallConstTimesAdd(aI: LongInt; aD: Currency): Currency;
begin
  Result := Currency(0.0003) * aI + aD;
end;

function NegConstTimesAdd(aI: LongInt; aD: Currency): Currency;
begin
  Result := Currency(-1.5) * aI + aD;
end;

function ConstTimesCardinalAdd(aU: Cardinal; aD: Currency): Currency;
begin
  Result := Currency(1.5) * aU + aD;
end;

function CardinalTimesConstAdd(aU: Cardinal; aD: Currency): Currency;
begin
  Result := aU * Currency(1.5) + aD;
end;

function ConstTimesCardinalAbove(aU: Cardinal; aD: Currency): Boolean;
begin
  Result := Currency(1.5) * aU > aD;
end;

function AddConstTimes(aI: LongInt; aD: Currency): Currency;
begin
  Result := aD + Currency(1.5) * aI;
end;
function ConstTimesSub(aI: LongInt; aD: Currency): Currency;
begin
  Result := Currency(1.5) * aI - aD;
end;

function ConstTimes(aI: LongInt): Currency;
begin
  Result := Currency(1.5) * aI;
end;

function ConstTimesIs(aI: LongInt; aD: Currency): Boolean;
begin
  Result := Currency(1.5) * aI = aD;
end;

function ConstTimesAddDouble(aI: LongInt; aD: Currency): Double;
begin
  Result := Currency(1.5) * aI + aD;
end;

function ConstTimesSum(aI: LongInt): Currency;
var
  lIdx: Integer;
begin
  Result := 0;
  for lIdx := 1 to 2 do
    Result := Result + Currency(1.5) * aI;
end;

begin
  Check(ConstTimesAdd(2, 1), 40000, '1.5 * i(2) + 1');
  Check(TimesConstAdd(2, 1), 40000, 'i(2) * 1.5 + 1');
  Check(SmallConstTimesAdd(2, 1), 10006, '0.0003 * i(2) + 1');
  Check(NegConstTimesAdd(2, 1), -20000, '-1.5 * i(2) + 1');
  Check(ConstTimesCardinalAdd(2, 1), 40000, '1.5 * u(2) + 1');
  Check(AddConstTimes(2, 1), 40000, '1 + 1.5 * i(2)');
  Check(CardinalTimesConstAdd(High(Cardinal), 0), 64424509425000, 'u(High(Cardinal)) * 1.5 + 0');
  Inc(gRow);
  if not ConstTimesCardinalAbove(2, -1) then
    begin
      Writeln('row ', gRow, ', 1.5 * u(2) > -1: false, expected true');
      Inc(gFailed);
    end;
  Check(ConstTimesSub(2, 1), 20000, '1.5 * i(2) - 1');
  Check(ConstTimes(2), 30000, '1.5 * i(2)');
  Check(ConstTimesSum(2), 60000, '1.5 * i(2) summed twice');
  Inc(gRow);
  if not ConstTimesIs(2, 3) then
    begin
      Writeln('row ', gRow, ', 1.5 * i(2) = 3: false, expected true');
      Inc(gFailed);
    end;
  Inc(gRow);
  if ConstTimesIs(2, 30000) then
    begin
      Writeln('row ', gRow, ', 1.5 * i(2) = 30000: true, expected false');
      Inc(gFailed);
    end;
  CheckDouble(ConstTimesAddDouble(2, 1), 4, '1.5 * i(2) + 1 to a Double');
  if gFailed <> 0 then
    Halt(1);
  Writeln('ok');
end.
