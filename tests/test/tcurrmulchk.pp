{ %skipcpu=jvm }
{ A Currency multiplied by an integer with overflow checking, its product used in a larger expression: the
  expression around the product must take it for a scaled Currency value, whatever code computes the product. }
program tcurrmulchk;

{$mode objfpc}
{$Q+}

uses
  SysUtils;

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

function ThreeAdd(aC, aD: Currency): Currency;
begin
  Result := aC * 3 + aD;
end;

function AddThree(aC, aD: Currency): Currency;
begin
  Result := aD + aC * 3;
end;

function TwoAdd(aC, aD: Currency): Currency;
begin
  Result := aC * 2 + aD;
end;

function ThreeSub(aC, aD: Currency): Currency;
begin
  Result := aC * 3 - aD;
end;

function VarAdd(aC: Currency; aI: LongInt; aD: Currency): Currency;
begin
  Result := aC * aI + aD;
end;

function ThreeFirstAdd(aC, aD: Currency): Currency;
begin
  Result := 3 * aC + aD;
end;

function NegThreeAdd(aC, aD: Currency): Currency;
begin
  Result := aC * -3 + aD;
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

function ConstTimesCardinalAdd(aU: Cardinal; aD: Currency): Currency;
begin
  Result := Currency(1.5) * aU + aD;
end;

function ConstTimesCardinalAbove(aU: Cardinal; aD: Currency): Boolean;
begin
  Result := Currency(1.5) * aU > aD;
end;

{$ifdef FPC_CURRENCY_IS_INT64}
function FromRaw(aRaw: Int64): Currency;
begin
  PInt64(@Result)^ := aRaw;
end;

function ThreeAddRaises(aC, aD: Currency): Boolean;
begin
  Result := False;
  try
    if aC * 3 + aD = 0 then
      Exit;
  except
    on EIntOverflow do
      Result := True;
  end;
end;

function HalfRangeTimes(aU: Cardinal): Currency;
begin
  Result := Currency(214748.3648) * aU + 0;
end;

function HalfRangeAndOneTimes(aU: Cardinal): Currency; noinline;
begin
  Result := Currency(214748.3649) * aU;
end;

function HalfRangeAndOneTimesRaises(aU: Cardinal): Boolean;
begin
  Result := False;
  try
    HalfRangeAndOneTimes(aU);
  except
    on EIntOverflow do
      Result := True;
  end;
end;
{$endif FPC_CURRENCY_IS_INT64}

function ThreeSum(aC: Currency): Currency;
var
  lIdx: Integer;
begin
  Result := 0;
  for lIdx := 1 to 2 do
    Result := Result + aC * 3;
end;

function ThreeIs(aC, aD: Currency): Boolean;
begin
  Result := aC * 3 = aD;
end;

function ThreeAddDouble(aC, aD: Currency): Double;
begin
  Result := aC * 3 + aD;
end;

begin
  Check(ThreeAdd(1.5, 1), 55000, '1.5 * 3 + 1');
  Check(AddThree(1.5, 1), 55000, '1 + 1.5 * 3');
  Check(TwoAdd(1.5, 1), 40000, '1.5 * 2 + 1');
  Check(ThreeSub(1.5, 1), 35000, '1.5 * 3 - 1');
  Check(VarAdd(1.5, 2, 1), 40000, '1.5 * i(2) + 1');
  Check(ThreeFirstAdd(1.5, 1), 55000, '3 * 1.5 + 1');
  Check(NegThreeAdd(1.5, 1), -35000, '1.5 * -3 + 1');
  Check(ConstTimesAdd(2, 1), 40000, 'a constant 1.5 * i(2) + 1');
  Check(TimesConstAdd(2, 1), 40000, 'i(2) * a constant 1.5 + 1');
  Check(ConstTimesAdd(-2, 1), -20000, 'a constant 1.5 * i(-2) + 1');
  Check(SmallConstTimesAdd(2, 1), 10006, 'a constant 0.0003 * i(2) + 1');
  Check(ConstTimesCardinalAdd(2, 1), 40000, 'a constant 1.5 * u(2) + 1');
  Check(ThreeSum(1.5), 90000, '1.5 * 3 summed twice');
  Inc(gRow);
  if not ConstTimesCardinalAbove(2, -1) then
    begin
      Writeln('row ', gRow, ', a constant 1.5 * u(2) > -1: false, expected true');
      Inc(gFailed);
    end;
{$ifdef FPC_CURRENCY_IS_INT64}
  Check(ThreeAdd(FromRaw(High(Int64) div 3), 0), High(Int64) - 1, 'raw High(Int64) div 3, times 3, + 0');
  Inc(gRow);
  if not ThreeAddRaises(FromRaw(High(Int64) div 3 + 1), 0) then
    begin
      Writeln('row ', gRow, ', raw High(Int64) div 3 + 1, times 3, + 0: no overflow');
      Inc(gFailed);
    end;
  Check(HalfRangeTimes(High(Cardinal)), 9223372034707292160, 'raw 2^31 times u(High(Cardinal)) + 0');
  Inc(gRow);
  if not HalfRangeAndOneTimesRaises(High(Cardinal)) then
    begin
      Writeln('row ', gRow, ', raw 2^31 + 1 times u(High(Cardinal)): no overflow');
      Inc(gFailed);
    end;
{$endif FPC_CURRENCY_IS_INT64}
  Inc(gRow);
  if not ThreeIs(1.5, 4.5) then
    begin
      Writeln('row ', gRow, ', 1.5 * 3 = 4.5: false, expected true');
      Inc(gFailed);
    end;
  Inc(gRow);
  if ThreeIs(1.5, 45000) then
    begin
      Writeln('row ', gRow, ', 1.5 * 3 = 45000: true, expected false');
      Inc(gFailed);
    end;
  CheckDouble(ThreeAddDouble(1.5, 1), 5.5, '1.5 * 3 + 1 to a Double');
  if gFailed <> 0 then
    Halt(1);
  Writeln('ok');
end.
