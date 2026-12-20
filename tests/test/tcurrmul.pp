{ %skipcpu=jvm }
{ A Currency multiplied by an integer, its product used in a larger expression: the expression around the product
  must take it for a scaled Currency value, whatever code computes the product (an inline multiplication, a helper
  call with or without overflow checking, or a shift). }
program tcurrmul;

{$mode objfpc}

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

procedure CheckBool(aValue: Boolean; const aWhat: string);
begin
  Inc(gRow);
  if not aValue then
    begin
      Writeln('row ', gRow, ', ', aWhat, ': false');
      Inc(gFailed);
    end;
end;

function FromRaw(aRaw: Int64): Currency;
begin
  PInt64(@Result)^ := aRaw;
end;

{ with overflow checking: the full-width helper }
{$Q+}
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

function CheckedConstTimesCardinalAdd(aU: Cardinal; aD: Currency): Currency;
begin
  Result := Currency(1.5) * aU + aD;
end;

function CheckedConstTimesCardinalAbove(aU: Cardinal; aD: Currency): Boolean;
begin
  Result := Currency(1.5) * aU > aD;
end;

{$ifdef FPC_CURRENCY_IS_INT64}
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

{ without overflow checking: a constant times a 32-bit variable, the widening helper }
{$Q-}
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

{ without overflow checking: a constant power of two, which must not become a shift whose count is the Currency
  constant }
function TwiceAdd(aC: Currency): Currency;
var
  lD: Currency;
begin
  lD := 1;
  Result := aC * 2 + lD;
end;

function AddTwice(aC: Currency): Currency;
var
  lD: Currency;
begin
  lD := 1;
  Result := lD + aC * 2;
end;

function EightSub(aC: Currency): Currency;
var
  lD: Currency;
begin
  lD := 1;
  Result := aC * 8 - lD;
end;

function OnceAdd(aC, aD: Currency): Currency;
begin
  Result := aC * 1 + aD;
end;

function TwiceTimesFour(aC, aD: Currency): Currency;
begin
  Result := (aC * 2) * 4 + aD;
end;

function TwiceSum(aC: Currency): Currency;
var
  lIdx: Integer;
begin
  Result := 0;
  for lIdx := 1 to 2 do
    Result := Result + aC * 2;
end;

function TinyConstTimesAdd(aI: LongInt; aD: Currency): Currency;
begin
  Result := Currency(0.0002) * aI + aD;
end;

function TwiceIs(aC, aD: Currency): Boolean;
begin
  Result := aC * 2 = aD;
end;

function TwiceDouble(aC: Currency): Double;
begin
  Result := aC * 2;
end;

function TwiceAddDouble(aC: Currency): Double;
var
  lD: Currency;
begin
  lD := 1;
  Result := aC * 2 + lD;
end;

const
  cFour = 4;

var
  lC, lN, lTiny, lMinusTiny: Currency;
begin
  { with overflow checking }
  Check(ThreeAdd(1.5, 1), 55000, '1.5 * 3 + 1');
  Check(AddThree(1.5, 1), 55000, '1 + 1.5 * 3');
  Check(TwoAdd(1.5, 1), 40000, '1.5 * 2 + 1');
  Check(ThreeSub(1.5, 1), 35000, '1.5 * 3 - 1');
  Check(VarAdd(1.5, 2, 1), 40000, '1.5 * i(2) + 1');
  Check(ThreeFirstAdd(1.5, 1), 55000, '3 * 1.5 + 1');
  Check(NegThreeAdd(1.5, 1), -35000, '1.5 * -3 + 1');
  Check(ThreeSum(1.5), 90000, '1.5 * 3 summed twice');
  CheckBool(ThreeIs(1.5, 4.5), '1.5 * 3 = 4.5');
  CheckBool(not ThreeIs(1.5, 45000), '1.5 * 3 = 45000 is false');
  CheckDouble(ThreeAddDouble(1.5, 1), 5.5, '1.5 * 3 + 1 to a Double');
  Check(CheckedConstTimesCardinalAdd(2, 1), 40000, 'checked 1.5 * u(2) + 1');
  CheckBool(CheckedConstTimesCardinalAbove(2, -1), 'checked 1.5 * u(2) > -1');
{$ifdef FPC_CURRENCY_IS_INT64}
  Check(ThreeAdd(FromRaw(High(Int64) div 3), 0), High(Int64) - 1, 'raw High(Int64) div 3, times 3, + 0');
  CheckBool(ThreeAddRaises(FromRaw(High(Int64) div 3 + 1), 0), 'raw High(Int64) div 3 + 1, times 3, + 0 overflows');
  Check(HalfRangeTimes(High(Cardinal)), 9223372034707292160, 'raw 2^31 times u(High(Cardinal)) + 0');
  CheckBool(HalfRangeAndOneTimesRaises(High(Cardinal)), 'raw 2^31 + 1 times u(High(Cardinal)) overflows');
{$endif FPC_CURRENCY_IS_INT64}

  { a constant times a 32-bit variable }
  Check(ConstTimesAdd(2, 1), 40000, '1.5 * i(2) + 1');
  Check(ConstTimesAdd(-2, 1), -20000, '1.5 * i(-2) + 1');
  Check(TimesConstAdd(2, 1), 40000, 'i(2) * 1.5 + 1');
  Check(SmallConstTimesAdd(2, 1), 10006, '0.0003 * i(2) + 1');
  Check(NegConstTimesAdd(2, 1), -20000, '-1.5 * i(2) + 1');
  Check(ConstTimesCardinalAdd(2, 1), 40000, '1.5 * u(2) + 1');
  Check(AddConstTimes(2, 1), 40000, '1 + 1.5 * i(2)');
  Check(CardinalTimesConstAdd(High(Cardinal), 0), 64424509425000, 'u(High(Cardinal)) * 1.5 + 0');
  CheckBool(ConstTimesCardinalAbove(2, -1), '1.5 * u(2) > -1');
  Check(ConstTimesSub(2, 1), 20000, '1.5 * i(2) - 1');
  Check(ConstTimes(2), 30000, '1.5 * i(2)');
  Check(ConstTimesSum(2), 60000, '1.5 * i(2) summed twice');
  CheckBool(ConstTimesIs(2, 3), '1.5 * i(2) = 3');
  CheckBool(not ConstTimesIs(2, 30000), '1.5 * i(2) = 30000 is false');
  CheckDouble(ConstTimesAddDouble(2, 1), 4, '1.5 * i(2) + 1 to a Double');

  { a constant power of two }
  lC := 1.5;
  lN := -1.25;
  lTiny := FromRaw(1);
  lMinusTiny := FromRaw(-1);
  Check(lC * 1, 15000, '1.5 * 1');
  Check(lC * 2, 30000, '1.5 * 2');
  Check(2 * lC, 30000, '2 * 1.5');
  Check(lC * 8, 120000, '1.5 * 8');
  Check(lC * cFour, 60000, '1.5 * a named 4');
  Check(lN * 2, -25000, '-1.25 * 2');
  Check(lN * 8, -100000, '-1.25 * 8');
  Check(lTiny * 1073741824, 1073741824, '0.0001 * 2^30');
  Check(lTiny * 2147483648, 2147483648, '0.0001 * 2^31');
  Check(lTiny * 4294967296, 4294967296, '0.0001 * 2^32');
  Check(lTiny * 1099511627776, 1099511627776, '0.0001 * 2^40');
  Check(lTiny * 4611686018427387904, 4611686018427387904, '0.0001 * 2^62');
  Check(lMinusTiny * 4294967296, -4294967296, '-0.0001 * 2^32');
  CheckDouble(1 + 8 * lC, 13, '1 + 8 * 1.5 as a Double');
  Check(TwiceAdd(1.5), 40000, '1.5 * 2 + 1');
  Check(AddTwice(1.5), 40000, '1 + 1.5 * 2');
  Check(EightSub(1.5), 110000, '1.5 * 8 - 1');
  Check(OnceAdd(1.5, 1), 25000, '1.5 * 1 + 1');
  Check(TwiceTimesFour(1.5, 1), 130000, '(1.5 * 2) * 4 + 1');
  Check(TwiceSum(1.5), 60000, '1.5 * 2 summed twice');
  Check(TinyConstTimesAdd(3, 1), 10006, '0.0002 * i(3) + 1');
  CheckBool(TwiceIs(1.5, 3), '1.5 * 2 = 3');
  CheckBool(not TwiceIs(1.5, 30000), '1.5 * 2 = 30000 is false');
  CheckDouble(TwiceDouble(1.5), 3, '1.5 * 2 to a Double');
  CheckDouble(TwiceAddDouble(1.5), 4, '1.5 * 2 + 1 to a Double');
  if gFailed <> 0 then
    begin
      Writeln(gFailed, ' of ', gRow, ' rows failed');
      Halt(1);
    end;
  Writeln('ok');
end.
