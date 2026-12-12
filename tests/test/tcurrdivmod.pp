{ %skipcpu=jvm }
{ Currency div and mod, by a Currency and by an integer, alone and inside a larger expression: the quotient is
  scaled back into a Currency value, and the expression around a remainder takes it for a scaled Currency value,
  whatever code computes them, also for a Currency divisor whose raw value is a power of two. Where Currency is a
  floating point type, div and mod do not apply to it. }
program tcurrdivmod;

{$mode objfpc}

var
  gRow: LongInt = 0;
  gFailed: LongInt = 0;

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

procedure CheckBool(aValue: Boolean; const aWhat: string);
begin
  Inc(gRow);
  if not aValue then
    begin
      Writeln('row ', gRow, ', ', aWhat, ': false');
      Inc(gFailed);
    end;
end;

{$ifdef FPC_CURRENCY_IS_INT64}
function DivCC(aA, aB: Currency): Currency;
begin
  Result := aA div aB;
end;

function DivCCAdd(aA, aB, aD: Currency): Currency;
begin
  Result := (aA div aB) + aD;
end;

function ModCC(aA, aB: Currency): Currency;
begin
  Result := aA mod aB;
end;

function ModCCAdd(aA, aB, aD: Currency): Currency;
begin
  Result := (aA mod aB) + aD;
end;

function DivCI(aA: Currency; aI: LongInt): Currency;
begin
  Result := aA div aI;
end;

function DivCIAdd(aA: Currency; aI: LongInt; aD: Currency): Currency;
begin
  Result := (aA div aI) + aD;
end;

function ModCI(aA: Currency; aI: LongInt): Currency;
begin
  Result := aA mod aI;
end;

function ModCIAdd(aA: Currency; aI: LongInt; aD: Currency): Currency;
begin
  Result := (aA mod aI) + aD;
end;

function DivLit2(aA: Currency): Currency;
begin
  Result := aA div 2;
end;

function ModLit4Add(aA: Currency): Currency;
begin
  Result := (aA mod 4) + 1;
end;

function ModCCMul(aA, aB: Currency): Currency;
begin
  Result := (aA mod aB) * 3;
end;

function DivCCMul(aA, aB: Currency): Currency;
begin
  Result := (aA div aB) * 3;
end;

function ModCCAddRight(aA, aB, aD: Currency): Currency;
begin
  Result := aD + (aA mod aB);
end;

function ModCCSub(aA, aB, aD: Currency): Currency;
begin
  Result := (aA mod aB) - aD;
end;

function DivCCSub(aA, aB, aD: Currency): Currency;
begin
  Result := (aA div aB) - aD;
end;

function ModCCEquals(aA, aB, aC: Currency): Boolean;
begin
  Result := (aA mod aB) = aC;
end;

function ModCIEquals(aA: Currency; aI: LongInt; aC: Currency): Boolean;
begin
  Result := (aA mod aI) = aC;
end;

{ divisors whose raw (scaled) value is a power of two, positive and negative, below and above 32 bits }
function DivPow2(aA: Currency): Currency;
begin
  Result := aA div Currency(0.0002);
end;

function DivPow2Add(aA: Currency): Currency;
begin
  Result := (aA div Currency(0.0004)) + 1;
end;

function ModPow2(aA: Currency): Currency;
begin
  Result := aA mod Currency(0.0002);
end;

function ModPow2Add(aA: Currency): Currency;
begin
  Result := (aA mod Currency(0.0004)) + 1;
end;

function DivNegPow2(aA: Currency): Currency;
begin
  Result := aA div Currency(-0.0004);
end;

function DivNegPow2Add(aA: Currency): Currency;
begin
  Result := (aA div Currency(-0.0004)) + 1;
end;

function ModNegPow2(aA: Currency): Currency;
begin
  Result := aA mod Currency(-0.0004);
end;

function ModNegPow2Add(aA: Currency): Currency;
begin
  Result := (aA mod Currency(-0.0004)) + 1;
end;

function DivPow32(aA: Currency): Currency;
begin
  Result := aA div Currency(429496.7296);
end;

function ModPow32(aA: Currency): Currency;
begin
  Result := aA mod Currency(429496.7296);
end;
{$endif FPC_CURRENCY_IS_INT64}

begin
{$ifdef FPC_CURRENCY_IS_INT64}
  Check(DivCC(10, 3), 30000, '10 div 3');
  Check(DivCCAdd(10, 3, 1), 40000, '(10 div 3) + 1');
  Check(DivCC(-10, 3), -30000, '-10 div 3');
  Check(ModCC(10, 3), 10000, '10 mod 3');
  Check(ModCCAdd(10, 3, 1), 20000, '(10 mod 3) + 1');
  Check(ModCC(-10, 3), -10000, '-10 mod 3');
  CheckBool(ModCCEquals(10, 3, 1), '(10 mod 3) = 1');
  Check(DivCI(10.5, 2), 50000, '10.5 div LongInt 2');
  Check(DivCIAdd(10.5, 2, 1), 60000, '(10.5 div LongInt 2) + 1');
  Check(DivCI(-10.5, 2), -50000, '-10.5 div LongInt 2');
  Check(ModCI(10.5, 4), 25000, '10.5 mod LongInt 4');
  Check(ModCIAdd(10.5, 4, 1), 35000, '(10.5 mod LongInt 4) + 1');
  Check(ModCI(-10.5, 4), -25000, '-10.5 mod LongInt 4');
  CheckBool(ModCIEquals(10.5, 4, 2.5), '(10.5 mod LongInt 4) = 2.5');
  Check(DivCI(1000000.5, -3), -3333330000, '1000000.5 div LongInt -3');
  Check(ModCI(-1000000.5, 3), -15000, '-1000000.5 mod LongInt 3');
  Check(DivLit2(10.5), 50000, '10.5 div 2');
  Check(ModLit4Add(10.5), 35000, '(10.5 mod 4) + 1');
  Check(ModCCMul(10.5, 3), 45000, '(10.5 mod 3) * 3');
  Check(DivCCMul(10.5, 3), 90000, '(10.5 div 3) * 3');
  Check(ModCCAddRight(10, 3, 5), 60000, '5 + (10 mod 3)');
  Check(ModCCSub(10, 3, 5), -40000, '(10 mod 3) - 5');
  Check(DivCCSub(10, 3, 5), -20000, '(10 div 3) - 5');
  CheckBool(not ModCCEquals(10, 3, 10000), '(10 mod 3) = 10000 is false');
  Check(DivCC(10, -3), -30000, '10 div -3');
  Check(DivCC(-10, -3), 30000, '-10 div -3');
  Check(ModCC(10, -3), 10000, '10 mod -3');
  Check(DivCC(1000000.5, 3), 3333330000, '1000000.5 div 3');
  Check(ModCC(1000000.5, 3), 15000, '1000000.5 mod 3');
  Check(DivCC(900000000000000, 7), 1285714285714280000, '900000000000000 div 7');
  Check(ModCC(900000000000000, 7), 40000, '900000000000000 mod 7');
  Check(DivPow2(10.0004), 500020000, '10.0004 div 0.0002');
  Check(DivPow2Add(10.5), 262510000, '(10.5 div 0.0004) + 1');
  Check(ModPow2(10.0005), 1, '10.0005 mod 0.0002');
  Check(ModPow2Add(10.0007), 10003, '(10.0007 mod 0.0004) + 1');
  Check(ModPow2Add(-10.0007), 9997, '(-10.0007 mod 0.0004) + 1');
  Check(DivNegPow2(10.5), -262500000, '10.5 div -0.0004');
  Check(DivNegPow2Add(10.5), -262490000, '(10.5 div -0.0004) + 1');
  Check(ModNegPow2(10.0007), 3, '10.0007 mod -0.0004');
  Check(ModNegPow2Add(-10.0007), 9997, '(-10.0007 mod -0.0004) + 1');
  Check(DivPow32(1000000.5), 20000, '1000000.5 div 429496.7296');
  Check(ModPow32(1000000.5), 1410070408, '1000000.5 mod 429496.7296');
{$endif FPC_CURRENCY_IS_INT64}
  if gFailed <> 0 then
    begin
      Writeln(gFailed, ' of ', gRow, ' rows failed');
      Halt(1);
    end;
  Writeln('ok');
end.
