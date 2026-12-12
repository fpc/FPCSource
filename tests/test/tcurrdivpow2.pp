{ %skipcpu=jvm }
{ Currency div and mod by a Currency constant whose raw (scaled) value is a power of two, positive and negative, below
  and above 32 bits, alone and inside an addition. Where Currency is a floating point type, div and mod do not apply
  to it. }
program tcurrdivpow2;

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

{$ifdef FPC_CURRENCY_IS_INT64}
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
