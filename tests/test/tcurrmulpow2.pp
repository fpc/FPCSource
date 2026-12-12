{ %skipcpu=jvm }
{ A Currency multiplied by a constant power of two, alone and in a larger expression, without overflow checking.
  Where the ALU is narrower than 64 bits, such a multiplication must not become a shift whose count is the
  Currency constant. }
program tcurrmulpow2;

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

function FromRaw(aRaw: Int64): Currency;
begin
  PInt64(@Result)^ := aRaw;
end;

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
  Check(TinyConstTimesAdd(3, 1), 10006, 'a constant 0.0002 * i(3) + 1');
  Inc(gRow);
  if not TwiceIs(1.5, 3) then
    begin
      Writeln('row ', gRow, ', 1.5 * 2 = 3: false, expected true');
      Inc(gFailed);
    end;
  Inc(gRow);
  if TwiceIs(1.5, 30000) then
    begin
      Writeln('row ', gRow, ', 1.5 * 2 = 30000: true, expected false');
      Inc(gFailed);
    end;
  CheckDouble(TwiceDouble(1.5), 3, '1.5 * 2 to a Double');
  CheckDouble(TwiceAddDouble(1.5), 4, '1.5 * 2 + 1 to a Double');
  if gFailed <> 0 then
    Halt(1);
  Writeln('ok');
end.
