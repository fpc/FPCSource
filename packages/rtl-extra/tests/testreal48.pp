{ %PUNIT }
{ %SKIPTARGET=embedded,msdos,win16 }
{ Unit tests of Real48Utils: Double2Real rounds to nearest, flushes tiny values to zero and overflows, issue #30714 }
program testreal48;

{$mode objfpc}{$H+}

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.PUnit, System.SysUtils, System.Real48utils;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, SysUtils, Real48Utils;
{$ENDIF FPC_DOTTEDUNITS}

const
  TestCount = 10000;

type
  TReal48Bytes = array[0..5] of Byte;


// Returns the double with bit pattern aBits
function BitsToDouble(aBits: Int64): Double;

begin
  Move(aBits,Result,SizeOf(Result));
end;


// Returns the bit pattern of aValue
function DoubleToBits(aValue: Double): Int64;

begin
  Move(aValue,Result,SizeOf(Result));
end;


// Returns the bytes of aValue as hexadecimal text
function Real48ToHex(const aValue: Real48): AnsiString;

var
  i: Integer;

begin
  Result:='';
  for i:=0 to 5 do
    Result:=Result+HexStr(TReal48Bytes(aValue)[i],2);
end;


// Returns a real48 with random mantissa and sign, and an exponent from aMinExp to aMaxExp
function RandomReal48(aMinExp, aMaxExp: Byte): Real48;

var
  i: Integer;

begin
  TReal48Bytes(Result)[0]:=aMinExp+Random(aMaxExp-aMinExp+1);
  for i:=1 to 5 do
    TReal48Bytes(Result)[i]:=Random(256);
end;


// Checks that aActual has the same bytes as aExpected
procedure CheckReal48(const aMsg: AnsiString; const aExpected, aActual: Real48);

begin
  AssertEquals(aMsg,Real48ToHex(aExpected),Real48ToHex(aActual));
end;


// Checks that aValue is converted to a real48 with all bytes zero
procedure CheckZero(const aMsg: AnsiString; aValue: Double);

begin
  AssertEquals(aMsg,'000000000000',Real48ToHex(Double2Real(aValue)));
end;


// Checks that Double2Real raises an exception of class aClass for aValue
procedure CheckRaises(const aMsg: AnsiString; aValue: Double; aClass: ExceptClass);

var
  lClass: TClass;

begin
  lClass:=nil;
  try
    Double2Real(aValue);
  except
    on E: Exception do
      lClass:=E.ClassType;
  end;
  AssertEquals(aMsg,aClass,lClass);
end;


// Returns the largest value of a real48
function LargestReal48: Double;

begin
  Result:=BitsToDouble((Int64(1023+126) shl 52) or (Int64(1) shl 52-(1 shl 13)));
end;


Function TestRoundTrip : TTestString;

var
  lReal: Real48;
  i: Integer;

begin
  Result:='';
  RandSeed:=30714;
  for i:=1 to TestCount do
    begin
    lReal:=RandomReal48(1,255);
    CheckReal48('Real48 to double and back is exact',lReal,Double2Real(Real2Double(lReal)));
    end;
end;


Function TestRounding : TTestString;

var
  lReal, lNext: Real48;
  lBase: Int64;
  i: Integer;

begin
  Result:='';
  RandSeed:=30714;
  for i:=1 to TestCount do
    begin
    lReal:=RandomReal48(1,254);
    lBase:=DoubleToBits(Real2Double(lReal));
    lNext:=Double2Real(BitsToDouble(lBase+(1 shl 13)));
    CheckReal48('Dropped bits below half round down',lReal,Double2Real(BitsToDouble(lBase+1+Random($FFF))));
    CheckReal48('Dropped bits above half round up',lNext,Double2Real(BitsToDouble(lBase+$1001+Random($FFF))));
    if (lBase and (1 shl 13))=0 then
      CheckReal48('Tie with even mantissa stays',lReal,Double2Real(BitsToDouble(lBase+$1000)))
    else
      CheckReal48('Tie with odd mantissa rounds up',lNext,Double2Real(BitsToDouble(lBase+$1000)));
    end;
end;


Function TestNearest : TTestString;

var
  lThird, lTruncated: Double;

begin
  Result:='';
  lThird:=1/3;
  lTruncated:=BitsToDouble(DoubleToBits(lThird) and not Int64($1FFF));
  AssertTrue('1/3 rounds to the nearest real48',
    Abs(Real2Double(Double2Real(lThird))-lThird)<=Abs(Real2Double(Double2Real(lTruncated))-lThird));
  AssertEquals('Mantissa of all ones rounds up into the exponent',
    Double(2.0),Real2Double(Double2Real(BitsToDouble(DoubleToBits(2.0)-1))));
end;


Function TestZero : TTestString;

var
  lValue: Double;

begin
  Result:='';
  CheckZero('Zero is zero',0.0);
  lValue:=-0.0;
  CheckZero('Negative zero is zero',lValue);
  CheckZero('Denormal is zero',BitsToDouble(1));
  CheckZero('1e-300 is zero',1e-300);
  CheckZero('-1e-40 is zero',-1e-40);
  lValue:=BitsToDouble(Int64(1023-128) shl 52);
  AssertTrue('2^-128 is exact',Real2Double(Double2Real(lValue))=lValue);
end;


Function TestOverflow : TTestString;

var
  lLargest: Double;

begin
  Result:='';
  lLargest:=LargestReal48;
  AssertTrue('Largest real48 is exact',Real2Double(Double2Real(lLargest))=lLargest);
  CheckRaises('Value rounding past the largest real48 overflows',lLargest*(1+1/(Int64(1) shl 40)),EOverflow);
  CheckRaises('1e39 overflows',1e39,EOverflow);
  CheckRaises('-1e39 overflows',-1e39,EOverflow);
  CheckRaises('Inf overflows',BitsToDouble($7FF0000000000000),EOverflow);
  CheckRaises('NaN is an invalid operation',BitsToDouble($7FF8000000000000),EInvalidOp);
end;


Function TestMasked : TTestString;

var
  lMask: TFPUExceptionMask;
  lLargest: Double;

begin
  Result:='';
  lLargest:=LargestReal48;
  lMask:=softfloat_exception_mask;
  softfloat_exception_mask:=softfloat_exception_mask+[exOverflow,exInvalidOp];
  try
    AssertTrue('Masked overflow gives the largest real48',Real2Double(Double2Real(1e39))=lLargest);
    AssertTrue('Masked negative overflow gives the negative largest real48',Real2Double(Double2Real(-1e39))=-lLargest);
    CheckZero('Masked NaN gives zero',BitsToDouble($7FF8000000000000));
  finally
    softfloat_exception_mask:=lMask;
  end;
end;


var
  Suite : PSuite;

begin
  Suite:=AddSuite('Real48Utils');
  AddTest('RoundTrip',@TestRoundTrip,Suite);
  AddTest('Rounding',@TestRounding,Suite);
  AddTest('Nearest',@TestNearest,Suite);
  AddTest('Zero',@TestZero,Suite);
  AddTest('Overflow',@TestOverflow,Suite);
  AddTest('Masked',@TestMasked,Suite);
  RunAllSysTests;
end.
