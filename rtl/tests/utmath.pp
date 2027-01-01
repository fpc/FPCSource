{ Tests for the math unit: constants, division, powers, trigonometry,
  rounding to digits, random numbers and statistics. }
unit utmath;

{$mode objfpc}{$H+}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Math, System.PUnit, utrtl, utsettings;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Math, punit, utrtl, utsettings;
{$ENDIF FPC_DOTTEDUNITS}


// Fails unless aActual is within aDelta of aExpected
procedure CheckNear(const aMsg: string; aExpected, aActual, aDelta: Float);

var
  lText: string;

begin
  WriteStr(lText,aMsg,': expected ',aExpected,', got ',aActual);
  AssertTrue(lText,Abs(aExpected-aActual)<=aDelta);
end;


{ ---------------------------------------------------------------------
  Constants
  ---------------------------------------------------------------------}

procedure TestMachineEpsilon;

var
{$ifdef FPC_HAS_TYPE_SINGLE}
  lS, lSOne: Single;
{$endif}
{$ifdef FPC_HAS_TYPE_DOUBLE}
  lD, lDOne: Double;
{$endif}
  lE, lEOne: Extended;
  lF, lFOne: Float;

begin
{$ifdef FPC_HAS_TYPE_SINGLE}
  AssertTrue('Single helper and constant are equal',Single.MachineEpsilon=MachEpsSingle);
  lS:=MachEpsSingle;
  AssertTrue('Single bit pattern',PLongWord(@lS)^=$34000000);
  lSOne:=1.0;
  lS:=lSOne+MachEpsSingle;
  AssertTrue('Single 1+epsilon differs from 1',lS<>lSOne);
  lS:=lSOne+MachEpsSingle/2;
  AssertTrue('Single 1+epsilon/2 is 1',lS=lSOne);
{$endif}
{$ifdef FPC_HAS_TYPE_DOUBLE}
  AssertTrue('Double helper and constant are equal',Double.MachineEpsilon=MachEpsDouble);
  lD:=MachEpsDouble;
  AssertTrue('Double bit pattern',PQWord(@lD)^=QWord($3CB0000000000000));
  lDOne:=1.0;
  lD:=lDOne+MachEpsDouble;
  AssertTrue('Double 1+epsilon differs from 1',lD<>lDOne);
  lD:=lDOne+MachEpsDouble/2;
  AssertTrue('Double 1+epsilon/2 is 1',lD=lDOne);
{$endif}
  AssertTrue('Extended helper and constant are equal',Extended.MachineEpsilon=MachEpsExtended);
{$if defined(FPC_HAS_TYPE_EXTENDED) and (sizeof(extended)<>sizeof(double))}
  lE:=MachEpsExtended;
  AssertTrue('Extended exponent',TExtended80Rec(lE)._Exp=$3FC0);
  AssertTrue('Extended fraction',TExtended80Rec(lE).Frac=QWord($8000000000000000));
{$endif}
  lEOne:=1.0;
  lE:=lEOne+MachEpsExtended;
  AssertTrue('Extended 1+epsilon differs from 1',lE<>lEOne);
  lE:=lEOne+MachEpsExtended/2;
  AssertTrue('Extended 1+epsilon/2 is 1',lE=lEOne);
  lFOne:=1.0;
  lF:=lFOne+MachEpsFloat;
  AssertTrue('Float 1+epsilon differs from 1',lF<>lFOne);
  lF:=lFOne+MachEpsFloat/2;
  AssertTrue('Float 1+epsilon/2 is 1',lF=lFOne);
end;


procedure TestMinMaxConstants;

var
  lS: Single;
  lD: Double;
{$if sizeof(extended) <> sizeof(double)}
  lE: Extended;
{$endif}

begin
  lS:=MaxSingle;
  AssertTrue('MaxSingle',PLongWord(@lS)^=$7F7FFFFF);
  lS:=MinSingle;
  AssertTrue('MinSingle',PLongWord(@lS)^=$00800000);
  lD:=MaxDouble;
  AssertTrue('MaxDouble',PQWord(@lD)^=QWord($7FEFFFFFFFFFFFFF));
  lD:=MinDouble;
  AssertTrue('MinDouble',PQWord(@lD)^=QWord($0010000000000000));
{$if sizeof(extended) <> sizeof(double)}
  lE:=MinExtended;
  AssertTrue('MinExtended exponent',TExtended80Rec(lE)._Exp=1);
  AssertTrue('MinExtended fraction',TExtended80Rec(lE).Frac=QWord($8000000000000000));
  lE:=MaxExtended;
  AssertTrue('MaxExtended exponent',TExtended80Rec(lE)._Exp=$7FFE);
  AssertTrue('MaxExtended fraction',TExtended80Rec(lE).Frac=QWord($FFFFFFFFFFFFFFFF));
{$endif}
end;


// Checks IsNan and IsInfinite for a floating point type
generic procedure CheckNaNInf<T>(const aType: string);

var
  lValue: T;

begin
  lValue:=NaN;
  AssertTrue(aType+': IsNan(NaN)',IsNan(lValue));
  AssertFalse(aType+': IsInfinite(NaN)',IsInfinite(lValue));
  lValue:=Infinity;
  AssertTrue(aType+': IsInfinite(Infinity)',IsInfinite(lValue));
  AssertFalse(aType+': IsNan(Infinity)',IsNan(lValue));
  lValue:=NegInfinity;
  AssertTrue(aType+': IsInfinite(NegInfinity)',IsInfinite(lValue));
  lValue:=12341234;
  AssertFalse(aType+': IsNan(12341234)',IsNan(lValue));
  AssertFalse(aType+': IsInfinite(12341234)',IsInfinite(lValue));
  lValue:=0;
  AssertFalse(aType+': IsNan(0)',IsNan(lValue));
  AssertFalse(aType+': IsInfinite(0)',IsInfinite(lValue));
end;


procedure TestNaNInf;

begin
  specialize CheckNaNInf<Single>('Single');
{$ifdef FPC_HAS_TYPE_DOUBLE}
  specialize CheckNaNInf<Double>('Double');
{$endif}
{$ifdef FPC_HAS_TYPE_EXTENDED}
  specialize CheckNaNInf<Extended>('Extended');
{$endif}
end;


{ ---------------------------------------------------------------------
  Division
  ---------------------------------------------------------------------}

procedure CheckLongInt(aDividend, aDivisor, aResult, aRemainder: LongInt);

var
  lResult, lRemainder: LongInt;

begin
  DivMod(aDividend,aDivisor,lResult,lRemainder);
  AssertEquals(Format('LongInt %d/%d result',[aDividend,aDivisor]),aResult,lResult);
  AssertEquals(Format('LongInt %d/%d remainder',[aDividend,aDivisor]),aRemainder,lRemainder);
end;


procedure CheckDWord(aDividend, aDivisor, aResult, aRemainder: DWord);

var
  lResult, lRemainder: DWord;

begin
  DivMod(aDividend,aDivisor,lResult,lRemainder);
  AssertEquals(Format('DWord %u/%u result',[aDividend,aDivisor]),aResult,lResult);
  AssertEquals(Format('DWord %u/%u remainder',[aDividend,aDivisor]),aRemainder,lRemainder);
end;


procedure CheckSmallInt(aDividend: LongInt; aDivisor: Word; aResult, aRemainder: SmallInt);

var
  lResult, lRemainder: SmallInt;

begin
  DivMod(aDividend,aDivisor,lResult,lRemainder);
  AssertEquals(Format('SmallInt %d/%d result',[aDividend,aDivisor]),aResult,lResult);
  AssertEquals(Format('SmallInt %d/%d remainder',[aDividend,aDivisor]),aRemainder,lRemainder);
end;


procedure CheckWord(aDividend: LongInt; aDivisor: Word; aResult, aRemainder: Word);

var
  lResult, lRemainder: Word;

begin
  DivMod(aDividend,aDivisor,lResult,lRemainder);
  AssertEquals(Format('Word %d/%d result',[aDividend,aDivisor]),aResult,lResult);
  AssertEquals(Format('Word %d/%d remainder',[aDividend,aDivisor]),aRemainder,lRemainder);
end;


procedure CheckQWord(aDividend, aDivisor, aResult, aRemainder: QWord);

var
  lResult, lRemainder: QWord;

begin
  DivMod(aDividend,aDivisor,lResult,lRemainder);
  AssertEquals(Format('QWord %u/%u result',[aDividend,aDivisor]),aResult,lResult);
  AssertEquals(Format('QWord %u/%u remainder',[aDividend,aDivisor]),aRemainder,lRemainder);
end;


procedure CheckInt64(aDividend, aDivisor, aResult, aRemainder: Int64);

var
  lResult, lRemainder: Int64;

begin
  DivMod(aDividend,aDivisor,lResult,lRemainder);
  AssertEquals(Format('Int64 %d/%d result',[aDividend,aDivisor]),aResult,lResult);
  AssertEquals(Format('Int64 %d/%d remainder',[aDividend,aDivisor]),aRemainder,lRemainder);
end;


procedure TestDivModSmall;

begin
  CheckWord($ffff,65,1008,15);
  CheckWord(-9,5,65535,65532);
  CheckWord(-1,65535,0,65535);
  CheckWord(Low(LongInt),65535,32768,32768);
  // Low 16 bits of the quotient
  CheckWord(Low(LongInt),5,26215,65533);

  CheckSmallInt($ffff,65,1008,15);
  CheckSmallInt(-9,5,-1,-4);
  CheckSmallInt(-30000,7,-4285,-5);
  CheckSmallInt(32767,1,32767,0);
  CheckSmallInt(Low(LongInt),65535,-32768,-32768);
  // Low 16 bits of the quotient
  CheckSmallInt(Low(LongInt),5,26215,-3);
end;


procedure TestDivMod32;

const
  Dividends: array[0..9] of LongInt = (0, 1, -1, 9, -9, 65535, -65536, 123456789, High(LongInt), Low(LongInt));
  Divisors: array[0..7] of LongInt = (1, 2, -2, 7, -7, 65535, High(LongInt), Low(LongInt));

var
  i, j: Integer;

begin
  CheckDWord($ffff,65,1008,15);
  CheckDWord(123456,23,5367,15);

  CheckLongInt($ffff,65,1008,15);
  CheckLongInt(123456,23,5367,15);
  CheckLongInt(-9,5,-1,-4);
  CheckLongInt(9,-5,-1,4);
  CheckLongInt(-9,-5,1,-4);
  CheckLongInt(High(LongInt),10,214748364,7);
  CheckLongInt(Low(LongInt),5,-429496729,-3);
  CheckLongInt(Low(LongInt),1,Low(LongInt),0);
  CheckLongInt(Low(LongInt),2,-1073741824,0);
  CheckLongInt(Low(LongInt),-2,1073741824,0);
  CheckLongInt(Low(LongInt),High(LongInt),-1,-1);
  CheckLongInt(High(LongInt),Low(LongInt),0,High(LongInt));
  CheckLongInt(Low(LongInt),Low(LongInt),1,0);
  for i:=Low(Dividends) to High(Dividends) do
    for j:=Low(Divisors) to High(Divisors) do
      CheckLongInt(Dividends[i],Divisors[j],Dividends[i] div Divisors[j],Dividends[i] mod Divisors[j]);
end;


procedure TestDivMod64;

begin
  CheckQWord(100,7,14,2);
  CheckQWord(5,7,0,5);
  CheckQWord(High(QWord),10,QWord(1844674407370955161),5);
  CheckQWord(High(QWord),High(QWord),1,0);
  CheckQWord(High(QWord),1,High(QWord),0);
  CheckQWord(High(QWord),QWord($8000000000000001),1,QWord($7FFFFFFFFFFFFFFE));
  CheckQWord(QWord($100000000),QWord($FFFFFFFF),1,1);

  CheckInt64(9,5,1,4);
  CheckInt64(-9,5,-1,-4);
  CheckInt64(9,-5,-1,4);
  CheckInt64(-9,-5,1,-4);
  CheckInt64(-10,5,-2,0);
  CheckInt64(High(Int64),10,922337203685477580,7);
  CheckInt64(Low(Int64),1,Low(Int64),0);
  CheckInt64(Low(Int64),2,-4611686018427387904,0);
  CheckInt64(Low(Int64),3,-3074457345618258602,-2);
  CheckInt64(Low(Int64),-2,4611686018427387904,0);
  CheckInt64(Low(Int64),High(Int64),-1,-1);
  CheckInt64(High(Int64),Low(Int64),0,High(Int64));
  CheckInt64(Low(Int64),Low(Int64),1,0);
end;


procedure TestDivModOverloads;

var
  lQ, lQR: QWord;
  lI, lIR: Int64;
  lL, lLR: LongInt;
  lD, lDR: DWord;
  lW, lWR: Word;

begin
  DivMod(-9,5,lI,lIR);
  AssertTrue('LongInt constants with Int64 variables',(lI=-1) and (lIR=-4));
  DivMod(High(QWord),16,lQ,lQR);
  AssertTrue('Constants with QWord variables',(lQ=QWord($0FFFFFFFFFFFFFFF)) and (lQR=15));
  DivMod(-9,5,lL,lLR);
  AssertTrue('Constants with LongInt variables',(lL=-1) and (lLR=-4));
  DivMod(123456,23,lD,lDR);
  AssertTrue('Constants with DWord variables',(lD=5367) and (lDR=15));
  DivMod($ffff,65,lW,lWR);
  AssertTrue('Constants with Word variables',(lW=1008) and (lWR=15));
end;


// Checks the mod operator and FMod for a floating point type
generic procedure CheckFMod<T>(const aType: string);

  procedure Check(aA, aB, aExpected: T);

  var
    lText: string;
    lValue: T;

  begin
    WriteStr(lText,'tw33167: ',aType,' ',aA,' mod ',aB);
    lValue:=aA mod aB;
    AssertTrue(lText,SameValue(lValue,aExpected));
  end;

begin
  Check(7.7,1.1,0);
  Check(-7.7,1.1,0);
  Check(7.7,-1.1,0);
  Check(-7.7,-1.1,0);
  Check(0.3,0.1,0);
  Check(7.2,1.1,0.6);
  Check(-7.2,1.1,-0.6);
  Check(7.2,-1.1,0.6);
  Check(1,3,1);
  Check(100001,100002,100001);
  Check(1-1/1048576,1,1-1/1048576);
  AssertTrue(aType+' FMod(7.5,2)',FMod(T(7.5),T(2))=1.5);
  AssertTrue(aType+' FMod(-7.5,2)',FMod(T(-7.5),T(2))=-1.5);
  AssertTrue(aType+' FMod(7.5,-2)',FMod(T(7.5),T(-2))=1.5);
  AssertTrue(aType+' FMod(1,3)',FMod(T(1),T(3))=1);
end;


procedure TestFMod;

var
  lA, lB, lValue: Double;
  lFA, lFB, lFValue: Float;

begin
  specialize CheckFMod<Single>('Single');
  specialize CheckFMod<Double>('Double');
  specialize CheckFMod<Float>('Float');
  lA:=7.7;
  lB:=7.7000001;
  lValue:=lA mod lB;
  AssertTrue('tw33167: Double remainder close to the divisor',SameValue(lValue,lA));
  lFA:=5000001;
  lFB:=5000002;
  lFValue:=lFA mod lFB;
  AssertTrue('tw33167: Float remainder close to the divisor',SameValue(lFValue,lFA));
end;


{ ---------------------------------------------------------------------
  Powers
  ---------------------------------------------------------------------}

procedure TestPowerOperator;

var
  lBase, lResult, lExponent: Integer;

begin
  lExponent:=3;
  lResult:=-1 ** lExponent;
  AssertEquals('tw0869: -1 ** 3',-1,lResult);
  lExponent:=4;
  lResult:=-(1 ** lExponent);
  AssertEquals('tw0869: -(1 ** 4)',-1,lResult);
  lResult:=(-1) ** lExponent;
  AssertEquals('tw0869: (-1) ** 4',1,lResult);
  lBase:=1;
  lResult:=- lBase ** lExponent;
  AssertEquals('tw0869: - i ** 4',-1,lResult);
  lResult:=-1 ** lExponent;
  AssertEquals('tw0869: -1 ** 4',-1,lResult);
  lBase:=0;
  lExponent:=6;
  lResult:=lBase ** lExponent;
  AssertEquals('tw0937: 0 ** 6',0,lResult);
  lResult:=(-2) ** 2;
  AssertEquals('tw3005: (-2) ** 2',4,lResult);
  AssertTrue('tw3005: (-2.0) ** 2.0',(-2.0) ** 2.0=4);
  AssertTrue('tw3005: Power(-2.0,2.0)',Power(-2.0,2.0)=4);
  CheckNear('tw4013: 2.0 ** 5.0',32,2.0 ** 5.0,1e-12);
end;


procedure TestIntPower;

var
  lText: string;
{$ifdef FPC_HAS_TYPE_DOUBLE}
  lBase, lValue: Double;
{$endif}

begin
  AssertTrue('IntPower(0,0)',IntPower(0,0)=1);
  CheckNear('tw1792: Power(2,31)',2147483648.0,Power(2,31),1e-5);
{$ifdef FPC_HAS_TYPE_EXTENDED}
  Str(IntPower(2,63):25,lText);
  AssertEquals('tw1792a: Extended IntPower(2,63)',' 9.2233720368547758E+0018',lText);
{$endif}
{$ifdef FPC_HAS_TYPE_DOUBLE}
  Str(Double(IntPower(2,63)):22,lText);
  AssertEquals('tw1792a: Double IntPower(2,63)',' 9.22337203685478E+018',lText);
  lBase:=10;
  lValue:=IntPower(lBase,-314);
  AssertTrue('tw34124: IntPower(10,-314) is tiny',(lValue>=0) and (lValue<1e-300));
  lBase:=2;
  lValue:=IntPower(lBase,-2000);
  AssertTrue('tw34124: IntPower(2,-2000) is 0',lValue=0);
{$endif}
end;


// Checks Power(aBase,aExponent), any NaN matches a NaN
procedure CheckPower(aBase, aExponent, aExpected: Float);

var
  lText: string;
  lValue: Float;

begin
  lValue:=Power(aBase,aExponent);
  WriteStr(lText,'Power(',aBase,',',aExponent,'): expected ',aExpected,', got ',lValue);
  if IsNan(aExpected) then
    AssertTrue(lText,IsNan(lValue))
  else
    AssertTrue(lText,not IsNan(lValue) and (lValue=aExpected));
end;


procedure TestPowerBorderCases;

var
  lPosInf, lNegInf, lNaN, lBig, lBigOdd: Float;

begin
  lPosInf:=Infinity;
  lNegInf:=NegInfinity;
  CheckPower(0,0,1);
  CheckPower(-1,lPosInf,1);
  CheckPower(-1,lNegInf,1);
  CheckPower(1,lPosInf,1);
  CheckPower(1,lNegInf,1);
  CheckPower(2,10,1024);
  CheckPower(-2,3,-8);

  SetExceptionMask(exAllArithmeticExceptions);
  lNaN:=NaN;
  CheckPower(1,lNaN,1);
  CheckPower(lNaN,0,1);
  CheckPower(lNaN,1,lNaN);
  CheckPower(2,lNaN,lNaN);
  CheckPower(lNaN,lPosInf,lNaN);

  CheckPower(0.5,lPosInf,0);
  CheckPower(-0.5,lPosInf,0);
  CheckPower(2,lPosInf,lPosInf);
  CheckPower(-2,lPosInf,lPosInf);
  CheckPower(0.5,lNegInf,lPosInf);
  CheckPower(-0.5,lNegInf,lPosInf);
  CheckPower(2,lNegInf,0);
  CheckPower(-2,lNegInf,0);
  CheckPower(0,lPosInf,0);
  CheckPower(0,lNegInf,lPosInf);

  lBig:=1e10;
  lBigOdd:=lBig+1;
  CheckPower(-2,lBig,lPosInf);
  CheckPower(-2,lBigOdd,lNegInf);
  CheckPower(-1,lBig,1);
  CheckPower(-1,lBigOdd,-1);
  CheckPower(-0.5,-lBig,lPosInf);
  CheckPower(-0.5,lBigOdd,0);
end;


{ ---------------------------------------------------------------------
  Trigonometry
  ---------------------------------------------------------------------}

const
{$if defined(cpuarm) or defined(cpumips) or defined(cpuaarch64)}
  ArcTanDelta = 1E-13;
{$else}
  ArcTanDelta = 1E-14;
{$endif}
  SinDelta = 1E-15;

  AngleCount = 36;

  { Sine of 10, 20 .. 360 degrees }
  Sines: array[1..AngleCount] of Double = (
    1.7364817766693035E-0001, 3.4202014332566873E-0001, 5.0000000000000000E-0001, 6.4278760968653933E-0001,
    7.6604444311897804E-0001, 8.6602540378443865E-0001, 9.3969262078590838E-0001, 9.8480775301220806E-0001,
    1.0000000000000000E+0000, 9.8480775301220806E-0001, 9.3969262078590838E-0001, 8.6602540378443865E-0001,
    7.6604444311897804E-0001, 6.4278760968653933E-0001, 5.0000000000000000E-0001, 3.4202014332566873E-0001,
    1.7364817766693035E-0001, -5.4210108624275222E-0020, -1.7364817766693035E-0001, -3.4202014332566873E-0001,
    -5.0000000000000000E-0001, -6.4278760968653933E-0001, -7.6604444311897804E-0001, -8.6602540378443865E-0001,
    -9.3969262078590838E-0001, -9.8480775301220806E-0001, -1.0000000000000000E+0000, -9.8480775301220806E-0001,
    -9.3969262078590838E-0001, -8.6602540378443865E-0001, -7.6604444311897804E-0001, -6.4278760968653933E-0001,
    -5.0000000000000000E-0001, -3.4202014332566873E-0001, -1.7364817766693035E-0001, 1.0842021724855044E-0019
  );


// aDegrees in radians
function Rad(aDegrees: Float): Float;

begin
  Result:=aDegrees/Float(180.0)*Pi;
end;


// Compares Tan(aDegrees) with the quotient of the sine and the cosine
procedure CheckTan(aDegrees: Integer);

var
  lExpected, lValue: Double;

begin
  lExpected:=Sin(Rad(aDegrees))/Cos(Rad(aDegrees));
  lValue:=Tan(Rad(aDegrees));
  CheckNear(Format('Tan(%d)',[aDegrees]),lExpected,lValue,SinDelta*Max(1,Abs(lValue)+Abs(lExpected)));
end;


procedure TestSinCosTan;

var
  i: Integer;
  lExpected, lValue: Double;
  lSin, lCos, lDummy: Float;

begin
  for i:=1 to AngleCount do
    begin
    lValue:=Sin(Rad(i*10));
    CheckNear(Format('Sin(%d)',[i*10]),Sines[i],lValue,SinDelta);
    lExpected:=Sin(Pi/2-Rad(i*10));
    lValue:=Cos(Rad(i*10));
    CheckNear(Format('Cos(%d)',[i*10]),lExpected,lValue,SinDelta);
    if (i<>9) and (i<>27) then
      CheckTan(i*10);
    SinCos(Pi/2-Rad(i*10),lSin,lDummy);
    SinCos(Rad(i*10),lDummy,lCos);
    CheckNear(Format('SinCos(%d)',[i*10]),lSin,lCos,SinDelta);
    end;
  CheckNear('Tan(89.999)',57295.7794,Tan(Rad(89.999)),1e-3);
  CheckNear('Tan(-89.999)',-57295.7794,Tan(Rad(-89.999)),1e-3);
end;


procedure TestTanPoles;

begin
  AssertTrue('Tan(90) is huge',Abs(Tan(Rad(90)))>1e10);
  AssertTrue('Tan(-90) is huge',Abs(Tan(Rad(-90)))>1e10);
  CheckTan(90);
  CheckTan(270);
end;


// Checks SinCos and ArcCos for a floating point type
generic procedure CheckSinCos<T>(const aType: string; aDelta: T);

var
  lSin, lCos: T;

begin
  SinCos(0,lSin,lCos);
  AssertTrue(aType+': sine of 0',SameValue(lSin,0));
  AssertTrue(aType+': cosine of 0',SameValue(lCos,1));
  SinCos(Pi,lSin,lCos);
  AssertTrue(aType+': sine of pi',SameValue(lSin,0));
  AssertTrue(aType+': cosine of pi',SameValue(lCos,-1));
  lSin:=ArcCos(T(1));
  AssertTrue(aType+': ArcCos(1)',lSin=0);
  lSin:=ArcCos(T(-1));
  AssertTrue(aType+': ArcCos(-1)',SameValue(lSin,T(Pi),aDelta));
end;


procedure TestSinCosTypes;

begin
  specialize CheckSinCos<Single>('Single',0);
  specialize CheckSinCos<Double>('Double',0);
  specialize CheckSinCos<Extended>('Extended',1e-12);
end;


procedure TestArcSin;

var
  i, lExpected: Integer;
  lDegrees, lValue: Extended;

begin
  for i:=-179 to 179 do
    begin
    lDegrees:=i;
    lValue:=RadToDeg(ArcSin(Sin(DegToRad(lDegrees))));
    if i>90 then
      lExpected:=180-i
    else if i<-90 then
      lExpected:=-180-i
    else
      lExpected:=i;
    CheckNear(Format('tw0788: ArcSin(Sin(%d))',[i]),lExpected,lValue,1e-5);
    if (Abs(i)<90) and (i<>0) then
      AssertTrue(Format('tw0788: ArcSin(Sin(%d)) relative error',[i]),Abs((lValue-lDegrees)/lDegrees)<=1e-6);
    end;
end;


procedure TestArcTan;

var
  i: Integer;
  lValue: Double;

begin
  for i:=-8 to 8 do
    if i<>0 then
      begin
      lValue:=ArcTan(Tan(Rad(i*10)))/Pi*Float(180);
      CheckNear(Format('ArcTan(Tan(%d))',[i*10]),i*10,lValue,ArcTanDelta);
      end;
end;


// Checks ArcTan2 in degrees
procedure CheckArcTan2(aY, aX: Integer; aDegrees: Float);

begin
  CheckNear(Format('ArcTan2(%d,%d)',[aY,aX]),aDegrees,ArcTan2(aY,aX)/Pi*Float(180),1e-10);
end;


procedure TestArcTan2;

var
  lOne: Extended;

begin
  lOne:=1;
  AssertTrue('tw0788: ArcTan2(ArcTan2(1,1),1)',ArcTan2(ArcTan2(1,1),lOne)=ArcTan(ArcTan(1)/lOne));
  AssertTrue('tw2452: ArcTan2(1,1)',Abs(ArcTan2(1,1)-7.8539816339744831E-0001)<=4.0E-0019);
  AssertTrue('tw2452: ArcTan2(0,1)',ArcTan2(0,1)=0.0);
  AssertTrue('tw2452: ArcTan2(1,0)',Abs(ArcTan2(1,0)-1.5707963267948966E+0000)<=2.0E-0017);
  AssertTrue('tw2452: ArcTan2(-1,0)',Abs(ArcTan2(-1,0)+1.5707963267948966E+0000)<=2.0E-0017);
  AssertTrue('tw2452: ArcTan2(0,0)',ArcTan2(0,0)=0.0);
  CheckArcTan2(1,1,45);
  CheckArcTan2(1,-1,135);
  CheckArcTan2(-1,-1,-135);
  CheckArcTan2(-1,1,-45);
  CheckArcTan2(0,0,0);
  CheckArcTan2(0,1,0);
  CheckArcTan2(1,0,90);
  CheckArcTan2(0,-1,180);
  CheckArcTan2(-1,0,-90);
end;


{ ---------------------------------------------------------------------
  Rounding to digits
  ---------------------------------------------------------------------}

procedure TestRoundTo;

var
  lDouble: Double;
  lSingle: Single;
{$ifdef FPC_HAS_TYPE_EXTENDED}
  lExtended: Extended;
{$endif}

begin
  lDouble:=Double(High(Int64))+1;
  AssertTrue('Double High(Int64)+1, 0 digits, unchanged',RoundTo(lDouble,0)=lDouble);
  lDouble:=Double(High(Int64))/10+1;
  AssertTrue('Double High(Int64)/10+1, -1 digits, unchanged',RoundTo(lDouble,-1)=lDouble);
  lDouble:=-1e300;
  AssertTrue('Double -1e300, 2 digits, unchanged',RoundTo(lDouble,2)=lDouble);
  AssertTrue('Double 2^52-0.5 rounds to even',RoundTo(Double(4503599627370495.5),0)=4503599627370496.0);
  AssertTrue('Double 1250, 2 digits, banker''s rounding',RoundTo(Double(1250),2)=1200);
  AssertTrue('Double 1234.5678, -2 digits',SameValue(RoundTo(Double(1234.5678),-2),1234.57));
  AssertTrue('Double NaN stays NaN',IsNan(RoundTo(Double(NaN),0)));
  AssertTrue('Double Inf stays Inf',RoundTo(Double(Infinity),-2)=Infinity);
  AssertTrue('Double -Inf stays -Inf',RoundTo(Double(NegInfinity),2)=NegInfinity);

  lSingle:=1e20;
  AssertTrue('Single 1e20, 0 digits, unchanged',RoundTo(lSingle,0)=lSingle);
  lSingle:=-1e30;
  AssertTrue('Single -1e30, -3 digits, unchanged',RoundTo(lSingle,-3)=lSingle);
  lSingle:=2.5;
  AssertTrue('Single 2.5 rounds to even',RoundTo(lSingle,0)=2);
  lSingle:=NaN;
  AssertTrue('Single NaN stays NaN',IsNan(RoundTo(lSingle,0)));
  lSingle:=Infinity;
  AssertTrue('Single Inf stays Inf',RoundTo(lSingle,0)=Infinity);

{$ifdef FPC_HAS_TYPE_EXTENDED}
  lExtended:=1e30;
  AssertTrue('Extended 1e30, 0 digits, unchanged',RoundTo(lExtended,0)=lExtended);
  lExtended:=-Extended(High(Int64))*4;
  AssertTrue('Extended -4*High(Int64), -1 digits, unchanged',RoundTo(lExtended,-1)=lExtended);
  lExtended:=1250;
  AssertTrue('Extended 1250, 2 digits, banker''s rounding',RoundTo(lExtended,2)=1200);
  lExtended:=NaN;
  AssertTrue('Extended NaN stays NaN',IsNan(RoundTo(lExtended,0)));
{$endif}
end;


procedure TestSimpleRoundTo;

var
  i: Integer;
  lExpected, lValue, lNegative: Extended;

begin
  for i:=0 to 999 do
    begin
    lValue:=SimpleRoundTo(i/1000,-2);
    lNegative:=SimpleRoundTo(-i/1000,-2);
    AssertTrue(Format('tw10159: %d/1000 and its negative round alike',[i]),Abs(lNegative)=Abs(lValue));
    lExpected:=((i+5) div 10)/100;
    // The binary value of a decimal half can be on either side of it
    if i mod 10=5 then
      CheckNear(Format('tw10159: SimpleRoundTo(%d/1000,-2)',[i]),lExpected,lValue,0.010001)
    else
      CheckNear(Format('tw10159: SimpleRoundTo(%d/1000,-2)',[i]),lExpected,lValue,1e-12);
    end;
end;


{ ---------------------------------------------------------------------
  Random numbers
  ---------------------------------------------------------------------}

procedure CheckRandomRange(aFrom, aTo: LongInt);

var
  lValue: LongInt;

begin
  lValue:=RandomRange(aFrom,aTo);
  AssertTrue(Format('tw16108: RandomRange(%d,%d)=%d',[aFrom,aTo,lValue]),(lValue>=Min(aFrom,aTo)) and (lValue<Max(aFrom,aTo)));
end;


procedure CheckRandomRange64(aFrom, aTo: Int64);

var
  lValue: Int64;

begin
  lValue:=RandomRange(aFrom,aTo);
  AssertTrue(Format('tw16108: Int64 RandomRange(%d,%d)=%d',[aFrom,aTo,lValue]),(lValue>=Min(aFrom,aTo)) and (lValue<Max(aFrom,aTo)));
end;


procedure TestRandomRange;

var
  i: Integer;

begin
  Randomize;
  for i:=1 to 100 do
    begin
    CheckRandomRange(-4,-7);
    CheckRandomRange(-7,-4);
    CheckRandomRange(10,-3);
    CheckRandomRange(-3,10);
    CheckRandomRange(5,10);
    CheckRandomRange(10,5);
    CheckRandomRange64(Low(Int64)+1,Low(Int64)+10);
    CheckRandomRange64(Low(Int64)+10,Low(Int64)+1);
    CheckRandomRange64(10,-3);
    CheckRandomRange64(-3,10);
    CheckRandomRange64(5,10);
    CheckRandomRange64(10,5);
    end;
end;


procedure TestRandomFrom;

const
  Singles: array[0..2] of Single = (1.5, 2.5, 3.5);
  Doubles: array[0..2] of Double = (1.25, 2.25, 3.25);
  Extendeds: array[0..2] of Extended = (1.75, 2.75, 3.75);
  Integers: array[0..2] of Integer = (10, 20, 30);
  Int64s: array[0..2] of Int64 = (100, 200, 300);

var
  lSeen: array[0..2] of Boolean;
  lSingle: Single;
  lDouble: Double;
  lExtended: Extended;
  i, j: Integer;

begin
  RandSeed:=41975;
  FillChar(lSeen,SizeOf(lSeen),0);
  for i:=1 to 200 do
    begin
    lSingle:=RandomFrom(Singles);
    j:=0;
    while (j<=High(Singles)) and (Singles[j]<>lSingle) do
      Inc(j);
    AssertTrue('RandomFrom(array of Single) returns an element',j<=High(Singles));
    lSeen[j]:=True;
    end;
  AssertTrue('RandomFrom(array of Single) returns every element',lSeen[0] and lSeen[1] and lSeen[2]);
  for i:=1 to 50 do
    begin
    lDouble:=RandomFrom(Doubles);
    AssertTrue('RandomFrom(array of Double) returns an element',(lDouble=1.25) or (lDouble=2.25) or (lDouble=3.25));
    lExtended:=RandomFrom(Extendeds);
    AssertTrue('RandomFrom(array of Extended) returns an element',(lExtended=1.75) or (lExtended=2.75) or (lExtended=3.75));
    j:=RandomFrom(Integers);
    AssertTrue('RandomFrom(array of Integer) returns an element',(j=10) or (j=20) or (j=30));
    AssertTrue('RandomFrom(array of Int64) returns an element',RandomFrom(Int64s) mod 100=0);
    end;
  AssertTrue('RandomFrom(array of Single) returns a Single',SizeOf(RandomFrom(Singles))=SizeOf(Single));
  AssertTrue('RandomFrom(array of Double) returns a Double',SizeOf(RandomFrom(Doubles))=SizeOf(Double));
  AssertTrue('RandomFrom(array of Extended) returns an Extended',SizeOf(RandomFrom(Extendeds))=SizeOf(Extended));
  AssertTrue('RandomFrom of a one-element array constructor',RandomFrom([42.5])=42.5);
end;


procedure TestRandG;

const
  Mean = 5;
  StdDev = 1.5;
  BucketCount = 80;
  BucketWidth = 0.125;
{$ifdef FPUSOFT}
  SampleCount = 100000;
{$else}
  SampleCount = 1000000;
{$endif}

var
  lHistogram: array[-1..BucketCount] of LongInt;
  i: LongInt;
  lExpected: Double;

begin
  RandSeed:=1;
  FillChar(lHistogram,SizeOf(lHistogram),0);
  for i:=1 to SampleCount do
    Inc(lHistogram[Round(EnsureRange(RandG(Mean,StdDev)/BucketWidth,-1,BucketCount))]);
  AssertTrue('RandG: at most 0.1% of the values is out of range',lHistogram[-1]+lHistogram[BucketCount]<=SampleCount div 1000);
  for i:=1 to BucketCount-1 do
    begin
    lExpected:=SampleCount*BucketWidth/(StdDev*Sqrt(2*Pi))*Exp(-Sqr((i*BucketWidth-Mean)/StdDev)/2);
    CheckNear(Format('RandG: number of values around %d/8',[i]),lExpected,lHistogram[i],5*Sqrt(lExpected)+5);
    end;
end;


{ ---------------------------------------------------------------------
  Statistics
  ---------------------------------------------------------------------}

// Checks the statistics functions for an array with the numbers 1 to 10, every number n occurs n times
generic procedure CheckStatistics<T>(const aType: string);

var
  lData: array of T;
  i, j, lCount: Integer;
  lR: array[0..5] of Float;

  procedure Check(const aName: string; aExpected, aActual: Float);

  begin
    CheckNear(aType+' '+aName,aExpected,aActual,1e-12*Max(1,Max(Abs(aExpected),Abs(aActual))));
  end;

begin
  SetLength(lData,55);
  lCount:=0;
  for i:=1 to 10 do
    for j:=1 to i do
      begin
      lData[lCount]:=i;
      Inc(lCount);
      end;
  Check('Sum',385,Sum(lData));
  Check('SumOfSquares',3025,SumOfSquares(lData));
  SumsAndSquares(lData,lR[0],lR[1]);
  Check('SumsAndSquares: sum',385,lR[0]);
  Check('SumsAndSquares: sum of squares',3025,lR[1]);
  MeanAndStdDev(lData,lR[0],lR[1]);
  Check('MeanAndStdDev: mean',7,lR[0]);
  Check('MeanAndStdDev: standard deviation',2.4720661623652209829,lR[1]);
  MomentSkewKurtosis(lData,lR[0],lR[1],lR[2],lR[3],lR[4],lR[5]);
  Check('MomentSkewKurtosis: m1',7,lR[0]);
  Check('MomentSkewKurtosis: m2',6,lR[1]);
  Check('MomentSkewKurtosis: m3',-8.4,lR[2]);
  Check('MomentSkewKurtosis: m4',85.2,lR[3]);
  Check('MomentSkewKurtosis: skew',-0.571547606649408222919,lR[4]);
  Check('MomentSkewKurtosis: kurtosis',2.3+2/30,lR[5]);
end;


procedure TestStatistics;

begin
  specialize CheckStatistics<Single>('Single');
  specialize CheckStatistics<Double>('Double');
{$if sizeof(extended) <> sizeof(double)}
  specialize CheckStatistics<Extended>('Extended');
{$endif}
end;


procedure RegisterTests;

var
  P, S: PSuite;

begin
  P:=EnsureSuite('Math');
  S:=AddSuite('Constants',P);
  AddTest('MachineEpsilon',@TestMachineEpsilon,S);
  AddTest('MinMax',@TestMinMaxConstants,S);
  AddTest('NaNInf',@TestNaNInf,S);
  S:=AddSuite('Division',P);
  AddTest('DivModSmall',@TestDivModSmall,S);
  AddTest('DivMod32',@TestDivMod32,S);
  AddTest('DivMod64',@TestDivMod64,S);
  AddTest('DivModOverloads',@TestDivModOverloads,S);
  AddTest('FMod',@TestFMod,S);
  S:=AddSuite('Powers',P);
  AddTest('PowerOperator',@TestPowerOperator,S);
  AddTest('IntPower',@TestIntPower,S);
  AddTest('PowerBorderCases',@TestPowerBorderCases,S);
  S:=AddSuite('Trigonometry',P);
  AddTest('SinCosTan',@TestSinCosTan,S);
  AddTest('TanPoles',@TestTanPoles,S);
  AddTest('SinCosTypes',@TestSinCosTypes,S);
  AddTest('ArcSin',@TestArcSin,S);
  AddTest('ArcTan',@TestArcTan,S);
  AddTest('ArcTan2',@TestArcTan2,S);
  S:=AddSuite('RoundTo',P);
  AddTest('RoundTo',@TestRoundTo,S);
  AddTest('SimpleRoundTo',@TestSimpleRoundTo,S);
  S:=AddSuite('Random',P);
  AddTest('RandomRange',@TestRandomRange,S);
  AddTest('RandomFrom',@TestRandomFrom,S);
  AddTest('RandG',@TestRandG,S);
  S:=AddSuite('Statistics',P);
  AddTest('Statistics',@TestStatistics,S);
end;


initialization
  RegisterTests;
end.
