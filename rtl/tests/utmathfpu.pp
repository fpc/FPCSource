{ Tests for the floating point exceptions, exception masks and rounding modes
  of the math unit. }
unit utmathfpu;

{$mode objfpc}{$H+}
{$OPTIMIZATION NOFASTMATH}
{$MACRO ON}
{$IFDEF FPC_DOTTEDUNITS}
  {$DEFINE MathUnit:=System.Math}
  {$DEFINE BaseMathUnit:=System.BaseMath}
{$ELSE FPC_DOTTEDUNITS}
  {$DEFINE MathUnit:=Math}
  {$DEFINE BaseMathUnit:=BaseMath}
{$ENDIF FPC_DOTTEDUNITS}
{$if not defined(FPUSOFT) and not defined(CPUJVM) and not defined(CPUWASM32)}
  {$DEFINE TEST_SOFTFPU}
{$endif}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  {$IFDEF TEST_SOFTFPU}System.SoftFPU, {$ENDIF}
  System.SysUtils, System.BaseMath, System.Math, System.PUnit, utrtl, utsettings;
{$ELSE FPC_DOTTEDUNITS}
uses
  {$IFDEF TEST_SOFTFPU}softfpu, {$ENDIF}
  SysUtils, BaseMath, Math, punit, utrtl, utsettings;
{$ENDIF FPC_DOTTEDUNITS}

var
  gZero: Double = 0;
  gOne: Double = 1;
{$ifdef FPUSOFT}
  gTwo: Double = 2;
  gThree: Double = 3;
  gFour: Double = 4;
{$endif FPUSOFT}
  gHuge: Double = 1e300;
  gResult: Double;
{$ifdef FPC_HAS_TYPE_EXTENDED}
  gExtZero: Extended = 0;
  gExtResult: Extended;
{$endif FPC_HAS_TYPE_EXTENDED}


{ ---------------------------------------------------------------------
  Exceptions
  ---------------------------------------------------------------------}

// True if aFlags contains exactly the exceptions of aExpected, ignoring exPrecision and exDenormalized
function SameFlags(aFlags, aExpected: TArithmeticExceptions): Boolean;

begin
  Result:=(aFlags-[exPrecision,exDenormalized])=(aExpected-[exPrecision,exDenormalized]);
end;


procedure TestExceptionNames;

var
  lFlags: TArithmeticExceptions;
  lValue: TArithmeticException;

begin
  lValue:=TArithmeticException.exZeroDivide;
  AssertTrue('qualified TArithmeticException value',lValue=exZeroDivide);
  AssertTrue('exAllArithmeticExceptions',
    exAllArithmeticExceptions=[exInvalidOp,exDenormalized,exZeroDivide,exOverflow,exUnderflow,exPrecision]);
  lFlags:=DefaultExceptionFlags;
  AssertTrue('DefaultExceptionFlags is empty',lFlags=[]);
  AssertTrue('LegacyExceptionFlags',LegacyExceptionFlags=[exInvalidOp,exZeroDivide,exOverflow]);
end;


procedure TestGetSetExceptions;

var
  lFlags: TArithmeticExceptions;

begin
  SetExceptionMask(exAllArithmeticExceptions);
  ClearExceptions(False);
  AssertTrue('no flags after ClearExceptions(False)',GetExceptions=[]);

  gResult:=gOne/gZero;
  AssertTrue('masked division by zero sets exZeroDivide',exZeroDivide in GetExceptions);
  ClearExceptions(False);
  AssertTrue('ClearExceptions(False) clears exZeroDivide',GetExceptions=[]);

  gResult:=gOne/gZero;
  gResult:=gHuge*gHuge;
  AssertTrue('division by zero and overflow are pending',SameFlags(GetExceptions,[exZeroDivide,exOverflow]));
  ClearExceptions(False,[exZeroDivide]);
  AssertTrue('ClearExceptions with flags clears only those flags',SameFlags(GetExceptions,[exOverflow]));
  ClearExceptions(False);

  lFlags:=SetExceptions([exUnderflow]);
  AssertTrue('SetExceptions returns the previous flags',lFlags=[]);
  AssertTrue('SetExceptions sets the flags',GetExceptions=[exUnderflow]);
  lFlags:=SetExceptions([]);
  AssertTrue('SetExceptions returns the flags set before',lFlags=[exUnderflow]);
  AssertTrue('SetExceptions([]) clears the flags',GetExceptions=[]);

{$ifdef FPC_HAS_TYPE_EXTENDED}
  gExtResult:=1/gExtZero;
  AssertTrue('masked Extended division by zero sets exZeroDivide',exZeroDivide in GetExceptions);
  ClearExceptions(False);
  AssertTrue('ClearExceptions(False) clears the Extended flags',GetExceptions=[]);
{$endif FPC_HAS_TYPE_EXTENDED}
end;


procedure TestRaiseExceptions;

var
  lRaised: Boolean;

begin
  SetExceptionMask(exAllArithmeticExceptions);
  ClearExceptions(False);
  SetExceptions([exOverflow]);
  RaiseExceptions([exOverflow]);
  AssertTrue('RaiseExceptions clears a masked pending flag without raising',GetExceptions=[]);

  SetExceptionMask(exAllArithmeticExceptions-[exZeroDivide]);
  SetExceptions([exZeroDivide]);
  lRaised:=False;
  try
    RaiseExceptions([exZeroDivide]);
  except
    on E: EZeroDivide do
      lRaised:=True;
  end;
  SetExceptionMask(exAllArithmeticExceptions);
  AssertTrue('RaiseExceptions raises a pending unmasked exception',lRaised);
  AssertTrue('RaiseExceptions clears the raised flag',GetExceptions=[]);
  ClearExceptions;
  RaiseExceptions;
  AssertPassed('ClearExceptions and RaiseExceptions without pending flags');
end;


{$ifdef FPUSOFT}
// Class name of the exception raised by aNum/aDen, or none
function DivideDouble(aNum, aDen: Double): string; noinline;

begin
  Result:='none';
  try
    gResult:=aNum/aDen;
  except
    on E: Exception do
      Result:=E.ClassName;
  end;
end;


procedure TestSoftFloat;

var
  lInexact, lExact: string;

begin
  SetExceptionMask(exAllArithmeticExceptions);
  ClearExceptions(False);
  gResult:=gOne/gThree;
  AssertTrue('masked 1/3 sets exPrecision',exPrecision in GetExceptions);
  ClearExceptions(False);
  SetExceptionMask(exAllArithmeticExceptions-[exPrecision]);
  lInexact:=DivideDouble(gOne,gThree);
  lExact:=DivideDouble(gFour,gTwo);
  SetExceptionMask(exAllArithmeticExceptions);
  ClearExceptions(False);
  AssertEquals('unmasked 1/3','EInvalidOp',lInexact);
  AssertEquals('unmasked exact 4/2','none',lExact);
end;
{$endif FPUSOFT}


{$ifdef TEST_SOFTFPU}
// Class name of the exception raised by the softfpu float64 division aNum/aDen, or none
function SoftFloat64Div(aNum, aDen: Int32): string;

var
  lNum, lDen: float64;

begin
  Result:='none';
  lNum:=int32_to_float64(aNum);
  lDen:=int32_to_float64(aDen);
  try
    float64_div(lNum,lDen);
  except
    on E: Exception do
      Result:=E.ClassName;
  end;
end;


// Class name of the exception raised by the softfpu float32 division aNum/aDen, or none
function SoftFloat32Div(aNum, aDen: Int32): string;

var
  lNum, lDen: float32rec;

begin
  Result:='none';
  lNum:=int32_to_float32(aNum);
  lDen:=int32_to_float32(aDen);
  try
    float32_div(lNum,lDen);
  except
    on E: Exception do
      Result:=E.ClassName;
  end;
end;


procedure TestSoftFloat;

var
  lInexact64, lInexact32, lExact64: string;

begin
  SetExceptionMask(exAllArithmeticExceptions);
  softfloat_exception_flags:=[];
  AssertEquals('masked softfpu float64 1/3','none',SoftFloat64Div(1,3));
  AssertTrue('masked softfpu float64 1/3 sets exPrecision',float_flag_inexact in softfloat_exception_flags);
  softfloat_exception_flags:=[];
  SetExceptionMask(exAllArithmeticExceptions-[exPrecision]);
  lInexact64:=SoftFloat64Div(1,3);
  lInexact32:=SoftFloat32Div(1,3);
  lExact64:=SoftFloat64Div(4,2);
  SetExceptionMask(exAllArithmeticExceptions);
  softfloat_exception_flags:=[];
  AssertEquals('unmasked softfpu float64 1/3','EInvalidOp',lInexact64);
  AssertEquals('unmasked softfpu float32 1/3','EInvalidOp',lInexact32);
  AssertEquals('unmasked softfpu float64 4/2','none',lExact64);
end;
{$endif TEST_SOFTFPU}


procedure MathClear;

begin
  SetExceptions([exZeroDivide]);
  MathUnit.ClearExceptions(True,[exZeroDivide]);
end;


procedure MathRaise;

begin
  SetExceptions([exZeroDivide]);
  MathUnit.RaiseExceptions([exZeroDivide]);
end;


procedure BaseMathClear;

begin
  SetExceptions([exZeroDivide]);
  BaseMathUnit.ClearExceptions(True,[exZeroDivide]);
end;


procedure BaseMathRaise;

begin
  SetExceptions([exZeroDivide]);
  BaseMathUnit.RaiseExceptions([exZeroDivide]);
end;


// Checks that aProc, a routine of at most 512 bytes, raises EZeroDivide at an address inside aProc
procedure CheckExceptAddr(const aName: string; aProc: TProcedure);

var
  lAddr: CodePointer;

begin
  lAddr:=nil;
  try
    aProc();
  except
    on EZeroDivide do
      lAddr:=ExceptAddr;
  end;
  AssertTrue(aName+' raises EZeroDivide',lAddr<>nil);
  AssertTrue(aName+' reports the address of its caller',
    (PtrUInt(lAddr)>PtrUInt(CodePointer(aProc))) and (PtrUInt(lAddr)-PtrUInt(CodePointer(aProc))<=512));
end;


procedure TestExceptionAddress;

begin
  SetExceptionMask(exAllArithmeticExceptions-[exZeroDivide]);
  CheckExceptAddr('Math.ClearExceptions',@MathClear);
  CheckExceptAddr('Math.RaiseExceptions',@MathRaise);
  CheckExceptAddr('BaseMath.ClearExceptions',@BaseMathClear);
  CheckExceptAddr('BaseMath.RaiseExceptions',@BaseMathRaise);
end;


procedure TestSilencedException;

var
  lX, lFloat, lOther: Double;
  i: Integer;

begin
  lX:=-10.0;
  lOther:=1.0;
  for i:=0 to 20 do
    begin
    lFloat:=i*lOther;
    AssertTrue('tw12214: valid operation after a silenced exception',lFloat=i);
    try
      gResult:=Sqrt(lX);
      ClearExceptions(False);
    except
      on EMathError do
        ;
    end;
    end;
end;


// Number of times three correct calls of Power raise an exception
function CountRaised: Integer;

var
  i: Integer;
  lValue: Double;

begin
  Result:=0;
  for i:=1 to 3 do
    try
      lValue:=Power(2,0.5);
      AssertTrue('Power(2,0.5)',Abs(lValue-1.4142135)<=1e-6);
    except
      on EMathError do
        Inc(Result);
    end;
end;


// Checks that at most one call after an exception raises it again
procedure CheckRaisedOnce(const aName: string);

begin
  AssertTrue(aName+' is raised at most once more',CountRaised<=1);
  AssertEquals(aName+' is not raised again',0,CountRaised);
end;


procedure TestExceptionRaisedOnce;

var
  lSingle: Single;

begin
  SetExceptionMask([exDenormalized,exUnderflow,exPrecision]);
  try
    lSingle:=gHuge;
    AssertTrue('1e300 as Single is not 0',lSingle<>0);
  except
    on EMathError do
      ;
  end;
  CheckRaisedOnce('overflow');
  try
    gResult:=gZero/gZero;
    AssertTrue('0/0 is not 1',gResult<>1);
  except
    on EMathError do
      ;
  end;
  CheckRaisedOnce('invalid operation');
end;


{ ---------------------------------------------------------------------
  Exception mask
  ---------------------------------------------------------------------}

{$push}
{$CHECKFPUEXCEPTIONS ON}

// True if the Single division 1/0 raises an exception
function SingleDivideRaises: Boolean;

var
  lOne, lZero, lValue: Single;

begin
  lOne:=1.0;
  lZero:=0.0;
  Result:=False;
  try
    lValue:=lOne/lZero;
    gResult:=lValue;
  except
    on E: Exception do
      Result:=True;
  end;
end;


// True if the Double division 1/0 raises an exception
function DoubleDivideRaises: Boolean;

begin
  Result:=False;
  try
    gResult:=gOne/gZero;
  except
    on E: Exception do
      Result:=True;
  end;
end;


procedure TestExceptionMask;

begin
  AssertTrue('Single 1/0 raises with the default mask',SingleDivideRaises);
  AssertTrue('Double 1/0 raises with the default mask',DoubleDivideRaises);
  SetExceptionMask(exAllArithmeticExceptions);
  AssertFalse('Single 1/0 does not raise when masked',SingleDivideRaises);
  AssertFalse('Double 1/0 does not raise when masked',DoubleDivideRaises);
  SetExceptionMask(exAllArithmeticExceptions-[exZeroDivide]);
  AssertTrue('Single 1/0 raises after removing exZeroDivide from the mask',SingleDivideRaises);
  AssertTrue('Double 1/0 raises after removing exZeroDivide from the mask',DoubleDivideRaises);
end;


procedure TestMaskReadBack;

var
  lMask, lOldMask: TFPUExceptionMask;
  lSOne, lSThree: Single;
  lDOne, lDThree: Double;

begin
  lSOne:=1.0;
  lSThree:=3.0;
  lDOne:=1.0;
  lDThree:=3.0;
  lMask:=[exDenormalized,exOverflow,exUnderflow,exPrecision];
  lOldMask:=SetExceptionMask(lMask);
  AssertTrue('mask after SetExceptionMask',GetExceptionMask=lMask);
  AssertTrue('Single 1/3 is not 0',lSOne/lSThree<>0.0);
  AssertTrue('mask after an inexact Single operation',GetExceptionMask=lMask);
  AssertTrue('Single 1<3',lSOne<lSThree);
  AssertTrue('mask after a Single comparison',GetExceptionMask=lMask);
  AssertTrue('Double 1/3 is not 0',lDOne/lDThree<>0.0);
  AssertTrue('mask after an inexact Double operation',GetExceptionMask=lMask);
  AssertTrue('Double 1<3',lDOne<lDThree);
  AssertTrue('mask after a Double comparison',GetExceptionMask=lMask);
  AssertTrue('SetExceptionMask returns the mask set before',SetExceptionMask(lOldMask)=lMask);
  AssertTrue('mask after restoring the old mask',GetExceptionMask=lOldMask);
end;


{$ifndef GO32V2}
procedure TestUnmaskedPrecision;

var
  lSingle: Single;
  lDouble: Double;
  lInt: Integer;
  lMask: TFPUExceptionMask;
  lOverflow, lPrecision: string;

begin
  lOverflow:='none';
  lPrecision:='none';
  lInt:=0;
  lSingle:=0;
  lMask:=GetExceptionMask;
  SetExceptionMask(lMask-[exOverflow,exUnderflow,exPrecision]);
  try
    lSingle:=CosH(800);
  except
    on E: Exception do
      lOverflow:=E.ClassName;
  end;
  lDouble:=9/200;
  try
    lInt:=Round(lDouble);
  except
    on E: Exception do
      lPrecision:=E.ClassName;
  end;
  ClearExceptions(False);
  SetExceptionMask(lMask);
  gResult:=lSingle+lInt;
  AssertEquals('tw3157: CosH(800) as Single','EOverflow',lOverflow);
  AssertEquals('tw3157: Round(0.045)','EInvalidOp',lPrecision);
end;
{$endif GO32V2}

{$pop}


{ ---------------------------------------------------------------------
  Rounding mode
  ---------------------------------------------------------------------}

type
  { Value with its rounded value for the modes, and the rounded value and its negative calculated by the compiler }
  TRoundCase = record
    Value: Extended;
    Constant, NegConstant: Int64;
    Nearest, Down, Up: Int64;
  end;

const
  { Number of values at the start of RoundCases that are exact enough for all types }
  SmallCount = 12;

  RoundCases: array[1..20] of TRoundCase = (
    (Value: 0.0; Constant: Round(0.0); NegConstant: Round(-0.0); Nearest: 0; Down: 0; Up: 0),
    (Value: 0.4; Constant: Round(0.4); NegConstant: Round(-0.4); Nearest: 0; Down: 0; Up: 1),
    (Value: 0.5; Constant: Round(0.5); NegConstant: Round(-0.5); Nearest: 0; Down: 0; Up: 1),
    (Value: 0.6; Constant: Round(0.6); NegConstant: Round(-0.6); Nearest: 1; Down: 0; Up: 1),
    (Value: 1.0; Constant: Round(1.0); NegConstant: Round(-1.0); Nearest: 1; Down: 1; Up: 1),
    (Value: 1.4; Constant: Round(1.4); NegConstant: Round(-1.4); Nearest: 1; Down: 1; Up: 2),
    (Value: 1.5; Constant: Round(1.5); NegConstant: Round(-1.5); Nearest: 2; Down: 1; Up: 2),
    (Value: 1.6; Constant: Round(1.6); NegConstant: Round(-1.6); Nearest: 2; Down: 1; Up: 2),
    (Value: 2.0; Constant: Round(2.0); NegConstant: Round(-2.0); Nearest: 2; Down: 2; Up: 2),
    (Value: 2.4; Constant: Round(2.4); NegConstant: Round(-2.4); Nearest: 2; Down: 2; Up: 3),
    (Value: 2.5; Constant: Round(2.5); NegConstant: Round(-2.5); Nearest: 2; Down: 2; Up: 3),
    (Value: 2.6; Constant: Round(2.6); NegConstant: Round(-2.6); Nearest: 3; Down: 2; Up: 3),
    (Value: 9999999999998.0; Constant: Round(9999999999998.0); NegConstant: Round(-9999999999998.0); Nearest: 9999999999998; Down: 9999999999998; Up: 9999999999998),
    (Value: 9999999999998.4; Constant: Round(9999999999998.4); NegConstant: Round(-9999999999998.4); Nearest: 9999999999998; Down: 9999999999998; Up: 9999999999999),
    (Value: 9999999999998.5; Constant: Round(9999999999998.5); NegConstant: Round(-9999999999998.5); Nearest: 9999999999998; Down: 9999999999998; Up: 9999999999999),
    (Value: 9999999999998.6; Constant: Round(9999999999998.6); NegConstant: Round(-9999999999998.6); Nearest: 9999999999999; Down: 9999999999998; Up: 9999999999999),
    (Value: 9999999999999.0; Constant: Round(9999999999999.0); NegConstant: Round(-9999999999999.0); Nearest: 9999999999999; Down: 9999999999999; Up: 9999999999999),
    (Value: 9999999999999.4; Constant: Round(9999999999999.4); NegConstant: Round(-9999999999999.4); Nearest: 9999999999999; Down: 9999999999999; Up: 10000000000000),
    (Value: 9999999999999.5; Constant: Round(9999999999999.5); NegConstant: Round(-9999999999999.5); Nearest: 10000000000000; Down: 9999999999999; Up: 10000000000000),
    (Value: 9999999999999.6; Constant: Round(9999999999999.6); NegConstant: Round(-9999999999999.6); Nearest: 10000000000000; Down: 9999999999999; Up: 10000000000000)
  );


// Expected value of Round(aCase.Value) or Round(-aCase.Value)
function ExpectedRound(const aCase: TRoundCase; aMode: TFPURoundingMode; aNegative: Boolean): Int64;

begin
  case aMode of
    rmNearest:
      Result:=aCase.Nearest;
    rmDown:
      if aNegative then
        Result:=aCase.Up
      else
        Result:=aCase.Down;
    rmUp:
      if aNegative then
        Result:=aCase.Down
      else
        Result:=aCase.Up;
  else
    Result:=aCase.Down;
  end;
  if aNegative then
    Result:=-Result;
end;


// Checks Round for all values in the current rounding mode aMode
procedure CheckRound(const aMode: string; aRoundMode: TFPURoundingMode);

var
  i: Integer;
  lNegative: Boolean;
  lExtended: Extended;
  lSingle: Single;
  lCurrency: Currency;
  lExpected: Int64;
  lText: string;

begin
  for i:=Low(RoundCases) to High(RoundCases) do
    for lNegative:=False to True do
      begin
      lExtended:=RoundCases[i].Value;
      if lNegative then
        lExtended:=-lExtended;
      lExpected:=ExpectedRound(RoundCases[i],aRoundMode,lNegative);
      lText:=Format('%s, value %d, negative: %s, ',[aMode,i,BoolToStr(lNegative,True)]);
      AssertEquals('tw11392: '+lText+'Extended',lExpected,Round(lExtended));
      if i<=SmallCount then
        begin
        lSingle:=RoundCases[i].Value;
        lCurrency:=RoundCases[i].Value;
        if lNegative then
          begin
          lSingle:=-lSingle;
          lCurrency:=-lCurrency;
          end;
        AssertEquals(lText+'Single',lExpected,Round(lSingle));
        AssertEquals(lText+'Currency',lExpected,Round(lCurrency));
        end;
      end;
  AssertEquals('tw11392: '+aMode+', constant 2.5',2,Round(2.5));
  AssertEquals('tw11392: '+aMode+', constant 2.6',3,Round(2.6));
  AssertEquals('tw11392: '+aMode+', constant -2.4',-2,Round(-2.4));
  AssertEquals('tw11392: '+aMode+', constant -2.6',-3,Round(-2.6));
end;


procedure TestRoundConstants;

var
  i: Integer;

begin
  for i:=Low(RoundCases) to High(RoundCases) do
    begin
    AssertEquals(Format('tw11392: constant %d',[i]),RoundCases[i].Nearest,RoundCases[i].Constant);
    AssertEquals(Format('tw11392: negative constant %d',[i]),-RoundCases[i].Nearest,RoundCases[i].NegConstant);
    end;
end;


{$PUSH}
{$INLINE ON}
// Returns aValue plus 1
function CurrencyPlusOne(const aValue: Currency): Currency; inline;

begin
  Result:=aValue+1;
end;


procedure TestRoundModes;

begin
  AssertTrue('the default rounding mode is rmNearest',GetRoundMode=rmNearest);
  CheckRound('default',rmNearest);
  AssertEquals('Round of an inlined currency function with a constant argument',1,Round(CurrencyPlusOne(0.25)));
  AssertTrue('SetRoundMode(rmUp) returns rmNearest',SetRoundMode(rmUp)=rmNearest);
  AssertTrue('GetRoundMode returns rmUp',GetRoundMode=rmUp);
  CheckRound('rmUp',rmUp);
  AssertTrue('SetRoundMode(rmDown) returns rmUp',SetRoundMode(rmDown)=rmUp);
  AssertTrue('GetRoundMode returns rmDown',GetRoundMode=rmDown);
  CheckRound('rmDown',rmDown);
  AssertTrue('SetRoundMode(rmTruncate) returns rmDown',SetRoundMode(rmTruncate)=rmDown);
  AssertTrue('GetRoundMode returns rmTruncate',GetRoundMode=rmTruncate);
  CheckRound('rmTruncate',rmTruncate);
  AssertTrue('SetRoundMode(rmNearest) returns rmTruncate',SetRoundMode(rmNearest)=rmTruncate);
  AssertTrue('GetRoundMode returns rmNearest',GetRoundMode=rmNearest);
  CheckRound('rmNearest',rmNearest);
end;
{$POP}


type
  TExpected = array[TFPURoundingMode] of QWord;


procedure CheckLongIntToSingle(aValue: LongInt; const aExpected: TExpected);

var
  lMode: TFPURoundingMode;
  lSingle: Single;
  lBits: LongWord absolute lSingle;

begin
  for lMode:=Low(TFPURoundingMode) to High(TFPURoundingMode) do
    begin
    SetRoundMode(lMode);
    lSingle:=aValue;
    AssertEquals(Format('LongInt $%.8x to Single, mode %d',[aValue,Ord(lMode)]),aExpected[lMode],QWord(lBits));
    end;
end;


procedure CheckInt64ToDouble(aValue: Int64; const aExpected: TExpected);

var
  lMode: TFPURoundingMode;
  lDouble: Double;
  lBits: QWord absolute lDouble;

begin
  for lMode:=Low(TFPURoundingMode) to High(TFPURoundingMode) do
    begin
    SetRoundMode(lMode);
    lDouble:=aValue;
    AssertEquals(Format('Int64 $%.16x to Double, mode %d',[aValue,Ord(lMode)]),aExpected[lMode],lBits);
    end;
end;


procedure CheckQWordToDouble(aValue: QWord; const aExpected: TExpected);

var
  lMode: TFPURoundingMode;
  lDouble: Double;
  lBits: QWord absolute lDouble;

begin
  for lMode:=Low(TFPURoundingMode) to High(TFPURoundingMode) do
    begin
    SetRoundMode(lMode);
    lDouble:=aValue;
    AssertEquals(Format('QWord $%.16x to Double, mode %d',[aValue,Ord(lMode)]),aExpected[lMode],lBits);
    end;
end;


procedure TestIntegerToFloat;

const
  { Bit patterns for rmNearest, rmDown, rmUp and rmTruncate }
  Single1: TExpected = ($4E800000, $4E800000, $4E800001, $4E800000);
  Single2: TExpected = ($4F000000, $4EFFFFFF, $4F000000, $4EFFFFFF);
  Single3: TExpected = ($CF000000, $CF000000, $CEFFFFFF, $CEFFFFFF);
  Double1: TExpected = ($43D0000000000000, $43D0000000000000, $43D0000000000001, $43D0000000000000);
  Double2: TExpected = ($43E0000000000000, $43DFFFFFFFFFFFFF, $43E0000000000000, $43DFFFFFFFFFFFFF);
  Double3: TExpected = (QWord($C3E0000000000000), QWord($C3E0000000000000),
    QWord($C3DFFFFFFFFFFFFF), QWord($C3DFFFFFFFFFFFFF));

begin
  CheckLongIntToSingle($40000001,Single1);
  CheckLongIntToSingle($7fffffff,Single2);
  CheckLongIntToSingle(LongInt($80000001),Single3);
  CheckInt64ToDouble($4000000000000001,Double1);
  CheckInt64ToDouble($7fffffffffffffff,Double2);
  CheckInt64ToDouble(Int64($8000000000000001),Double3);
  CheckQWordToDouble($4000000000000001,Double1);
  CheckQWordToDouble($7fffffffffffffff,Double2);
end;


procedure RegisterTests;

var
  P, S: PSuite;

begin
  P:=EnsureSuite('Math');
  S:=AddSuite('Exceptions',P);
  AddTest('Names',@TestExceptionNames,S);
  AddTest('GetSetExceptions',@TestGetSetExceptions,S);
  AddTest('RaiseExceptions',@TestRaiseExceptions,S);
{$if defined(FPUSOFT) or defined(TEST_SOFTFPU)}
  AddTest('SoftFloat',@TestSoftFloat,S);
{$endif}
  AddTest('Address',@TestExceptionAddress,S);
  AddTest('Silenced',@TestSilencedException,S);
  AddTest('RaisedOnce',@TestExceptionRaisedOnce,S);
  AddTest('Mask',@TestExceptionMask,S);
  AddTest('MaskReadBack',@TestMaskReadBack,S);
{$ifndef GO32V2}
  AddTest('UnmaskedPrecision',@TestUnmaskedPrecision,S);
{$endif}
  S:=AddSuite('RoundMode',P);
  AddTest('Constants',@TestRoundConstants,S);
  AddTest('Round',@TestRoundModes,S);
  AddTest('IntegerToFloat',@TestIntegerToFloat,S);
end;


initialization
  RegisterTests;
end.
