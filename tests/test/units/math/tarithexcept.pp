{ Delphi TArithmeticException names, GetExceptions, SetExceptions, RaiseExceptions and ClearExceptions with flags, issue #34144 }
program tarithexcept;

{$mode objfpc}{$h+}

uses
  SysUtils, Math{$if not defined(FPUSOFT) and not defined(CPUJVM) and not defined(CPUWASM32)}, softfpu{$endif};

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


// Halts with aCode when aCondition does not hold
procedure Check(aCode: Integer; aCondition: Boolean; const aMsg: string);

begin
  if not aCondition then
    begin
    writeln('Failed: ',aMsg);
    halt(aCode);
    end;
end;


{ True if aFlags contains exactly the exceptions of aExpected, ignoring exPrecision and exDenormalized }
function SameFlags(aFlags, aExpected: TArithmeticExceptions): Boolean;

begin
  Result:=(aFlags-[exPrecision,exDenormalized])=(aExpected-[exPrecision,exDenormalized]);
end;


{$ifdef FPUSOFT}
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
{$else FPUSOFT}
{$if not defined(CPUJVM) and not defined(CPUWASM32)}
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
{$endif}
{$endif FPUSOFT}


var
  lOldMask: TArithmeticExceptionMask;
  lFlags: TArithmeticExceptions;
  lValue: TArithmeticException;
  lRaised: Boolean;

begin
  lValue:=TArithmeticException.exZeroDivide;
  Check(1,lValue=exZeroDivide,'qualified TArithmeticException value');
  Check(2,exAllArithmeticExceptions=[exInvalidOp,exDenormalized,exZeroDivide,exOverflow,exUnderflow,exPrecision],
    'exAllArithmeticExceptions');
  lFlags:=DefaultExceptionFlags;
  Check(3,lFlags=[],'DefaultExceptionFlags is empty');
  Check(4,LegacyExceptionFlags=[exInvalidOp,exZeroDivide,exOverflow],'LegacyExceptionFlags');

  lOldMask:=SetExceptionMask(exAllArithmeticExceptions);
  ClearExceptions(False);
  Check(10,GetExceptions=[],'no flags after ClearExceptions(False)');

  gResult:=gOne/gZero;
  Check(11,exZeroDivide in GetExceptions,'masked division by zero sets exZeroDivide');
  ClearExceptions(False);
  Check(12,GetExceptions=[],'ClearExceptions(False) clears exZeroDivide');

  gResult:=gOne/gZero;
  gResult:=gHuge*gHuge;
  Check(13,SameFlags(GetExceptions,[exZeroDivide,exOverflow]),'division by zero and overflow are pending');
  ClearExceptions(False,[exZeroDivide]);
  Check(14,SameFlags(GetExceptions,[exOverflow]),'ClearExceptions with flags clears only those flags');
  ClearExceptions(False);

  lFlags:=SetExceptions([exUnderflow]);
  Check(20,lFlags=[],'SetExceptions returns the previous flags');
  Check(21,GetExceptions=[exUnderflow],'SetExceptions sets the flags');
  lFlags:=SetExceptions([]);
  Check(22,lFlags=[exUnderflow],'SetExceptions returns the flags set before');
  Check(23,GetExceptions=[],'SetExceptions([]) clears the flags');

{$ifdef FPC_HAS_TYPE_EXTENDED}
  gExtResult:=1/gExtZero;
  Check(30,exZeroDivide in GetExceptions,'masked Extended division by zero sets exZeroDivide');
  ClearExceptions(False);
  Check(31,GetExceptions=[],'ClearExceptions(False) clears the Extended flags');
{$endif FPC_HAS_TYPE_EXTENDED}

  SetExceptions([exOverflow]);
  RaiseExceptions([exOverflow]);
  Check(40,GetExceptions=[],'RaiseExceptions clears a masked pending flag without raising');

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
  Check(41,lRaised,'RaiseExceptions raises a pending unmasked exception');
  Check(42,GetExceptions=[],'RaiseExceptions clears the raised flag');

{$ifdef FPUSOFT}
  gResult:=gOne/gThree;
  Check(50,exPrecision in GetExceptions,'masked 1/3 sets exPrecision');
  ClearExceptions(False);

  SetExceptionMask(exAllArithmeticExceptions-[exPrecision]);
  Check(51,DivideDouble(gOne,gThree)='EInvalidOp','unmasked 1/3 raises EInvalidOp');
  Check(52,DivideDouble(gFour,gTwo)='none','unmasked exact 4/2 does not raise');
  SetExceptionMask(exAllArithmeticExceptions);
  ClearExceptions(False);
{$else FPUSOFT}
{$if not defined(CPUJVM) and not defined(CPUWASM32)}
  softfloat_exception_flags:=[];
  Check(50,SoftFloat64Div(1,3)='none','masked softfpu float64 1/3 does not raise');
  Check(51,float_flag_inexact in softfloat_exception_flags,'masked softfpu float64 1/3 sets exPrecision');
  softfloat_exception_flags:=[];

  SetExceptionMask(exAllArithmeticExceptions-[exPrecision]);
  Check(52,SoftFloat64Div(1,3)='EInvalidOp','unmasked softfpu float64 1/3 raises EInvalidOp');
  Check(53,SoftFloat32Div(1,3)='EInvalidOp','unmasked softfpu float32 1/3 raises EInvalidOp');
  Check(54,SoftFloat64Div(4,2)='none','unmasked softfpu float64 4/2 does not raise');
  SetExceptionMask(exAllArithmeticExceptions);
  ClearExceptions(False);
{$endif}
{$endif FPUSOFT}

  ClearExceptions;
  RaiseExceptions;
  SetExceptionMask(lOldMask);
  ClearExceptions(False);
  writeln('ok');
end.
