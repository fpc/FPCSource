{ %OPT=-Oonofastmath }
{ masked floating-point exceptions stay pending in GetExceptions, issue #42217 }
program tw42217;

{$mode objfpc}{$h+}

uses
  SysUtils, Math;

var
  gZero: Double = 0;
  gOne: Double = 1;
  gThree: Double = 3;
  gResult: Double;


// Halts with aCode when aCondition does not hold
procedure Check(aCode: Integer; aCondition: Boolean; const aMsg: string);

begin
  if not aCondition then
    begin
    writeln('Failed: ',aMsg);
    halt(aCode);
    end;
end;


// Divides gOne by gZero and returns the class name of the exception raised, or 'none'
function DivideByZero: string;

begin
  Result:='none';
  try
    gResult:=gOne/gZero;
  except
    on E: Exception do
      Result:=E.ClassName;
  end;
end;


var
  lOldMask: TArithmeticExceptionMask;

begin
  lOldMask:=SetExceptionMask(exAllArithmeticExceptions);
  ClearExceptions(False);
  gResult:=gZero/gZero;
  Check(1,exInvalidOp in GetExceptions,'masked 0/0 sets exInvalidOp');
  gResult:=gOne/gThree;
  Check(2,exInvalidOp in GetExceptions,'exInvalidOp still pending after a later operation');
  ClearExceptions(False);
  Check(3,GetExceptions=[],'ClearExceptions(False) clears the pending flags');

  SetExceptionMask(exAllArithmeticExceptions-[exZeroDivide]);
  Check(4,DivideByZero='EZeroDivide','unmasked 1/0 raises EZeroDivide');
  SetExceptionMask(exAllArithmeticExceptions);
  ClearExceptions(False);

{$ifdef FPUSOFT}
  gResult:=gZero/gZero;
  SetExceptionMask(exAllArithmeticExceptions-[exInvalidOp]);
  Check(5,DivideByZero='none','masked 1/0 does not raise for a pending exInvalidOp unmasked later');
  Check(6,[exInvalidOp,exZeroDivide]<=GetExceptions,'exInvalidOp and exZeroDivide are pending');
  SetExceptionMask(exAllArithmeticExceptions);
  ClearExceptions(False);
{$endif FPUSOFT}

  SetExceptionMask(lOldMask);
  writeln('ok');
end.
