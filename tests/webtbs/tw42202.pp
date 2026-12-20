{ Exp of infinities and NaN does not raise EInvalidOp, issue #42202 }
program tw42202;

{$mode objfpc}{$h+}

uses
  SysUtils, Math;


// Returns aValue; prevents constant folding of the Exp argument
function Opaque(aValue: ValReal): ValReal; noinline;

begin
  Result:=aValue;
end;


// Halts with aCode when aCondition does not hold
procedure Check(aCode: Integer; aCondition: Boolean; const aMsg: string);

begin
  if not aCondition then
    begin
    writeln('Failed: ',aMsg);
    halt(aCode);
    end;
end;


// Runs the Exp checks with exit codes starting at aBase
procedure Run(aBase: Integer; const aMode: string);

var
  lRes: ValReal;
  lDbl: Double;
  lError: string;

begin
  lError:='none';
  try
    lRes:=Exp(Opaque(Infinity));
    Check(aBase+1,lRes=Infinity,'Exp(+Inf) = +Inf, '+aMode);
    lRes:=Exp(Opaque(NegInfinity));
    lDbl:=lRes;
    Check(aBase+2,(lDbl=0) and (PQWord(@lDbl)^ shr 63=0),'Exp(-Inf) = +0, '+aMode);
    lRes:=Exp(Opaque(NaN));
    Check(aBase+3,IsNan(lRes),'Exp(NaN) = NaN, '+aMode);
    lRes:=Exp(Opaque(1.0));
    Check(aBase+4,SameValue(lRes,2.718281828459045),'Exp(1) = e, '+aMode);
  except
    on E: Exception do
      lError:=E.ClassName;
  end;
  Check(aBase+5,lError='none','no exception, got '+lError+', '+aMode);
end;


var
  lOldMask: TArithmeticExceptionMask;

begin
  lOldMask:=SetExceptionMask(GetExceptionMask-[exInvalidOp]);
  Run(0,'exInvalidOp unmasked');
  SetExceptionMask(GetExceptionMask+[exInvalidOp]);
  Run(10,'exInvalidOp masked');
  SetExceptionMask(lOldMask);
  ClearExceptions(False);
  writeln('ok');
end.
