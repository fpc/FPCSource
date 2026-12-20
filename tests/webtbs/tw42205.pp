{ ArcTan2 returns the IEEE results for signed zeros, infinities and NaN, issue #42205 }
program tw42205;

{$mode objfpc}{$h+}

uses
  SysUtils, Math;


// Returns the Double with bit pattern aBits
function FromBits(aBits: QWord): Double;

begin
  Result:=PDouble(@aBits)^;
end;


// Returns True when the sign bit of aValue is set
function IsNegative(aValue: Double): Boolean;

begin
  Result:=(PQWord(@aValue)^ shr 63)<>0;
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


// Halts with aCode when aActual is not close to aExpected
procedure CheckNear(aCode: Integer; aActual, aExpected: Double; const aMsg: string);

begin
  Check(aCode,not IsNan(aActual) and (Abs(aActual-aExpected)<2E-15),aMsg);
end;


// Halts with aCode when aActual is not a zero with sign aNegative
procedure CheckZero(aCode: Integer; aActual: Double; aNegative: Boolean; const aMsg: string);

begin
  Check(aCode,(aActual=0.0) and (IsNegative(aActual)=aNegative),aMsg);
end;


var
  lPZero, lNZero, lQNaN, lSNaN, lInf, lNInf, lOne, lMinusOne: Double;
  lOldMask: TFPUExceptionMask;
  lError: string;

begin
  lPZero:=FromBits(0);
  lNZero:=FromBits($8000000000000000);
  lQNaN:=FromBits($7FF8000000000001);
  lSNaN:=FromBits($7FF0000000000001);
  lInf:=Infinity;
  lNInf:=NegInfinity;
  lOne:=1;
  lMinusOne:=-1;

  CheckZero(1,ArcTan2(lPZero,lPZero),False,'atan2(+0,+0) = +0');
  CheckNear(2,ArcTan2(lPZero,lNZero),Pi,'atan2(+0,-0) = +Pi');
  CheckNear(3,ArcTan2(lNZero,lNZero),-Pi,'atan2(-0,-0) = -Pi');
  CheckZero(4,ArcTan2(lNZero,lPZero),True,'atan2(-0,+0) = -0');
  CheckNear(5,ArcTan2(lNZero,lMinusOne),-Pi,'atan2(-0,-1) = -Pi');

  CheckNear(10,ArcTan2(lInf,lOne),Pi/2,'atan2(+Inf,1) = +Pi/2');
  CheckNear(11,ArcTan2(lNInf,lOne),-Pi/2,'atan2(-Inf,1) = -Pi/2');
  CheckZero(12,ArcTan2(lOne,lInf),False,'atan2(+1,+Inf) = +0');
  CheckZero(13,ArcTan2(lMinusOne,lInf),True,'atan2(-1,+Inf) = -0');
  CheckNear(14,ArcTan2(lOne,lNInf),Pi,'atan2(+1,-Inf) = +Pi');
  CheckNear(15,ArcTan2(lMinusOne,lNInf),-Pi,'atan2(-1,-Inf) = -Pi');
  CheckNear(16,ArcTan2(lInf,lInf),Pi/4,'atan2(+Inf,+Inf) = +Pi/4');
  CheckNear(17,ArcTan2(lInf,lNInf),3*Pi/4,'atan2(+Inf,-Inf) = +3Pi/4');
  CheckNear(18,ArcTan2(lNInf,lInf),-Pi/4,'atan2(-Inf,+Inf) = -Pi/4');
  CheckNear(19,ArcTan2(lNInf,lNInf),-3*Pi/4,'atan2(-Inf,-Inf) = -3Pi/4');
  CheckZero(20,ArcTan2(lPZero,lInf),False,'atan2(+0,+Inf) = +0');
  CheckNear(21,ArcTan2(lNZero,lNInf),-Pi,'atan2(-0,-Inf) = -Pi');

  lOldMask:=GetExceptionMask;
  SetExceptionMask(lOldMask-[exInvalidOp]);
  ClearExceptions(False);
  lError:='none';
  try
    Check(30,IsNan(ArcTan2(lQNaN,lOne)),'atan2(qNaN,1) = NaN');
    Check(31,IsNan(ArcTan2(lOne,lQNaN)),'atan2(1,qNaN) = NaN');
    Check(32,IsNan(ArcTan2(lQNaN,lPZero)),'atan2(qNaN,0) = NaN');
  except
    on E: Exception do
      lError:=E.ClassName;
  end;
  Check(33,lError='none','qNaN raises no exception, got '+lError);

  SetExceptionMask(lOldMask+[exInvalidOp]);
  ClearExceptions(False);
  Check(34,IsNan(ArcTan2(lSNaN,lOne)),'masked atan2(sNaN,1) = NaN');

  SetExceptionMask(lOldMask-[exInvalidOp]);
  ClearExceptions(False);
  lError:='none';
  try
    ArcTan2(lSNaN,lOne);
  except
    on E: Exception do
      lError:=E.ClassName;
  end;
  ClearExceptions(False);
  SetExceptionMask(lOldMask);
  Check(35,lError='EInvalidOp','unmasked atan2(sNaN,1) raises EInvalidOp, got '+lError);
  writeln('ok');
end.
