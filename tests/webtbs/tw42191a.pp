{ unary minus and abs change the sign bit of Single and Double, also with emulated floating point, issue #42191 }
program tw42191a;

{$mode objfpc}{$h+}

const
  DoublePlus = QWord($4004000000000000);
  DoubleMinus = QWord($C004000000000000);
  SinglePlus = DWord($40200000);

var
  gDouble: Double = -2.5;
  gSingle: Single = -2.5;


// Halts with aCode when aCondition does not hold
procedure Check(aCode: Integer; aCondition: Boolean; const aMsg: string);

begin
  if not aCondition then
    begin
    writeln('Failed: ',aMsg);
    halt(aCode);
    end;
end;


// Returns -aValue
function NegDouble(aValue: Double): Double; noinline;

begin
  Result:=-aValue;
end;


// Returns -aValue
function NegSingle(aValue: Single): Single; noinline;

begin
  Result:=-aValue;
end;


var
  lDouble: Double;
  lSingle: Single;

begin
  lDouble:=NegDouble(gDouble);
  Check(1,PQWord(@lDouble)^=DoublePlus,'-(-2.5) as Double');
  lDouble:=NegDouble(lDouble);
  Check(2,PQWord(@lDouble)^=DoubleMinus,'-(2.5) as Double');
  lDouble:=abs(gDouble);
  Check(3,PQWord(@lDouble)^=DoublePlus,'abs(-2.5) as Double');
  lSingle:=NegSingle(gSingle);
  Check(4,PDWord(@lSingle)^=SinglePlus,'-(-2.5) as Single');
  lSingle:=abs(gSingle);
  Check(5,PDWord(@lSingle)^=SinglePlus,'abs(-2.5) as Single');
  writeln('ok');
end.
