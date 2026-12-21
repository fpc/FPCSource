{ %opt=-OoNOFASTMATH }
{ An exception a floating point operation raised is raised once: where the CPU
  only records exceptions, the handler does not bring the record back. }
program tfpuflags1;

{$mode objfpc}

uses
  SysUtils, Math;

var
  Big: Double = 1e300;
  Zero: Double = 0;
  Errors: LongInt = 0;

{ how often one of three correct calls raises }
function Raised: LongInt;
var
  i: LongInt;
  d: Double;
begin
  Result := 0;
  for i := 1 to 3 do
    try
      d := Power(2, 0.5);
      if Abs(d - 1.4142135) > 1e-6 then
        Inc(Errors);
    except
      on EMathError do
        Inc(Result);
    end;
end;

procedure Check(const aName: string);
var
  n: LongInt;
begin
  { a CPU without exceptions of its own reports a recorded one at the next
    check, so the first call may raise it }
  n := Raised;
  if n > 1 then
  begin
    writeln(aName, ': ', n, ' of 3 calls raised');
    Inc(Errors);
  end;
  n := Raised;
  if n > 0 then
  begin
    writeln(aName, ', later: ', n, ' of 3 calls raised');
    Inc(Errors);
  end;
end;

procedure Overflow;
var
  s: Single;
begin
  try
    s := Big;
    if s = 0 then
      Inc(Errors);
  except
    on EMathError do
      ;
  end;
end;

procedure Invalid;
var
  d: Double;
begin
  try
    d := Zero / Zero;
    if d = 1 then
      Inc(Errors);
  except
    on EMathError do
      ;
  end;
end;

begin
  SetExceptionMask([exDenormalized, exUnderflow, exPrecision]);
  Overflow;
  Check('overflow');
  Invalid;
  Check('invalid operation');
  if Errors <> 0 then
    Halt(1);
  writeln('ok');
end.
