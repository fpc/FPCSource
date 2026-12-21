{ %opt=-O2 }
{ The Interlocked routines on a Cardinal whose highest bit is set, and what
  they return. }
program tinterlockedcard1;

{$mode objfpc}

var
  Errors: LongInt = 0;

procedure Check(aOk: Boolean; const aName: string);
begin
  if not aOk then
  begin
    writeln('wrong: ', aName);
    Inc(Errors);
  end;
end;

procedure WithVariable(aOld: Cardinal); noinline;
var
  t, c: Cardinal;
begin
  t := aOld;
  c := InterlockedCompareExchange(t, 3, aOld);
  Check(t = 3, 'compare exchange stores');
  Check(c = aOld, 'compare exchange returns the old value');
  t := aOld;
  c := InterlockedCompareExchange(t, 3, aOld - 1);
  Check(t = aOld, 'compare exchange with another value does not store');
  Check(c = aOld, 'compare exchange with another value returns the old value');
  t := aOld;
  c := InterlockedExchange(t, 7);
  Check((c = aOld) and (t = 7), 'exchange');
  t := aOld;
  c := InterlockedExchangeAdd(t, 1);
  Check(c = aOld, 'exchange add returns the old value');
  t := aOld - 1;
  c := InterlockedIncrement(t);
  Check((c = aOld) and (t = aOld), 'increment');
  t := aOld;
  c := InterlockedDecrement(t);
  Check((c = aOld - 1) and (t = aOld - 1), 'decrement');
end;

procedure WithConstants;
var
  t, c: Cardinal;
begin
  t := $FFFFFFFF;
  c := InterlockedCompareExchange(t, $80000000, $FFFFFFFF);
  Check((t = $80000000) and (c = $FFFFFFFF), 'compare exchange, constants');
  c := InterlockedExchangeAdd(t, $7FFFFFFF);
  Check((c = $80000000) and (t = $FFFFFFFF), 'exchange add, constants');
  t := 0;
  c := InterlockedDecrement(t);
  Check(c = $FFFFFFFF, 'decrement of 0');
end;

begin
  WithVariable($FFFFFFFF);
  WithVariable($80000001);
  WithVariable($7FFFFFFF);
  WithConstants;
  if Errors <> 0 then
    Halt(1);
  writeln('ok');
end.
