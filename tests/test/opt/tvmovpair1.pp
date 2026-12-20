{ %opt=-O3 }

{ A routine keeps a procedural value in a register across two calls through
  it, and passes a Double argument each time.  On 32-bit ARM with the soft-float
  calling convention the Double goes in a pair of core registers, moved there
  from a VFP register by "vmov rX, rY, dZ", which writes BOTH core registers.
  The optimizer must not take either of them for the call target afterwards. }

program tvmovpair1;

{$mode objfpc}

type
  TValueFunc = function(aValue: Double; aCode: LongInt): LongInt;

var
  Calls: LongInt;

function Scaled(aValue: Double; aCode: LongInt): LongInt;
begin
  Inc(Calls);
  if aValue = 36526.5 then
    Result := aCode * 2
  else
    Result := -1;
end;

function CallTwice(aFirst: LongInt; aFunc: TValueFunc; aValue: Double; aCode: LongInt): LongInt; noinline;
begin
  Result := aFunc(aValue, aCode + aFirst);
  if Result >= 0 then
    Result := Result + aFunc(aValue, aCode + 1);
end;

function CallTwiceRev(aFunc: TValueFunc; aFirst: LongInt; aValue: Double; aCode: LongInt): LongInt; noinline;
begin
  Result := aFunc(aValue, aCode + aFirst);
  if Result >= 0 then
    Result := Result + aFunc(aValue, aCode + 1);
end;

var
  r: LongInt;
begin
  Calls := 0;
  r := CallTwice(0, @Scaled, 36526.5, 21);
  if (r <> 86) or (Calls <> 2) then
    begin
      writeln('CallTwice: got ', r, ' after ', Calls, ' calls, expected 86 after 2');
      halt(1);
    end;
  Calls := 0;
  r := CallTwiceRev(@Scaled, 0, 36526.5, 21);
  if (r <> 86) or (Calls <> 2) then
    begin
      writeln('CallTwiceRev: got ', r, ' after ', Calls, ' calls, expected 86 after 2');
      halt(2);
    end;
  writeln('ok');
end.
