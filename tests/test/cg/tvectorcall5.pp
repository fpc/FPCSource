{ %CPU=x86_64 }
{ vectorcall: a const parameter that is a record with one floating point number }

{$mode objfpc}

type
  TOneSingle = record
    S: Single;
  end;
  TOneDouble = record
    D: Double;
  end;
{$ifdef win64}
  { how a caller sees a function that gets the address of such a record }
  TByAddress = function(P: Pointer; N: LongInt): Double; vectorcall;
{$endif win64}

var
  Failed: Boolean;

procedure Check(OK: Boolean; const What: string);
begin
  if not OK then
    begin
      Writeln('wrong: ', What);
      Failed := True;
    end;
end;

function ConstSingle(const R: TOneSingle; N: LongInt): Double; vectorcall; noinline;
begin
  Result := R.S * 10 + N;
end;

function ConstDouble(const R: TOneDouble; N: LongInt): Double; vectorcall; noinline;
begin
  Result := R.D * 10 + N;
end;

{ the numbers around the record keep their registers }
function Between(A: Double; const R: TOneDouble; B: Single; const S: TOneSingle; C: Double): Double; vectorcall; noinline;
begin
  Result := A * 10000 + R.D * 1000 + B * 100 + S.S * 10 + C;
end;

{ by value }
function ByValue(A: Double; R: TOneDouble; S: TOneSingle; B: Single): Double; vectorcall; noinline;
begin
  Result := A * 1000 + R.D * 100 + S.S * 10 + B;
end;

var
  S: TOneSingle;
  D: TOneDouble;
begin
  S.S := 4;
  D.D := 2;
  Check(ConstSingle(S, 5) = 45, 'const record of a single');
  Check(ConstDouble(D, 3) = 23, 'const record of a double');
  Check(Between(1, D, 3, S, 5) = 12345, 'const records between numbers');
  Check(ByValue(1, D, S, 3) = 1243, 'records by value');
{$ifdef win64}
  Check(TByAddress(@ConstSingle)(@S, 6) = 46, 'address of a single');
  Check(TByAddress(@ConstDouble)(@D, 7) = 27, 'address of a double');
{$endif win64}
  if Failed then
    Halt(1);
  Writeln('ok');
end.
