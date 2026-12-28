{ An array that becomes a pointer has its address taken, as with @: a function
  that reads it through this pointer must not write its result directly to it. }

program tarrayptr1;

{$mode objfpc}

type
  TText = array[0..39] of AnsiChar;
  TNumbers = array[0..15] of LongInt;
  PNumbers = ^LongInt;
  TPair = array[0..1] of LongInt;
  TSingles = array[0..1] of Single;
  TOdd = array[0..2] of AnsiChar;
  TRec = record
    First: LongInt;
    Text: TText;
  end;

var
  Failed: Boolean;

procedure Check(const Name, Value, Expected: ShortString);
begin
  if Value <> Expected then
    begin
      writeln('wrong: ', Name, ' "', Value, '", expected "', Expected, '"');
      Failed := True;
    end;
end;

function Reversed(P: PAnsiChar): TText; noinline;
var
  I: LongInt;
begin
  for I := Low(Result) to High(Result) do
    Result[I] := #0;
  for I := 0 to 2 do
    Result[I] := P[2 - I];
end;

function Sums(P: PNumbers): TNumbers; noinline;
var
  I: LongInt;
begin
  for I := Low(Result) to High(Result) do
    Result[I] := 0;
  for I := 0 to 1 do
    Result[I] := P[0] + P[1];
end;

function RecReversed(P: PAnsiChar): TRec; noinline;
begin
  Result.First := 0;
  Result.Text := Reversed(P);
  Result.First := Ord(P[0]);
end;

procedure WithAt;
var
  A: TText;
  P: PAnsiChar;
begin
  A := 'abc';
  P := @A;
  A := Reversed(P);
  Check('@', A, 'cba');
end;

procedure Assigned1;
var
  A: TText;
  P: PAnsiChar;
begin
  A := 'abc';
  P := A;
  A := Reversed(P);
  Check('assignment', A, 'cba');
end;

procedure ExplicitCast;
var
  A: TText;
  P: Pointer;
begin
  A := 'abc';
  P := PAnsiChar(A);
  A := Reversed(P);
  Check('cast', A, 'cba');
end;

{ the pointer is made after the call, but it is used in the next turn }
procedure InLoop;
var
  A: TText;
  P: PAnsiChar;
  I: LongInt;
begin
  P := 'xyz';
  for I := 0 to 1 do
    begin
      A := Reversed(P);
      P := A;
    end;
  Check('loop', A, 'xyz');
end;

procedure Numbers;
var
  A: TNumbers;
  P: PNumbers;
begin
  A[0] := 1;
  A[1] := 2;
  P := A;
  A := Sums(P);
  if (A[0] <> 3) or (A[1] <> 3) then
    begin
      writeln('wrong: numbers ', A[0], ' ', A[1]);
      Failed := True;
    end;
end;

procedure Field;
var
  R: TRec;
  P: PAnsiChar;
begin
  R.Text := 'abc';
  P := R.Text;
  R := RecReversed(P);
  Check('field', R.Text, 'cba');
  if R.First <> Ord('a') then
    begin
      writeln('wrong: field, first ', R.First);
      Failed := True;
    end;
end;

{ a small array that a function returns can be in a register }
function Pair(A, B: LongInt): TPair;
begin
  Result[0] := A;
  Result[1] := B;
end;

function Singles(A, B: Single): TSingles;
begin
  Result[0] := A;
  Result[1] := B;
end;

function Odd3(A, B, C: AnsiChar): TOdd;
begin
  Result[0] := A;
  Result[1] := B;
  Result[2] := C;
end;

function FourOf(P, Q: PNumbers): LongInt;
begin
  Result := P[0] * 1000 + P[1] * 100 + Q[0] * 10 + Q[1];
end;

function TwoSingles(P: PSingle): LongInt;
begin
  Result := Trunc(P[0]) * 10 + Trunc(P[1]);
end;

procedure FunctionResult;
var
  S: ShortString;
begin
  Str(FourOf(Pair(1, 2), Pair(3, 4)), S);
  Check('two function results', S, '1234');
  Str(TwoSingles(Singles(5, 6)), S);
  Check('singles', S, '56');
  Check('three characters', Copy(ShortString(Reversed(Odd3('a', 'b', 'c'))), 1, 3), 'cba');
end;

procedure Parameter(A: TText);
var
  P: PAnsiChar;
begin
  P := A;
  A := Reversed(P);
  Check('parameter', A, 'cba');
end;

var
  T: TText;
begin
  WithAt;
  Assigned1;
  ExplicitCast;
  InLoop;
  Numbers;
  Field;
  FunctionResult;
  T := 'abc';
  Parameter(T);
  if Failed then
    halt(1);
  writeln('ok');
end.
