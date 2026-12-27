{ %OPT=-O2 }
{ A Double function assigned the result of an Extended function: with locals
  aligned to 16 bytes the Extended's temp and the Double result take the same
  room, and the result must still get the value converted to a Double, not the
  Extended's bytes }
program tassigntemp1;

{$mode objfpc}
{$CODEALIGN LOCALMIN=16}
{$ifdef cpui386}{$fputype sse2}{$endif}

type
  TRec = record
    A, B, C, D: longint;
  end;
  TPad = record
    pBytes: array[0..33] of byte;
  end;

function Half(a: longint): extended;
begin
  Result := a / 2;
end;

function HalfAsDouble(a: longint): double;
begin
  Result := Half(a);
end;

function Pass(const aPad: TPad; const aValue: extended; aBits, aMin: longint): extended;
begin
  Result := aValue;
  if aBits + aMin = 0 then
    Result := 0;
end;

function PassAsDouble(const aPad: TPad; const aValue: extended): double;
begin
  Result := Pass(aPad, aValue, 53, -1022);
end;

function PassAsSingle(const aPad: TPad; const aValue: extended): single;
begin
  Result := Pass(aPad, aValue, 53, -1022);
end;

function Quarter(a: longint): double;
begin
  Result := a / 4;
end;

function QuarterAsSingle(a: longint): single;
begin
  Result := Quarter(a);
end;

{ The stack can be aligned to less than 16 bytes: then the copy must not need
  more. Every parameter moves the locals of CopyRec }
function MakeRec(a: longint): TRec; noinline;
begin
  Result.A := a;
  Result.B := a + 1;
  Result.C := a + 2;
  Result.D := a + 3;
end;

function SumRec(const r: TRec): longint; noinline;
begin
  Result := r.A + r.B + r.C + r.D;
end;

function CopyRec(a: longint): longint; noinline;
var
  One, Two: TRec;
begin
  One := MakeRec(a);
  Two := One;
  Inc(One.A);
  Result := SumRec(Two) + SumRec(One);
end;

{$push}{$warn 5024 off}
function Copy1(a, b: longint): longint; cdecl; noinline;
begin
  Result := CopyRec(a);
end;

function Copy2(a, b, c: longint): longint; cdecl; noinline;
begin
  Result := CopyRec(a);
end;

function Copy3(a, b, c, d: longint): longint; cdecl; noinline;
begin
  Result := CopyRec(a);
end;
{$pop}

var
  Pad: TPad;
  D: double;
  S: single;
begin
  FillChar(Pad, SizeOf(Pad), 0);
  D := HalfAsDouble(1);
  if D <> 0.5 then
    begin
      writeln('row 1: ', D);
      halt(1);
    end;
  D := PassAsDouble(Pad, 1.25);
  if D <> 1.25 then
    begin
      writeln('row 2: ', D);
      halt(2);
    end;
  S := PassAsSingle(Pad, 0.75);
  if S <> 0.75 then
    begin
      writeln('row 3: ', S);
      halt(3);
    end;
  S := QuarterAsSingle(5);
  if S <> 1.25 then
    begin
      writeln('row 4: ', S);
      halt(4);
    end;
  if (CopyRec(1) <> 21) or (Copy1(1, 0) <> 21) or (Copy2(1, 0, 0) <> 21) or (Copy3(1, 0, 0, 0) <> 21) then
    begin
      writeln('row 5');
      halt(5);
    end;
  writeln('ok');
end.
