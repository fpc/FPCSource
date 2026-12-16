{ %OPT=-O2 }
{ A Double function assigned the result of an Extended function: with locals
  aligned to 16 bytes the Extended's temp and the Double result take the same
  room, and the result must still get the value converted to a Double, not the
  Extended's bytes }
program tassigntemp1;

{$mode objfpc}
{$CODEALIGN LOCALMIN=16}

type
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
  writeln('ok');
end.
