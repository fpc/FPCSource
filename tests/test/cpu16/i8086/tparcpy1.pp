{ %CPU=i8086 }
{ %OPT=-O2 }

{ A value parameter that is copied into its stack slot by FPC_MOVE (a
  record passed by value to a cdecl routine in a far data model; a Double
  with software floating point) must arrive intact. FPC_MOVE's own
  parameters are pushed before the destination address is taken, so an
  SP-based destination pointed below the slot and the callee received
  garbage. }

program tparcpy1;

{$mode objfpc}

type
  TRec8 = record
    A, B, C, D: Word;
  end;
  TRec20 = record
    W: array[0..9] of Word;
  end;

var
  Failed: Boolean = False;

function ByValue(X: Double): LongInt;
begin
  Result := Trunc(X * 1000);
end;

function ByConst(const X: Double): LongInt;
begin
  Result := Trunc(X * 1000);
end;

function RecByValue(R: TRec8): LongInt;
begin
  Result := LongInt(R.A) + R.B + R.C + R.D;
end;

function RecCdecl(R: TRec8): LongInt; cdecl;
begin
  Result := LongInt(R.A) + R.B + R.C + R.D;
end;

function Rec20Cdecl(R: TRec20): LongInt; cdecl;
var
  I: Integer;
begin
  Result := 0;
  for I := 0 to 9 do
    Result := Result + R.W[I];
end;

function QByValue(Q: QWord): LongInt;
begin
  Result := LongInt(Q - 1000000000000);
end;

procedure Check(const What: ShortString; Got: LongInt);
begin
  if Got <> 2500 then
    begin
      Writeln(What, ': got ', Got, ', expected 2500');
      Failed := True;
    end;
end;

var
  V, Zero: Double;
  R: TRec8;
  R20: TRec20;
  Q: QWord;
  I: Integer;
begin
  V := 2.5;
  Zero := 0.0;
  R.A := 1000; R.B := 1000; R.C := 250; R.D := 250;
  for I := 0 to 9 do
    R20.W[I] := 250;
  Q := 1000000002500;
  Check('Double by value', ByValue(V));
  Check('Double const', ByConst(V));
  Check('Double expression', ByValue(V + Zero));
  Check('record by value', RecByValue(R));
  Check('record by value, cdecl', RecCdecl(R));
  Check('20-byte record by value, cdecl', Rec20Cdecl(R20));
  Check('QWord by value', QByValue(Q));
  if Failed then
    begin
      Writeln('FAIL');
      Halt(1);
    end;
  Writeln('ok');
end.
