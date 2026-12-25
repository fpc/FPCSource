{ %OPT=-O3 }

{ An extension of an extended value, with other code between the two that uses
  the register of the second one. }

program textext1;

{$mode objfpc}
{$R-}

type
  TArr = array[0..7] of LongInt;

var
  A: TArr;
  Q: Int64;
  Failed: Boolean;

procedure Check(const Name: ShortString; Value, Expected: LongInt);
begin
  if Value <> Expected then
    begin
      writeln('wrong: ', Name, ' ', Value, ', expected ', Expected);
      Failed := True;
    end;
end;

function Signed(X0: SmallInt; X1: Word; X2: LongInt; X3: ShortInt; X4: LongWord; P: PInt64; var A: TArr): LongWord; noinline;
var
  V: SmallInt;
begin
  V := 1;
  Result := X1;
  A[V and 7] := 1;
  Result := X3;
end;

function Unsigned(X0: SmallInt; X1: Word; X2: LongInt; X3: Byte; X4: LongWord; P: PInt64; var A: TArr): LongWord; noinline;
var
  V: SmallInt;
begin
  V := 1;
  Result := X1;
  A[V and 7] := 1;
  Result := X3;
end;

procedure Three(X0, X1: Int64; P: PInt64; var A: TArr); noinline;
var
  V1, V4, V6: ShortInt;
  V3: Int64;
  V5: LongWord;
begin
  V1 := X1;
  V3 := 1;
  V4 := Int64(A[V3 and 7]) div 1;
  V5 := P^;
  V6 := V5;
  A[X1 and 7] := V6 xor (V1 - V4);
end;

begin
  Check('signed', Signed(-100, 3, 3, 5, 5, @Q, A), 5);
  Check('signed, negative', LongInt(Signed(-100, 3, 3, -5, 5, @Q, A)), -5);
  Check('unsigned', Unsigned(-100, 3, 3, 200, 5, @Q, A), 200);
  Q := 12345;
  A[1] := 1077;
  Three(3, 3, @Q, A);
  Check('three values', A[3], 57 xor (3 - 53));
  if Failed then
    halt(1);
  writeln('ok');
end.
