{ %OPT=-O1 }

{ X mod C = 0 for an X that is converted to a smaller or to a larger type }

{$mode objfpc}{$Q-}{$R-}

function Low32(X: Int64): Boolean;
begin
  Result := LongInt(X) mod 10000 = 0;
end;

function Low32Not(X: Int64): Boolean;
begin
  Result := LongInt(X) mod 7 <> 0;
end;

function Low32Unsigned(X: QWord): Boolean;
begin
  Result := LongWord(X) mod 10 = 0;
end;

function Low16(X: LongInt): Boolean;
begin
  Result := SmallInt(X) mod 100 = 0;
end;

function Low16Unsigned(X: LongWord): Boolean;
begin
  Result := Word(X) mod 10 = 0;
end;

function Wider(X: SmallInt): Boolean;
begin
  Result := Int64(X) mod 100 = 0;
end;

function WiderUnsigned(X: Word): Boolean;
begin
  Result := QWord(X) mod 10 = 0;
end;

procedure Check(Nr: LongInt; Got, Want: Boolean);
begin
  if Got <> Want then
    begin
      writeln('row ', Nr, ': ', Got);
      halt(Nr);
    end;
end;

const
  Values: array[0..13] of Int64 = (0, 1, 70, 100, 10000, -10000, 123456789, $100000000,
    $100002710, $7FFFFFFF00000000, -$FFFFD8F0, $1000A, $10000, $1FFFF);
var
  I: LongInt;
  X: Int64;
  L, R: LongInt;
  C: LongWord;
  S: SmallInt;
  W: Word;
begin
  for I := 0 to High(Values) do
    begin
      X := Values[I];
      L := LongInt(X);
      R := L - (L div 10000) * 10000;
      Check(1, Low32(X), R = 0);
      R := L - (L div 7) * 7;
      Check(2, Low32Not(X), R <> 0);
      C := LongWord(X);
      C := C - (C div 10) * 10;
      Check(3, Low32Unsigned(QWord(X)), C = 0);
      S := SmallInt(L);
      R := S - (S div 100) * 100;
      Check(4, Low16(L), R = 0);
      Check(6, Wider(S), R = 0);
      W := Word(L);
      R := W - (W div 10) * 10;
      Check(5, Low16Unsigned(LongWord(L)), R = 0);
      Check(7, WiderUnsigned(W), R = 0);
    end;
  writeln('ok');
end.
