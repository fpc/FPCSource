{ %OPT=-O3 }

{ A masked value that is shifted up and down again is only masked, but in the
  register of the last shift, which other code can use before it. }

program tandshift1;

{$mode objfpc}

var
  Failed: Boolean;

procedure Check(const Name: ShortString; Value, Expected: LongWord);
begin
  if Value <> Expected then
    begin
      writeln('wrong: ', Name, ' ', Value, ', expected ', Expected);
      Failed := True;
    end;
end;

function Take(A, B, C, D: LongWord): LongWord; noinline;
begin
  Result := A * 1000 + B * 100 + C * 10 + D;
end;

function Third(A: LongWord; P: PLongWord; B: LongWord): LongWord; noinline;
var
  X, Y: LongWord;
begin
  X := A and 7;
  Y := X shl 8;
  P^ := B;
  Result := Take(1, 2, Y shr 8, 3);
end;

function Fourth(A: LongWord; P: PLongWord; B, C: LongWord): LongWord; noinline;
var
  X, Y: LongWord;
begin
  X := A and 7;
  Y := X shl 8;
  P[0] := C;
  P[1] := B;
  Result := Take(1, 2, 3, Y shr 8);
end;

{ a mask that changes nothing after a shift }
function ShiftFirst(A: LongWord; P: PLongWord; B: LongWord): LongWord; noinline;
var
  X: LongWord;
begin
  X := A shr 24;
  P^ := B;
  Result := Take(1, 2, X and 255, 3);
end;

{ the shift to the right leaves no bit of the mask }
function NoBit(A: LongWord): QWord; noinline;
begin
  Result := QWord(A and 65535) shr 17 shl 18;
end;

function NoBit32(A: LongWord): LongWord; noinline;
begin
  Result := (A and 255) shr 9 shl 10;
end;

{ the shifted value is used as well }
function Used(A: LongWord; P: PLongWord; B: LongWord): LongWord; noinline;
var
  X, Y: LongWord;
begin
  X := A and 7;
  Y := X shl 8;
  P[0] := B;
  P[1] := Y;
  Result := Take(1, 2, Y shr 8, 3);
end;

var
  M: array[0..1] of LongWord;
begin
  Check('third', Third(4, @M, 99), 1243);
  Check('third, memory', M[0], 99);
  Check('fourth', Fourth(4, @M, 98, 97), 1234);
  Check('fourth, memory', M[0], 97);
  Check('fourth, memory 2', M[1], 98);
  Check('shift first', ShiftFirst($04000000, @M, 95), 1243);
  Check('shift first, memory', M[0], 95);
  Check('no bit', NoBit($12345678) shr 8, 0);
  Check('no bit, 32 bits', NoBit32($12345678), 0);
  Check('used', Used(4, @M, 96), 1243);
  Check('used, memory', M[0], 96);
  Check('used, memory 2', M[1], 1024);
  if Failed then
    halt(1);
  writeln('ok');
end.
