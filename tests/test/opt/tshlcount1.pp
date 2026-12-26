{ %OPT=-O3 }

{ A shift by a variable, where the registers run out: neither the value nor its
  address may be loaded into the register of the count. }

program tshlcount1;

{$mode objfpc}{$Q-}{$R-}

type
  TValues = array[0..15] of LongWord;
  PValues = ^TValues;

function ShiftInLoop(X, N: LongInt; P, W: PValues): LongInt;
var
  I, A, B, C, D: LongInt;
begin
  A := X;
  B := N;
  C := X xor N;
  D := 1;
  for I := 0 to 7 do
    begin
      P^[I] := P^[I] shl ((N + I) and 31);
      W^[I] := W^[I] shr ((X + A) and 31);
      W^[I + 8] := W^[I + 8] shl ((C + D) and 31);
      Inc(A, B);
      B := B xor C;
      Inc(C, D);
      D := D + A;
    end;
  Result := A + B + C + D;
end;

function ShiftMoved(X, N: LongInt; P, W: PValues): LongInt;
var
  I, A, B, C: LongInt;
begin
  A := X;
  B := N;
  C := 7;
  for I := 0 to 15 do
    begin
      A := A + B;
      B := B xor C;
      C := C + I;
      W^[(A + I) and 15] := W^[(A + I) and 15] shl (B and 31);
      P^[(B + I) and 15] := P^[(B + I) and 15] + LongWord(A);
    end;
  Result := A + B + C;
end;

function ShiftWide(X, N: LongInt; P, W: PValues): LongInt;
var
  I, K: LongInt;
  A0, A1, A2, A3, A4, A5: Int64;
begin
  A0 := P^[0];
  A1 := P^[1];
  A2 := P^[2];
  A3 := P^[3];
  A4 := P^[4];
  A5 := P^[5];
  for I := 0 to 7 do
    begin
      W^[I] := W^[I] shl ((N + I) and 31);
      W^[I + 8] := W^[I + 8] shr ((X + I) and 31);
      A5 := A5 + W^[I + 8];
      A0 := A0 + A5;
      A1 := A1 xor A4;
      A2 := A2 + A3;
    end;
  for K := 1 to 3 do
    begin
      A0 := A0 + A5;
      A1 := A1 xor A4;
      A2 := A2 + A3;
      A3 := A3 xor A0;
      A4 := A4 + A1;
      A5 := A5 xor A2;
    end;
  Result := LongInt(A0 + A1 * 3 + A2 * 5 + A3 * 7 + A4 * 9 + A5 * 11) + X + N;
end;

{ the same without the optimizer }
{$push}{$optimization off}
function ShiftInLoop0(X, N: LongInt; P, W: PValues): LongInt;
var
  I, A, B, C, D: LongInt;
begin
  A := X;
  B := N;
  C := X xor N;
  D := 1;
  for I := 0 to 7 do
    begin
      P^[I] := P^[I] shl ((N + I) and 31);
      W^[I] := W^[I] shr ((X + A) and 31);
      W^[I + 8] := W^[I + 8] shl ((C + D) and 31);
      Inc(A, B);
      B := B xor C;
      Inc(C, D);
      D := D + A;
    end;
  Result := A + B + C + D;
end;

function ShiftMoved0(X, N: LongInt; P, W: PValues): LongInt;
var
  I, A, B, C: LongInt;
begin
  A := X;
  B := N;
  C := 7;
  for I := 0 to 15 do
    begin
      A := A + B;
      B := B xor C;
      C := C + I;
      W^[(A + I) and 15] := W^[(A + I) and 15] shl (B and 31);
      P^[(B + I) and 15] := P^[(B + I) and 15] + LongWord(A);
    end;
  Result := A + B + C;
end;

function ShiftWide0(X, N: LongInt; P, W: PValues): LongInt;
var
  I, K: LongInt;
  A0, A1, A2, A3, A4, A5: Int64;
begin
  A0 := P^[0];
  A1 := P^[1];
  A2 := P^[2];
  A3 := P^[3];
  A4 := P^[4];
  A5 := P^[5];
  for I := 0 to 7 do
    begin
      W^[I] := W^[I] shl ((N + I) and 31);
      W^[I + 8] := W^[I + 8] shr ((X + I) and 31);
      A5 := A5 + W^[I + 8];
      A0 := A0 + A5;
      A1 := A1 xor A4;
      A2 := A2 + A3;
    end;
  for K := 1 to 3 do
    begin
      A0 := A0 + A5;
      A1 := A1 xor A4;
      A2 := A2 + A3;
      A3 := A3 xor A0;
      A4 := A4 + A1;
      A5 := A5 xor A2;
    end;
  Result := LongInt(A0 + A1 * 3 + A2 * 5 + A3 * 7 + A4 * 9 + A5 * 11) + X + N;
end;
{$pop}

type
  TShift = function(X, N: LongInt; P, W: PValues): LongInt;

procedure Compare(const Name: ShortString; F, F0: TShift; N: LongInt);
var
  Got, Expected: array[0..1] of TValues;
  I: LongInt;
begin
  for I := 0 to 15 do
    begin
      Got[0][I] := LongWord(QWord(I + 1) * 2654435761);
      Got[1][I] := Got[0][I] xor $5A5A5A5A;
    end;
  Expected := Got;
  if (F(N * 3, N, @Got[0], @Got[1]) <> F0(N * 3, N, @Expected[0], @Expected[1])) or
    (CompareByte(Got, Expected, SizeOf(Got)) <> 0) then
    begin
      writeln(Name, ', ', N);
      halt(1);
    end;
end;

var
  N: LongInt;
begin
  for N := 0 to 40 do
    begin
      Compare('loop', @ShiftInLoop, @ShiftInLoop0, N);
      Compare('moved', @ShiftMoved, @ShiftMoved0, N);
      Compare('wide', @ShiftWide, @ShiftWide0, N);
    end;
  writeln('ok');
end.
