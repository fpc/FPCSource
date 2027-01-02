{ %OPT=-O3 }

{ A constant is added to the lower half of a sum with 64 bits: the higher half
  still needs the carry of the first addition. }

program tcarryadd1;

{$mode objfpc}{$Q-}{$R-}

var
  Failed: Boolean;
  Upper: LongWord;

procedure Check(const Name: ShortString; Lower, ExpectedLower, ExpectedUpper: LongWord);
begin
  if (Lower <> ExpectedLower) or (Upper <> ExpectedUpper) then
    begin
      writeln(Name, ': ', Upper, ' ', Lower, ', expected ', ExpectedUpper, ' ', ExpectedLower);
      Failed := True;
    end;
end;

function AddTo(A, B: LongWord; out Upper: LongWord): LongWord;
var
  V: QWord;
begin
  V := QWord(A) + QWord(B);
  Upper := Hi(V);
  Result := Lo(V);
  Inc(Result, 5);
end;

function SubtractFrom(A, B: QWord; out Upper: LongWord): LongWord;
var
  V: QWord;
begin
  V := A - B;
  Upper := Hi(V);
  Result := Lo(V);
  Dec(Result, 5);
end;

{ two constants, the second sum is a LEA }
function AddConstants(V: QWord; out Upper: LongWord): LongWord;
begin
  V := V + 5;
  Upper := Hi(V);
  Result := Lo(V) + 7;
end;

function SubtractConstant(V: QWord; out Upper: LongWord): LongWord;
begin
  V := V - 4095;
  Upper := Hi(V) + 1;
  Result := Lo(V) + 4096;
end;

function AddTwice(V: QWord; out Upper: LongWord): LongWord;
var
  L: LongWord;
begin
  V := V + 5;
  L := Lo(V);
  Inc(L, 3);
  Upper := Hi(V);
  Result := L;
end;

{ a constant, then a variable }
function AddVariable(V: QWord; X: LongWord; out Upper: LongWord): LongWord;
var
  L: LongWord;
begin
  V := V + 5;
  Upper := Hi(V);
  L := Lo(V);
  L := L + X;
  Result := L;
end;

function SubtractVariable(V: QWord; X: LongWord; out Upper: LongWord): LongWord;
var
  L: LongWord;
begin
  V := V - 5;
  Upper := Hi(V);
  L := Lo(V);
  L := L - X;
  Result := L;
end;

begin
  Check('AddTo', AddTo($FFFFFFFF, 1, Upper), 5, 1);
  Check('SubtractFrom', SubtractFrom($200000000, 1, Upper), $FFFFFFFA, 1);
  Check('AddConstants', AddConstants($1FFFFFFFF, Upper), 11, 2);
  Check('SubtractConstant', SubtractConstant($200000000, Upper), 1, 2);
  Check('AddTwice', AddTwice($1FFFFFFFE, Upper), 6, 2);
  Check('AddVariable', AddVariable($1FFFFFFFF, 10, Upper), 14, 2);
  Check('SubtractVariable', SubtractVariable($200000001, 1, Upper), $FFFFFFFB, 1);
  if Failed then
    halt(1);
  writeln('ok');
end.
