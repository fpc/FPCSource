{ %OPT=-O2 }

{ Two masks without a common bit give zero, in the register of the second one. }

program tandandzero1;

{$mode objfpc}

var
  Failed: Boolean;

procedure Check(const Name: ShortString; Value, Expected: QWord);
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

function Take64(A, B, C, D: QWord): QWord; noinline;
begin
  Result := A * 1000 + B * 100 + C * 10 + D;
end;

function First(A, B, C, D: LongWord): LongWord; noinline;
var
  X: LongWord;
begin
  X := D and $F0;
  Result := Take(X and $0F, 2, 3, 4);
end;

function Third(A, B, C, D: LongWord): LongWord; noinline;
var
  X: LongWord;
begin
  X := A and $F0;
  Result := Take(1, 2, X and $0F, 4);
end;

function Fourth(A, B, C, D: LongWord): LongWord; noinline;
var
  X: LongWord;
begin
  X := A and $F0;
  Result := Take(1, 2, 3, X and $0F);
end;

function Fourth64(A, B, C, D: QWord): QWord; noinline;
var
  X: QWord;
begin
  X := A and $F0;
  Result := Take64(1, 2, 3, X and $0F);
end;

{ masks with a common bit }

function Common(A, B, C, D: LongWord): LongWord; noinline;
var
  X: LongWord;
begin
  X := A and $1E;
  Result := Take(1, 2, 3, X and $0F);
end;

begin
  Check('first', First($FF, $FF, $FF, $FF), 234);
  Check('third', Third($FF, $FF, $FF, $FF), 1204);
  Check('fourth', Fourth($FF, $FF, $FF, $FF), 1230);
  Check('fourth, 64 bits', Fourth64($FF, $FF, $FF, $FF), 1230);
  Check('common bit', Common($FF, $FF, $FF, $FF), 1244);
  if Failed then
    halt(1);
  writeln('ok');
end.
