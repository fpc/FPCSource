{ %OPT=-O2 }

{ A value is extended and then compared with itself: both operands of the
  comparison are the extended value. }

program tcmpext1;

{$mode objfpc}

var
  Failed: Boolean;

procedure Check(const Name: ShortString; Value: Boolean);
begin
  if not Value then
    begin
      writeln('wrong: ', Name);
      Failed := True;
    end;
end;

function SameWord(X: LongInt): Boolean; noinline;
begin
  Result := Word(X) <= Word(X);
end;

function SameByte(X: LongInt): Boolean; noinline;
begin
  Result := Byte(X) = Byte(X);
end;

function SameShortInt(X: LongInt): Boolean; noinline;
begin
  Result := ShortInt(X) <= ShortInt(X);
end;

function SameLongInt(X: Int64): Boolean; noinline;
var
  Y: Int64;
begin
  Y := LongInt(X);
  Result := Y = Y;
end;

{ two different values, and the sum of a value with itself }
function TwoWords(X, Y: LongInt): Boolean; noinline;
begin
  Result := Word(X) <= Word(Y);
end;

function Twice(X: LongInt): LongInt; noinline;
begin
  Result := Word(X) + Word(X);
end;

begin
  Check('Word', SameWord(-100));
  Check('Byte', SameByte(-100));
  Check('ShortInt', SameShortInt(1000));
  Check('LongInt', SameLongInt($100000005));
  Check('two words', TwoWords(-100, -100) and not TwoWords(6, $10005));
  Check('sum', Twice($10003) = 6);
  if Failed then
    halt(1);
  writeln('ok');
end.
