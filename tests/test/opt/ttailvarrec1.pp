{ %OPT=-Ootailrec }

{ recursive calls that pass an array of const }

program ttailvarrec1;

{$mode objfpc}

var
  Failed: Boolean;

procedure Check(const Name: ShortString; const A: array of const; Expected: LongInt);
begin
  if (Length(A) <> 2) or (A[1].VInteger <> Expected) then
    begin
      writeln('wrong: ', Name);
      Failed := True;
    end;
end;

procedure SameValue(Level: LongInt; A: array of const);
begin
  if Level = 2 then
    Check('by value', A, 7)
  else
    SameValue(Level + 1, A);
end;

procedure NewValue(Level: LongInt; A: array of const);
begin
  if Level = 2 then
    Check('by value, new array', A, 1)
  else
    NewValue(Level + 1, [Level, Level]);
end;

procedure SameConst(Level: LongInt; const A: array of const);
begin
  if Level = 2 then
    Check('const', A, 7)
  else
    SameConst(Level + 1, A);
end;

procedure NewConst(Level: LongInt; const A: array of const);
begin
  if Level = 2 then
    Check('const, new array', A, 1)
  else
    NewConst(Level + 1, [Level, Level]);
end;

begin
  SameValue(0, [6, 7]);
  NewValue(0, [6, 7]);
  SameConst(0, [6, 7]);
  NewConst(0, [6, 7]);
  if Failed then
    halt(1);
  writeln('ok');
end.
