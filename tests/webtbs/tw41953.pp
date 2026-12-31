{ %OPT=-O2 }

program tw41953;

{ Include and Exclude of a variable element for small sets that do not start
  at 0: internal error 200306031 }

{$mode delphi}

type
  TSet8 = set of 8..15;
  TSet16 = set of 8..23;
  TSet32 = set of 8..39;

procedure Test8;
var
  S: TSet8;
  I: Integer;
begin
  S := [];
  for I := 8 to 15 do
  begin
    Include(S, I);
    if S <> [8..I] then
      Halt(1);
  end;
  for I := 8 to 15 do
  begin
    Exclude(S, I);
    if I in S then
      Halt(2);
  end;
  if S <> [] then
    Halt(3);
end;

procedure Test16;
var
  S: TSet16;
  I: Integer;
begin
  S := [];
  for I := 8 to 23 do
  begin
    Include(S, I);
    if S <> [8..I] then
      Halt(4);
  end;
  for I := 8 to 23 do
  begin
    Exclude(S, I);
    if I in S then
      Halt(5);
  end;
  if S <> [] then
    Halt(6);
end;

procedure Test32;
var
  S: TSet32;
  I: Integer;
begin
  S := [];
  for I := 8 to 39 do
  begin
    Include(S, I);
    if S <> [8..I] then
      Halt(7);
  end;
  for I := 8 to 39 do
  begin
    Exclude(S, I);
    if I in S then
      Halt(8);
  end;
  if S <> [] then
    Halt(9);
end;

begin
  Test8;
  Test16;
  Test32;
end.
