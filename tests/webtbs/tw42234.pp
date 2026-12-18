{ %OPT=-O2 }
program tw42234;

{$mode objfpc}

type
  TL = object
    Count: integer;
    List: array of integer;
    procedure AssignFrom(L: TL);
  end;

  TE = (e0, e1, e2);

  TC = class
    F: array[TE] of TL;
    procedure CopyFrom(S: TC);
  end;

procedure TL.AssignFrom(L: TL);
begin
  Count := L.Count;
  List := L.List;
end;

procedure TC.CopyFrom(S: TC);
var
  i: TE;
begin
  for i in TE do
    F[i].AssignFrom(S.F[i]);
end;

var
  a, b: TC;
  i: TE;
begin
  a := TC.Create;
  b := TC.Create;
  for i in TE do
    begin
      b.F[i].Count := ord(i) + 1;
      SetLength(b.F[i].List, ord(i) + 1);
      b.F[i].List[0] := 10 * (ord(i) + 1);
    end;
  a.CopyFrom(b);
  for i in TE do
    if (a.F[i].Count <> ord(i) + 1) or (a.F[i].List[0] <> 10 * (ord(i) + 1)) then
      halt(1);
  a.Free;
  b.Free;
  writeln('ok');
end.
