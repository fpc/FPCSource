{ %norun }
{ %opt=-Sewn -vwn }

{$mode objfpc}

type
  TItem = record
    A: LongInt;
  end;
  TItemArray = array of TItem;

procedure Eat(const buf);
begin
end;

procedure Fly;
var
  c: Char;
  r: TItem;
  a: TItemArray;
begin
  c := #0;
  Eat(c);

  r.A := 1;
  Eat(r);

  a := nil;
  Eat(a);
end;

begin
  Fly;
end.
