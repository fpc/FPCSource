{ %fail }
{ %opt=-Sew -vw -O- }

procedure Eat(const buf);
begin
end;

procedure Fly;
var
  c: Char;
begin
  Eat(c);
end;

begin
  Fly;
end.
