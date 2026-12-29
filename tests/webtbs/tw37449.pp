{ %OPT=-O- }
var x,calls:integer;

{ it is still called if the result is known }
function next:integer;
begin
    inc(calls);
    next:=7;
end;

begin
    x := 1;
    x := x mod -1; { buggy }
    if (next mod 1<>0) or (next mod -1<>0) or (calls<>2) then
      halt(1);
end.
