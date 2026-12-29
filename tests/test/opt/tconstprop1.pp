{ %opt=-O3 }

const
  l = 1 shl 63;

{ a pointer moves by whole elements }
function nextpointer: pointer;
  var
    p : plongint;
  begin
    p:=nil;
    inc(p,3);
    nextpointer:=p;
  end;

begin
  if ptruint(nextpointer)<>12 then
    halt(2);
  if l<>$8000000000000000 then
    halt(1);
end.

