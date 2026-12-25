{ %OPT=-Sew -vw }
{ a write through volatile or unaligned initializes the variable }

function f : longint;
  var
    x : longint;
    r : packed record
      b : byte;
      y : longint;
    end;
  begin
    volatile(x):=1;
    unaligned(r.y):=2;
    f:=x+r.y;
  end;

var
  l: longint;
begin
  volatile(l) := 1;
  if f<>3 then
    halt(1);
end.
