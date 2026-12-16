{ %OPT=-O- }
{ the registers of variables/temps used in a loop were not synchronized around
  the loop if register variables were disabled }
{$mode objfpc}

function f(a0,a1,a2: double): double; inline;
  var
    i: longint;
  begin
    result:=a2;
    for i:=1 to 2 do
      a0:=result-a1;
    result:=a1-a0;
  end;


procedure check(d: double);
  begin
    if d<>-3 then
      halt(1);
  end;


begin
  check(f(4,2,7));
  writeln('ok');
end.
