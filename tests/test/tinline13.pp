{ %OPT=-O2 }
{ the registers of variables/temps used in a loop were not synchronized around
  the loop if the procedure contains labels }
{$mode objfpc}
{$goto on}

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


function test(a0: double): double;
  label
    l1;
  begin
    result:=0;
    check(f(4,2,7));
    if a0=1 then
      goto l1;
    result:=result+1;
   l1:
  end;


begin
  if test(4)<>1 then
    halt(2);
  if test(1)<>0 then
    halt(3);
  writeln('ok');
end.
