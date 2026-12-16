{ %OPT=-O2 }
{ movapX reg,reg2; opsX reg3,reg2; movapX reg2,reg was simplified though reg
  was still used in between }
{$mode objfpc}

function test(a0,a1,a2: single): single; noinline;
  var
    x0,x1,x2: single;
  begin
    x1:=a1;
    x2:=a0;
    result:=a2;
    if x1>x2 then
      a0:=result+x1;
    a2:=x2;
    result:=x1-x2;
    x0:=a2;
  end;


begin
  if test(1,6,2)<>5 then
    halt(1);
  writeln('ok');
end.
