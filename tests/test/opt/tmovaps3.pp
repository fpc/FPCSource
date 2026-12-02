{ %OPT=-O3 }
{ movapX reg,reg2; opsX reg3,reg2; movapX reg2,reg was simplified though reg
  was still used in between }
{$mode objfpc}

function test1(a0,a1: single): single; noinline;
  var
    x0,x1,x2: single;
  begin
    x0:=a1;
    x1:=a1;
    a0:=x1-x0;
    result:=x1;
    x2:=x1;
    x0:=a0;
  end;


function test2(a0,a1: single): single; noinline;
  var
    x0,x1,x2: single;
  begin
    x1:=a1;
    x2:=a0;
    x2:=a1+x2;
    result:=x1-a1;
    x0:=x2;
  end;


begin
  if test1(8,1)<>1 then
    halt(1);
  if test2(6,2)<>0 then
    halt(2);
  writeln('ok');
end.
