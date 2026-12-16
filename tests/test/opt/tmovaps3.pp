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


{ the register allocation information was wrong after merging two movaps/movapd
  instructions ((V)MOVA*(V)MOVA*2(V)MOVA* 1), so a register being still in use
  was overwritten }
function second(a,b: double): double; inline;
  begin
    result:=b;
  end;


function test3(a,b: double): double; noinline;
  var
    x,y,z: double;
  begin
    x:=b;
    result:=a;
    y:=x;
    { needed to trigger the problem }
    x:=x;
    x:=y+y;
    z:=result+x;
    result:=z;
    if z>y then
      b:=second(x,a);
  end;


begin
  if test1(8,1)<>1 then
    halt(1);
  if test2(6,2)<>0 then
    halt(2);
  if test3(5,6)<>17 then
    halt(3);
  writeln('ok');
end.
