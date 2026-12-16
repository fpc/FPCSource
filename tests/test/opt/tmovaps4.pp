{ %CPU=i386,x86_64 }
{ %OPT=-O3 -CfAVX }
{ peephole optimizations of vmovapX/vmovsX and vcomisX generated wrong code }
{$mode objfpc}

uses
  cpu;

function id(a0,a1: single): single; noinline;
  begin
    result:=a0;
  end;


function third(a0,a1,a2,a3,a4: double): double; noinline;
  begin
    result:=a2;
  end;


function fourth(a0,a1,a2,a3,a4: double): double; noinline;
  begin
    result:=a3;
  end;


function first(a0,a1,a2,a3: double): double; noinline;
  begin
    result:=a0;
  end;


{ vmovapX+vcomisX }
function test1(a0,a1,a2: double): double; noinline;
  var
    x0,x1: double;
  begin
    x0:=a2;
    result:=a1;
    x1:=a1;
    if a0>x1 then
      result:=x0;
  end;


function test2(a0,a1,a2,a3,a4: single): single; noinline;
  var
    x1,x2: single;
  begin
    x2:=a2;
    result:=x2;
    x2:=a2-x2;
    if a0>a1 then
      result:=x2;
    x1:=id(a4,a2);
  end;


{ vmovapX+vmovsX }
function test3(a0,a1: double): double; noinline;
  var
    x0,x1,x2: double;
  begin
    x0:=a0;
    x2:=a1;
    result:=a1;
    a1:=x2;
    x1:=fourth(a1,x2,a1,a1,x2);
    a0:=a0;
    result:=x0;
    result:=x1;
  end;


function test4(a0,a1,a2,a3: double): double; noinline;
  var
    x0,x1,x2: double;
  begin
    x0:=a2;
    x1:=a1;
    x2:=a3;
    result:=a0;
    a0:=a0;
    a0:=x1;
    x1:=third(result,a3,result,result,a3);
    a3:=x2;
    x2:=first(a3,a2,x2,a2);
  end;


{ vmovsX loading a value from memory }
function test5(a0,a1: single): single; noinline;
  var
    x0,x1,x2: single;
  begin
    x1:=a0;
    x2:=a1;
    a1:=id(x2,x1);
    x0:=a1;
    if x0>a1 then
      begin
        a1:=x1+a0;
        x0:=x2+x2;
      end;
    result:=a1;
  end;


begin
  if not(AVXSupport) then
    begin
      writeln('AVX not supported, skipping');
      halt(0);
    end;
  if test1(8,5,6)<>6 then
    halt(1);
  if test2(9,4,9,1,4)<>0 then
    halt(2);
  if test3(7,5)<>5 then
    halt(3);
  if test4(6,8,5,7)<>6 then
    halt(4);
  if test5(7,1)<>1 then
    halt(5);
  writeln('ok');
end.
