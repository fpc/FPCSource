{ %OPT=-O2 }
{ wrong code generated when inlining }
{$mode objfpc}
{$goto on}

var
  res: longint;
  g,h: double;
  gi,hi: longint;

type
  trec = record
    a,b: longint;
  end;

  tbigrec = record
    a: array[0..31] of longint;
  end;

  tcl = class
    f: longint;
    function get: longint; inline;
    function changeandget(v: longint): longint; inline;
    procedure test;
  end;

var
  gr: trec;
  gb: tbigrec;
  gc,gc2: tcl;
  { the address of this variable must not be taken }
  gs: longint;

procedure check(b: boolean; n: longint);
  begin
    if not b then
      begin
        writeln('error ',n);
        res:=1;
      end;
  end;


{ the registers of variables/temps used in a loop were not synchronized around
  the loop if the procedure contains labels }
function f(a0,a1,a2: double): double; inline;
  var
    i: longint;
  begin
    result:=a2;
    for i:=1 to 2 do
      a0:=result-a1;
    result:=a1-a0;
  end;


procedure checkresult(d: double);
  begin
    check(d=-3,1);
  end;


function testlabel(a0: double): double;
  label
    l1;
  begin
    result:=0;
    checkresult(f(4,2,7));
    if a0=1 then
      goto l1;
    result:=result+1;
   l1:
  end;


{ if a local variable or parameter of an inlined routine is passed as value
  parameter to another inlined routine, changing this parameter must not
  change the original variable }
function m2(a1,a2: double): double; inline;
  begin
    a1:=1;
    g:=a2;
    result:=a1;
  end;


function m1(a1: double): double; inline;
  begin
    a1:=a1+1;
    result:=a1;
  end;


function mv(var a1: double; a2: double): double; inline;
  begin
    a1:=1;
    g:=a2;
    result:=a1;
  end;


function t1(a: double): double; inline;
  var
    x: double;
  begin
    x:=a;
    result:=m2(x,x);
  end;


function t2(a: double): double; inline;
  var
    x: double;
  begin
    x:=a;
    result:=m1(x);
    h:=x;
  end;


function t3(a: double): double; inline;
  var
    x: double;
  begin
    x:=a;
    result:=mv(x,x);
  end;


function t4(a: double): double; inline;
  begin
    a:=a+1;
    result:=m1(a);
    h:=a;
  end;


function i2(a1,a2: longint): longint; inline;
  begin
    a1:=1;
    gi:=a2;
    result:=a1;
  end;


function i1(a: longint): longint; inline;
  var
    x: longint;
  begin
    x:=a;
    result:=i2(x,x);
    hi:=x;
  end;


procedure testvalue;
  var
    v: double;
    i: longint;
  begin
    v:=5;
    i:=5;
    check(t1(v)=1,4);
    check(g=5,5);
    check(t2(v)=6,6);
    check(h=5,7);
    check(t3(v)=1,8);
    check(g=5,9);
    check(t4(v)=7,10);
    check(h=6,11);
    check(v=5,12);
    check(i1(i)=1,13);
    check(gi=5,14);
    check(hi=5,15);
    check(i=5,16);
  end;


{ value parameters of inlined routines must be copied if the passed variable
  might be changed inside the inlined routine: the variable is a parameter
  passed by reference or it is accessed by a nested function }
function fv(v: longint): longint; inline;
  begin
    gi:=1;
    result:=v;
  end;


function fr(v: trec): longint; inline;
  begin
    gr.a:=1;
    result:=v.a;
  end;


procedure test1(var x: longint);
  begin
    check(fv(x)=5,17);
  end;


procedure test2(constref x: longint);
  begin
    check(fv(x)=5,18);
  end;


procedure test3;
  var
    x: longint;

  function nested(v: longint): longint; inline;
    begin
      x:=1;
      result:=v;
    end;

  begin
    x:=5;
    check(nested(x)=5,19);
    check(x=1,20);
  end;


procedure test4(var x: trec);
  begin
    check(fr(x)=5,21);
  end;


procedure test5;
  var
    x: trec;

  function nested(v: trec): longint; inline;
    begin
      x.a:=1;
      result:=v.a;
    end;

  begin
    x.a:=5;
    check(nested(x)=5,22);
    check(x.a=1,23);
  end;


{ the passed variable is changed in different ways before the last use of the parameter }
procedure changegi; noinline;
  begin
    gi:=1;
  end;


procedure changeviavar(var x: longint); inline;
  begin
    x:=1;
  end;


procedure changenested; inline;
  begin
    changegi;
  end;


function u1(v: longint): longint; inline;
  begin
    changegi;
    result:=v;
  end;


function u2(v: longint): longint; inline;
  begin
    changeviavar(gi);
    result:=v;
  end;


function u3(v: longint): longint; inline;
  begin
    changenested;
    result:=v;
  end;


function u4(v: longint): longint; inline;
  begin
    dec(gi,4);
    result:=v;
  end;


function u5(v: longint; p: plongint): longint; inline;
  begin
    p^:=1;
    result:=v;
  end;


function u6(v: longint): longint; inline;
  var
    i: longint;
  begin
    result:=0;
    for i:=1 to 2 do
      begin
        inc(result,v);
        changegi;
      end;
  end;


{ the parameter is only passed to a call }
function changeandget(v: longint): longint; noinline;
  begin
    gi:=1;
    result:=v;
  end;


function changeandgetr(const r: tbigrec): longint; noinline;
  begin
    gb.a[3]:=1;
    result:=r.a[3];
  end;


function u7(v: longint): longint; inline;
  begin
    result:=changeandget(v);
  end;


function u8(v: longint): longint; inline;
  begin
    result:=changeandget(v)+v;
  end;


function u9(v: tbigrec): longint; inline;
  begin
    result:=changeandgetr(v);
  end;


procedure test6(var x: longint);
  begin
    x:=5;
    check(u1(x)=5,24);
    x:=5;
    check(u2(x)=5,25);
    x:=5;
    check(u3(x)=5,26);
    x:=5;
    check(u4(x)=5,27);
    x:=5;
    check(u5(x,@gi)=5,28);
    x:=5;
    check(u6(x)=10,29);
    x:=5;
    check(u7(x)=5,30);
    x:=5;
    check(u8(x)=10,31);
  end;


procedure test7(var x: tbigrec);
  begin
    x.a[3]:=5;
    check(u9(x)=5,32);
  end;


{ the function result is stored in a variable which is passed as parameter as well }
function swapped(v: trec): trec; inline;
  begin
    result.a:=v.b;
    result.b:=v.a;
  end;


procedure test8;
  var
    x: trec;

  procedure nested(var y: trec);
    begin
      x:=swapped(y);
    end;

  begin
    x.a:=1;
    x.b:=2;
    nested(x);
    check((x.a=2) and (x.b=1),33);
  end;


{ self is a value parameter as well }
function tcl.get: longint;
  begin
    gc:=gc2;
    result:=f;
  end;


procedure test9(var c: tcl);
  begin
    check(c.get=5,34);
  end;


{ the address of a variable of an inlined routine is taken }
function u10(v: longint; p: plongint): longint; inline;
  begin
    p^:=1;
    result:=v;
  end;


function test10(a: longint): longint; inline;
  var
    x: longint;
  begin
    x:=a;
    result:=u10(x,@x);
  end;


{ a static variable is changed by an inlined method or nested function }
function tcl.changeandget(v: longint): longint;
  begin
    gs:=1;
    result:=v;
  end;


procedure test11;

  function nested(v: longint): longint; inline;
    begin
      gs:=1;
      result:=v;
    end;

  begin
    gs:=5;
    check(gc.changeandget(gs)=5,36);
    gs:=5;
    check(nested(gs)=5,37);
  end;


{ parameters are changed by a nested function which is not inlined }
procedure test12(x: longint; s: ansistring);

  procedure change; noinline;
    begin
      x:=1;
      s[1]:='1';
    end;

  function nested(v: longint; vs: ansistring): longint; inline;
    begin
      change;
      result:=v+ord(vs[1]);
    end;

  begin
    check(nested(x,s)=5+ord('5'),38);
    check((x=1) and (s[1]='1'),39);
  end;


procedure tcl.test;

  procedure change; noinline;
    begin
      self:=gc2;
    end;

  function nested(c: tcl): longint; inline;
    begin
      change;
      result:=c.f;
    end;

  begin
    check(nested(self)=5,40);
    check(self=gc2,41);
  end;


{ the range of an argument is not the one of the parameter it is converted to }
function above(v: cardinal): boolean; inline;
  begin
    result:=v>cardinal($fffffff9);
  end;


function abovewide(v: cardinal): boolean; inline;
  begin
    result:=v>int64($fffffff9);
  end;


function negative(v: longint): boolean; inline;
  begin
    result:=v<0;
  end;


procedure test13(c0,c: cardinal; l: longint; q: qword);
  begin
    check(above(c0-5),42);
    check(abovewide(c0-5),43);
    check(above(l),44);
    check(negative(c),45);
    check(negative(q),46);
  end;


{ a parameter by value is changed through a pointer }
type
  tchars = array[0..2] of ansichar;

procedure u14(v: tchars); inline;
  var
    p: pansichar;
  begin
    p:=v;
    p[0]:='x';
  end;


procedure test14;
  var
    t: tchars;
  begin
    t:='abc';
    u14(t);
    check(t[0]='a',47);
  end;


begin
  check(testlabel(4)=1,2);
  check(testlabel(1)=0,3);
  testvalue;
  gi:=5;
  test1(gi);
  gi:=5;
  test2(gi);
  test3;
  gr.a:=5;
  test4(gr);
  test5;
  test6(gi);
  test7(gb);
  test8;
  gc:=tcl.create;
  gc.f:=5;
  gc2:=tcl.create;
  gc2.f:=1;
  test9(gc);
  check(test10(5)=5,35);
  gc:=tcl.create;
  gc.f:=5;
  test11;
  test12(5,'5');
  gc.test;
  test13(0,$ffffffff,-1,high(qword));
  test14;
  if res=0 then
    writeln('ok');
  halt(res);
end.
