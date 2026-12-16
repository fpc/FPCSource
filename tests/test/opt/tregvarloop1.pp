{ %OPT=-O3 }
{ tests the omission of register variable syncs around loops (see
  get_used_regvars_loop): register variables which are written in a loop
  must keep their registers during the whole loop if the registers contain
  more than the value tracked by the dfa, this includes absolute variables,
  hidden parameters and procedures containing labels }
program tregvarloop1;

{$mode objfpc}
{$goto on}

type
  tmethobj = class
    procedure m;
  end;

  tproc = procedure of object;

  tpair = record
    lo, hi : word;
  end;

  tbig = record
    a, b, c, d, e, f : longint;
  end;

  tnode = class
    next : tnode;
    value : longint;
    function sum(n : longint) : longint;
    function sumall(n : longint) : longint;
  end;

  tobj = object
    value : longint;
    function sum(n : longint) : longint;
  end;

var
  nodes : array[0..2] of tnode;



procedure tmethobj.m;
  begin
  end;


{ many values being live at the same time, so registers of variables which
  are not kept alive are reused }
function pressure(i : longint) : longint;
  var
    t1, t2, t3, t4, t5, t6, t7, t8, t9, t10, t11, t12, t13, t14 : longint;
  begin
    t1:=i*3;
    t2:=t1 xor i;
    t3:=t2+t1;
    t4:=t3*5;
    t5:=t4 xor t2;
    t6:=t5+t3;
    t7:=t6 xor t1;
    t8:=t7+t4;
    t9:=t8 xor t5;
    t10:=t9+t6;
    t11:=t10 xor t7;
    t12:=t11+t8;
    t13:=t12 xor t9;
    t14:=t13+t10;
    result:=(t1+t2+t3+t4+t5+t6+t7+t8+t9+t10+t11+t12+t13+t14) and 255;
  end;


{ the register of an out parameter contains its address: a write to the parameter
  is a read of the register }
procedure outparainloop(n : longint; out flag : boolean; out res : longint);
  var
    i : longint;
  begin
    flag:=false;
    res:=0;
    for i:=1 to n do
      begin
        if odd(i) then
          flag:=true;
        res:=res+pressure(i);
      end;
  end;


{ a write to a part of a variable kept in registers needs the old contents of the registers }
function partialwriteinloop(n : longint; o : tmethobj) : pointer;
  var
    mp : tproc;
    i : longint;
  begin
    mp:=@o.m;
    result:=nil;
    for i:=1 to n do
      begin
        TMethod(mp).Data:=pointer(ptruint(i));
        result:=result+ptruint(TMethod(mp).Code)+ptruint(TMethod(mp).Data);
      end;
  end;


{ a variable which is completely written in each iteration before it is read }
function looplocal(n : longint) : longint;
  var
    i, t, x, y : longint;
  begin
    result:=0;
    for i:=1 to n do
      begin
        t:=i*i;
        x:=t xor result;
        y:=x+t;
        result:=result+(y and 1023);
      end;
  end;


{ a variable which is live at the loop exit because of a break }
function breakinloop(n : longint) : longint;
  var
    i, t, x : longint;
  begin
    t:=-1;
    i:=0;
    repeat
      inc(i);
      if i>n then
        break;
      x:=i*3;
      t:=x xor i;
    until false;
    result:=t;
  end;


{ a complete write through an absolute variable is a complete write of the
  variable it refers to }
function absolutefull(n : longint) : longint;
  var
    i, x, t1, t2, t3, t4, t5, t6, t7, t8 : longint;
    y : longint absolute x;
  begin
    result:=0;
    for i:=1 to n do
      begin
        y:=i*7;
        t1:=x xor i;
        t2:=t1+x;
        t3:=t2*3;
        t4:=t3 xor t1;
        t5:=t4+t2;
        t6:=t5 xor t3;
        t7:=t6+t4;
        t8:=t7 xor t5;
        result:=result+((t1+t2+t3+t4+t5+t6+t7+t8+x) and 1023);
      end;
  end;


{ a write through an absolute variable to a part of a variable needs the
  old contents of the other parts }
function absolutepartial(n : longint) : longint;
  var
    i, t1, t2, t3, t4, t5, t6, t7, t8 : longint;
    p : tpair;
    w : word absolute p.hi;
  begin
    p.lo:=12345;
    p.hi:=0;
    result:=0;
    for i:=1 to n do
      begin
        w:=i;
        t1:=longint(p) xor i;
        t2:=t1+i;
        t3:=t2*3;
        t4:=t3 xor t1;
        t5:=t4+t2;
        t6:=t5 xor t3;
        t7:=t6+t4;
        t8:=t7 xor t5;
        result:=result+((t1+t2+t3+t4+t5+t6+t7+t8) and 1023)+p.lo;
      end;
  end;


{ self of a class is a value parameter which can be assigned }
function tnode.sum(n : longint) : longint;
  var
    i : longint;
  begin
    result:=0;
    for i:=1 to n do
      begin
        result:=result+value+pressure(i);
        if assigned(next) then
          self:=next;
      end;
  end;


{ self is completely written in each iteration before it is read }
function tnode.sumall(n : longint) : longint;
  var
    i : longint;
  begin
    result:=0;
    for i:=1 to n do
      begin
        self:=nodes[i mod 3];
        result:=result+value+pressure(i);
      end;
  end;


{ self of an object is a var parameter: its register contains an address }
function tobj.sum(n : longint) : longint;
  var
    i : longint;
  begin
    result:=0;
    for i:=1 to n do
      begin
        value:=value+i;
        result:=result+value+pressure(i);
      end;
  end;


{ the high parameter is read implicitly by range checks }
{$push}
{$r+}
function highinloop(const a : array of longint) : longint;
  var
    i, j : longint;
  begin
    result:=0;
    j:=0;
    for i:=1 to 1000 do
      begin
        result:=result+a[j]+pressure(i)+high(a);
        j:=(j+1) mod length(a);
      end;
  end;
{$pop}


{ the parent frame pointer is read implicitly by accesses to variables of the
  parent procedure }
function nestedloop(n : longint) : longint;
  var
    outer : longint;

  function inner : longint;
    var
      i, x : longint;
    begin
      result:=0;
      for i:=1 to n do
        begin
          x:=i*5;
          inc(outer);
          result:=result+x+outer+pressure(x);
        end;
    end;

  begin
    outer:=100;
    result:=inner+outer;
  end;


{ a function result returned through a hidden parameter: its register contains
  an address }
function hiddenresult(n : longint) : tbig;
  var
    i : longint;
  begin
    result:=default(tbig);
    for i:=1 to n do
      begin
        result.a:=result.a+i;
        result.b:=result.b xor pressure(i);
        result.c:=i;
        result.d:=result.d+result.c;
        result.e:=result.e+pressure(result.d);
        result.f:=result.a xor result.e;
      end;
  end;


{ a label in a loop makes the loop body reachable from outside the loop: x
  must keep its value from the end of the loop until the goto }
function labelinloop(n : longint) : longint;
  label
    again;
  var
    i, x, t1, t2, t3, t4, t5, t6, t7, t8 : longint;
    second : boolean;
  begin
    result:=0;
    second:=false;
    i:=1;
    while i<=n do
      begin
        x:=i*11;
      again:
        t1:=x xor i;
        t2:=t1+x;
        t3:=t2*3;
        t4:=t3 xor t1;
        t5:=t4+t2;
        t6:=t5 xor t3;
        t7:=t6+t4;
        t8:=t7 xor t5;
        result:=result+((t1+t2+t3+t4+t5+t6+t7+t8+x) and 1023);
        inc(i);
      end;
    if not(second) then
      begin
        second:=true;
        goto again;
      end;
  end;


var
  flag : boolean;
  res : longint;
  mo : tmethobj;
  mp : tproc;
  o : tobj;
  a : array[0..4] of longint;
  big : tbig;
  i : longint;
begin
  outparainloop(1000,flag,res);
  if not(flag) or (res<>127240) then
    halt(1);
  mo:=tmethobj.create;
  mp:=@mo.m;
  if ptruint(partialwriteinloop(1000,mo))<>ptruint(1000*ptruint(TMethod(mp).Code)+500500) then
    halt(2);
  mo.free;
  if looplocal(1000)<>730100 then
    halt(3);
  if breakinloop(1000)<>2128 then
    halt(4);
  if absolutefull(1000)<>507780 then
    halt(5);
  if absolutepartial(1000)<>12859364 then
    halt(6);
  for i:=0 to high(nodes) do
    begin
      nodes[i]:=tnode.create;
      nodes[i].value:=(i+1)*1000;
    end;
  nodes[0].next:=nodes[1];
  nodes[1].next:=nodes[2];
  if nodes[0].sum(1000)<>3124240 then
    halt(7);
  if nodes[0].sumall(1000)<>2127240 then
    halt(8);
  for i:=0 to high(nodes) do
    nodes[i].free;
  o.value:=0;
  if (o.sum(1000)<>167294240) or (o.value<>500500) then
    halt(9);
  for i:=0 to high(a) do
    a[i]:=i*i;
  if highinloop(a)<>137240 then
    halt(10);
  if nestedloop(1000)<>3230316 then
    halt(11);
  big:=hiddenresult(1000);
  if (big.a<>500500) or (big.b<>248) or (big.c<>1000) or (big.d<>500500) or
     (big.e<>127080) or (big.f<>414588) then
    halt(12);
  if labelinloop(1000)<>509641 then
    halt(13);
  writeln('ok');
end.
