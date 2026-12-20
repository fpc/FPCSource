{ %OPT=-O2 }
{ taking the address of unaligned(x), aligned(x) or volatile(x), or passing
  it to a var parameter, must keep the variable x out of registers }
{$mode objfpc}
var
  err: longint = 0;

procedure checkd(p: pointer; code: longint); noinline;
  begin
    if pdouble(p)^<>1.5 then
      err:=code;
  end;

procedure checkl(p: pointer; code: longint); noinline;
  begin
    if plongint(p)^<>42 then
      err:=code;
  end;

procedure incv(var x: longint); noinline;
  begin
    inc(x);
  end;

procedure p(d1,d2: double; l1,l2: longint);
  var
    d3,d4,d5: double;
    l3,l4,l5: longint;
  begin
    d3:=d1;
    d4:=d1;
    d5:=d1;
    l3:=l1;
    l4:=l1;
    l5:=l1;
    checkd(@unaligned(d1),1);
    checkd(@volatile(d2),2);
    checkd(@unaligned(d3),3);
    checkd(@aligned(d4),4);
    checkd(@volatile(d5),5);
    checkl(@unaligned(l1),6);
    checkl(@volatile(l2),7);
    checkl(@unaligned(l3),8);
    checkl(@aligned(l4),9);
    checkl(@volatile(l5),10);
  end;

procedure q(l: longint);
  var
    l1,l2,l3: longint;
  begin
    l1:=l;
    l2:=l;
    l3:=l;
    incv(unaligned(l1));
    incv(aligned(l2));
    incv(volatile(l3));
    if l1<>43 then
      err:=11;
    if l2<>43 then
      err:=12;
    if l3<>43 then
      err:=13;
  end;

begin
  p(1.5,1.5,42,42);
  q(42);
  if err<>0 then
    begin
      writeln('error ',err);
      halt(err);
    end;
  writeln('ok');
end.
