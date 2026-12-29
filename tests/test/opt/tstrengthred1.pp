{ %OPT=-O3 -vo }
{ %SCANMESSAGES=14002,14003 }

{ loop strength reduction: the same multiplication of the loop variable might be
  calculated with different sizes in one loop, so it cannot share one temp. }
program tstrengthred1;

{$mode objfpc}
{$Q-,R-}

uses
  sysutils;

type
  trec = record
    v,w,x : longint;
  end;
  trecs = array[0..2] of trec;

var
  a : array[0..3] of longint;
  b : array[0..3] of int64;

{ whether the strength of these multiplications and array accesses is reduced
  depends on the CPU, so do not check the remarks }
{$warn 14002 off}
{$warn 14003 off}
procedure testup;
  var
    i : longint;
  begin
    for i:=1000000000 to 1000000003 do
      begin
        a[i and 3]:=longint(i*7);
        b[i and 3]:=int64(i)*7;
      end;
  end;


procedure testdown;
  var
    i : longint;
  begin
    for i:=1000000003 downto 1000000000 do
      begin
        a[i and 3]:=longint(i*7);
        b[i and 3]:=int64(i)*7;
      end;
  end;


procedure check(errorcode : longint);
  var
    i : longint;
    l : int64;
  begin
    l:=7000000000;
    for i:=0 to 3 do
      begin
        if b[i]<>l then
          halt(errorcode);
        if a[i]<>longint(l and $ffffffff) then
          halt(errorcode+1);
        inc(l,7);
      end;
    fillchar(a,sizeof(a),0);
    fillchar(b,sizeof(b),0);
  end;


procedure checkequal(l1,l2 : int64);
  begin
    if l1<>l2 then
      halt(5);
  end;


{$warn 14002 on}
{$warn 14003 on}


{ a product or an array element that is not checked is replaced by a sum, last is
  a parameter so the loops are not unrolled }
procedure testreduced(last,factor : sizeint);
  var
    i : sizeint;
    p : array[0..3] of sizeint;
    r : trecs;
  begin
    for i:=0 to last do
      begin
        p[i and 3]:=i*factor; { @msg=14002 }
        r[i].w:=i+1; { @msg=14003 }
      end;
    if (p[0]<>0) or (p[1]<>7) or (p[2]<>14) or
      (r[0].w<>1) or (r[1].w<>2) or (r[2].w<>3) then
      halt(10);
    for i:=last downto 0 do
      begin
        p[i and 3]:=factor*i; { @msg=14002 }
        r[i].w:=i+4; { @msg=14003 }
      end;
    if (p[0]<>0) or (p[1]<>7) or (p[2]<>14) or
      (r[0].w<>4) or (r[1].w<>5) or (r[2].w<>6) then
      halt(11);
  end;


{ a product or an array element that is checked is not replaced by a sum, so
  there must be no remark }
{$Q+,R+}
function lastproduct(last,factor : sizeint) : sizeint;
  var
    i : sizeint;
  begin
    result:=0;
    for i:=1 to last do
      result:=i*factor;
  end;


procedure fill(var r : trecs; last : longint);
  var
    i : longint;
  begin
    for i:=0 to last do
      r[i].w:=i;
  end;
{$Q-,R-}


procedure testchecks;
  var
    { what is behind the first array is there, so that nothing else is changed }
    r : array[0..1] of trecs;
  begin
    r[1][0].w:=-1;
    try
      lastproduct(2,high(sizeint) div 2+1);
      halt(7);
    except
      on eintoverflow do
        ;
    end;
    try
      fill(r[0],3);
      halt(8);
    except
      on erangeerror do
        if r[1][0].w<>-1 then
          halt(9);
    end;
  end;


{ this resulted in an instruction with registers of different sizes on aarch64,
  the reduction depends on the CPU as well }
{$warn 14002 off}
procedure testand;
  var
    i : longint;
    b : byte;
  begin
    for i:=0 to 255 do
      begin
        b:=(i*7) and $ff;
        checkequal((i*7) and $ff,b);
      end;
  end;
{$warn 14002 on}


{ the other factor is an element of an array that changes in the loop }
procedure testelement(last : longint);
  var
    i,sum : longint;
  begin
    sum:=0;
    a[1]:=10;
    for i:=1 to last do
      begin
        sum:=sum+i*a[1];
        a[1]:=a[1]+1;
      end;
    if sum<>120 then
      halt(6);
  end;

{ the index is cut: it does not grow in each turn }
var
  t : array[0..299] of trec;

procedure testcut(first,last : longint);
  var
    i,sum : longint;
  begin
    for i:=0 to 299 do
      t[i].v:=i; { @msg=14003 }
    sum:=0;
    for i:=first to last do
      sum:=sum*2+t[byte(i)].v;
    if sum<>3053 then
      halt(7);
  end;


{ the loops start or end outside of the array, uses the values set by testcut }
procedure testoutside(first,last : longint);
  var
    i,sum : longint;
  begin
    sum:=0;
    for i:=first to last do
      if i>=0 then
        sum:=sum+t[i].v; { @msg=14003 }
    for i:=-3 to last do
      if i>=0 then
        sum:=sum+t[i].v; { @msg=14003 }
    for i:=last+298 downto first do
      if (i>=0) and (i<=299) then
        sum:=sum+t[i].v; { @msg=14003 }
    if sum<>44870 then
      halt(12);
  end;


begin
  testup;
  check(1);
  testdown;
  check(3);
  testreduced(2,7);
  testchecks;
  testand;
  testelement(4);
  testcut(254,257);
  testoutside(-3,4);
  writeln('ok');
end.
