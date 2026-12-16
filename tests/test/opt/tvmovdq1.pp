{ %CPU=x86_64 }
{ %OPT=-O3 -CfAVX }
{ merging of two xmm block moves into one ymm block move if the upper half is
  moved first (VmovdqxVmovdqxVmovdqxVmovdqx2VmovdqyVmovdqy 2) }
{$mode objfpc}

uses
  cpu;

type
  trec = record
    a,b,c,d: int64;
  end;

var
  src,dest: trec;
  arr: array[0..7] of int64;


{ can be merged }
procedure copyglobal; noinline;
  begin
    dest.c:=src.c;
    dest.d:=src.d;
    dest.a:=src.a;
    dest.b:=src.b;
  end;


procedure fill(out r: trec); noinline;
  begin
    r.a:=11;
    r.b:=12;
    r.c:=13;
    r.d:=14;
  end;


procedure check(const r: trec; first,error: longint); noinline;
  begin
    if (r.a<>first) or (r.b<>first+1) or (r.c<>first+2) or (r.d<>first+3) then
      halt(error);
  end;


{ can be merged, the records are on the stack }
procedure copylocal; noinline;
  var
    l1,l2: trec;
  begin
    fill(l1);
    l2.c:=l1.c;
    l2.d:=l1.d;
    l2.a:=l1.a;
    l2.b:=l1.b;
    check(l2,11,2);
  end;


{ mm registers are in use while the data is moved }
function copyfloat(a,b: double): double; noinline;
  var
    x: double;
  begin
    x:=a*b;
    dest.c:=src.c;
    dest.d:=src.d;
    dest.a:=src.a;
    dest.b:=src.b;
    result:=x+a-b;
  end;


{ two blocks in a row }
function copytwice(a,b: double): double; noinline;
  var
    l1,l2: trec;
  begin
    fill(l1);
    result:=a-b;
    l2.c:=l1.c;
    l2.d:=l1.d;
    l2.a:=l1.a;
    l2.b:=l1.b;
    dest.c:=l2.c;
    dest.d:=l2.d;
    dest.a:=l2.a;
    dest.b:=l2.b;
    result:=result*b;
  end;


{ must not be merged: the second move reads what the first one has written }
procedure copyoverlap; noinline;
  begin
    arr[2]:=arr[4];
    arr[3]:=arr[5];
    arr[0]:=arr[2];
    arr[1]:=arr[3];
  end;


var
  i: longint;
begin
  if not AVXSupport then
    halt(0);

  src.a:=1;
  src.b:=2;
  src.c:=3;
  src.d:=4;

  copyglobal;
  check(dest,1,1);

  copylocal;

  fillchar(dest,sizeof(dest),0);
  if copyfloat(5,7)<>33 then
    halt(3);
  check(dest,1,4);

  if copytwice(7,5)<>10 then
    halt(5);
  check(dest,11,6);

  for i:=low(arr) to high(arr) do
    arr[i]:=i;
  copyoverlap;
  if (arr[0]<>4) or (arr[1]<>5) or (arr[2]<>4) or (arr[3]<>5) or (arr[4]<>4) or (arr[5]<>5) then
    halt(7);

  writeln('ok');
end.
