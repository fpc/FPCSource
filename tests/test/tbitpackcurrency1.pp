{ %skipcpu=jvm }

{ Currency in a bit-packed array, as a variable and as a typed constant. Where Currency is
  stored as a 64-bit integer, its packed size is 64 bits, as Int64's }

{$mode objfpc}

type
  tcurrarr = bitpacked array[0..2] of currency;
  tcurrarr3 = bitpacked array[3..5] of currency;

const
  ca: tcurrarr = (1.5, -2.25, 922337203685477.5807);

var
  a: tcurrarr;
  b: tcurrarr3;
  i: longint;
  lo, hi: currency;

function idx(v: longint): longint; noinline;
begin
  idx:=v;
end;

begin
  if (sizeof(tcurrarr)<>24) or (bitsizeof(a[0])<>64) then
    halt(1);
  lo:=-922337203685477.5808;
  hi:=922337203685477.5807;
  a[0]:=lo;
  a[1]:=hi;
  a[2]:=1.25;
  if (a[0]<>lo) or (a[1]<>hi) or (a[2]<>1.25) then
    halt(2);
  if (pint64(@a[0])^<>low(int64)) or (pint64(@a[1])^<>high(int64)) then
    halt(3);
  i:=1;
  a[i]:=-0.0001;
  if (a[0]<>lo) or (a[i]<>-0.0001) or (a[2]<>1.25) then
    halt(4);
  a[idx(2)]:=hi;
  if (a[1]<>-0.0001) or (a[2]<>hi) or (a[idx(2)]<>hi) then
    halt(5);
  b[idx(5)]:=7.5;
  b[idx(3)]:=-1;
  b[4]:=0;
  if (b[3]<>-1) or (b[4]<>0) or (b[5]<>7.5) or (b[idx(5)]<>7.5) then
    halt(6);
  if (ca[0]<>1.5) or (ca[1]<>-2.25) or (ca[2]<>hi) or (ca[idx(1)]<>-2.25) then
    halt(7);
  writeln('ok');
end.
