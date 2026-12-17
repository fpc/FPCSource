{ Currency in a bit-packed record, as a variable and as a typed constant. A field that is
  not an ordinal is not bitpacked: it starts on the next byte }

{$mode objfpc}

type
  tcurrrec = bitpacked record
    b: 0..7;
    c: currency;
    n: 0..7;
  end;
  { the ordinal fields before c fill their byte exactly }
  tcurrrec2 = bitpacked record
    b1: 0..1;
    b2: 0..127;
    c: currency;
    n: 0..7;
  end;

const
  cr: tcurrrec = (b: 5; c: -922337203685477.5808; n: 3);
  cr2: tcurrrec2 = (b1: 1; b2: 100; c: -5; n: 6);

var
  r: tcurrrec;
  lo, hi: currency;

begin
  if (sizeof(tcurrrec)<>10) or (sizeof(tcurrrec2)<>10) or (bitsizeof(r.c)<>64) then
    halt(1);
  if ptruint(@r.c)-ptruint(@r)<>1 then
    halt(2);
  lo:=-922337203685477.5808;
  hi:=922337203685477.5807;
  r.b:=6;
  r.c:=hi;
  r.n:=5;
  if (r.b<>6) or (r.c<>hi) or (r.n<>5) then
    halt(3);
  r.c:=lo;
  if (r.b<>6) or (r.c<>lo) or (r.n<>5) or (pint64(@r.c)^<>low(int64)) then
    halt(4);
  if (cr.b<>5) or (cr.c<>lo) or (cr.n<>3) then
    halt(5);
  if (cr2.b1<>1) or (cr2.b2<>100) or (cr2.c<>-5) or (cr2.n<>6) then
    halt(6);
  writeln('ok');
end.
