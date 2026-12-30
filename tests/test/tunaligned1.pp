var
  r1 : packed record
    dummy : byte;
    a,b : longint;
  end;
  r2 : packed record
    dummy : byte;
    c : currency;
  end;
  c : currency;
  d : double;
  errors : longint;

procedure check(const what : shortstring;ok : boolean);
begin
  if ok then
    exit;
  writeln('wrong: ',what);
  inc(errors);
end;

begin
  r1.a:=unaligned(r1.b)*2;
  unaligned(r1.a):=r1.b*2;
  r1.a:=r1.b;
  r1.a:=r1.b div 10;

  { a Currency that is an integer is stored multiplied by 10000 }
  r2.c:=1.25;
  c:=0;
  c:=unaligned(r2.c);
  check('unaligned, read',c=1.25);
  d:=unaligned(r2.c);
  check('unaligned, into a Double',d=1.25);
  c:=unaligned(r2.c)*2+unaligned(r2.c);
  check('unaligned, calculated with',c=3.75);
  check('unaligned, compared',unaligned(r2.c)=1.25);
  c:=2.5;
  unaligned(r2.c):=c;
  check('unaligned, written',r2.c=2.5);
  unaligned(r2.c):=7;
  check('unaligned, written an integer',r2.c=7);
  r2.c:=aligned(c);
  check('aligned, read',r2.c=2.5);
  d:=aligned(c);
  check('aligned, into a Double',d=2.5);
  aligned(c):=r2.c*2;
  check('aligned, written',c=5);
  r2.c:=volatile(c);
  check('volatile, read',r2.c=5);
  d:=volatile(c);
  check('volatile, into a Double',d=5);
  volatile(c):=r2.c*2;
  check('volatile, written',c=10);
  { the quotient of two scaled values is not scaled }
  d:=volatile(c/r2.c);
  check('volatile, a quotient',d=2);
  if errors<>0 then
    halt(1);
end.
