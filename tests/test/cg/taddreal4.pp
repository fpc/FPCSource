{ %CPU=i386,x86_64 }
{ tests extended constants which are exactly representable as single or
  double: they are loaded from single/double constants or used directly as
  memory operands of x87 instructions }
program taddreal4;

uses
  math;

{$if not defined(FPC_HAS_TYPE_EXTENDED)}
{ nothing to test if extended is double }
begin
  writeln('ok');
end.
{$else}

var
  errors: longint;

procedure check(const a, b: extended; nr: longint);
  begin
    if (a<>b) or (TExtended80Rec(a).Exp<>TExtended80Rec(b).Exp) or
       (TExtended80Rec(a).Frac<>TExtended80Rec(b).Frac) then
      begin
        writeln('error ',nr);
        inc(errors);
      end;
  end;

function fromint(i: int64): extended; noinline;
  begin
    fromint:=i;
  end;

function getx: extended; noinline;
  begin
    getx:=10.0;
  end;

function getdouble: extended; noinline;
  begin
    { exact in double, not in single }
    getdouble:=16777217.0;
  end;

function getsmall: extended; noinline;
  begin
    getsmall:=-0.375;
  end;

function getbig: extended; noinline;
  begin
    { 2^100, exact in single }
    getbig:=1267650600228229401496703205376.0;
  end;

var
  x, e, r: extended;
  i: longint;
  b: boolean;
begin
  errors:=0;
  x:=getx;

  check(x,fromint(10),1);
  check(getdouble,fromint(16777217),2);
  check(getsmall*fromint(8),fromint(-3),3);
  r:=1;
  for i:=1 to 100 do
    r:=r*fromint(2);
  check(getbig,r,4);

  { add/sub/mul/div with the constant on both sides }
  check(x+3.0,fromint(13),10);
  check(3.0+x,fromint(13),11);
  check(x-3.0,fromint(7),12);
  check(3.0-x,fromint(-7),13);
  check(x*0.5,fromint(5),14);
  check(0.5*x,fromint(5),15);
  check(x/4.0,fromint(10)/fromint(4),16);
  check(4.0/x,fromint(4)/fromint(10),17);
  check(x-16777217.0,fromint(10-16777217),18);
  check(16777217.0-x,fromint(16777217-10),19);
  check(x/16777217.0,fromint(10)/fromint(16777217),20);
  check(16777217.0/x,fromint(16777217)/fromint(10),21);
  check(x*16777217.0,fromint(167772170),22);
  check((x+0.25)*(x-0.25),fromint(10)*fromint(10)-fromint(1)/fromint(16),23);

  { the full precision of the x87 must be kept }
  e:=fromint(1)/fromint(3);
  check(e*3.0,fromint(1)/fromint(3)*fromint(3),30);
  check(e+16777217.0,fromint(1)/fromint(3)+fromint(16777217),31);

  { assignments and comparisons }
  e:=0.375;
  check(e,fromint(3)/fromint(8),40);
  e:=16777217.0;
  check(e,fromint(16777217),41);
  b:=x>2.5;
  if not b then
    begin
      writeln('error 42');
      inc(errors);
    end;
  if x<16777217.0 then
  else
    begin
      writeln('error 43');
      inc(errors);
    end;
  if x=10.0 then
  else
    begin
      writeln('error 44');
      inc(errors);
    end;

  { inline functions from another unit }
  check(CycleToDeg(x),fromint(3600),50);
  check(CycleToGrad(x),fromint(4000),51);

  if errors<>0 then
    halt(1);
  writeln('ok');
end.
{$endif}
