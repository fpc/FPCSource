program tcurrency2;

{ An intermediate currency value that is not a whole number of ten-thousandths
  (an operand already divided by 10000, a quotient) must keep its fraction
  when it is saved across a call that evaluates the other operand }

{$mode objfpc}
{$inline on}

var
  errors: longint = 0;

function F(c: currency): currency;
begin
  result:=c;
end;

procedure check(const name: string; got, expected: currency);
begin
  if got<>expected then
    begin
      writeln(name,': got ',got:0:4,', expected ',expected:0:4);
      inc(errors);
    end;
end;

function G(const c: currency): currency; inline;
begin
  result:=c;
end;

var
  d: double;
  a, b, c: currency;
  i: longint;
  ca: array[0..1] of currency;

function idx(n: longint): longint;
begin
  result:=n;
end;

{$push}
{$optimization on}
{$optimization fastmath}
{$optimization constprop}
function div10000_inl(e: extended): currency; inline;
begin
  result:=Currency(e / 10000);
end;

function mul0002_inl(e: extended): currency; inline;
begin
  result:=Currency(e * 0.0002);
end;

procedure TestFastMathRuntime(e: extended; d: double; c1: currency);
begin
  check('fastmath Currency(e/10000)',Currency(e / 10000),4.32);
  check('fastmath Currency(d/10000)',Currency(d / 10000),4.32);
  check('fastmath e*2.5',e * 2.5,108000.0);
  check('fastmath d*2.5',d * 2.5,108000.0);
  check('fastmath 2.5*e',2.5 * e,108000.0);
  check('fastmath Currency(e*0.0001)',Currency(e * 0.0001),4.32);
  check('fastmath Currency(0.0001*e)',Currency(0.0001 * e),4.32);
  check('fastmath Currency(e*0.0002)',Currency(e * 0.0002),8.64);
  check('fastmath Currency(0.0002*e)',Currency(0.0002 * e),8.64);
  check('fastmath div10000_inl',div10000_inl(e),4.32);
  check('fastmath mul0002_inl',mul0002_inl(e),8.64);
  check('fastmath (c1*2.0)*3.0',(c1 * 2.0) * 3.0,9.0);
  check('fastmath (c1*2.5)*3.5',(c1 * 2.5) * 3.5,13.125);
  check('fastmath 2.5*(3.5*c1)',2.5 * (3.5 * c1),13.125);
end;

procedure TestFastMathConstProp;
var
  e: extended;
  d: double;
  c1: currency;
begin
  e:=43200.0;
  d:=43200.0;
  c1:=1.5;
  check('fastmath constprop Currency(e/10000)',Currency(e / 10000),4.32);
  check('fastmath constprop Currency(d/10000)',Currency(d / 10000),4.32);
  check('fastmath constprop e*2.5',e * 2.5,108000.0);
  check('fastmath constprop d*2.5',d * 2.5,108000.0);
  check('fastmath constprop Currency(e*0.0002)',Currency(e * 0.0002),8.64);
  check('fastmath constprop Currency(0.0002*e)',Currency(0.0002 * e),8.64);
  check('fastmath constprop div10000_inl',div10000_inl(e),4.32);
  check('fastmath constprop mul0002_inl',mul0002_inl(e),8.64);
  check('fastmath constprop (c1*2.5)*3.5',(c1 * 2.5) * 3.5,13.125);
end;
{$pop}

begin
  a:=2.5;
  b:=1.5;
  c:=12.34;
  check('call*call',F(a)*F(b),3.75);
  check('call*call, negative',F(-a)*F(b),-3.75);
  check('call*call, both negative',F(-a)*F(-b),3.75);
  check('call*call, smaller fraction',F(c)*F(0.5),6.17);
  check('call*call*call',F(a)*F(b)*F(b),5.625);
  check('call*(call*call)',F(a)*(F(b)*F(b)),5.625);
  ca[0]:=a;
  ca[1]:=b;
  check('element*element, indexed by calls',ca[idx(0)]*ca[idx(1)],3.75);
  check('call/call*call',F(a)/F(b)*F(b),2.5);
{$ifndef FPC_CURRENCY_IS_INT64}
  { a comparison saves its left operand the same way; where currency is an
    int64, the comparison converts the quotient to a currency, 0.3333 }
  if not (F(1)/F(3)>F(0.3333)) then
    begin
      writeln('call/call>call: false, expected true');
      inc(errors);
    end;
{$endif FPC_CURRENCY_IS_INT64}
  i:=3;
  check('call*integer',F(a)*i,7.5);
  { an inlined call has to keep its type }
  d:=G(a);
  if d<>2.5 then
    begin
      writeln('inlined call into a double: ',d:0:4,', expected 2.5');
      inc(errors);
    end;
  TestFastMathRuntime(43200.0,43200.0,1.5);
  TestFastMathConstProp;
  if errors<>0 then
    halt(1);
  writeln('ok');
end.
