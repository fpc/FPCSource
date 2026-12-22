{ A real value is multiplied by 10000 when it becomes a Currency. The product
  must not be rounded to a Single because the value is a Single, or a constant
  that is exact as one; a constant that is exact as a Double is scaled with the
  best precision of the compiler. A Currency is divided by 10000 when it becomes
  a Single: the value times 10000 must not be rounded to a Single first }
program tcurrfromreal1;

{$mode objfpc}

type
  tcurrrec = record
    b: byte;
    c: currency;
  end;

var
  errors: longint = 0;

procedure check(const what: string; const got: currency; expected: int64);
var
  stored: int64;
begin
  move(got,stored,sizeof(stored));
  if stored<>expected then
    begin
      writeln('FAIL ',what,': stored ',stored,', expected ',expected);
      inc(errors);
    end;
end;

procedure checksingle(const what: string; got, expected: single);
begin
  if got<>expected then
    begin
      writeln('FAIL ',what,': ',got,', expected ',expected);
      inc(errors);
    end;
end;

procedure checktrue(const what: string; ok: boolean);
begin
  if not ok then
    begin
      writeln('FAIL ',what);
      inc(errors);
    end;
end;

function getsingle(s: single): single;
begin
  result:=s;
end;

function constresult: currency;
begin
  result:=1234567.5;
end;

function singleresult(s: single): currency;
begin
  result:=s;
end;

procedure byvalue(const what: string; c: currency; expected: int64);
begin
  check(what,c,expected);
end;

{ constants that are exact as a Single }
procedure singleconstants;
var
  c: currency;
  r: tcurrrec;
begin
  c:=1234567.5;
  check('1234567.5',c,12345675000);
  c:=-1234567.5;
  check('-1234567.5',c,-12345675000);
  c:=16777215.0;
  check('16777215.0',c,167772150000);
  c:=1048576.25;
  check('1048576.25',c,10485762500);
  c:=1677.8125;
  check('1677.8125',c,16778125);
  c:=562949919866880.0;
  check('562949919866880.0',c,5629499198668800000);
  c:=922337180385280.0;
  check('922337180385280.0',c,9223371803852800000);
  c:=currency(1234567.5);
  check('currency(1234567.5)',c,12345675000);
  r.c:=1234567.5;
  check('field:=1234567.5',r.c,12345675000);
  byvalue('parameter 1234567.5',1234567.5,12345675000);
  check('result 1234567.5',constresult,12345675000);
  c:=1.25;
  c:=c+1234567.5;
  check('currency+1234567.5',c,12345687500);
  c:=2;
  c:=1234567.5/c;
  check('1234567.5/currency',c,6172837500);
  c:=1234567;
  c:=c+0.5;
  checktrue('currency=1234567.5',c=1234567.5);
end;

{ Single operands }
procedure singlevariables;
var
  c: currency;
  s: single;
begin
  s:=getsingle(1234567.5);
  c:=s;
  check('single',c,12345675000);
  s:=-s;
  c:=s;
  check('-single',c,-12345675000);
  c:=getsingle(16777215.0);
  check('single function',c,167772150000);
  c:=getsingle(1677.8125);
  check('single 1677.8125',c,16778125);
  c:=getsingle(1677.7501220703125);
  check('single 1677.7501220703125',c,16777501);
  c:=getsingle(-562949919866880.0);
  check('single -562949919866880.0',c,-5629499198668800000);
  { the largest single that is a currency }
  c:=getsingle(922337180385280.0);
  check('single 922337180385280.0',c,9223371803852800000);
  c:=getsingle(0.03125);
  check('single 0.03125',c,312);
  c:=getsingle(-0.09375);
  check('single -0.09375',c,-938);
  s:=getsingle(1234567.5);
  c:=currency(s);
  check('currency(single)',c,12345675000);
  byvalue('single parameter',s,12345675000);
  check('single result',singleresult(s),12345675000);
  c:=s*2;
  check('single*2',c,24691350000);
  c:=1.25;
  c:=c+s;
  check('currency+single',c,12345687500);
  c:=1234567;
  c:=c+0.5;
  checktrue('currency=single',c=s);
end;

function getcurrency(stored: int64): currency;
begin
  move(stored,result,sizeof(result));
end;

function singlefromcurrency(c: currency): single;
begin
  result:=c;
end;

{ the opposite direction }
procedure currencytosingle;
var
  c: currency;
  s: single;
begin
  c:=getcurrency(167772150000);
  s:=c;
  checksingle('single:=16777215.0',s,16777215.0);
  s:=-c;
  checksingle('single:=-16777215.0',s,-16777215.0);
  s:=single(c);
  checksingle('single(16777215.0)',s,16777215.0);
  c:=getcurrency(20479375);
  s:=c;
  checksingle('single:=2047.9375',s,2047.9375);
  s:=getcurrency(20479375);
  checksingle('single:=function 2047.9375',s,2047.9375);
  checksingle('single parameter 2047.9375',c,2047.9375);
  checksingle('single result 2047.9375',singlefromcurrency(c),2047.9375);
  c:=getcurrency(-5629499198668800000);
  s:=c;
  checksingle('single:=-562949919866880.0',s,-562949919866880.0);
  s:=getcurrency(high(int64));
  checksingle('single:=highest currency',s,922337180385280.0);
  s:=getcurrency(low(int64));
  checksingle('single:=lowest currency',s,-922337180385280.0);
end;

{ a constant that is exact as a Double, its product is not }
{$push}
{$MINFPCONSTPREC 64}
{$EXCESSPRECISION OFF}
procedure doubleconstants;
var
  c: currency;
  r: tcurrrec;
begin
  c:=50000000000000.0625;
  check('50000000000000.0625',c,500000000000000625);
  c:=-50000000000000.0625;
  check('-50000000000000.0625',c,-500000000000000625);
  c:=currency(50000000000000.0625);
  check('currency(50000000000000.0625)',c,500000000000000625);
  r.c:=50000000000000.0625;
  check('field:=50000000000000.0625',r.c,500000000000000625);
  byvalue('parameter 50000000000000.0625',50000000000000.0625,500000000000000625);
end;
{$pop}

begin
  singleconstants;
  singlevariables;
  currencytosingle;
  doubleconstants;
  if errors<>0 then
    begin
      writeln(errors,' failed');
      halt(1);
    end;
  writeln('ok');
end.
