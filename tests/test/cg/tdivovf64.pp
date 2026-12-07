{ %cpu=aarch64 }
{ %OPT=-O2 }
{ With overflow checking, low(int64) div -1 and low(int64) mod -1 by a
  divisor in a register are reported as an overflow; every other quotient
  and remainder near the limits is computed normally. }
program tdivovf64;
{$mode objfpc}{$Q+}{$R+}
uses
  sysutils;

var
  failures: longint = 0;

function d64(a, b: int64): int64; noinline;
begin
  result:=a div b;
end;

function m64(a, b: int64): int64; noinline;
begin
  result:=a mod b;
end;

function du64(a, b: qword): qword; noinline;
begin
  result:=a div b;
end;

function dlit(a: int64): int64; noinline;
begin
  result:=a div -1;
end;

function mlit(a: int64): int64; noinline;
begin
  result:=a mod -1;
end;

{$Q-}
function dunchecked(a, b: int64): int64; noinline;
begin
  result:=a div b;
end;
{$Q+}

function d32to64(a, b: longint): int64; noinline;
begin
  result:=a div b;
end;

{ the division is checked, the cast that narrows it to 32 bits is not }
{$R-}
function dnarrowed(a, b: longint): longint; noinline;
begin
  result:=longint((a div b) {$Q-});
end;
{$Q+}{$R+}

{ a divisor known not to be zero: no zero test precedes the check }
function dnonzero(a, b: int64): int64; noinline;
begin
  result:=a div (b or 1);
end;

function mcur(a, b: currency): currency; noinline;
begin
  result:=a mod b;
end;

procedure check(const name: string; op: char; a, b, expected: int64; overflow: boolean);
var
  r: int64;
  raised: boolean;
begin
  r:=0;
  raised:=false;
  try
    case op of
      'd': r:=d64(a,b);
      'm': r:=m64(a,b);
      'l': r:=dlit(a);
      'n': r:=mlit(a);
      'u': r:=dunchecked(a,b);
      'w': r:=d32to64(longint(a),longint(b));
      'c': r:=dnarrowed(longint(a),longint(b));
      'z': r:=dnonzero(a,b);
    end;
  except
    on EIntOverflow do
      raised:=true;
  end;
  if (raised<>overflow) or (not raised and (r<>expected)) then
    begin
      writeln('FAIL ',name,': raised=',raised,' result=',r,' expected=',expected,' overflow=',overflow);
      inc(failures);
    end;
end;

var
  q: qword;
  cn, cd, cr: currency;
  rawn: int64 absolute cn;
  rawd: int64 absolute cd;
  craised: boolean;
begin
  check('low div -1','d',low(int64),-1,0,true);
  check('low mod -1','m',low(int64),-1,0,true);
  check('(low+1) div -1','d',low(int64)+1,-1,high(int64),false);
  check('high div -1','d',high(int64),-1,-high(int64),false);
  check('-1 div -1','d',-1,-1,1,false);
  check('0 div -1','d',0,-1,0,false);
  check('low div 1','d',low(int64),1,low(int64),false);
  check('low div -2','d',low(int64),-2,int64(1) shl 62,false);
  check('low mod -2','m',low(int64),-2,0,false);
  check('(low+1) mod -1','m',low(int64)+1,-1,0,false);
  { operands whose bits are each other's complement but for the top bit }
  check('0 div high','d',0,high(int64),0,false);
  check('-1 div low','d',-1,low(int64),0,false);
  check('-1 mod low','m',-1,low(int64),-1,false);
  check('(high-1) div 1','d',high(int64)-1,1,high(int64)-1,false);
  { both operands at the limits }
  check('low div low','d',low(int64),low(int64),1,false);
  check('high div low','d',high(int64),low(int64),0,false);
  check('low div high','d',low(int64),high(int64),-1,false);
  { a literal -1: the division is a negation, which reports; the remainder is 0 }
  check('low div literal -1','l',low(int64),0,0,true);
  check('low mod literal -1','n',low(int64),0,0,false);
  { without overflow checking nothing is reported }
  check('low div -1 unchecked','u',low(int64),-1,low(int64),false);
  { a LongInt division is done in 64 bits }
  check('low(longint) div -1','w',low(longint),-1,2147483648,false);
  { a division a cast narrows to 32 bits }
  check('0 div -1 narrowed','c',0,-1,0,false);
  check('7 div -1 narrowed','c',7,-1,-7,false);
  check('low div -1, divisor known not zero','z',low(int64),-1,0,true);
  check('low div -3, divisor known not zero','z',low(int64),-3,3074457345618258602,false);
  { a Currency remainder whose operands' raw values are low(int64) and -1 }
  rawn:=low(int64);
  rawd:=-1;
  cr:=1;
  craised:=false;
  try
    cr:=mcur(cn,cd);
  except
    on EIntOverflow do
      craised:=true;
  end;
  if craised or (cr<>0) then
    begin
      writeln('FAIL currency mod: raised=',craised,' result=',cr);
      inc(failures);
    end;
  { an unsigned division has no such case }
  q:=du64(qword($8000000000000000),qword($FFFFFFFFFFFFFFFF));
  if q<>0 then
    begin
      writeln('FAIL unsigned $8000000000000000 div $FFFFFFFFFFFFFFFF: ',q);
      inc(failures);
    end;
  if failures<>0 then
    halt(1);
end.
