{ in with left operands which do not fit into the size used by the code generator
  (16 bit on i8086) or which are signed while the set has elements >32767:
  the left operand must not alias set elements }
program tset23;

type
  tbig = set of 0..65535;
  thigh = set of 40000..40100;
  tbase = set of 1000..1100;
  tsmall = set of 0..15;

procedure error(nr: longint);
  begin
    writeln('error ',nr);
    halt(1);
  end;

var
  calls: longint;

function f(l: longint): longint;
  begin
    inc(calls);
    f:=l;
  end;

var
  big: tbig;
  high: thigh;
  base: tbase;
  small: tsmall;
  bytes: set of byte;
  l: longint;
  c: cardinal;
  si: smallint;
  sh: shortint;

begin
  big:=[3,32767,32768,40000,65535];
  high:=[40000,40100];
  base:=[1000,1050,1100];
  small:=[3,15];
  bytes:=[3,255];

  { longint left operand }
  l:=65536+3;
  if l in big then
    error(1);
  if l in bytes then
    error(2);
  if l in small then
    error(3);
  if l in [3,15] then
    error(4);
  if l in [1,3,5,7,9,11,13] then
    error(5);
  l:=65536+1050;
  if l in base then
    error(6);
  if l in [1000,1050,1100] then
    error(7);
  l:=-65536+3;
  if l in big then
    error(8);
  if l in bytes then
    error(9);
  if l in small then
    error(10);
  l:=-1;
  if l in big then
    error(11);
  l:=65535;
  if not(l in big) then
    error(12);
  l:=40100;
  if not(l in high) then
    error(13);
  l:=3;
  if not(l in big) or not(l in bytes) or not(l in small) or not(l in [3,15]) then
    error(14);

  { cardinal left operand }
  c:=65536+3;
  if c in big then
    error(20);
  if c in bytes then
    error(21);
  if c in [3,15] then
    error(22);
  c:=$ffffffff;
  if c in big then
    error(23);
  c:=32768;
  if not(c in big) then
    error(24);

  { signed 16 bit left operand, sets with elements >32767 }
  si:=-1;
  if si in big then
    error(30);
  si:=-32768;
  if si in big then
    error(31);
  si:=smallint(40000);
  if si in high then
    error(32);
  if si in [40000,40100] then
    error(33);
  si:=3;
  if not(si in big) then
    error(34);
  si:=32767;
  if not(si in big) then
    error(35);
  sh:=-1;
  if sh in big then
    error(36);

  { the left operand is evaluated only once }
  calls:=0;
  if f(65536+3) in big then
    error(40);
  if not(f(40000) in big) then
    error(41);
  if f(65536+1050) in base then
    error(42);
  if calls<>3 then
    error(43);

  writeln('ok');
end.
