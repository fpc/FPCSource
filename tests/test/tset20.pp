{ set constructors and in/include/exclude with set bases >32767 and sets
  with more than 32768 elements, for 16 bit targets }
program tset20;

type
  tbig = set of 40000..40100;
  t64k = set of 0..65535;
  t15 = 0..15;
  ts8 = set of 8..15;
  t1k = set of 0..1000;

procedure error(nr: longint);
  begin
    writeln('error ',nr);
    halt(1);
  end;

var
  sb: tbig;
  s64: t64k;
  s8: ts8;
  s: t1k;
  w: word;
  x: t15;
  i: longint;
  b: byte;

begin
  { variable elements get the range of the context, also if it does not
    start at 0 }
  w:=40050;
  sb:=[w];
  if sb<>[40050] then
    error(1);
  w:=40100;
  sb:=sb+[w];
  if sb<>[40050,40100] then
    error(2);
  w:=40000;
  include(sb,w);
  exclude(sb,40050);
  if sb<>[40000,40100] then
    error(3);
  if not(40100 in sb) or (40050 in sb) then
    error(4);
  w:=40100;
  if not(w in sb) then
    error(5);

  { constant elements outside the context together with variable ones }
  i:=5;
  s:=[1000,i];
  if s<>[5,1000] then
    error(10);

  { set with more than 32768 elements }
  s64:=[];
  w:=40000;
  include(s64,w);
  w:=65535;
  include(s64,w);
  w:=32768;
  include(s64,w);
  if s64<>[32768,40000,65535] then
    error(20);
  w:=40000;
  exclude(s64,w);
  if s64<>[32768,65535] then
    error(21);
  w:=65535;
  if not(w in s64) then
    error(22);
  w:=40000;
  if w in s64 then
    error(23);

  { small set with a set base <>0 (with packset 1), left side in memory }
  s8:=[9,15];
  x:=9;
  if not(x in s8) then
    error(30);
  x:=10;
  if x in s8 then
    error(31);
  x:=3;
  if x in s8 then
    error(32);

  { left side in memory, range check before the bit test }
  b:=20;
  if b in s8 then
    error(40);
  b:=15;
  if not(b in s8) then
    error(41);

  writeln('ok');
end.
