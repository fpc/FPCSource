{ include/exclude with a variable element on small sets in registers: on
  8086 the shift count was not converted to the size of the set
  (internal error 200306031 at -O2 and higher) }
{$packset 1}
program tset21;

type
  ts1 = set of 0..7;
  ts2 = set of 0..15;
  tsb = set of 300..301;

procedure error(nr: longint);
  begin
    writeln('error ',nr);
    halt(1);
  end;

procedure p;
  var
    s1: ts1;
    s2: ts2;
    sb: tsb;
    i: longint;
    w: word;
  begin
    s1:=[1];
    i:=3;
    include(s1,i);
    w:=5;
    include(s1,w);
    if s1<>[1,3,5] then
      error(1);
    exclude(s1,i);
    if s1<>[1,5] then
      error(2);
    s2:=[1];
    i:=12;
    include(s2,i);
    if s2<>[1,12] then
      error(3);
    sb:=[301];
    i:=300;
    include(sb,i);
    if sb<>[300,301] then
      error(4);
    i:=301;
    exclude(sb,i);
    if sb<>[300] then
      error(5);
  end;

begin
  p;
  writeln('ok');
end.
