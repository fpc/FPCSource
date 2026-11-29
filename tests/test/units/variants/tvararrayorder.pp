{ %skiptarget=qnx,wdosx,palmos,macosclassic,embedded,zxspectrum,msxdos,amstradcpc,ps1 }
{ A Variant array of several dimensions keeps every element apart, stores
  them with the first index varying fastest (as an OLE safe array and
  Delphi do), and keeps them where they are when its last dimension is
  grown by VarArrayRedim }
program tvararrayorder;

{$mode objfpc}

uses
  variants;

procedure Check(got, expected, code: longint);
begin
  if got<>expected then
    begin
      writeln('error ',code,': ',got,', expected ',expected);
      halt(code);
    end;
end;

var
  a: variant;
  i, j, k, n: longint;
  p: psmallint;
begin
  { distinct indices name distinct elements }
  a:=VarArrayCreate([0,2,0,2,0,2],varInteger);
  for i:=0 to 2 do
    for j:=0 to 2 do
      for k:=0 to 2 do
        a[i,j,k]:=i*100+j*10+k;
  for i:=0 to 2 do
    for j:=0 to 2 do
      for k:=0 to 2 do
        Check(a[i,j,k],i*100+j*10+k,1);

  { the same with dimensions that do not start at 0 }
  a:=VarArrayCreate([1,2,3,5,-1,0],varInteger);
  for i:=1 to 2 do
    for j:=3 to 5 do
      for k:=-1 to 0 do
        a[i,j,k]:=i*100+j*10+k;
  for i:=1 to 2 do
    for j:=3 to 5 do
      for k:=-1 to 0 do
        Check(a[i,j,k],i*100+j*10+k,6);

  { the memory order: the first index varies fastest (SmallInt elements,
    two bytes on every target) }
  a:=VarArrayCreate([0,1,0,2],varSmallInt);
  for i:=0 to 1 do
    for j:=0 to 2 do
      a[i,j]:=i*10+j;
  p:=VarArrayLock(a);
  for n:=0 to 5 do
    Check(p[n],(n mod 2)*10+(n div 2),2);
  VarArrayUnlock(a);

  a:=VarArrayCreate([0,1,0,2,0,3],varSmallInt);
  for i:=0 to 1 do
    for j:=0 to 2 do
      for k:=0 to 3 do
        a[i,j,k]:=i*100+j*10+k;
  p:=VarArrayLock(a);
  for n:=0 to 23 do
    Check(p[n],(n mod 2)*100+((n div 2) mod 3)*10+(n div 6),3);
  VarArrayUnlock(a);

  { growing the last dimension keeps the elements }
  a:=VarArrayCreate([0,1,0,2],varInteger);
  for i:=0 to 1 do
    for j:=0 to 2 do
      a[i,j]:=i*10+j;
  VarArrayRedim(a,3);
  for i:=0 to 1 do
    for j:=0 to 2 do
      Check(a[i,j],i*10+j,4);

  { 2x2x2: its elements are distinct before the growth on every layout }
  a:=VarArrayCreate([0,1,0,1,0,1],varInteger);
  for i:=0 to 1 do
    for j:=0 to 1 do
      for k:=0 to 1 do
        a[i,j,k]:=i*100+j*10+k;
  VarArrayRedim(a,2);
  for i:=0 to 1 do
    for j:=0 to 1 do
      for k:=0 to 1 do
        Check(a[i,j,k],i*100+j*10+k,5);
  writeln('ok');
end.
