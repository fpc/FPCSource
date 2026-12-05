{ %skiptarget=qnx,wdosx,palmos,macosclassic,embedded,zxspectrum,msxdos,amstradcpc,ps1 }
{ VarArrayRedim resizes the last dimension of a Variant array from that
  dimension's own low bound, whatever the low bounds of the others.  The
  arrays have one element in each other dimension, so where the elements sit
  does not change when the last dimension is resized }
program tvarredimbound;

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
  j: longint;
begin
  { the first dimension starts above the last one }
  a:=VarArrayCreate([1,1,0,2],varInteger);
  for j:=0 to 2 do
    a[1,j]:=10+j;
  VarArrayRedim(a,3);
  Check(VarArrayLowBound(a,1),1,1);
  Check(VarArrayHighBound(a,1),1,2);
  Check(VarArrayLowBound(a,2),0,3);
  Check(VarArrayHighBound(a,2),3,4);
  for j:=0 to 2 do
    Check(a[1,j],10+j,5);

  { the last dimension starts above the first one }
  a:=VarArrayCreate([0,0,5,7],varInteger);
  for j:=5 to 7 do
    a[0,j]:=j;
  VarArrayRedim(a,8);
  Check(VarArrayLowBound(a,2),5,6);
  Check(VarArrayHighBound(a,2),8,7);
  for j:=5 to 7 do
    Check(a[0,j],j,8);

  { three dimensions }
  a:=VarArrayCreate([2,2,1,1,0,1],varInteger);
  for j:=0 to 1 do
    a[2,1,j]:=j+1;
  VarArrayRedim(a,2);
  Check(VarArrayLowBound(a,1),2,9);
  Check(VarArrayLowBound(a,2),1,10);
  Check(VarArrayLowBound(a,3),0,11);
  Check(VarArrayHighBound(a,3),2,12);
  for j:=0 to 1 do
    Check(a[2,1,j],j+1,13);

  { shrinking, below the first dimension's low bound }
  a:=VarArrayCreate([5,5,0,2],varInteger);
  for j:=0 to 2 do
    a[5,j]:=j+1;
  VarArrayRedim(a,1);
  Check(VarArrayLowBound(a,2),0,14);
  Check(VarArrayHighBound(a,2),1,15);
  for j:=0 to 1 do
    Check(a[5,j],j+1,16);
  writeln('ok');
end.
