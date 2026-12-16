{ %skiptarget=qnx,wdosx,palmos,macosclassic,embedded,zxspectrum,msxdos,amstradcpc,ps1 }
{ an element of a variant array of varBoolean is a WordBool, two bytes, as in an
  OLE safe array: also where the run time library has its own safe arrays }
{$mode objfpc}{$H+}
uses
  variants;

procedure Check(row: longint; ok: boolean);
begin
  if not ok then
    begin
      writeln('row ',row,' failed');
      halt(row);
    end;
end;

var
  v: variant;
  p: PWordBool;
  i: longint;
begin
  v:=VarArrayCreate([0,3],varBoolean);
  Check(1,TVarData(v).VArray^.ElementSize=SizeOf(WordBool));
  for i:=0 to 3 do
    v[i]:=odd(i);
  for i:=0 to 3 do
    Check(2,v[i]=odd(i));
  { as a block of memory }
  p:=VarArrayLock(v);
  for i:=0 to 3 do
    Check(3,p[i]=odd(i));
  p[0]:=true;
  p[3]:=false;
  VarArrayUnlock(v);
  Check(4,v[0]=true);
  Check(5,v[1]=true);
  Check(6,v[2]=false);
  Check(7,v[3]=false);
  writeln('ok');
end.