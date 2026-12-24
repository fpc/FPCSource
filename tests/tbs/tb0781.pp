{ %OPT=-O1 }
{ tests that removing a redundant load keeps the register allocation
  information correct, the bug shows up only with -O1 }
{$mode objfpc}
{$Q-}
{$R-}

type
  tqwordarray = array[0..7] of qword;

procedure check(b: boolean; code: longint);
  begin
    if not b then
      begin
        writeln('error ',code);
        halt(code);
      end;
  end;

function getbits(data: pqword; index, bits: qword): qword;
  begin
    index:=index*bits;
    data:=data+index div 64;
    index:=index mod 64;
    result:=data^ shr index;
  end;

procedure setbits(data: pqword; index, bits, value: qword);
  begin
    index:=index*bits;
    data:=data+index div 64;
    index:=index mod 64;
    data^:=data^ or (value shl index);
  end;

var
  a: tqwordarray;
  i: longint;
begin
  for i:=0 to high(a) do
    a[i]:=i*1000;
  for i:=0 to high(a) do
    check(getbits(@a[0],i,64)=qword(i)*1000,1+i);
  for i:=0 to high(a) do
    a[i]:=0;
  for i:=0 to 15 do
    setbits(@a[0],i,32,i+1);
  for i:=0 to high(a) do
    check(a[i]=(qword(2*i+2) shl 32) or qword(2*i+1),11+i);
  writeln('ok');
end.
