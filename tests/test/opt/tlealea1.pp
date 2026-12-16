{ %OPT=-O2 }
{ the x86 peephole optimizer merged
    lea (reg3,reg4),reg1
    lea (reg1,reg1),reg2
  into wrong code if reg1 is still used afterwards }
{$mode objfpc}
type
  tbits = class
    function getbit : longint;
  end;

function tbits.getbit : longint;
  begin
    result:=1;
  end;

function getvalue(b : tbits) : longint;
  begin
    result:=0;
    result:=result+result+b.getbit;
    result:=result+result+b.getbit;
    result:=result+result+b.getbit;
    result:=result+result+b.getbit;
  end;

var
  b : tbits;
begin
  b:=tbits.create;
  if getvalue(b)<>15 then
    halt(1);
  b.free;
  writeln('ok');
end.
