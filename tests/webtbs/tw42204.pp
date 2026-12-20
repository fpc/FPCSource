{ %OPT=-O1 }
{ tests the avr AddAdc2Add and SubSbc2Sub peephole optimizations }
program tw42204;

function Test(x: UInt32): UInt32; noinline;
  begin
    Test:=(x shr 1)+$00010000;
  end;


function Test16(x: UInt16): UInt16; noinline;
  begin
    Test16:=(x shr 1)+$0100;
  end;


function TestSub(x: UInt32): UInt32; noinline;
  begin
    TestSub:=(x shr 1)-$00010000;
  end;


var
  i: UInt32;
begin
  if Test(3)<>$00010001 then
    halt(1);
  for i:=0 to 1000 do
    begin
      if Test(i)<>(i div 2)+65536 then
        halt(2);
      if Test16(i)<>(i div 2)+256 then
        halt(3);
      if TestSub(i+$20000)<>(i+$20000) div 2-65536 then
        halt(4);
    end;
  writeln('ok');
end.
