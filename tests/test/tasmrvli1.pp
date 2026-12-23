{ %cpu=riscv64 }
{ constants in the inline assembler, at the limits of a longint and of an int64 }
program tasmrvli1;

const
  Mask = Int64($ffffffff);
  Lowest = Low(Int64);

type
  TValues = array[0..11] of Int64;

const
  Expected: TValues = ($7fffffff,Int64($80000000),-Int64($80000000),-Int64($80000001),
    Int64($ffffffff),Int64($100000000),Int64($123456789),High(Int64),
    -1,Int64($ffffffff),Low(Int64),-16);

procedure LoadValues(var v: TValues); assembler; nostackframe;
asm
  li a1, 0x7fffffff
  sd a1, 0(a0)
  li a1, 0x80000000
  sd a1, 8(a0)
  li a1, -0x80000000
  sd a1, 16(a0)
  li a1, -0x80000001
  sd a1, 24(a0)
  li a1, 0xffffffff
  sd a1, 32(a0)
  li a1, 0x100000000
  sd a1, 40(a0)
  li a1, 0x123456789
  sd a1, 48(a0)
  li a1, 0x7fffffffffffffff
  sd a1, 56(a0)
  li a1, 0xffffffffffffffff
  sd a1, 64(a0)
  li a1, Mask
  sd a1, 72(a0)
  li a1, Lowest
  sd a1, 80(a0)
  li a1, -1
  andi a1, a1, 0xfffffffffffffff0
  sd a1, 88(a0)
end;

{ the same in an assembler block of a Pascal routine }
function LoadMask: Int64;
var
  value: Int64;
begin
  asm
    li a1, Mask
    sd a1, value
  end ['a1'];
  LoadMask:=value;
end;

var
  v: TValues;
  i: longint;
  ok: boolean;
begin
  LoadValues(v);
  ok:=true;
  for i:=low(v) to high(v) do
    if v[i]<>Expected[i] then
      begin
        WriteLn('value ',i,': ',HexStr(v[i],16),' instead of ',HexStr(Expected[i],16));
        ok:=false;
      end;
  if LoadMask<>Mask then
    begin
      WriteLn('LoadMask: ',HexStr(LoadMask,16));
      ok:=false;
    end;
  if not ok then
    Halt(1);
  WriteLn('ok');
end.
