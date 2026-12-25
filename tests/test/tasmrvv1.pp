{ %cpu=riscv64 }
{ %target=linux }
{ An assembler block uses the vector and the bit manipulation instructions
  although the processor type of the program has neither. A routine is called
  only where the kernel reports its extension. }
program tasmrvv1;

{$mode objfpc}

uses
  Linux;

const
  Count = 100;

type
  TBytes100 = array[0..Count - 1] of Byte;

var
  Errors: LongInt = 0;

procedure CopyBytes(aDest, aSource: Pointer; aCount: PtrInt); assembler; nostackframe;
asm
.Lnext:
  vsetvli t0, a2, e8, m1, ta, ma
  vle8.v v0, (a1)
  vse8.v v0, (a0)
  add a0, a0, t0
  add a1, a1, t0
  sub a2, a2, t0
  bnez a2, .Lnext
end;

{ adds 1 to every byte below aLimit }
procedure AddWhereBelow(aDest: Pointer; aCount: PtrInt; aLimit: LongInt); assembler; nostackframe;
asm
.Lnext:
  vsetvli t0, a1, e8, m2, ta, mu
  vle8.v v8, (a0)
  vmsltu.vx v0, v8, a2
  vadd.vi v8, v8, 1, v0.t
  vse8.v v8, (a0)
  add a0, a0, t0
  sub a1, a1, t0
  bnez a1, .Lnext
end;

{ the length is a constant, bytes are widened to 32 bits }
function SumOfFour(aSource: Pointer): LongInt; assembler; nostackframe;
asm
  vsetivli zero, 4, e32, m1, ta, ma
  vle8.v v1, (a0)
  vzext.vf4 v2, v1
  vmv.s.x v3, zero
  vredsum.vs v3, v2, v3
  vmv.x.s a0, v3
end;

{ a block inside a routine, with a list of the registers it changes }
function SumInBlock(aSource: Pointer): LongInt;
var
  lSource: Pointer;
  lSum: LongInt;
begin
  lSource := aSource;
  asm
    ld a1, lSource
    vsetivli zero, 4, e8, m1, ta, ma
    vle8.v v1, (a1)
    vmv.s.x v3, zero
    vredsum.vs v3, v1, v3
    vmv.x.s a2, v3
    sw a2, lSum
  end ['a1', 'a2', 'v1', 'v3'];
  Result := lSum;
end;

function ReverseBits(aValue: QWord): QWord; assembler; nostackframe;
asm
  vsetivli zero, 1, e64, m1, ta, ma
  vmv.s.x v1, a0
  vbrev.v v1, v1
  vmv.x.s a0, v1
end;

function AndNot(aA, aB: QWord): QWord; assembler; nostackframe;
asm
  andn a0, a0, a1
end;

function LeadingZeros(aValue: QWord): LongInt; assembler; nostackframe;
asm
  clz a0, a0
end;

procedure Check(aOk: Boolean; const aName: string);
begin
  if not aOk then
  begin
    writeln('wrong: ', aName);
    Inc(Errors);
  end;
end;

var
  Probe: triscv_hwprobe;
  Source, Dest: TBytes100;
  i: LongInt;
  Ok: Boolean;
begin
  Probe.Key := RISCV_HWPROBE_KEY_IMA_EXT_0;
  Probe.Value := 0;
  if riscv_hwprobe(@Probe, 1, 0, nil, 0) <> 0 then
    Probe.Value := 0;

  for i := 0 to Count - 1 do
    Source[i] := i * 2;
  if Probe.Value and RISCV_HWPROBE_IMA_V <> 0 then
  begin
    FillChar(Dest, SizeOf(Dest), 0);
    CopyBytes(@Dest, @Source, Count);
    Check(CompareByte(Dest, Source, Count) = 0, 'copy');
    AddWhereBelow(@Dest, Count, 80);
    Ok := True;
    for i := 0 to Count - 1 do
      if Dest[i] <> Source[i] + Ord(Source[i] < 80) then
        Ok := False;
    Check(Ok, 'masked add');
    Check(SumOfFour(@Source) = 0 + 2 + 4 + 6, 'widened sum');
    Check(SumInBlock(@Source) = 0 + 2 + 4 + 6, 'sum in a block');
  end
  else
    writeln('no V');
  if Probe.Value and (RISCV_HWPROBE_IMA_V or RISCV_HWPROBE_EXT_ZVBB) = (RISCV_HWPROBE_IMA_V or RISCV_HWPROBE_EXT_ZVBB) then
    Check(ReverseBits(1) = QWord(1) shl 63, 'vbrev.v')
  else
    writeln('no Zvbb');
  if Probe.Value and RISCV_HWPROBE_EXT_ZBB <> 0 then
  begin
    Check(AndNot($FF, $0F) = $F0, 'andn');
    Check(LeadingZeros(1) = 63, 'clz');
  end
  else
    writeln('no Zbb');
  if Errors <> 0 then
    Halt(1);
  writeln('ok');
end.