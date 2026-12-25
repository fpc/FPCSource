{ %cpu=arm }
{ %target=embedded,freertos }
{ %norun }
{ %opt=-CpARMV6M -Cn }
{ the instructions of Thumb-1 that reverse bytes, which the compiler does not
  generate itself }
program tarmasmspill2;

{$asmmode unified}

function Swap32(Value: LongInt): LongInt; assembler; nostackframe;
asm
  rev r0, r0
end;

function Swap16(Value: LongInt): LongInt;
begin
  asm
    ldr r0, Value
    rev16 r1, r0
    revsh r1, r1
    str r1, Value
  end ['r0','r1'];
  Swap16 := Value;
end;

begin
end.
