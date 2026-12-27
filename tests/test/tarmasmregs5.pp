{ %cpu=arm }
{ %target=embedded,freertos }
{ %norun }
{ %opt=-CpARMV6M -Cn -s }
{ floating point instructions behind .code 32 in a program for Thumb-1 }
program tarmasmregs5;

{$asmmode unified}

procedure P; assembler; nostackframe;
asm
  muls r0, r1, r0
  .code 32
  vadd.f32 s1, s2, s3
  vmov s3, r0
  .code 16
  bx lr
end;

begin
end.
