{ %fail }
{ %cpu=arm }
{ %opt=-CpARMV7A -CfVFPV3 -CIthumb }
{ %scanmessages=8007 }
{ Thumb-2 instructions with an operand missing, or one of another kind }
program tarmasmregs3;

{$asmmode unified}

var
  V: LongInt;

{ inline: the code generator goes through a copy of the instructions }
procedure P; assembler; nostackframe; inline;
asm
  mul r0, r1, r2
  mul r0, r1, #4                              // { @msg=8007 }
  mla r0, r1, r2                              // { @msg=8007 }
  add r0, r1, s1                              // { @msg=8007 }
  ldr r4, [r1]
  ldr r4                                      // { @msg=8007 }
  strh r4                                     // { @msg=8007 }
  cbz                                         // { @msg=8007 }
  add r0, V, sp                               // { @msg=8007 }
  stmdb sp!, {r4}
  stmdb sp!, #4                               // { @msg=8007 }
  ldmia sp!, #4                               // { @msg=8007 }
  it eq
  moveq r0, r1
  it                                          // { @msg=8007 }
end;

begin
end.
