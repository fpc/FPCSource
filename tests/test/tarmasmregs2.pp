{ %fail }
{ %cpu=arm }
{ %opt=-CpARMV7A -CfVFPV3 }
{ %scanmessages=8007 }
{ instructions with an operand missing, or one of another kind }
program tarmasmregs2;

{$asmmode unified}

procedure P; assembler; nostackframe;
asm
  mul r0, r1, r2
  mul r0, #4                                  // { @msg=8007 }
  mla r0, r1, r2                              // { @msg=8007 }
  umull r0, r1, r2                            // { @msg=8007 }
  ldr r4, [r1]
  ldr r4                                      // { @msg=8007 }
  strh r4                                     // { @msg=8007 }
  ldr                                         // { @msg=8007 }
  adds                                        // { @msg=8007 }
  neg r0, r1
  neg                                         // { @msg=8007 }
  ldmia r0, {r4}
  ldmia #4                                    // { @msg=8007 }
  add r0, r1, r2
  add r0, r1,                                 // { @msg=8007 }
  add r0,, r1                                 // { @msg=8007 }
  add , r0, r1                                // { @msg=8007 }
  mov r0, r1, lsl #2
  mov r0, r1, lsl r2
  cmp r0, r1, lsl r2
  ldrbt r4, [r1], #4
  ldrbt r4, #4                                // { @msg=8007 }
  strbt r4, #4                                // { @msg=8007 }
  ldrsb r4, r1, r2                            // { @msg=8007 }
  ldr r0, [r1, #4]!
  ldr r0, [r1, r2]
  svc #0
  svc r0                                      // { @msg=8007 }
end;

begin
end.
