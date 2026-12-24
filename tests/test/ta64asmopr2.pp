{ %fail }
{ %cpu=aarch64 }
{ %opt=-s }
{ %scanmessages=7014,7049,7057,7067,7099,7143,7144,7147 }
{ operands the aarch64 assembler reader must refuse, because they would be
  written as others or cannot be written at all, and lines beside them that it
  must take }
program ta64asmopr2;

procedure P; assembler; nostackframe;
asm
  // the index of a reference
  ldr x0, [x1, x2, lsl #3]
  ldr x0, [x1, x2, lsl]                       // { @msg=7014 }
  ldr x0, [x1, x2, lsl #2]                    // { @msg=7014 }
  ldrh w0, [x1, w2, uxtw #2]                  // { @msg=7014 }
  ldr x0, [x1, x2, lsl #5]                    // { @msg=7014 }
  ld1 {v0.16b}, [x1], x2
  ld1 {v0.16b}, [x1], x32                     // { @msg=7014 }
  ld1 {v0.16b}, [x1],                         // { @msg=7014 }
  ldr x0, [x1, x32]                           // { @msg=7014 }
  ldr x0, [x1, ]                              // { @msg=7014 }
  ldr x0, [x1, x2, lsl #-1]                   // { @msg=7014 }

  // the offset does not fit
  ldr x0, [x1, #32760]
  ldr x0, [x1, #32768]                        // { @msg=7014 }

  // amounts of a shift
  add x0, x1, x2, lsl #63
  add x0, x1, x2, lsl #64                     // { @msg=7099 }
  add x0, x1, x2, lsl #257                    // { @msg=7099 }
  add x0, x1, x2, lsl #-1                     // { @msg=7099 }
  add x0, x1, x2, lsr                         // { @msg=7099 }
  movi v0.4s, #1, msl #24                     // { @msg=7099 }
  add x0, x1, w2, uxtw
  movi v0.4s, #1, lsl #8
  movi v0.4s, #1, lsl #7                      // { @msg=7099 }

  // register sets
  tbl v0.16b, {v31.16b-v2.16b}, v3.16b
  tbl v0.16b, {v2.16b-v1.16b}, v3.16b         // { @msg=7147 }
  ld1 {v28.16b-v31.16b, v0.16b}, [x0]         // { @msg=7147 }
  ld1 {v0.16b, v2.16b}, [x0]                  // { @msg=7144 }

  // arrangements
  pmull v0.1q, v1.1d, v2.1d
  faddp h0, v1.2h
  sdot v0.2s, v1.8b, v2.4b[1]
  ldr v0, [x1]                                // { @msg=7143 }

  // one operand between two commas
  fmov d0, #1.5
  fmov d0, #1.5 #2.5                          // { @msg=7049 }
  fmov d0, #1.5e+                             // { @msg=7067 }
  dmb ish sy                                  // { @msg=7049 }
  add x0, x1, w2, uxtw x3                     // { @msg=7049 }
  add x0, , x2                                // { @msg=7049 }
  add x0, x1,                                 // { @msg=7049 }

  // a branch goes to a label
  cbz x0, P
  cbz x0, [x1]                                // { @msg=7049 }
  bl [x1]                                     // { @msg=7049 }

  // refused by the assembler
  ldr #1.5, [x1]
  ldr v0.b, [x1]
  ldr v0.b[1], [x1]
end;

begin
end.
