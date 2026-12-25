{ %fail }
{ %cpu=aarch64 }
{ %opt=-s }
{ %scanmessages=7021,7143 }
{ the lines whose arrangements or set registers the inline assembler refuses, and
  lines it must not refuse for them }
program ta64neonarr2;

procedure P; assembler; nostackframe;
asm
  // operands of different arrangements, the registers of a set share one
  xtn v0.8b, v1.8h
  tbl v0.8b, {v1.16b, v2}, v3.8b
  tbx v0.8b, {v1.16b, v2.8b}, v3.8b     // { @msg=7143 }

  // an arrangement on a scalar register is not taken for its vector register
  add v0.8h, d1.8h, v2.8h               // { @msg=7143 }
  ldr h0.4h, [x0]                       // { @msg=7143 }
  ldr d0.s, [x0]                        // { @msg=7143 }

  // the mnemonic names the arrangement
  ld1.4s {v0.4s}, [x0]
  ld1.4s {v0.2d}, [x0]                  // { @msg=7143 }
  st1.4s {v0.4s, v1.2d}, [x0]           // { @msg=7143 }

  // other registers in a set are not taken for the vector register of their number
  tbl v0.16b, {v1.16b, x2}, v3.16b      // { @msg=7021 }
  tbl v0.16b, {v1.16b-x2}, v3.16b       // { @msg=7021 }
  ld1 {x1, v2}, [x0]                    // { @msg=7021 }
  ld1 {d1, v2}, [x0]                    // { @msg=7021 }
end;

begin
end.
