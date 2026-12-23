{ %fail }
{ %cpu=riscv32,riscv64 }
{ %opt=-s }
{ %scanmessages=5004,7011,7014,7049 }
{ operands the RISC-V assembler reader must refuse, because they would be
  written as others or cannot be written at all, and lines beside them that it
  must take }
program tasmrvop2;

const
  Four = 4;

var
  Global, Other: longint;

procedure P; assembler; nostackframe;
asm
  // one operand between two commas
  add a0, a1, a2
  add a0, a1 a2                               // { @msg=7049 }
  add a0,, a1                                 // { @msg=7049 }
  add , a0, a1                                // { @msg=7049 }
  add a0, a1,                                 // { @msg=7049 }
  csrr a0, mstatus mie                        // { @msg=7049 }
  fcvt.w.s a0, fa0, rtz
  fcvt.w.s a0, fa0, rtz rne                   // { @msg=7049 }
  fcvt.w.s a0, fa0, away                      // { @msg=5004 }

  // a rounding mode is a rounding mode only in its place
  fadd.s fa0, fa1, fa2, rtz
  fadd.s fa0, fa1, rtz                        // { @msg=5004 }

  // a symbol and a register
  la a0, Global+4
  lw a0, %lo(Global)(a0)
  lw a0, Global(a0)                           // { @msg=7014 }
  lw a0, .Lhere+4(a0)                         // { @msg=7014 }
  lw a0, (4)(a0)
  lw a0, 4(,a0)                               // { @msg=7014 }
  lw a0, (4)(a0)(a1)                          // { @msg=7014 }
  lw a0, Four(a0)+4                           // { @msg=7014 }
  lw a0, 0(4)                                 // { @msg=7014 }
  la a0, Global(4)                            // { @msg=7014 }
  lw a0, longint(Global)(a0)                  // { @msg=7014 }

  // the difference of two symbols
  la a0, (Global-Other)                       // { @msg=7011 }

  // relocations
  auipc a0, %got_pcrel_hi(Global)
  addi a0, a0, %lo(Global)(4)                 // { @msg=7014 }
  lui a0, %highest(Global)                    // { @msg=7014 }

  // unknown names
  la a0, Unknown+4                            // { @msg=5004 }
  la a0, Unknown.field                        // { @msg=5004 }

  // the special values of fli
  fli.s fa0, min
  fli.d fa0, inf
  fli.d fa0, nan
  fli.d fa0, max                              // { @msg=5004 }
.Lhere:

  // the last line: the reader stops here
  lw a0, %lo((4)(a1))                         // { @msg=7014 }
end;

begin
  P;
end.
