{ %cpu=riscv32,riscv64 }
{ %fail }
{ %opt=-s }
{ %scanmessages=7049,7067 }
{ fli is the only instruction that takes a real number, and nothing follows it }
program tasmrvfli2;

procedure P; assembler; nostackframe;
asm
  fli.s fa0,0.5
  fli.s fa0,0.5 1             // { @msg=7049 }
  fli.s fa0,0.5+0.5           // { @msg=7049 }
  fli.s fa0,1.5e+0
  fli.s fa0,1.5e+             // { @msg=7067 }
  fli.s fa0,1.5e              // { @msg=7067 }
  fli.s fa0,-fa1              // { @msg=7049 }
  fli.s fa0,-                 // { @msg=7049 }
  fli.s 0.5,fa0               // { @msg=7049 }
  li a0,1.5                   // { @msg=7049 }
  lw a0,0.5(a1)               // { @msg=7049 }
end;

begin
end.
