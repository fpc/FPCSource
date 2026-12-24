{ %cpu=i386,arm,riscv32 }
{ %fail }
{ %opt=-s }
{ %scanmessages=7068 }
{ .quad must refuse a number with a fraction }
program tasmquad1;

{$ifdef cpui386}
{$asmmode att}
{$endif cpui386}

procedure P; assembler; nostackframe;
asm
  .quad 3
  .quad 0d3.0
  .quad 0d1.5                 // { @msg=7068 }
  .quad 2,-0d0.25             // { @msg=7068 }
  .double 0d1.5
end;

begin
end.
