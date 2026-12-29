{ %cpu=riscv32 }
{ %opt=-Cprv32ec -CaILP32 }
{ %fail }
{ %EXPECTMSGS=11075 }

{ The ilp32 ABI passes arguments in x16 and x17, which a cpu with 16
  registers does not have: it is refused for rv32ec. }

program trvilp32e1;

begin
end.
