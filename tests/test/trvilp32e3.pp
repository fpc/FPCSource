{ %cpu=riscv32 }
{ %opt=-CaILP32E }

{ The ilp32e ABI without a cpu type selects rv32ec, as ilp32f and ilp32d
  select a cpu type with the F and D extensions. }

unit trvilp32e3;

interface

{$ifndef CPURV32EC}
  {$error -CaILP32E without a cpu type must select rv32ec}
{$endif}

implementation

end.
