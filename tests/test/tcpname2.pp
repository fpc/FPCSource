{ %norun }
{ %cpu=x86_64 }
{ %opt=-CpX86-64-V2-SSSE3+BMI1+BMI2-LZCNT }
{ -Cp: the name of a processor type can hold a "-", and each capability has the
  sign before its own name }
program tcpname2;

{$ifndef CPUX86_HAS_POPCNT}
  {$fatal X86-64-V2 has POPCNT}
{$endif}
{$ifdef CPUX86_HAS_SSSE3}
  {$fatal -SSSE3}
{$endif}
{$ifndef CPUX86_HAS_BMI1}
  {$fatal +BMI1}
{$endif}
{$ifndef CPUX86_HAS_BMI2}
  {$fatal +BMI2}
{$endif}
{$ifdef CPUX86_HAS_LZCNT}
  {$fatal -LZCNT}
{$endif}

begin
end.
