{ %norun }
{ %cpu=i386 }
{ %opt=-CpSKYLAKE-X-BMI2 }
{ -Cp: the name of a processor type can hold a "-", and each capability has the
  sign before its own name }
program tcpname3;

{$ifndef CPUX86_HAS_BMI1}
  {$fatal SKYLAKE-X has BMI1}
{$endif}
{$ifdef CPUX86_HAS_BMI2}
  {$fatal -BMI2}
{$endif}

begin
end.
