{ %norun }
{ %cpu=aarch64 }
{ %opt=-CpARMV8.1-A-LSE+AES+SHA2-SM4 }
{ -Cp: the name of a processor type can hold a "-", and each capability has the
  sign before its own name }
program tcpname1;

{$ifdef CPUAARCH64_HAS_LSE}
  {$fatal -LSE}
{$endif}
{$ifndef CPUAARCH64_HAS_AES}
  {$fatal +AES}
{$endif}
{$ifndef CPUAARCH64_HAS_SHA2}
  {$fatal +SHA2}
{$endif}
{$ifdef CPUAARCH64_HAS_SM4}
  {$fatal -SM4}
{$endif}

begin
end.
