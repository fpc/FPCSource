{ %cpu=i386,x86_64,arm,aarch64,riscv32,riscv64 }
{ or and xor inside parentheses in the constants of the inline assembler }
program tasmparen1;

{$if defined(cpui386) or defined(cpux86_64)}
  {$asmmode att}
{$endif}

{ 8 + 3 }
function GetOr: LongInt; assembler;
asm
{$if defined(cpui386) or defined(cpux86_64)}
  movl $8+(1|2), %eax
{$elseif defined(cpuarm)}
  mov r0, #8+(1|2)
{$elseif defined(cpuaarch64)}
  mov w0, #8+(1|2)
{$else}
  li a0, 8+(1|2)
{$endif}
end;

{ 4 * 4 }
function GetXor: LongInt; assembler;
asm
{$if defined(cpui386) or defined(cpux86_64)}
  movl $4*(6^2), %eax
{$elseif defined(cpuarm)}
  mov r0, #4*(6^2)
{$elseif defined(cpuaarch64)}
  mov w0, #4*(6^2)
{$else}
  li a0, 4*(6^2)
{$endif}
end;

{$if defined(cpui386) or defined(cpux86_64)}
{ 250 + 4 }
{$asmmode intel}
function GetIntel: LongInt; assembler;
asm
  mov eax, (255 and not (1 or 4)) + (6 xor 2)
end;
{$endif}

begin
  WriteLn(GetOr,' ',GetXor);
  if (GetOr<>11) or
     (GetXor<>16) then
    Halt(1);
{$if defined(cpui386) or defined(cpux86_64)}
  WriteLn(GetIntel);
  if GetIntel<>254 then
    Halt(2);
{$endif}
  WriteLn('ok');
end.
