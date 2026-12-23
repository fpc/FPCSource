{ %cpu=i386,x86_64,arm,aarch64,riscv32,riscv64 }
{ octal numbers in the GNU style of the inline assembler }
program tasmoctal1;

{$if defined(cpui386) or defined(cpux86_64)}
  {$asmmode att}
{$endif}

function Get010: LongInt; assembler;
asm
{$if defined(cpui386) or defined(cpux86_64)}
  movl $010, %eax
{$elseif defined(cpuarm)}
  mov r0, #010
{$elseif defined(cpuaarch64)}
  mov w0, #010
{$else}
  li a0, 010
{$endif}
end;

function Get0377: LongInt; assembler;
asm
{$if defined(cpui386) or defined(cpux86_64)}
  movl $0377, %eax
{$elseif defined(cpuarm)}
  mov r0, #0377
{$elseif defined(cpuaarch64)}
  mov w0, #0377
{$else}
  li a0, 0377
{$endif}
end;

{ 7 + 8 + 0 + 16 }
function GetSum: LongInt; assembler;
asm
{$if defined(cpui386) or defined(cpux86_64)}
  movl $07+0010+0+0x10, %eax
{$elseif defined(cpuarm)}
  mov r0, #07+0010+0+0x10
{$elseif defined(cpuaarch64)}
  mov w0, #07+0010+0+0x10
{$else}
  li a0, 07+0010+0+0x10
{$endif}
end;

begin
  if (Get010<>8) or
     (Get0377<>255) or
     (GetSum<>31) then
    begin
      WriteLn(Get010,' ',Get0377,' ',GetSum);
      Halt(1);
    end;
  WriteLn('ok');
end.
