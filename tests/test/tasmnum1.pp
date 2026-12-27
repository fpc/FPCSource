{ %fail }
{ %cpu=i8086,i386,x86_64,avr,arm,aarch64,riscv32,riscv64,mips,mipsel,powerpc,powerpc64,sparc,sparc64,loongarch64,xtensa }
{ %scanmessages=7026 }
{ two values without an operator between them: 1 2 was read as 12 }
program tasmnum1;

{$if defined(cpui8086) or defined(cpui386) or defined(cpux86_64)}
{$asmmode att}
{$endif}

const
  Two = 2;
  MinusTwo = -2;

procedure P; assembler;
asm
  .long 1 2                          // { @msg=7026 }
  .long 1 Two                        // { @msg=7026 }
  .long 1 MinusTwo                   // { @msg=7026 }
  .long (1) 2                        // { @msg=7026 }
  .long 1 (2)                        // { @msg=7026 }
  .long 1 (2 *)                      // { @msg=7026 }
  .long 1, 2
  .long 1 - MinusTwo
  .long -(1 + 2) * Two - (1)
end;

begin
end.
