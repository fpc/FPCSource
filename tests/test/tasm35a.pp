{ %FAIL }
{ %CPU=i386,x86_64 }

{ the forms of inc have memory operands of different sizes, so the size of
  the memory operand cannot be taken from the instruction (see tasm35.pp) }

program tasm35a;

{$mode objfpc}

{$asmmode intel}
procedure code; assembler; nostackframe;
  asm
{$ifdef CPUX86_64}
    inc [rax]
{$else CPUX86_64}
    inc [eax]
{$endif CPUX86_64}
  end;

begin
end.
