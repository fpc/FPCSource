{ %FAIL }
{ %CPU=i386,x86_64 }

{ invalid broadcast factor, it was treated as comment }

program tasm34c;

{$asmmode att}

procedure code; assembler; nostackframe;
  asm
    vaddps (%eax){1to3},%zmm2,%zmm1
  end;

begin
end.
