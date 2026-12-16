{ %FAIL }
{ %CPU=i386,x86_64 }

{ zeroing-masking without opmask cannot be encoded, it was silently ignored }

program tasm34b;

{$asmmode att}

procedure code; assembler; nostackframe;
  asm
    vaddps %zmm3,%zmm2,%zmm1{z}
  end;

begin
end.
