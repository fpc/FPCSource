{ %FAIL }
{ %CPU=i386,x86_64 }

{ zeroing-masking without opmask cannot be encoded, it was silently ignored }

program tasm33c;

{$asmmode intel}

procedure code; assembler; nostackframe;
  asm
    vaddps zmm1 {z}, zmm2, zmm3
  end;

begin
end.
