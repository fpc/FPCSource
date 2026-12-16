{ %FAIL }
{ %CPU=i386,x86_64 }

{ invalid broadcast factor, it was treated as comment }

program tasm33d;

{$asmmode intel}

procedure code; assembler; nostackframe;
  asm
    vaddps zmm1, zmm2, [eax]{1to64}
  end;

begin
end.
