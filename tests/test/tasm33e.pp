{ %FAIL }
{ %CPU=i386,x86_64 }

{ k0 cannot be used as opmask, it was treated as comment }

program tasm33e;

{$asmmode intel}

procedure code; assembler; nostackframe;
  asm
    vaddps zmm1 {k0}, zmm2, zmm3
  end;

begin
end.
