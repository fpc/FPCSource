{ %FAIL }
{ %CPU=i386,x86_64 }

{ there is no opmask register k8, it was treated as comment }

program tasm34d;

{$asmmode att}

procedure code; assembler; nostackframe;
  asm
    vaddps %zmm3,%zmm2,%zmm1{%k8}
  end;

begin
end.
