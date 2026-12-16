{ %FAIL }
{ %CPU=i386,x86_64 }

{ VBMACOR16X16X16 does not support opmasks, in AT&T syntax the opmask was treated
  as comment }

program tasm34a;

{$asmmode att}

procedure code; assembler; nostackframe;
  asm
    vbmacor16x16x16 %ymm3,%ymm2,%ymm1{%k1}
  end;

begin
end.
