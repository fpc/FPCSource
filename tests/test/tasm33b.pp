{ %FAIL }
{ %CPU=i386,x86_64 }

{ VBMACOR16X16X16 does not support opmasks, the opmask was ignored silently }

program tasm33b;

{$asmmode intel}

procedure code; assembler; nostackframe;
  asm
    vbmacor16x16x16 ymm1 {k1}, ymm2, ymm3
  end;

begin
end.
