{ %FAIL }
{ %CPU=i386,x86_64 }

{ broadcasting is not supported by VPABSB, this caused an internal error }

program tasm33a;

{$asmmode intel}

procedure code; assembler; nostackframe;
  asm
    vpabsb zmm1, [eax]{1to16}
  end;

begin
end.
