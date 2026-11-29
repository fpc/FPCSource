{ %FAIL }
{ %CPU=i386,x86_64 }
{ %EXPECTMSGS=8007 }

{ embedded rounding is only possible with a register source operand; with a
  memory operand it must be rejected instead of being silently dropped }
program tb0347;

{$asmmode intel}

procedure p; assembler; nostackframe;
  asm
    vcvtpd2dq ymm1, zmmword ptr [eax], {rn-sae}
  end;

begin
end.
