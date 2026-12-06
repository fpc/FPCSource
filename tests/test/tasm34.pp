{ %CPU=i386,x86_64 }

{ Checks the AVX-512 operand extensions (opmask, zeroing, broadcast, sae and
  rounding control) in AT&T syntax inline assembler, they were treated as comment
  before. The expected bytes were generated with GNU as. The instructions are only
  assembled, never executed. }

program tasm34;

{$mode objfpc}
{$asmmode att}

procedure code_common; assembler; nostackframe;
  asm
{$ifdef CPUX86_64}
    vaddps %zmm3,%zmm2,%zmm1{%k1}
    vaddps %zmm3,%zmm2,%zmm1{%k2}{z}
    vaddps %zmm3,%zmm2,%zmm1 {%k3} {z}
    vaddps %ymm3,%ymm2,%ymm1{%K4}{Z}
    vaddps (%rax){1to16},%zmm2,%zmm1
    vaddpd (%rax){1to8},%zmm2,%zmm1{%k1}{z}
    vaddps 64(%rax){1to16},%zmm2,%zmm1
    vaddps -512(%rax){1to16},%zmm2,%zmm1
    vaddps (%rax){1to4},%xmm2,%xmm1{%k5}
    vaddps {rn-sae},%zmm3,%zmm2,%zmm1
    vaddps {rd-sae},%zmm3,%zmm2,%zmm1
    vaddps {ru-sae},%zmm3,%zmm2,%zmm1
    vaddps {rz-sae},%zmm3,%zmm2,%zmm1{%k7}
    vcmpps $1,{sae},%zmm3,%zmm2,%k1
    vcmpps $1,%zmm3,%zmm2,%k1{%k2}
    vmovups %zmm1,(%rax){%k1}
    vmovups (%rax),%zmm1{%k1}{z}
    vbitrevb 128(%rax),%zmm1{%k6}{z}
    vaddps %zmm3,%zmm2,%zmm1 { comment }
    vaddps %zmm3,%zmm2,%zmm1 {save}
    vaddps %zmm3,%zmm2,%zmm1{%k1} {zero}
    addl %eax,%ebx {z}
    movl %eax,%ebx {%k1}
{$else CPUX86_64}
    vaddps %zmm3,%zmm2,%zmm1{%k1}
    vaddps %zmm3,%zmm2,%zmm1{%k2}{z}
    vaddps %zmm3,%zmm2,%zmm1 {%k3} {z}
    vaddps %ymm3,%ymm2,%ymm1{%K4}{Z}
    vaddps (%eax){1to16},%zmm2,%zmm1
    vaddpd (%eax){1to8},%zmm2,%zmm1{%k1}{z}
    vaddps 64(%eax){1to16},%zmm2,%zmm1
    vaddps -512(%eax){1to16},%zmm2,%zmm1
    vaddps (%eax){1to4},%xmm2,%xmm1{%k5}
    vaddps {rn-sae},%zmm3,%zmm2,%zmm1
    vaddps {rd-sae},%zmm3,%zmm2,%zmm1
    vaddps {ru-sae},%zmm3,%zmm2,%zmm1
    vaddps {rz-sae},%zmm3,%zmm2,%zmm1{%k7}
    vcmpps $1,{sae},%zmm3,%zmm2,%k1
    vcmpps $1,%zmm3,%zmm2,%k1{%k2}
    vmovups %zmm1,(%eax){%k1}
    vmovups (%eax),%zmm1{%k1}{z}
    vbitrevb 128(%eax),%zmm1{%k6}{z}
    vaddps %zmm3,%zmm2,%zmm1 { comment }
    vaddps %zmm3,%zmm2,%zmm1 {save}
    vaddps %zmm3,%zmm2,%zmm1{%k1} {zero}
    addl %eax,%ebx {z}
    movl %eax,%ebx {%k1}
{$endif CPUX86_64}
  end;

const
  code_common_expected : array[0..134] of byte = (
    $62,$F1,$6C,$49,$58,$CB,                   // vaddps %zmm3,%zmm2,%zmm1{%k1}
    $62,$F1,$6C,$CA,$58,$CB,                   // vaddps %zmm3,%zmm2,%zmm1{%k2}{z}
    $62,$F1,$6C,$CB,$58,$CB,                   // vaddps %zmm3,%zmm2,%zmm1{%k3}{z}
    $62,$F1,$6C,$AC,$58,$CB,                   // vaddps %ymm3,%ymm2,%ymm1{%k4}{z}
    $62,$F1,$6C,$58,$58,$08,                   // vaddps (%rax){1to16},%zmm2,%zmm1
    $62,$F1,$ED,$D9,$58,$08,                   // vaddpd (%rax){1to8},%zmm2,%zmm1{%k1}{z}
    $62,$F1,$6C,$58,$58,$48,$10,               // vaddps 64(%rax){1to16},%zmm2,%zmm1
    $62,$F1,$6C,$58,$58,$48,$80,               // vaddps -512(%rax){1to16},%zmm2,%zmm1
    $62,$F1,$6C,$1D,$58,$08,                   // vaddps (%rax){1to4},%xmm2,%xmm1{%k5}
    $62,$F1,$6C,$18,$58,$CB,                   // vaddps {rn-sae},%zmm3,%zmm2,%zmm1
    $62,$F1,$6C,$38,$58,$CB,                   // vaddps {rd-sae},%zmm3,%zmm2,%zmm1
    $62,$F1,$6C,$58,$58,$CB,                   // vaddps {ru-sae},%zmm3,%zmm2,%zmm1
    $62,$F1,$6C,$7F,$58,$CB,                   // vaddps {rz-sae},%zmm3,%zmm2,%zmm1{%k7}
    $62,$F1,$6C,$58,$C2,$CB,$01,               // vcmpps $1,{sae},%zmm3,%zmm2,%k1 (EVEX.L'L=512, GNU as uses 0, both are ignored)
    $62,$F1,$6C,$4A,$C2,$CB,$01,               // vcmpps $1,%zmm3,%zmm2,%k1{%k2}
    $62,$F1,$7C,$49,$11,$08,                   // vmovups %zmm1,(%rax){%k1}
    $62,$F1,$7C,$C9,$10,$08,                   // vmovups (%rax),%zmm1{%k1}{z}
    $62,$F6,$7C,$CE,$81,$48,$02,               // vbitrevb 128(%rax),%zmm1{%k6}{z}
    $62,$F1,$6C,$48,$58,$CB,                   // vaddps %zmm3,%zmm2,%zmm1
    $62,$F1,$6C,$48,$58,$CB,                   // vaddps %zmm3,%zmm2,%zmm1
    $62,$F1,$6C,$49,$58,$CB,                   // vaddps %zmm3,%zmm2,%zmm1{%k1}
    $01,$C3,                                   // addl %eax,%ebx
    $89,$C3                                    // movl %eax,%ebx
  );

{$ifdef CPUX86_64}
{ registers only available in 64 bit mode }
procedure code_x64; assembler; nostackframe;
  asm
    vaddps %zmm31,%zmm16,%zmm8{%k1}{z}
    vaddps (%r8){1to16},%zmm17,%zmm25{%k3}
    vaddpd 1016(%r12,%r15,2){1to8},%zmm9,%zmm30
    vaddps {rz-sae},%zmm23,%zmm24,%zmm9
    vmovdqu64 %zmm20,(%r13){%k4}
    vbmacor16x16x16 -8192(%r12),%zmm22,%zmm21
  end;

const
  code_x64_expected : array[0..40] of byte = (
    $62,$11,$7C,$C1,$58,$C7,                   // vaddps %zmm31,%zmm16,%zmm8{%k1}{z}
    $62,$41,$74,$53,$58,$08,                   // vaddps (%r8){1to16},%zmm17,%zmm25{%k3}
    $62,$01,$B5,$58,$58,$74,$7C,$7F,           // vaddpd 1016(%r12,%r15,2){1to8},%zmm9,%zmm30
    $62,$31,$3C,$70,$58,$CF,                   // vaddps {rz-sae},%zmm23,%zmm24,%zmm9
    $62,$C1,$FE,$4C,$7F,$65,$00,               // vmovdqu64 %zmm20,(%r13){%k4}
    $62,$C6,$4C,$40,$80,$6C,$24,$80            // vbmacor16x16x16 -8192(%r12),%zmm22,%zmm21
  );
{$endif CPUX86_64}

var
  failed : boolean = false;

procedure check(const name : string; codeptr : CodePointer; const expected : array of byte);
  var
    i : longint;
  begin
    for i:=0 to high(expected) do
      if PByte(codeptr)[i]<>expected[i] then
        begin
          writeln(name,': mismatch at offset ',i,', expected $',hexstr(expected[i],2),', got $',hexstr(PByte(codeptr)[i],2));
          failed:=true;
          exit;
        end;
  end;

begin
  check('code_common',CodePointer(@code_common),code_common_expected);
{$ifdef CPUX86_64}
  check('code_x64',CodePointer(@code_x64),code_x64_expected);
{$endif CPUX86_64}
  if failed then
    halt(1);
  writeln('ok');
end.
