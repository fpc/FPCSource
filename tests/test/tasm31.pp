{ %CPU=i386,x86_64 }

{ Checks the encodings of x86 instructions whose instruction table entries were
  wrong: the immediates of the PCLMULQDQ aliases, the VEX encoding of the ymm forms
  of VPCLMULQDQ, the zmm forms of VCVTPD2DQ/VCVTPD2PS, the ymm forms of the FMA4
  instruction VFMADDPD, the predicates of VPCMPNEQQ/VPCMPLEUD (ymm) and the
  mnemonic VPCMPNLEUD. The expected bytes were generated with GNU as.
  The instructions are only assembled, never executed. }

program tasm31;

{$mode objfpc}
{$asmmode intel}

procedure code_reg; assembler; nostackframe;
  asm
    pclmullqlqdq xmm1, xmm2
    pclmulhqlqdq xmm1, xmm2
    pclmullqhqdq xmm1, xmm2
    pclmulhqhqdq xmm1, xmm2
    vpclmulqdq ymm1, ymm2, ymm3, $11
    vpclmullqlqdq ymm1, ymm2, ymm3
    vpclmulhqlqdq xmm1, xmm2, xmm3
    vpclmulhqlqdq ymm1, ymm2, ymm3
    vpclmulhqlqdq zmm1, zmm2, zmm3
    vpclmullqhqdq xmm1, xmm2, xmm3
    vpclmullqhqdq ymm1, ymm2, ymm3
    vpclmullqhqdq zmm1, zmm2, zmm3
    vpclmulhqhqdq ymm1, ymm2, ymm3
    vcvtpd2dq ymm1, zmm2
    vcvtpd2dq ymm1, zmm2, {rn-sae}
    vcvtpd2ps ymm1, zmm2
    vcvtpd2ps ymm1, zmm2, {rz-sae}
    vfmaddpd xmm1, xmm2, xmm3, xmm4
    vfmaddpd ymm1, ymm2, ymm3, ymm4
    vpcmpneqq k1, ymm2, ymm3
    vpcmpleud k1, ymm2, ymm3
    vpcmpnleud k1, xmm2, xmm3
    vpcmpnleud k1, ymm2, ymm3
    vpcmpnleud k1, zmm2, zmm3
  end;

const
  code_reg_expected : array[0..150] of byte = (
    $66,$0F,$3A,$44,$CA,$00,       // pclmullqlqdq xmm1, xmm2
    $66,$0F,$3A,$44,$CA,$01,       // pclmulhqlqdq xmm1, xmm2
    $66,$0F,$3A,$44,$CA,$10,       // pclmullqhqdq xmm1, xmm2
    $66,$0F,$3A,$44,$CA,$11,       // pclmulhqhqdq xmm1, xmm2
    $C4,$E3,$6D,$44,$CB,$11,       // vpclmulqdq ymm1, ymm2, ymm3, $11
    $C4,$E3,$6D,$44,$CB,$00,       // vpclmullqlqdq ymm1, ymm2, ymm3
    $C4,$E3,$69,$44,$CB,$01,       // vpclmulhqlqdq xmm1, xmm2, xmm3
    $C4,$E3,$6D,$44,$CB,$01,       // vpclmulhqlqdq ymm1, ymm2, ymm3
    $62,$F3,$6D,$48,$44,$CB,$01,   // vpclmulhqlqdq zmm1, zmm2, zmm3
    $C4,$E3,$69,$44,$CB,$10,       // vpclmullqhqdq xmm1, xmm2, xmm3
    $C4,$E3,$6D,$44,$CB,$10,       // vpclmullqhqdq ymm1, ymm2, ymm3
    $62,$F3,$6D,$48,$44,$CB,$10,   // vpclmullqhqdq zmm1, zmm2, zmm3
    $C4,$E3,$6D,$44,$CB,$11,       // vpclmulhqhqdq ymm1, ymm2, ymm3
    $62,$F1,$FF,$48,$E6,$CA,       // vcvtpd2dq ymm1, zmm2
    $62,$F1,$FF,$18,$E6,$CA,       // vcvtpd2dq ymm1, zmm2, {rn-sae}
    $62,$F1,$FD,$48,$5A,$CA,       // vcvtpd2ps ymm1, zmm2
    $62,$F1,$FD,$78,$5A,$CA,       // vcvtpd2ps ymm1, zmm2, {rz-sae}
    $C4,$E3,$E9,$69,$CC,$30,       // vfmaddpd xmm1, xmm2, xmm3, xmm4
    $C4,$E3,$ED,$69,$CC,$30,       // vfmaddpd ymm1, ymm2, ymm3, ymm4
    $62,$F3,$ED,$28,$1F,$CB,$04,   // vpcmpneqq k1, ymm2, ymm3
    $62,$F3,$6D,$28,$1E,$CB,$02,   // vpcmpleud k1, ymm2, ymm3
    $62,$F3,$6D,$08,$1E,$CB,$06,   // vpcmpnleud k1, xmm2, xmm3
    $62,$F3,$6D,$28,$1E,$CB,$06,   // vpcmpnleud k1, ymm2, ymm3
    $62,$F3,$6D,$48,$1E,$CB,$06    // vpcmpnleud k1, zmm2, zmm3
  );

{ the memory forms encode identically with [rax] in 64 bit and [eax] in 32 bit mode }
procedure code_mem; assembler; nostackframe;
  asm
{$ifdef CPUX86_64}
    pclmulhqlqdq xmm1, [rax]
    pclmullqhqdq xmm1, [rax]
    vpclmulqdq ymm1, ymm2, [rax], $10
    vcvtpd2dq ymm1, zmmword ptr [rax]
    vcvtpd2dq ymm1, zmmword ptr [rax+64]
    vcvtpd2ps ymm1, zmmword ptr [rax]
    vcvtpd2ps ymm1, zmmword ptr [rax+64]
    vfmaddpd xmm1, xmm2, xmm3, [rax]
    vfmaddpd xmm1, xmm2, [rax], xmm4
    vfmaddpd ymm1, ymm2, ymm3, [rax]
    vfmaddpd ymm1, ymm2, [rax], ymm4
    vpcmpnleud k1, zmm2, zmmword ptr [rax]
{$else CPUX86_64}
    pclmulhqlqdq xmm1, [eax]
    pclmullqhqdq xmm1, [eax]
    vpclmulqdq ymm1, ymm2, [eax], $10
    vcvtpd2dq ymm1, zmmword ptr [eax]
    vcvtpd2dq ymm1, zmmword ptr [eax+64]
    vcvtpd2ps ymm1, zmmword ptr [eax]
    vcvtpd2ps ymm1, zmmword ptr [eax+64]
    vfmaddpd xmm1, xmm2, xmm3, [eax]
    vfmaddpd xmm1, xmm2, [eax], xmm4
    vfmaddpd ymm1, ymm2, ymm3, [eax]
    vfmaddpd ymm1, ymm2, [eax], ymm4
    vpcmpnleud k1, zmm2, zmmword ptr [eax]
{$endif CPUX86_64}
  end;

const
  code_mem_expected : array[0..74] of byte = (
    $66,$0F,$3A,$44,$08,$01,       // pclmulhqlqdq xmm1, [rax/eax]
    $66,$0F,$3A,$44,$08,$10,       // pclmullqhqdq xmm1, [rax/eax]
    $C4,$E3,$6D,$44,$08,$10,       // vpclmulqdq ymm1, ymm2, [rax/eax], $10
    $62,$F1,$FF,$48,$E6,$08,       // vcvtpd2dq ymm1, zmmword ptr [rax/eax]
    $62,$F1,$FF,$48,$E6,$48,$01,   // vcvtpd2dq ymm1, zmmword ptr [rax/eax+64]
    $62,$F1,$FD,$48,$5A,$08,       // vcvtpd2ps ymm1, zmmword ptr [rax/eax]
    $62,$F1,$FD,$48,$5A,$48,$01,   // vcvtpd2ps ymm1, zmmword ptr [rax/eax+64]
    $C4,$E3,$E9,$69,$08,$30,       // vfmaddpd xmm1, xmm2, xmm3, [rax/eax]
    $C4,$E3,$69,$69,$08,$40,       // vfmaddpd xmm1, xmm2, [rax/eax], xmm4
    $C4,$E3,$ED,$69,$08,$30,       // vfmaddpd ymm1, ymm2, ymm3, [rax/eax]
    $C4,$E3,$6D,$69,$08,$40,       // vfmaddpd ymm1, ymm2, [rax/eax], ymm4
    $62,$F3,$6D,$48,$1E,$08,$06    // vpcmpnleud k1, zmm2, zmmword ptr [rax/eax]
  );

{$ifdef CPUX86_64}
{ registers only available in 64 bit mode }
procedure code_x64; assembler; nostackframe;
  asm
    vpclmulqdq ymm17, ymm2, ymm3, $01
    vpclmulhqhqdq ymm20, ymm2, ymm3
    vfmaddpd ymm9, ymm10, ymm11, ymm12
    vfmaddpd ymm9, ymm10, ymm11, [r8]
  end;

const
  code_x64_expected : array[0..25] of byte = (
    $62,$E3,$6D,$28,$44,$CB,$01,   // vpclmulqdq ymm17, ymm2, ymm3, $01
    $62,$E3,$6D,$28,$44,$E3,$11,   // vpclmulhqhqdq ymm20, ymm2, ymm3
    $C4,$43,$AD,$69,$CC,$B0,       // vfmaddpd ymm9, ymm10, ymm11, ymm12
    $C4,$43,$AD,$69,$08,$B0        // vfmaddpd ymm9, ymm10, ymm11, [r8]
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
  check('code_reg',CodePointer(@code_reg),code_reg_expected);
  check('code_mem',CodePointer(@code_mem),code_mem_expected);
{$ifdef CPUX86_64}
  check('code_x64',CodePointer(@code_x64),code_x64_expected);
{$endif CPUX86_64}
  if failed then
    halt(1);
  writeln('ok');
end.
