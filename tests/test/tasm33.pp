{ %CPU=i386,x86_64 }

{ Checks the encodings of the AMD BMM (bit matrix multiply and bit reversal)
  instructions VBMACOR16X16X16, VBMACXOR16X16X16 and VBITREVB: EVEX map 6,
  EVEX.W, register extension bits, opmasks and zeroing and the compressed
  disp8*N displacements, including disp8 = -128 (also for other tuple types). The expected bytes were generated with GNU as (using
  .insn). The instructions are only assembled, never executed. }

program tasm33;

{$mode objfpc}
{$asmmode intel}

procedure code_reg; assembler; nostackframe;
  asm
    vbmacor16x16x16 ymm1, ymm2, ymm3
    vbmacor16x16x16 zmm1, zmm2, zmm3
    vbmacor16x16x16 ymm7, ymm0, ymm5
    vbmacor16x16x16 zmm0, zmm7, zmm6
    vbmacxor16x16x16 ymm1, ymm2, ymm3
    vbmacxor16x16x16 zmm1, zmm2, zmm3
    vbmacxor16x16x16 ymm6, ymm7, ymm0
    vbmacxor16x16x16 zmm5, zmm3, zmm7
    vbitrevb xmm1, xmm2
    vbitrevb ymm1, ymm2
    vbitrevb zmm1, zmm2
    vbitrevb xmm3 {k1}, xmm4
    vbitrevb ymm5 {k2} {z}, ymm6
    vbitrevb zmm7 {k7} {z}, zmm0
    vbitrevb zmm0 {k3}, zmm7
  end;

const
  code_reg_expected : array[0..89] of byte = (
    $62,$F6,$6C,$28,$80,$CB,                   // vbmacor16x16x16 ymm1, ymm2, ymm3
    $62,$F6,$6C,$48,$80,$CB,                   // vbmacor16x16x16 zmm1, zmm2, zmm3
    $62,$F6,$7C,$28,$80,$FD,                   // vbmacor16x16x16 ymm7, ymm0, ymm5
    $62,$F6,$44,$48,$80,$C6,                   // vbmacor16x16x16 zmm0, zmm7, zmm6
    $62,$F6,$EC,$28,$80,$CB,                   // vbmacxor16x16x16 ymm1, ymm2, ymm3
    $62,$F6,$EC,$48,$80,$CB,                   // vbmacxor16x16x16 zmm1, zmm2, zmm3
    $62,$F6,$C4,$28,$80,$F0,                   // vbmacxor16x16x16 ymm6, ymm7, ymm0
    $62,$F6,$E4,$48,$80,$EF,                   // vbmacxor16x16x16 zmm5, zmm3, zmm7
    $62,$F6,$7C,$08,$81,$CA,                   // vbitrevb xmm1, xmm2
    $62,$F6,$7C,$28,$81,$CA,                   // vbitrevb ymm1, ymm2
    $62,$F6,$7C,$48,$81,$CA,                   // vbitrevb zmm1, zmm2
    $62,$F6,$7C,$09,$81,$DC,                   // vbitrevb xmm3 {k1}, xmm4
    $62,$F6,$7C,$AA,$81,$EE,                   // vbitrevb ymm5 {k2} {z}, ymm6
    $62,$F6,$7C,$CF,$81,$F8,                   // vbitrevb zmm7 {k7} {z}, zmm0
    $62,$F6,$7C,$4B,$81,$C7                    // vbitrevb zmm0 {k3}, zmm7
  );

procedure code_mem; assembler; nostackframe;
  asm
{$ifdef CPUX86_64}
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rax]
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rax+32]
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rax+4064]
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rax+4096]
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rax+33]
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rax-32]
    vbmacor16x16x16 zmm1, zmm2, zmmword ptr [rax+64]
    vbmacor16x16x16 zmm1, zmm2, zmmword ptr [rax-8128]
    vbmacor16x16x16 zmm1, zmm2, zmmword ptr [rax+32]
    vbmacxor16x16x16 ymm1, ymm2, ymmword ptr [rsp+32]
    vbmacxor16x16x16 zmm1, zmm2, zmmword ptr [rbp]
    vbmacxor16x16x16 zmm3, zmm4, zmmword ptr [rax+rbx*4+128]
    vbmacxor16x16x16 ymm3, ymm4, ymmword ptr [rdx+rsi*2-4064]
    vbitrevb xmm1, xmmword ptr [rax+16]
    vbitrevb xmm1, xmmword ptr [rax+8]
    vbitrevb xmm1 {k5} {z}, xmmword ptr [rsp]
    vbitrevb ymm1 {k1}, ymmword ptr [rax+rcx*8-64]
    vbitrevb zmm1 {k1} {z}, zmmword ptr [rax+8128]
    vbitrevb zmm1, zmmword ptr [rax+8192]
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rax-4096]
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rax-4128]
    vbmacxor16x16x16 zmm1, zmm2, zmmword ptr [rax-8192]
    vbmacxor16x16x16 zmm1, zmm2, zmmword ptr [rax-8256]
    vbmacxor16x16x16 zmm1, zmm2, zmmword ptr [rdx-8192]
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rsi-4096]
    vbitrevb xmm1 {k2}, xmmword ptr [rax-2048]
    vbitrevb xmm1, xmmword ptr [rax-2064]
    vbitrevb ymm1 {k3} {z}, ymmword ptr [rax+rbx*2-4096]
    vbitrevb zmm1, zmmword ptr [rax-8192]
{$else CPUX86_64}
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [eax]
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [eax+32]
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [eax+4064]
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [eax+4096]
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [eax+33]
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [eax-32]
    vbmacor16x16x16 zmm1, zmm2, zmmword ptr [eax+64]
    vbmacor16x16x16 zmm1, zmm2, zmmword ptr [eax-8128]
    vbmacor16x16x16 zmm1, zmm2, zmmword ptr [eax+32]
    vbmacxor16x16x16 ymm1, ymm2, ymmword ptr [esp+32]
    vbmacxor16x16x16 zmm1, zmm2, zmmword ptr [ebp]
    vbmacxor16x16x16 zmm3, zmm4, zmmword ptr [eax+ebx*4+128]
    vbmacxor16x16x16 ymm3, ymm4, ymmword ptr [edx+esi*2-4064]
    vbitrevb xmm1, xmmword ptr [eax+16]
    vbitrevb xmm1, xmmword ptr [eax+8]
    vbitrevb xmm1 {k5} {z}, xmmword ptr [esp]
    vbitrevb ymm1 {k1}, ymmword ptr [eax+ecx*8-64]
    vbitrevb zmm1 {k1} {z}, zmmword ptr [eax+8128]
    vbitrevb zmm1, zmmword ptr [eax+8192]
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [eax-4096]
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [eax-4128]
    vbmacxor16x16x16 zmm1, zmm2, zmmword ptr [eax-8192]
    vbmacxor16x16x16 zmm1, zmm2, zmmword ptr [eax-8256]
    vbmacxor16x16x16 zmm1, zmm2, zmmword ptr [edx-8192]
    vbmacor16x16x16 ymm1, ymm2, ymmword ptr [esi-4096]
    vbitrevb xmm1 {k2}, xmmword ptr [eax-2048]
    vbitrevb xmm1, xmmword ptr [eax-2064]
    vbitrevb ymm1 {k3} {z}, ymmword ptr [eax+ebx*2-4096]
    vbitrevb zmm1, zmmword ptr [eax-8192]
{$endif CPUX86_64}
  end;

const
  code_mem_expected : array[0..230] of byte = (
    $62,$F6,$6C,$28,$80,$08,                   // vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rax]
    $62,$F6,$6C,$28,$80,$48,$01,               // vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rax+32]
    $62,$F6,$6C,$28,$80,$48,$7F,               // vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rax+4064]
    $62,$F6,$6C,$28,$80,$88,$00,$10,$00,$00,   // vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rax+4096]
    $62,$F6,$6C,$28,$80,$88,$21,$00,$00,$00,   // vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rax+33]
    $62,$F6,$6C,$28,$80,$48,$FF,               // vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rax-32]
    $62,$F6,$6C,$48,$80,$48,$01,               // vbmacor16x16x16 zmm1, zmm2, zmmword ptr [rax+64]
    $62,$F6,$6C,$48,$80,$48,$81,               // vbmacor16x16x16 zmm1, zmm2, zmmword ptr [rax-8128]
    $62,$F6,$6C,$48,$80,$88,$20,$00,$00,$00,   // vbmacor16x16x16 zmm1, zmm2, zmmword ptr [rax+32]
    $62,$F6,$EC,$28,$80,$4C,$24,$01,           // vbmacxor16x16x16 ymm1, ymm2, ymmword ptr [rsp+32]
    $62,$F6,$EC,$48,$80,$4D,$00,               // vbmacxor16x16x16 zmm1, zmm2, zmmword ptr [rbp]
    $62,$F6,$DC,$48,$80,$5C,$98,$02,           // vbmacxor16x16x16 zmm3, zmm4, zmmword ptr [rax+rbx*4+128]
    $62,$F6,$DC,$28,$80,$5C,$72,$81,           // vbmacxor16x16x16 ymm3, ymm4, ymmword ptr [rdx+rsi*2-4064]
    $62,$F6,$7C,$08,$81,$48,$01,               // vbitrevb xmm1, xmmword ptr [rax+16]
    $62,$F6,$7C,$08,$81,$88,$08,$00,$00,$00,   // vbitrevb xmm1, xmmword ptr [rax+8]
    $62,$F6,$7C,$8D,$81,$0C,$24,               // vbitrevb xmm1 {k5} {z}, xmmword ptr [rsp]
    $62,$F6,$7C,$29,$81,$4C,$C8,$FE,           // vbitrevb ymm1 {k1}, ymmword ptr [rax+rcx*8-64]
    $62,$F6,$7C,$C9,$81,$48,$7F,               // vbitrevb zmm1 {k1} {z}, zmmword ptr [rax+8128]
    $62,$F6,$7C,$48,$81,$88,$00,$20,$00,$00,   // vbitrevb zmm1, zmmword ptr [rax+8192]
    $62,$F6,$6C,$28,$80,$48,$80,               // vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rax-4096]
    $62,$F6,$6C,$28,$80,$88,$E0,$EF,$FF,$FF,   // vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rax-4128]
    $62,$F6,$EC,$48,$80,$48,$80,               // vbmacxor16x16x16 zmm1, zmm2, zmmword ptr [rax-8192]
    $62,$F6,$EC,$48,$80,$88,$C0,$DF,$FF,$FF,   // vbmacxor16x16x16 zmm1, zmm2, zmmword ptr [rax-8256]
    $62,$F6,$EC,$48,$80,$4A,$80,               // vbmacxor16x16x16 zmm1, zmm2, zmmword ptr [rdx-8192]
    $62,$F6,$6C,$28,$80,$4E,$80,               // vbmacor16x16x16 ymm1, ymm2, ymmword ptr [rsi-4096]
    $62,$F6,$7C,$0A,$81,$48,$80,               // vbitrevb xmm1 {k2}, xmmword ptr [rax-2048]
    $62,$F6,$7C,$08,$81,$88,$F0,$F7,$FF,$FF,   // vbitrevb xmm1, xmmword ptr [rax-2064]
    $62,$F6,$7C,$AB,$81,$4C,$58,$80,           // vbitrevb ymm1 {k3} {z}, ymmword ptr [rax+rbx*2-4096]
    $62,$F6,$7C,$48,$81,$48,$80                // vbitrevb zmm1, zmmword ptr [rax-8192]
  );

{ compressed displacements of -128*N for other tuple types }
procedure code_disp8; assembler; nostackframe;
  asm
{$ifdef CPUX86_64}
    vpaddd zmm1, zmm2, zmmword ptr [rax-8192]
    vpaddd zmm1, zmm2, zmmword ptr [rax-8256]
    vpaddd xmm1 {k1}, xmm2, xmmword ptr [rax-2048]
    vpaddd zmm1, zmm2, [rax-512]{1to16}
    vpaddd zmm1, zmm2, [rax-516]{1to16}
    vpaddq zmm1, zmm2, [rax-1024]{1to8}
    vmovss xmm1 {k1}, dword ptr [rax-512]
    vmovsd xmm1 {k1}, qword ptr [rax-1024]
    vbroadcastf32x2 ymm1 {k1}, qword ptr [rax-1024]
    vbroadcastf32x4 zmm1, xmmword ptr [rax-2048]
    vcvtph2ps zmm1, ymmword ptr [rax-4096]
{$else CPUX86_64}
    vpaddd zmm1, zmm2, zmmword ptr [eax-8192]
    vpaddd zmm1, zmm2, zmmword ptr [eax-8256]
    vpaddd xmm1 {k1}, xmm2, xmmword ptr [eax-2048]
    vpaddd zmm1, zmm2, [eax-512]{1to16}
    vpaddd zmm1, zmm2, [eax-516]{1to16}
    vpaddq zmm1, zmm2, [eax-1024]{1to8}
    vmovss xmm1 {k1}, dword ptr [eax-512]
    vmovsd xmm1 {k1}, qword ptr [eax-1024]
    vbroadcastf32x2 ymm1 {k1}, qword ptr [eax-1024]
    vbroadcastf32x4 zmm1, xmmword ptr [eax-2048]
    vcvtph2ps zmm1, ymmword ptr [eax-4096]
{$endif CPUX86_64}
  end;

const
  code_disp8_expected : array[0..82] of byte = (
    $62,$F1,$6D,$48,$FE,$48,$80,               // vpaddd zmm1, zmm2, zmmword ptr [rax-8192]
    $62,$F1,$6D,$48,$FE,$88,$C0,$DF,$FF,$FF,   // vpaddd zmm1, zmm2, zmmword ptr [rax-8256]
    $62,$F1,$6D,$09,$FE,$48,$80,               // vpaddd xmm1 {k1}, xmm2, xmmword ptr [rax-2048]
    $62,$F1,$6D,$58,$FE,$48,$80,               // vpaddd zmm1, zmm2, [rax-512]{1to16}
    $62,$F1,$6D,$58,$FE,$88,$FC,$FD,$FF,$FF,   // vpaddd zmm1, zmm2, [rax-516]{1to16}
    $62,$F1,$ED,$58,$D4,$48,$80,               // vpaddq zmm1, zmm2, [rax-1024]{1to8}
    $62,$F1,$7E,$09,$10,$48,$80,               // vmovss xmm1 {k1}, dword ptr [rax-512]
    $62,$F1,$FF,$09,$10,$48,$80,               // vmovsd xmm1 {k1}, qword ptr [rax-1024]
    $62,$F2,$7D,$29,$19,$48,$80,               // vbroadcastf32x2 ymm1 {k1}, qword ptr [rax-1024]
    $62,$F2,$7D,$48,$1A,$48,$80,               // vbroadcastf32x4 zmm1, xmmword ptr [rax-2048]
    $62,$F2,$7D,$48,$13,$48,$80                // vcvtph2ps zmm1, ymmword ptr [rax-4096]
  );

{$ifdef CPUX86_64}
{ registers only available in 64 bit mode }
procedure code_x64; assembler; nostackframe;
  asm
    vbmacor16x16x16 ymm9, ymm18, ymm27
    vbmacor16x16x16 zmm31, zmm16, zmm8
    vbmacor16x16x16 ymm16, ymm31, ymm15
    vbmacxor16x16x16 ymm9, ymm18, ymm27
    vbmacxor16x16x16 zmm31, zmm16, zmm8
    vbmacxor16x16x16 zmm24, zmm7, zmm23
    vbitrevb xmm31, xmm8
    vbitrevb xmm16, xmm31
    vbitrevb ymm8 {k1}, ymm23
    vbitrevb zmm17 {k7} {z}, zmm9
    vbmacor16x16x16 zmm20, zmm21, zmmword ptr [r8]
    vbmacor16x16x16 ymm9, ymm25, ymmword ptr [r13]
    vbmacor16x16x16 ymm9, ymm25, ymmword ptr [r12+64]
    vbmacxor16x16x16 zmm9, zmm25, zmmword ptr [r12+r15*2+192]
    vbmacxor16x16x16 ymm31, ymm0, ymmword ptr [rax+r9*8]
    vbitrevb ymm30 {k3}, ymmword ptr [r9+rsi*8+32]
    vbitrevb zmm2 {k4} {z}, zmmword ptr [rcx+r10-64]
    vbitrevb xmm23, xmmword ptr [r15+2032]
    vbmacor16x16x16 zmm20, zmm21, zmmword ptr [r13-8192]
    vbmacxor16x16x16 ymm9, ymm25, ymmword ptr [r12+r15*2-4096]
    vbitrevb xmm23 {k1}, xmmword ptr [r15-2048]
  end;

const
  code_x64_expected : array[0..140] of byte = (
    $62,$16,$6C,$20,$80,$CB,                   // vbmacor16x16x16 ymm9, ymm18, ymm27
    $62,$46,$7C,$40,$80,$F8,                   // vbmacor16x16x16 zmm31, zmm16, zmm8
    $62,$C6,$04,$20,$80,$C7,                   // vbmacor16x16x16 ymm16, ymm31, ymm15
    $62,$16,$EC,$20,$80,$CB,                   // vbmacxor16x16x16 ymm9, ymm18, ymm27
    $62,$46,$FC,$40,$80,$F8,                   // vbmacxor16x16x16 zmm31, zmm16, zmm8
    $62,$26,$C4,$48,$80,$C7,                   // vbmacxor16x16x16 zmm24, zmm7, zmm23
    $62,$46,$7C,$08,$81,$F8,                   // vbitrevb xmm31, xmm8
    $62,$86,$7C,$08,$81,$C7,                   // vbitrevb xmm16, xmm31
    $62,$36,$7C,$29,$81,$C7,                   // vbitrevb ymm8 {k1}, ymm23
    $62,$C6,$7C,$CF,$81,$C9,                   // vbitrevb zmm17 {k7} {z}, zmm9
    $62,$C6,$54,$40,$80,$20,                   // vbmacor16x16x16 zmm20, zmm21, zmmword ptr [r8]
    $62,$56,$34,$20,$80,$4D,$00,               // vbmacor16x16x16 ymm9, ymm25, ymmword ptr [r13]
    $62,$56,$34,$20,$80,$4C,$24,$02,           // vbmacor16x16x16 ymm9, ymm25, ymmword ptr [r12+64]
    $62,$16,$B4,$40,$80,$4C,$7C,$03,           // vbmacxor16x16x16 zmm9, zmm25, zmmword ptr [r12+r15*2+192]
    $62,$26,$FC,$28,$80,$3C,$C8,               // vbmacxor16x16x16 ymm31, ymm0, ymmword ptr [rax+r9*8]
    $62,$46,$7C,$2B,$81,$74,$F1,$01,           // vbitrevb ymm30 {k3}, ymmword ptr [r9+rsi*8+32]
    $62,$B6,$7C,$CC,$81,$54,$11,$FF,           // vbitrevb zmm2 {k4} {z}, zmmword ptr [rcx+r10-64]
    $62,$C6,$7C,$08,$81,$7F,$7F,               // vbitrevb xmm23, xmmword ptr [r15+2032]
    $62,$C6,$54,$40,$80,$65,$80,               // vbmacor16x16x16 zmm20, zmm21, zmmword ptr [r13-8192]
    $62,$16,$B4,$20,$80,$4C,$7C,$80,           // vbmacxor16x16x16 ymm9, ymm25, ymmword ptr [r12+r15*2-4096]
    $62,$C6,$7C,$09,$81,$7F,$80                // vbitrevb xmm23 {k1}, xmmword ptr [r15-2048]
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
  check('code_disp8',CodePointer(@code_disp8),code_disp8_expected);
{$ifdef CPUX86_64}
  check('code_x64',CodePointer(@code_x64),code_x64_expected);
{$endif CPUX86_64}
  if failed then
    halt(1);
  writeln('ok');
end.
