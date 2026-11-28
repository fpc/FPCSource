{ %CPU=x86_64 }

{ Checks that the reg,reg forms of VMOVAPS/VMOVAPD/VMOVUPS/VMOVUPD/VMOVDQA/
  VMOVDQU/VMOVQ/VMOVSD/VMOVSS get the shorter (2 byte VEX) encoding where the
  store form allows it (instruction table flag MAYBESHORTER), and that the
  EVEX/memory forms of VMOVQ are encoded like GNU as does. The expected bytes
  were generated with GNU as. The instructions are only assembled, never
  executed. }

program tasm32;

{$mode objfpc}
{$asmmode intel}

{ VEX encoded, mostly 4 bytes (2 byte VEX prefix) }
procedure code_vex; assembler; nostackframe;
  asm
    vmovaps xmm1, xmm8
    vmovaps xmm8, xmm1
    vmovaps xmm2, xmm1
    vmovaps xmm9, xmm8
    vmovaps ymm1, ymm8
    vmovapd xmm1, xmm8
    vmovapd ymm1, ymm8
    vmovups xmm1, xmm8
    vmovups ymm1, ymm8
    vmovupd xmm1, xmm8
    vmovupd ymm1, ymm8
    vmovdqa xmm1, xmm8
    vmovdqa ymm1, ymm8
    vmovdqa ymm8, ymm1
    vmovdqu xmm1, xmm8
    vmovdqu ymm1, ymm8
    vmovq xmm1, xmm8
    vmovq xmm8, xmm1
    vmovsd xmm1, xmm2, xmm8
    vmovsd xmm8, xmm2, xmm1
    vmovsd xmm3, xmm2, xmm1
    vmovss xmm1, xmm2, xmm8
    vmovss xmm1, xmm10, xmm8
  end;

const
  code_vex_expected : array[0..92] of byte = (
    $C5,$78,$29,$C1,                         // vmovaps xmm1, xmm8
    $C5,$78,$28,$C1,                         // vmovaps xmm8, xmm1
    $C5,$F8,$28,$D1,                         // vmovaps xmm2, xmm1
    $C4,$41,$78,$28,$C8,                     // vmovaps xmm9, xmm8
    $C5,$7C,$29,$C1,                         // vmovaps ymm1, ymm8
    $C5,$79,$29,$C1,                         // vmovapd xmm1, xmm8
    $C5,$7D,$29,$C1,                         // vmovapd ymm1, ymm8
    $C5,$78,$11,$C1,                         // vmovups xmm1, xmm8
    $C5,$7C,$11,$C1,                         // vmovups ymm1, ymm8
    $C5,$79,$11,$C1,                         // vmovupd xmm1, xmm8
    $C5,$7D,$11,$C1,                         // vmovupd ymm1, ymm8
    $C5,$79,$7F,$C1,                         // vmovdqa xmm1, xmm8
    $C5,$7D,$7F,$C1,                         // vmovdqa ymm1, ymm8
    $C5,$7D,$6F,$C1,                         // vmovdqa ymm8, ymm1
    $C5,$7A,$7F,$C1,                         // vmovdqu xmm1, xmm8
    $C5,$7E,$7F,$C1,                         // vmovdqu ymm1, ymm8
    $C5,$79,$D6,$C1,                         // vmovq xmm1, xmm8
    $C5,$7A,$7E,$C1,                         // vmovq xmm8, xmm1
    $C5,$6B,$11,$C1,                         // vmovsd xmm1, xmm2, xmm8
    $C5,$6B,$10,$C1,                         // vmovsd xmm8, xmm2, xmm1
    $C5,$EB,$10,$D9,                         // vmovsd xmm3, xmm2, xmm1
    $C5,$6A,$11,$C1,                         // vmovss xmm1, xmm2, xmm8
    $C5,$2A,$11,$C1                          // vmovss xmm1, xmm10, xmm8
  );

{ EVEX encoded because of xmm16+, zmm or masks }
procedure code_evex; assembler; nostackframe;
  asm
    vmovaps xmm1, xmm16
    vmovaps xmm17, xmm8
    vmovaps zmm1, zmm8
    vmovsd xmm1, xmm16, xmm8
    vmovaps xmm1 {k1}, xmm8
    vmovaps xmm8 {k1}, xmm1
    vmovups ymm1 {k2}, ymm9
    vmovsd xmm1 {k1} {z}, xmm2, xmm8
    vmovss xmm1 {k1}, xmm2, xmm8
  end;

const
  code_evex_expected : array[0..53] of byte = (
    $62,$B1,$7C,$08,$28,$C8,                 // vmovaps xmm1, xmm16
    $62,$C1,$7C,$08,$28,$C8,                 // vmovaps xmm17, xmm8
    $62,$D1,$7C,$48,$28,$C8,                 // vmovaps zmm1, zmm8
    $62,$D1,$FF,$00,$10,$C8,                 // vmovsd xmm1, xmm16, xmm8
    $62,$D1,$7C,$09,$28,$C8,                 // vmovaps xmm1 {k1}, xmm8
    $62,$71,$7C,$09,$28,$C1,                 // vmovaps xmm8 {k1}, xmm1
    $62,$D1,$7C,$2A,$10,$C9,                 // vmovups ymm1 {k2}, ymm9
    $62,$D1,$EF,$89,$10,$C8,                 // vmovsd xmm1 {k1} {z}, xmm2, xmm8
    $62,$D1,$6E,$09,$10,$C8                  // vmovss xmm1 {k1}, xmm2, xmm8
  );

{ memory forms of VMOVQ }
procedure code_mem; assembler; nostackframe;
  asm
    vmovq qword ptr [rax], xmm1
    vmovq xmm1, qword ptr [rax]
    vmovq qword ptr [r8], xmm9
    vmovq xmm9, qword ptr [r8]
    vmovq qword ptr [rax], xmm16
    vmovq xmm16, qword ptr [rax]
    vmovq qword ptr [rax+64], xmm16
    vmovq xmm31, qword ptr [rax+1024]
  end;

const
  code_mem_expected : array[0..46] of byte = (
    $C5,$F9,$D6,$08,                         // vmovq qword ptr [rax], xmm1
    $C5,$FA,$7E,$08,                         // vmovq xmm1, qword ptr [rax]
    $C4,$41,$79,$D6,$08,                     // vmovq qword ptr [r8], xmm9
    $C4,$41,$7A,$7E,$08,                     // vmovq xmm9, qword ptr [r8]
    $62,$E1,$FD,$08,$7E,$00,                 // vmovq qword ptr [rax], xmm16
    $62,$E1,$FD,$08,$6E,$00,                 // vmovq xmm16, qword ptr [rax]
    $62,$E1,$FD,$08,$7E,$40,$08,             // vmovq qword ptr [rax+64], xmm16
    $62,$61,$FD,$08,$6E,$B8,$00,$04,$00,$00  // vmovq xmm31, qword ptr [rax+1024]
  );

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
  check('code_vex',CodePointer(@code_vex),code_vex_expected);
  check('code_evex',CodePointer(@code_evex),code_evex_expected);
  check('code_mem',CodePointer(@code_mem),code_mem_expected);
  if failed then
    halt(1);
  writeln('ok');
end.
