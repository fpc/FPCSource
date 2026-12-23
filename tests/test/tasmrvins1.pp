{ %cpu=riscv64 }
{ instructions of extensions the processor type lacks: the words must be those of
  GNU as; nothing of it is executed }
program tasmrvins1;

procedure Code; assembler; nostackframe;
asm
  hlv.wu a0, (a1)
  hlv.d a0, (a1)
  hsv.d a2, (a1)
  packw a0, a1, a2
  fcvt.l.h a0, fa1
  fcvt.lu.h a0, fa1
  fcvt.h.l fa0, a1
  fcvt.h.lu fa0, a1
  aes64dsm a0, a1, a2
  aes64ds a0, a1, a2
  aes64ks1i a0, a1, 1
  aes64im a0, a1
  aes64ks2 a0, a1, a2
  aes64esm a0, a1, a2
  aes64es a0, a1, a2
  sha512sum0 a0, a1
  sha512sum1 a0, a1
  sha512sig0 a0, a1
  sha512sig1 a0, a1
  fli.d fa0, inf
  fminm.d fa0, fa1, fa2
  fmaxm.d fa0, fa1, fa2
  fround.d fa0, fa1
  froundnx.d fa0, fa1
  fcvtmod.w.d a0, fa1, rtz
  fleq.d a0, fa1, fa2
  fltq.d a0, fa1, fa2
  fcvt.d.h fa0, fa1
  fcvt.h.d fa0, fa1
  fli.s fa0, min
  fminm.s fa0, fa1, fa2
  fmaxm.s fa0, fa1, fa2
  fround.s fa0, fa1
  froundnx.s fa0, fa1
  fleq.s a0, fa1, fa2
  fltq.s a0, fa1, fa2
  hfence.vvma a1, a2
  hfence.gvma a1, a2
  hlv.b a0, (a1)
  hlv.bu a0, (a1)
  hlv.h a0, (a1)
  hlv.hu a0, (a1)
  hlvx.hu a0, (a1)
  hlv.w a0, (a1)
  hlvx.wu a0, (a1)
  hsv.b a2, (a1)
  hsv.h a2, (a1)
  hsv.w a2, (a1)
  fence.tso
  sfence.vma
  dret
  sinval.vma a1, a2
  sfence.w.inval
  sfence.inval.ir
  hinval.vvma a1, a2
  hinval.gvma a1, a2
  wrs.nto
  wrs.sto
  pack a0, a1, a2
  packh a0, a1, a2
  brev8 a0, a1
  xperm4 a0, a1, a2
  xperm8 a0, a1, a2
  fmadd.h fa0, fa1, fa2, fa3, rtz
  fmsub.h fa0, fa1, fa2, fa3
  fnmsub.h fa0, fa1, fa2, fa3
  fnmadd.h fa0, fa1, fa2, fa3
  fadd.h fa0, fa1, fa2, rup
  fsub.h fa0, fa1, fa2
  fmul.h fa0, fa1, fa2
  fdiv.h fa0, fa1, fa2
  fsqrt.h fa0, fa1
  fsgnj.h fa0, fa1, fa2
  fsgnjn.h fa0, fa1, fa2
  fsgnjx.h fa0, fa1, fa2
  fmin.h fa0, fa1, fa2
  fmax.h fa0, fa1, fa2
  feq.h a0, fa1, fa2
  flt.h a0, fa1, fa2
  fle.h a0, fa1, fa2
  fclass.h a0, fa1
  fcvt.w.h a0, fa1, rdn
  fcvt.wu.h a0, fa1
  fcvt.h.w fa0, a1
  fcvt.h.wu fa0, a1
  fmv.h fa0, fa1
  fabs.h fa0, fa1
  fneg.h fa0, fa1
  flh fa0, 4(a1)
  fsh fa2, 4(a1)
  fcvt.s.h fa0, fa1
  fcvt.h.s fa0, fa1, rne
  fmv.x.h a0, fa1
  fmv.h.x fa0, a1
  cbo.clean (a1)
  cbo.flush (a1)
  cbo.inval (a1)
  cbo.zero (a1)
  prefetch.i 32(a1)
  prefetch.r 32(a1)
  prefetch.w 32(a1)
  czero.eqz a0, a1, a2
  czero.nez a0, a1, a2
  sha256sum0 a0, a1
  sha256sum1 a0, a1
  sha256sig0 a0, a1
  sha256sig1 a0, a1
  sm4ed a0, a1, a2, 1
  sm4ks a0, a1, a2, 1
  sm3p0 a0, a1
  sm3p1 a0, a1
end;

const
  Expected: array[0..110] of longword = (
    $6815C573,$6C05C573,$6EC5C073,$08C5C53B,$C425F553,$C435F553,$D425F553,$D435F553,
    $3EC58533,$3AC58533,$31159513,$30059513,$7EC58533,$36C58533,$32C58533,$10459513,
    $10559513,$10659513,$10759513,$F21F0553,$2AC5A553,$2AC5B553,$4245F553,$4255F553,
    $C2859553,$A2C5C553,$A2C5D553,$42258553,$4415F553,$F0108553,$28C5A553,$28C5B553,
    $4045F553,$4055F553,$A0C5C553,$A0C5D553,$22C58073,$62C58073,$6005C573,$6015C573,
    $6405C573,$6415C573,$6435C573,$6805C573,$6835C573,$62C5C073,$66C5C073,$6AC5C073,
    $8330000F,$12000073,$7B200073,$16C58073,$18000073,$18100073,$26C58073,$66C58073,
    $00D00073,$01D00073,$08C5C533,$08C5F533,$6875D513,$28C5A533,$28C5C533,$6CC59543,
    $6CC5F547,$6CC5F54B,$6CC5F54F,$04C5B553,$0CC5F553,$14C5F553,$1CC5F553,$5C05F553,
    $24C58553,$24C59553,$24C5A553,$2CC58553,$2CC59553,$A4C5A553,$A4C59553,$A4C58553,
    $E4059553,$C405A553,$C415F553,$D405F553,$D415F553,$24B58553,$24B5A553,$24B59553,
    $00459507,$00C59227,$40258553,$44058553,$E4058553,$F4058553,$0015A00F,$0025A00F,
    $0005A00F,$0045A00F,$0205E013,$0215E013,$0235E013,$0EC5D533,$0EC5F533,$10059513,
    $10159513,$10259513,$10359513,$70C58533,$74C58533,$10859513,$10959513);

var
  i: longint;
  w: longword;
  bad: boolean;
begin
  bad:=false;
  for i:=low(Expected) to high(Expected) do
    begin
      Move((pbyte(@Code)+i*4)^,w,4);
      if w<>Expected[i] then
        begin
          WriteLn('instruction ',i,': ',HexStr(w,8),' instead of ',HexStr(Expected[i],8));
          bad:=true;
        end;
    end;
  if bad then
    Halt(1);
  WriteLn('ok');
end.
