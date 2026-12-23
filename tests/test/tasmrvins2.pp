{ %cpu=riscv32,riscv64 }
{ %opt=-s }
{ %norun }
{ every instruction the reader knows beyond the processor types and the vector
  extension; only read, since an assembler may not know the newest }
program tasmrvins2;

procedure Code; assembler; nostackframe;
asm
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
  flq fa0, 16(a1)
  fsq fa2, -16(a1)
  fmadd.q fa0, fa1, fa2, fa3, rtz
  fmsub.q fa0, fa1, fa2, fa3
  fnmsub.q fa0, fa1, fa2, fa3
  fnmadd.q fa0, fa1, fa2, fa3
  fadd.q fa0, fa1, fa2
  fsub.q fa0, fa1, fa2
  fmul.q fa0, fa1, fa2
  fdiv.q fa0, fa1, fa2, rmm
  fsqrt.q fa0, fa1
  fsgnj.q fa0, fa1, fa2
  fsgnjn.q fa0, fa1, fa2
  fsgnjx.q fa0, fa1, fa2
  fmin.q fa0, fa1, fa2
  fmax.q fa0, fa1, fa2
  fcvt.s.q fa0, fa1
  fcvt.q.s fa0, fa1
  fcvt.d.q fa0, fa1
  fcvt.q.d fa0, fa1
  feq.q a0, fa1, fa2
  flt.q a0, fa1, fa2
  fle.q a0, fa1, fa2
  fclass.q a0, fa1
  fcvt.w.q a0, fa1
  fcvt.wu.q a0, fa1
  fcvt.q.w fa0, a1
  fcvt.q.wu fa0, a1
  fmv.q fa0, fa1
  fabs.q fa0, fa1
  fneg.q fa0, fa1
  fli.q fa0, min
  fminm.q fa0, fa1, fa2
  fmaxm.q fa0, fa1, fa2
  fround.q fa0, fa1
  froundnx.q fa0, fa1
  fleq.q a0, fa1, fa2
  fltq.q a0, fa1, fa2
  fcvt.q.h fa0, fa1
  fcvt.h.q fa0, fa1
  sfence.vma
  dret
  mnret
  sctrclr
  sinval.vma a1, a2
  sfence.w.inval
  sfence.inval.ir
  hinval.vvma a1, a2
  hinval.gvma a1, a2
  vle1.v v1, (a1)
  vse1.v v1, (a1)
  vfredsum.vs v1, v3, v2
  vfwredsum.vs v1, v3, v2
  vpopc.m a0, v3
  vmornot.mm v1, v3, v2
  vmandnot.mm v1, v3, v2
  amoswap.b a0, a2, (a1)
  amoadd.b.rl a0, a2, (a1)
  amoxor.b a0, a2, (a1)
  amoand.b a0, a2, (a1)
  amoor.b a0, a2, (a1)
  amomin.b a0, a2, (a1)
  amomax.b a0, a2, (a1)
  amominu.b a0, a2, (a1)
  amomaxu.b a0, a2, (a1)
  amoswap.h a0, a2, (a1)
  amoadd.h a0, a2, (a1)
  amoxor.h a0, a2, (a1)
  amoand.h a0, a2, (a1)
  amoor.h a0, a2, (a1)
  amomin.h a0, a2, (a1)
  amomax.h a0, a2, (a1)
  amominu.h a0, a2, (a1)
  amomaxu.h a0, a2, (a1)
  amocas.b a0, a2, (a1)
  amocas.h a0, a2, (a1)
  amocas.w.aqrl a0, a2, (a1)
  amocas.d a0, a2, (a1)
  wrs.nto
  wrs.sto
  pack a0, a1, a2
  packh a0, a1, a2
  brev8 a0, a1
  xperm4 a0, a1, a2
  xperm8 a0, a1, a2
  fcvt.bf16.s fa0, fa1, rtz
  fcvt.s.bf16 fa0, fa1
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
  fli.h fa0, nan
  fminm.h fa0, fa1, fa2
  fmaxm.h fa0, fa1, fa2
  fround.h fa0, fa1
  froundnx.h fa0, fa1
  fleq.h a0, fa1, fa2
  fltq.h a0, fa1, fa2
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
  lpad 0
  ssamoswap.w.aq a0, a2, (a1)
  sspopchk x1
  sspopchk x5
  ssrdp a0
  sspush x1
  sspush x5
  czero.eqz a0, a1, a2
  czero.nez a0, a1, a2
  ntl.p1
  ntl.pall
  ntl.s1
  ntl.all
  sha256sum0 a0, a1
  sha256sum1 a0, a1
  sha256sig0 a0, a1
  sha256sig1 a0, a1
  sm4ed a0, a1, a2, 1
  sm4ks a0, a1, a2, 1
  sm3p0 a0, a1
  sm3p1 a0, a1
  vfncvtbf16.f.f.w v1, v3
  vfwcvtbf16.f.f.v v1, v3
  vfwmaccbf16.vv v1, v2, v3
  vfwmaccbf16.vf v1, fa1, v3
  unimp
{$ifdef cpuriscv64}
  hlv.wu a0, (a1)
  hlv.d a0, (a1)
  hsv.d a2, (a1)
  fcvt.l.q a0, fa1
  fcvt.lu.q a0, fa1, dyn
  fcvt.q.l fa0, a1
  fcvt.q.lu fa0, a1
  fmvh.x.q a0, fa1
  fmvp.q.x fa0, a1, a2
  amocas.q a0, a2, (a1)
  packw a0, a1, a2
  fcvt.l.h a0, fa1
  fcvt.lu.h a0, fa1
  fcvt.h.l fa0, a1
  fcvt.h.lu fa0, a1
  ssamoswap.d a0, a2, (a1)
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
{$else}
  fmvh.x.d a0, fa1
  fmvp.d.x fa0, a1, a2
  zip a0, a1
  unzip a0, a1
  aes32dsmi a0, a1, a2, 1
  aes32dsi a0, a1, a2, 1
  aes32esmi a0, a1, a2, 1
  aes32esi a0, a1, a2, 1
  sha512sum0r a0, a1, a2
  sha512sum1r a0, a1, a2
  sha512sig0l a0, a1, a2
  sha512sig0h a0, a1, a2
  sha512sig1l a0, a1, a2
  sha512sig1h a0, a1, a2
{$endif}
end;

begin
  Code;
end.
