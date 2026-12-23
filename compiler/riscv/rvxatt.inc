{
    Copyright (c) 2026 by the Free Pascal development team

    RiscV instructions of further extensions: names, in the order of rvxop.inc
    The names and their extensions are from https://github.com/riscv/riscv-opcodes,
    commit a97ddb2afb3

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
        { Zicond }
        'czero.eqz','czero.nez',
        { Zicbom }
        'cbo.clean','cbo.flush','cbo.inval',
        { Zicboz }
        'cbo.zero',
        { Zicbop }
        'prefetch.i','prefetch.r','prefetch.w',
        { Zawrs }
        'wrs.nto','wrs.sto',
        { Zihintntl }
        'ntl.p1','ntl.pall','ntl.s1','ntl.all',
        { Zabha }
        'amoswap.b','amoadd.b','amoxor.b','amoand.b','amoor.b','amomin.b','amomax.b','amominu.b',
        'amomaxu.b','amoswap.h','amoadd.h','amoxor.h','amoand.h','amoor.h','amomin.h','amomax.h',
        'amominu.h','amomaxu.h',
        { Zacas }
        'amocas.w','amocas.d',
{$ifdef RISCV64}
        'amocas.q',
{$endif RISCV64}
        { Zabha with Zacas }
        'amocas.b','amocas.h',
        { Zicfiss }
        'sspush','sspopchk','ssrdp','ssamoswap.w',
{$ifdef RISCV64}
        'ssamoswap.d',
{$endif RISCV64}
        { Zicfilp }
        'lpad',
        { Zbkb }
        'pack','packh','brev8',
{$ifdef RISCV64}
        'packw',
{$endif RISCV64}
{$ifdef RISCV32}
        'zip','unzip',
{$endif RISCV32}
        { Zbkx }
        'xperm4','xperm8',
        { Zknd }
{$ifdef RISCV64}
        'aes64dsm','aes64ds','aes64ks1i','aes64im','aes64ks2',
{$endif RISCV64}
{$ifdef RISCV32}
        'aes32dsmi','aes32dsi',
{$endif RISCV32}
        { Zkne }
{$ifdef RISCV64}
        'aes64esm','aes64es',
{$endif RISCV64}
{$ifdef RISCV32}
        'aes32esmi','aes32esi',
{$endif RISCV32}
        { Zknh }
        'sha256sum0','sha256sum1','sha256sig0','sha256sig1',
{$ifdef RISCV64}
        'sha512sum0','sha512sum1','sha512sig0','sha512sig1',
{$endif RISCV64}
{$ifdef RISCV32}
        'sha512sum0r','sha512sum1r','sha512sig0l','sha512sig0h','sha512sig1l','sha512sig1h',
{$endif RISCV32}
        { Zksed }
        'sm4ed','sm4ks',
        { Zksh }
        'sm3p0','sm3p1',
        { Zfhmin }
        'flh','fsh','fcvt.s.h','fcvt.h.s','fmv.x.h','fmv.h.x',
        { Zfhmin with D }
        'fcvt.d.h','fcvt.h.d',
        { Zfh }
        'fmadd.h','fmsub.h','fnmsub.h','fnmadd.h','fadd.h','fsub.h','fmul.h','fdiv.h','fsqrt.h',
        'fsgnj.h','fsgnjn.h','fsgnjx.h','fmin.h','fmax.h','feq.h','flt.h','fle.h','fclass.h',
        'fcvt.w.h','fcvt.wu.h','fcvt.h.w','fcvt.h.wu','fmv.h','fabs.h','fneg.h',
{$ifdef RISCV64}
        'fcvt.l.h','fcvt.lu.h','fcvt.h.l','fcvt.h.lu',
{$endif RISCV64}
        { Zfbfmin }
        'fcvt.bf16.s','fcvt.s.bf16',
        { Q }
        'fmadd.q','fmsub.q','fnmsub.q','fnmadd.q','fadd.q','fsub.q','fmul.q','fdiv.q','fsqrt.q',
        'fsgnj.q','fsgnjn.q','fsgnjx.q','fcvt.s.q','fcvt.q.s','fcvt.d.q','fcvt.q.d','fcvt.w.q',
        'fcvt.wu.q','fcvt.q.w','fcvt.q.wu','fmv.q','fabs.q',
{$ifdef RISCV64}
        'fcvt.l.q','fcvt.lu.q','fcvt.q.l','fcvt.q.lu',
{$endif RISCV64}
        { Q with Zfhmin }
        'fcvt.q.h','fcvt.h.q',
        { H }
        'hfence.vvma','hfence.gvma','hlv.b','hlv.bu','hlv.h','hlv.hu','hlvx.hu','hlv.w','hlvx.wu',
        'hsv.b','hsv.h','hsv.w',
{$ifdef RISCV64}
        'hlv.wu','hlv.d','hsv.d',
{$endif RISCV64}
        { Svinval }
        'sinval.vma','sfence.w.inval','sfence.inval.ir',
        { Svinval with H }
        'hinval.vvma','hinval.gvma',
        { Smrnmi }
        'mnret',
        { Ssctr }
        'sctrclr',
        { Zvfbfmin }
        'vfncvtbf16.f.f.w','vfwcvtbf16.f.f.v',
        { Zvfbfwma }
        'vfwmaccbf16.vv','vfwmaccbf16.vf',
        { older names of vector instructions }
        'vle1.v','vse1.v','vfredsum.vs','vfwredsum.vs','vpopc.m','vmornot.mm','vmandnot.mm',
        { no extension }
        'fence.tso','unimp','sfence.vma','dret'
