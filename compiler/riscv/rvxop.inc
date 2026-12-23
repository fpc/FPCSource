{
    Copyright (c) 2026 by the Free Pascal development team

    RiscV instructions of further extensions: opcodes, in the order of rvxatt.inc
    The names and their extensions are from https://github.com/riscv/riscv-opcodes,
    commit a97ddb2afb3
    taicpu.spilling_get_operation_type has ranges of them: a new one needs an answer there

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
        { Zicond }
        A_CZERO_EQZ,A_CZERO_NEZ,
        { Zicbom }
        A_CBO_CLEAN,A_CBO_FLUSH,A_CBO_INVAL,
        { Zicboz }
        A_CBO_ZERO,
        { Zicbop }
        A_PREFETCH_I,A_PREFETCH_R,A_PREFETCH_W,
        { Zawrs }
        A_WRS_NTO,A_WRS_STO,
        { Zihintntl }
        A_NTL_P1,A_NTL_PALL,A_NTL_S1,A_NTL_ALL,
        { Zabha }
        A_AMOSWAP_B,A_AMOADD_B,A_AMOXOR_B,A_AMOAND_B,A_AMOOR_B,A_AMOMIN_B,A_AMOMAX_B,A_AMOMINU_B,
        A_AMOMAXU_B,A_AMOSWAP_H,A_AMOADD_H,A_AMOXOR_H,A_AMOAND_H,A_AMOOR_H,A_AMOMIN_H,A_AMOMAX_H,
        A_AMOMINU_H,A_AMOMAXU_H,
        { Zacas }
        A_AMOCAS_W,A_AMOCAS_D,
{$ifdef RISCV64}
        A_AMOCAS_Q,
{$endif RISCV64}
        { Zabha with Zacas }
        A_AMOCAS_B,A_AMOCAS_H,
        { Zicfiss }
        A_SSPUSH,A_SSPOPCHK,A_SSRDP,A_SSAMOSWAP_W,
{$ifdef RISCV64}
        A_SSAMOSWAP_D,
{$endif RISCV64}
        { Zicfilp }
        A_LPAD,
        { Zbkb }
        A_PACK,A_PACKH,A_BREV8,
{$ifdef RISCV64}
        A_PACKW,
{$endif RISCV64}
{$ifdef RISCV32}
        A_ZIP,A_UNZIP,
{$endif RISCV32}
        { Zbkx }
        A_XPERM4,A_XPERM8,
        { Zknd }
{$ifdef RISCV64}
        A_AES64DSM,A_AES64DS,A_AES64KS1I,A_AES64IM,A_AES64KS2,
{$endif RISCV64}
{$ifdef RISCV32}
        A_AES32DSMI,A_AES32DSI,
{$endif RISCV32}
        { Zkne }
{$ifdef RISCV64}
        A_AES64ESM,A_AES64ES,
{$endif RISCV64}
{$ifdef RISCV32}
        A_AES32ESMI,A_AES32ESI,
{$endif RISCV32}
        { Zknh }
        A_SHA256SUM0,A_SHA256SUM1,A_SHA256SIG0,A_SHA256SIG1,
{$ifdef RISCV64}
        A_SHA512SUM0,A_SHA512SUM1,A_SHA512SIG0,A_SHA512SIG1,
{$endif RISCV64}
{$ifdef RISCV32}
        A_SHA512SUM0R,A_SHA512SUM1R,A_SHA512SIG0L,A_SHA512SIG0H,A_SHA512SIG1L,A_SHA512SIG1H,
{$endif RISCV32}
        { Zksed }
        A_SM4ED,A_SM4KS,
        { Zksh }
        A_SM3P0,A_SM3P1,
        { Zfhmin }
        A_FLH,A_FSH,A_FCVT_S_H,A_FCVT_H_S,A_FMV_X_H,A_FMV_H_X,
        { Zfhmin with D }
        A_FCVT_D_H,A_FCVT_H_D,
        { Zfh }
        A_FMADD_H,A_FMSUB_H,A_FNMSUB_H,A_FNMADD_H,A_FADD_H,A_FSUB_H,A_FMUL_H,A_FDIV_H,A_FSQRT_H,
        A_FSGNJ_H,A_FSGNJN_H,A_FSGNJX_H,A_FMIN_H,A_FMAX_H,A_FEQ_H,A_FLT_H,A_FLE_H,A_FCLASS_H,
        A_FCVT_W_H,A_FCVT_WU_H,A_FCVT_H_W,A_FCVT_H_WU,A_FMV_H,A_FABS_H,A_FNEG_H,
{$ifdef RISCV64}
        A_FCVT_L_H,A_FCVT_LU_H,A_FCVT_H_L,A_FCVT_H_LU,
{$endif RISCV64}
        { Zfbfmin }
        A_FCVT_BF16_S,A_FCVT_S_BF16,
        { Q }
        A_FMADD_Q,A_FMSUB_Q,A_FNMSUB_Q,A_FNMADD_Q,A_FADD_Q,A_FSUB_Q,A_FMUL_Q,A_FDIV_Q,A_FSQRT_Q,
        A_FSGNJ_Q,A_FSGNJN_Q,A_FSGNJX_Q,A_FCVT_S_Q,A_FCVT_Q_S,A_FCVT_D_Q,A_FCVT_Q_D,A_FCVT_W_Q,
        A_FCVT_WU_Q,A_FCVT_Q_W,A_FCVT_Q_WU,A_FMV_Q,A_FABS_Q,
{$ifdef RISCV64}
        A_FCVT_L_Q,A_FCVT_LU_Q,A_FCVT_Q_L,A_FCVT_Q_LU,
{$endif RISCV64}
        { Q with Zfhmin }
        A_FCVT_Q_H,A_FCVT_H_Q,
        { H }
        A_HFENCE_VVMA,A_HFENCE_GVMA,A_HLV_B,A_HLV_BU,A_HLV_H,A_HLV_HU,A_HLVX_HU,A_HLV_W,A_HLVX_WU,
        A_HSV_B,A_HSV_H,A_HSV_W,
{$ifdef RISCV64}
        A_HLV_WU,A_HLV_D,A_HSV_D,
{$endif RISCV64}
        { Svinval }
        A_SINVAL_VMA,A_SFENCE_W_INVAL,A_SFENCE_INVAL_IR,
        { Svinval with H }
        A_HINVAL_VVMA,A_HINVAL_GVMA,
        { Smrnmi }
        A_MNRET,
        { Ssctr }
        A_SCTRCLR,
        { Zvfbfmin }
        A_VFNCVTBF16_F_F_W,A_VFWCVTBF16_F_F_V,
        { Zvfbfwma }
        A_VFWMACCBF16_VV,A_VFWMACCBF16_VF,
        { older names of vector instructions }
        A_VLE1_V,A_VSE1_V,A_VFREDSUM_VS,A_VFWREDSUM_VS,A_VPOPC_M,A_VMORNOT_MM,A_VMANDNOT_MM,
        { no extension }
        A_FENCE_TSO,A_UNIMP,A_SFENCE_VMA,A_DRET
