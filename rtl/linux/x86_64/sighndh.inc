{
    This file is part of the Free Pascal run time library.
    Copyright (c) 1999-2000 by Jonas Maebe,
    member of the Free Pascal development team.

    TSigcontext

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{$packrecords C}

type
  Pfpstate = ^Tfpstate;
  Tfpstate = record
    cwd,
    swd,
    twd,    // Note this is not the same as the 32bit/x87/FSAVE twd
    fop : word;
    rip,
    rdp : qword;
    mxcsr,
    mxcsr_mask : dword;
    st_space : array[0..31] of dword;  // 8*16 bytes for each FP-reg
    xmm_space : array[0..63] of dword; // 16*16 bytes for each XMM-reg
    reserved2 : array[0..23] of dword;
  end;

  stack_t = record
    ss_sp : pointer;
    ss_flags : cint;
    ss_size : size_t;
  end;

  { The third parameter of a signal handler installed with SA_SIGINFO points
    to the struct ucontext of the kernel (uc_flags, uc_link, uc_stack,
    uc_mcontext, uc_sigmask). TSigContext starts with the fields before
    uc_mcontext, so the following fields are the ones of uc_mcontext, the
    struct sigcontext of the kernel (arch/x86/include/uapi/asm/sigcontext.h) }
  PSigContext = ^TSigContext;
  TSigContext = record
    uc_flags : culong;
    uc_link : pointer;
    uc_stack : stack_t;
    { uc_mcontext }
    r8,
    r9,
    r10,
    r11,
    r12,
    r13,
    r14,
    r15,
    rdi,
    rsi,
    rbp,
    rbx,
    rdx,
    rax,
    rcx,
    rsp,
    rip,
    eflags : qword;
    cs,
    gs,
    fs,
    ss : word;                // only set if uc_flags contains UC_SIGCONTEXT_SS
    err,
    trapno,
    oldmask,
    cr2 : qword;
    fpstate : Pfpstate;       // zero when no FPU context */
    reserved1 : array[0..7] of qword;
  end;


