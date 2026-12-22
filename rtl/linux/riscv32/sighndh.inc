{
    This file is part of the Free Pascal run time library.
    Copyright (c) 1999-2000 by Jonas Maebe,
    member of the Free Pascal development team.

    TSigContext and associated structures.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{$packrecords C}

type
  PSigContext = ^TSigContext;
  TSigContext = record
    pc : cULong;
    { the integer registers x1..x31; x0 is always zero }
    regs : array[1..31] of cULong;
    { the floating point registers and fcsr, in the size of the widest
      registers (the Q extension) }
    fpregs : array[0..131] of cUInt;
  end;

  stack_t = record
    ss_sp : pointer;
    ss_flags : cInt;
    ss_size : size_t;
  end;

  PUContext = ^TUContext;
  TUContext = record
    uc_flags : cULong;
    uc_link : PUContext;
    uc_stack : stack_t;
    uc_sigmask : sigset_t;
    {$if sizeof(sigset_t)<128}
    { the kernel reserves 1024 bits for the signal mask }
    __unused : array[1..128-sizeof(sigset_t)] of byte;
    {$endif}
    { in the kernel's record, uc_mcontext is aligned to 16 bytes }
    __pad : array[1..3] of cULong;
    uc_mcontext : TSigContext;
  end;
