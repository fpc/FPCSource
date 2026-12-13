{

    This file is part of the Free Pascal run time library.
    Copyright (c) 2016 by the Free Pascal development team.

    CPU specific system unit header file

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{$ifdef FPUFD}
type
  TNativeFPUControlWord = record
    cw: sizeuint;
    rndmode: dword;
    { riscv has no exception enable bits, this is the softfloat exception mask
      (TFPUExceptionMask) of the thread }
    exceptionmask: dword;
  end;
{$else}
  {$define FPC_SYSTEM_FPUCW_IMMUTABLE}
{$endif}
