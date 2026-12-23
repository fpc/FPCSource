{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2019 by Jeppe Johansen.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}


{******************************************************************************
                        Shared library start/halt
 ******************************************************************************}

procedure LibExit; external name 'FPC_LIB_EXIT';

procedure __FPC_shared_lib_start(argc : dword;argv,envp : pointer); cdecl;
  begin

    operatingsystem_parameter_argc:=argc;    { Copy the argument count      }
    operatingsystem_parameter_argv:=argv;    { Copy the argument pointer    }
    operatingsystem_parameter_envp:=envp;    { Copy the environment pointer }
    CheckStartParameters;
    initialstkptr:=get_frame;

    PASCALMAIN;
  end;

{ versions of the GNU C library do not look at DT_INIT and DT_FINI on RISC-V: a
  library starts and stops through .init_array and .fini_array }
procedure _FPC_shared_lib_start; assembler; nostackframe; public name 'FPC_SHARED_LIB_START'; public name '_start';
  asm
    .L_FPC_shared_lib_start:
    .section ".init_array","aw"
    .dc.a .L_FPC_shared_lib_start
    .section ".fini_array","aw"
    .dc.a LibExit
    .text
    jal x0, __FPC_shared_lib_start
  end;

{ this routine is only called when the halt() routine of the RTL embedded in
  the shared library is called }
procedure _FPC_shared_lib_haltproc(e:longint); cdecl; assembler; public name '_haltproc';
  asm
.L1:
    addi  a7, x0, 94
    ecall
    jal x0, .L1
  end;
