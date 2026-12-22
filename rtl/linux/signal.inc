{
    This file is part of the Free Pascal run time library.
    Copyright (c) 1999-2000 by Jonas Maebe,
    member of the Free Pascal development team.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{$packrecords C}

{********************
      Signal
********************}

Const
  { For sending a signal }
{$if defined(CPUSPARC) or defined(CPUSPARC64)}
  SA_ONSTACK   = 1;
  SA_RESTART   = 2;
  SA_RESETHAND = 4;
  SA_NOCLDSTOP = 8;
  SA_NODEFER   = $20;
  SA_NOCLDWAIT = $100;
  SA_SIGINFO   = $200;

  SA_NOMASK    = SA_NODEFER;
  SA_ONESHOT   = SA_RESETHAND;

  SIG_BLOCK   = 1;
  SIG_UNBLOCK = 2;
  SIG_SETMASK = 4;
{$else : not (CPUSPARC or CPUSPARC64)}
{$ifdef CPUMIPS}
  SA_NOCLDSTOP = 1;
  SA_NOCLDWAIT = $10000;
  SA_SIGINFO   = 8;
  SIG_BLOCK   = 1;
  SIG_UNBLOCK = 2;
  SIG_SETMASK = 3;
{$else CPUMIPS}
  SA_NOCLDSTOP = 1;
  SA_NOCLDWAIT = 2;
  SA_SIGINFO   = 4;
  SIG_BLOCK   = 0;
  SIG_UNBLOCK = 1;
  SIG_SETMASK = 2;
{$endif CPUMIPS}
  SA_RESTORER  = $04000000;
  SA_ONSTACK   = $08000000;
  SA_RESTART   = $10000000;
  SA_INTERRUPT = $20000000;
  SA_NODEFER   = $40000000;
  SA_RESETHAND = $80000000;

  SA_NOMASK    = SA_NODEFER;
  SA_ONESHOT   = SA_RESETHAND;

{$endif not (CPUSPARC or CPUSPARC64) }

  SIG_DFL = 0 ;
  SIG_IGN = 1 ;
  SIG_ERR = -1 ;

{$if defined(CPUSPARC) or defined(CPUSPARC64)}
  SIGHUP     = 1;
  SIGINT     = 2;
  SIGQUIT    = 3;
  SIGILL     = 4;
  SIGTRAP    = 5;
  SIGABRT    = 6;
  SIGIOT     = 6;
  SIGEMT     = 7;
  SIGFPE     = 8;
  SIGKILL    = 9;
  SIGBUS     = 10;
  SIGSEGV    = 11;
  SIGSYS     = 12;
  SIGPIPE    = 13;
  SIGALRM    = 14;
  SIGTERM    = 15;
  SIGURG     = 16;
  SIGSTOP    = 17;
  SIGTSTP    = 18;
  SIGCONT    = 19;
  SIGCHLD    = 20;
  SIGTTIN    = 21;
  SIGTTOU    = 22;
  SIGIO      = 23;
  SIGPOLL    = SIGIO;
  SIGXCPU    = 24;
  SIGXFSZ    = 25;
  SIGVTALRM  = 26;
  SIGPROF    = 27;
  SIGWINCH   = 28;
  SIGLOST    = 29;
  SIGPWR     = SIGLOST;
  SIGUSR1    = 30;
  SIGUSR2    = 31;
{$else defined(CPUSPARC) or defined(CPUSPARC64)}
  SIGHUP     = 1;
  SIGINT     = 2;
  SIGQUIT    = 3;
  SIGILL     = 4;
  SIGTRAP    = 5;
  SIGABRT    = 6;
  SIGIOT     = 6;
  SIGFPE     = 8;
  SIGKILL    = 9;
  SIGSEGV    = 11;
  SIGPIPE    = 13;
  SIGALRM    = 14;
  SIGTERM    = 15;
{$ifdef CPUMIPS}
  SIGEMT     = 7;
  SIGBUS     = 10;
  SIGSYS     = 12;
  SIGUSR1    = 16;
  SIGUSR2    = 17;
  SIGCHLD    = 18;
  SIGPWR     = 19;
  SIGWINCH   = 20;
  SIGURG     = 21;
  SIGIO      = 22;
  SIGPOLL    = 22;
  SIGSTOP    = 23;
  SIGTSTP    = 24;
  SIGCONT    = 25;
  SIGTTIN    = 26;
  SIGTTOU    = 27;
  SIGVTALRM  = 28;
  SIGPROF    = 29;
  SIGXCPU    = 30;
  SIGXFSZ    = 31;
{$else not CPUMIPS}
  SIGBUS     = 7;
  SIGUSR1    = 10;
  SIGUSR2    = 12;
  SIGSTKFLT  = 16;
  SIGCHLD    = 17;
  SIGCONT    = 18;
  SIGSTOP    = 19;
  SIGTSTP    = 20;
  SIGTTIN    = 21;
  SIGTTOU    = 22;
  SIGURG     = 23;
  SIGXCPU    = 24;
  SIGXFSZ    = 25;
  SIGVTALRM  = 26;
  SIGPROF    = 27;
  SIGWINCH   = 28;
  SIGIO      = 29;
  SIGPOLL    = SIGIO;
  SIGPWR     = 30;
  SIGUNUSED  = 31;
{$endif not CPUMIPS}
{$endif defined(CPUSPARC) or defined(CPUSPARC64)}

{ si_code field values for tsiginfo.si_code when si_signo = SIGFPE }
const
  FPE_INTDIV = 1; { integer divide by zero }
  FPE_INTOVF = 2; { integer overflow }
  FPE_FLTDIV = 3; { floating point divide by zero }
  FPE_FLTOVF = 4; { floating point overflow }
  FPE_FLTUND = 5; { floating point underflow }
  FPE_FLTRES = 6; { floating point inexact result }
  FPE_FLTINV = 7; { floating point invalid operation }
  FPE_FLTSUB = 8; { floating point subscript out of range }

{ si_code field values for any signal }
  SI_USER    = 0;   { sent by kill, sigsend, raise }
  SI_KERNEL  = $80; { sent by the kernel }
  SI_QUEUE   = -1;  { sent by sigqueue }
{$ifdef CPUMIPS}
  SI_TIMER   = -3;  { sent by timer expiration }
  SI_MESGQ   = -4;  { sent by real time mesq state change }
  SI_ASYNCIO = -2;  { sent by AIO completion }
{$else CPUMIPS}
  SI_TIMER   = -2;  { sent by timer expiration }
  SI_MESGQ   = -3;  { sent by real time mesq state change }
  SI_ASYNCIO = -4;  { sent by AIO completion }
{$endif CPUMIPS}
  SI_SIGIO   = -5;  { sent by queued SIGIO }
  SI_TKILL   = -6;  { sent by tkill system call }

{ si_code field values when si_signo = SIGILL }
  ILL_ILLOPC = 1; { illegal opcode }
  ILL_ILLOPN = 2; { illegal operand }
  ILL_ILLADR = 3; { illegal addressing mode }
  ILL_ILLTRP = 4; { illegal trap }
  ILL_PRVOPC = 5; { privileged opcode }
  ILL_PRVREG = 6; { privileged register }
  ILL_COPROC = 7; { coprocessor error }
  ILL_BADSTK = 8; { internal stack error }

{ si_code field values when si_signo = SIGSEGV }
  SEGV_MAPERR = 1; { address not mapped to object }
  SEGV_ACCERR = 2; { invalid permissions for mapped object }

{ si_code field values when si_signo = SIGBUS }
  BUS_ADRALN = 1; { invalid address alignment }
  BUS_ADRERR = 2; { non-existent physical address }
  BUS_OBJERR = 3; { object specific hardware error }

{ si_code field values when si_signo = SIGTRAP }
  TRAP_BRKPT = 1; { process breakpoint }
  TRAP_TRACE = 2; { process trace trap }

{ si_code field values when si_signo = SIGCHLD }
  CLD_EXITED    = 1; { child has exited }
  CLD_KILLED    = 2; { child was killed }
  CLD_DUMPED    = 3; { child terminated abnormally }
  CLD_TRAPPED   = 4; { traced child has trapped }
  CLD_STOPPED   = 5; { child has stopped }
  CLD_CONTINUED = 6; { stopped child has continued }

{ si_code field values when si_signo = SIGPOLL }
  POLL_IN  = 1; { data input available }
  POLL_OUT = 2; { output buffers available }
  POLL_MSG = 3; { input message available }
  POLL_ERR = 4; { i/o error }
  POLL_PRI = 5; { high priority input available }
  POLL_HUP = 6; { device disconnected }

const
  { siginfo_t has 128 bytes; on 64 bit targets _sifields is 8 byte aligned and
    starts at offset 16 instead of 12 }
{$ifdef cpu64}
  SI_PAD_SIZE   = ((128 div sizeof(longint)) - 4);
{$else}
  SI_PAD_SIZE   = ((128 div sizeof(longint)) - 3);
{$endif}

type
  sigset_t = array[0..wordsinsigset-1] of cuLong;
  tsigset  = sigset_t;
  sigset   = sigset_t;
  psigset  = ^tsigset;

  psiginfo = ^tsiginfo;
  tsiginfo = record
       si_signo : longint;
{$ifdef CPUMIPS}
       si_code : longint;
       si_errno : longint;
{$else not CPUMIPS}
       si_errno : longint;
       si_code : longint;
{$endif not CPUMIPS}
       _sifields : record
           case longint of
              0 : ( _pad : array[0..(SI_PAD_SIZE)-1] of longint );
              1 : ( _kill : record
                   _pid : pid_t;
                   _uid : uid_t;
                end );
              2 : ( _timer : record
                   case longint of
                     0 : ( _timer1 : dword;
                           _timer2 : dword );
                     1 : ( _tid : longint;
                           _overrun : longint;
                           _sigval : pointer );
                end );
              3 : ( _rt : record
                   _pid : pid_t;
                   _uid : uid_t;
                   _sigval : pointer;
                end );
              4 : ( _sigchld : record
                   _pid : pid_t;
                   _uid : uid_t;
                   _status : longint;
                   _utime : clock_t;
                   _stime : clock_t;
                end );
              5 : ( _sigfault : record
                   _addr : pointer;
                end );
              6 : ( _sigpoll : record
                   { __ARCH_SI_BAND_T: long, int on sparc64 }
{$ifdef cpusparc64}
                   _band : cint;
{$else}
                   _band : clong;
{$endif}
                   _fd : longint;
                end );
           end;
    end;

{ CPU dependent TSigContext }
{$i sighndh.inc}

type
  signalhandler_t = procedure(signal: longint); cdecl;
  sigactionhandler_t = procedure(signal: longint; info: psiginfo; context: psigcontext); cdecl;
  sigrestorerhandler_t = procedure; cdecl;

  signalhandler = signalhandler_t;
  sigactionhandler = sigactionhandler_t;
  sigrestorerhandler = sigrestorerhandler_t;
  tsignalhandler = signalhandler_t;
  tsigactionhandler = sigactionhandler_t;
  tsigrestorerhandler = sigrestorerhandler_t;

  psigactionrec = ^sigactionrec;

{$ifdef FPC_USE_LIBC}  // libc order is different ?
  sigactionrec = record
    sa_handler: sigactionhandler_t;
    sa_mask: sigset_t;
    sa_flags: cint;
    sa_restorer: sigrestorerhandler_t;
  end;
{$else}
  {$ifdef cpumips}
  sigactionrec = record
    sa_flags: cuint;
    sa_handler: sigactionhandler_t;
    sa_mask: sigset_t;
    sa_restorer: sigrestorerhandler_t; { Doesn't seem to exist on MIPS }
    sa_resv :  array [0..0] of cint;
  end;
  {$else not mips}
  {$if defined(cpuriscv32) or defined(cpuriscv64) or defined(cpuloongarch64)}
  sigactionrec = record
    sa_handler: sigactionhandler_t;
    sa_flags: culong;
    sa_mask: sigset_t;
    sa_restorer: sigrestorerhandler_t; { only for source compatibility, not in the kernel's record }
  end;
  {$else}
  sigactionrec = record
    sa_handler: sigactionhandler_t;
    sa_flags: culong;
    sa_restorer: sigrestorerhandler_t;
    sa_mask: sigset_t;
  end;
  {$endif}
  {$endif not mips}
{$endif}
