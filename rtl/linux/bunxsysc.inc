{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2002 by Marco van de Voort

    Calls needed for the baseunix unit, but not for system.
    Some calls that can be used for both Linux and *BSD will be
    moved to a /unix/ includedfile later.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{$i time64.inc}

Function fpKill(Pid:pid_t;Sig:cint):cint;
{
  Send signal 'sig' to a process, or a group of processes.
  If Pid >  0 then the signal is sent to pid
     pid=-1                         to all processes except process 1
     pid < -1                         to process group -pid
  Return value is zero, except for case three, where the return value
  is the number of processes to which the signal was sent.
}

begin
 fpkill:=do_syscall(syscall_nr_kill,TSysParam(pid),TSysParam(sig));
// if kill<0 THEN
//  Kill:=0;
end;

Function fpSigPending(var nset: TSigSet):cint;
{
  Allows examination of pending signals. The signal mask of pending
  signals is set in SSet
}
begin
  fpsigpending:=do_syscall(syscall_nr_rt_sigpending,TSysParam(@nset),TSysParam(KERNEL_SIGSET_SIZE));
end;

function fpsigsuspend(const sigmask:TSigSet):cint;
{
 Set the signal mask with Mask, and suspend the program until a signal
 is received.
}

begin
  fpsigsuspend:= do_syscall(syscall_nr_rt_sigsuspend,TSysParam(@sigmask),TSysParam(KERNEL_SIGSET_SIZE));
end;

function fpsigtimedwait(const sigset:TSigSet;info:Psiginfo;timeout:Ptimespec):cint;
{$if defined(FPC_LINUX_SYSCALL_TIME64) and not defined(FPC_TIME_BITS64)}
var
  kts : kernel_timespec;
{$endif}
begin
{$if defined(FPC_TIME_BITS64)}
  { timespec has the layout of struct __kernel_timespec }
  FpSigTimedWait:=do_syscall(syscall_nr_rt_sigtimedwait_time64,
                             Tsysparam(@sigset),
                             Tsysparam(info),
                             Tsysparam(timeout),
                             Tsysparam(KERNEL_SIGSET_SIZE));
{$elseif defined(FPC_LINUX_SYSCALL_TIME64)}
  FpSigTimedWait:=do_syscall(syscall_nr_rt_sigtimedwait_time64,
                             Tsysparam(@sigset),
                             Tsysparam(info),
                             Tsysparam(time64_ts_to_kts(timeout,kts)),
                             Tsysparam(KERNEL_SIGSET_SIZE));
{$else}
  FpSigTimedWait:=do_syscall(syscall_nr_rt_sigtimedwait,
                             Tsysparam(@sigset),
                             Tsysparam(info),
                             Tsysparam(timeout),
                             Tsysparam(KERNEL_SIGSET_SIZE));
{$endif}
end;


{$ifdef FPC_TIME_BITS64}
{ setitimer and getitimer have no time64 version, the kernel always uses
  struct __kernel_old_timeval, so the values have to be converted }
Function FpSetITimer(which : cint; value : PItimerVal; ovalue : PItimerVal): cint;
var
  kvalue, kovalue : kernel_old_itimerval;
  pkvalue : pkernel_old_itimerval;
Begin
  pkvalue:=nil;
  if assigned(value) then
    begin
      if not time64_timeval_to_old(value^.it_interval,kvalue.it_interval) or
         not time64_timeval_to_old(value^.it_value,kvalue.it_value) then
        exit(-1);
      pkvalue:=@kvalue;
    end;
  FpSetITimer:=Do_Syscall(syscall_nr_setitimer,TSysParam(which),TSysParam(pkvalue),TSysParam(@kovalue));
  if (FpSetITimer=0) and assigned(ovalue) then
    begin
      time64_old_to_timeval(kovalue.it_interval,ovalue^.it_interval);
      time64_old_to_timeval(kovalue.it_value,ovalue^.it_value);
    end;
End;

Function FpGetITimer(which : cint; value : PItimerVal): cint;
var
  kvalue : kernel_old_itimerval;
Begin
  if not assigned(value) then
    exit(Do_Syscall(syscall_nr_getitimer,TSysParam(which),TSysParam(nil)));
  FpGetITimer:=Do_Syscall(syscall_nr_getitimer,TSysParam(which),TSysParam(@kvalue));
  if FpGetITimer=0 then
    begin
      time64_old_to_timeval(kvalue.it_interval,value^.it_interval);
      time64_old_to_timeval(kvalue.it_value,value^.it_value);
    end;
End;
{$else FPC_TIME_BITS64}
Function FpSetITimer(which : cint; value : PItimerVal; ovalue : PItimerVal): cint;

Begin
  FpSetITimer:=Do_Syscall(syscall_nr_setitimer,TSysParam(which),TSysParam(value),TSysParam(ovalue));
End;

Function FpGetITimer(which : cint; value : PItimerVal): cint;

Begin
  FpGetITimer:=Do_Syscall(syscall_nr_getitimer,TSysParam(which),TSysParam(value));
End;
{$endif FPC_TIME_BITS64}

Function fpalarm(Seconds: cuint):cuint;

Var it,oitv : Itimerval;
    retval  : cuint;

Begin
 it.it_interval.tv_sec:=0;
 it.it_interval.tv_usec:=0;
 it.it_value.tv_usec:=0;
 it.it_value.tv_sec:=seconds;
 If FpSetITimer(ITIMER_REAL,@it,@oitv)<0 Then
   Exit(0);                     // different from *BSD!

 retval:= oitv.it_value.tv_sec;
 if oitv.it_value.tv_usec<>0 Then
   inc(retval);
 fpAlarm:=retval;
End;

// The following versions are for internal use _ONLY_
// This because it works for the first 32 signals _ONLY_, but that
// is enough since they are depreciated, and for legacy applications
// anyway.

function sigblock(mask:cuint):cint;

var nset,oset: TSigSet;

begin
 fpsigemptyset(nset);
 // fpsigaddset(nset,mask);   needs _mask_
 nset[0]:=mask;
 sigblock:= fpsigprocmask(SIG_BLOCK,@nset,@oset);   // SIG_BLOCK=1
 if sigblock=0 Then
  sigblock:=oset[0];
end;

function sigpause(sigmask:cint):cint;

var nset: TSigSet;

begin
 fpsigemptyset(nset);
 nset[0]:=sigmask;
 sigpause:= fpsigsuspend(nset);
end;

function fppause:cint;

begin
  fppause:=sigpause(sigblock(cuint(0)));
end;

function fpsleep(seconds:cuint):cuint;
{see comments in libc}

var time_to_sleep,time_remaining : timespec;
    nset,oset  : TSigSet;
    oerrno     : cint;
    oact       : sigactionrec;

begin
        time_to_sleep.tv_sec := seconds;
        time_to_sleep.tv_nsec := 0;
         fpsigemptyset(nset);
         fpsigaddset  (nset,SIGCHLD);
         if fpsigprocmask(SIG_BLOCK,@nset,@oset)=-1 Then
          exit(cuint(-1));
        if fpsigismember(oset,SIGCHLD)<>0 Then
          Begin
            fpsigemptyset(nset);
            fpsigaddset  (nset,SIGCHLD);
            if fpsigaction(SIGCHLD,NIL,@oact)<0 Then
              begin
                oerrno:=fpgeterrno;
                fpsigprocmask(SIG_SETMASK,@oset,NIL);
                fpseterrno(oerrno);
                exit(cuint(-1));
              End;
            if oact.sa_handler=SigActionhandler(SIG_IGN) Then
             Begin
               fpsleep:=fpnanosleep(@time_to_sleep, @time_remaining);
               oerrno:=fpgeterrno;
               fpsigprocmask(SIG_SETMASK,@oset,NIL);
               fpseterrno(oerrno);
             End
            Else
             Begin
               fpsigprocmask(SIG_SETMASK,@oset,NIL);
               fpsleep:=fpnanosleep(@time_to_sleep, @time_remaining)
             End;
          end
        else
            fpsleep:=fpnanosleep(@time_to_sleep, @time_remaining);
        if fpsleep<>0 Then
         if time_remaining.tv_nsec>=500000000 Then
          inc(fpsleep);
End;

function fpuname(var name:utsname):cint; [public,alias:'FPC_SYSC_UNAME'];

begin
  fpuname:=Do_Syscall(syscall_nr_uname,TSysParam(@name));
end;

Function fpGetDomainName(Name:PAnsiChar; NameLen:size_t):cint;

Var
        srec  : utsname;
        tsize : size_t;
Begin
        if fpuname(srec)<0 Then
          exit(-1);
        tsize:=strlen(@srec.domain[0]);
        if tsize>(namelen-1) Then
         tsize:=namelen-1;
        move(srec.domain[0],name[0],tsize);
        name[namelen-1]:=#0;
        fpgetDomainName:=0;
End;

function fpGetHostName(Name:PAnsiChar; NameLen:size_t):cint;

Var
        srec  : utsname;
        tsize : size_t;
begin
        if fpuname(srec)<0 Then
          exit(-1);
        tsize:=strlen(@srec.nodename[0]);
        if tsize>(namelen-1) Then
         tsize:=namelen-1;
        move(srec.nodename[0],name[0],tsize);
        name[namelen-1]:=#0;
        fpgethostName:=0;
End;

const WAIT_ANY = -1;

function fpwait(var stat_loc:cint): pid_t;
{
  Waits until a child with PID Pid exits, or returns if it is exited already.
  Any resources used by the child are freed.
  The exit status is reported in the adress referred to by Status. It should
  be a longint.
}

begin // actually a wait4() call with 4th arg 0.
{$if defined(use_waitid_syscall)}
 fpWait:=fpwaitpid(WAIT_ANY,@Stat_loc,0);
{$else}
 fpWait:=do_syscall(syscall_nr_Wait4,WAIT_ANY,TSysParam(@Stat_loc),0,0);
{$endif}
end;

//function fpgetpid : pid_t;

// begin
//  fpgetpid:=do_syscall(syscall_nr_getpid);
// end;

function fpgetppid : pid_t;

begin
 fpgetppid:=do_syscall(syscall_nr_getppid);
end;

function fpgetuid : uid_t;

begin
{$ifdef FPC_LINUX_ID32_SYSCALLS}
 fpgetuid:=do_syscall(syscall_nr_getuid32);
{$else}
 fpgetuid:=do_syscall(syscall_nr_getuid);
{$endif}
end;

function fpgeteuid : uid_t;

begin
{$ifdef FPC_LINUX_ID32_SYSCALLS}
 fpgeteuid:=do_syscall(syscall_nr_geteuid32);
{$else}
 fpgeteuid:=do_syscall(syscall_nr_geteuid);
{$endif}
end;

function fpgetgid : gid_t;

begin
{$ifdef FPC_LINUX_ID32_SYSCALLS}
 fpgetgid:=do_syscall(syscall_nr_getgid32);
{$else}
 fpgetgid:=do_syscall(syscall_nr_getgid);
{$endif}
end;

function fpgetegid : gid_t;

begin
{$ifdef FPC_LINUX_ID32_SYSCALLS}
 fpgetegid:=do_syscall(syscall_nr_getegid32);
{$else}
 fpgetegid:=do_syscall(syscall_nr_getegid);
{$endif}
end;

function fpsetuid(uid : uid_t): cint;

begin
{$ifdef FPC_LINUX_ID32_SYSCALLS}
 fpsetuid:=do_syscall(syscall_nr_setuid32,uid);
{$else}
 fpsetuid:=do_syscall(syscall_nr_setuid,uid);
{$endif}
end;

function fpsetgid(gid : gid_t): cint;

begin
{$ifdef FPC_LINUX_ID32_SYSCALLS}
 fpsetgid:=do_syscall(syscall_nr_setgid32,gid);
{$else}
 fpsetgid:=do_syscall(syscall_nr_setgid,gid);
{$endif}
end;

// type tgrparr=array[0..0] of gid_t;

function fpgetgroups(gidsetsize : cint; var grouplist:tgrparr): cint;

begin
{$ifdef FPC_LINUX_ID32_SYSCALLS}
 fpgetgroups:=do_syscall(syscall_nr_getgroups32,gidsetsize,TSysParam(@grouplist));
{$else}
 fpgetgroups:=do_syscall(syscall_nr_getgroups,gidsetsize,TSysParam(@grouplist));
{$endif}
end;

function fpgetpgrp : pid_t;

begin
{$if defined(generic_linux_syscalls)}
 fpgetpgrp:=do_syscall(syscall_nr_getpgid,0);
{$else}
 fpgetpgrp:=do_syscall(syscall_nr_getpgrp);
{$endif}
end;

function fpsetsid : pid_t;

begin
 fpsetsid:=do_syscall(syscall_nr_setsid);
end;

function fpgetsid (pid:TPid): pid_t;

begin
 fpgetsid:=do_syscall(syscall_nr_getsid,pid);
end;

Function fpumask(cmask:mode_t):mode_t;
{
  Sets file creation mask to (Mask and 0777 (octal) ), and returns the
  previous value.
}
begin
 fpumask:=Do_syscall(syscall_nr_umask,cmask);
end;

Function fplink(existing:PAnsiChar;newone:PAnsiChar):cint;
{
  Creates a hard link from new to old.
  In effect, new will be the same file as old.
}
begin
{$if defined(generic_linux_syscalls)}
  fpLink:=Do_Syscall(syscall_nr_linkat,AT_FDCWD,TSysParam(existing),AT_FDCWD,TSysParam(newone),0);
{$else}
  fpLink:=Do_Syscall(syscall_nr_link,TSysParam(existing),TSysParam(newone));
{$endif}
end;

Function fpmkfifo(path:PAnsiChar;mode:mode_t):cint;

begin

{$if defined(generic_linux_syscalls)}
fpmkfifo:=do_syscall(syscall_nr_mknodat,AT_FDCWD,TSysParam(path),TSysParam(mode or S_IFIFO),TSysParam(0));
{$else}
fpmkfifo:=do_syscall(syscall_nr_mknod,TSysParam(path),TSysParam(mode or S_IFIFO),TSysParam(0));
{$endif}
end;

Function fpchmod(path:PAnsiChar;mode:mode_t):cint;

begin
{$if defined(generic_linux_syscalls)}
  fpchmod:=do_syscall(syscall_nr_fchmodat,AT_FDCWD,TSysParam(path),TSysParam(mode),0);
{$else}
  fpchmod:=do_syscall(syscall_nr_chmod,TSysParam(path),TSysParam(mode));
{$endif}
end;

Function fpchown(path:PAnsiChar;owner:uid_t;group:gid_t):cint;

begin
{$if defined(generic_linux_syscalls)}
  fpChOwn:=do_syscall(syscall_nr_fchownat,AT_FDCWD,TSysParam(path),TSysParam(owner),TSysParam(group),0);
{$elseif defined(FPC_LINUX_ID32_SYSCALLS)}
  fpChOwn:=do_syscall(syscall_nr_chown32,TSysParam(path),TSysParam(owner),TSysParam(group));
{$else}
  fpChOwn:=do_syscall(syscall_nr_chown,TSysParam(path),TSysParam(owner),TSysParam(group));
{$endif}
end;

{$if defined(FPC_LINUX_SYSCALL_TIME64)}

Function fpUtime(path:PAnsiChar;times:putimbuf):cint;
var
  ktsa: tkernel_timespecs;
  pktsa: pointer;
begin
  { times=nil sets both times to the current time }
  pktsa:=nil;
  if assigned(times) then
    begin
      ktsa[0].tv_sec := times^.actime;
      ktsa[0].tv_nsec := 0;
      ktsa[1].tv_sec := times^.modtime;
      ktsa[1].tv_nsec := 0;
      pktsa:=@ktsa;
    end;
  fputime:=do_syscall(syscall_nr_utimensat_time64,AT_FDCWD,TSysParam(path),
                      TSysParam(pktsa),0);
end;

{$elseif defined(generic_linux_syscalls)}

Function fpUtime(path:PAnsiChar;times:putimbuf):cint;
var
  tsa: Array[0..1] of timespec;
begin
  tsa[0].tv_sec := times^.actime;
  tsa[0].tv_nsec := 0;
  tsa[1].tv_sec := times^.modtime;
  tsa[1].tv_nsec := 0;
  fputime:=do_syscall(syscall_nr_utimensat,AT_FDCWD,TSysParam(path),
                      TSysParam(@tsa),0);
end;

{$elseif not defined(NO_SYSCALL_UTIME)}

Function fpUtime(path:PAnsiChar;times:putimbuf):cint;

begin
  fputime:=do_syscall(syscall_nr_utime,TSysParam(path),TSysParam(times));
end;

{$else}

Function fpUtime(path:PAnsiChar;times:putimbuf):cint;
var
  tva: Array[0..1] of timeval;
begin
  tva[0].tv_sec := times^.actime;
  tva[0].tv_usec := 0;
  tva[1].tv_sec := times^.modtime;
  tva[1].tv_usec := 0;
  fputime:=do_syscall(syscall_nr_utimes,TSysParam(path),TSysParam(@tva));
end;

{$endif}

{ on 32 bit systems, we should use the 64 bit time calls }
{$if defined(FPC_LINUX_SYSCALL_TIME64)}
  { only the time64 system call, without fall back }
{$elseif (sizeof(time_t)<=4)}
  { mipsel-android doesn't have them as it is not part of newer android versions anymode }
  {$if not(defined(ANDROID) and defined(CPUMIPSEL))}
    {$define USE_TIME64}
  {$endif  not(defined(ANDROID) and defined(CPUMIPSEL))}
{$endif (sizeof(clong)<=4)}

Function  FpFUtimens   (handle: cint;constref times: TTimespecArr):cint;
{$ifdef USE_TIME64}
var
  tsa: Array[0..1] of timespec;
{$endif USE_TIME64}
begin
{$if defined(FPC_LINUX_SYSCALL_TIME64)}
  FpFUtimens:=do_syscall(syscall_nr_utimensat_time64,handle,TSysParam(nil),TSysParam(@times),0);
{$elseif defined(USE_TIME64)}
  FpFUtimens:=do_syscall(syscall_nr_utimensat_time64,handle,TSysParam(nil),TSysParam(@times),0);
  if (FpFUtimens>=0) or (fpgeterrno<>ESysENOSYS) then
    exit;
  { try 32 bit fall back }
  tsa[0].tv_sec := times[0].tv_sec;
  tsa[0].tv_nsec := times[0].tv_nsec;
  tsa[1].tv_sec := times[1].tv_sec;
  tsa[1].tv_nsec := times[1].tv_nsec;
  FpFUtimens:=do_syscall(syscall_nr_utimensat,handle,TSysParam(nil),TSysParam(@tsa),0);
{$else USE_TIME64}
  FpFUtimens:=do_syscall(syscall_nr_utimensat,handle,TSysParam(nil),TSysParam(@times),0);
{$endif USE_TIME64}
end;


{$ifndef FPC_BASEUNIX_HAS_FPPIPE}
Function fppipe(var fildes : tfildes):cint;

begin
{$if defined(generic_linux_syscalls)}
 fppipe:=do_syscall(syscall_nr_pipe2,TSysParam(@fildes),0);
{$else}
 fppipe:=do_syscall(syscall_nr_pipe,TSysParam(@fildes));
{$endif}
end;
{$endif FPC_BASEUNIX_HAS_FPPIPE}


function fpfcntl(fildes:cint;Cmd:cint;Arg:cint):cint;

begin
 fpfcntl:=do_syscall(syscall_nr_fcntl,fildes,cmd,arg);
end;

function fpfcntl(fildes:cint;Cmd:cint;var Arg:flock):cint;

begin
 fpfcntl:=do_syscall(syscall_nr_fcntl,fildes,cmd,TSysParam(@arg));
end;

{$ifndef cpu64}
{ F_GetLk64, F_SetLk64 and F_SetLkW64 are only supported by the fcntl64 system call }
function fpfcntl(fildes:cint;Cmd:cint;var Arg:flock64):cint;

begin
{$if declared(syscall_nr_fcntl64)}
 fpfcntl:=do_syscall(syscall_nr_fcntl64,fildes,cmd,TSysParam(@arg));
{$else}
 { generic system call interface: syscall_nr_fcntl is fcntl64 on 32 bit targets }
 fpfcntl:=do_syscall(syscall_nr_fcntl,fildes,cmd,TSysParam(@arg));
{$endif}
end;
{$endif}

function fpfcntl(fildes:cint;Cmd:cint):cint;

begin
 fpfcntl:=do_syscall(syscall_nr_fcntl,fildes,cmd);
end;

function fpexecve(path:PAnsiChar;argv:PPAnsiChar;envp:PPAnsiChar):cint;

Begin
  fpexecve:=do_syscall(syscall_nr_Execve,TSysParam(path),TSysParam(argv),TSysParam(envp));
End;

function fpexecv(path:PAnsiChar;argv:PPAnsiChar):cint;

Begin
  fpexecv:=do_syscall(syscall_nr_Execve,TSysParam(path),TSysParam(argv),TSysParam(envp));
End;

function fptimes(var buffer : tms):clock_t;
begin
  fptimes:=Do_syscall(syscall_nr_times,TSysParam(@buffer));
end;

Function fpSelect(N:cint;readfds,writefds,exceptfds:pfdSet;TimeOut:PTimeVal):cint;
{
  Select checks whether the file descriptor sets in readfs/writefs/exceptfs
  have changed.
}
{$if defined(FPC_LINUX_SYSCALL_TIME64)}

var kts : kernel_timespec;
    pkts : pkernel_timespec;
begin
  pkts:=nil;
  if assigned(timeout) then
    begin
      pkts:=@kts;
      { select accepts tv_usec>=1000000, pselect6 does not accept tv_nsec>=10^9 }
      kts.tv_sec := timeout^.tv_sec + timeout^.tv_usec div 1000000;
      kts.tv_nsec := (timeout^.tv_usec mod 1000000) * 1000;
    end;
  fpSelect:=do_syscall(syscall_nr_pselect6_time64,n,
                       tsysparam(readfds),tsysparam(writefds),
                       tsysparam(exceptfds),tsysparam(pkts),0);
  { like select, return the remaining time; it is never larger than the
    requested time, so it always fits }
  if assigned(timeout) then
    time64_kts_to_timeval(kts,timeout);
end;

{$elseif (defined(generic_linux_syscalls) and not defined(NO_SYSCALL_PSELECT6)) or defined(CPUXTENSA)}

var ts : timespec;
    pts : PTimeSpec;
begin
  pts:=nil;
  if assigned(timeout) then
    begin
      pts:=@ts;
      { select accepts tv_usec>=1000000, pselect6 does not accept tv_nsec>=10^9 }
      ts.tv_sec := timeout^.tv_sec + timeout^.tv_usec div 1000000;
      ts.tv_nsec := (timeout^.tv_usec mod 1000000) * 1000;
    end;
  fpSelect:=do_syscall(syscall_nr_pselect6,n,
                       tsysparam(readfds),tsysparam(writefds),
                       tsysparam(exceptfds),tsysparam(pts),0);
  { like select, return the remaining time (SerReadTimeout of the serial unit
    depends on it) }
  if assigned(timeout) then
    begin
      timeout^.tv_sec := ts.tv_sec;
      timeout^.tv_usec := ts.tv_nsec div 1000;
    end;
end;

{$else}

begin
{$ifdef cpux86_64}
  {$define bunxfunc_fpselect_implemented}
  fpSelect:=do_syscall(syscall_nr_select,n,tsysparam(readfds),tsysparam(writefds),tsysparam(exceptfds),tsysparam(timeout));
{$else}
  {$define bunxfunc_fpselect_implemented}
  fpSelect:=do_syscall(syscall_nr__newselect,n,tsysparam(readfds),tsysparam(writefds),tsysparam(exceptfds),tsysparam(timeout));
{$endif}
{$ifndef bunxfunc_fpselect_implemented}
  {$error Implement fpselect}
{$endif bunxfunc_fpselect_implemented}
end;

{$endif}

function fpPoll(fds: ppollfd; nfds: cuint; timeout: clong): cint;
{$if defined(generic_linux_syscalls) and not defined(NO_SYSCALL_PPOLL)}
{$if defined(FPC_LINUX_SYSCALL_TIME64)}
const
  syscall_nr_ppoll = syscall_nr_ppoll_time64;
var ts : kernel_timespec;
{$else}
var ts : timespec;
{$endif}
begin
  if timeout<0 then
    fpPoll:=do_syscall(syscall_nr_ppoll,tsysparam(fds),tsysparam(nfds),0,0)
  else
    begin
      ts.tv_sec := timeout div 1000;
      ts.tv_nsec := (timeout mod 1000) * 1000000;
      fpPoll:=do_syscall(syscall_nr_ppoll,tsysparam(fds),tsysparam(nfds),
                         tsysparam(@ts),0);
    end
end;
{$else}
begin
  fpPoll:=do_syscall(syscall_nr_poll,tsysparam(fds),tsysparam(nfds),tsysparam(timeout));
end;
{$endif}

{$if defined(use_statx_syscall)}
function Fplstat_statx(path: pansichar; buf: pstat):cint; external name 'FPC_SYSC_LSTAT';
{$endif}

Function fpLstat(path:PAnsiChar;Info:pstat):cint;
{
  Get all information on a link (the link itself), and return it in info.
}

begin
{$if defined(use_statx_syscall)}
 fpLStat:=Fplstat_statx(path,info);
{$elseif defined(generic_linux_syscalls)}
 fpLStat:=do_syscall(syscall_nr_fstatat,AT_FDCWD,TSysParam(path),TSysParam(info),AT_SYMLINK_NOFOLLOW)
{$else}
 fpLStat:=do_syscall(
{$ifdef cpu64}
    syscall_nr_lstat,
{$else}
    syscall_nr_lstat64,
{$endif}
    TSysParam(path),TSysParam(info));
{$endif}
end;


function fpNice(N:cint):cint;
{
  Set process priority. A positive N means a lower priority.
  A negative N increases priority.

Doesn't exist in BSD. Linux emu uses setpriority in a construct as below:
}

begin
{$if defined(generic_linux_syscalls) or defined(cpux86_64) or defined(cpuxtensa)}
  { emulates the nice system call: N limited to -40..40, result 0, EPERM for EACCES }
  if N<-40 then
    N:=-40
  else if N>40 then
    N:=40;
  fpNice:=fpSetPriority(Prio_Process,0,fpGetPriority(Prio_Process,0)+N);
  if (fpNice<>0) and (fpgeterrno=ESysEACCES) then
    fpseterrno(ESysEPERM);
{$else}
  fpNice:=do_syscall(Syscall_nr_nice,N);
{$endif}
end;

Function fpGetPriority(Which,Who:cint):cint;
{
  Get Priority of process, process group, or user.
   Which : selects what kind of priority is used.
           can be one of the following predefined Constants :
              Prio_User.
              Prio_PGrp.
              Prio_Process.
   Who : depending on which, this is , respectively :
              Uid
              Pid
              Process Group id
   Errors are reported in linuxerror _only_. (priority can be negative)
}
begin
  if (which<prio_process) or (which>prio_user) then
   begin
     fpgetpriority:=-1;
     fpsetErrno(ESysEinval);
   end
  else
   begin
     { the system call returns 20-nice }
     fpGetPriority:=do_syscall(syscall_nr_GetPriority,which,who);
     if fpGetPriority>=0 then
       fpGetPriority:=20-fpGetPriority;
   end;
end;

Function fpSetPriority(Which,Who,What:cint):cint;
{
 Set Priority of process, process group, or user.
   Which : selects what kind of priority is used.
           can be one of the following predefined Constants :
              Prio_User.
              Prio_PGrp.
              Prio_Process.
   Who : depending on value of which, this is, respectively :
              Uid
              Pid
              Process Group id
   what : A number between -20 and 19. -20 is most favorable, 19 least.
          0 is the default. The kernel limits other values to this range.
}
begin
  if (which<prio_process) or (which>prio_user) then
   begin
     fpSetPriority:=-1;
     fpseterrno(ESyseinval);
   end
  else
   begin
     fpSetPriority:=do_syscall(Syscall_nr_Setpriority,which,who,what);
   end;
end;


Function fpSymlink(oldname,newname:PAnsiChar):cint;
{
  We need this for erase
}

begin
{$if defined(generic_linux_syscalls)}
  fpsymlink:=do_syscall(syscall_nr_symlinkat,TSysParam(oldname),AT_FDCWD,TSysParam(newname));
{$else}
  fpsymlink:=do_syscall(syscall_nr_symlink,TSysParam(oldname),TSysParam(newname));
{$endif}
end;

{ this is used by the Fppread/Fppwrite below. for more information,
  check the syscall() Linux man page (KB) }
{$if defined(FPC_ABI_EABI) or defined(CPUMIPS32) or defined(CPUMIPSEL32) or defined(CPUPOWERPC32)}
{$define FPC_ALIGN_DUMMY}
{$endif}

function Fppread(fd: cint; buf: PAnsiChar; nbytes : size_t; offset:Toff): ssize_t; [public, alias : 'FPC_SYSC_PREAD'];

begin
{$ifdef CPU64}
  Fppread:=do_syscall(syscall_nr_pread64,Fd,TSysParam(buf),nbytes,TSysParam(OffSet));
{$else}
  Fppread:=do_syscall(syscall_nr_pread64,Fd,TSysParam(buf),nbytes,
    {$ifdef FPC_ALIGN_DUMMY}   0,   {$endif FPC_ALIGN_DUMMY} { align parameters as required with dummy }
    {$ifdef FPC_BIG_ENDIAN}    hi(offset),lo(offset){$endif}
    {$ifdef FPC_LITTLE_ENDIAN} lo(offset),hi(offset){$endif}
   );
{$endif}
end;

function Fppwrite(fd: cint;buf:PAnsiChar; nbytes : size_t; offset:Toff): ssize_t; [public, alias : 'FPC_SYSC_PWRITE'];

begin
{$ifdef CPU64}
  Fppwrite:=do_syscall(syscall_nr_pwrite64,Fd,TSysParam(buf),nbytes,TSysParam(OffSet));
{$else}
  Fppwrite:=do_syscall(syscall_nr_pwrite64,Fd,TSysParam(buf),nbytes,
    {$ifdef FPC_ALIGN_DUMMY}   0,   {$endif FPC_ALIGN_DUMMY} { align parameters as required with dummy }
    {$ifdef FPC_BIG_ENDIAN}    hi(offset),lo(offset){$endif}
    {$ifdef FPC_LITTLE_ENDIAN} lo(offset),hi(offset){$endif}
  );
{$endif}
end;

{$undef FPC_ALIGN_DUMMY}


function Fpreadv(fd: cint; const iov : piovec; iovcnt : cint):ssize_t; [public, alias : 'FPC_SYSC_READV'];

begin
  Fpreadv:=do_syscall(syscall_nr_readv,Fd,TSysParam(iov),iovcnt);
end;

function Fpwritev(fd: cint; const iov : piovec; iovcnt : cint):ssize_t;  [public, alias : 'FPC_SYSC_WRITEV'];

begin
  Fpwritev:=do_syscall(syscall_nr_writev,Fd,TSysParam(iov),iovcnt);
end;

