{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2026 by the Free Pascal development team

    Helpers for the *_time64 system calls of Linux 5.1 or later, used
    if FPC_LINUX_SYSCALL_TIME64 is defined (see osdefs.inc).

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{$ifdef FPC_LINUX_SYSCALL_TIME64}

const
  { CLOCK_REALTIME, declared here because the clock ids are not available in all units }
  time64_clock_realtime = 0;

procedure time64_seterrno(err: longint); inline;
begin
{$ifdef FPC_IS_SYSTEM}
  seterrno(err);
{$else FPC_IS_SYSTEM}
  fpseterrno(err);
{$endif FPC_IS_SYSTEM}
end;


{ timeval <-> struct __kernel_timespec }

procedure time64_timeval_to_kts(const tv: timeval; var kts: kernel_timespec); inline;
begin
  kts.tv_sec:=tv.tv_sec;
  kts.tv_nsec:=tv.tv_usec*1000;
end;


function time64_kts_to_timeval(const kts: kernel_timespec; tv: ptimeval): boolean;
begin
{$ifndef FPC_TIME_BITS64}
  if (kts.tv_sec<low(time_t)) or (kts.tv_sec>high(time_t)) then
    begin
      time64_seterrno(ESysEOVERFLOW);
      exit(false);
    end;
{$endif FPC_TIME_BITS64}
  if assigned(tv) then
    begin
      tv^.tv_sec:=time_t(kts.tv_sec);
      tv^.tv_usec:=kts.tv_nsec div 1000;
    end;
  time64_kts_to_timeval:=true;
end;


{$ifdef FPC_TIME_BITS64}

{ timespec has the same layout as struct __kernel_timespec, so it can be
  passed to the kernel directly. Only timeval has to be converted to
  struct __kernel_old_timeval for the system calls without a time64 version. }

function time64_timeval_to_old(const tv: timeval; var otv: kernel_old_timeval): boolean;
begin
  if (tv.tv_sec<low(kernel_old_time_t)) or (tv.tv_sec>high(kernel_old_time_t)) then
    begin
      time64_seterrno(ESysEOVERFLOW);
      exit(false);
    end;
  otv.tv_sec:=kernel_old_time_t(tv.tv_sec);
  otv.tv_usec:=clong(tv.tv_usec);
  time64_timeval_to_old:=true;
end;


procedure time64_old_to_timeval(const otv: kernel_old_timeval; var tv: timeval); inline;
begin
  tv.tv_sec:=otv.tv_sec;
  tv.tv_usec:=otv.tv_usec;
end;

{$else FPC_TIME_BITS64}

{ timespec (32 bit time_t) <-> struct __kernel_timespec }

{ returns nil if ts is nil, else the address of kts }
function time64_ts_to_kts(ts: ptimespec; var kts: kernel_timespec): pkernel_timespec; inline;
begin
  if assigned(ts) then
    begin
      kts.tv_sec:=ts^.tv_sec;
      kts.tv_nsec:=ts^.tv_nsec;
      time64_ts_to_kts:=@kts;
    end
  else
    begin
      kts.tv_sec:=0;
      kts.tv_nsec:=0;
      time64_ts_to_kts:=nil;
    end;
end;


{ returns false and sets errno to EOVERFLOW if the value does not fit into time_t }
function time64_kts_to_ts(const kts: kernel_timespec; ts: ptimespec): boolean;
begin
  if (kts.tv_sec<low(time_t)) or (kts.tv_sec>high(time_t)) then
    begin
      time64_seterrno(ESysEOVERFLOW);
      exit(false);
    end;
  if assigned(ts) then
    begin
      ts^.tv_sec:=time_t(kts.tv_sec);
      ts^.tv_nsec:=clong(kts.tv_nsec);
    end;
  time64_kts_to_ts:=true;
end;

{$endif FPC_TIME_BITS64}

{$endif FPC_LINUX_SYSCALL_TIME64}
