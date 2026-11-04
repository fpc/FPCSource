{
   This file is part of the Free Pascal run time library.
   Copyright (c) 2004 by Michael Van Canneyt,
   member of the Free Pascal development team.

   See the file COPYING.FPC, included in this distribution,
   for details about the copyright.

   This program is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY;without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

**********************************************************************}

{$if defined(linux) and defined(FPC_LINUX_SYSCALL_TIME64)}

{ there is no settimeofday_time64, so use clock_settime64 like glibc does }
function fpsettimeofday(tp:ptimeval;tzp:ptimezone):cint;
var
  kts : kernel_timespec;
begin
  fpsettimeofday:=0;
  { the time zone does not depend on the size of time_t }
  if assigned(tzp) then
    begin
      fpsettimeofday:=do_SysCall(Syscall_nr_settimeofday,TSysParam(nil),TSysParam(tzp));
      if fpsettimeofday<>0 then
        exit;
    end;
  if assigned(tp) then
    begin
      if (tp^.tv_usec<0) or (tp^.tv_usec>=1000000) then
        begin
          fpseterrno(ESysEINVAL);
          exit(-1);
        end;
      time64_timeval_to_kts(tp^,kts);
      fpsettimeofday:=do_SysCall(syscall_nr_clock_settime64,time64_clock_realtime,TSysParam(@kts));
    end;
end;

{$elseif defined(usestime)}

function stime (t:ptime_t):cint;
begin
 stime:=do_SysCall(Syscall_nr_stime,TSysParam(t));
end;

function fpsettimeofday(tp:ptimeval;tzp:ptimezone):cint;
begin
  fpsettimeofday:=stime(@tp^.tv_sec);
end;

{$else}

function fpsettimeofday(tp:ptimeval;tzp:ptimezone):cint;
begin
  fpsettimeofday:=do_SysCall(Syscall_nr_settimeofday,TSysParam(tp),TSysParam(tzp));
end;

{$endif}


