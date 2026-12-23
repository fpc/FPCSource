{ %target=linux }
program tpriority1;

{$mode objfpc}{$h+}

uses
  BaseUnix, Syscall;

var
  gErrors: Integer;


// Reports a failed check.
procedure Check(aCondition: Boolean; const aMsg: String);

begin
  if aCondition then
    exit;
  writeln('Failed: ',aMsg);
  Inc(gErrors);
end;


// Returns the nice value of the process from the getpriority system call.
function KernelNice: cint;

begin
  KernelNice:=20-do_syscall(syscall_nr_getpriority,PRIO_PROCESS,0);
end;


var
  lNice: cint;

begin
  gErrors:=0;
  lNice:=KernelNice;
  if lNice>5 then
    begin
    writeln('skipped: nice value ',lNice,' is above 5');
    halt(0);
    end;
  Check(fpGetPriority(PRIO_PROCESS,0)=lNice,'fpGetPriority returns the nice value');
  Check(fpSetPriority(PRIO_PROCESS,0,5)=0,'fpSetPriority 5 succeeds');
  Check(KernelNice=5,'fpSetPriority 5 sets nice value 5');
  Check(fpGetPriority(PRIO_PROCESS,0)=5,'fpGetPriority returns 5 after fpSetPriority 5');
  Check(fpNice(3)=0,'fpNice 3 returns 0');
  Check(KernelNice=8,'fpNice 3 raises the nice value from 5 to 8');
  Check(fpSetPriority(PRIO_PROCESS,0,25)=0,'fpSetPriority 25 succeeds');
  Check(KernelNice=19,'fpSetPriority 25 sets nice value 19');
  Check(fpNice(100)=0,'fpNice 100 returns 0');
  Check(KernelNice=19,'fpNice 100 keeps nice value 19');
  fpseterrno(0);
  Check(fpSetPriority(99,0,0)=-1,'fpSetPriority with an invalid which returns -1');
  Check(fpgeterrno=ESysEINVAL,'fpSetPriority with an invalid which sets EINVAL');
  if fpgeteuid<>0 then
    begin
    Check(fpNice(-1)=-1,'fpNice -1 without permission returns -1');
    Check(fpgeterrno=ESysEPERM,'fpNice -1 without permission sets EPERM');
    Check(KernelNice=19,'fpNice -1 without permission keeps nice value 19');
    Check(fpSetPriority(PRIO_PROCESS,0,10)=-1,'fpSetPriority 10 without permission returns -1');
    Check(fpgeterrno=ESysEACCES,'fpSetPriority 10 without permission sets EACCES');
    end;
  if gErrors=0 then
    writeln('ok')
  else
    halt(1);
end.
