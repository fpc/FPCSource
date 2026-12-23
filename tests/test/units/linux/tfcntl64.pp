{ %target=linux }
{ %cpu=i386,arm,mips,mipsel,powerpc,m68k,sparc,riscv32,xtensa }
program tfcntl64;

{$mode objfpc}{$h+}

uses
  BaseUnix;

const
  cFileName = 'tfcntl64.tmp';
  cLockStart = Int64(3) shl 30;
  cLockLen = 4096;
{$if defined(cpui386) or defined(cpum68k)}
  cStartOffset = 4;
  cFLock64Size = 24;
{$else}
  cStartOffset = 8;
  cFLock64Size = 32;
{$endif}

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


// Runs the checks of the child process on the lock of aParent.
procedure CheckFromChild(aParent: TPid);

var
  lFd: cint;
  lLock64: FLock64;

begin
  lFd:=fpOpen(cFileName,O_RDWR);
  Check(lFd>=0,'child opens the file');
  FillChar(lLock64,SizeOf(lLock64),0);
  lLock64.l_type:=F_WRLCK;
  lLock64.l_whence:=SEEK_SET;
  Check(fpfcntl(lFd,F_GetLk64,lLock64)=0,'F_GetLk64 succeeds');
  Check(lLock64.l_type=F_WRLCK,'F_GetLk64 reports the write lock of the parent');
  Check(lLock64.l_start=cLockStart,'F_GetLk64 reports the lock start above 2 GB');
  Check(lLock64.l_len=cLockLen,'F_GetLk64 reports the lock length');
  Check(lLock64.l_pid=aParent,'F_GetLk64 reports the pid of the parent');
  lLock64.l_type:=F_WRLCK;
  lLock64.l_whence:=SEEK_SET;
  lLock64.l_start:=cLockStart+10;
  lLock64.l_len:=1;
  Check(fpfcntl(lFd,F_SetLk64,lLock64)=-1,'F_SetLk64 on the locked range fails');
  Check((fpgeterrno=ESysEAGAIN) or (fpgeterrno=ESysEACCES),'F_SetLk64 on the locked range sets EAGAIN or EACCES');
  fpClose(lFd);
end;


var
  lFd: cint;
  lLock64: FLock64;
  lChild: TPid;
  lStatus: cint;

begin
  gErrors:=0;
  Check(SizeOf(FLock64)=cFLock64Size,'SizeOf(FLock64) is the size of struct flock64');
  Check(PtrUInt(@FLock64(nil^).l_start)=cStartOffset,'l_start of FLock64 is at the offset of struct flock64');
{$ifdef cpumips}
  Check((F_GetLk64=33) and (F_SetLk64=34) and (F_SetLkW64=35),'F_GetLk64, F_SetLk64, F_SetLkW64 are 33, 34, 35');
{$else}
  Check((F_GetLk64=12) and (F_SetLk64=13) and (F_SetLkW64=14),'F_GetLk64, F_SetLk64, F_SetLkW64 are 12, 13, 14');
{$endif}
{$ifdef cpusparc}
  Check((F_RDLCK=1) and (F_WRLCK=2) and (F_UNLCK=3),'F_RDLCK, F_WRLCK, F_UNLCK are 1, 2, 3');
{$else}
  Check((F_RDLCK=0) and (F_WRLCK=1) and (F_UNLCK=2),'F_RDLCK, F_WRLCK, F_UNLCK are 0, 1, 2');
{$endif}
  lFd:=fpOpen(cFileName,O_RDWR or O_CREAT or O_TRUNC,&600);
  Check(lFd>=0,'parent creates the file');
  FillChar(lLock64,SizeOf(lLock64),0);
  lLock64.l_type:=F_WRLCK;
  lLock64.l_whence:=SEEK_SET;
  lLock64.l_start:=cLockStart;
  lLock64.l_len:=cLockLen;
  Check(fpfcntl(lFd,F_SetLk64,lLock64)=0,'F_SetLk64 sets a write lock above 2 GB');
  lChild:=fpFork;
  if lChild=0 then
    begin
    CheckFromChild(fpGetPPid);
    Flush(Output);
    fpExit(gErrors);
    end;
  Check(lChild>0,'fork succeeds');
  Check(fpWaitPid(lChild,@lStatus,0)=lChild,'waitpid returns the child');
  Check(WIFEXITED(lStatus) and (WEXITSTATUS(lStatus)=0),'the checks of the child succeed');
  lLock64.l_type:=F_UNLCK;
  lLock64.l_whence:=SEEK_SET;
  lLock64.l_start:=cLockStart;
  lLock64.l_len:=cLockLen;
  Check(fpfcntl(lFd,F_SetLk64,lLock64)=0,'F_SetLk64 with F_UNLCK removes the lock');
  lLock64.l_type:=F_RDLCK;
  Check(fpfcntl(lFd,F_SetLk64,lLock64)=0,'F_SetLk64 sets a read lock above 2 GB');
  fpClose(lFd);
  fpUnlink(cFileName);
  if gErrors=0 then
    writeln('ok')
  else
    halt(1);
end.
