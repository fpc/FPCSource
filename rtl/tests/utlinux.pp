{ Tests of Linux: clone, epoll, inotify, statx, file times and POSIX timers. }
unit utlinux;

{$mode objfpc}{$H+}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.PUnit, utrtl, utchild, UnixApi.Base, UnixApi.Unix, LinuxApi;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, punit, utrtl, utchild, BaseUnix, Unix, Linux;
{$ENDIF FPC_DOTTEDUNITS}

const
  OneMSec = 1000000;

var
  gDelivered: LongInt;


// Counts the signals
procedure CountHandler(aSig: cint); cdecl;

begin
  Inc(gDelivered);
end;


// Installs aHandler for signal aSig with aFlags
procedure Install(aSig: cint; aHandler: Pointer; aFlags: cint);

var
  lAct: SigActionRec;

begin
  FillChar(lAct,SizeOf(lAct),0);
  lAct.sa_handler:=SigActionHandler(aHandler);
  lAct.sa_flags:=aFlags;
  AssertEquals('Install a handler for signal '+IntToStr(aSig),0,FpSigAction(aSig,@lAct,nil));
end;


// Sleeps aMSec milliseconds, continuing after signals
procedure SleepMs(aMSec: Integer);

var
  lReq, lRem: TTimeSpec;

begin
  lReq.tv_sec:=aMSec div 1000;
  lReq.tv_nsec:=(aMSec mod 1000)*OneMSec;
  while FpNanoSleep(@lReq,@lRem)<>0 do
    lReq:=lRem;
end;


// Checks the offset of a field
procedure CheckOffset(const aName: string; aExpected: Integer; aField: Pointer);

begin
  AssertEquals('Offset of '+aName,aExpected,Int64(PtrUInt(aField)));
end;


{$IF DEFINED(CPUI386) or DEFINED(CPUX86_64) or DEFINED(CPUAARCH64)}
{$DEFINE HASCLONE}
var
  gShared: LongInt;


// Stores its argument in gShared and returns a part of it
function CloneFunc(aArgs: Pointer): LongInt; cdecl;

begin
  gShared:=PLongInt(aArgs)^;
  Result:=PLongInt(aArgs)^ div 1000;
end;


// Clones CloneFunc with aValue as argument and returns the exit status of the child
function RunClone(aFlags: LongInt; aValue: LongInt): LongInt;

const
  StackSize = 256*1024;

var
  lStack: Pointer;
  lPid: TPid;
  lStatus: cint;

begin
  GetMem(lStack,StackSize);
  try
    lPid:=clone(@CloneFunc,PByte(lStack)+StackSize,aFlags,@aValue);
    AssertTrue('clone returns the process id',lPid>0);
    AssertEquals('Wait for the child',lPid,fpWaitPid(lPid,@lStatus,0));
    AssertTrue('The child ends without a signal',wifexited(lStatus));
    Result:=wexitstatus(lStatus);
  finally
    FreeMem(lStack);
  end;
end;


Function TestClone : TTestString;

var
  lStack: array[0..255] of Byte;
  lStackTop: Pointer;

begin
  Result:='';
  lStackTop:=PByte(@lStack)+SizeOf(lStack);
  gShared:=0;
  AssertEquals('The exit status with CLONE_VM',42,RunClone(CLONE_VM or SIGCHLD,42000));
  AssertEquals('The child writes shared memory with CLONE_VM',42000,gShared);
  gShared:=0;
  AssertEquals('The exit status without CLONE_VM',17,RunClone(SIGCHLD,17000));
  AssertEquals('The child has its own memory without CLONE_VM',0,gShared);
  AssertEquals('Clone without a function',-1,clone(nil,lStackTop,SIGCHLD,nil));
  AssertEquals('The error of clone without a function',ESysEINVAL,fpGetErrno);
  AssertEquals('Clone without a stack',-1,clone(@CloneFunc,nil,SIGCHLD,nil));
  AssertEquals('CLONE_SIGHAND without CLONE_VM',-1,clone(@CloneFunc,lStackTop,CLONE_SIGHAND or SIGCHLD,nil));
  AssertEquals('The error of CLONE_SIGHAND without CLONE_VM',ESysEINVAL,fpGetErrno);
end;
{$ENDIF}


Function TestEPoll : TTestString;

const
  Mark = $1234568;

var
  lEvent: TEPoll_Event;
  lEvents: array[0..10] of TEPoll_Event;
  lPoll: cint;
  lPipe: TFilDes;
  lByte: Byte;

begin
  Result:='';
  FillChar(lEvents,SizeOf(lEvents),$DE);
  AssertEquals('Create a pipe',0,fpPipe(lPipe));
  lPoll:=epoll_create(1);
  try
    AssertTrue('epoll_create',lPoll>=0);
    lEvent.Events:=EPOLLIN;
    lEvent.Data.u32:=Mark;
    AssertEquals('epoll_ctl',0,epoll_ctl(lPoll,EPOLL_CTL_ADD,lPipe[0],@lEvent));
    AssertEquals('An empty pipe has no event',0,epoll_wait(lPoll,@lEvents,Length(lEvents),0));
    lByte:=42;
    AssertEquals('Write to the pipe',1,Int64(fpWrite(lPipe[1],lByte,1)));
    AssertEquals('A pipe with data has one event',1,epoll_wait(lPoll,@lEvents,Length(lEvents),1000));
    AssertTrue('The event is EPOLLIN',(lEvents[0].Events and EPOLLIN)<>0);
    AssertEquals('The data of the event',Mark,Int64(lEvents[0].Data.u32));
    AssertEquals('The second event is not written',$DEDEDEDE,Int64(lEvents[1].Events));
  finally
    fpClose(lPoll);
    fpClose(lPipe[0]);
    fpClose(lPipe[1]);
  end;
end;


Function TestSignalMasks : TTestString;

var
  lSet, lEmpty: TSigSet;
  lZero: TTimeSpec;
  lPoll: cint;
  lEvent: epoll_event;

begin
  Result:='';
  Install(SIGUSR1,@CountHandler,0);
  fpSigEmptySet(lSet);
  fpSigAddSet(lSet,SIGUSR1);
  fpSigEmptySet(lEmpty);
  AssertEquals('Block SIGUSR1',0,FpSigProcMask(SIG_BLOCK,@lSet,nil));
  AssertEquals('Kill',0,FpKill(FpGetPid,SIGUSR1));
  lZero.tv_sec:=0;
  lZero.tv_nsec:=0;
  AssertEquals('FpSigTimedWait returns the pending signal',SIGUSR1,FpSigTimedWait(lSet,nil,@lZero));
  AssertEquals('A signal taken by FpSigTimedWait is not delivered',0,gDelivered);
  AssertEquals('Kill again',0,FpKill(FpGetPid,SIGUSR1));
  AssertEquals('The result of FpSigSuspend',-1,FpSigSuspend(lEmpty));
  AssertEquals('The error of FpSigSuspend',ESysEINTR,fpGetErrno);
  AssertEquals('FpSigSuspend delivers the pending signal',1,gDelivered);
  lPoll:=epoll_create(1);
  AssertTrue('epoll_create',lPoll>=0);
  AssertEquals('epoll_pwait with a signal mask',0,epoll_pwait(lPoll,@lEvent,1,0,@lEmpty));
  AssertEquals('epoll_pwait without a signal mask',0,epoll_pwait(lPoll,@lEvent,1,0,nil));
  AssertEquals('epoll_wait',0,epoll_wait(lPoll,@lEvent,1,0));
end;


// Checks the descriptor flags of inotify_init1(aFlags)
procedure CheckInotifyFlags(const aName: string; aFlags: cint);

const
  CloseOnExec = 1;

var
  lFd: cint;

begin
  lFd:=inotify_init1(aFlags);
  AssertTrue(aName+': inotify_init1 returns a descriptor',lFd>=0);
  AssertEquals(aName+': O_NONBLOCK',(aFlags and IN_NONBLOCK)<>0,(fpFcntl(lFd,F_GETFL) and O_NONBLOCK)<>0);
  AssertEquals(aName+': FD_CLOEXEC',(aFlags and IN_CLOEXEC)<>0,(fpFcntl(lFd,F_GETFD) and CloseOnExec)<>0);
  fpClose(lFd);
end;


Function TestInotifyInit1 : TTestString;

var
  lFd, lRead, lError: cint;
  lBuf: array[0..1023] of Byte;

begin
  Result:='';
  CheckInotifyFlags('0',0);
  CheckInotifyFlags('IN_NONBLOCK',IN_NONBLOCK);
  CheckInotifyFlags('IN_CLOEXEC',IN_CLOEXEC);
  CheckInotifyFlags('IN_NONBLOCK or IN_CLOEXEC',IN_NONBLOCK or IN_CLOEXEC);
  lFd:=inotify_init1(IN_NONBLOCK);
  AssertTrue('inotify_init1 returns a descriptor',lFd>=0);
  Install(SIGALRM,@CountHandler,0);
  fpAlarm(2);
  lRead:=fpRead(lFd,lBuf,SizeOf(lBuf));
  lError:=fpGetErrno;
  fpAlarm(0);
  AssertEquals('The result of a read without events',-1,lRead);
  AssertEquals('The error of a read without events',ESysEAGAIN,lError);
end;


// Calls statx, returns False and ignores the test if the kernel does not have it
function GetStatx(const aName: RawByteString; aFlags, aMask: cuint; out aStatx: tstatx): Boolean;

var
  lRes: cint;

begin
  FillChar(aStatx,SizeOf(aStatx),$FF);
  lRes:=statx(AT_FDCWD,PAnsiChar(aName),aFlags,aMask,aStatx);
  Result:=(lRes=0) or (fpGetErrno<>ESysENOSYS);
  if Result then
    AssertEquals('statx of '+string(aName)+', error '+IntToStr(fpGetErrno),0,lRes)
  else
    Ignore('The kernel does not have statx');
end;


// Creates the file aName with aSize bytes and returns its handle
function CreateTestFile(const aName: RawByteString; aSize: Integer): cint;

var
  lData: array[0..9999] of Byte;

begin
  FillChar(lData,SizeOf(lData),1);
  Result:=fpOpen(aName,O_RDWR or O_CREAT or O_TRUNC,&600);
  AssertTrue('Create '+string(aName),Result>=0);
  AssertEquals('Write '+string(aName),aSize,Int64(fpWrite(Result,lData,aSize)));
end;


Function TestStatxLayout : TTestString;

begin
  Result:='';
  CheckOffset('stx_dev_minor',$8C,@pstatx(nil)^.stx_dev_minor);
  CheckOffset('stx_mnt_id',$90,@pstatx(nil)^.stx_mnt_id);
  CheckOffset('stx_dio_mem_align',$98,@pstatx(nil)^.stx_dio_mem_align);
  CheckOffset('stx_dio_offset_align',$9C,@pstatx(nil)^.stx_dio_offset_align);
  CheckOffset('stx_subvol',$A0,@pstatx(nil)^.stx_subvol);
  CheckOffset('stx_atomic_write_unit_min',$A8,@pstatx(nil)^.stx_atomic_write_unit_min);
  CheckOffset('stx_atomic_write_unit_max',$AC,@pstatx(nil)^.stx_atomic_write_unit_max);
  CheckOffset('stx_atomic_write_segments_max',$B0,@pstatx(nil)^.stx_atomic_write_segments_max);
  CheckOffset('stx_dio_read_offset_align',$B4,@pstatx(nil)^.stx_dio_read_offset_align);
  CheckOffset('stx_atomic_write_unit_max_opt',$B8,@pstatx(nil)^.stx_atomic_write_unit_max_opt);
  CheckOffset('__spare3',$C0,@pstatx(nil)^.__spare3);
  AssertEquals('Size of tstatx',256,SizeOf(tstatx));
  CheckOffset('tstatx64.stx_mnt_id',$90,@pstatx64(nil)^.stx_mnt_id);
  CheckOffset('tstatx64.stx_dio_mem_align',$98,@pstatx64(nil)^.stx_dio_mem_align);
  CheckOffset('tstatx64.stx_subvol',$A0,@pstatx64(nil)^.stx_subvol);
  CheckOffset('tstatx64.stx_dio_read_offset_align',$B4,@pstatx64(nil)^.stx_dio_read_offset_align);
  CheckOffset('tstatx64.__spare3',$C0,@pstatx64(nil)^.__spare3);
  AssertEquals('Size of tstatx64',256,SizeOf(tstatx64));
end;


// Compares a Stat with the statx result of the same file
procedure CompareStat(const aName: string; const aStat: TStat; const aStatx: tstatx);

begin
  AssertEquals(aName+': st_ino',QWord(aStatx.stx_ino),QWord(aStat.st_ino));
  AssertEquals(aName+': st_mode',Int64(aStatx.stx_mode),Int64(aStat.st_mode));
  AssertEquals(aName+': st_nlink',Int64(aStatx.stx_nlink),Int64(aStat.st_nlink));
  AssertEquals(aName+': st_uid',Int64(aStatx.stx_uid),Int64(aStat.st_uid));
  AssertEquals(aName+': st_gid',Int64(aStatx.stx_gid),Int64(aStat.st_gid));
  AssertEquals(aName+': st_size',Int64(aStatx.stx_size),Int64(aStat.st_size));
  AssertEquals(aName+': st_blksize',Int64(aStatx.stx_blksize),Int64(aStat.st_blksize));
  AssertEquals(aName+': st_blocks',Int64(aStatx.stx_blocks),Int64(aStat.st_blocks));
  AssertEquals(aName+': st_mtime',Int64(aStatx.stx_mtime.tv_sec),Int64(aStat.st_mtime));
  AssertEquals(aName+': st_mtime_nsec',Int64(aStatx.stx_mtime.tv_nsec),Int64(aStat.st_mtime_nsec));
  AssertEquals(aName+': st_ctime',Int64(aStatx.stx_ctime.tv_sec),Int64(aStat.st_ctime));
  AssertEquals(aName+': st_ctime_nsec',Int64(aStatx.stx_ctime.tv_nsec),Int64(aStat.st_ctime_nsec));
end;


Function TestStatxFile : TTestString;

const
  FileName: RawByteString = 'utlinux.tmp';
  FileSize = 10000;

var
  lFd: cint;
  lStat: TStat;
  lStatx: tstatx;

begin
  Result:='';
  lFd:=CreateTestFile(FileName,FileSize);
  try
    { allocates the blocks of the file }
    fpFSync(lFd);
    if not GetStatx(FileName,AT_SYMLINK_NOFOLLOW,STATX_ALL,lStatx) then
      exit;
    AssertEquals('stx_size',FileSize,Int64(lStatx.stx_size));
    FillChar(lStat,SizeOf(lStat),$FF);
    AssertEquals('fpStat',0,fpStat(FileName,lStat));
    CompareStat('fpStat',lStat,lStatx);
    FillChar(lStat,SizeOf(lStat),$FF);
    AssertEquals('fpFStat',0,fpFStat(lFd,lStat));
    CompareStat('fpFStat',lStat,lStatx);
    FillChar(lStat,SizeOf(lStat),$FF);
    AssertEquals('fpLStat',0,fpLStat(PAnsiChar(FileName),@lStat));
    CompareStat('fpLStat',lStat,lStatx);
  finally
    fpClose(lFd);
    fpUnlink(FileName);
  end;
end;


// Returns the mount point of the mount with ID aId in /proc/self/mountinfo, '' if not found
function MountPointOf(aId: QWord): string;

var
  lFile: Text;
  lLine: string;
  lParts: TStringArray;

begin
  Result:='';
  Assign(lFile,'/proc/self/mountinfo');
  Reset(lFile);
  while (Result='') and not Eof(lFile) do
    begin
    ReadLn(lFile,lLine);
    { mount ID, parent ID, major:minor, root, mount point }
    lParts:=lLine.Split([' ']);
    if (Length(lParts)>=5) and (lParts[0]=IntToStr(aId)) then
      Result:=lParts[4];
    end;
  Close(lFile);
end;


// Checks stx_mnt_id of the mount point aPath, returns False if statx does not return it
function CheckMountID(const aPath: RawByteString): Boolean;

var
  lStatx: tstatx;

begin
  Result:=GetStatx(aPath,0,STATX_BASIC_STATS or STATX_MNT_ID,lStatx);
  if not Result then
    exit;
  Result:=(lStatx.stx_mask and STATX_MNT_ID)<>0;
  if not Result then
    begin
    Ignore('statx does not return the mount id');
    exit;
    end;
  AssertEquals('The mount point of the id of '+string(aPath),string(aPath),MountPointOf(lStatx.stx_mnt_id));
  if (lStatx.stx_attributes_mask and STATX_ATTR_MOUNT_ROOT)<>0 then
    AssertTrue('STATX_ATTR_MOUNT_ROOT is set for '+string(aPath),(lStatx.stx_attributes and STATX_ATTR_MOUNT_ROOT)<>0);
end;


Function TestStatxMountID : TTestString;

begin
  Result:='';
  if not FileExists('/proc/self/mountinfo') then
    Ignore('There is no /proc/self/mountinfo')
  else if CheckMountID('/') then
    CheckMountID('/proc');
end;


// True if aValue is a power of two
function IsPowerOfTwo(aValue: cuint32): Boolean;

begin
  Result:=(aValue<>0) and ((aValue and (aValue-1))=0);
end;


Function TestStatxDirectIO : TTestString;

var
  lStatx: tstatx;

begin
  Result:='';
  if not GetStatx(RawByteString(ParamStr(0)),0,STATX_BASIC_STATS or STATX_DIOALIGN,lStatx) then
    exit;
  if ((lStatx.stx_mask and STATX_DIOALIGN)=0) or (lStatx.stx_dio_mem_align=0) then
    begin
    Ignore('The file system does not return the direct I/O alignment');
    exit;
    end;
  AssertTrue('stx_dio_mem_align is a power of two: '+IntToStr(lStatx.stx_dio_mem_align),IsPowerOfTwo(lStatx.stx_dio_mem_align));
  AssertTrue('stx_dio_offset_align is a power of two: '+IntToStr(lStatx.stx_dio_offset_align),IsPowerOfTwo(lStatx.stx_dio_offset_align));
end;


// Copies the times of a file to another one with futimens or utimensat and compares them
procedure CheckFileTimes(aUseHandle: Boolean);

const
  FileName1: RawByteString = 'utlinux1.tmp';
  FileName2: RawByteString = 'utlinux2.tmp';

var
  lFd1, lFd2, lRes: cint;
  lStatx1, lStatx2: tstatx;
  lTimes: TTimespecArr;

begin
  lFd1:=CreateTestFile(FileName1,5);
  lFd2:=-1;
  try
    if not GetStatx(FileName1,AT_SYMLINK_NOFOLLOW,STATX_ALL,lStatx1) then
      exit;
    SleepMs(20);
    lFd2:=CreateTestFile(FileName2,5);
    lTimes[0].tv_sec:=lStatx1.stx_atime.tv_sec;
    lTimes[0].tv_nsec:=lStatx1.stx_atime.tv_nsec;
    lTimes[1].tv_sec:=lStatx1.stx_mtime.tv_sec;
    lTimes[1].tv_nsec:=lStatx1.stx_mtime.tv_nsec;
    if aUseHandle then
      lRes:=futimens(lFd2,lTimes)
    else
      lRes:=utimensat(AT_FDCWD,PAnsiChar(FileName2),lTimes,0);
    AssertEquals('Set the file times',0,lRes);
    if not GetStatx(FileName2,AT_SYMLINK_NOFOLLOW,STATX_ALL,lStatx2) then
      exit;
    AssertEquals('Seconds of the access time',Int64(lStatx1.stx_atime.tv_sec),Int64(lStatx2.stx_atime.tv_sec));
    AssertEquals('Nanoseconds of the access time',Int64(lStatx1.stx_atime.tv_nsec),Int64(lStatx2.stx_atime.tv_nsec));
    AssertEquals('Seconds of the modification time',Int64(lStatx1.stx_mtime.tv_sec),Int64(lStatx2.stx_mtime.tv_sec));
    AssertEquals('Nanoseconds of the modification time',Int64(lStatx1.stx_mtime.tv_nsec),Int64(lStatx2.stx_mtime.tv_nsec));
  finally
    fpClose(lFd1);
    if lFd2>=0 then
      fpClose(lFd2);
    fpUnlink(FileName1);
    fpUnlink(FileName2);
  end;
end;


Function TestFUTimens : TTestString;

begin
  Result:='';
  CheckFileTimes(True);
end;


Function TestUTimensAt : TTestString;

begin
  Result:='';
  CheckFileTimes(False);
end;


var
  gOverrun: LongInt = -1;
  gSigValue: Pointer;
  gSigTid: LongInt = -1;
  gSigOverrun: LongInt = -1;
  gOverrunTimer: timer_t;


// Counts the signals and stores the sigev_value and the timer id of the siginfo
procedure TickHandler(aSig: cint; aInfo: PSigInfo; aContext: PSigContext); cdecl;

begin
  Inc(gDelivered);
  gSigValue:=aInfo^._sifields._timer._sigval;
  gSigTid:=aInfo^._sifields._timer._tid;
end;


// Stores the overrun counts of timer_getoverrun and of the siginfo of the first signal
procedure OverrunHandler(aSig: cint; aInfo: PSigInfo; aContext: PSigContext); cdecl;

begin
  if gOverrun<0 then
    begin
    gOverrun:=timer_getoverrun(gOverrunTimer);
    gSigOverrun:=aInfo^._sifields._timer._overrun;
    end;
end;


// Returns aSpec in nanoseconds
function Nanos(const aSpec: TTimeSpec): Int64;

begin
  Result:=Int64(aSpec.tv_sec)*1000000000+aSpec.tv_nsec;
end;


// Sets aTimer to a first expiration after aValueMs and a period of aIntervalMs milliseconds
procedure SetTimer(aTimer: timer_t; aValueMs, aIntervalMs: Integer; aOld: pitimerspec = nil);

var
  lSpec: itimerspec;

begin
  lSpec.it_value.tv_sec:=aValueMs div 1000;
  lSpec.it_value.tv_nsec:=(aValueMs mod 1000)*OneMSec;
  lSpec.it_interval.tv_sec:=aIntervalMs div 1000;
  lSpec.it_interval.tv_nsec:=(aIntervalMs mod 1000)*OneMSec;
  AssertEquals('timer_settime',0,timer_settime(aTimer,0,@lSpec,aOld));
end;


// Returns the setting of aTimer
function GetTimer(aTimer: timer_t): itimerspec;

begin
  AssertEquals('timer_gettime',0,timer_gettime(aTimer,@Result));
end;


Function TestTimerLayout : TTestString;

begin
  Result:='';
  AssertEquals('Size of sigevent',64,SizeOf(sigevent));
  CheckOffset('sigev_signo',SizeOf(Pointer),@psigevent(nil)^.sigev_signo);
  CheckOffset('sigev_notify',SizeOf(Pointer)+4,@psigevent(nil)^.sigev_notify);
  CheckOffset('sigev_notify_thread_id',SizeOf(Pointer)+8,@psigevent(nil)^.sigev_notify_thread_id);
  AssertEquals('Size of itimerspec',2*SizeOf(timespec),SizeOf(itimerspec));
  AssertEquals('_timer._tid is the first field',Pointer(@PSigInfo(nil)^._sifields),Pointer(@PSigInfo(nil)^._sifields._timer._tid));
  AssertEquals('_timer._overrun follows _tid',Pointer(@PSigInfo(nil)^._sifields)+4,Pointer(@PSigInfo(nil)^._sifields._timer._overrun));
  AssertEquals('_timer._sigval is at the offset of _rt._sigval',Pointer(@PSigInfo(nil)^._sifields._rt._sigval),
    Pointer(@PSigInfo(nil)^._sifields._timer._sigval));
  AssertEquals('_timer._timer1 is at the offset of _tid',Pointer(@PSigInfo(nil)^._sifields),
    Pointer(@PSigInfo(nil)^._sifields._timer._timer1));
end;


Function TestTimerPeriodic : TTestString;

var
  lEvent: sigevent;
  lTimer, lSpare: timer_t;
  lCur: itimerspec;
  lTries, lCount: Integer;

begin
  Result:='';
  Install(SIGUSR1,@TickHandler,SA_SIGINFO);
  AssertEquals('Create a timer with the first id',0,timer_create(CLOCK_MONOTONIC,nil,@lSpare));
  FillChar(lEvent,SizeOf(lEvent),0);
  lEvent.sigev_notify:=SIGEV_SIGNAL;
  lEvent.sigev_signo:=SIGUSR1;
  lEvent.sigev_value.sival_ptr:=@gDelivered;
  AssertEquals('Create a timer with SIGEV_SIGNAL',0,timer_create(CLOCK_MONOTONIC,@lEvent,@lTimer));
  SetTimer(lTimer,10,10);
  lTries:=0;
  while (gDelivered<3) and (lTries<200) do
    begin
    SleepMs(10);
    Inc(lTries);
    end;
  AssertTrue('The timer delivers SIGUSR1 at least 3 times',gDelivered>=3);
  AssertEquals('The siginfo has the sigev_value',Pointer(@gDelivered),gSigValue);
  AssertEquals('The siginfo has the timer id',LongInt(lTimer),gSigTid);
  lCur:=GetTimer(lTimer);
  AssertEquals('The interval',10*OneMSec,Nanos(lCur.it_interval));
  AssertTrue('The next expiration is within the interval',(Nanos(lCur.it_value)>0) and (Nanos(lCur.it_value)<=10*OneMSec));
  SetTimer(lTimer,0,0,@lCur);
  AssertEquals('The previous interval',10*OneMSec,Nanos(lCur.it_interval));
  lCount:=gDelivered;
  SleepMs(50);
  AssertEquals('A disarmed timer delivers no more signals',lCount,gDelivered);
  AssertEquals('A disarmed timer has a zero it_value',0,Nanos(GetTimer(lTimer).it_value));
  AssertEquals('Delete the timer',0,timer_delete(lTimer));
  AssertEquals('Delete the timer with the first id',0,timer_delete(lSpare));
end;


Function TestTimerOneShot : TTestString;

var
  lEvent: sigevent;
  lTimer: timer_t;
  lSpec, lCur: itimerspec;
  lRemaining: Int64;

begin
  Result:='';
  FillChar(lEvent,SizeOf(lEvent),0);
  lEvent.sigev_notify:=SIGEV_NONE;
  AssertEquals('Create a timer with SIGEV_NONE',0,timer_create(CLOCK_MONOTONIC,@lEvent,@lTimer));
  SetTimer(lTimer,200,0);
  lCur:=GetTimer(lTimer);
  lRemaining:=Nanos(lCur.it_value);
  AssertTrue('The timer has not expired yet',(lRemaining>0) and (lRemaining<=200*OneMSec));
  AssertEquals('A one-shot timer has a zero interval',0,Nanos(lCur.it_interval));
  FillChar(lSpec,SizeOf(lSpec),0);
  AssertEquals('The time of the clock',0,clock_gettime(CLOCK_MONOTONIC,@lSpec.it_value));
  Inc(lSpec.it_value.tv_nsec,30*OneMSec);
  if lSpec.it_value.tv_nsec>=1000000000 then
    begin
    Inc(lSpec.it_value.tv_sec);
    Dec(lSpec.it_value.tv_nsec,1000000000);
    end;
  AssertEquals('Set an absolute time',0,timer_settime(lTimer,TIMER_ABSTIME,@lSpec,nil));
  lRemaining:=Nanos(GetTimer(lTimer).it_value);
  AssertTrue('An absolute time 30 ms ahead is at most 30 ms away',(lRemaining>0) and (lRemaining<=30*OneMSec));
  SleepMs(80);
  AssertEquals('An expired timer has a zero it_value',0,Nanos(GetTimer(lTimer).it_value));
  AssertEquals('Delete the timer',0,timer_delete(lTimer));
end;


Function TestTimerOverrun : TTestString;

var
  lEvent: sigevent;
  lSet, lOld: TSigSet;

begin
  Result:='';
  Install(SIGUSR2,@OverrunHandler,SA_SIGINFO);
  FpSigEmptySet(lSet);
  FpSigAddSet(lSet,SIGUSR2);
  AssertEquals('Block SIGUSR2',0,FpSigProcMask(SIG_BLOCK,@lSet,@lOld));
  FillChar(lEvent,SizeOf(lEvent),0);
  lEvent.sigev_notify:=SIGEV_SIGNAL;
  lEvent.sigev_signo:=SIGUSR2;
  AssertEquals('Create a timer',0,timer_create(CLOCK_MONOTONIC,@lEvent,@gOverrunTimer));
  SetTimer(gOverrunTimer,5,5);
  SleepMs(100);
  AssertEquals('Unblock SIGUSR2',0,FpSigProcMask(SIG_SETMASK,@lOld,nil));
  SetTimer(gOverrunTimer,0,0);
  AssertTrue('The expirations while the signal was blocked are counted, got '+IntToStr(gOverrun),gOverrun>=5);
  AssertEquals('The siginfo has the same count',gOverrun,gSigOverrun);
  AssertEquals('Delete the timer',0,timer_delete(gOverrunTimer));
end;


Function TestTimerDeleted : TTestString;

var
  lTimer: timer_t;
  lCur: itimerspec;

begin
  Result:='';
  AssertEquals('Create a timer with the default notification',0,timer_create(CLOCK_REALTIME,nil,@lTimer));
  AssertEquals('Delete the timer',0,timer_delete(lTimer));
  AssertEquals('timer_gettime of a deleted timer',-1,timer_gettime(lTimer,@lCur));
  AssertEquals('The error of timer_gettime of a deleted timer',ESysEINVAL,fpGetErrno);
  AssertEquals('timer_delete of a deleted timer',-1,timer_delete(lTimer));
end;


{$IF DEFINED(CPURISCV32) or DEFINED(CPURISCV64)}
{$DEFINE HASHWPROBE}

Function TestHWProbe : TTestString;

const
  Extensions: array[0..58] of QWord = (
    RISCV_HWPROBE_IMA_FD, RISCV_HWPROBE_IMA_C, RISCV_HWPROBE_IMA_V, RISCV_HWPROBE_EXT_ZBA,
    RISCV_HWPROBE_EXT_ZBB, RISCV_HWPROBE_EXT_ZBS, RISCV_HWPROBE_EXT_ZICBOZ, RISCV_HWPROBE_EXT_ZBC,
    RISCV_HWPROBE_EXT_ZBKB, RISCV_HWPROBE_EXT_ZBKC, RISCV_HWPROBE_EXT_ZBKX, RISCV_HWPROBE_EXT_ZKND,
    RISCV_HWPROBE_EXT_ZKNE, RISCV_HWPROBE_EXT_ZKNH, RISCV_HWPROBE_EXT_ZKSED, RISCV_HWPROBE_EXT_ZKSH,
    RISCV_HWPROBE_EXT_ZKT, RISCV_HWPROBE_EXT_ZVBB, RISCV_HWPROBE_EXT_ZVBC, RISCV_HWPROBE_EXT_ZVKB,
    RISCV_HWPROBE_EXT_ZVKG, RISCV_HWPROBE_EXT_ZVKNED, RISCV_HWPROBE_EXT_ZVKNHA, RISCV_HWPROBE_EXT_ZVKNHB,
    RISCV_HWPROBE_EXT_ZVKSED, RISCV_HWPROBE_EXT_ZVKSH, RISCV_HWPROBE_EXT_ZVKT, RISCV_HWPROBE_EXT_ZFH,
    RISCV_HWPROBE_EXT_ZFHMIN, RISCV_HWPROBE_EXT_ZIHINTNTL, RISCV_HWPROBE_EXT_ZVFH, RISCV_HWPROBE_EXT_ZVFHMIN,
    RISCV_HWPROBE_EXT_ZFA, RISCV_HWPROBE_EXT_ZTSO, RISCV_HWPROBE_EXT_ZACAS, RISCV_HWPROBE_EXT_ZICOND,
    RISCV_HWPROBE_EXT_ZIHINTPAUSE, RISCV_HWPROBE_EXT_ZVE32X, RISCV_HWPROBE_EXT_ZVE32F, RISCV_HWPROBE_EXT_ZVE64X,
    RISCV_HWPROBE_EXT_ZVE64F, RISCV_HWPROBE_EXT_ZVE64D, RISCV_HWPROBE_EXT_ZIMOP, RISCV_HWPROBE_EXT_ZCA,
    RISCV_HWPROBE_EXT_ZCB, RISCV_HWPROBE_EXT_ZCD, RISCV_HWPROBE_EXT_ZCF, RISCV_HWPROBE_EXT_ZCMOP,
    RISCV_HWPROBE_EXT_ZAWRS, RISCV_HWPROBE_EXT_SUPM, RISCV_HWPROBE_EXT_ZFBFMIN, RISCV_HWPROBE_EXT_ZIHPM,
    RISCV_HWPROBE_EXT_ZFBMIN, RISCV_HWPROBE_EXT_ZVFBFMIN, RISCV_HWPROBE_EXT_ZVFBFWMA, RISCV_HWPROBE_EXT_ZICBOM,
    RISCV_HWPROBE_EXT_ZAAMO, RISCV_HWPROBE_EXT_ZALRSC, RISCV_HWPROBE_EXT_ZABHA);

var
  lProbe: triscv_hwprobe;
  lRes: cint;
  i: Integer;

begin
  Result:='';
  for i:=0 to High(Extensions) do
    AssertEquals('The mask of extension '+IntToStr(i),QWord(1) shl i,Extensions[i]);
  lProbe.key:=RISCV_HWPROBE_KEY_IMA_EXT_0;
  lProbe.value:=0;
  lRes:=riscv_hwprobe(@lProbe,1,0,nil,0);
  if (lRes<>0) and (fpGetErrno=ESysENOSYS) then
    begin
    Ignore('The kernel does not have riscv_hwprobe');
    exit;
    end;
  AssertEquals('The result of riscv_hwprobe',0,lRes);
  AssertEquals('The kernel knows the key',RISCV_HWPROBE_KEY_IMA_EXT_0,Int64(lProbe.key));
end;
{$ENDIF}


var
  Suite : PSuite;

initialization
  Suite:=EnsureSuite('Linux');
{$IFDEF HASCLONE}
  AddTest('Clone',@TestClone,Suite);
{$ENDIF}
  AddTest('EPoll',@TestEPoll,Suite);
  AddChildTest('SignalMasks',@TestSignalMasks,Suite);
  AddChildTest('InotifyInit1',@TestInotifyInit1,Suite);
  AddTest('StatxLayout',@TestStatxLayout,Suite);
  AddTest('StatxFile',@TestStatxFile,Suite);
  AddTest('StatxMountID',@TestStatxMountID,Suite);
  AddTest('StatxDirectIO',@TestStatxDirectIO,Suite);
  AddTest('FUTimens',@TestFUTimens,Suite);
  AddTest('UTimensAt',@TestUTimensAt,Suite);
  AddTest('TimerLayout',@TestTimerLayout,Suite);
  AddChildTest('TimerPeriodic',@TestTimerPeriodic,Suite);
  AddChildTest('TimerOneShot',@TestTimerOneShot,Suite);
  AddChildTest('TimerOverrun',@TestTimerOverrun,Suite);
  AddTest('TimerDeleted',@TestTimerDeleted,Suite);
{$IFDEF HASHWPROBE}
  AddTest('HWProbe',@TestHWProbe,Suite);
{$ENDIF}
end.
