{ Tests of BaseUnix: signals, interval timers, limits, priorities, select, ids
  and the constants and records of the kernel, and of the types of UnixType. }
unit utbaseunix;

{$mode objfpc}{$H+}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.PUnit, utrtl, utchild, utsettings, UnixApi.Types, UnixApi.Unix, {$IFDEF LINUX}UnixApi.TermIO, UnixApi.SysCall, LinuxApi, {$ENDIF}UnixApi.Base;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, punit, utrtl, utchild, utsettings, UnixType, Unix, {$IFDEF LINUX}TermIO, Syscall, Linux, {$ENDIF}BaseUnix;
{$ENDIF FPC_DOTTEDUNITS}

var
  gDelivered: Integer;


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
  lReq.tv_nsec:=(aMSec mod 1000)*1000000;
  while FpNanoSleep(@lReq,@lRem)<>0 do
    lReq:=lRem;
end;


Function TestSignal : TTestString;

begin
  Result:='';
  AssertTrue('Install a handler with fpSignal',fpSignal(SIGUSR1,SignalHandler(@CountHandler))<>SignalHandler(SIG_ERR));
  AssertEquals('Kill',0,FpKill(FpGetPid,SIGUSR1));
  AssertEquals('The signal is delivered once',1,gDelivered);
end;


Function TestPause : TTestString;

begin
  Result:='';
  fpSignal(SIGALRM,SignalHandler(@CountHandler));
  fpAlarm(1);
  AssertEquals('The result of fpPause',-1,fpPause);
  AssertEquals('The error of fpPause',ESysEINTR,fpGetErrno);
  AssertEquals('The alarm is delivered once',1,gDelivered);
end;


{$IF DEFINED(LINUX) or DEFINED(BSD)}
var
  gUsrCode, gChldCode: cint;
  gUsrSeen, gChldSeen: Boolean;


// Returns the si_code field of aInfo
function SigCode(aInfo: PSigInfo): cint;

begin
{$IFDEF NETBSD}
  Result:=aInfo^._info.si_code;
{$ELSE}
  Result:=aInfo^.si_code;
{$ENDIF}
end;


// Stores the si_code of SIGUSR1 and SIGCHLD
procedure CodeHandler(aSig: cint; aInfo: PSigInfo; aContext: PSigContext); cdecl;

begin
  if aSig=SIGUSR1 then
    begin
    gUsrCode:=SigCode(aInfo);
    gUsrSeen:=True;
    end
  else if aSig=SIGCHLD then
    begin
    gChldCode:=SigCode(aInfo);
    gChldSeen:=True;
    end;
end;


Function TestSigCode : TTestString;

var
  lPid: TPid;
  lStatus: cint;
  lTries: Integer;

begin
  Result:='';
  Install(SIGUSR1,@CodeHandler,SA_SIGINFO);
  Install(SIGCHLD,@CodeHandler,SA_SIGINFO);
  AssertEquals('Kill',0,FpKill(FpGetPid,SIGUSR1));
  AssertTrue('SIGUSR1 is delivered',gUsrSeen);
{$IFDEF DARWIN}
  AssertEquals('The si_code of FpKill is 0 on macOS',0,gUsrCode);
{$ELSE}
  AssertEquals('The si_code of FpKill is SI_USER',SI_USER,gUsrCode);
{$ENDIF}
  lPid:=FpFork;
  if lPid=0 then
    FpExit(3);
  AssertTrue('Fork',lPid>0);
  while FpWaitPid(lPid,@lStatus,0)<>lPid do
    AssertEquals('The error of FpWaitPid',ESysEINTR,fpGetErrno);
  lTries:=0;
  while not gChldSeen and (lTries<100) do
    begin
    SleepMs(10);
    Inc(lTries);
    end;
  AssertTrue('SIGCHLD is delivered',gChldSeen);
  AssertEquals('The si_code of an exited child is CLD_EXITED',CLD_EXITED,gChldCode);
end;


// True if FpSigPending reports SIGUSR1
function Usr1Pending: Boolean;

var
  lPending: TSigSet;

begin
  fpSigEmptySet(lPending);
  AssertEquals('The result of FpSigPending',0,FpSigPending(lPending));
  Result:=fpSigIsMember(lPending,SIGUSR1)=1;
end;


Function TestSigPending : TTestString;

var
  lSet, lOld: TSigSet;

begin
  Result:='';
  Install(SIGUSR1,@CountHandler,0);
  AssertFalse('SIGUSR1 is not pending at the start',Usr1Pending);
  fpSigEmptySet(lSet);
  fpSigAddSet(lSet,SIGUSR1);
  AssertEquals('Block SIGUSR1',0,FpSigProcMask(SIG_BLOCK,@lSet,@lOld));
  AssertEquals('Kill',0,FpKill(FpGetPid,SIGUSR1));
  AssertTrue('A blocked SIGUSR1 is pending',Usr1Pending);
  AssertEquals('A blocked SIGUSR1 is not delivered',0,gDelivered);
  AssertEquals('Unblock SIGUSR1',0,FpSigProcMask(SIG_SETMASK,@lOld,nil));
  AssertEquals('SIGUSR1 is delivered after unblocking',1,gDelivered);
  AssertFalse('SIGUSR1 is no longer pending',Usr1Pending);
  AssertEquals('Block SIGUSR1 again',0,FpSigProcMask(SIG_BLOCK,@lSet,@lOld));
  AssertEquals('Kill again',0,FpKill(FpGetPid,SIGUSR1));
  AssertEquals('The result of FpSigSuspend',-1,FpSigSuspend(lOld));
  AssertEquals('The error of FpSigSuspend',ESysEINTR,fpGetErrno);
  AssertEquals('SIGUSR1 is delivered in FpSigSuspend',2,gDelivered);
end;
{$ENDIF}


{$IF DEFINED(LINUX) or DEFINED(ANDROID) or DEFINED(BSD)}
// Returns aVal in microseconds
function Micros(const aVal: TTimeVal): Int64;

begin
  Result:=Int64(aVal.tv_sec)*1000000+aVal.tv_usec;
end;


// Sets timer aWhich to a first expiration after aValueMs and a period of aIntervalMs milliseconds
procedure SetTimer(aWhich: cint; aValueMs, aIntervalMs: Integer; aOld: PItimerVal = nil);

var
  lVal: TItimerVal;

begin
  lVal.it_value.tv_sec:=aValueMs div 1000;
  lVal.it_value.tv_usec:=(aValueMs mod 1000)*1000;
  lVal.it_interval.tv_sec:=aIntervalMs div 1000;
  lVal.it_interval.tv_usec:=(aIntervalMs mod 1000)*1000;
  AssertEquals('FpSetITimer',0,FpSetITimer(aWhich,@lVal,aOld));
end;


// Returns the setting of timer aWhich
function GetTimer(aWhich: cint): TItimerVal;

begin
  AssertEquals('FpGetITimer',0,FpGetITimer(aWhich,@Result));
end;


Function TestIntervalTimerOneShot : TTestString;

var
  lVal, lOld: TItimerVal;
  lRemaining: Int64;

begin
  Result:='';
  AssertEquals('ITIMER_REAL is disarmed at the start',0,Micros(GetTimer(ITIMER_REAL).it_value));
  SetTimer(ITIMER_REAL,2000,0,@lOld);
  AssertEquals('The previous setting is disarmed',0,Micros(lOld.it_value));
  lVal:=GetTimer(ITIMER_REAL);
  lRemaining:=Micros(lVal.it_value);
  AssertTrue('Between 1 and 2 s remain, got '+IntToStr(lRemaining),(lRemaining>1000000) and (lRemaining<=2000000));
  AssertEquals('A one-shot timer has a zero interval',0,Micros(lVal.it_interval));
  AssertEquals('FpAlarm(0) returns the remaining seconds of ITIMER_REAL, rounded up',2,Int64(FpAlarm(0)));
  AssertEquals('FpAlarm(0) disarms ITIMER_REAL',0,Micros(GetTimer(ITIMER_REAL).it_value));
  FpAlarm(10);
  lRemaining:=Micros(GetTimer(ITIMER_REAL).it_value);
  AssertTrue('FpAlarm(10) arms ITIMER_REAL for 10 s, got '+IntToStr(lRemaining),(lRemaining>9000000) and (lRemaining<=10000000));
  SetTimer(ITIMER_REAL,0,0,@lOld);
  AssertTrue('The previous setting has the remaining time of the alarm',Micros(lOld.it_value)>9000000);
  AssertEquals('A zero it_value disarms the timer',0,Micros(GetTimer(ITIMER_REAL).it_value));
end;


Function TestIntervalTimerPeriodic : TTestString;

var
  lTries, lCount: Integer;

begin
  Result:='';
  Install(SIGALRM,@CountHandler,0);
  SetTimer(ITIMER_REAL,20,20);
  lTries:=0;
  while (gDelivered<3) and (lTries<200) do
    begin
    SleepMs(10);
    Inc(lTries);
    end;
  AssertTrue('ITIMER_REAL delivers SIGALRM at least 3 times',gDelivered>=3);
  AssertEquals('The interval of ITIMER_REAL',20000,Micros(GetTimer(ITIMER_REAL).it_interval));
  SetTimer(ITIMER_REAL,0,0);
  lCount:=gDelivered;
  SleepMs(60);
  AssertEquals('A disarmed ITIMER_REAL delivers no more signals',lCount,gDelivered);
end;


// Checks that timer aWhich delivers aSig while the process uses the CPU
procedure CheckCPUTimer(aWhich, aSig: cint; const aName: string);

var
  lNow, lStart: TTimeVal;
  i: LongInt;

begin
  gDelivered:=0;
  Install(aSig,@CountHandler,0);
  SetTimer(aWhich,10,10);
  FpGetTimeOfDay(@lStart,nil);
  repeat
    for i:=1 to 100000 do
      ;
    FpGetTimeOfDay(@lNow,nil);
  until (gDelivered>=2) or (Micros(lNow)-Micros(lStart)>3000000);
  AssertTrue(aName+' delivers its signal while the process runs',gDelivered>=2);
  AssertEquals('The interval of '+aName,10000,Micros(GetTimer(aWhich).it_interval));
  SetTimer(aWhich,0,0);
end;


Function TestIntervalTimerCPU : TTestString;

begin
  Result:='';
  CheckCPUTimer(ITIMER_VIRTUAL,SIGVTALRM,'ITIMER_VIRTUAL');
  CheckCPUTimer(ITIMER_PROF,SIGPROF,'ITIMER_PROF');
end;


Function TestIntervalTimerErrors : TTestString;

var
  lVal: TItimerVal;

begin
  Result:='';
  AssertEquals('FpGetITimer with an invalid timer',-1,FpGetITimer(99,@lVal));
  AssertEquals('The error of FpGetITimer with an invalid timer',ESysEINVAL,fpGetErrno);
  FillChar(lVal,SizeOf(lVal),0);
  lVal.it_value.tv_sec:=10;
  AssertEquals('FpSetITimer with an invalid timer',-1,FpSetITimer(99,@lVal,nil));
end;
{$ENDIF}


{$IFDEF LINUX}
var
  gOrder: ShortString;
  gLocal: PtrUInt;
  gAltStack: array[0..65535] of Byte;

type
{$PACKRECORDS C}
  { stack_t of the kernel }
  TAltStack = record
    ss_sp: Pointer;
{$IFDEF CPUMIPS}
    ss_size: size_t;
    ss_flags: cint;
{$ELSE}
    ss_flags: cint;
    ss_size: size_t;
{$ENDIF}
  end;
{$PACKRECORDS DEFAULT}


// Sends SIGUSR2 to the process between two marks in gOrder
procedure OrderHandler1(aSig: cint; aInfo: PSigInfo; aContext: PSigContext); cdecl;

begin
  gOrder:=gOrder+'1';
  FpKill(FpGetPid,SIGUSR2);
  gOrder:=gOrder+'a';
end;


// Adds a mark to gOrder
procedure OrderHandler2(aSig: cint; aInfo: PSigInfo; aContext: PSigContext); cdecl;

begin
  gOrder:=gOrder+'2';
end;


Function TestSigActionMask : TTestString;

var
  lAction, lOld: SigActionRec;
  lBoth: TSigSet;

begin
  Result:='';
  FpSigEmptySet(lBoth);
  FpSigAddSet(lBoth,SIGUSR1);
  FpSigAddSet(lBoth,SIGUSR2);
  FpSigProcMask(SIG_UNBLOCK,@lBoth,nil);
  Install(SIGUSR2,@OrderHandler2,SA_SIGINFO);
  FillChar(lAction,SizeOf(lAction),0);
  lAction.sa_flags:=SA_SIGINFO;
  lAction.sa_handler:=SigActionHandler(@OrderHandler1);
  FpSigAddSet(lAction.sa_mask,SIGUSR2);
  { a signal in the second half of the mask }
  FpSigAddSet(lAction.sa_mask,40);
  AssertEquals('Install a handler with a mask',0,FpSigAction(SIGUSR1,@lAction,nil));
  FpKill(FpGetPid,SIGUSR1);
  AssertEquals('The masked signal waits for the end of the handler',ShortString('1a2'),gOrder);
  FillChar(lOld,SizeOf(lOld),$FF);
  AssertEquals('Get the handler',0,FpSigAction(SIGUSR1,nil,@lOld));
  AssertEquals('SIGUSR2 is in the mask',1,FpSigIsMember(lOld.sa_mask,SIGUSR2));
  AssertEquals('SIGHUP is not in the mask',0,FpSigIsMember(lOld.sa_mask,SIGHUP));
  AssertEquals('Signal 40 is in the mask',1,FpSigIsMember(lOld.sa_mask,40));
  AssertEquals('Signal 41 is not in the mask',0,FpSigIsMember(lOld.sa_mask,41));
end;


// Stores the address of a local variable
procedure StackHandler(aSig: cint); cdecl;

var
  lLocal: Byte;

begin
  gLocal:=PtrUInt(@lLocal);
  Inc(gDelivered);
end;


// Stores the address of a local variable
procedure StackInfoHandler(aSig: cint; aInfo: PSigInfo; aContext: PSigContext); cdecl;

var
  lLocal: Byte;

begin
  gLocal:=PtrUInt(@lLocal);
  Inc(gDelivered);
end;


// Checks that aHandler, installed with SA_ONSTACK and aFlags, runs on the alternate stack
procedure CheckAltStack(const aName: string; aHandler: Pointer; aFlags: cint);

begin
  gDelivered:=0;
  gLocal:=0;
  Install(SIGUSR1,aHandler,SA_ONSTACK or aFlags);
  AssertEquals(aName+': kill',0,FpKill(FpGetPid,SIGUSR1));
  AssertEquals(aName+': the signal is delivered',1,gDelivered);
  AssertTrue(aName+': the handler runs on the alternate stack',
    (gLocal>=PtrUInt(@gAltStack)) and (gLocal<PtrUInt(@gAltStack)+SizeOf(gAltStack)));
end;


Function TestSigAltStack : TTestString;

var
  lStack: TAltStack;

begin
  Result:='';
  lStack.ss_sp:=@gAltStack;
  lStack.ss_flags:=0;
  lStack.ss_size:=SizeOf(gAltStack);
  AssertEquals('Set the alternate stack',0,Int64(Do_SysCall(syscall_nr_sigaltstack,TSysParam(@lStack),0)));
  CheckAltStack('Without SA_SIGINFO',@StackHandler,0);
  CheckAltStack('With SA_SIGINFO',@StackInfoHandler,SA_SIGINFO);
end;


Function TestSigInfoLayout : TTestString;

var
  lInfo: TSigInfo;
  lFields, lFdOffset: PtrUInt;

begin
  Result:='';
  lFields:=PtrUInt(@lInfo._sifields)-PtrUInt(@lInfo);
  lFdOffset:=PtrUInt(@lInfo._sifields._sigpoll._fd)-PtrUInt(@lInfo._sifields);
  AssertEquals('Size of TSigInfo',128,SizeOf(TSigInfo));
  AssertEquals('Offset of _sifields',{$IFDEF CPU64}16{$ELSE}12{$ENDIF},Int64(lFields));
  AssertEquals('Offset of _sigpoll._fd',{$IFDEF CPUSPARC64}4{$ELSE}SizeOf(clong){$ENDIF},Int64(lFdOffset));
end;


Function TestSigInfoPoll : TTestString;

const
  F_SETSIG = 10;
{$IF DEFINED(CPUMIPS)}
  O_ASYNC = $1000;
{$ELSEIF DEFINED(CPUSPARC) or DEFINED(CPUSPARC64)}
  O_ASYNC = $40;
{$ELSE}
  O_ASYNC = $2000;
{$ENDIF}
  POLLRDNORM = $40;

var
  lPipe: TFilDes;
  lSet: TSigSet;
  lInfo: TSigInfo;
  lTimeOut: TTimeSpec;
  lByte: Byte;

begin
  Result:='';
  fpSigEmptySet(lSet);
  fpSigAddSet(lSet,SIGUSR1);
  AssertEquals('Block SIGUSR1',0,FpSigProcMask(SIG_BLOCK,@lSet,nil));
  AssertEquals('Create a pipe',0,fpPipe(lPipe));
  AssertEquals('F_SETOWN',0,fpFcntl(lPipe[0],F_SetOwn,fpGetPid));
  AssertEquals('F_SETSIG',0,fpFcntl(lPipe[0],F_SETSIG,SIGUSR1));
  AssertEquals('Set O_ASYNC',0,fpFcntl(lPipe[0],F_SetFl,fpFcntl(lPipe[0],F_GetFl) or O_ASYNC));
  lByte:=1;
  AssertEquals('Write to the pipe',1,Int64(fpWrite(lPipe[1],lByte,1)));
  FillChar(lInfo,SizeOf(lInfo),$FF);
  lTimeOut.tv_sec:=5;
  lTimeOut.tv_nsec:=0;
  AssertEquals('The result of fpSigTimedWait',SIGUSR1,fpSigTimedWait(lSet,@lInfo,@lTimeOut));
  AssertEquals('si_signo',SIGUSR1,lInfo.si_signo);
  AssertEquals('si_code',POLL_IN,lInfo.si_code);
  AssertEquals('_sigpoll._fd',lPipe[0],lInfo._sifields._sigpoll._fd);
  AssertEquals('_sigpoll._band',POLLIN or POLLRDNORM,Int64(lInfo._sifields._sigpoll._band));
end;


{$IFDEF CPUX86_64}
{$ASMMODE ATT}
const
  UC_SIGCONTEXT_SS = 2;
  USER_CS = $33;
  USER_DS = $2B;
  R12_MAGIC = QWord($1122334455667788);
  R13_MAGIC = QWord($0102030405060708);
  { round down, all exceptions masked }
  MXCSR_TEST = $3F80;

var
  gContext: TSigContext;
  gFpState: Tfpstate;
  gHasFpState: Boolean;
  gRsp: PtrUInt;


// Copies the context of the signal
procedure ContextHandler(aSig: cint; aInfo: PSigInfo; aContext: PSigContext); cdecl;

begin
  gContext:=aContext^;
  gHasFpState:=Assigned(aContext^.fpstate);
  if gHasFpState then
    gFpState:=aContext^.fpstate^;
  Inc(gDelivered);
end;


// Sends SIGUSR1 to aPid with known values in r12 and r13, and stores the stack pointer in gRsp
procedure KillWithRegs(aPid: cint); assembler; nostackframe;

asm
  pushq %r12
  pushq %r13
  movabsq $0x1122334455667788,%r12
  movabsq $0x0102030405060708,%r13
  movq %rsp,gRsp(%rip)
  movl $62,%eax
  movl $10,%esi
  syscall
  popq %r13
  popq %r12
end;


Function TestSigContextLayout : TTestString;

begin
  Result:='';
  AssertEquals('Offset of r8',40,Int64(PtrUInt(@PSigContext(nil)^.r8)));
  AssertEquals('Offset of rip',40+16*8,Int64(PtrUInt(@PSigContext(nil)^.rip)));
  AssertEquals('Offset of cs',40+18*8,Int64(PtrUInt(@PSigContext(nil)^.cs)));
  AssertEquals('Offset of err',40+152,Int64(PtrUInt(@PSigContext(nil)^.err)));
  AssertEquals('Offset of fpstate',40+184,Int64(PtrUInt(@PSigContext(nil)^.fpstate)));
  AssertEquals('Size of TSigContext',40+256,SizeOf(TSigContext));
  AssertEquals('Offset of mxcsr',24,Int64(PtrUInt(@Pfpstate(nil)^.mxcsr)));
  AssertEquals('Offset of st_space',32,Int64(PtrUInt(@Pfpstate(nil)^.st_space)));
  AssertEquals('Offset of xmm_space',160,Int64(PtrUInt(@Pfpstate(nil)^.xmm_space)));
  AssertEquals('Size of Tfpstate',512,SizeOf(Tfpstate));
end;


Function TestSigContext : TTestString;

var
  lOldMxcsr: DWord;
  lStack: TAltStack;

begin
  Result:='';
  Install(SIGUSR1,@ContextHandler,SA_SIGINFO);
  FillChar(lStack,SizeOf(lStack),$55);
  AssertEquals('Get the alternate stack',0,Int64(Do_SysCall(syscall_nr_sigaltstack,0,TSysParam(@lStack))));
  lOldMxcsr:=GetMXCSR;
  SetMXCSR(MXCSR_TEST);
  KillWithRegs(FpGetPid);
  SetMXCSR(lOldMxcsr);
  AssertEquals('SIGUSR1 is delivered',1,gDelivered);
  AssertNull('uc_link',gContext.uc_link);
  AssertEquals('uc_stack.ss_sp',lStack.ss_sp,Pointer(gContext.uc_stack.ss_sp));
  AssertEquals('uc_stack.ss_size',QWord(lStack.ss_size),QWord(gContext.uc_stack.ss_size));
  AssertEquals('r12',R12_MAGIC,QWord(gContext.r12));
  AssertEquals('r13',R13_MAGIC,QWord(gContext.r13));
  AssertEquals('rsp',QWord(gRsp),QWord(gContext.rsp));
  AssertTrue('rip is in KillWithRegs',(gContext.rip>PtrUInt(@KillWithRegs)) and (gContext.rip<PtrUInt(@KillWithRegs)+64));
  AssertEquals('rax has the result of kill',QWord(0),QWord(gContext.rax));
  AssertEquals('cs',USER_CS,Int64(gContext.cs));
  { ss is set since Linux 4.6 }
  if (gContext.uc_flags and UC_SIGCONTEXT_SS)<>0 then
    AssertEquals('ss',USER_DS,Int64(gContext.ss));
  AssertTrue('fpstate is set',gHasFpState);
  AssertEquals('mxcsr',MXCSR_TEST,Int64(gFpState.mxcsr));
end;
{$ENDIF CPUX86_64}


// Returns the soft or hard limit in /proc/self/limits of the line that starts with aName
function ProcLimit(const aName: string; aHard: Boolean): string;

var
  lFile: Text;
  lLine: string;
  lParts: TStringArray;

begin
  Result:='';
  Assign(lFile,'/proc/self/limits');
  {$I-}
  Reset(lFile);
  {$I+}
  if IOResult<>0 then
    exit;
  while (Result='') and not Eof(lFile) do
    begin
    ReadLn(lFile,lLine);
    if Copy(lLine,1,Length(aName))=aName then
      begin
      Delete(lLine,1,Length(aName));
      lParts:=lLine.Split([' '],TStringSplitOptions.ExcludeEmpty);
      if Length(lParts)>1 then
        Result:=lParts[Ord(aHard)];
      end;
    end;
  Close(lFile);
end;


Function TestRLimit : TTestString;

var
  lLimit: TRLimit;

begin
  Result:='';
  AssertEquals('Get RLIMIT_CORE',0,FpGetRLimit(RLIMIT_CORE,@lLimit));
  lLimit.rlim_cur:=0;
  AssertEquals('Set RLIMIT_CORE',0,FpSetRLimit(RLIMIT_CORE,@lLimit));
  lLimit.rlim_cur:=1;
  AssertEquals('Get RLIMIT_CORE after setting it',0,FpGetRLimit(RLIMIT_CORE,@lLimit));
  AssertTrue('The soft RLIMIT_CORE is 0',lLimit.rlim_cur=0);
  AssertEquals('Get RLIMIT_NOFILE',0,FpGetRLimit(RLIMIT_NOFILE,@lLimit));
  AssertTrue('The soft RLIMIT_NOFILE is finite and not 0',(lLimit.rlim_cur>0) and (lLimit.rlim_cur<>High(rlim_t)));
  AssertEquals('FpGetRLimit with nil',-1,FpGetRLimit(RLIMIT_CORE,nil));
  AssertEquals('FpSetRLimit with nil',-1,FpSetRLimit(RLIMIT_CORE,nil));
end;


Function TestRLimitRange : TTestString;

const
  LimitName = 'Max file size';

var
  lLimit: TRLimit;

begin
  Result:='';
  if ProcLimit(LimitName,True)<>'unlimited' then
    begin
    Ignore('The hard RLIMIT_FSIZE is not unlimited');
    exit;
    end;
  AssertEquals('Get RLIMIT_FSIZE',0,FpGetRLimit(RLIMIT_FSIZE,@lLimit));
  AssertTrue('An unlimited hard limit is RLIM_INFINITY',lLimit.rlim_max=High(rlim_t));
  lLimit.rlim_cur:=rlim_t($80000001);
  AssertEquals('Set a limit above 2 GB',0,FpSetRLimit(RLIMIT_FSIZE,@lLimit));
  AssertEquals('Get a limit above 2 GB',0,FpGetRLimit(RLIMIT_FSIZE,@lLimit));
  AssertTrue('The soft limit above 2 GB',lLimit.rlim_cur=rlim_t($80000001));
  AssertTrue('The hard limit stays RLIM_INFINITY',lLimit.rlim_max=High(rlim_t));
  lLimit.rlim_cur:=High(rlim_t);
  AssertEquals('Set RLIM_INFINITY',0,FpSetRLimit(RLIMIT_FSIZE,@lLimit));
  AssertEquals('The soft limit of the kernel','unlimited',ProcLimit(LimitName,False));
  AssertEquals('Get RLIM_INFINITY',0,FpGetRLimit(RLIMIT_FSIZE,@lLimit));
  AssertTrue('The soft limit RLIM_INFINITY',lLimit.rlim_cur=High(rlim_t));
end;


// Returns the nice value of the process from the system call
function KernelNice: cint;

begin
  Result:=20-do_syscall(syscall_nr_getpriority,PRIO_PROCESS,0);
end;


Function TestPriority : TTestString;

var
  lNice: cint;

begin
  Result:='';
  lNice:=KernelNice;
  if lNice>5 then
    begin
    Ignore('The nice value '+IntToStr(lNice)+' is above 5');
    exit;
    end;
  AssertEquals('fpGetPriority returns the nice value',lNice,fpGetPriority(PRIO_PROCESS,0));
  AssertEquals('fpSetPriority 5',0,fpSetPriority(PRIO_PROCESS,0,5));
  AssertEquals('The nice value after fpSetPriority 5',5,KernelNice);
  AssertEquals('fpGetPriority after fpSetPriority 5',5,fpGetPriority(PRIO_PROCESS,0));
  AssertEquals('fpNice 3',0,fpNice(3));
  AssertEquals('fpNice 3 raises the nice value',8,KernelNice);
  AssertEquals('fpSetPriority 25',0,fpSetPriority(PRIO_PROCESS,0,25));
  AssertEquals('The highest nice value after fpSetPriority 25',19,KernelNice);
  AssertEquals('fpNice 100',0,fpNice(100));
  AssertEquals('fpNice 100 keeps the highest nice value',19,KernelNice);
  fpSetErrno(0);
  AssertEquals('fpSetPriority with an invalid which',-1,fpSetPriority(99,0,0));
  AssertEquals('The error of an invalid which',ESysEINVAL,fpGetErrno);
  if fpGetEUid<>0 then
    begin
    AssertEquals('fpNice -1 without permission',-1,fpNice(-1));
    AssertEquals('The error of fpNice -1 without permission',ESysEPERM,fpGetErrno);
    AssertEquals('fpNice -1 without permission keeps the nice value',19,KernelNice);
    AssertEquals('fpSetPriority 10 without permission',-1,fpSetPriority(PRIO_PROCESS,0,10));
    AssertEquals('The error of fpSetPriority 10 without permission',ESysEACCES,fpGetErrno);
    end;
end;


// Calls fpSelect for reading aHandle with a time out, returns the remaining time in aSec and aUSec
function SelectRead(aHandle: cint; var aSec, aUSec: Int64): cint;

var
  lReadSet: TFDSet;
  lTimeOut: TTimeVal;

begin
  fpFD_ZERO(lReadSet);
  fpFD_SET(aHandle,lReadSet);
  lTimeOut.tv_sec:=aSec;
  lTimeOut.tv_usec:=aUSec;
  Result:=fpSelect(aHandle+1,@lReadSet,nil,nil,@lTimeOut);
  aSec:=lTimeOut.tv_sec;
  aUSec:=lTimeOut.tv_usec;
end;


Function TestSelect : TTestString;

var
  lPipe: TFilDes;
  lSec, lUSec: Int64;
  lByte: Byte;

begin
  Result:='';
  AssertEquals('Create a pipe',0,fpPipe(lPipe));
  try
    lSec:=0;
    lUSec:=200000;
    AssertEquals('fpSelect without data times out',0,SelectRead(lPipe[0],lSec,lUSec));
    AssertEquals('The remaining seconds after the time out',0,lSec);
    AssertEquals('The remaining microseconds after the time out',0,lUSec);
    lByte:=1;
    AssertEquals('Write to the pipe',1,Int64(fpWrite(lPipe[1],lByte,1)));
    lSec:=10;
    lUSec:=0;
    AssertEquals('fpSelect with data',1,SelectRead(lPipe[0],lSec,lUSec));
    AssertEquals('The remaining seconds with data',9,lSec);
    lSec:=0;
    lUSec:=1500000;
    AssertEquals('fpSelect with more than 1000000 microseconds',1,SelectRead(lPipe[0],lSec,lUSec));
  finally
    fpClose(lPipe[0]);
    fpClose(lPipe[1]);
  end;
end;


const
  CLONE_NEWUSER = $10000000;
  LargeId = 100000;

function c_getuid: cuint32; cdecl; external 'c' name 'getuid';
function c_geteuid: cuint32; cdecl; external 'c' name 'geteuid';
function c_getgid: cuint32; cdecl; external 'c' name 'getgid';
function c_getegid: cuint32; cdecl; external 'c' name 'getegid';
function c_getgroups(aSize: cint; aList: PGid): cint; cdecl; external 'c' name 'getgroups';
function c_unshare(aFlags: cint): cint; cdecl; external 'c' name 'unshare';


Function TestIds : TTestString;

var
  lOurs, lLibc: array[0..255] of TGid;
  lCount, i: cint;

begin
  Result:='';
  AssertEquals('FpGetUid',c_getuid,cuint32(FpGetUid));
  AssertEquals('FpGetEUid',c_geteuid,cuint32(FpGetEUid));
  AssertEquals('FpGetGid',c_getgid,cuint32(FpGetGid));
  AssertEquals('FpGetEGid',c_getegid,cuint32(FpGetEGid));
  FillChar(lOurs,SizeOf(lOurs),$FF);
  lCount:=FpGetGroups(Length(lOurs),pGrpArr(@lOurs)^);
  AssertEquals('The number of groups',c_getgroups(Length(lLibc),@lLibc[0]),lCount);
  for i:=0 to lCount-1 do
    AssertEquals('Group '+IntToStr(i),cuint32(lLibc[i]),cuint32(lOurs[i]));
end;


// Writes aText to the file aName
function WriteProcFile(const aName: RawByteString; const aText: string): Boolean;

var
  lFd: cint;
  lText: RawByteString;

begin
  lText:=RawByteString(aText);
  lFd:=FpOpen(aName,O_WRONLY);
  Result:=(lFd>=0) and (FpWrite(lFd,lText[1],Length(lText))=Length(lText));
  if lFd>=0 then
    FpClose(lFd);
end;


// Enters a user namespace where the user and group id are LargeId
function EnterNamespace: Boolean;

var
  lUid, lGid: string;

begin
  lUid:=IntToStr(FpGetUid);
  lGid:=IntToStr(FpGetGid);
  Result:=(c_unshare(CLONE_NEWUSER)=0) and
    WriteProcFile('/proc/self/setgroups','deny') and
    WriteProcFile('/proc/self/uid_map',IntToStr(LargeId)+' '+lUid+' 1') and
    WriteProcFile('/proc/self/gid_map',IntToStr(LargeId)+' '+lGid+' 1');
end;


Function TestLargeIds : TTestString;

var
  lFile: RawByteString;
  lFd, lRes: cint;
  lStat: TStat;

begin
  Result:='';
  lFile:=RawByteString(GetTempDir+'utbaseunix.'+IntToStr(FpGetPid));
  if not EnterNamespace then
    begin
    Ignore('No user namespace available');
    exit;
    end;
  AssertEquals('FpGetUid',LargeId,Int64(FpGetUid));
  AssertEquals('FpGetEUid',LargeId,Int64(FpGetEUid));
  AssertEquals('FpGetGid',LargeId,Int64(FpGetGid));
  AssertEquals('FpGetEGid',LargeId,Int64(FpGetEGid));
  AssertEquals('FpSetUid',0,FpSetUid(LargeId));
  AssertEquals('FpSetGid',0,FpSetGid(LargeId));
  AssertEquals('setreuid',0,setreuid(TUid(-1),LargeId));
  AssertEquals('setregid',0,setregid(TUid(-1),LargeId));
  lFd:=FpOpen(lFile,O_WRONLY or O_CREAT or O_TRUNC,&600);
  AssertTrue('Create a file',lFd>=0);
  FpClose(lFd);
  lRes:=FpChown(PAnsiChar(lFile),LargeId,LargeId);
  FillChar(lStat,SizeOf(lStat),0);
  FpStat(lFile,lStat);
  FpUnlink(lFile);
  AssertEquals('FpChown',0,lRes);
  AssertEquals('The owner after FpChown',LargeId,Int64(lStat.st_uid));
  AssertEquals('The group after FpChown',LargeId,Int64(lStat.st_gid));
end;


{$IF DEFINED(CPUMIPS) or DEFINED(CPUSPARC) or DEFINED(CPUSPARC64) or DEFINED(CPUPOWERPC) or DEFINED(CPUPOWERPC64)
  or DEFINED(CPUARM) or DEFINED(CPUAARCH64) or DEFINED(CPUM68K) or DEFINED(CPUX86_64) or DEFINED(CPUI386)}
{$DEFINE KERNELCONSTANTS}

Function TestConstants : TTestString;

type
  TKernelConstants = record
    WrNorm, WrBand: Int64;
    GrowsDown, DenyWrite, Executable, Locked, NoReserve: Int64;
    DSync, Sync, Directory, NoFollow, Direct: Int64;
    Flusho: Int64;
  end;

const
  Kernel: TKernelConstants = (
{$IF DEFINED(CPUMIPS)}
    WrNorm: $4; WrBand: $100;
    GrowsDown: $1000; DenyWrite: $2000; Executable: $4000; Locked: $8000; NoReserve: $400;
    DSync: $10; Sync: $4010; Directory: $10000; NoFollow: $20000; Direct: $8000;
    Flusho: $2000
{$ELSEIF DEFINED(CPUSPARC) or DEFINED(CPUSPARC64)}
    WrNorm: $4; WrBand: $100;
    GrowsDown: $200; DenyWrite: $800; Executable: $1000; Locked: $100; NoReserve: $40;
    DSync: $2000; Sync: $802000; Directory: $10000; NoFollow: $20000; Direct: $100000;
    Flusho: $2000
{$ELSEIF DEFINED(CPUPOWERPC) or DEFINED(CPUPOWERPC64)}
    WrNorm: $100; WrBand: $200;
    GrowsDown: $100; DenyWrite: $800; Executable: $1000; Locked: $80; NoReserve: $40;
    DSync: $1000; Sync: $101000; Directory: $4000; NoFollow: $8000; Direct: $20000;
    Flusho: $800000
{$ELSEIF DEFINED(CPUX86_64) or DEFINED(CPUI386)}
    WrNorm: $100; WrBand: $200;
    GrowsDown: $100; DenyWrite: $800; Executable: $1000; Locked: $2000; NoReserve: $4000;
    DSync: $1000; Sync: $101000; Directory: $10000; NoFollow: $20000; Direct: $4000;
    Flusho: $1000
{$ELSE}
    WrNorm: $100; WrBand: $200;
    GrowsDown: $100; DenyWrite: $800; Executable: $1000; Locked: $2000; NoReserve: $4000;
    DSync: $1000; Sync: $101000; Directory: $4000; NoFollow: $8000; Direct: $10000;
    Flusho: $1000
{$ENDIF}
  );

begin
  Result:='';
  AssertEquals('POLLWRNORM',Kernel.WrNorm,Int64(POLLWRNORM));
  AssertEquals('POLLWRBAND',Kernel.WrBand,Int64(POLLWRBAND));
  AssertEquals('MAP_GROWSDOWN',Kernel.GrowsDown,Int64(MAP_GROWSDOWN));
  AssertEquals('MAP_DENYWRITE',Kernel.DenyWrite,Int64(MAP_DENYWRITE));
  AssertEquals('MAP_EXECUTABLE',Kernel.Executable,Int64(MAP_EXECUTABLE));
  AssertEquals('MAP_LOCKED',Kernel.Locked,Int64(MAP_LOCKED));
  AssertEquals('MAP_NORESERVE',Kernel.NoReserve,Int64(MAP_NORESERVE));
  AssertEquals('O_DSYNC',Kernel.DSync,Int64(O_DSYNC));
  AssertEquals('O_SYNC',Kernel.Sync,Int64(O_SYNC));
  AssertEquals('O_DIRECTORY',Kernel.Directory,Int64(O_DIRECTORY));
  AssertEquals('O_NOFOLLOW',Kernel.NoFollow,Int64(O_NOFOLLOW));
  AssertEquals('O_DIRECT',Kernel.Direct,Int64(O_DIRECT));
  AssertEquals('FLUSHO',Kernel.Flusho,Int64(FLUSHO));
  AssertEquals('EXTA',14,Int64(EXTA));
  AssertEquals('EXTB',15,Int64(EXTB));
end;
{$ENDIF}


{$IFDEF CPU32}
const
  LockFile: RawByteString = 'utbaseunix.tmp';
  LockStart = Int64(3) shl 30;
  LockLength = 4096;


// Returns a lock record of type aType for the whole test range
function TestLock(aType: cint): FLock64;

begin
  FillChar(Result,SizeOf(Result),0);
  Result.l_type:=aType;
  Result.l_whence:=SEEK_SET;
  Result.l_start:=LockStart;
  Result.l_len:=LockLength;
end;


// Checks the lock of another process
Function CheckLockOfParent : TTestString;

var
  lFd: cint;
  lLock: FLock64;

begin
  Result:='';
  lFd:=fpOpen(LockFile,O_RDWR);
  AssertTrue('The child opens the file',lFd>=0);
  lLock:=TestLock(F_WRLCK);
  lLock.l_start:=0;
  lLock.l_len:=0;
  AssertEquals('F_GetLk64',0,fpFcntl(lFd,F_GetLk64,lLock));
  AssertEquals('The type of the lock',F_WRLCK,lLock.l_type);
  AssertEquals('The start of the lock',LockStart,Int64(lLock.l_start));
  AssertEquals('The length of the lock',LockLength,Int64(lLock.l_len));
  AssertEquals('The process of the lock',fpGetPPid,lLock.l_pid);
  lLock:=TestLock(F_WRLCK);
  Inc(lLock.l_start,10);
  lLock.l_len:=1;
  AssertEquals('F_SetLk64 in the locked range',-1,fpFcntl(lFd,F_SetLk64,lLock));
  AssertTrue('The error of F_SetLk64 in the locked range',(fpGetErrno=ESysEAGAIN) or (fpGetErrno=ESysEACCES));
  fpClose(lFd);
end;


var
  gLockFd: cint;


// Creates the lock file with a write lock
Function SetupLock : TTestString;

var
  lLock: FLock64;

begin
  Result:='';
  gLockFd:=fpOpen(LockFile,O_RDWR or O_CREAT or O_TRUNC,&600);
  if gLockFd<0 then
    exit('Cannot create the lock file');
  lLock:=TestLock(F_WRLCK);
  if fpFcntl(gLockFd,F_SetLk64,lLock)<>0 then
    Result:='F_SetLk64 cannot set a write lock above 2 GB';
end;


// Removes the lock file
Function TearDownLock : TTestString;

begin
  Result:='';
  fpClose(gLockFd);
  fpUnlink(LockFile);
end;


Function TestUnlock : TTestString;

var
  lLock: FLock64;

begin
  Result:='';
  lLock:=TestLock(F_UNLCK);
  AssertEquals('F_SetLk64 removes the lock',0,fpFcntl(gLockFd,F_SetLk64,lLock));
  lLock.l_type:=F_RDLCK;
  AssertEquals('F_SetLk64 sets a read lock above 2 GB',0,fpFcntl(gLockFd,F_SetLk64,lLock));
end;


Function TestLockLayout : TTestString;

begin
  Result:='';
{$IF DEFINED(CPUI386) or DEFINED(CPUM68K)}
  AssertEquals('Size of FLock64',24,SizeOf(FLock64));
  AssertEquals('Offset of l_start',4,Int64(PtrUInt(@FLock64(nil^).l_start)));
{$ELSE}
  AssertEquals('Size of FLock64',32,SizeOf(FLock64));
  AssertEquals('Offset of l_start',8,Int64(PtrUInt(@FLock64(nil^).l_start)));
{$ENDIF}
  AssertEquals('F_GetLk64',{$IFDEF CPUMIPS}33{$ELSE}12{$ENDIF},Int64(F_GetLk64));
  AssertEquals('F_SetLk64',{$IFDEF CPUMIPS}34{$ELSE}13{$ENDIF},Int64(F_SetLk64));
  AssertEquals('F_SetLkW64',{$IFDEF CPUMIPS}35{$ELSE}14{$ENDIF},Int64(F_SetLkW64));
  AssertEquals('F_RDLCK',{$IFDEF CPUSPARC}1{$ELSE}0{$ENDIF},Int64(F_RDLCK));
  AssertEquals('F_WRLCK',{$IFDEF CPUSPARC}2{$ELSE}1{$ENDIF},Int64(F_WRLCK));
  AssertEquals('F_UNLCK',{$IFDEF CPUSPARC}3{$ELSE}2{$ENDIF},Int64(F_UNLCK));
end;


Function TestStatFS64 : TTestString;

const
  Root: RawByteString = '/';

var
  lFs: TStatfs;
  lFs64, lFd64: TStatfs64;
  lFd: cint;
  lDrive: Byte;
  lSize, lFree: Int64;

begin
  Result:='';
{$IFDEF CPUMIPS}
  AssertEquals('Offset of blocks',16,Int64(PtrUInt(@PStatfs64(nil)^.blocks)));
  AssertEquals('Offset of bavail',48,Int64(PtrUInt(@PStatfs64(nil)^.bavail)));
  AssertEquals('Size of TStatfs64',96,SizeOf(TStatfs64));
{$ELSE}
  AssertEquals('Offset of blocks',8,Int64(PtrUInt(@PStatfs64(nil)^.blocks)));
  AssertEquals('Offset of fsid',48,Int64(PtrUInt(@PStatfs64(nil)^.fsid)));
  {$IF DEFINED(CPUI386) or DEFINED(CPUM68K)}
  AssertEquals('Size of TStatfs64',84,SizeOf(TStatfs64));
  {$ELSE}
  AssertTrue('Size of TStatfs64',(SizeOf(TStatfs64)=88) {$IFDEF CPUARM}or (SizeOf(TStatfs64)=84){$ENDIF});
  {$ENDIF}
{$ENDIF}
  FillChar(lFs64,SizeOf(lFs64),$55);
  AssertEquals('fpStatFS64',0,fpStatFS64(PAnsiChar(Root),@lFs64));
  AssertTrue('bsize is positive',lFs64.bsize>0);
  AssertTrue('The block counts of fpStatFS64',(lFs64.blocks>0) and (lFs64.bfree<=lFs64.blocks) and (lFs64.bavail<=lFs64.blocks));
  AssertTrue('namelen is positive',lFs64.namelen>0);
  lFd:=fpOpen(Root,O_RDONLY);
  AssertTrue('Open the root directory',lFd>=0);
  FillChar(lFd64,SizeOf(lFd64),$AA);
  AssertEquals('fpfStatFS64',0,fpfStatFS64(lFd,@lFd64));
  fpClose(lFd);
  AssertTrue('fpfStatFS64 and fpStatFS64 agree',(lFd64.fstype=lFs64.fstype) and (lFd64.bsize=lFs64.bsize) and
    (lFd64.blocks=lFs64.blocks) and (lFd64.fsid[0]=lFs64.fsid[0]) and (lFd64.fsid[1]=lFs64.fsid[1]) and
    (lFd64.namelen=lFs64.namelen));
  if fpStatFS(PAnsiChar(Root),@lFs)=0 then
    begin
    AssertTrue('fpStatFS and fpStatFS64 agree',(lFs.fstype=lFs64.fstype) and (lFs.bsize=lFs64.bsize) and
      (lFs.blocks=lFs64.blocks) and (lFs.fsid[0]=lFs64.fsid[0]) and (lFs.fsid[1]=lFs64.fsid[1]) and
      (lFs.namelen=lFs64.namelen) and (lFs.frsize=lFs64.frsize));
    AssertTrue('The counts of fpStatFS',(lFs.bfree<=lFs.blocks) and (lFs.bavail<=lFs.bfree) and (lFs.ffree<=lFs.files));
    end
  else
    begin
    AssertEquals('The error of fpStatFS',ESysEOVERFLOW,fpGetErrno);
    AssertTrue('fpStatFS fails for a file system with 2^32 or more blocks',lFs64.blocks shr 32<>0);
    end;
  lDrive:=AddDisk(string(Root));
  lSize:=DiskSize(lDrive);
  lFree:=DiskFree(lDrive);
  AssertEquals('DiskSize',Int64(lFs64.blocks)*lFs64.bsize,lSize);
  AssertTrue('DiskFree is between 0 and DiskSize',(lFree>=0) and (lFree<=lSize));
end;
{$ENDIF CPU32}
{$ENDIF LINUX}


{$IF DEFINED(LINUX) or DEFINED(ANDROID) or DEFINED(FREEBSD) or DEFINED(DARWIN)}
{$DEFINE PTHREADTYPES}

function pthread_mutexattr_init(p: Pointer): cint; cdecl; external 'c';
function pthread_condattr_init(p: Pointer): cint; cdecl; external 'c';
function pthread_attr_init(p: Pointer): cint; cdecl; external 'c';
function pthread_mutex_init(p, attr: Pointer): cint; cdecl; external 'c';
function pthread_cond_init(p, attr: Pointer): cint; cdecl; external 'c';
function pthread_rwlock_init(p, attr: Pointer): cint; cdecl; external 'c';

type
  TInitFunc = function(p: Pointer): cint; cdecl;
  TInitAttrFunc = function(p, attr: Pointer): cint; cdecl;


// Checks that the init function of aName writes nothing after the first aSize bytes
procedure CheckInitSize(const aName: string; aSize: Integer; aInit: TInitFunc; aInitAttr: TInitAttrFunc);

const
  Guard = $5A;

var
  lBuffer: array[0..255] of Byte;
  lData: PByte;
  lRes: cint;
  i: Integer;

begin
  FillChar(lBuffer,SizeOf(lBuffer),Guard);
  lData:=Align(PByte(@lBuffer),16);
  if Assigned(aInit) then
    lRes:=aInit(lData)
  else
    lRes:=aInitAttr(lData,nil);
  AssertEquals('The init function of '+aName,0,lRes);
  for i:=High(lBuffer)-16 downto aSize do
    AssertEquals(aName+' has '+IntToStr(aSize)+' bytes, byte '+IntToStr(i)+' is not written',Guard,Integer(lData[i]));
end;


Function TestPThreadSizes : TTestString;

begin
  Result:='';
  CheckInitSize('pthread_mutexattr_t',SizeOf(pthread_mutexattr_t),@pthread_mutexattr_init,nil);
  CheckInitSize('pthread_condattr_t',SizeOf(pthread_condattr_t),@pthread_condattr_init,nil);
  CheckInitSize('pthread_attr_t',SizeOf(pthread_attr_t),@pthread_attr_init,nil);
  CheckInitSize('pthread_mutex_t',SizeOf(pthread_mutex_t),nil,@pthread_mutex_init);
  CheckInitSize('pthread_cond_t',SizeOf(pthread_cond_t),nil,@pthread_cond_init);
  CheckInitSize('pthread_rwlock_t',SizeOf(pthread_rwlock_t),nil,@pthread_rwlock_init);
end;
{$ENDIF}


{$IFDEF DARWIN}
function getfsstat(buf: pstatfs; bufsize: cint; flags: cint): cint; cdecl; external 'c' name 'getfsstat';


Function TestStatFSNames : TTestString;

const
  MNT_WAIT = 1;

var
  lList: array[0..127] of tstatfs;
  lCount, i: Integer;

begin
  Result:='';
  lCount:=getfsstat(@lList,SizeOf(lList),MNT_WAIT);
  AssertTrue('There is a file system',lCount>0);
  for i:=0 to lCount-1 do
    begin
    AssertTrue('fstypename of file system '+IntToStr(i),lList[i].fstypename[0]<>#0);
    AssertTrue('mountpoint of file system '+IntToStr(i),lList[i].mountpoint[0]<>#0);
    AssertTrue('mntfromname of file system '+IntToStr(i),lList[i].mntfromname[0]<>#0);
    end;
end;
{$ENDIF}


var
  Suite : PSuite;

initialization
  Suite:=EnsureSuite('BaseUnix');
  AddChildTest('Signal',@TestSignal,Suite);
  AddChildTest('Pause',@TestPause,Suite);
{$IF DEFINED(LINUX) or DEFINED(BSD)}
  AddChildTest('SigCode',@TestSigCode,Suite);
  AddChildTest('SigPending',@TestSigPending,Suite);
{$ENDIF}
{$IF DEFINED(LINUX) or DEFINED(ANDROID) or DEFINED(BSD)}
  AddChildTest('IntervalTimerOneShot',@TestIntervalTimerOneShot,Suite);
  AddChildTest('IntervalTimerPeriodic',@TestIntervalTimerPeriodic,Suite);
  AddChildTest('IntervalTimerCPU',@TestIntervalTimerCPU,Suite);
  AddChildTest('IntervalTimerErrors',@TestIntervalTimerErrors,Suite);
{$ENDIF}
{$IFDEF LINUX}
  AddChildTest('SigActionMask',@TestSigActionMask,Suite);
  AddChildTest('SigAltStack',@TestSigAltStack,Suite);
  AddTest('SigInfoLayout',@TestSigInfoLayout,Suite);
  AddChildTest('SigInfoPoll',@TestSigInfoPoll,Suite);
  {$IFDEF CPUX86_64}
  AddTest('SigContextLayout',@TestSigContextLayout,Suite);
  AddChildTest('SigContext',@TestSigContext,Suite);
  {$ENDIF}
  AddChildTest('RLimit',@TestRLimit,Suite);
  AddChildTest('RLimitRange',@TestRLimitRange,Suite);
  AddChildTest('Priority',@TestPriority,Suite);
  AddTest('Select',@TestSelect,Suite);
  AddTest('Ids',@TestIds,Suite);
  AddChildTest('LargeIds',@TestLargeIds,Suite);
  {$IFDEF KERNELCONSTANTS}
  AddTest('Constants',@TestConstants,Suite);
  {$ENDIF}
  {$IFDEF CPU32}
  AddTest('StatFS64',@TestStatFS64,Suite);
  Suite:=AddSuite('Lock64',@SetupLock,@TearDownLock,Suite);
  AddTest('Layout',@TestLockLayout,Suite);
  AddChildTest('OtherProcess',@CheckLockOfParent,Suite);
  AddTest('Unlock',@TestUnlock,Suite);
  {$ENDIF}
{$ENDIF}
{$IF DEFINED(PTHREADTYPES) or DEFINED(DARWIN)}
  Suite:=EnsureSuite('UnixType');
{$ENDIF}
{$IFDEF PTHREADTYPES}
  AddTest('PThreadSizes',@TestPThreadSizes,Suite);
{$ENDIF}
{$IFDEF DARWIN}
  AddTest('StatFSNames',@TestStatFSNames,Suite);
{$ENDIF}
end.
