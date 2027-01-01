unit utthreads;

{$mode objfpc}{$H+}

interface

implementation

{$IF NOT DEFINED(GO32V2) and NOT DEFINED(MSDOS) and NOT DEFINED(WASIP1)}
{$IF DEFINED(WIN32) or DEFINED(WIN64) or DEFINED(LINUX) or DEFINED(FREEBSD) or DEFINED(DARWIN) or DEFINED(ANDROID)}
  {$DEFINE TEST_WAITFOR}
{$ENDIF}

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

const
  // Time in milliseconds after which a test is stopped
  TestTimeout = 60000;

type
  // Stops the program when a test does not end
  TWatchdog = class(TThread)
  protected
    procedure Execute; override;
  end;

  // Does nothing, and counts its calls
  TEmptyThread = class(TThread)
  protected
    procedure Execute; override;
  public
    destructor Destroy; override;
  end;

  // Waits a while and returns a value
  TResultThread = class(TThread)
  private
    FDelay,FResult: Integer;
  protected
    procedure Execute; override;
  public
    constructor Create(aSuspended: Boolean; aDelay, aResult: Integer);
    destructor Destroy; override;
  end;

  // Returns the result of waiting for another thread
  TWaiter = class(TThread)
  private
    FTarget: TThread;
  protected
    procedure Execute; override;
  public
    constructor Create(aTarget: TThread);
  end;

  // Methods for the main thread
  TMainMethods = class
  public
    Target: TThread;
    WaitResult: Integer;
    procedure Count;
    procedure Requeue;
    procedure RemoveAndAdd;
    procedure Removed;
    procedure Delayed;
    procedure FailObject;
    procedure FreeSender(aSender: TObject);
    procedure CountSender(aSender: TObject);
    procedure QueueSleep(aSender: TObject);
    procedure DoSleep;
    procedure WaitForTarget;
  end;

  // Calls TMainMethods.Count in the main thread until it is terminated
  TSyncThread = class(TThread)
  protected
    procedure Execute; override;
  end;

var
  WatchdogThread: TWatchdog;
  WatchdogEvent: PRTLEvent;
  Methods: TMainMethods;
  ExecuteCount: LongInt;
  DestroyCount: LongInt;
  CallCount: Integer;
  RemovedCount: Integer;
  DelayedCount: Integer;
  HelperStarted: Boolean;

procedure TWatchdog.Execute;

begin
  RTLEventWaitFor(WatchdogEvent,TestTimeout);
  if Terminated then
    Exit;
  Writeln('Thread test does not end');
  Halt(4);
end;


procedure TEmptyThread.Execute;

begin
  InterlockedIncrement(ExecuteCount);
end;


destructor TEmptyThread.Destroy;

begin
  InterlockedIncrement(DestroyCount);
  inherited Destroy;
end;


constructor TResultThread.Create(aSuspended: Boolean; aDelay, aResult: Integer);

begin
  FDelay:=aDelay;
  FResult:=aResult;
  inherited Create(aSuspended);
end;


destructor TResultThread.Destroy;

begin
  InterlockedIncrement(DestroyCount);
  inherited Destroy;
end;


procedure TResultThread.Execute;

begin
  Sleep(FDelay);
  ReturnValue:=FResult;
end;


constructor TWaiter.Create(aTarget: TThread);

begin
  FTarget:=aTarget;
  inherited Create(False);
end;


procedure TWaiter.Execute;

begin
  ReturnValue:=FTarget.WaitFor;
end;


procedure TSyncThread.Execute;

begin
  while not Terminated do
    Synchronize(@Methods.Count);
end;


procedure TMainMethods.Count;

begin
  Inc(CallCount);
end;


procedure TMainMethods.Requeue;

begin
  Inc(CallCount);
  TThread.ForceQueue(nil,@Requeue);
end;


procedure TMainMethods.RemoveAndAdd;

begin
  TThread.RemoveQueuedEvents(@Removed);
  TThread.ForceQueue(nil,@Count);
end;


procedure TMainMethods.Removed;

begin
  Inc(RemovedCount);
end;


procedure TMainMethods.Delayed;

begin
  Inc(DelayedCount);
end;


procedure TMainMethods.FailObject;

begin
  raise TObject.Create;
end;


procedure TMainMethods.FreeSender(aSender: TObject);

begin
  Inc(CallCount);
  aSender.Free;
end;


procedure TMainMethods.CountSender(aSender: TObject);

begin
  Inc(CallCount);
end;


procedure TMainMethods.QueueSleep(aSender: TObject);

begin
  TThread.Queue(nil,@DoSleep);
end;


procedure TMainMethods.DoSleep;

begin
  Sleep(500);
end;


procedure TMainMethods.WaitForTarget;

begin
  HelperStarted:=True;
  WaitResult:=Target.WaitFor;
end;


// Resets the counters and starts the watchdog
function SetupTest: TTestString;

begin
  Result:='';
  ExecuteCount:=0;
  DestroyCount:=0;
  CallCount:=0;
  RemovedCount:=0;
  DelayedCount:=0;
  HelperStarted:=False;
  Methods:=TMainMethods.Create;
  WatchdogEvent:=RTLEventCreate;
  WatchdogThread:=TWatchdog.Create(False);
end;


// Stops the watchdog
function TeardownTest: TTestString;

begin
  Result:='';
  WatchdogThread.Terminate;
  RTLEventSetEvent(WatchdogEvent);
  WatchdogThread.WaitFor;
  FreeAndNil(WatchdogThread);
  RTLEventDestroy(WatchdogEvent);
  FreeAndNil(Methods);
end;


procedure TestStart;

var
  lThread: TEmptyThread;

begin
  lThread:=TEmptyThread.Create(True);
  lThread.Start;
  lThread.WaitFor;
  AssertEquals('tw16326: Execute of a suspended thread runs after Start',1,ExecuteCount);
  lThread.Free;
end;


// Checks that memory use grows less than 10 bytes for each call of aProc
procedure CheckLeaks(const aMessage: String; aProc: TProcedure);

const
  cCalls = 1000;

var
  lUsed: Int64;
  I: Integer;

begin
  aProc();
  lUsed:=GetHeapStatus.TotalAllocated;
  for I:=1 to cCalls do
    aProc();
  lUsed:=Int64(GetHeapStatus.TotalAllocated)-lUsed;
  AssertTrue(aMessage+', bytes in use: '+IntToStr(lUsed),lUsed<10*cCalls);
end;


procedure FreeSuspendedThread;

begin
  TEmptyThread.Create(True).Free;
end;


procedure TestFreeSuspended;

begin
  CheckLeaks('tw17560: A suspended thread that is freed does not leak',@FreeSuspendedThread);
  AssertEquals('tw17560: Execute does not run when a suspended thread is freed',0,ExecuteCount);
end;


// Waits until aCount threads are destroyed
procedure WaitDestroyed(aCount: Integer);

begin
  while DestroyCount<aCount do
    Sleep(5);
  Sleep(50);
end;


procedure TestManyThreads;

const
  cThreads = 500;

var
  lThread: TEmptyThread;
  I: Integer;

begin
  for I:=1 to cThreads do
    begin
    try
      lThread:=TEmptyThread.Create(True);
    except
      on E: EThread do
        begin
        Sleep(1000);
        lThread:=TEmptyThread.Create(True);
        end;
    end;
    lThread.FreeOnTerminate:=True;
    lThread.Start;
    end;
  WaitDestroyed(cThreads);
  AssertEquals('tw10815: Number of threads that ran',cThreads,ExecuteCount);
end;


procedure TestResume;

const
  cThreads = 100;

var
  lThreads: array[1..cThreads] of TResultThread;
  I: Integer;

begin
  for I:=1 to cThreads do
    begin
    lThreads[I]:=TResultThread.Create(True,60,0);
    lThreads[I].FreeOnTerminate:=True;
    end;
  for I:=1 to cThreads do
{$PUSH}
{$WARN SYMBOL_DEPRECATED OFF}
    lThreads[I].Resume;
{$POP}
  WaitDestroyed(cThreads);
  AssertEquals('tw3751, tw11006: Number of threads destroyed after Resume',cThreads,DestroyCount);
end;


type
  // Fills an array of 1 MiB on its stack
  TStackThread = class(TThread)
  protected
    procedure Execute; override;
  end;

{$PUSH}
{$S+}
procedure TStackThread.Execute;

var
  lData: array[0..1024*1024-1] of Byte;

begin
  FillChar(lData,SizeOf(lData),123);
  ReturnValue:=lData[High(lData)];
end;
{$POP}


procedure TestStackSize;

var
  lThread: TStackThread;

begin
  lThread:=TStackThread.Create(False,1024*1024+128*1024);
  AssertEquals('tw12942: Thread with a larger stack',123,lThread.WaitFor);
  AssertNull('tw12942: Thread with a larger stack raises no exception',lThread.FatalException);
  lThread.Free;
end;


type
  // Sets its state after the inherited constructor
  TRaceThread = class(TThread)
  private
    FState,FSeenState: Integer;
  protected
    procedure Execute; override;
  public
    constructor Create;
  end;

constructor TRaceThread.Create;

begin
  FState:=1;
  inherited Create(False);
  Sleep(100);
  FState:=2;
  Sleep(50);
end;


procedure TRaceThread.Execute;

begin
  FSeenState:=FState;
end;


procedure TestConstructorRace;

var
  lThreads: array[1..3] of TRaceThread;
  I: Integer;

begin
  for I:=1 to 3 do
    lThreads[I]:=TRaceThread.Create;
  for I:=1 to 3 do
    begin
    lThreads[I].WaitFor;
    AssertEquals('tw16884: Execute runs after the complete constructor',2,lThreads[I].FSeenState);
    lThreads[I].Free;
    end;
end;


type
  // Records the end of DoTerminate
  TFinishThread = class(TEmptyThread)
  protected
    procedure DoTerminate; override;
  public
    TerminateDone: Boolean;
  end;

procedure TFinishThread.DoTerminate;

begin
  Sleep(200);
  inherited DoTerminate;
  TerminateDone:=True;
  WriteBarrier;
end;


procedure TestFinished;

var
  lThread: TFinishThread;

begin
  lThread:=TFinishThread.Create(False);
  while not lThread.Finished do
    Sleep(1);
  ReadBarrier;
  AssertTrue('Finished is True only after DoTerminate',lThread.TerminateDone);
  lThread.Free;
end;


// Frees aCount threads in their OnTerminate handler
procedure CheckFreeInHandler(aCount: Integer; aFreeOnTerminate: Boolean);

var
  lThread: TResultThread;
  I: Integer;

begin
  DestroyCount:=0;
  CallCount:=0;
  for I:=1 to aCount do
    begin
    lThread:=TResultThread.Create(True,10,0);
    lThread.FreeOnTerminate:=aFreeOnTerminate;
    lThread.OnTerminate:=@Methods.FreeSender;
    lThread.Start;
    while CallCount<I do
      CheckSynchronize(10);
    Sleep(50);
    CheckSynchronize(0);
    AssertEquals('Thread is destroyed once by its OnTerminate handler',I,DestroyCount);
    end;
end;


procedure TestFreeInHandler;

begin
  CheckFreeInHandler(20,False);
end;


procedure TestFreeInHandlerFreeOnTerminate;

begin
  CheckFreeInHandler(20,True);
end;


procedure TestFreeAfterHandler;

var
  lThread: TResultThread;

begin
  lThread:=TResultThread.Create(True,10,0);
  lThread.OnTerminate:=@Methods.CountSender;
  lThread.Start;
  while CallCount<1 do
    CheckSynchronize(10);
  lThread.WaitFor;
  AssertTrue('Thread is finished after WaitFor',lThread.Finished);
  lThread.Free;
  AssertEquals('Thread freed after its OnTerminate handler is destroyed',1,DestroyCount);
end;


procedure TestSynchronize;

var
  lThread: TSyncThread;
  lWithTimeout: Boolean;

begin
  for lWithTimeout:=False to True do
    begin
    CallCount:=0;
    lThread:=TSyncThread.Create(False);
    while CallCount<10 do
      if lWithTimeout then
        CheckSynchronize(1000)
      else
        begin
        Sleep(10);
        CheckSynchronize;
        end;
    lThread.Terminate;
    lThread.WaitFor;
    AssertTrue('tw3695, tw3814: Thread that calls Synchronize ends',lThread.Finished);
    lThread.Free;
    end;
end;


procedure TestSynchronizeBound;

const
  cLimit = 300;

var
  lThreads: array[1..2] of TSyncThread;
  I,lBefore,lMax,lCalls: Integer;

begin
  for I:=1 to 2 do
    lThreads[I]:=TSyncThread.Create(False);
  lMax:=0;
  lCalls:=0;
  while CallCount<cLimit do
    begin
    lBefore:=CallCount;
    CheckSynchronize(10);
    Inc(lCalls);
    if CallCount-lBefore>lMax then
      lMax:=CallCount-lBefore;
    end;
  for I:=1 to 2 do
    lThreads[I].Terminate;
  for I:=1 to 2 do
    begin
    while not lThreads[I].Finished do
      CheckSynchronize(10);
    lThreads[I].Free;
    end;
  AssertTrue('CheckSynchronize returns while two threads call Synchronize',lCalls>1);
  AssertTrue('CheckSynchronize runs at most one entry per synchronizing thread',lMax<=2);
end;


procedure TestRequeue;

var
  I: Integer;

begin
  TThread.ForceQueue(nil,@Methods.Requeue);
  for I:=1 to 5 do
    begin
    AssertTrue('CheckSynchronize returns True when an entry ran',CheckSynchronize(0));
    AssertEquals('An entry queued by a queued method runs in the next call',I,CallCount);
    end;
  TThread.RemoveQueuedEvents(@Methods.Requeue);
  AssertFalse('CheckSynchronize returns False for an empty queue',CheckSynchronize(0));
end;


procedure TestRemoveQueued;

var
  I: Integer;

begin
  TThread.ForceQueue(nil,@Methods.RemoveAndAdd);
  TThread.ForceQueue(nil,@Methods.Removed);
  TThread.ForceQueue(nil,@Methods.Removed);
  CheckSynchronize(0);
  AssertEquals('Removed entries do not run',0,RemovedCount);
  for I:=1 to 100 do
    CheckSynchronize(0);
  AssertEquals('Entry queued after a removal runs',1,CallCount);
end;


procedure TestQueueDelayed;

var
  lStart: QWord;

begin
  TThread.ForceQueue(nil,@Methods.Delayed,200);
  TThread.ForceQueue(nil,@Methods.Count);
  AssertTrue('Due entry behind a delayed entry runs',CheckSynchronize(0));
  AssertEquals('Number of due entries that ran',1,CallCount);
  AssertEquals('Delayed entry waits for its time',0,DelayedCount);
  lStart:=GetTickCount64;
  while (DelayedCount=0) and (GetTickCount64-lStart<5000) do
    CheckSynchronize(10);
  AssertEquals('Delayed entry runs after its time',1,DelayedCount);
end;


procedure SynchronizeInMainThread;

begin
  TThread.Synchronize(nil,@Methods.Count);
end;


// Calls Queue in the main thread with a method that raises an exception
procedure QueueFailObject;

var
  lRaised: Boolean;

begin
  lRaised:=False;
  try
    TThread.Queue(nil,@Methods.FailObject);
  except
    lRaised:=True;
  end;
  AssertTrue('tw35028: Queue in the main thread passes on the exception',lRaised);
end;


procedure TestMainThreadLeaks;

begin
  CheckLeaks('tw28271: Synchronize in the main thread does not leak',@SynchronizeInMainThread);
  AssertEquals('tw28271: Synchronize in the main thread runs the method',1001,CallCount);
  CheckLeaks('tw35028: Exception in Queue in the main thread does not leak',@QueueFailObject);
end;


type
  // Calls Synchronize twice with a method that raises an exception
  TFirstFailThread = class(TThread)
  protected
    procedure Execute; override;
    procedure DoSync;
  end;

  // Calls Synchronize once with a method that raises an exception
  TSecondFailThread = class(TThread)
  protected
    procedure Execute; override;
    procedure DoSync;
  end;

var
  Event1,Event2,Event3: PRTLEvent;
  FirstCount,SecondCount: Integer;

procedure TFirstFailThread.Execute;

begin
  RTLEventSetEvent(Event1);
  try
    Synchronize(@DoSync);
  except
    on E: EAbort do;
  end;
  RTLEventSetEvent(Event3);
  RTLEventWaitFor(Event2);
  try
    Synchronize(@DoSync);
  except
    on E: EAbort do;
  end;
end;


procedure TFirstFailThread.DoSync;

begin
  Inc(FirstCount);
  raise EAbort.Create('First');
end;


procedure TSecondFailThread.Execute;

begin
  RTLEventWaitFor(Event1);
  Sleep(100);
  try
    Synchronize(@DoSync);
  except
    on E: EAbort do;
  end;
end;


procedure TSecondFailThread.DoSync;

begin
  Inc(SecondCount);
  raise EAbort.Create('Second');
end;


procedure TestSynchronizeException;

var
  lFirst: TFirstFailThread;
  lSecond: TSecondFailThread;

begin
  FirstCount:=0;
  SecondCount:=0;
  Event1:=RTLEventCreate;
  Event2:=RTLEventCreate;
  Event3:=RTLEventCreate;
  lFirst:=TFirstFailThread.Create(False);
  lSecond:=TSecondFailThread.Create(False);
  Sleep(500);
  CheckSynchronize(1000);
  CheckSynchronize(1000);
  RTLEventWaitFor(Event3);
  RTLEventSetEvent(Event2);
  CheckSynchronize(1000);
  CheckSynchronize(1000);
  AssertEquals('tw35027: Calls of the first thread',2,FirstCount);
  AssertEquals('tw35027: Calls of the second thread',1,SecondCount);
  lFirst.WaitFor;
  lSecond.WaitFor;
  AssertNull('tw35027: First thread handles its exceptions',lFirst.FatalException);
  AssertNull('tw35027: Second thread handles its exception',lSecond.FatalException);
  lFirst.Free;
  lSecond.Free;
  RTLEventDestroy(Event1);
  RTLEventDestroy(Event2);
  RTLEventDestroy(Event3);
end;


{$IFDEF TEST_WAITFOR}
type
  // Ends after TMainMethods.WaitForTarget has started
  THeldThread = class(TThread)
  protected
    procedure Execute; override;
  end;

procedure THeldThread.Execute;

begin
  while not HelperStarted do
    Sleep(10);
  Sleep(50);
  ReturnValue:=42;
end;


procedure TestWaitForFreeOnTerminate;

var
  lThread: TResultThread;
  lWaiter: TWaiter;

begin
  lThread:=TResultThread.Create(True,100,7);
  lThread.FreeOnTerminate:=True;
  lThread.OnTerminate:=@Methods.QueueSleep;
  lThread.Start;
  AssertEquals('WaitFor of a FreeOnTerminate thread in the main thread',7,lThread.WaitFor);
  AssertEquals('FreeOnTerminate thread is destroyed after WaitFor',1,DestroyCount);

  lThread:=TResultThread.Create(True,100,7);
  lThread.FreeOnTerminate:=True;
  lWaiter:=TWaiter.Create(lThread);
  lThread.Start;
  while not lWaiter.Finished do
    CheckSynchronize(10);
  AssertEquals('WaitFor of a FreeOnTerminate thread in another thread',7,lWaiter.WaitFor);
  lWaiter.Free;
  AssertEquals('FreeOnTerminate thread is destroyed after WaitFor in another thread',2,DestroyCount);
end;


procedure TestFreeWithoutWait;

begin
  TResultThread.Create(False,100,42).Free;
  TResultThread.Create(True,100,42).Free;
  AssertEquals('Threads are destroyed without WaitFor',2,DestroyCount);
end;


procedure TestWaitForTwice;

var
  lFirst,lSecond: TResultThread;
  lWaiter: TWaiter;

begin
  lFirst:=TResultThread.Create(False,20,42);
  AssertEquals('First wait',42,lFirst.WaitFor);
  AssertEquals('Second wait',42,lFirst.WaitFor);
  lFirst.Free;

  lFirst:=TResultThread.Create(False,20,42);
  AssertEquals('Wait before the other thread',42,lFirst.WaitFor);
  lSecond:=TResultThread.Create(False,300,43);
  AssertEquals('Second wait beside another thread',42,lFirst.WaitFor);
  AssertEquals('Wait for the other thread',43,lSecond.WaitFor);
  lFirst.Free;
  lSecond.Free;

  lFirst:=TResultThread.Create(False,20,42);
  AssertEquals('Wait before the newer thread',42,lFirst.WaitFor);
  lWaiter:=TWaiter.Create(lFirst);
  AssertEquals('Second wait in a newer thread',42,lWaiter.WaitFor);
  lWaiter.Free;
  lFirst.Free;

  lFirst:=TResultThread.Create(False,20,42);
  lWaiter:=TWaiter.Create(lFirst);
  AssertEquals('Wait in another thread',42,lWaiter.WaitFor);
  AssertEquals('Wait after another thread',42,lFirst.WaitFor);
  lWaiter.Free;
  lFirst.Free;
end;


procedure TestWaitForNested;

var
  lHeld: THeldThread;

begin
  lHeld:=THeldThread.Create(False);
  Methods.Target:=lHeld;
  TThread.ForceQueue(nil,@Methods.WaitForTarget);
  AssertEquals('Wait around another wait',42,lHeld.WaitFor);
  AssertEquals('Wait inside another wait',42,Methods.WaitResult);
  lHeld.Free;
end;


{$IFDEF UNIX}
type
  // Waits for itself and goes on
  TSelfWaiter = class(TThread)
  private
    FWaited: Boolean;
    FWaitResult: Integer;
  protected
    procedure Execute; override;
  end;

procedure TSelfWaiter.Execute;

begin
  FWaitResult:=WaitFor;
  FWaited:=True;
  Sleep(200);
  ReturnValue:=42;
end;


procedure TestWaitForSelf;

var
  lSelf: TSelfWaiter;
  lWaiter: TWaiter;

begin
  lSelf:=TSelfWaiter.Create(False);
  while not lSelf.FWaited do
    Sleep(10);
  lWaiter:=TWaiter.Create(lSelf);
  AssertEquals('Wait for a thread that waited for itself',42,lWaiter.WaitFor);
  AssertEquals('Wait of a thread for itself',-1,lSelf.FWaitResult);
  lWaiter.Free;
  lSelf.Free;
end;
{$ENDIF UNIX}
{$ENDIF TEST_WAITFOR}


type
  // Stores the id of the thread that runs it
  TIdThread = class(TThread)
  protected
    procedure Execute; override;
  public
    CurrentId: TThreadID;
    SystemId: TThreadID;
  end;

procedure TIdThread.Execute;

begin
  CurrentId:=GetCurrentThreadId;
  SystemId:=GetThreadID;
end;


procedure TestThreadIds;

var
  lThread: TIdThread;

begin
  AssertTrue('GetThreadID is GetCurrentThreadId in the main thread',GetThreadID=GetCurrentThreadId);
  AssertTrue('MainThreadID is the id of the main thread',MainThreadID=GetThreadID);
  lThread:=TIdThread.Create(False);
  lThread.WaitFor;
  AssertTrue('GetThreadID is GetCurrentThreadId in a thread',lThread.SystemId=lThread.CurrentId);
  AssertTrue('ThreadID is the id of the thread',lThread.ThreadID=lThread.CurrentId);
  AssertTrue('The id of a thread is not MainThreadID',lThread.CurrentId<>MainThreadID);
  lThread.Free;
end;


{$IFDEF UNIX}
// Returns whether LeaveCriticalSection raises an exception
function LeaveRaises(var aSection: TRTLCriticalSection): Boolean;

begin
  Result:=False;
  try
    LeaveCriticalSection(aSection);
  except
    on Exception do
      Result:=True;
  end;
end;


procedure TestLeaveCriticalSection;

var
  lSection: TRTLCriticalSection;

begin
  FillChar(lSection,SizeOf(lSection),#255);
  AssertTrue('Leave a critical section that is not initialized',LeaveRaises(lSection));
  InitCriticalSection(lSection);
  AssertTrue('Leave a critical section that is not entered',LeaveRaises(lSection));
  EnterCriticalSection(lSection);
  EnterCriticalSection(lSection);
  AssertFalse('Leave a critical section that is entered twice',LeaveRaises(lSection));
  AssertFalse('Leave it a second time',LeaveRaises(lSection));
  AssertTrue('Leave it a third time',LeaveRaises(lSection));
  DoneCriticalSection(lSection);
end;
{$ENDIF UNIX}


procedure RegisterTests;

var
  P: PSuite;

begin
  P:=AddSuite('Threads',EnsureSuite('Classes'));
  P^.Setup:=@SetupTest;
  P^.Teardown:=@TeardownTest;
  P^.Options:=[soSetupTearDownPerTest];
  AddTest('Start',@TestStart,P);
  AddTest('FreeSuspended',@TestFreeSuspended,P);
  AddTest('ManyThreads',@TestManyThreads,P);
  AddTest('Resume',@TestResume,P);
  AddTest('StackSize',@TestStackSize,P);
  AddTest('ConstructorRace',@TestConstructorRace,P);
  AddTest('Finished',@TestFinished,P);
  AddTest('FreeInOnTerminate',@TestFreeInHandler,P);
  AddTest('FreeInOnTerminateTwice',@TestFreeInHandlerFreeOnTerminate,P);
  AddTest('FreeAfterOnTerminate',@TestFreeAfterHandler,P);
  AddTest('Synchronize',@TestSynchronize,P);
  AddTest('SynchronizeBound',@TestSynchronizeBound,P);
  AddTest('SynchronizeException',@TestSynchronizeException,P);
  AddTest('MainThreadLeaks',@TestMainThreadLeaks,P);
  AddTest('QueueAgain',@TestRequeue,P);
  AddTest('QueueRemove',@TestRemoveQueued,P);
  AddTest('QueueDelayed',@TestQueueDelayed,P);
  AddTest('ThreadIds',@TestThreadIds,P);
{$IFDEF UNIX}
  AddTest('LeaveCriticalSection',@TestLeaveCriticalSection,P);
{$ENDIF UNIX}
{$IFDEF TEST_WAITFOR}
{$IFNDEF ANDROID}
  AddTest('WaitForFreeOnTerminate',@TestWaitForFreeOnTerminate,P);
{$ENDIF}
  AddTest('FreeWithoutWait',@TestFreeWithoutWait,P);
  AddTest('WaitForTwice',@TestWaitForTwice,P);
  AddTest('WaitForNested',@TestWaitForNested,P);
{$IFDEF UNIX}
  AddTest('WaitForSelf',@TestWaitForSelf,P);
{$ENDIF UNIX}
{$ENDIF TEST_WAITFOR}
end;


initialization
  RegisterTests;
{$ENDIF}
end.
