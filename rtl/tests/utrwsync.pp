unit utrwsync;

{$mode objfpc}
{$h+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Classes;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Classes;
{$ENDIF FPC_DOTTEDUNITS}

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

{$IF NOT DEFINED(GO32V2) and NOT DEFINED(MSDOS) and NOT DEFINED(WASIP1)}
type
  TTestProc = procedure;

  { TProcThread }

  // Runs a procedure in a thread
  TProcThread = class(TThread)
  private
    FProc : TTestProc;
  public
    // Start a thread that runs aProc
    constructor Create(aProc : TTestProc);
    procedure Execute; override;
  end;

  { TWatchdog }

  // Stops the program when a test does not end
  TWatchdog = class(TThread)
  public
    procedure Execute; override;
  end;

  { TWriteCounter }

  TWriteCounter = class(TThread)
  private
    FLocalCount : LongInt;
  public
    procedure Execute; override;
  end;

  { TReadWriteCounter }

  TReadWriteCounter = class(TThread)
  private
    FLocalCount : LongInt;
    FUpgrade : Boolean;
  public
    // Create a suspended thread that reads, and sometimes writes if aUpgrade is True
    constructor Create(aUpgrade : Boolean);
    procedure Execute; override;
  end;

var
  Lock : TMultiReadExclusiveWriteSynchronizer;
  Event1,Event2 : PRTLEvent;
  Count : LongInt;
  GotDeadlock : Boolean;
  UseRead : Boolean;
  ThreadError : String;

constructor TProcThread.Create(aProc : TTestProc);

begin
  FProc:=aProc;
  inherited Create(False);
end;


procedure TProcThread.Execute;

begin
  try
    FProc();
  except
    on E : Exception do
      ThreadError:='Unexpected exception in thread';
  end;
end;


procedure TWatchdog.Execute;

var
  I : Integer;

begin
  for I:=1 to 600 do
    begin
    if Terminated then
      Exit;
    Sleep(100);
    end;
  Writeln('Lock test does not end');
  Halt(4);
end;


procedure TWriteCounter.Execute;

var
  I,lCount,lSleep : LongInt;

begin
  for I:=1 to 500 do
    begin
    Lock.BeginWrite;
    Inc(FLocalCount);
    lCount:=Count;
    if I=250 then
      Sleep(20+Random(30))
    else if Random(100)=0 then
      Sleep(20);
    if Count<>lCount then
      ThreadError:='Write lock is not exclusive';
    Count:=lCount+1;
    Lock.EndWrite;
    lSleep:=Random(30);
    if lSleep>28 then
      Sleep(lSleep);
    end;
end;


constructor TReadWriteCounter.Create(aUpgrade : Boolean);

begin
  FUpgrade:=aUpgrade;
  inherited Create(True);
end;


procedure TReadWriteCounter.Execute;

var
  I,lCount : LongInt;

begin
  for I:=1 to 100000 do
    begin
    Lock.BeginRead;
    if FUpgrade and ((I=50000) or (Random(10000)=0)) then
      begin
      Inc(FLocalCount);
      Lock.BeginWrite;
      lCount:=Count;
      if I=50000 then
        Sleep(20+Random(30))
      else if Random(5)=0 then
        Sleep(20);
      Lock.BeginWrite;
      Count:=lCount+1;
      Lock.EndWrite;
      Lock.EndWrite;
      end;
    Lock.EndRead;
    if Random(30000)=0 then
      Sleep(30);
    end;
end;


// Runs aProc with a new lock and new events
procedure RunLockTest(aProc : TTestProc);

var
  lWatchdog : TWatchdog;

begin
  if SysGetSetting('nosync')='true' then
    Ignore('Excluded by config');
  ThreadError:='';
  Count:=0;
  Lock:=TMultiReadExclusiveWriteSynchronizer.Create;
  Event1:=RTLEventCreate;
  Event2:=RTLEventCreate;
  lWatchdog:=TWatchdog.Create(False);
  try
    aProc();
    AssertEquals('Error in thread','',ThreadError);
  finally
    lWatchdog.Terminate;
    lWatchdog.WaitFor;
    lWatchdog.Free;
    RTLEventDestroy(Event1);
    RTLEventDestroy(Event2);
    FreeAndNil(Lock);
  end;
end;


// Runs 2 procedures at the same time, each in its own thread
procedure RunThreads(aProc1,aProc2 : TTestProc);

var
  lThread1,lThread2 : TProcThread;

begin
  RTLEventResetEvent(Event1);
  RTLEventResetEvent(Event2);
  lThread1:=TProcThread.Create(aProc1);
  lThread2:=TProcThread.Create(aProc2);
  lThread1.WaitFor;
  lThread2.WaitFor;
  lThread1.Free;
  lThread2.Free;
end;


procedure CallEndRead;

begin
  Lock.EndRead;
end;


procedure CallEndWrite;

begin
  Lock.EndWrite;
end;


// Checks that aProc raises an exception
procedure CheckRaises(const aMessage : String; aProc : TTestProc);

var
  lRaised : Boolean;

begin
  lRaised:=False;
  try
    aProc();
  except
    on E : Exception do
      lRaised:=True;
  end;
  AssertTrue(aMessage,lRaised);
end;


procedure DoRecursion;

begin
  AssertTrue('Write lock',Lock.BeginWrite);
  AssertTrue('Recursive write lock',Lock.BeginWrite);
  Lock.EndWrite;
  Lock.EndWrite;
  Lock.BeginRead;
  AssertTrue('Upgrade read lock to write lock',Lock.BeginWrite);
  Lock.EndWrite;
  Lock.EndRead;
  AssertTrue('Write lock before read lock',Lock.BeginWrite);
  Lock.BeginRead;
  Lock.EndRead;
  Lock.EndWrite;
  CheckRaises('EndRead without BeginRead',@CallEndRead);
  CheckRaises('EndWrite without BeginWrite',@CallEndWrite);
end;


procedure DoWriters;

var
  lThreads : Array[1..4] of TWriteCounter;
  I,lTotal : Integer;

begin
  for I:=1 to 4 do
    lThreads[I]:=TWriteCounter.Create(True);
  for I:=1 to 4 do
    lThreads[I].Start;
  lTotal:=0;
  for I:=1 to 4 do
    begin
    lThreads[I].WaitFor;
    lTotal:=lTotal+lThreads[I].FLocalCount;
    lThreads[I].Free;
    end;
  AssertEquals('Number of writes',lTotal,Count);
end;


procedure DoReadersWriter;

var
  lThreads : Array[1..3] of TReadWriteCounter;
  I,lTotal : Integer;

begin
  for I:=1 to 3 do
    lThreads[I]:=TReadWriteCounter.Create(I=1);
  for I:=1 to 3 do
    lThreads[I].Start;
  lTotal:=0;
  for I:=1 to 3 do
    begin
    lThreads[I].WaitFor;
    lTotal:=lTotal+lThreads[I].FLocalCount;
    lThreads[I].Free;
    end;
  AssertTrue('Read lock was upgraded',lTotal>0);
  AssertEquals('Number of writes',lTotal,Count);
end;


// Upgrades a read lock while another thread has a read lock
procedure UpgradeReadLock(aSet,aWait : PRTLEvent);

var
  lLocked : Boolean;

begin
  Lock.BeginRead;
  RTLEventSetEvent(aSet);
  RTLEventWaitFor(aWait);
  lLocked:=False;
  try
    Lock.BeginWrite;
    lLocked:=True;
  except
    on E : Exception do
      GotDeadlock:=True;
  end;
  if lLocked then
    Lock.EndWrite;
  Lock.EndRead;
end;


procedure Deadlock1;

begin
  UpgradeReadLock(Event2,Event1);
end;


procedure Deadlock2;

begin
  UpgradeReadLock(Event1,Event2);
end;


procedure DoDeadlock;

begin
  GotDeadlock:=False;
  RunThreads(@Deadlock1,@Deadlock2);
  AssertTrue('Deadlock is detected',GotDeadlock);
end;


// Gets a recursive read lock while WaitForWrite waits for its write lock
procedure ReadTwice;

begin
  Lock.BeginRead;
  RTLEventSetEvent(Event2);
  RTLEventWaitFor(Event1);
  Sleep(500);
  Lock.BeginRead;
  Lock.EndRead;
  Lock.EndRead;
end;


procedure WaitForWrite;

begin
  RTLEventWaitFor(Event2);
  RTLEventSetEvent(Event1);
  Lock.BeginWrite;
  Lock.EndWrite;
end;


procedure DoWaitingWriter;

begin
  RunThreads(@ReadTwice,@WaitForWrite);
  AssertPassed('Recursive read lock with a waiting writer');
end;


// Has a lock while ReleaseOther tries to release it
procedure AcquireLock;

begin
  if UseRead then
    Lock.BeginRead
  else
    Lock.BeginWrite;
  RTLEventSetEvent(Event1);
  RTLEventWaitFor(Event2);
  if UseRead then
    Lock.EndRead
  else
    Lock.EndWrite;
end;


procedure ReleaseOther;

var
  lRaised : Boolean;

begin
  RTLEventWaitFor(Event1);
  lRaised:=False;
  try
    if UseRead then
      Lock.EndRead
    else
      Lock.EndWrite;
  except
    on E : Exception do
      lRaised:=True;
  end;
  RTLEventSetEvent(Event2);
  if not lRaised then
    ThreadError:='Lock of another thread is released';
end;


procedure DoWrongThread;

begin
  UseRead:=True;
  RunThreads(@AcquireLock,@ReleaseOther);
  AssertEquals('Read lock','',ThreadError);
  UseRead:=False;
  RunThreads(@AcquireLock,@ReleaseOther);
  AssertEquals('Write lock','',ThreadError);
end;


procedure WriteFirst;

begin
  if not Lock.BeginWrite then
    ThreadError:='BeginWrite of the first thread returns False';
  RTLEventSetEvent(Event1);
  Sleep(500);
  Lock.EndWrite;
end;


procedure WriteSecond;

begin
  RTLEventWaitFor(Event1);
  if Lock.BeginWrite then
    ThreadError:='BeginWrite after a write in another thread returns True';
  Lock.EndWrite;
end;


procedure DoTwoWriters;

begin
  RunThreads(@WriteFirst,@WriteSecond);
end;


procedure TestRecursion;

begin
  RunLockTest(@DoRecursion);
end;


procedure TestWriters;

begin
  RunLockTest(@DoWriters);
end;


procedure TestReadersWriter;

begin
  RunLockTest(@DoReadersWriter);
end;


procedure TestDeadlock;

begin
  RunLockTest(@DoDeadlock);
end;


procedure TestWaitingWriter;

begin
  RunLockTest(@DoWaitingWriter);
end;


procedure TestWrongThread;

begin
  RunLockTest(@DoWrongThread);
end;


procedure TestTwoWriters;

begin
  RunLockTest(@DoTwoWriters);
end;
{$ENDIF}


procedure TestSwitchToMultiThread;

var
  lLock : TMultiReadExclusiveWriteSynchronizer;
  lSaved : Boolean;

begin
  lSaved:=IsMultiThread;
  lLock:=TMultiReadExclusiveWriteSynchronizer.Create;
  try
    IsMultiThread:=False;
    lLock.BeginWrite;
    IsMultiThread:=True;
    lLock.EndWrite;
    lLock.BeginWrite;
    lLock.EndWrite;
    AssertPassed('tw15619: IsMultiThread set during a write');
  finally
    IsMultiThread:=lSaved;
    lLock.Free;
  end;
end;


begin
{$IF NOT DEFINED(GO32V2) and NOT DEFINED(MSDOS) and NOT DEFINED(WASIP1)}
  SysutilsTest('SwitchToMultiThread',@TestSwitchToMultiThread);
  SysutilsTest('RWSyncRecursion',@TestRecursion);
  SysutilsTest('RWSyncWriters',@TestWriters);
  SysutilsTest('RWSyncReadersWriter',@TestReadersWriter);
  SysutilsTest('RWSyncDeadlock',@TestDeadlock);
  SysutilsTest('RWSyncWaitingWriter',@TestWaitingWriter);
  SysutilsTest('RWSyncWrongThread',@TestWrongThread);
  SysutilsTest('RWSyncTwoWriters',@TestTwoWriters);
{$ENDIF}
end.
