{ %norun }
{ Concurrent loading and unloading of the Firebird client library by IBase60Dyn, with a fake
  library installed through the RTL dynamic-library manager }
unit TCIBase60Dyn;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, SyncObjs, DynLibs, fpcunit, testregistry, IBase60Dyn;

type
  TOperation = (opAcquire, opRelease, opMixed);

  { TWorker }

  TWorker = class(TThread)
  private
    FStarted, FCompleted, FStartGate: TEvent;
    FOperation: TOperation;
    FLibraryName: AnsiString;
    FRepetitions, FCount: Integer;
    FCheckGate, FEarlyReturn, FExpectError, FSawExpectedError: Boolean;
    FError: String;
    procedure Acquire;
  protected
    procedure Execute; override;
  public
    // Creates a suspended worker that runs aOperation with library name aName.
    constructor Create(aOperation: TOperation; const aName: AnsiString);
    // Frees the events of the worker.
    destructor Destroy; override;
    // Set when the worker begins its operation.
    property Started: TEvent read FStarted;
    // Set when the worker has finished, also after an exception.
    property Completed: TEvent read FCompleted;
    // Event the worker waits for before it begins, if assigned.
    property StartGate: TEvent read FStartGate write FStartGate;
    // Number of times the operation is run.
    property Repetitions: Integer read FRepetitions write FRepetitions;
    // Reference count returned by the last acquire.
    property Count: Integer read FCount;
    // Record whether an acquire returns before the fixture gate opens.
    property CheckGate: Boolean read FCheckGate write FCheckGate;
    // True when an acquire returned before the fixture gate opened.
    property EarlyReturn: Boolean read FEarlyReturn;
    // The operation is expected to raise EInOutError.
    property ExpectError: Boolean read FExpectError write FExpectError;
    // True when the expected EInOutError was raised.
    property SawExpectedError: Boolean read FSawExpectedError;
    // Unexpected error of the operation, empty if none.
    property Error: String read FError;
  end;

  { TTestIBase60DynLoader }

  TTestIBase60DynLoader = class(TTestCase)
  private
    FOriginalManager: TDynLibsManager;
    procedure Join(aWorker: TWorker);
    procedure CheckWorker(aWorker: TWorker);
    procedure CheckBlockedPair(aFirstNamed, aReleasing: Boolean);
    procedure CheckConcurrent(aOperation: TOperation);
    procedure CheckExceptionRecovery(aConflict, aDefaultFailure: Boolean);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // An acquire without name waits while a default acquire resolves symbols.
    procedure TestPublishDefault;
    // An acquire without name waits while a named acquire resolves symbols.
    procedure TestPublishNamed;
    // An acquire during the final release waits for the unload and then loads again.
    procedure TestAcquireDuringUnload;
    // Concurrent acquires keep every reference.
    procedure TestConcurrentAcquire;
    // Concurrent releases unload once.
    procedure TestConcurrentRelease;
    // Concurrent acquire and release pairs keep the anchor reference.
    procedure TestConcurrentMixed;
    // A missing library raises EInOutError and leaves the loader usable.
    procedure TestMissingLibrary;
    // A failing default load raises EInOutError and leaves the loader usable.
    procedure TestDefaultLoadFailure;
    // A conflicting library name raises EInOutError and keeps the loaded library.
    procedure TestConflictingName;
    // A failed unload keeps the handle and the reference count.
    procedure TestUnloadFailure;
    // Releasing embedded Firebird calls fb_shutdown once.
    procedure TestEmbeddedShutdown;
  end;

implementation

const
  cWaitTime = 5000;
  cWorkerCount = 16;
  cRepeats = 1000;
  cFixtureLibrary = 'ibase-loader-fixture';
  cMissingLibrary = 'ibase-loader-missing';
  cFixtureHandle = TLibHandle(1);

var
  GateEntered, GateContinue: TEvent;
  PauseLookup, PauseUnload, FailLoads, FailUnload: LongInt;
  Loads, Unloads, Shutdowns, BadShutdown: LongInt;


// Raise an exception with aMessage when aCondition is False
procedure Check(aCondition: Boolean; const aMessage: String);

begin
  if not aCondition then
    raise Exception.Create(aMessage);
end;


// Fake LoadLibrary: a fixed handle, or NilHandle for cMissingLibrary or when FailLoads is set
function FixtureLoadA(const aName: RawByteString): TLibHandle;

begin
  if (aName=cMissingLibrary) or (FailLoads<>0) then
    Exit(NilHandle);
  InterlockedIncrement(Loads);
  Result:=cFixtureHandle;
end;


// Fake LoadLibrary for unicode names
function FixtureLoadU(const aName: UnicodeString): TLibHandle;

begin
  Result:=FixtureLoadA(UTF8Encode(aName));
end;


// Target of every resolved symbol except fb_shutdown; never called
procedure DummyProcedure;

begin
end;


// Fake fb_shutdown, counting calls and calls with unexpected arguments
function FixtureShutdown(aTimeout: UINT; aReason: Integer): Int; {$IFDEF WINDOWS}stdcall{$ELSE}cdecl{$ENDIF};

begin
  InterlockedIncrement(Shutdowns);
  if (aTimeout<>300) or (aReason<>1) then
    InterlockedIncrement(BadShutdown);
  Result:=0;
end;


// Signal that the fixture reached its gate and wait until the test opens it
procedure PauseAtGate;

begin
  GateEntered.SetEvent;
  Check(GateContinue.WaitFor(cWaitTime)=wrSignaled,'fixture gate timed out');
end;


// Fake GetProcAddress, pausing at isc_attach_database when PauseLookup is set
function FixtureLookup(aLib: TLibHandle; const aName: AnsiString): Pointer;

begin
  Check(aLib=cFixtureHandle,'symbol lookup with invalid handle');
  if (aName='isc_attach_database') and (InterlockedCompareExchange(PauseLookup,0,1)=1) then
    PauseAtGate;
  if aName='fb_shutdown' then
    Result:=@FixtureShutdown
  else
    Result:=@DummyProcedure;
end;


// Fake UnloadLibrary, pausing when PauseUnload is set and failing once when FailUnload is set
function FixtureUnload(aLib: TLibHandle): Boolean;

begin
  Check(aLib=cFixtureHandle,'unload with invalid handle');
  if InterlockedCompareExchange(PauseUnload,0,1)=1 then
    PauseAtGate;
  if InterlockedCompareExchange(FailUnload,0,1)=1 then
    Exit(False);
  InterlockedIncrement(Unloads);
  Result:=True;
end;


constructor TWorker.Create(aOperation: TOperation; const aName: AnsiString);

begin
  inherited Create(True);
  FreeOnTerminate:=False;
  FOperation:=aOperation;
  FLibraryName:=aName;
  FRepetitions:=1;
  FStarted:=TEvent.Create(nil,True,False,'');
  FCompleted:=TEvent.Create(nil,True,False,'');
end;


destructor TWorker.Destroy;

begin
  FStarted.Free;
  FCompleted.Free;
  inherited Destroy;
end;


procedure TWorker.Acquire;

begin
  if FLibraryName='' then
    FCount:=InitialiseIBase60
  else
    FCount:=InitialiseIBase60(FLibraryName);
  if FCheckGate and (GateContinue.WaitFor(0)<>wrSignaled) then
    FEarlyReturn:=True;
  Check(Assigned(isc_attach_database) and Assigned(isc_database_info),'acquisition returned before API publication');
end;


procedure TWorker.Execute;

var
  lI: Integer;

begin
  try
    try
      if Assigned(FStartGate) then
        Check(FStartGate.WaitFor(cWaitTime)=wrSignaled,'worker start timed out');
      FStarted.SetEvent;
      for lI:=1 to FRepetitions do
        case FOperation of
          opAcquire:
            Acquire;
          opRelease:
            ReleaseIBase60;
          opMixed:
            begin
            Acquire;
            ReleaseIBase60;
            end;
        end;
      if FExpectError then
        FError:='expected EInOutError was not raised';
    except
      on E: EInOutError do
        if FExpectError then
          FSawExpectedError:=True
        else
          FError:=E.ClassName+': '+E.Message;
      on E: Exception do
        FError:=E.ClassName+': '+E.Message;
    end;
  finally
    FCompleted.SetEvent;
  end;
end;


procedure TTestIBase60DynLoader.SetUp;

var
  lFixture: TDynLibsManager;

begin
  GateEntered:=TEvent.Create(nil,True,False,'');
  GateContinue:=TEvent.Create(nil,True,False,'');
  Loads:=0;
  Unloads:=0;
  Shutdowns:=0;
  BadShutdown:=0;
  FailLoads:=0;
  FailUnload:=0;
  PauseLookup:=0;
  PauseUnload:=0;
  GetDynLibsManager(FOriginalManager);
  lFixture:=FOriginalManager;
  lFixture.LoadLibraryA:=@FixtureLoadA;
  lFixture.LoadLibraryU:=@FixtureLoadU;
  lFixture.GetProcAddress:=@FixtureLookup;
  lFixture.UnloadLibrary:=@FixtureUnload;
  SetDynLibsManager(lFixture);
  AssertTrue('No library loaded before the test',IBaseLibraryHandle=NilHandle);
end;


procedure TTestIBase60DynLoader.TearDown;

begin
  UseEmbeddedFirebird:=False;
  SetDynLibsManager(FOriginalManager);
  FreeAndNil(GateContinue);
  FreeAndNil(GateEntered);
end;


procedure TTestIBase60DynLoader.Join(aWorker: TWorker);

begin
  if aWorker.Completed.WaitFor(cWaitTime)<>wrSignaled then
    begin
    WriteLn(StdErr,'FAILED: ',TestName,': worker did not finish');
    Halt(2);
    end;
  aWorker.WaitFor;
end;


procedure TTestIBase60DynLoader.CheckWorker(aWorker: TWorker);

begin
  AssertEquals('Worker error','',aWorker.Error);
end;


procedure TTestIBase60DynLoader.CheckBlockedPair(aFirstNamed, aReleasing: Boolean);

var
  lFirst, lSecond: TWorker;
  lName: AnsiString;
  lPremature: Boolean;

begin
  if aReleasing then
    begin
    InitialiseIBase60(cFixtureLibrary);
    PauseUnload:=1;
    lFirst:=TWorker.Create(opRelease,'');
    end
  else
    begin
    PauseLookup:=1;
    if aFirstNamed then
      lName:=cFixtureLibrary
    else
      lName:='';
    lFirst:=TWorker.Create(opAcquire,lName);
    end;
  lFirst.Start;
  try
    AssertTrue('Fixture entered',GateEntered.WaitFor(cWaitTime)=wrSignaled);
    if aFirstNamed or aReleasing then
      lName:=''
    else
      lName:=IBaseLoadedLibrary;
    lSecond:=TWorker.Create(opAcquire,lName);
    try
      lSecond.CheckGate:=True;
      lSecond.Start;
      AssertTrue('Second worker started',lSecond.Started.WaitFor(cWaitTime)=wrSignaled);
      lPremature:=lSecond.Completed.WaitFor(200)=wrSignaled;
      GateContinue.SetEvent;
      Join(lFirst);
      Join(lSecond);
      CheckWorker(lFirst);
      CheckWorker(lSecond);
      AssertFalse('Acquisition returned before the loader transition ended',lPremature or lSecond.EarlyReturn);
      if aReleasing then
        begin
        AssertEquals('Reference count of the reload',1,lSecond.Count);
        AssertEquals('Loads',2,Loads);
        AssertEquals('Unloads',1,Unloads);
        ReleaseIBase60;
        end
      else
        begin
        AssertEquals('Reference count of the second acquire',2,lSecond.Count);
        AssertEquals('Loads',1,Loads);
        ReleaseIBase60;
        AssertTrue('Live reference keeps its handle',IBaseLibraryHandle<>NilHandle);
        ReleaseIBase60;
        end;
      AssertTrue('No handle after the last release',IBaseLibraryHandle=NilHandle);
      AssertEquals('Shutdowns of a remote client',0,Shutdowns);
    finally
      GateContinue.SetEvent;
      Join(lSecond);
      lSecond.Free;
    end;
  finally
    GateContinue.SetEvent;
    Join(lFirst);
    lFirst.Free;
  end;
end;


procedure TTestIBase60DynLoader.CheckConcurrent(aOperation: TOperation);

var
  lWorkers: array[0..cWorkerCount-1] of TWorker;
  lStart: TEvent;
  lI: Integer;
  lName: AnsiString;

begin
  InitialiseIBase60(cFixtureLibrary);
  if aOperation=opRelease then
    for lI:=1 to cWorkerCount*cRepeats-1 do
      InitialiseIBase60;
  FillChar(lWorkers,SizeOf(lWorkers),0);
  lStart:=TEvent.Create(nil,True,False,'');
  try
    for lI:=0 to High(lWorkers) do
      begin
      if Odd(lI) then
        lName:=cFixtureLibrary
      else
        lName:='';
      lWorkers[lI]:=TWorker.Create(aOperation,lName);
      lWorkers[lI].Repetitions:=cRepeats;
      lWorkers[lI].StartGate:=lStart;
      lWorkers[lI].Start;
      end;
    lStart.SetEvent;
    for lI:=0 to High(lWorkers) do
      Join(lWorkers[lI]);
    for lI:=0 to High(lWorkers) do
      CheckWorker(lWorkers[lI]);
    if aOperation=opAcquire then
      begin
      AssertEquals('References after concurrent acquisitions',cWorkerCount*cRepeats+2,InitialiseIBase60);
      for lI:=1 to cWorkerCount*cRepeats+2 do
        ReleaseIBase60;
      end;
    if aOperation=opMixed then
      begin
      AssertEquals('Anchor reference after mixed operations',2,InitialiseIBase60);
      ReleaseIBase60;
      AssertTrue('Mixed operations keep the anchor handle',IBaseLibraryHandle<>NilHandle);
      ReleaseIBase60;
      end;
    AssertTrue('No handle after the last release',IBaseLibraryHandle=NilHandle);
    AssertEquals('Loads',1,Loads);
    AssertEquals('Unloads',1,Unloads);
  finally
    for lI:=0 to High(lWorkers) do
      lWorkers[lI].Free;
    lStart.Free;
  end;
end;


procedure TTestIBase60DynLoader.CheckExceptionRecovery(aConflict, aDefaultFailure: Boolean);

var
  lFailing, lSuccessor: TWorker;

begin
  if aConflict then
    InitialiseIBase60(cFixtureLibrary);
  if aDefaultFailure then
    begin
    FailLoads:=1;
    lFailing:=TWorker.Create(opAcquire,'');
    end
  else
    lFailing:=TWorker.Create(opAcquire,cMissingLibrary);
  try
    lFailing.ExpectError:=True;
    lFailing.Start;
    Join(lFailing);
    FailLoads:=0;
    CheckWorker(lFailing);
    AssertTrue('EInOutError raised',lFailing.SawExpectedError);
    lSuccessor:=TWorker.Create(opAcquire,'');
    try
      lSuccessor.Start;
      Join(lSuccessor);
      CheckWorker(lSuccessor);
      if aConflict then
        begin
        AssertEquals('Reference count after the conflict',2,lSuccessor.Count);
        ReleaseIBase60;
        AssertTrue('Conflict keeps the anchor',IBaseLibraryHandle<>NilHandle);
        end
      else
        AssertEquals('Reference count after the failed load',1,lSuccessor.Count);
      ReleaseIBase60;
      AssertTrue('No handle after the last release',IBaseLibraryHandle=NilHandle);
    finally
      lSuccessor.Free;
    end;
  finally
    lFailing.Free;
  end;
end;


procedure TTestIBase60DynLoader.TestPublishDefault;

begin
  CheckBlockedPair(False,False);
end;


procedure TTestIBase60DynLoader.TestPublishNamed;

begin
  CheckBlockedPair(True,False);
end;


procedure TTestIBase60DynLoader.TestAcquireDuringUnload;

begin
  CheckBlockedPair(False,True);
end;


procedure TTestIBase60DynLoader.TestConcurrentAcquire;

begin
  CheckConcurrent(opAcquire);
end;


procedure TTestIBase60DynLoader.TestConcurrentRelease;

begin
  CheckConcurrent(opRelease);
end;


procedure TTestIBase60DynLoader.TestConcurrentMixed;

begin
  CheckConcurrent(opMixed);
end;


procedure TTestIBase60DynLoader.TestMissingLibrary;

begin
  CheckExceptionRecovery(False,False);
end;


procedure TTestIBase60DynLoader.TestDefaultLoadFailure;

begin
  CheckExceptionRecovery(False,True);
end;


procedure TTestIBase60DynLoader.TestConflictingName;

begin
  CheckExceptionRecovery(True,False);
end;


procedure TTestIBase60DynLoader.TestUnloadFailure;

begin
  InitialiseIBase60(cFixtureLibrary);
  FailUnload:=1;
  ReleaseIBase60;
  AssertTrue('Failed unload keeps the handle',IBaseLibraryHandle=cFixtureHandle);
  AssertEquals('Reference count after the failed unload',2,InitialiseIBase60);
  ReleaseIBase60;
  ReleaseIBase60;
  AssertTrue('No handle after the last release',IBaseLibraryHandle=NilHandle);
  AssertEquals('Unloads',1,Unloads);
  AssertEquals('Shutdowns of a remote client',0,Shutdowns);
end;


procedure TTestIBase60DynLoader.TestEmbeddedShutdown;

begin
  UseEmbeddedFirebird:=True;
  InitialiseIBase60;
  ReleaseIBase60;
  AssertTrue('No handle after the release',IBaseLibraryHandle=NilHandle);
  AssertEquals('Shutdowns',1,Shutdowns);
  AssertEquals('Shutdowns with unexpected arguments',0,BadShutdown);
end;


initialization
  RegisterTest(TTestIBase60DynLoader);
end.
