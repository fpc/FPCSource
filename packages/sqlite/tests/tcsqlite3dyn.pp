{ %norun }
{ Concurrent loading and unloading of the SQLite client library by SQLite3Dyn, with a fake
  library installed through the RTL dynamic-library manager }
unit TCSQLite3Dyn;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, DynLibs, fpcunit, testregistry, SQLite3Dyn;

type
  TLoaderOp = (opAcquire, opRelease, opCycle);

  { TLoaderThread }

  TLoaderThread = class(TThread)
  private
    FOp: TLoaderOp;
    FDone: Boolean;
    FError: String;
    FSawPointers: Boolean;
  protected
    procedure Execute; override;
  public
    // Starts a thread that runs aOp.
    constructor Create(aOp: TLoaderOp);
    // True once the operation has returned.
    property Done: Boolean read FDone;
    // Class and message of the exception the operation raised, empty if none.
    property Error: String read FError;
    // True when the acquired API had its entry points assigned.
    property SawPointers: Boolean read FSawPointers;
  end;

  { TTestSQLite3DynLoader }

  TTestSQLite3DynLoader = class(TTestCase)
  private
    FOriginalManager: TDynLibsManager;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    // A second InitializeSqlite waits until the first has resolved all symbols.
    procedure TestAcquireWhileResolving;
    // An acquire during the final release waits for the unload and then loads again.
    procedure TestAcquireDuringUnload;
    // Many threads loading and releasing keep the reference count balanced.
    procedure TestConcurrentCycles;
    // A failed load leaves the loader usable.
    procedure TestFailedLoad;
  end;

implementation

const
  cWaitTime = 5000;
  cPauseTime = 300;
  cFakeLibrary = 'sqlite3-loader-fake';
  cMissingLibrary = 'sqlite3-loader-missing';
  cFakeHandle = TLibHandle(1);
  cWorkerCount = 8;
  cRounds = 2000;

var
  GateEntered, GateRelease: PRTLEvent;
  PauseLookup, PauseUnload: LongInt;
  Loads, Unloads: LongInt;


// Fake LoadLibrary: a fixed handle, or NilHandle for cMissingLibrary
function FakeLoadA(const aName: RawByteString): TLibHandle;

begin
  if aName=cMissingLibrary then
    Exit(NilHandle);
  InterlockedIncrement(Loads);
  Result:=cFakeHandle;
end;


// Fake LoadLibrary for unicode names
function FakeLoadU(const aName: UnicodeString): TLibHandle;

begin
  Result:=FakeLoadA(UTF8Encode(aName));
end;


// Target of every resolved symbol; never called
procedure DummyProc;

begin
end;


// Signal that the fake library reached its gate and wait until the test opens it
procedure PauseAtGate;

begin
  RTLEventSetEvent(GateEntered);
  RTLEventWaitFor(GateRelease,cWaitTime);
end;


// Fake GetProcAddress, pausing at the first symbol when PauseLookup is set
function FakeLookup(aLib: TLibHandle; const aName: AnsiString): Pointer;

begin
  if (aName='sqlite3_libversion') and (InterlockedCompareExchange(PauseLookup,0,1)=1) then
    PauseAtGate;
  Result:=@DummyProc;
end;


// Fake UnloadLibrary, pausing when PauseUnload is set
function FakeUnload(aLib: TLibHandle): Boolean;

begin
  if InterlockedCompareExchange(PauseUnload,0,1)=1 then
    PauseAtGate;
  InterlockedIncrement(Unloads);
  Result:=True;
end;


// Wait for aThread to finish and free it
procedure JoinAndFree(var aThread: TLoaderThread);

begin
  if aThread=nil then
    Exit;
  aThread.WaitFor;
  FreeAndNil(aThread);
end;


constructor TLoaderThread.Create(aOp: TLoaderOp);

begin
  FOp:=aOp;
  inherited Create(False);
end;


procedure TLoaderThread.Execute;

var
  lI: Integer;

begin
  try
    case FOp of
      opAcquire:
        begin
        InitializeSqlite(cFakeLibrary);
        FSawPointers:=Assigned(sqlite3_libversion) and Assigned(sqlite3_uri_parameter);
        end;
      opRelease:
        ReleaseSqlite;
      opCycle:
        for lI:=1 to cRounds do
          begin
          InitializeSqlite(cFakeLibrary);
          if not (Assigned(sqlite3_libversion) and Assigned(sqlite3_uri_parameter)) then
            raise Exception.Create('API not published after InitializeSqlite');
          ReleaseSqlite;
          end;
    end;
  except
    on E: Exception do
      FError:=E.ClassName+': '+E.Message;
  end;
  FDone:=True;
end;


procedure TTestSQLite3DynLoader.SetUp;

var
  lFake: TDynLibsManager;

begin
  Loads:=0;
  Unloads:=0;
  PauseLookup:=0;
  PauseUnload:=0;
  GateEntered:=RTLEventCreate;
  GateRelease:=RTLEventCreate;
  GetDynLibsManager(FOriginalManager);
  lFake:=FOriginalManager;
  lFake.LoadLibraryU:=@FakeLoadU;
  lFake.LoadLibraryA:=@FakeLoadA;
  lFake.GetProcAddress:=@FakeLookup;
  lFake.UnloadLibrary:=@FakeUnload;
  SetDynLibsManager(lFake);
end;


procedure TTestSQLite3DynLoader.TearDown;

begin
  SetDynLibsManager(FOriginalManager);
  RTLEventDestroy(GateEntered);
  RTLEventDestroy(GateRelease);
end;


procedure TTestSQLite3DynLoader.TestAcquireWhileResolving;

var
  lFirst, lSecond: TLoaderThread;

begin
  lFirst:=nil;
  lSecond:=nil;
  try
    PauseLookup:=1;
    lFirst:=TLoaderThread.Create(opAcquire);
    RTLEventWaitFor(GateEntered,cWaitTime);
    lSecond:=TLoaderThread.Create(opAcquire);
    Sleep(cPauseTime);
    AssertFalse('Second acquire does not return before the library is loaded',lSecond.Done);
    RTLEventSetEvent(GateRelease);
    lFirst.WaitFor;
    lSecond.WaitFor;
    AssertEquals('First acquire error','',lFirst.Error);
    AssertEquals('Second acquire error','',lSecond.Error);
    AssertTrue('Second acquire sees the resolved API',lSecond.SawPointers);
    AssertEquals('Library loads',1,Loads);
  finally
    RTLEventSetEvent(GateRelease);
    JoinAndFree(lFirst);
    JoinAndFree(lSecond);
  end;
  ReleaseSqlite;
  ReleaseSqlite;
  AssertTrue('No handle after two releases',SQLiteLibraryHandle=NilHandle);
  AssertEquals('Library unloads',1,Unloads);
end;


procedure TTestSQLite3DynLoader.TestAcquireDuringUnload;

var
  lRelease, lAcquire: TLoaderThread;

begin
  InitializeSqlite(cFakeLibrary);
  lRelease:=nil;
  lAcquire:=nil;
  try
    PauseUnload:=1;
    lRelease:=TLoaderThread.Create(opRelease);
    RTLEventWaitFor(GateEntered,cWaitTime);
    lAcquire:=TLoaderThread.Create(opAcquire);
    Sleep(cPauseTime);
    AssertFalse('Acquire does not return while the library is being unloaded',lAcquire.Done);
    RTLEventSetEvent(GateRelease);
    lRelease.WaitFor;
    lAcquire.WaitFor;
    AssertEquals('Release error','',lRelease.Error);
    AssertEquals('Acquire error','',lAcquire.Error);
    AssertTrue('Library handle valid after the acquire',SQLiteLibraryHandle<>NilHandle);
    AssertEquals('Loaded library name kept after the acquire',cFakeLibrary,SQLiteLoadedLibrary);
    AssertEquals('Library loads',2,Loads);
    AssertEquals('Library unloads',1,Unloads);
  finally
    RTLEventSetEvent(GateRelease);
    JoinAndFree(lRelease);
    JoinAndFree(lAcquire);
  end;
  ReleaseSqlite;
  AssertTrue('No handle after the last release',SQLiteLibraryHandle=NilHandle);
end;


procedure TTestSQLite3DynLoader.TestConcurrentCycles;

var
  lThreads: array[0..cWorkerCount-1] of TLoaderThread;
  lI: Integer;
  lErrors: String;

begin
  for lI:=0 to cWorkerCount-1 do
    lThreads[lI]:=TLoaderThread.Create(opCycle);
  lErrors:='';
  for lI:=0 to cWorkerCount-1 do
    begin
    lThreads[lI].WaitFor;
    lErrors:=lErrors+lThreads[lI].Error;
    FreeAndNil(lThreads[lI]);
    end;
  AssertEquals('Errors in the cycles','',lErrors);
  AssertTrue('Library unloaded after all cycles',SQLiteLibraryHandle=NilHandle);
  AssertEquals('Every load has an unload',Loads,Unloads);
  AssertEquals('Reference count is zero after all cycles',1,TryInitializeSqlite(cFakeLibrary));
  ReleaseSqlite;
end;


procedure TTestSQLite3DynLoader.TestFailedLoad;

begin
  AssertEquals('TryInitializeSqlite of a missing library',-1,TryInitializeSqlite(cMissingLibrary));
  AssertTrue('No handle after a failed load',SQLiteLibraryHandle=NilHandle);
  AssertEquals('Next load counts from one',1,TryInitializeSqlite(cFakeLibrary));
  AssertEquals('Second load counts two',2,TryInitializeSqlite(cFakeLibrary));
  ReleaseSqlite;
  ReleaseSqlite;
  AssertTrue('No handle after matching releases',SQLiteLibraryHandle=NilHandle);
end;


initialization
  RegisterTest(TTestSQLite3DynLoader);
end.
