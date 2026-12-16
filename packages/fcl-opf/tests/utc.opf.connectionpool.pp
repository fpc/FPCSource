unit utc.opf.connectionpool;

{$mode objfpc}{$H+}
{$INTERFACES CORBA}

interface

uses
{$IFDEF FPC_DOTTEDUNITS}
  System.Classes, System.SysUtils, FpcUnit.Test, FpcUnit.TestRegistry, Data.Db, Data.Sqldb,
  Data.SqlDb.Sqlite3,
{$ELSE}
  Classes, SysUtils, fpcunit, testregistry, db, sqldb, sqlite3conn,
{$ENDIF}
  Opf.ConnectionPool,
  Opf.Types, Opf.Connections, Opf.Registry, Opf.Persister.RTTI, Opf.Manager;

type

  { TOPPoolItem }

  TOPPoolItem = class(TPersistent, IOPPersistenceState)
  private
    FID: Integer;
    FName: String;
    FState: TObjectPersistenceState;
  public
    function GetPersistenceState: TObjectPersistenceState;
    procedure SetPersistenceState(aValue: TObjectPersistenceState);
  published
    property ID: Integer read FID write FID;
    property Name: String read FName write FName;
  end;

  { TOPFreeWatcher }

  TOPFreeWatcher = class(TComponent)
  private
    FFreed: TFPList;
  protected
    procedure Notification(aComponent: TComponent; aOperation: TOperation); override;
  public
    constructor Create(aOwner: TComponent); override;
    destructor Destroy; override;
    // Start watching aComponent
    procedure Watch(aComponent: TComponent);
    // True when aComponent was freed after Watch
    function IsFreed(aComponent: TComponent): Boolean;
  end;

  { TTestManagerConnectionBase }

  TTestManagerConnectionBase = class(TTestCase)
  private
    FDatabase: String;
    FRegistry: TOPRegistry;
    FWatcher: TOPFreeWatcher;
    FManager: TOPManager;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
    // A manager with a default definition "main" for the test database
    function CreateManager: TOPManager;
    // Saves an item with aID and aName through aManager
    procedure SaveItem(aManager: TOPManager; aID: Integer; const aName: String);
    // Name of the item with aID, loaded through aManager
    function LoadItemName(aManager: TOPManager; aID: Integer): String;
    // Error message of ConnectionByName('main') on FManager, empty when it does not raise
    function ConnectError: String;
    property Manager: TOPManager read FManager;
    property Watcher: TOPFreeWatcher read FWatcher;
  end;

  { TTestManagerConnections }

  TTestManagerConnections = class(TTestManagerConnectionBase)
  published
    procedure TestSaveLoadWithoutSingleConnection;
    procedure TestConnectionKeptOpen;
    procedure TestConnectionOwnedByManager;
    procedure TestConnectionFreedWithManager;
    procedure TestEmptyTypeRaises;
    procedure TestUnknownTypeRaises;
    procedure TestOpenFailureRaises;
    procedure TestOpenFailureRetried;
    procedure TestSingleConnectionWins;
    procedure TestUnknownNameRaises;
    procedure TestRemovedDefinitionFreesConnection;
    procedure TestMemoryDatabaseWithoutPool;
    procedure TestSaveOmitsSingleConnection;
    procedure TestLoadIgnoresSingleConnection;
    procedure TestSaveFileOmitsSingleConnection;
  end;


  { TTestManagerPool }

  TTestManagerPool = class(TTestManagerConnectionBase)
  private
    FPool: TOPSQLDBPool;
    FManager2: TOPManager;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestSaveLoadThroughPool;
    procedure TestReleasedAfterOperation;
    procedure TestReusedByOtherManager;
    procedure TestHeldUntilOutermostEnd;
    procedure TestSameConnectionInTransaction;
    procedure TestClosedConnectionRemoved;
    procedure TestMaxDBConnections;
    procedure TestMemoryDatabaseRefused;
    procedure TestOpenFailureRaises;
    procedure TestPoolFreedFirst;
    procedure TestThreads;
  end;


implementation

{ TOPPoolItem }

function TOPPoolItem.GetPersistenceState: TObjectPersistenceState;

begin
  Result:=FState;
end;


procedure TOPPoolItem.SetPersistenceState(aValue: TObjectPersistenceState);

begin
  FState:=aValue;
end;


{ TOPFreeWatcher }

constructor TOPFreeWatcher.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FFreed:=TFPList.Create;
end;


destructor TOPFreeWatcher.Destroy;

begin
  FreeAndNil(FFreed);
  inherited Destroy;
end;


procedure TOPFreeWatcher.Notification(aComponent: TComponent; aOperation: TOperation);

begin
  inherited Notification(aComponent, aOperation);
  if (aOperation=opRemove) and Assigned(FFreed) then
    FFreed.Add(aComponent);
end;


procedure TOPFreeWatcher.Watch(aComponent: TComponent);

begin
  aComponent.FreeNotification(Self);
end;


function TOPFreeWatcher.IsFreed(aComponent: TComponent): Boolean;

begin
  Result:=FFreed.IndexOf(aComponent)>=0;
end;


{ TTestManagerConnectionBase }

procedure TTestManagerConnectionBase.SetUp;

var
  lConn: TSQLite3Connection;

begin
  inherited SetUp;
  FDatabase:=GetTempFileName(GetTempDir,'opfpool')+'.db';
  lConn:=TSQLite3Connection.Create(Nil);
  try
    lConn.DatabaseName:=FDatabase;
    lConn.Transaction:=TSQLTransaction.Create(lConn);
    lConn.Open;
    lConn.ExecuteDirect('CREATE TABLE pool_item (ID INTEGER PRIMARY KEY, Name VARCHAR(50))');
    lConn.Transaction.Commit;
  finally
    lConn.Free;
  end;
  FRegistry:=TOPRegistry.Create(Nil);
  FRegistry.RegisterPersister(TOPPoolItem,TRTTIPersister).TableName:='pool_item';
  FWatcher:=TOPFreeWatcher.Create(Nil);
  FManager:=CreateManager;
end;


procedure TTestManagerConnectionBase.TearDown;

begin
  FreeAndNil(FManager);
  FreeAndNil(FWatcher);
  FreeAndNil(FRegistry);
  DeleteFile(FDatabase);
  inherited TearDown;
end;


function TTestManagerConnectionBase.CreateManager: TOPManager;

var
  lDef: TOPConnection;

begin
  Result:=TOPManager.Create(Nil);
  Result.Registry:=FRegistry;
  lDef:=Result.Connections.Add as TOPConnection;
  lDef.Name:='main';
  lDef.ConnectionType:='SQLite3';
  lDef.DatabaseName:=FDatabase;
  lDef.IsDefault:=True;
end;


procedure TTestManagerConnectionBase.SaveItem(aManager: TOPManager; aID: Integer; const aName: String);

var
  lItem: TOPPoolItem;

begin
  lItem:=TOPPoolItem.Create;
  try
    lItem.ID:=aID;
    lItem.Name:=aName;
    aManager.Save(lItem,opsNew);
  finally
    lItem.Free;
  end;
end;


function TTestManagerConnectionBase.LoadItemName(aManager: TOPManager; aID: Integer): String;

var
  lItem: TOPPoolItem;

begin
  lItem:=TOPPoolItem.Create;
  try
    lItem.ID:=aID;
    aManager.Load(lItem);
    Result:=lItem.Name;
  finally
    lItem.Free;
  end;
end;


function TTestManagerConnectionBase.ConnectError: String;

begin
  Result:='';
  try
    FManager.ConnectionByName('main');
  except
    on E: Exception do
      Result:=E.Message;
  end;
end;


{ TTestManagerConnections }

procedure TTestManagerConnections.TestSaveLoadWithoutSingleConnection;

begin
  SaveItem(Manager,1,'Alice');
  AssertEquals('Item saved and loaded through a created connection','Alice',LoadItemName(Manager,1));
end;


procedure TTestManagerConnections.TestConnectionKeptOpen;

var
  lConn: TSQLConnection;

begin
  SaveItem(Manager,1,'Alice');
  lConn:=Manager.ConnectionByName('main');
  AssertTrue('Connection still open after the operation',lConn.Connected);
  SaveItem(Manager,2,'Bob');
  AssertSame('Same connection for the next operation',lConn,Manager.ConnectionByName('main'));
end;


procedure TTestManagerConnections.TestConnectionOwnedByManager;

begin
  AssertSame('Connection owned by the manager',Manager,Manager.ConnectionByName('main').Owner);
end;


procedure TTestManagerConnections.TestConnectionFreedWithManager;

var
  lConn: TSQLConnection;

begin
  lConn:=Manager.ConnectionByName('main');
  Watcher.Watch(lConn);
  FreeAndNil(FManager);
  AssertTrue('Connection freed with the manager',Watcher.IsFreed(lConn));
end;


procedure TTestManagerConnections.TestEmptyTypeRaises;

begin
  Manager.Connections[0].ConnectionType:='';
  AssertTrue('Empty connection type raises, naming the definition',Pos('"main"',ConnectError)>0);
end;


procedure TTestManagerConnections.TestUnknownTypeRaises;

var
  lMsg: String;

begin
  Manager.Connections[0].ConnectionType:='NoSuchDatabase';
  lMsg:=ConnectError;
  AssertTrue('Unknown connection type raises, naming the definition',Pos('"main"',lMsg)>0);
  AssertTrue('Message names the connection type',Pos('NoSuchDatabase',lMsg)>0);
end;


procedure TTestManagerConnections.TestOpenFailureRaises;

begin
  Manager.Connections[0].DatabaseName:='/nonexistent-dir/opfpool.db';
  AssertTrue('Open failure raises, naming the definition',Pos('"main"',ConnectError)>0);
end;


procedure TTestManagerConnections.TestOpenFailureRetried;

begin
  Manager.Connections[0].DatabaseName:='/nonexistent-dir/opfpool.db';
  ConnectError;
  Manager.Connections[0].DatabaseName:=FDatabase;
  AssertEquals('Next call creates a new connection','',ConnectError);
end;


procedure TTestManagerConnections.TestSingleConnectionWins;

var
  lConn: TSQLite3Connection;

begin
  lConn:=TSQLite3Connection.Create(Nil);
  try
    lConn.DatabaseName:=FDatabase;
    Manager.Connections[0].SingleConnection:=lConn;
    AssertSame('SingleConnection used',lConn,Manager.ConnectionByName('main'));
  finally
    lConn.Free;
  end;
end;


procedure TTestManagerConnections.TestUnknownNameRaises;

var
  lMsg: String;

begin
  lMsg:='';
  try
    Manager.ConnectionByName('other');
  except
    on E: EOPF do
      lMsg:=E.Message;
  end;
  AssertTrue('Unknown definition name raises, naming it',Pos('"other"',lMsg)>0);
end;


procedure TTestManagerConnections.TestRemovedDefinitionFreesConnection;

var
  lConn: TSQLConnection;

begin
  lConn:=Manager.ConnectionByName('main');
  Watcher.Watch(lConn);
  Manager.Connections.Clear;
  AssertTrue('Connection freed with its definition',Watcher.IsFreed(lConn));
end;


procedure TTestManagerConnections.TestMemoryDatabaseWithoutPool;

var
  lConn: TSQLConnection;

begin
  Manager.Connections[0].DatabaseName:=':memory:';
  lConn:=Manager.ConnectionByName('main');
  lConn.ExecuteDirect('CREATE TABLE pool_item (ID INTEGER PRIMARY KEY, Name VARCHAR(50))');
  lConn.Transaction.Commit;
  SaveItem(Manager,1,'Alice');
  AssertEquals('In-memory database kept between operations','Alice',LoadItemName(Manager,1));
end;


procedure TTestManagerConnections.TestSaveOmitsSingleConnection;

var
  lConn: TSQLite3Connection;
  lStream: TStringStream;

begin
  lConn:=TSQLite3Connection.Create(Nil);
  lStream:=TStringStream.Create('');
  try
    lConn.Name:='MyConnection';
    Manager.Connections[0].SingleConnection:=lConn;
    Manager.Connections.SaveToStream(lStream);
    AssertEquals('SingleConnection not saved',0,Pos('SingleConnection',lStream.DataString));
    AssertTrue('Other settings saved',Pos(FDatabase,lStream.DataString)>0);
  finally
    lStream.Free;
    lConn.Free;
  end;
end;


procedure TTestManagerConnections.TestLoadIgnoresSingleConnection;

var
  lStream: TStringStream;

begin
  lStream:=TStringStream.Create('[{"Name":"old","SingleConnection":"MyConnection","ConnectionType":"SQLite3","DatabaseName":"x.db"}]');
  try
    Manager.Connections.LoadFromStream(lStream);
    AssertEquals('Definition loaded',1,Manager.Connections.Count);
    AssertNull('SingleConnection ignored',Manager.Connections[0].SingleConnection);
    AssertEquals('Other settings loaded','x.db',Manager.Connections[0].DatabaseName);
  finally
    lStream.Free;
  end;
end;


procedure TTestManagerConnections.TestSaveFileOmitsSingleConnection;

var
  lConn: TSQLite3Connection;
  lFile: String;
  lLines: TStringList;

begin
  lFile:=GetTempFileName(GetTempDir,'opfconn')+'.json';
  lConn:=TSQLite3Connection.Create(Nil);
  lLines:=TStringList.Create;
  try
    lConn.Name:='MyConnection';
    Manager.Connections[0].SingleConnection:=lConn;
    Manager.Connections.SaveToFile(lFile);
    lLines.LoadFromFile(lFile);
    AssertEquals('SingleConnection not in the file',0,Pos('SingleConnection',lLines.Text));
    AssertTrue('Database name in the file',Pos(FDatabase,lLines.Text)>0);
    Manager.Connections.LoadFromFile(lFile);
    AssertEquals('File loads','main',Manager.Connections[0].Name);
  finally
    lLines.Free;
    lConn.Free;
    DeleteFile(lFile);
  end;
end;



type

  { TPoolThread }

  TPoolThread = class(TThread)
  private
    FManager: TOPManager;
    FError: String;
  protected
    procedure Execute; override;
  public
    constructor Create(aManager: TOPManager);
    property Error: String read FError;
  end;

{ TPoolThread }

constructor TPoolThread.Create(aManager: TOPManager);

begin
  FManager:=aManager;
  inherited Create(False);
end;


procedure TPoolThread.Execute;

var
  I: Integer;

begin
  try
    for I:=1 to 50 do
    begin
      FManager.BeginTransaction;
      try
        if not FManager.ConnectionByName('main').Connected then
          FError:='Connection from the pool not open';
      finally
        FManager.Commit;
      end;
    end;
  except
    on E: Exception do
      FError:=E.Message;
  end;
end;


{ TTestManagerPool }

procedure TTestManagerPool.SetUp;

begin
  inherited SetUp;
  FPool:=TOPSQLDBPool.Create(Nil);
  Manager.ConnectionPool:=FPool;
  FManager2:=CreateManager;
  FManager2.ConnectionPool:=FPool;
end;


procedure TTestManagerPool.TearDown;

begin
  FreeAndNil(FManager2);
  FreeAndNil(FManager);
  FreeAndNil(FPool);
  inherited TearDown;
end;


procedure TTestManagerPool.TestSaveLoadThroughPool;

begin
  SaveItem(Manager,1,'Alice');
  AssertEquals('Item saved and loaded through the pool','Alice',LoadItemName(Manager,1));
end;


procedure TTestManagerPool.TestReleasedAfterOperation;

begin
  SaveItem(Manager,1,'Alice');
  LoadItemName(Manager,1);
  AssertEquals('One connection created',1,FPool.ConnectionCount);
end;


procedure TTestManagerPool.TestReusedByOtherManager;

begin
  SaveItem(Manager,1,'Alice');
  AssertEquals('Other manager uses the released connection','Alice',LoadItemName(FManager2,1));
  AssertEquals('No second connection',1,FPool.ConnectionCount);
end;


procedure TTestManagerPool.TestHeldUntilOutermostEnd;

var
  lConn1, lConn2: TSQLConnection;

begin
  Manager.BeginTransaction;
  lConn1:=Manager.ConnectionByName('main');
  Manager.BeginTransaction;
  Manager.Commit;
  FManager2.BeginTransaction;
  lConn2:=FManager2.ConnectionByName('main');
  FManager2.Commit;
  AssertNotSame('Held after a nested level ended',lConn1,lConn2);
  Manager.Commit;
  FManager2.BeginTransaction;
  try
    AssertEquals('Released at the outermost end',2,FPool.ConnectionCount);
  finally
    FManager2.Commit;
  end;
end;


procedure TTestManagerPool.TestSameConnectionInTransaction;

var
  lConn: TSQLConnection;

begin
  Manager.BeginTransaction;
  try
    lConn:=Manager.ConnectionByName('main');
    SaveItem(Manager,1,'Alice');
    AssertSame('Same connection inside one transaction',lConn,Manager.ConnectionByName('main'));
  finally
    Manager.Commit;
  end;
  AssertEquals('One connection',1,FPool.ConnectionCount);
end;


procedure TTestManagerPool.TestClosedConnectionRemoved;

var
  lConn: TSQLConnection;

begin
  Manager.BeginTransaction;
  lConn:=Manager.ConnectionByName('main');
  Watcher.Watch(lConn);
  lConn.Close;
  Manager.Commit;
  AssertTrue('Closed connection freed',Watcher.IsFreed(lConn));
  AssertEquals('Closed connection removed from the pool',0,FPool.ConnectionCount);
end;


procedure TTestManagerPool.TestMaxDBConnections;

var
  lRaised: Boolean;

begin
  FPool.MaxDBConnections:=1;
  Manager.BeginTransaction;
  try
    Manager.ConnectionByName('main');
    FManager2.BeginTransaction;
    lRaised:=False;
    try
      FManager2.ConnectionByName('main');
    except
      on E: EDatabaseError do
        lRaised:=True;
    end;
    FManager2.Commit;
  finally
    Manager.Commit;
  end;
  AssertTrue('Second connection refused at once',lRaised);
end;


procedure TTestManagerPool.TestMemoryDatabaseRefused;

begin
  Manager.Connections[0].DatabaseName:=':memory:';
  AssertTrue('In-memory database refused, naming the definition',Pos('"main"',ConnectError)>0);
  AssertEquals('Nothing in the pool',0,FPool.ConnectionCount);
end;


procedure TTestManagerPool.TestOpenFailureRaises;

begin
  Manager.Connections[0].DatabaseName:='/nonexistent-dir/opfpool.db';
  AssertTrue('Open failure raises, naming the definition',Pos('"main"',ConnectError)>0);
  AssertEquals('Failed connection not kept',0,FPool.ConnectionCount);
end;


procedure TTestManagerPool.TestPoolFreedFirst;

begin
  Manager.BeginTransaction;
  Manager.ConnectionByName('main');
  FreeAndNil(FPool);
  Manager.ConnectionPool:=Nil;
  FManager2.ConnectionPool:=Nil;
  Manager.Commit;
  AssertFalse('Transaction ended',Manager.InTransaction);
end;


procedure TTestManagerPool.TestThreads;

const
  ThreadCount = 4;

var
  lManagers: array[0..ThreadCount-1] of TOPManager;
  lThreads: array[0..ThreadCount-1] of TPoolThread;
  lErrors: array[0..ThreadCount-1] of String;
  I: Integer;

begin
  for I:=0 to ThreadCount-1 do
  begin
    lManagers[I]:=CreateManager;
    lManagers[I].ConnectionPool:=FPool;
  end;
  try
    for I:=0 to ThreadCount-1 do
      lThreads[I]:=TPoolThread.Create(lManagers[I]);
    for I:=0 to ThreadCount-1 do
    begin
      lThreads[I].WaitFor;
      lErrors[I]:=lThreads[I].Error;
      lThreads[I].Free;
    end;
    for I:=0 to ThreadCount-1 do
      AssertEquals('Thread '+IntToStr(I)+' without errors','',lErrors[I]);
    AssertTrue('At most one connection per thread',FPool.ConnectionCount<=ThreadCount);
  finally
    for I:=0 to ThreadCount-1 do
      lManagers[I].Free;
  end;
end;


initialization
  RegisterTests([TTestManagerConnections]);
  RegisterTests([TTestManagerPool]);
end.
