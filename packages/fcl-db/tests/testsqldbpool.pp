{
  Tests for the sqldbpool connection pool and connection manager.
  Connections are created but never opened: no database server is needed.
}
unit testsqldbpool;

{$mode objfpc}
{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, sqldb, sqlite3conn, sqldbpool;

type

  { TFreeWatcher }

  TFreeWatcher = class(TComponent)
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

  { TTestSQLDBConnectionDef }

  TTestSQLDBConnectionDef = class(TTestCase)
  private
    FDefs: TSQLDBConnectionDefList;
    function NewDef(const aName: string): TSQLDBConnectionDef;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestConnectionTypeSetsClass;
    procedure TestAssignDefCopiesRole;
    procedure TestAssignDefCopiesClass;
    procedure TestAssignDefSameKey;
    procedure TestAssignConnectionCopiesRole;
    procedure TestAssignConnectionEnabled;
    procedure TestAssignConnectionSameKey;
    procedure TestAssignConnectorSameKey;
    procedure TestGetUnknownRaises;
  end;

  { TTestSQLDBConnectionManager }

  TTestSQLDBConnectionManager = class(TTestCase)
  private
    FManager: TSQLDBConnectionmanager;
    FWatcher: TFreeWatcher;
    function AddDef(const aName, aDatabase: string): TSQLDBConnectionDef;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestPoolHasOwner;
    procedure TestGetCreates;
    procedure TestReleaseFound;
    procedure TestReleaseWithRole;
    procedure TestReleaseReuses;
    procedure TestReleaseCopiedDefinition;
    procedure TestMaxDBConnections;
    procedure TestMaxDBConnectionsAfterRelease;
    procedure TestMaxTotalConnections;
    procedure TestCreateWithoutTypeRaises;
    procedure TestCreateFromClassOnlyCopy;
    procedure TestDisconnectAll;
    procedure TestRemoveConnectionFree;
    procedure TestRemoveConnectionKeep;
    procedure TestFreedConnectionLeavesPool;
    procedure TestDestroyFreesConnections;
    procedure TestDestroyKeepsExternalPool;
    procedure TestExternalPoolFreed;
  end;

implementation

type
  TDefAccess = class(TSQLDBConnectionDef);

{ TFreeWatcher }

constructor TFreeWatcher.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FFreed:=TFPList.Create;
end;


destructor TFreeWatcher.Destroy;

begin
  FreeAndNil(FFreed);
  inherited Destroy;
end;


procedure TFreeWatcher.Notification(aComponent: TComponent; aOperation: TOperation);

begin
  inherited Notification(aComponent, aOperation);
  if (aOperation=opRemove) and Assigned(FFreed) then
    FFreed.Add(aComponent);
end;


procedure TFreeWatcher.Watch(aComponent: TComponent);

begin
  aComponent.FreeNotification(Self);
end;


function TFreeWatcher.IsFreed(aComponent: TComponent): Boolean;

begin
  Result:=FFreed.IndexOf(aComponent)>=0;
end;


{ TTestSQLDBConnectionDef }

function TTestSQLDBConnectionDef.NewDef(const aName: string): TSQLDBConnectionDef;

begin
  Result:=FDefs.Add as TSQLDBConnectionDef;
  Result.Name:=aName;
  Result.ConnectionType:='SQLite3';
  Result.DatabaseName:='test.db';
  Result.UserName:='user';
  Result.Password:='secret';
  Result.Role:='admin';
  Result.CharSet:='UTF8';
end;


procedure TTestSQLDBConnectionDef.SetUp;

begin
  FDefs:=TSQLDBConnectionDefList.Create(Nil,TSQLDBConnectionDef);
end;


procedure TTestSQLDBConnectionDef.TearDown;

begin
  FreeAndNil(FDefs);
end;


procedure TTestSQLDBConnectionDef.TestConnectionTypeSetsClass;

var
  lDef: TSQLDBConnectionDef;

begin
  lDef:=NewDef('a');
  AssertTrue('Connection class from connection type',lDef.ConnectionClass=TSQLite3Connection);
end;


procedure TTestSQLDBConnectionDef.TestAssignDefCopiesRole;

var
  lDef: TSQLDBConnectionDef;

begin
  lDef:=FDefs.Add as TSQLDBConnectionDef;
  lDef.Assign(NewDef('a'));
  AssertEquals('Role copied','admin',lDef.Role);
end;


procedure TTestSQLDBConnectionDef.TestAssignDefCopiesClass;

var
  lSource, lDef: TSQLDBConnectionDef;

begin
  lSource:=FDefs.Add as TSQLDBConnectionDef;
  lSource.ConnectionClass:=TSQLite3Connection;
  lDef:=FDefs.Add as TSQLDBConnectionDef;
  lDef.Assign(lSource);
  AssertTrue('Connection class copied',lDef.ConnectionClass=TSQLite3Connection);
end;


procedure TTestSQLDBConnectionDef.TestAssignDefSameKey;

var
  lSource, lDef: TSQLDBConnectionDef;

begin
  lSource:=NewDef('a');
  lDef:=FDefs.Add as TSQLDBConnectionDef;
  lDef.Assign(lSource);
  AssertEquals('Copy has the same key',TDefAccess(lSource).CreateKey,TDefAccess(lDef).CreateKey);
end;


procedure TTestSQLDBConnectionDef.TestAssignConnectionCopiesRole;

var
  lConn: TSQLite3Connection;
  lDef: TSQLDBConnectionDef;

begin
  lConn:=TSQLite3Connection.Create(Nil);
  try
    lConn.Role:='admin';
    lDef:=FDefs.Add as TSQLDBConnectionDef;
    lDef.Assign(lConn);
    AssertEquals('Role copied from connection','admin',lDef.Role);
  finally
    lConn.Free;
  end;
end;


procedure TTestSQLDBConnectionDef.TestAssignConnectionEnabled;

var
  lConn: TSQLite3Connection;
  lDef: TSQLDBConnectionDef;

begin
  lConn:=TSQLite3Connection.Create(Nil);
  try
    lDef:=FDefs.Add as TSQLDBConnectionDef;
    lDef.Enabled:=False;
    lDef.Assign(lConn);
    AssertTrue('Definition from a connection is enabled',lDef.Enabled);
  finally
    lConn.Free;
  end;
end;


procedure TTestSQLDBConnectionDef.TestAssignConnectionSameKey;

var
  lSource, lDef: TSQLDBConnectionDef;
  lPool: TSQLDBConnectionPool;
  lConn: TSQLite3Connection;

begin
  lSource:=NewDef('a');
  lConn:=TSQLite3Connection.Create(Nil);
  lPool:=TSQLDBConnectionPool.Create(Nil);
  try
    lConn.Assign(lSource);
    lDef:=FDefs.Add as TSQLDBConnectionDef;
    lDef.Assign(lConn);
    lPool.AddConnection(lConn,False);
    AssertEquals('Connection found with the definition',1,lPool.CountConnections(lSource));
    AssertEquals('Connection found with the copied definition',1,lPool.CountConnections(lDef));
  finally
    lPool.RemoveConnection(lConn,False);
    lPool.Free;
    lConn.Free;
  end;
end;


procedure TTestSQLDBConnectionDef.TestAssignConnectorSameKey;

var
  lSource: TSQLDBConnectionDef;
  lPool: TSQLDBConnectionPool;
  lConn: TSQLConnector;

begin
  lSource:=NewDef('a');
  lConn:=TSQLConnector.Create(Nil);
  lPool:=TSQLDBConnectionPool.Create(Nil);
  try
    lConn.Assign(lSource);
    lPool.AddConnection(lConn,False);
    AssertEquals('Connector found with the definition',1,lPool.CountConnections(lSource));
    AssertEquals('Connector counted by instance',1,lPool.CountConnections(lConn));
  finally
    lPool.RemoveConnection(lConn,False);
    lPool.Free;
    lConn.Free;
  end;
end;


procedure TTestSQLDBConnectionDef.TestGetUnknownRaises;

var
  lRaised: Boolean;

begin
  NewDef('a');
  lRaised:=False;
  try
    FDefs.Get('b');
  except
    on E: ESQLDBPool do
      lRaised:=True;
  end;
  AssertTrue('Get raises for an unknown name',lRaised);
end;


{ TTestSQLDBConnectionManager }

function TTestSQLDBConnectionManager.AddDef(const aName, aDatabase: string): TSQLDBConnectionDef;

begin
  Result:=FManager.Definitions.Add as TSQLDBConnectionDef;
  Result.Name:=aName;
  Result.ConnectionType:='SQLite3';
  Result.DatabaseName:=aDatabase;
end;


procedure TTestSQLDBConnectionManager.SetUp;

begin
  FWatcher:=TFreeWatcher.Create(Nil);
  FManager:=TSQLDBConnectionmanager.Create(Nil);
  AddDef('one','one.db');
  AddDef('two','two.db');
end;


procedure TTestSQLDBConnectionManager.TearDown;

begin
  FreeAndNil(FManager);
  FreeAndNil(FWatcher);
end;


procedure TTestSQLDBConnectionManager.TestPoolHasOwner;

begin
  AssertSame('Pool owned by the manager',FManager,FManager.Pool.Owner);
end;


procedure TTestSQLDBConnectionManager.TestGetCreates;

var
  lConn: TSQLConnection;

begin
  lConn:=FManager.GetConnection('one');
  AssertNotNull('Connection created',lConn);
  AssertEquals('Connection class','TSQLite3Connection',lConn.ClassName);
  AssertEquals('Database name','one.db',lConn.DatabaseName);
  AssertEquals('Connection in the pool',1,FManager.Pool.CountAllConnections);
end;


procedure TTestSQLDBConnectionManager.TestReleaseFound;

var
  lConn: TSQLConnection;

begin
  lConn:=FManager.GetConnection('one');
  AssertTrue('Release finds the connection',FManager.ReleaseConnection(lConn));
end;


procedure TTestSQLDBConnectionManager.TestReleaseWithRole;

var
  lConn: TSQLConnection;

begin
  FManager.Definitions.Get('one').Role:='admin';
  lConn:=FManager.GetConnection('one');
  AssertTrue('Release finds a connection with a role',FManager.ReleaseConnection(lConn));
end;


procedure TTestSQLDBConnectionManager.TestReleaseReuses;

var
  lConn: TSQLConnection;

begin
  lConn:=FManager.GetConnection('one');
  FManager.ReleaseConnection(lConn);
  AssertSame('Released connection reused',lConn,FManager.GetConnection('one'));
  AssertEquals('No new connection',1,FManager.Pool.CountAllConnections);
end;


procedure TTestSQLDBConnectionManager.TestReleaseCopiedDefinition;

var
  lDef: TSQLDBConnectionDef;
  lConn: TSQLConnection;

begin
  lDef:=TSQLDBConnectionDef.Create(Nil);
  try
    lDef.Assign(FManager.Definitions.Get('one'));
    lConn:=FManager.GetConnection(lDef);
    AssertTrue('Release finds a connection from a copied definition',FManager.ReleaseConnection(lConn));
    AssertSame('Original definition reuses it',lConn,FManager.GetConnection('one'));
  finally
    lDef.Free;
  end;
end;


procedure TTestSQLDBConnectionManager.TestMaxDBConnections;

var
  lRaised: Boolean;

begin
  FManager.MaxDBConnections:=2;
  FManager.GetConnection('one');
  FManager.GetConnection('one');
  lRaised:=False;
  try
    FManager.GetConnection('one');
  except
    on E: ESQLDBPool do
      lRaised:=True;
  end;
  AssertTrue('Third connection refused',lRaised);
  AssertEquals('Two connections in the pool',2,FManager.Pool.CountAllConnections);
  AssertNotNull('Other definition still allowed',FManager.GetConnection('two'));
end;


procedure TTestSQLDBConnectionManager.TestMaxDBConnectionsAfterRelease;

var
  lConn: TSQLConnection;

begin
  FManager.MaxDBConnections:=1;
  lConn:=FManager.GetConnection('one');
  FManager.ReleaseConnection(lConn);
  AssertSame('Released connection given at the limit',lConn,FManager.GetConnection('one'));
end;


procedure TTestSQLDBConnectionManager.TestMaxTotalConnections;

var
  lRaised: Boolean;

begin
  FManager.MaxTotalConnections:=2;
  FManager.GetConnection('one');
  FManager.GetConnection('two');
  lRaised:=False;
  try
    FManager.GetConnection('one');
  except
    on E: ESQLDBPool do
      lRaised:=True;
  end;
  AssertTrue('Third connection refused',lRaised);
  AssertEquals('Two connections in the pool',2,FManager.Pool.CountAllConnections);
end;


procedure TTestSQLDBConnectionManager.TestCreateWithoutTypeRaises;

var
  lDef: TSQLDBConnectionDef;
  lRaised: Boolean;

begin
  lDef:=FManager.Definitions.Add as TSQLDBConnectionDef;
  lDef.Name:='empty';
  lRaised:=False;
  try
    FManager.GetConnection('empty');
  except
    on E: ESQLDBPool do
      lRaised:=True;
  end;
  AssertTrue('Definition without type or class raises',lRaised);
end;


procedure TTestSQLDBConnectionManager.TestCreateFromClassOnlyCopy;

var
  lSource, lDef: TSQLDBConnectionDef;
  lConn: TSQLConnection;

begin
  lSource:=FManager.Definitions.Add as TSQLDBConnectionDef;
  lSource.ConnectionClass:=TSQLite3Connection;
  lSource.DatabaseName:='three.db';
  lDef:=TSQLDBConnectionDef.Create(Nil);
  try
    lDef.Assign(lSource);
    lConn:=FManager.GetConnection(lDef);
    AssertEquals('Connection class from copied definition','TSQLite3Connection',lConn.ClassName);
  finally
    lDef.Free;
  end;
end;


procedure TTestSQLDBConnectionManager.TestDisconnectAll;

var
  lUsed, lFree: TSQLConnection;

begin
  lUsed:=FManager.GetConnection('one');
  lFree:=FManager.GetConnection('one');
  FWatcher.Watch(lUsed);
  FWatcher.Watch(lFree);
  FManager.ReleaseConnection(lFree);
  FManager.Pool.DisconnectAll;
  AssertTrue('Unused connection freed',FWatcher.IsFreed(lFree));
  AssertFalse('Connection in use kept',FWatcher.IsFreed(lUsed));
  AssertEquals('One connection left',1,FManager.Pool.CountAllConnections);
end;


procedure TTestSQLDBConnectionManager.TestRemoveConnectionFree;

var
  lConn: TSQLConnection;

begin
  lConn:=FManager.GetConnection('one');
  FWatcher.Watch(lConn);
  AssertTrue('Connection removed',FManager.Pool.RemoveConnection(lConn));
  AssertTrue('Removed connection freed',FWatcher.IsFreed(lConn));
  AssertEquals('Pool empty',0,FManager.Pool.CountAllConnections);
end;


procedure TTestSQLDBConnectionManager.TestRemoveConnectionKeep;

var
  lConn: TSQLConnection;

begin
  lConn:=FManager.GetConnection('one');
  FWatcher.Watch(lConn);
  try
    AssertTrue('Connection removed',FManager.Pool.RemoveConnection(lConn,False));
    AssertFalse('Removed connection not freed',FWatcher.IsFreed(lConn));
    AssertEquals('Pool empty',0,FManager.Pool.CountAllConnections);
    AssertNotSame('New connection after removal',lConn,FManager.GetConnection('one'));
  finally
    lConn.Free;
  end;
end;


procedure TTestSQLDBConnectionManager.TestFreedConnectionLeavesPool;

var
  lConn: TSQLConnection;

begin
  lConn:=FManager.GetConnection('one');
  lConn.Free;
  AssertEquals('Freed connection left the pool',0,FManager.Pool.CountAllConnections);
end;


procedure TTestSQLDBConnectionManager.TestDestroyFreesConnections;

var
  lUsed, lFree: TSQLConnection;

begin
  lUsed:=FManager.GetConnection('one');
  lFree:=FManager.GetConnection('two');
  FManager.ReleaseConnection(lFree);
  FWatcher.Watch(lUsed);
  FWatcher.Watch(lFree);
  FreeAndNil(FManager);
  AssertTrue('Connection in use freed with the manager',FWatcher.IsFreed(lUsed));
  AssertTrue('Unused connection freed with the manager',FWatcher.IsFreed(lFree));
end;


procedure TTestSQLDBConnectionManager.TestDestroyKeepsExternalPool;

var
  lPool: TSQLDBConnectionPool;

begin
  lPool:=TSQLDBConnectionPool.Create(Nil);
  try
    FWatcher.Watch(lPool);
    FManager.Pool:=lPool;
    FManager.GetConnection('one');
    FreeAndNil(FManager);
    AssertFalse('External pool not freed by the manager',FWatcher.IsFreed(lPool));
    AssertEquals('External pool keeps its connection',1,lPool.CountAllConnections);
  finally
    lPool.Free;
  end;
end;


procedure TTestSQLDBConnectionManager.TestExternalPoolFreed;

var
  lPool: TSQLDBConnectionPool;

begin
  lPool:=TSQLDBConnectionPool.Create(Nil);
  FManager.Pool:=lPool;
  lPool.Free;
  AssertNotNull('Manager falls back to its own pool',FManager.Pool);
  AssertNotNull('Manager still gives connections',FManager.GetConnection('one'));
end;


initialization
  RegisterTests([TTestSQLDBConnectionDef,TTestSQLDBConnectionManager]);
end.
