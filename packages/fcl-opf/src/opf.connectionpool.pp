{
    This file is part of the Free Pascal component  library.
    Copyright (c) 2026 by Michael Van Canneyt
    member of the Free Pascal development team

    Connection pool for TOPManager, using fcl-db's sqldbpool

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

unit Opf.ConnectionPool;

{$mode objfpc}{$H+}
{$INTERFACES CORBA}

{$IF (FPC_FULLVERSION<30301) or DEFINED(OPF_OWN_SQLDBPOOL)}
  {$DEFINE OPF_USE_OWN_SQLDBPOOL}
{$ENDIF}

interface

uses
{$IFDEF FPC_DOTTEDUNITS}
  System.Classes, System.SysUtils, Data.Sqldb, Data.SqlDb.Pool,
{$ELSE}
  Classes, SysUtils, sqldb,
  {$IFDEF OPF_USE_OWN_SQLDBPOOL}Opf.SQLDBPool,{$ELSE}sqldbpool,{$ENDIF}
{$ENDIF}
  Opf.Connections;

type
  // The connection definition of sqldbpool, not the one of Opf.Connections
{$IFDEF FPC_DOTTEDUNITS}
  TPoolConnectionDef = Data.SqlDb.Pool.TSQLDBConnectionDef;
{$ELSE}
  {$IFDEF OPF_USE_OWN_SQLDBPOOL}
  TPoolConnectionDef = Opf.SQLDBPool.TSQLDBConnectionDef;
  {$ELSE}
  TPoolConnectionDef = sqldbpool.TSQLDBConnectionDef;
  {$ENDIF}
{$ENDIF}

  { TOPSQLDBConnectionPool }

  TOPSQLDBConnectionPool = class(TSQLDBConnectionPool)
  private
    FDisconnectTimeout: Integer;
  protected
    function CreateList: TConnectionList; override;
  public
    // Creates the pool with the default disconnect timeout
    constructor Create(aOwner: TComponent); override;
    // Seconds an unused connection stays in the pool; applies to connection types added later
    property DisconnectTimeout: Integer read FDisconnectTimeout write FDisconnectTimeout;
  end;

  { TOPSQLDBPool }

  TOPSQLDBPool = class(TComponent, IOPConnectionPool)
  private
    FPool: TOPSQLDBConnectionPool;
    FManager: TSQLDBConnectionManager;
    function GetDisconnectTimeout: Integer;
    function GetMaxDBConnections: Word;
    function GetMaxTotalConnections: Cardinal;
    function GetOnLog: TPoolLogEvent;
    procedure SetDisconnectTimeout(aValue: Integer);
    procedure SetMaxDBConnections(aValue: Word);
    procedure SetMaxTotalConnections(aValue: Cardinal);
    procedure SetOnLog(aValue: TPoolLogEvent);
  public
    // Creates the pool and its sqldbpool connection manager
    constructor Create(aOwner: TComponent); override;
    // Frees the pool and all its connections
    destructor Destroy; override;
    // Returns an open connection for aDef, from the pool or new
    function Acquire(aDef: TSQLDBConnectionDef): TSQLConnection;
    // Gives aConnection back; a broken connection is removed from the pool and freed
    procedure Release(aConnection: TSQLConnection; aBroken: Boolean);
    // Number of connections in the pool, in use or not
    function ConnectionCount: Integer;
    // Frees the connections that are not in use
    procedure DisconnectAll;
    // The sqldbpool connection manager used
    property ConnectionManager: TSQLDBConnectionManager read FManager;
  published
    // Maximum number of connections per definition; 0 is no limit
    property MaxDBConnections: Word read GetMaxDBConnections write SetMaxDBConnections default 0;
    // Maximum number of connections in the pool; 0 is no limit
    property MaxTotalConnections: Cardinal read GetMaxTotalConnections write SetMaxTotalConnections default 0;
    // Seconds an unused connection stays in the pool
    property DisconnectTimeout: Integer read GetDisconnectTimeout write SetDisconnectTimeout default DefaultDisconnectTimeOut;
    // Log messages of the pool
    property OnLog: TPoolLogEvent read GetOnLog write SetOnLog;
  end;

implementation

uses Opf.Types, Opf.Consts, Opf.Transaction;

{ TOPSQLDBConnectionPool }

constructor TOPSQLDBConnectionPool.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FDisconnectTimeout:=DefaultDisconnectTimeOut;
end;


function TOPSQLDBConnectionPool.CreateList: TConnectionList;

begin
  Result:=inherited CreateList;
  Result.DisconnectTimeout:=FDisconnectTimeout;
end;


{ TOPSQLDBPool }

constructor TOPSQLDBPool.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FPool:=TOPSQLDBConnectionPool.Create(Self);
  FManager:=TSQLDBConnectionManager.Create(Self);
  FManager.Pool:=FPool;
end;


destructor TOPSQLDBPool.Destroy;

begin
  FreeAndNil(FManager);
  FreeAndNil(FPool);
  inherited Destroy;
end;


function TOPSQLDBPool.GetDisconnectTimeout: Integer;

begin
  Result:=FPool.DisconnectTimeout;
end;


function TOPSQLDBPool.GetMaxDBConnections: Word;

begin
  Result:=FManager.MaxDBConnections;
end;


function TOPSQLDBPool.GetMaxTotalConnections: Cardinal;

begin
  Result:=FManager.MaxTotalConnections;
end;


function TOPSQLDBPool.GetOnLog: TPoolLogEvent;

begin
  Result:=FManager.OnLog;
end;


procedure TOPSQLDBPool.SetDisconnectTimeout(aValue: Integer);

begin
  FPool.DisconnectTimeout:=aValue;
end;


procedure TOPSQLDBPool.SetMaxDBConnections(aValue: Word);

begin
  FManager.MaxDBConnections:=aValue;
end;


procedure TOPSQLDBPool.SetMaxTotalConnections(aValue: Cardinal);

begin
  FManager.MaxTotalConnections:=aValue;
end;


procedure TOPSQLDBPool.SetOnLog(aValue: TPoolLogEvent);

begin
  FManager.OnLog:=aValue;
  FPool.OnLog:=aValue;
end;


function TOPSQLDBPool.Acquire(aDef: TSQLDBConnectionDef): TSQLConnection;

var
  lDef: TPoolConnectionDef;

begin
  aDef.CheckConnectionType;
  if SameText(aDef.ConnectionType,'SQLite3') and IsSQLiteMemoryDatabaseName(aDef.DatabaseName) then
    raise EOPF.CreateFmt(SErrPoolMemoryDatabase, [aDef.Name]);
  lDef:=TPoolConnectionDef.Create(Nil);
  try
    lDef.Name:=aDef.Name;
    lDef.ConnectionType:=aDef.ConnectionType;
    lDef.DatabaseName:=aDef.DatabaseName;
    lDef.HostName:=aDef.HostName;
    lDef.UserName:=aDef.UserName;
    lDef.Password:=aDef.Password;
    lDef.Role:=aDef.Role;
    lDef.CharSet:=aDef.CharSet;
    lDef.Params:=aDef.Params;
    if aDef.Port<>0 then
      lDef.Port:=aDef.Port;
    Result:=FManager.GetConnection(lDef);
  finally
    lDef.Free;
  end;
  if not Result.Connected then
    try
      Result.Open;
    except
      on E: Exception do
      begin
        FPool.RemoveConnection(Result,True);
        raise EOPF.CreateFmt(SErrConnectionOpenFailed, [aDef.Name, E.Message]);
      end;
    end;
end;


procedure TOPSQLDBPool.Release(aConnection: TSQLConnection; aBroken: Boolean);

begin
  if aBroken then
    FPool.RemoveConnection(aConnection,True)
  else
    FManager.ReleaseConnection(aConnection);
end;


function TOPSQLDBPool.ConnectionCount: Integer;

begin
  Result:=FPool.CountAllConnections;
end;


procedure TOPSQLDBPool.DisconnectAll;

begin
  FPool.DisconnectAll;
end;


end.
