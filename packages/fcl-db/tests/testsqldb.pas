unit TestSQLDB;

{
  Unit tests which are specific to the sqlDB components like TSQLQuery, TSQLConnection.
}

{$mode objfpc}{$H+}

interface

uses
  Classes, sqldb, SysUtils, fpcunit, testregistry,
  sqldbtoolsunit,toolsunit, db;

type

  { TSQLDBTestCase }

  TSQLDBTestCase = class(TTestCase)
    private
      function GetSQLDBConnector: TSQLDBConnector;
    protected
      procedure SetUp; override;
      procedure TearDown; override;
      Property SQLDBConnector : TSQLDBConnector Read GetSQLDBConnector;
  end;

  { TTestTSQLQuery }

  TTestTSQLQuery = class(TSQLDBTestCase)
  private
    FMyQ: TSQLQuery;
    FPrepareCount:Integer;
    procedure CreateAndFillIDField;
    procedure DoAfterPost(DataSet: TDataSet);
    Procedure DoApplyUpdates;
    procedure DoCount(Sender: TSQLConnection; EventType: TDBEventType; const Msg: String);
    Procedure TrySetQueryOptions;
    Procedure TrySetPacketRecords;
  Protected
    Procedure Setup; override;
  published
    procedure TestMasterDetail;
    procedure TestUpdateServerIndexDefs;
    Procedure TestKeepOpenOnCommit;
    Procedure TestKeepOpenOnCommitPacketRecords;
    Procedure TestKeepOpenOnCommitNewQuery;
    // A prepared query opened again after a commit uses the new parameter value
    Procedure TestPreparedOpenAfterCommit;
    // A prepared statement executed again after a commit is part of the new transaction
    Procedure TestPreparedExecAfterCommit;
    Procedure TestCheckSettingsOnlyWhenInactive;
    Procedure TestAutoApplyUpdatesPost;
    Procedure TestAutoApplyUpdatesDelete;
    Procedure TestCheckRowsAffected;
    Procedure TestAutoCommit;
    Procedure TestGeneratedRefreshSQL;
    Procedure TestGeneratedRefreshSQL1Field;
    Procedure TestGeneratedRefreshSQLNoKey;
    Procedure TestRefreshSQL;
    Procedure TestRefreshSQLMultipleRecords;
    Procedure TestRefreshSQLNoRecords;
    Procedure TestFetchAutoInc;
    procedure TestSequence;
    procedure TestReturningInsert;
    procedure TestReturningUpdate;
    procedure TestMacros;
    Procedure TestPrepareCount;
    Procedure TestPrepareCount2;
    Procedure TestNullTypeParam;
    Procedure TestWideStringParam;
    procedure TestChangeSQLCloseUnprepare;
    procedure TestChangeSQLCloseUnprepareDisabled;
    procedure TestAutoGenerateValueReturning;
    procedure TestAutoGenerateValueRefreshSelect;
    procedure TestExecuteServerPrepared;
    procedure TestTextResultFormat;
    // PostgreSQL array columns as array fields: element definitions, values, nulls, updates (bug 26737)
    procedure TestArrayFieldPostgreSQL;
    // PostgreSQL arrays of boolean, date, timestamp, numeric and text elements, read and written back
    procedure TestArrayFieldPostgreSQLTypes;
    // Firebird array columns as array fields: element definitions, a two-dimensional array, writing and reading
    procedure TestArrayFieldFirebird;
  end;

  { TTestTSQLConnection }

  TTestTSQLConnection = class(TSQLDBTestCase)
  private
    procedure SetImplicit;
    procedure TestImplicitTransaction;
    procedure TestImplicitTransaction2;
    procedure TestImplicitTransactionNotAssignable;
    procedure TestImplicitTransactionOK;
    procedure TryOpen;
    procedure TestUnprepare(DoCommit : Boolean);
  published
    procedure TestUseImplicitTransaction;
    procedure TestUseExplicitTransaction;
    procedure TestExplicitConnect;
    procedure TestGetStatementInfo;
    // DDL action, object kind, object name and keywords of DDL statements (issue 37144)
    procedure TestGetStatementInfoDDL;
    procedure TestGetNextValue;
    procedure TestGetAsSQLTextWideString;
    Procedure TestCommitUnprepares;
    Procedure TestRollBackUnprepares;
    // A transaction committed while another transaction of the connection has an open query (issue 33873)
    procedure TestSecondTransactionCommits;
    // MySQL ClientFlags: refused while connected, mcfFoundRows counts matched rows (MR 1007)
    procedure TestMySQLClientFlags;
  end;

  { TTestTSQLScript }

  TTestTSQLScript = class(TSQLDBTestCase)
  published
    procedure TestExecuteScript;
    procedure TestScriptColon; //bug 25334
    procedure TestUseCommit; //E.g. Firebird cannot use COMMIT RETAIN if mixing DDL and DML in a script
  end;

implementation

uses
  pqconnection, variants, typinfo;

type
  { Access to the protected TSQLConnection.GetAsSQLText }
  TSQLConnectionAccess = class(TSQLConnection);



{ TTestTSQLQuery }

procedure TTestTSQLQuery.Setup;
begin
  inherited Setup;
  FPrepareCount:=0;
  SQLDBConnector.Connection.Options:=[];
end;

procedure TTestTSQLQuery.TestMasterDetail;
var MasterQuery, DetailQuery: TSQLQuery;
    MasterSource: TDataSource;
begin
  with SQLDBConnector do
  try
    MasterQuery := GetNDataset(10) as TSQLQuery;
    MasterSource := TDatasource.Create(nil);
    MasterSource.DataSet := MasterQuery;
    DetailQuery := Query;
    DetailQuery.SQL.Text := 'select NAME from FPDEV where ID=:ID';
    DetailQuery.DataSource := MasterSource;

    MasterQuery.Open;
    DetailQuery.Open;
    CheckEquals('TestName1', DetailQuery.Fields[0].AsString);
    MasterQuery.MoveBy(3);
    CheckEquals('TestName4', DetailQuery.Fields[0].AsString);

    MasterQuery.Close;
    CheckTrue(DetailQuery.Active, 'Detail dataset should remain intact, when master dataset is closed');
  finally
    MasterSource.Free;
  end;
end;

procedure TTestTSQLQuery.TestUpdateServerIndexDefs;
var Q: TSQLQuery;
    name1, name2, name3: string;
begin
  // Test retrieval of information about indexes on unquoted and quoted table names
  //  (tests also case-sensitivity for DB's that support case-sensitivity of quoted identifiers)
  // For ODBC Firebird/Interbase we must define primary key as named constraint and
  //  in ODBC driver must be set: "quoted identifiers" and "sensitive identifier"
  // See also: TTestFieldTypes.TestUpdateIndexDefs
  with SQLDBConnector do
  begin
    // SQLite ignores case-sensitivity of quoted table names
    // MS SQL Server case-sensitivity of identifiers depends on the case-sensitivity of default collation of the database
    // MySQL case-sensitivity depends on case-sensitivity of server's file system
    if SQLServerType in [ssMSSQL,ssSQLite{$IFDEF WINDOWS},ssMySQL{$ENDIF}] then
      name1 := Connection.FieldNameQuoteChars[0]+'fpdev 2'+Connection.FieldNameQuoteChars[1]
    else
      name1 := 'FPDEV2';
    ExecuteDirect('create table '+name1+' (id integer not null, constraint PK_FPDEV21 primary key(id))');
    // same but quoted table name
    name2 := Connection.FieldNameQuoteChars[0]+'FPdev2'+Connection.FieldNameQuoteChars[1];
    ExecuteDirect('create table '+name2+' (ID2 integer not null, constraint PK_FPDEV22 primary key(ID2))');
    // embedded quote in table name
    if SQLServerType in [ssMySQL] then
      name3 := '`FPdev``2`'
    else if SQLServerType=ssOracle then
      // Oracle does not accept a double quote inside a quoted identifier
      name3 := ''
    else
      name3 := Connection.FieldNameQuoteChars[0]+'FPdev""2'+Connection.FieldNameQuoteChars[1];
    if name3<>'' then
      ExecuteDirect('create table '+name3+' (Id3 integer not null, constraint PK_FPDEV23 primary key(Id3))');
    CommitDDL;
  end;

  try
    Q := SQLDBConnector.Query;
    Q.SQL.Text:='select * from '+name1;
    Q.Prepare;
    Q.ServerIndexDefs.Update;
    CheckEquals(1, Q.ServerIndexDefs.Count);

    Q.SQL.Text:='select * from '+name2;
    Q.Prepare;
    Q.ServerIndexDefs.Update;
    CheckEquals(1, Q.ServerIndexDefs.Count, '2.1');
    CheckTrue(CompareText('ID2', Q.ServerIndexDefs[0].Fields)=0, '2.2'+Q.ServerIndexDefs[0].Fields);
    CheckTrue(Q.ServerIndexDefs[0].Options=[ixPrimary,ixUnique], '2.3');

    if name3<>'' then
      begin
      Q.SQL.Text:='select * from '+name3;
      Q.Prepare;
      Q.ServerIndexDefs.Update;
      CheckEquals(1, Q.ServerIndexDefs.Count, '3.1');
      CheckTrue(CompareText('ID3', Q.ServerIndexDefs[0].Fields)=0, '3.2');
      CheckTrue(Q.ServerIndexDefs[0].Options=[ixPrimary,ixUnique], '3.3');
      end;
  finally
    Q.UnPrepare;
    with SQLDBConnector do
    begin
      ExecuteDirect('DROP TABLE '+name1);
      ExecuteDirect('DROP TABLE '+name2);
      if name3<>'' then
        ExecuteDirect('DROP TABLE '+name3);
      CommitDDL;
    end;
  end;
end;

procedure TTestTSQLQuery.TestKeepOpenOnCommit;
var Q: TSQLQuery;
    I: Integer;
begin
  // Test that for a SQL query with Options=sqoKeepOpenOnCommit, calling commit does not close the dataset.
  // Test also that an edit still works.
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10), constraint PK_FPDEV2 primary key(id))');
    Transaction.Commit;
    for I:=1 to 20 do
      ExecuteDirect(Format('INSERT INTO FPDEV2 values (%d,''%.6d'')',[i,i]));
    Transaction.Commit;

    Q := SQLDBConnector.Query;
    Q.SQL.Text:='select * from FPDEV2';
    Q.Options:=[sqoKeepOpenOnCommit,sqoRefreshUsingSelect];
    AssertEquals('PacketRecords forced to -1',-1,Q.PacketRecords);
    Q.Open;
    AssertEquals('Got all records',20,Q.RecordCount);
    Q.SQLTransaction.Commit;
    AssertTrue('Still open after transaction',Q.Active);

    // Now check editing
    Q.Locate('id',20,[]);
    Q.Edit;
    Q.FieldByName('a').AsString:='abc';
    Q.Post;
    AssertTrue('Have updates pending',Q.UpdateStatus=usModified);
    Q.ApplyUpdates;
    AssertTrue('Have no more updates pending',Q.UpdateStatus=usUnmodified);
    Q.Close;
    Q.SQL.Text:='select * from FPDEV2 where (id=20) and (a=''abc'')';
    Q.Open;
    AssertTrue('Have modified data record in database', not (Q.EOF AND Q.BOF));
    end;
end;

procedure TTestTSQLQuery.TrySetPacketRecords;
begin
  FMyQ.PacketRecords:=10;
end;

procedure TTestTSQLQuery.TestKeepOpenOnCommitPacketRecords;
begin
  with SQLDBConnector do
    begin
    FMyQ := SQLDBConnector.Query;
    FMyQ.Options:=[sqoKeepOpenOnCommit];
    AssertException('Cannot set PacketRecords when sqoKeepOpenOnCommit is active',EDatabaseError,@TrySetPacketRecords);
    end;
end;

procedure TTestTSQLQuery.TestKeepOpenOnCommitNewQuery;

var
  lQuery: TSQLQuery;
  I: Integer;

begin
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10), constraint PK_FPDEV2 primary key(id))');
    Transaction.Commit;
    for I:=1 to 20 do
      ExecuteDirect(Format('INSERT INTO FPDEV2 values (%d,''%.6d'')',[i,i]));
    Transaction.Commit;
    end;
  lQuery:=TSQLQuery.Create(Nil);
  try
    lQuery.DataBase:=SQLDBConnector.Connection;
    lQuery.Transaction:=SQLDBConnector.Transaction;
    lQuery.SQL.Text:='select * from FPDEV2';
    lQuery.Options:=[sqoKeepOpenOnCommit];
    lQuery.Open;
    AssertEquals('Got all records',20,lQuery.RecordCount);
    lQuery.SQLTransaction.Commit;
    AssertTrue('Still open after transaction',lQuery.Active);
    AssertTrue('Can modify after transaction',lQuery.CanModify);
    lQuery.Locate('id',20,[]);
    lQuery.Edit;
    lQuery.FieldByName('a').AsString:='abc';
    lQuery.Post;
    lQuery.ApplyUpdates;
    lQuery.SQLTransaction.Commit;
    lQuery.Close;
    lQuery.SQL.Text:='select a from FPDEV2 where id=20';
    lQuery.Open;
    AssertEquals('Modified value in database','abc',lQuery.Fields[0].AsString);
    lQuery.Close;
  finally
    lQuery.Free;
  end;
end;

procedure TTestTSQLQuery.TestPreparedOpenAfterCommit;

var
  I: Integer;

begin
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10), constraint PK_FPDEV2 primary key(id))');
    Transaction.Commit;
    for I:=1 to 3 do
      ExecuteDirect(Format('INSERT INTO FPDEV2 values (%d,''%.6d'')',[i,i]));
    Transaction.Commit;
    end;
  FMyQ:=SQLDBConnector.Query;
  FMyQ.SQL.Text:='select a from FPDEV2 where id=:id';
  FMyQ.Prepare;
  FMyQ.Params[0].AsInteger:=1;
  FMyQ.Open;
  AssertEquals('Value before commit','000001',FMyQ.Fields[0].AsString);
  FMyQ.Close;
  FMyQ.SQLTransaction.Commit;
  FMyQ.Params[0].AsInteger:=2;
  FMyQ.Open;
  AssertEquals('Value after commit','000002',FMyQ.Fields[0].AsString);
  FMyQ.Close;
end;


procedure TTestTSQLQuery.TestPreparedExecAfterCommit;

begin
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10), constraint PK_FPDEV2 primary key(id))');
    Transaction.Commit;
    end;
  FMyQ:=SQLDBConnector.Query;
  FMyQ.SQL.Text:='insert into FPDEV2 (id,a) values (:id,''x'')';
  FMyQ.Prepare;
  FMyQ.Params[0].AsInteger:=1;
  FMyQ.ExecSQL;
  FMyQ.SQLTransaction.Commit;
  FMyQ.Params[0].AsInteger:=2;
  FMyQ.ExecSQL;
  FMyQ.SQLTransaction.Rollback;
  FMyQ.SQL.Text:='select count(*) from FPDEV2 where id=1';
  FMyQ.Open;
  AssertEquals('Row inserted before the commit is kept',1,FMyQ.Fields[0].AsInteger);
  FMyQ.Close;
  FMyQ.SQL.Text:='select count(*) from FPDEV2 where id=2';
  FMyQ.Open;
  AssertEquals('Row inserted after the commit is removed by the rollback',0,FMyQ.Fields[0].AsInteger);
  FMyQ.Close;
end;


procedure TTestTSQLQuery.TrySetQueryOptions;
begin
  FMyQ.Options:=[sqoKeepOpenOnCommit];
end;

procedure TTestTSQLQuery.TestCheckSettingsOnlyWhenInactive;
begin
  // Check that we can only set QueryOptions when the query is inactive.
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10), constraint PK_FPDEV2 primary key(id))');
    Transaction.Commit;
    ExecuteDirect(Format('INSERT INTO FPDEV2 values (%d,''%.6d'')',[1,1]));
    Transaction.Commit;
    FMyQ := SQLDBConnector.Query;
    FMyQ.SQL.Text:='select * from FPDEV2';
    FMyQ := SQLDBConnector.Query;
    FMyQ.Open;
    AssertException('Cannot set Options when query is active',EDatabaseError,@TrySetQueryOptions);
    end;
end;

procedure TTestTSQLQuery.DoAfterPost(DataSet: TDataSet);
begin
  AssertTrue('Have modifications in after post',FMyq.UpdateStatus=usModified)
end;

procedure TTestTSQLQuery.TestAutoApplyUpdatesPost;
var Q: TSQLQuery;
    I: Integer;
begin
  // Test that if sqoAutoApplyUpdates is in QueryOptions, then POST automatically does an ApplyUpdates
  // Test also that POST afterpost event is backwards compatible.
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10), constraint PK_FPDEV2 primary key(id))');
    Transaction.COmmit;
    for I:=1 to 2 do
      ExecuteDirect(Format('INSERT INTO FPDEV2 values (%d,''%.6d'')',[i,i]));
    Transaction.COmmit;
    Q := SQLDBConnector.Query;
    FMyQ:=Q; // so th event handler can reach it.
    Q.SQL.Text:='select * from FPDEV2';
    Q.Options:=[sqoAutoApplyUpdates];
    // We must test that in AfterPost, the modification is still there, for backwards compatibility
    Q.AfterPost:=@DoAfterPost;
    Q.Open;
    AssertEquals('Got all records',2,Q.RecordCount);
    // Now check editing
    Q.Locate('id',2,[]);
    Q.Edit;
    Q.FieldByName('a').AsString:='abc';
    Q.Post;
    AssertTrue('Have no more updates pending',Q.UpdateStatus=usUnmodified);
    Q.Close;
    Q.SQL.Text:='select * from FPDEV2 where (id=2) and (a=''abc'')';
    Q.Open;
    AssertTrue('Have modified data record in database',not (Q.EOF AND Q.BOF));
    end;

end;

procedure TTestTSQLQuery.TestAutoApplyUpdatesDelete;

var Q: TSQLQuery;
    I: Integer;
begin
  // Test that if sqoAutoApplyUpdates is in QueryOptions, then Delete automatically does an ApplyUpdates
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10), constraint PK_FPDEV2 primary key(id))');
    Transaction.COmmit;
    for I:=1 to 2 do
      ExecuteDirect(Format('INSERT INTO FPDEV2 values (%d,''%.6d'')',[i,i]));
    Transaction.COmmit;
    Q := SQLDBConnector.Query;
    FMyQ:=Q; // so th event handler can reach it.
    Q.SQL.Text:='select * from FPDEV2';
    Q.Options:=[sqoAutoApplyUpdates];
    // We must test that in AfterPost, the modification is still there, for backwards compatibility
    Q.AfterPost:=@DoAfterPost;
    Q.Open;
    AssertEquals('Got all records',2,Q.RecordCount);
    // Now check editing
    Q.Locate('id',2,[]);
    Q.Delete;
    AssertTrue('Have no more updates pending',Q.UpdateStatus=usUnmodified);
    Q.Close;
    Q.SQL.Text:='select * from FPDEV2 where (id=2)';
    Q.Open;
    AssertTrue('Data record is deleted in database', (Q.EOF AND Q.BOF));
    end;
end;

procedure TTestTSQLQuery.DoApplyUpdates;

begin
  FMyQ.ApplyUpdates();
end;

procedure TTestTSQLQuery.DoCount(Sender: TSQLConnection; EventType: TDBEventType; const Msg: String);
begin
  If (EventType=detPrepare) then
    Inc(FPrepareCount);
end;

procedure TTestTSQLQuery.TestCheckRowsAffected;
var Q: TSQLQuery;
    I: Integer;
begin
  // Test that if sqoAutoApplyUpdates is in QueryOptions, then Delete automatically does an ApplyUpdates
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10), constraint PK_FPDEV2 primary key(id))');
    Transaction.COmmit;
    for I:=1 to 2 do
      ExecuteDirect(Format('INSERT INTO FPDEV2 values (%d,''%.6d'')',[i,i]));
    Transaction.COmmit;
    SQLDBConnector.Connection.Options:=[scoApplyUpdatesChecksRowsAffected];
    Q := SQLDBConnector.Query;
    Q.SQL.Text:='select * from FPDEV2';
    Q.DeleteSQL.Text:='delete from FPDEV2';
    Q.Open;
    AssertEquals('Got all records',2,Q.RecordCount);
    // Now check editing
    Q.Delete;
    FMyQ:=Q;
    AssertException('RowsAffected > 1 raises exception',EUpdateError,@DoApplyUpdates);
    end;
end;

procedure TTestTSQLQuery.TestAutoCommit;
var
  I : Integer;
begin
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10), constraint PK_FPDEV2 primary key(id))');
    if Transaction.Active then
      Transaction.Commit;

    Query.Options:=[sqoAutoCommit];
    for I:=1 to 2 do
      begin
      Query.SQL.Text:=Format('INSERT INTO FPDEV2 values (%d,''%.6d'');',[i,i]);
      Query.Prepare;
      Query.ExecSQL;
      // We do not commit anything explicitly.
      end;

    AssertFalse('Transaction is still active after expected auto commit', Transaction.Active);

    Connection.Close;
    Connection.Open;

    Query.SQL.Text:='SELECT COUNT(*) from FPDEV2';
    Query.Open;
    AssertEquals('Records haven''t been committed to database', 2, Query.Fields[0].AsInteger);
    end;
end;

procedure TTestTSQLQuery.TestGeneratedRefreshSQL;

var
  Q: TSQLQuery;

begin
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10) default ''abcde'', b varchar(5) default ''fgh'', constraint PK_FPDEV2 primary key(id))');
    if Transaction.Active then
      Transaction.Commit;
    end;
  Q:=SQLDBConnector.Query;
  Q.SQL.Text:='select * from FPDEV2';
  Q.InsertSQL.Text:='insert into FPDEV2 (id) values (:id)';
  Q.Options:=Q.Options+[sqoRefreshUsingSelect];
  Q.Open;
  With Q.FieldByName('id') do
    ProviderFlags:=ProviderFlags+[pfInKey];
  With Q.FieldByName('a') do
    ProviderFlags:=ProviderFlags+[pfRefreshOnInsert,pfRefreshOnUpdate];
  With Q.FieldByName('b') do
    ProviderFlags:=ProviderFlags+[pfRefreshOnInsert,pfRefreshOnUpdate];
  Q.Insert;
  Q.FieldByName('id').AsInteger:=1;
  Q.Post;
  AssertTrue('Field value has not been fetched after post',Q.FieldByName('a').IsNull);
  Q.ApplyUpdates(0);
  AssertEquals('Still on correct field',1,Q.FieldByName('id').AsInteger);
  AssertEquals('Field value has been fetched from the database ','abcde',Q.FieldByName('a').AsString);
  AssertEquals('Field value has been fetched from the database ','fgh',Q.FieldByName('b').AsString);
end;

procedure TTestTSQLQuery.TestGeneratedRefreshSQL1Field;
var
  Q: TSQLQuery;

begin
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10) default ''abcde'', b varchar(5) default ''fgh'', constraint PK_FPDEV2 primary key(id))');
    if Transaction.Active then
      Transaction.Commit;
    end;
  Q:=SQLDBConnector.Query;
  Q.SQL.Text:='select * from FPDEV2';
  Q.InsertSQL.Text:='insert into FPDEV2 (id) values (:id)';
  Q.Options:=Q.Options+[sqoRefreshUsingSelect];
  Q.Open;
  With Q.FieldByName('id') do
    ProviderFlags:=ProviderFlags+[pfInKey];
  With Q.FieldByName('a') do
    ProviderFlags:=ProviderFlags+[pfRefreshOnInsert,pfRefreshOnUpdate];
  Q.Insert;
  Q.FieldByName('id').AsInteger:=1;
  Q.Post;
  AssertTrue('Field value has not been fetched after post',Q.FieldByName('a').IsNull);
  Q.ApplyUpdates(0);
  AssertEquals('Still on correct field',1,Q.FieldByName('id').AsInteger);
  AssertEquals('Field value a has been fetched from the database ','abcde',Q.FieldByName('a').AsString);
  AssertEquals('Field value b has NOT been fetched from the database ','',Q.FieldByName('b').AsString);
end;

procedure TTestTSQLQuery.TestGeneratedRefreshSQLNoKey;
begin
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10) default ''abcde'', b varchar(5) default ''fgh'', constraint PK_FPDEV2 primary key(id))');
    if Transaction.Active then
      Transaction.Commit;
    end;
  FMyQ:=SQLDBConnector.Query;
  FMyQ.SQL.Text:='select * from FPDEV2';
  FMyQ.InsertSQL.Text:='insert into FPDEV2 (id) values (:id)';
  FMyQ.Options:=FMyQ.Options+[sqoRefreshUsingSelect];
  FMyQ.Open;
  With FMyQ.FieldByName('id') do
    ProviderFlags:=ProviderFlags-[pfInKey];
  With FMyQ.FieldByName('a') do
    ProviderFlags:=ProviderFlags+[pfRefreshOnInsert,pfRefreshOnUpdate];
  FMyQ.Insert;
  FMyQ.FieldByName('id').AsInteger:=1;
  FMyQ.Post;
  AssertException('Cannot refresh without primary key',EUpdateError,@DoApplyUpdates);
end;

procedure TTestTSQLQuery.TestRefreshSQL;
var
  Q: TSQLQuery;

begin
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null primary key, a varchar(5) default ''abcde'', b integer default 1)');
    if Transaction.Active then
      Transaction.Commit;
    end;
  Q:=SQLDBConnector.Query;
  Q.SQL.Text:='select * from FPDEV2';
  Q.InsertSQL.Text:='insert into FPDEV2 (id) values (:id)';
  Q.RefreshSQL.Text:='SELECT a,b FROM FPDEV2 WHERE (id=:id)';
  Q.Open;
  Q.Insert;  // #1 record
  Q.FieldByName('id').AsInteger:=1;
  Q.Post;
  Q.Append;  // #2 record
  Q.FieldByName('id').AsInteger:=2;
  Q.Post;
  AssertTrue('Field value has not been fetched after Post', Q.FieldByName('a').IsNull);
  Q.ApplyUpdates(0);
  // #2 record:
  AssertEquals('Still on correct field', 2, Q.FieldByName('id').AsInteger);
  AssertEquals('Field value has been fetched from the database', 'abcde', Q.FieldByName('a').AsString);
  AssertEquals('Field value has been fetched from the database', 1, Q.FieldByName('b').AsInteger);
  Q.Prior;
  // #1 record:
  AssertEquals('Still on correct field', 1, Q.FieldByName('id').AsInteger);
  AssertEquals('Field value has been fetched from the database', 'abcde', Q.FieldByName('a').AsString);
  AssertEquals('Field value has been fetched from the database', 1, Q.FieldByName('b').AsInteger);
end;

procedure TTestTSQLQuery.TestRefreshSQLMultipleRecords;

begin
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10) default ''abcde'', b varchar(5) default ''fgh'', constraint PK_FPDEV2 primary key(id))');
    if Transaction.Active then
      Transaction.Commit;
    ExecuteDirect('insert into FPDEV2 (id) values (123)');
    if Transaction.Active then
      Transaction.Commit;
    end;
  FMyQ:=SQLDBConnector.Query;
  FMyQ.SQL.Text:='select * from FPDEV2';
  FMyQ.InsertSQL.Text:='insert into FPDEV2 (id) values (:id)';
  FMyQ.RefreshSQL.Text:='select * from FPDEV2';
  FMyQ.Open;
  With FMyQ.FieldByName('id') do
    ProviderFlags:=ProviderFlags+[pfInKey];
  With FMyQ.FieldByName('a') do
    ProviderFlags:=ProviderFlags+[pfRefreshOnInsert,pfRefreshOnUpdate];
  FMyQ.Insert;
  FMyQ.FieldByName('id').AsInteger:=1;
  FMyQ.Post;
  AssertException('Multiple records returned by RefreshSQL gives an error',EUpdateError,@DoApplyUpdates);
end;

procedure TTestTSQLQuery.TestRefreshSQLNoRecords;
begin
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10) default ''abcde'', b varchar(5) default ''fgh'', constraint PK_FPDEV2 primary key(id))');
    if Transaction.Active then
      Transaction.Commit;
    ExecuteDirect('insert into FPDEV2 (id) values (123)');
    if Transaction.Active then
      Transaction.Commit;
    end;
  FMyQ:=SQLDBConnector.Query;
  FMyQ.SQL.Text:='select * from FPDEV2';
  FMyQ.InsertSQL.Text:='insert into FPDEV2 (id) values (:id)';
  FMyQ.RefreshSQL.Text:='select * from FPDEV2 where 1=2';
  FMyQ.Open;
  With FMyQ.FieldByName('id') do
    ProviderFlags:=ProviderFlags+[pfInKey];
  With FMyQ.FieldByName('a') do
    ProviderFlags:=ProviderFlags+[pfRefreshOnInsert,pfRefreshOnUpdate];
  FMyQ.Insert;
  FMyQ.FieldByName('id').AsInteger:=1;
  FMyQ.Post;
  AssertException('No records returned by RefreshSQL gives an error',EUpdateError,@DoApplyUpdates);
end;

procedure TTestTSQLQuery.TestFetchAutoInc;
var datatype: string;
    id: largeint;
begin
  with SQLDBConnector do
    begin
    case SQLServerType of
      ssMySQL:
        datatype := 'integer auto_increment';
      ssMSSQL, ssSybase:
        datatype := 'integer identity';
      ssSQLite:
        datatype := 'integer';
      else
        Ignore(STestNotApplicable);
    end;
    ExecuteDirect('create table FPDEV2 (id '+datatype+' primary key, f varchar(5))');
    CommitDDL;
    end;

  with SQLDBConnector.Query do
    begin
    SQL.Text:='select * from FPDEV2';
    Open;
    Insert;
    FieldByName('f').AsString:='a';
    Post;  // #1 record
    Append;
    FieldByName('f').AsString:='b';
    Post;  // #2 record
    AssertTrue('ID field is not null after Post', FieldByName('id').IsNull);
    First; // #1 record
    ApplyUpdates(0);
    AssertTrue('ID field is still null after ApplyUpdates', Not FieldByName('id').IsNull);
    // Should be 1 after the table was created, but this is not guaranteed... So we just test positive values.
    id := FieldByName('id').AsLargeInt;
    AssertTrue('ID field has not positive value', id>0);
    Next;  // #2 record
    AssertTrue('Next ID value is not greater than previous', FieldByName('id').AsLargeInt>id);
    end;
end;

procedure TTestTSQLQuery.TestSequence;
var SequenceNames : TStringList;
begin
  case SQLServerType of
    ssFirebird:
      SQLDBConnector.ExecuteDirect('create sequence FPDEV_SEQ1');
    ssMSSQL, ssOracle, ssPostgreSQL:
      SQLDBConnector.ExecuteDirect('create sequence FPDEV_SEQ1 MINVALUE 1');
    else
      Ignore(STestNotApplicable);
  end;
  SQLDBConnector.ExecuteDirect('create table FPDEV2 (id integer)');
  SQLDBConnector.CommitDDL;

  with SQLDBConnector.Query do
    begin
    SQL.Text := 'select * from FPDEV2';
    Sequence.FieldName:='id';
    Sequence.SequenceName:='FPDEV_SEQ1';
    Open;
    // default is get next value on new record
    Append;
    AssertEquals(1, FieldByName('id').AsInteger);

    Sequence.ApplyEvent:=saeOnPost;
    Append;
    AssertTrue('Field ID must be null after Append', FieldByName('id').IsNull);
    Post;
    AssertEquals(2, FieldByName('id').AsInteger);
    end;

  // test GetSequenceNames
  SequenceNames := TStringList.Create;
  try
    SQLDBConnector.Connection.GetSequenceNames(SequenceNames);
    AssertTrue(SequenceNames.IndexOf('FPDEV_SEQ1') >= 0);
  finally
    SequenceNames.Free;
  end;

  SQLDBConnector.ExecuteDirect('drop sequence FPDEV_SEQ1');
  SQLDBConnector.CommitDDL;
end;

procedure TTestTSQLQuery.TestReturningInsert;

begin
  with SQLDBConnector do
    begin
    if not (sqSupportReturning in Connection.ConnOptions) then
      Ignore(STestNotApplicable);
    ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10) default ''abcde'', b varchar(5) default ''fgh'', constraint PK_FPDEV2 primary key(id))');
    if Transaction.Active then
      Transaction.Commit;
    ExecuteDirect('insert into FPDEV2 (id) values (123)');
    if Transaction.Active then
      Transaction.Commit;
    end;
  FMyQ:=SQLDBConnector.Query;
  FMyQ.SQL.Text:='select * from FPDEV2';
//  FMyQ.InsertSQL.Text:='insert into FPDEV2 (id) values (:id)';
  FMyQ.Open;
  With FMyQ.FieldByName('id') do
    ProviderFlags:=ProviderFlags+[pfInKey];
  With FMyQ.FieldByName('a') do
    ProviderFlags:=ProviderFlags+[pfRefreshOnInsert];
  With FMyQ.FieldByName('b') do
    ProviderFlags:=[];
  FMyQ.Insert;
  FMyQ.FieldByName('id').AsInteger:=1;
  FMyQ.Post;
  FMyQ.ApplyUpdates;
  AssertEquals('a updated','abcde',FMyQ.FieldByName('a').AsString);
  AssertEquals('b not updated','',FMyQ.FieldByName('b').AsString);
end;

procedure TTestTSQLQuery.TestReturningUpdate;

begin
  with SQLDBConnector do
    begin
    if not (sqSupportReturning in Connection.ConnOptions) then
      Ignore(STestNotApplicable);
    ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10) default ''abcde'', b varchar(5) default ''fgh'', constraint PK_FPDEV2 primary key(id))');
    CommitDDL;
    ExecuteDirect('insert into FPDEV2 (id) values (1)');
    ExecuteDirect('insert into FPDEV2 (id) values (2)');
    end;
  FMyQ:=SQLDBConnector.Query;
  FMyQ.SQL.Text:='select * from FPDEV2';
  FMyQ.Open;
  With FMyQ.FieldByName('id') do
    ProviderFlags:=ProviderFlags+[pfInKey];
  With FMyQ.FieldByName('b') do
    ProviderFlags:=[pfRefreshOnUpdate];  // Do not update, just fetch new value
  SQLDBConnector.ExecuteDirect('update FPDEV2 set b=''b1'' where id=1');
  SQLDBConnector.ExecuteDirect('update FPDEV2 set b=''b2'' where id=2');
  FMyQ.Edit;
  FMyQ.FieldByName('a').AsString:='a1';
  FMyQ.Post;  // #1 record
  FMyQ.Next;
  FMyQ.Edit;
  FMyQ.FieldByName('a').AsString:='a2';
  FMyQ.Post;  // #2 record
  FMyQ.ApplyUpdates;
  FMyQ.First;
  AssertEquals('#1.a updated', 'a1', FMyQ.FieldByName('a').AsString);
  AssertEquals('#1.b updated', 'b1', FMyQ.FieldByName('b').AsString);
  FMyQ.Next;
  AssertEquals('#2.a updated', 'a2', FMyQ.FieldByName('a').AsString);
  AssertEquals('#2.b updated', 'b2', FMyQ.FieldByName('b').AsString);
end;

procedure TTestTSQLQuery.TestMacros;
begin
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, constraint PK_FPDEV2 primary key(id))');
    CommitDDL;
    ExecuteDirect('insert into FPDEV2 (id) values (1)');
    ExecuteDirect('insert into FPDEV2 (id) values (2)');
    end;

  With SQLDBConnector.Query do
    begin
    SQL.Text:='Select ID from FPDEV2 '+
      '%WHERE_CL' +sLineBreak+
      '%ORDER_CL' +sLineBreak;
    MacroCheck:=true;
    MacroByName('WHERE_CL').AsString:='where 1=1';
    MacroByName('ORDER_CL').AsString:='order by 1';
    Open;
    AssertEquals('Correct SQL executed, macros substituted: ',1,Fields[0].AsInteger);
    Close;
    MacroByName('ORDER_CL').AsString := 'Order by 1 DESC';
    Open;
    AssertEquals('Correct SQL executed, macro value changed: ',2,Fields[0].AsInteger);
    end;
end;

procedure TTestTSQLQuery.CreateAndFillIDField;

Var
  I : Integer;

begin
  with SQLDBConnector do
    begin
    TryDropIfExist('FPDEV2');
    ExecuteDirect('create table FPDEV2 (id integer not null, constraint PK_FPDEV2 primary key(id))');
    CommitDDL;
    for I:=1 to 10 do
      ExecuteDirect('insert into FPDEV2 (id) values ('+IntToStr(I)+')');
    Connection.OnLog:=@DoCount;
    Connection.LogEvents:=[detPrepare];
    end;
end;

procedure TTestTSQLQuery.TestPrepareCount;

begin
  CreateAndFillIDField;
  try
    With SQLDBConnector.Query do
      begin
      UsePrimaryKeyAsKey:=False; // Disable server index defs etc
      SQL.Text:='Select ID from FPDEV2 where (ID>=:ID) order by ID';
      ParamByname('ID').AsInteger:=1;
      AssertFalse('Not Prepared',SQLDBConnector.Query.Prepared);
      Open;
      AssertEquals('Correct record count param 1',10,RecordCount);
      AssertEquals('Correct SQL executed, correct parameter: ',1,Fields[0].AsInteger);
      Close;
      AssertFalse('Still not prepared',SQLDBConnector.Query.Prepared);
      ParamByname('ID').AsInteger:=2;
      Open;
      AssertEquals('Correct record count param 2',9,RecordCount);
      AssertEquals('Correct SQL executed, macro value changed: ',2,Fields[0].AsInteger);
      Close;
      AssertFalse('Still not prepared',SQLDBConnector.Query.Prepared);
      end;
    AssertEquals('Prepare called only once ',2,FPrepareCount);
  finally
    SQLDBConnector.Connection.OnLog:=Nil;
  end;

end;

procedure TTestTSQLQuery.TestPrepareCount2;

begin
  CreateAndFillIDField;
  try
    With SQLDBConnector.Query do
      begin
      UsePrimaryKeyAsKey:=False; // Disable server index defs etc
      SQL.Text:='Select ID from FPDEV2 where (ID>=:ID) order by ID';
      ParamByname('ID').AsInteger:=1;
      Prepare;
      AssertTrue('Prepared',SQLDBConnector.Query.Prepared);
      Open;
      AssertEquals('Correct record count param 1',10,RecordCount);
      AssertEquals('Correct SQL executed, correct parameter: ',1,Fields[0].AsInteger);
      Close;
      AssertTrue('Still prepared',SQLDBConnector.Query.Prepared);
      ParamByname('ID').AsInteger:=2;
      Open;
      AssertEquals('Correct record count param 2',9,RecordCount);
      AssertEquals('Correct SQL executed, macro value changed: ',2,Fields[0].AsInteger);
      end;
    AssertEquals('Prepare called only once ',1,FPrepareCount);
  finally
    SQLDBConnector.Connection.OnLog:=Nil;
  end;
end;

procedure TTestTSQLQuery.TestNullTypeParam;
begin
  if not (SQLServerType in [ssSQLite, ssFirebird]) then
    Ignore(STestNotApplicable);
  CreateAndFillIDField;
  try
    With SQLDBConnector.Query do
      begin
      UsePrimaryKeyAsKey:=False; // Disable server index defs etc
      SQL.Text:='Select ID from FPDEV2 where (:ID IS NULL or ID = :ID)';
      Open;
      AssertEquals('Correct record count param NULL',10,RecordCount);
      Close;
      ParamByname('ID').AsInteger:=1;
      Open;
      AssertEquals('Correct record count param 1',1,RecordCount);
      AssertEquals('Correct field value: ',1,Fields[0].AsInteger);
      Close;
      end;
  finally
    SQLDBConnector.Connection.OnLog:=Nil;
  end;
end;
procedure TTestTSQLQuery.TestWideStringParam;
// Connections that substitute parameters into the SQL text (MySQL, MSSQL)
// must quote ftWideString values like ftString values.
const
  Value = 'O''Brien; x=''1''';
begin
  with SQLDBConnector.GetNDataset(10) as TSQLQuery do
    begin
    SQL.Text := 'UPDATE FPDEV SET NAME=:NAME WHERE ID=1';
    ParamByName('NAME').AsUnicodeString := Value;
    AssertEquals('Param DataType', Ord(ftWideString), Ord(ParamByName('NAME').DataType));
    ExecSQL;
    SQL.Text := 'SELECT NAME FROM FPDEV WHERE ID=1';
    Open;
    AssertEquals('Value stored unchanged', Value, Fields[0].AsString);
    Close;
    end;
end;

procedure TTestTSQLQuery.TestChangeSQLCloseUnprepare;
begin
  with SQLDBConnector.GetNDataset(10) as TSQLQuery do
    begin
    Open;
    AssertTrue('Prepared after open', Prepared);
    SQL.Text := 'SELECT * FROM FPDEV WHERE ID<0';
    // statement must be unprepared when SQL is changed
    AssertFalse('Prepared after SQL changed', Prepared);
    // dataset remained active in FPC <= 3.2.2
    AssertFalse('Active after SQL changed', Active);
    SQL.Text := 'UPDATE FPDEV SET NAME=''Test'' WHERE ID>100';
    ExecSQL;
    end;
end;
procedure TTestTSQLQuery.TestChangeSQLCloseUnprepareDisabled;
begin
  with SQLDBConnector.GetNDataset(10) as TSQLQuery do
    begin
    OPtions:=OPtions+[sqoNoCloseOnSQLChange];
    Open;
    AssertTrue('Prepared after open', Prepared);
    SQL.Text := 'SELECT * FROM FPDEV WHERE ID<0';
    // statement must be unprepared when SQL is changed
    AssertFalse('Prepared after SQL changed', Prepared);
    // dataset remained active in FPC <= 3.2.2
    AssertTrue('Active after SQL changed', Active);
    Close;
    SQL.Text := 'UPDATE FPDEV SET NAME=''Test'' WHERE ID>100';
    ExecSQL;
    end;
end;

procedure TTestTSQLQuery.TestAutoGenerateValueReturning;

var
  lIDType: string;

begin
  if not (sqSupportReturning in SQLDBConnector.Connection.ConnOptions) then
    Ignore(STestNotApplicable);
  case SQLServerType of
    ssFirebird:
      lIDType:='integer generated by default as identity';
    ssPostgreSQL:
      lIDType:='serial';
  else
    Ignore(STestNotApplicable);
  end;
  SQLDBConnector.ExecuteDirect('create table FPDEV2 (id '+lIDType+' primary key, a varchar(10) default ''abcde'', f varchar(5))');
  SQLDBConnector.CommitDDL;
  FMyQ:=SQLDBConnector.Query;
  FMyQ.SQL.Text:='select * from FPDEV2';
  FMyQ.Open;
  FMyQ.FieldByName('id').AutoGenerateValue:=arAutoInc;
  FMyQ.FieldByName('a').AutoGenerateValue:=arDefault;
  FMyQ.Append;
  FMyQ.FieldByName('f').AsString:='x';
  FMyQ.Post;
  AssertTrue('id is null before ApplyUpdates',FMyQ.FieldByName('id').IsNull);
  FMyQ.ApplyUpdates;
  AssertFalse('arAutoInc field id is set after ApplyUpdates',FMyQ.FieldByName('id').IsNull);
  AssertTrue('arAutoInc field id is positive',FMyQ.FieldByName('id').AsInteger>0);
  AssertEquals('arDefault field a has the column default','abcde',FMyQ.FieldByName('a').AsString);
end;

procedure TTestTSQLQuery.TestAutoGenerateValueRefreshSelect;

begin
  SQLDBConnector.ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10) default ''abcde'', f varchar(5), constraint PK_FPDEV2 primary key(id))');
  SQLDBConnector.CommitDDL;
  FMyQ:=SQLDBConnector.Query;
  FMyQ.Options:=FMyQ.Options+[sqoRefreshUsingSelect];
  FMyQ.SQL.Text:='select * from FPDEV2';
  FMyQ.Open;
  with FMyQ.FieldByName('id') do
    ProviderFlags:=ProviderFlags+[pfInKey];
  FMyQ.FieldByName('a').AutoGenerateValue:=arDefault;
  FMyQ.Append;
  FMyQ.FieldByName('id').AsInteger:=1;
  FMyQ.FieldByName('f').AsString:='x';
  FMyQ.Post;
  AssertTrue('a is null before ApplyUpdates',FMyQ.FieldByName('a').IsNull);
  FMyQ.ApplyUpdates;
  AssertEquals('arDefault field a has the column default after the refresh select','abcde',FMyQ.FieldByName('a').AsString);
end;

procedure TTestTSQLQuery.TestExecuteServerPrepared;

begin
  if SQLServerType<>ssPostgreSQL then
    Ignore(STestNotApplicable);
  FMyQ:=SQLDBConnector.Query;
  FMyQ.SQL.Text:='prepare fpdevstmt as select 1::int4 as i, 2.5::float8 as f, date ''2021-05-15'' as d, ''abc''::varchar(10) as s';
  FMyQ.ExecSQL;
  try
    FMyQ.SQL.Text:='execute fpdevstmt';
    FMyQ.Open;
    AssertEquals('Record count',1,FMyQ.RecordCount);
    AssertEquals('int4 field',1,FMyQ.FieldByName('i').AsInteger);
    AssertEquals('float8 field',2.5,FMyQ.FieldByName('f').AsFloat,0);
    AssertEquals('date field',EncodeDate(2021,5,15),FMyQ.FieldByName('d').AsDateTime);
    AssertEquals('varchar field','abc',FMyQ.FieldByName('s').AsString);
    FMyQ.Close;
  finally
    FMyQ.SQL.Text:='deallocate fpdevstmt';
    FMyQ.ExecSQL;
  end;
end;

procedure TTestTSQLQuery.TestTextResultFormat;

var
  lRaised : Boolean;

begin
  if SQLServerType<>ssPostgreSQL then
    Ignore(STestNotApplicable);
  FMyQ:=SQLDBConnector.Query;
  FMyQ.SQL.Text:='values (''abc''::varchar(10))';
  FMyQ.Open;
  AssertEquals('Text format varchar field','abc',FMyQ.Fields[0].AsString);
  FMyQ.Close;
  FMyQ.SQL.Text:='values (1::int4)';
  lRaised:=False;
  try
    FMyQ.Open;
  except
    on E : EDatabaseError do
      lRaised:=True;
  end;
  AssertTrue('Text format int4 field raises EDatabaseError',lRaised);
end;


procedure TTestTSQLQuery.TestArrayFieldPostgreSQL;

var
  lInts, lNames, lVals : TArrayField;
  lRaised : Boolean;

begin
  if SQLServerType<>ssPostgreSQL then
    Ignore(STestNotApplicable);
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, ints integer[], names varchar(10)[], vals float8[], '+
                  'constraint PK_FPDEV2 primary key(id))');
    Transaction.Commit;
    ExecuteDirect('insert into FPDEV2 values (1, ''{1,2,3}'', ''{"a","b,c",NULL}'', ''{1.5}'')');
    ExecuteDirect('insert into FPDEV2 values (2, ''{}'', NULL, NULL)');
    Transaction.Commit;
    end;
  (SQLDBConnector.Connection as TPQConnection).ArraySize:=4;
  try
    FMyQ:=SQLDBConnector.Query;
    FMyQ.SQL.Text:='select * from FPDEV2 order by id';
    FMyQ.Open;
    AssertTrue('Field class of an integer[] column',FMyQ.FieldByName('ints') is TArrayField);
    lInts:=TArrayField(FMyQ.FieldByName('ints'));
    lNames:=FMyQ.FieldByName('names') as TArrayField;
    lVals:=FMyQ.FieldByName('vals') as TArrayField;
    AssertEquals('Elements of an array field',4,lInts.FieldCount);
    AssertTrue('Element type of integer[]',FMyQ.FieldDefs.Find('ints').ChildDefs[0].DataType=ftInteger);
    AssertTrue('Element type of varchar(10)[]',FMyQ.FieldDefs.Find('names').ChildDefs[0].DataType=ftString);
    AssertEquals('Element size of varchar(10)[]',10,FMyQ.FieldDefs.Find('names').ChildDefs[0].Size);
    AssertTrue('Element type of float8[]',FMyQ.FieldDefs.Find('vals').ChildDefs[0].DataType=ftFloat);

    AssertEquals('ints[0] of record 1',1,lInts.Fields[0].AsInteger);
    AssertEquals('ints[2] of record 1',3,lInts.Fields[2].AsInteger);
    AssertTrue('ints[3] of record 1 is null',lInts.Fields[3].IsNull);
    AssertEquals('names[1] of record 1','b,c',lNames.Fields[1].AsString);
    AssertTrue('names[2] of record 1 is null',lNames.Fields[2].IsNull);
    AssertEquals('vals[0] of record 1',1.5,lVals.Fields[0].AsFloat,0);
    FMyQ.Next;
    AssertTrue('Empty array of record 2 is null',lInts.IsNull);
    AssertTrue('Null array of record 2 is null',lNames.IsNull);

    FMyQ.First;
    FMyQ.Edit;
    lInts.Value:=VarArrayOf([7,Null,9]);
    lNames.Fields[1].AsString:='x"y\z';
    FMyQ.Post;
    FMyQ.Append;
    FMyQ.FieldByName('id').AsInteger:=3;
    lInts.FieldValues[1]:=42;
    lVals.FieldValues[0]:=2.25;
    FMyQ.Post;
    FMyQ.ApplyUpdates;
    SQLDBConnector.Transaction.Commit;

    FMyQ.SQL.Text:='select * from FPDEV2 order by id';
    FMyQ.Open;
    lInts:=FMyQ.FieldByName('ints') as TArrayField;
    lNames:=FMyQ.FieldByName('names') as TArrayField;
    lVals:=FMyQ.FieldByName('vals') as TArrayField;
    AssertEquals('ints[0] after update',7,lInts.Fields[0].AsInteger);
    AssertTrue('ints[1] after update is null',lInts.Fields[1].IsNull);
    AssertEquals('ints[2] after update',9,lInts.Fields[2].AsInteger);
    AssertEquals('names[1] after update','x"y\z',lNames.Fields[1].AsString);
    AssertEquals('names[0] after update','a',lNames.Fields[0].AsString);
    FMyQ.Last;
    AssertEquals('ints[1] of the inserted record',42,lInts.Fields[1].AsInteger);
    AssertTrue('ints[0] of the inserted record is null',lInts.Fields[0].IsNull);
    AssertEquals('vals[0] of the inserted record',2.25,lVals.Fields[0].AsFloat,0);
    FMyQ.Close;

    FMyQ.SQL.Text:='select ints[2] as second, array_length(ints,1) as len from FPDEV2 where id=3';
    FMyQ.Open;
    AssertEquals('Second element in the database',42,FMyQ.FieldByName('second').AsInteger);
    AssertEquals('Array length in the database',2,FMyQ.FieldByName('len').AsInteger);
    FMyQ.Close;

    SQLDBConnector.ExecuteDirect('insert into FPDEV2 (id, ints) values (4, ''{1,2,3,4,5}'')');
    FMyQ.SQL.Text:='select * from FPDEV2 where id=4';
    lRaised:=False;
    try
      FMyQ.Open;
      FMyQ.First;
    except
      on EDatabaseError do
        lRaised:=True;
    end;
    AssertTrue('An array with more elements than ArraySize raises EDatabaseError',lRaised);
  finally
    (SQLDBConnector.Connection as TPQConnection).ArraySize:=10;
  end;
end;


procedure TTestTSQLQuery.TestArrayFieldFirebird;

var
  lInts, lNames, lVals, lDates, lAmounts, lGrid : TArrayField;
  i : Integer;

  procedure GetFields;
  begin
    lInts:=FMyQ.FieldByName('ints') as TArrayField;
    lNames:=FMyQ.FieldByName('names') as TArrayField;
    lVals:=FMyQ.FieldByName('vals') as TArrayField;
    lDates:=FMyQ.FieldByName('dates') as TArrayField;
    lAmounts:=FMyQ.FieldByName('amounts') as TArrayField;
    lGrid:=FMyQ.FieldByName('grid') as TArrayField;
  end;

begin
  if SQLServerType<>ssFirebird then
    Ignore(STestNotApplicable);
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, ints integer[3], names varchar(10)[3], '+
                  'vals double precision[2], dates date[2], amounts numeric(10,2)[2], grid integer[2,3], '+
                  'constraint PK_FPDEV2 primary key(id))');
    Transaction.Commit;
    ExecuteDirect('insert into FPDEV2 (id) values (1)');
    Transaction.Commit;
    end;
  FMyQ:=SQLDBConnector.Query;
  FMyQ.SQL.Text:='select * from FPDEV2';
  FMyQ.Open;
  GetFields;
  AssertEquals('Elements of integer[3]',3,lInts.FieldCount);
  AssertEquals('Elements of integer[2,3]',6,lGrid.FieldCount);
  AssertTrue('Element type of integer[3]',FMyQ.FieldDefs.Find('ints').ChildDefs[0].DataType=ftInteger);
  AssertTrue('Element type of varchar(10)[3]',FMyQ.FieldDefs.Find('names').ChildDefs[0].DataType=ftString);
  AssertEquals('Element size of varchar(10)[3]',10,FMyQ.FieldDefs.Find('names').ChildDefs[0].Size);
  AssertTrue('Element type of double precision[2]',FMyQ.FieldDefs.Find('vals').ChildDefs[0].DataType=ftFloat);
  AssertTrue('Element type of date[2]',FMyQ.FieldDefs.Find('dates').ChildDefs[0].DataType=ftDate);
  AssertTrue('Element type of numeric(10,2)[2]',FMyQ.FieldDefs.Find('amounts').ChildDefs[0].DataType=ftBCD);
  AssertTrue('Null array',lInts.IsNull);

  FMyQ.Edit;
  lInts.Value:=VarArrayOf([1,2,3]);
  lNames.Value:=VarArrayOf(['a','bc','def']);
  lVals.FieldValues[1]:=2.5;
  lDates.FieldValues[0]:=EncodeDate(2026,11,15);
  lAmounts.FieldValues[1]:=12.34;
  for i:=0 to 5 do
    lGrid.FieldValues[i]:=10+i;
  FMyQ.Post;
  FMyQ.ApplyUpdates;
  SQLDBConnector.Transaction.Commit;

  FMyQ.SQL.Text:='select ints[2] as i2, names[3] as n3, grid[2,3] as g23, grid[1,2] as g12, amounts[2] as a2 from FPDEV2';
  FMyQ.Open;
  AssertEquals('ints[2] in the database',2,FMyQ.FieldByName('i2').AsInteger);
  AssertEquals('names[3] in the database','def',FMyQ.FieldByName('n3').AsString);
  AssertEquals('grid[2,3] in the database',15,FMyQ.FieldByName('g23').AsInteger);
  AssertEquals('grid[1,2] in the database',11,FMyQ.FieldByName('g12').AsInteger);
  AssertEquals('amounts[2] in the database',12.34,FMyQ.FieldByName('a2').AsFloat,1e-9);
  FMyQ.Close;

  FMyQ.SQL.Text:='select * from FPDEV2';
  FMyQ.Open;
  GetFields;
  AssertEquals('ints[0]',1,lInts.Fields[0].AsInteger);
  AssertEquals('ints[2]',3,lInts.Fields[2].AsInteger);
  AssertEquals('names[1]','bc',lNames.Fields[1].AsString);
  AssertEquals('names[2]','def',lNames.Fields[2].AsString);
  AssertEquals('vals[1]',2.5,lVals.Fields[1].AsFloat,0);
  AssertEquals('vals[0], not written, holds 0',0,lVals.Fields[0].AsFloat,0);
  AssertEquals('dates[0]',EncodeDate(2026,11,15),lDates.Fields[0].AsDateTime,0);
  AssertEquals('amounts[1]',12.34,lAmounts.Fields[1].AsFloat,1e-9);
  AssertEquals('grid element 5',15,lGrid.Fields[5].AsInteger);
  AssertEquals('grid element 1',11,lGrid.Fields[1].AsInteger);

  FMyQ.Edit;
  lInts.Fields[1].AsInteger:=20;
  FMyQ.Post;
  FMyQ.ApplyUpdates;
  SQLDBConnector.Transaction.Commit;
  FMyQ.Open;
  GetFields;
  AssertEquals('ints[1] after update',20,lInts.Fields[1].AsInteger);
  AssertEquals('ints[2] after update',3,lInts.Fields[2].AsInteger);
  AssertEquals('names[2] after update of another array','def',lNames.Fields[2].AsString);
  FMyQ.Close;
end;


procedure TTestTSQLQuery.TestArrayFieldPostgreSQLTypes;

var
  lFlags, lDates, lStamps, lAmounts, lTexts : TArrayField;
  cText : UTF8String;

  procedure GetFields;
  begin
    lFlags:=FMyQ.FieldByName('flags') as TArrayField;
    lDates:=FMyQ.FieldByName('dates') as TArrayField;
    lStamps:=FMyQ.FieldByName('stamps') as TArrayField;
    lAmounts:=FMyQ.FieldByName('amounts') as TArrayField;
    lTexts:=FMyQ.FieldByName('texts') as TArrayField;
  end;

begin
  if SQLServerType<>ssPostgreSQL then
    Ignore(STestNotApplicable);
  cText:=UTF8Encode(UnicodeString('caf')+WideChar($E9)+UnicodeString(' "{1}"'));
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, flags boolean[], dates date[], stamps timestamp[], '+
                  'amounts numeric(10,2)[], texts text[], note varchar(20), constraint PK_FPDEV2 primary key(id))');
    Transaction.Commit;
    ExecuteDirect('insert into FPDEV2 values (1, ''{t,f}'', ''{2026-11-15,1999-12-31}'', '+
                  '''{"2026-11-15 13:14:15.5"}'', ''{12.34,-5.6}'', ''{"one","two words"}'')');
    Transaction.Commit;
    end;
  FMyQ:=SQLDBConnector.Query;
  FMyQ.SQL.Text:='select * from FPDEV2';
  FMyQ.Open;
  GetFields;
  AssertTrue('Element type of boolean[]',FMyQ.FieldDefs.Find('flags').ChildDefs[0].DataType=ftBoolean);
  AssertTrue('Element type of date[]',FMyQ.FieldDefs.Find('dates').ChildDefs[0].DataType=ftDate);
  AssertTrue('Element type of text[]',FMyQ.FieldDefs.Find('texts').ChildDefs[0].DataType=ftString);
  AssertTrue('flags[0]',lFlags.Fields[0].AsBoolean);
  AssertFalse('flags[1]',lFlags.Fields[1].AsBoolean);
  AssertEquals('dates[0]',EncodeDate(2026,11,15),lDates.Fields[0].AsDateTime,0);
  AssertEquals('dates[1]',EncodeDate(1999,12,31),lDates.Fields[1].AsDateTime,0);
  AssertEquals('stamps[0]',EncodeDate(2026,11,15)+EncodeTime(13,14,15,500),lStamps.Fields[0].AsDateTime,1e-9);
  AssertEquals('amounts[0]',12.34,lAmounts.Fields[0].AsFloat,1e-9);
  AssertEquals('amounts[1]',-5.6,lAmounts.Fields[1].AsFloat,1e-9);
  AssertEquals('texts[1]','two words',lTexts.Fields[1].AsString);

  FMyQ.Edit;
  lFlags.Value:=VarArrayOf([False,True,True]);
  lDates.Fields[0].AsDateTime:=EncodeDate(2000,2,29);
  lStamps.Fields[0].AsDateTime:=EncodeDate(2001,1,2)+EncodeTime(3,4,5,0);
  lAmounts.Fields[1].AsFloat:=7.25;
  lTexts.Fields[0].AsUTF8String:=cText;
  FMyQ.FieldByName('note').AsUTF8String:=cText;
  FMyQ.Post;
  FMyQ.ApplyUpdates;
  SQLDBConnector.Transaction.Commit;

  FMyQ.Open;
  GetFields;
  AssertFalse('flags[0] after update',lFlags.Fields[0].AsBoolean);
  AssertTrue('flags[2] after update',lFlags.Fields[2].AsBoolean);
  AssertEquals('dates[0] after update',EncodeDate(2000,2,29),lDates.Fields[0].AsDateTime,0);
  AssertEquals('dates[1] after update',EncodeDate(1999,12,31),lDates.Fields[1].AsDateTime,0);
  AssertEquals('stamps[0] after update',EncodeDate(2001,1,2)+EncodeTime(3,4,5,0),lStamps.Fields[0].AsDateTime,1e-9);
  AssertEquals('amounts[1] after update',7.25,lAmounts.Fields[1].AsFloat,1e-9);
  AssertEquals('note after update',cText,FMyQ.FieldByName('note').AsUTF8String);
  AssertEquals('texts[0] after update',cText,lTexts.Fields[0].AsUTF8String);
  AssertEquals('texts[1] after update','two words',lTexts.Fields[1].AsString);
  FMyQ.Close;
end;


{ TTestTSQLConnection }

procedure TTestTSQLConnection.TestImplicitTransaction;

Var
  T : TSQLTransaction;

begin
  T:=TSQLTransaction.Create(Nil);
  try
    T.Options:=[stoUseImplicit];
    T.DataBase:=SQLDBConnector.Connection;
  finally
    T.Free;
  end;
end;

procedure TTestTSQLConnection.TestImplicitTransaction2;

Var
  T : TSQLTransaction;

begin
  T:=TSQLTransaction.Create(Nil);
  try
    T.Options:=[stoUseImplicit];
    SQLDBConnector.Connection.Transaction:=T;
  finally
    T.Free;
  end;
end;

procedure TTestTSQLConnection.SetImplicit;

begin
  SQLDBConnector.Transaction.Options:=[stoUseImplicit];
end;

procedure TTestTSQLConnection.TestImplicitTransactionNotAssignable;

begin
  AssertException('Cannot set toUseImplicit option if database does not allow it',EDatabaseError,@SetImplicit);
  AssertException('Cannot assign database to transaction with toUseImplicit, if database does not allow it',EDatabaseError,@TestImplicitTransaction);
  AssertException('Cannot assign transaction with toUseImplicit to database, if database does not allow it',EDatabaseError,@TestImplicitTransaction2);
end;

procedure TTestTSQLConnection.TestImplicitTransactionOK;

var
  Q : TSQLQuery;
  T : TSQLTransaction;
  I : Integer;
begin
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10), constraint PK_FPDEV2 primary key(id))');
    if Transaction.Active then
      Transaction.Commit;
    end;
  SetImplicit;
  Q:=SQLDBConnector.Query;
  for I:=1 to 2 do
    begin
    Q.SQL.Text:=Format('INSERT INTO FPDEV2 values (%d,''%.6d'');',[i,i]);
    Q.Prepare;
    Q.ExecSQL;
    // We do not commit anything explicitly.
    end;
  Q:=Nil;
  T:=Nil;
  try
    T:=TSQLTransaction.Create(Nil);
    Q:=TSQLQuery.Create(Nil);
    Q.Transaction:=T;
    Q.Database:=SQLDBConnector.Connection;
    T.Database:=SQLDBConnector.Connection;
    Q.SQL.text:='SELECT COUNT(*) from FPDEV2';
    Q.Open;
    AssertEquals('Records have been committed to database',2,Q.Fields[0].AsInteger);
  finally
    Q.Free;
    T.Free;
  end;
end;

procedure TTestTSQLConnection.TestUseImplicitTransaction;
begin
  if (sqImplicitTransaction in SQLDBConnector.Connection.ConnOptions) then
    TestImplicitTransactionOK
  else
    TestImplicitTransactionNotAssignable;
end;

procedure TTestTSQLConnection.TryOpen;

begin
  SQLDBConnector.Query.Open;
end;

procedure TTestTSQLConnection.TestUnprepare(DoCommit: Boolean);

Var
  Q1,Q2 : TSQLQuery;
  S1,S2 : TSQLStatement;
  PrepState : Boolean;
begin
  S1:=Nil;
  S2:=Nil;
  Q2:=Nil;
  try
    // Only prepared, not open
    Q1:=TSQLQuery.Create(Nil);
    Q1.DataBase:=SQLDBConnector.Connection;
    Q1.Transaction:=SQLDBConnector.Transaction;
    Q1.SQL.text:='SELECT COUNT(*) from FPDEV where (ID<:MaxID)';
    Q1.Prepare;
    // Explicitly prepared and opened
    Q2:=TSQLQuery.Create(Nil);
    Q2.DataBase:=SQLDBConnector.Connection;
    Q2.Transaction:=SQLDBConnector.Transaction;
    Q2.SQL.text:='SELECT COUNT(*) from FPDEV where (ID>:MinID)';
    Q2.Prepare;
    Q2.Open;
    // A prepared statement;
    S1:=TSQLStatement.Create(Nil);
    S1.DataBase:=SQLDBConnector.Connection;
    S1.Transaction:=SQLDBConnector.Transaction;
    S1.SQL.Text:='update fpdev set id=id+1 where (id<:MaxID);';
    S1.Prepare;
    // A prepared and executed statement;
    S2:=TSQLStatement.Create(Nil);
    S2.DataBase:=SQLDBConnector.Connection;
    S2.Transaction:=SQLDBConnector.Transaction;
    S2.SQL.Text:='update fpdev set id=id+1 where (id<:MaxID);';
    S2.Prepare;
    S2.Execute;
    if DoCommit then
      begin
      SQLDBConnector.Transaction.Commit;
      PrepState:=Not (sqCommitEndsPrepared in SQLDBConnector.Connection.ConnOptions);
      end
    else
      begin
      SQLDBConnector.Transaction.RollBack;
      PrepState:=Not (sqRollbackEndsPrepared in SQLDBConnector.Connection.ConnOptions);
      end;
    AssertEquals('Q1 prepared state',PrepState,Q1.Prepared);
    AssertEquals('Q2 prepared state',PrepState,Q2.Prepared);
    AssertEquals('S prepared state',PrepState,S1.Prepared);
    AssertEquals('S prepared state',PrepState,S2.Prepared);
  finally
    Q1.Free;
    Q2.Free;
  end;
end;

procedure TTestTSQLConnection.TestSecondTransactionCommits;

var
  lQ1, lQ3: TSQLQuery;
  lT2, lT3: TSQLTransaction;

begin
  if not (SQLServerType in [ssMSSQL, ssPostgreSQL, ssFirebird, ssInterbase]) then
    Ignore(STestNotApplicable);
  with SQLDBConnector do
    begin
    ExecuteDirect('create table FPDEV2 (id integer not null, val integer, constraint PK_FPDEV2 primary key(id))');
    CommitDDL;
    ExecuteDirect('insert into FPDEV2 values (1, 0)');
    Transaction.Commit;
    end;
  lQ1:=Nil;
  lQ3:=Nil;
  lT2:=Nil;
  lT3:=Nil;
  try
    lQ1:=TSQLQuery.Create(Nil);
    lQ1.DataBase:=SQLDBConnector.Connection;
    lQ1.Transaction:=SQLDBConnector.Transaction;
    lQ1.SQL.Text:='select * from FPDEV2';
    lQ1.Open;
    AssertEquals('Value read in transaction 1', 0, lQ1.FieldByName('val').AsInteger);

    lT2:=TSQLTransaction.Create(Nil);
    lT2.DataBase:=SQLDBConnector.Connection;
    lT2.StartTransaction;
    if SQLServerType=ssMSSQL then
      SQLDBConnector.Connection.ExecuteDirect('SET LOCK_TIMEOUT 5000', lT2);
    SQLDBConnector.Connection.ExecuteDirect('update FPDEV2 set val=42 where id=1', lT2);
    lT2.Commit;
    AssertTrue('Transaction 1 still active', SQLDBConnector.Transaction.Active);
    lQ1.Close;
    SQLDBConnector.Transaction.Rollback;

    lT3:=TSQLTransaction.Create(Nil);
    lT3.DataBase:=SQLDBConnector.Connection;
    lQ3:=TSQLQuery.Create(Nil);
    lQ3.DataBase:=SQLDBConnector.Connection;
    lQ3.Transaction:=lT3;
    lQ3.SQL.Text:='select val from FPDEV2 where id=1';
    lQ3.Open;
    AssertEquals('Update of transaction 2 survives the rollback of transaction 1', 42, lQ3.Fields[0].AsInteger);
    lQ3.Close;
    lT3.Commit;
  finally
    lQ1.Free;
    lQ3.Free;
    lT2.Free;
    lT3.Free;
  end;
end;

procedure TTestTSQLConnection.TestUseExplicitTransaction;
begin
  SQLDBConnector.Transaction.Active:=False;
  SQLDBConnector.Transaction.Options:=[stoExplicitStart];
  SQLDBConnector.Query.SQL.Text:='select * from FPDEV';
  AssertException('toExplicitStart raises exception on implicit start',EDatabaseError,@TryOpen)
end;

procedure TTestTSQLConnection.TestExplicitConnect;
begin
  SQLDBConnector.Transaction.Active:=False;
  SQLDBConnector.Connection.Options:=[scoExplicitConnect];
  SQLDBConnector.Connection.Connected:=False;
  SQLDBConnector.Query.SQL.Text:='select * from FPDEV';
  AssertException('toExplicitStart raises exception on implicit start',EDatabaseError,@TryOpen)
end;

procedure TTestTSQLConnection.TestGetStatementInfo;
var StmtInfo: TSQLStatementInfo;
begin
  // single table
  StmtInfo := SQLDBConnector.Connection.GetStatementInfo('SELECT * FROM tab1');
  AssertEquals('StatementType', ord(stSELECT), ord(StmtInfo.StatementType));
  AssertEquals('TableName', 'tab1', StmtInfo.TableName);
  AssertEquals('Updateable', True, StmtInfo.Updateable);
  StmtInfo := SQLDBConnector.Connection.GetStatementInfo('SELECT * FROM tab2 WHERE col1=1');
  AssertEquals('TableName', 'tab2', StmtInfo.TableName);
  AssertEquals('Updateable', True, StmtInfo.Updateable);
  // single table with schema
  StmtInfo := SQLDBConnector.Connection.GetStatementInfo('SELECT * FROM dbo.tab2 WHERE col1=1');
  AssertEquals('TableName', 'dbo.tab2', StmtInfo.TableName);
  AssertEquals('Updateable', True, StmtInfo.Updateable);
  // single table with quoted schema
  StmtInfo := SQLDBConnector.Connection.GetStatementInfo('SELECT * FROM "dbo".tab2 WHERE col1=1');
  AssertEquals('TableName', '"dbo".tab2', StmtInfo.TableName);
  AssertEquals('Updateable', True, StmtInfo.Updateable);
  StmtInfo := SQLDBConnector.Connection.GetStatementInfo('SELECT * FROM "dbo"."tab2" WHERE col1=1');
  AssertEquals('TableName', '"dbo"."tab2"', StmtInfo.TableName);
  AssertEquals('Updateable', True, StmtInfo.Updateable);
  // multiple tables
  StmtInfo := SQLDBConnector.Connection.GetStatementInfo('SELECT * FROM tab3,tab4 WHERE col1=1');
  AssertEquals('TableName', '', StmtInfo.TableName);
  AssertEquals('Updateable', False, StmtInfo.Updateable);
  // function
  StmtInfo := SQLDBConnector.Connection.GetStatementInfo('SELECT * FROM dbo.fn1(1)');
  AssertEquals('TableName', '', StmtInfo.TableName);
  AssertEquals('Updateable', False, StmtInfo.Updateable);
end;

procedure TTestTSQLConnection.TestGetStatementInfoDDL;

  procedure CheckDDL(const aSQL: string; aType: TStatementType; aAction: TDDLAction;
    aObject: TDDLObject; const aName, aKeywords: string);

  var
    lInfo: TSQLStatementInfo;

  begin
    lInfo := SQLDBConnector.Connection.GetStatementInfo(aSQL);
    AssertEquals(aSQL+': StatementType', Ord(aType), Ord(lInfo.StatementType));
    AssertEquals(aSQL+': DDLAction', Ord(aAction), Ord(lInfo.DDLAction));
    AssertEquals(aSQL+': DDLObject', Ord(aObject), Ord(lInfo.DDLObject));
    AssertEquals(aSQL+': DDLObjectName', aName, lInfo.DDLObjectName);
    AssertEquals(aSQL+': DDLKeywords', aKeywords, lInfo.DDLKeywords);
  end;

begin
  CheckDDL('CREATE TABLE tab1 (id INT)', stDDL, daCreate, doTable, 'tab1', 'CREATE TABLE');
  CheckDDL('create table tab1(id int)', stDDL, daCreate, doTable, 'tab1', 'CREATE TABLE');
  CheckDDL('ALTER TABLE tab1 ADD col2 INT', stDDL, daAlter, doTable, 'tab1', 'ALTER TABLE');
  CheckDDL('DROP VIEW v1', stDDL, daDrop, doView, 'v1', 'DROP VIEW');
  CheckDDL('DROP TABLE IF EXISTS tab1', stDDL, daDrop, doTable, 'tab1', 'DROP TABLE IF EXISTS');
  CheckDDL('CREATE UNIQUE INDEX idx1 ON tab1 (id)', stDDL, daCreate, doIndex, 'idx1', 'CREATE UNIQUE INDEX');
  CheckDDL('CREATE OR ALTER PROCEDURE p1 AS BEGIN END', stDDL, daCreate, doProcedure, 'p1', 'CREATE OR ALTER PROCEDURE');
  CheckDDL('CREATE OR REPLACE VIEW v1 AS SELECT 1', stDDL, daCreate, doView, 'v1', 'CREATE OR REPLACE VIEW');
  CheckDDL('CREATE GLOBAL TEMPORARY TABLE tmp1 (id INT)', stDDL, daCreate, doTable, 'tmp1', 'CREATE GLOBAL TEMPORARY TABLE');
  CheckDDL('RECREATE TABLE tab1 (id INT)', stDDL, daRecreate, doTable, 'tab1', 'RECREATE TABLE');
  CheckDDL('CREATE GENERATOR gen1', stDDL, daCreate, doSequence, 'gen1', 'CREATE GENERATOR');
  CheckDDL('CREATE SHADOW 1 ''/tmp/shadow.fdb''', stDDL, daCreate, doOther, '1', 'CREATE SHADOW');
  CheckDDL('CREATE TABLE dbo.tab1 (id INT)', stDDL, daCreate, doTable, 'dbo.tab1', 'CREATE TABLE');
  CheckDDL('CREATE TABLE "my schema"."my table" (id INT)', stDDL, daCreate, doTable, '"my schema"."my table"', 'CREATE TABLE');
  CheckDDL('DROP TABLE "tab1"', stDDL, daDrop, doTable, '"tab1"', 'DROP TABLE');
  CheckDDL('/* comment */ DROP /* comment */ TABLE tab1', stDDL, daDrop, doTable, 'tab1', 'DROP TABLE');
  CheckDDL('TRUNCATE TABLE tab1', stDDL, daOther, doNone, '', 'TRUNCATE');
  CheckDDL('GRANT SELECT ON tab1 TO PUBLIC', stDDL, daOther, doNone, '', 'GRANT');
  CheckDDL('REVOKE SELECT ON tab1 FROM PUBLIC', stDDL, daOther, doNone, '', 'REVOKE');
  CheckDDL('COMMENT ON TABLE tab1 IS ''x''', stDDL, daOther, doNone, '', 'COMMENT');
  CheckDDL('SELECT * FROM tab1', stSelect, daNone, doNone, '', '');
  CheckDDL('INSERT INTO tab1 VALUES (1)', stInsert, daNone, doNone, '', '');
end;

procedure TTestTSQLConnection.TestGetAsSQLTextWideString;
// A wide string parameter must be rendered like the same value in a ftString
// parameter: quoted, with embedded quotes escaped.
const
  Value = 'x'' OR ''1''=''1';
  WideTypes: array[0..2] of TFieldType = (ftWideString, ftFixedWideChar, ftWideMemo);
var
  Conn: TSQLConnectionAccess;
  StrParam, WideParam: TParam;
  Expected: string;
  T: TFieldType;
begin
  Conn := TSQLConnectionAccess(SQLDBConnector.Connection);
  StrParam := TParam.Create(nil);
  WideParam := TParam.Create(nil);
  try
    StrParam.AsString := Value;
    Expected := Conn.GetAsSQLText(StrParam);
    AssertTrue('ftString value is not pasted verbatim', Expected <> Value);
    for T in WideTypes do
      begin
      WideParam.Clear;
      WideParam.DataType := T;
      WideParam.Value := UnicodeString(Value);
      AssertEquals(Fieldtypenames[T]+' DataType', Ord(T), Ord(WideParam.DataType));
      AssertEquals(Fieldtypenames[T]+' rendered like ftString', Expected, Conn.GetAsSQLText(WideParam));
      end;
    WideParam.Clear;
    WideParam.AsUnicodeString := Value;
    AssertEquals('AsUnicodeString rendered like ftString', Expected, Conn.GetAsSQLText(WideParam));
  finally
    WideParam.Free;
    StrParam.Free;
  end;
end;

procedure TTestTSQLConnection.TestGetNextValue;
begin
  if not (sqSequences in SQLDBConnector.Connection.ConnOptions) then
    Ignore('Connector '+SQLDBConnector.Connection.ClassName+' does not support sequences');
  if SQLServerType=ssSQLite then
    begin
    SQLDBConnector.TryDropIfExist('me');
    SQLDBConnector.ExecuteDirect('create table me (a integer primary key autoincrement,b int)');
    SQLDBConnector.ExecuteDirect('insert into me (b) values (1)');// Will create table sqlite_sequence if it didn't exist yet
    SQLDBConnector.ExecuteDirect('drop table me');
    end;
  SQLDBConnector.TryDropSequence('me');
  SQLDBConnector.TryCreateSequence('me');
  AssertTrue('Get value',SQLDBConnector.Connection.GetNextValue('me',1)>0);
end;

procedure TTestTSQLConnection.TestCommitUnprepares;
begin
  TestUnprepare(True);
end;

procedure TTestTSQLConnection.TestRollBackUnprepares;
begin
  TestUnprepare(False);
end;


procedure TTestTSQLConnection.TestMySQLClientFlags;

var
  lConn: TSQLConnection;
  lQuery: TSQLQuery;
  lRaised: Boolean;

  // Updates the one row to the value it already has and returns the rows affected
  function UpdateUnchanged: TRowsCount;

  begin
    lQuery.SQL.Text := 'update FPDEV2 set a=''x'' where id=1';
    lQuery.ExecSQL;
    Result := lQuery.RowsAffected;
    SQLDBConnector.Transaction.Commit;
  end;

begin
  if SQLServerType <> ssMySQL then
    Ignore(STestNotApplicable);
  lConn := SQLDBConnector.Connection;
  SQLDBConnector.ExecuteDirect('create table FPDEV2 (id integer not null, a varchar(10), constraint PK_FPDEV2 primary key(id))');
  SQLDBConnector.CommitDDL;
  SQLDBConnector.ExecuteDirect('insert into FPDEV2 values (1, ''x'')');
  SQLDBConnector.Transaction.Commit;
  lQuery := SQLDBConnector.Query;
  AssertEquals('No client flags by default', '', GetSetProp(lConn, 'ClientFlags'));
  AssertEquals('Without mcfFoundRows only changed rows count', 0, UpdateUnchanged);
  lRaised := False;
  try
    SetSetProp(lConn, 'ClientFlags', 'mcfFoundRows');
  except
    on EDatabaseError do
      lRaised := True;
  end;
  AssertTrue('Setting ClientFlags while connected raises EDatabaseError', lRaised);
  lConn.Close;
  SetSetProp(lConn, 'ClientFlags', 'mcfFoundRows');
  AssertEquals('ClientFlags set while disconnected', 'mcfFoundRows', GetSetProp(lConn, 'ClientFlags'));
  lConn.Open;
  AssertEquals('With mcfFoundRows matched rows count', 1, UpdateUnchanged);
end;


{ TTestTSQLScript }

procedure TTestTSQLScript.TestExecuteScript;
var Ascript : TSQLScript;
begin
  Ascript := TSQLScript.Create(nil);
  try
    with Ascript do
      begin
      DataBase := SQLDBConnector.Connection;
      Transaction := SQLDBConnector.Transaction;
      Script.Clear;
      Script.Append('create table FPDEV_A (id int);');
      Script.Append('create table FPDEV_B (id int);');
      ExecuteScript;
      // Firebird/Interbase need a commit after a DDL statement. Not necessary for the other connections
      SQLDBConnector.CommitDDL;
      end;
  finally
    AScript.Free;
    SQLDBConnector.ExecuteDirect('drop table FPDEV_A');
    SQLDBConnector.ExecuteDirect('drop table FPDEV_B');
    // Firebird/Interbase need a commit after a DDL statement. Not necessary for the other connections
    SQLDBConnector.CommitDDL;
  end;
end;

procedure TTestTSQLScript.TestScriptColon;
// Bug 25334: TSQLScript incorrectly treats : in scripts as sqldb query parameter markers
// Firebird-only test; can be extended for other dbs that use : in SQL
var
  Ascript : TSQLScript;
begin
  if not(SQLConnType in [interbase]) then Ignore(STestNotApplicable);
  Ascript := TSQLScript.Create(nil);
  try
    with Ascript do
      begin
      DataBase := SQLDBConnector.Connection;
      Transaction := SQLDBConnector.Transaction;
      Script.Clear;
      UseSetTerm := true;
      // Example procedure that selects table names
      Script.Append(
        'SET TERM ^ ; '+LineEnding+
        'CREATE PROCEDURE FPDEV_TESTCOLON '+LineEnding+
        'RETURNS (tblname VARCHAR(31)) '+LineEnding+
        'AS '+LineEnding+
        'begin '+LineEnding+
        '/*  Show tables. Note statement uses colon */ '+LineEnding+
        'FOR '+LineEnding+
        '  SELECT RDB$RELATION_NAME  '+LineEnding+
        '    FROM RDB$RELATIONS '+LineEnding+
        '    ORDER BY RDB$RELATION_NAME '+LineEnding+
        '    INTO :tblname '+LineEnding+
        'DO  '+LineEnding+
        '  SUSPEND; '+LineEnding+
        'end^ '+LineEnding+
        'SET TERM ; ^'
        );
      ExecuteScript;
      // Firebird/Interbase need a commit after a DDL statement. Not necessary for the other connections
      SQLDBConnector.CommitDDL;
      end;
  finally
    AScript.Free;
    SQLDBConnector.ExecuteDirect('DROP PROCEDURE FPDEV_TESTCOLON');
    // Firebird/Interbase need a commit after a DDL statement. Not necessary for the other connections
    SQLDBConnector.CommitDDL;
  end;
end;

procedure TTestTSQLScript.TestUseCommit;
// E.g. Firebird needs explicit COMMIT sometimes, e.g. if mixing DDL and DML
// statements in a script.
// Probably same as bug 17829 Error executing SQL script
const
  TestValue='Some text';
var
  Ascript : TSQLScript;
  CheckQuery : TSQLQuery;
begin
  Ascript := TSQLScript.Create(nil);
  try
    with Ascript do
      begin
      DataBase := SQLDBConnector.Connection;
      Transaction := SQLDBConnector.Transaction;
      Script.Clear;
      UseCommit:=true;
      // Example procedure that selects table names
      Script.Append('CREATE TABLE fpdev_scriptusecommit (logmessage VARCHAR(255));');
      Script.Append('COMMIT;'); //needed for table to show up
      Script.Append('INSERT INTO fpdev_scriptusecommit (logmessage) VALUES('''+TestValue+''');');
      Script.Append('COMMIT;');
      ExecuteScript;
      // This line should not run, as the commit above should have taken care of it:
      //SQLDBConnector.CommitDDL;
      // Test whether second line of script executed, just to be sure
      CheckQuery:=SQLDBConnector.Query;
      CheckQuery.SQL.Text:='SELECT logmessage FROM fpdev_scriptusecommit ';
      CheckQuery.Open;
      CheckEquals(TestValue, CheckQuery.Fields[0].AsString, 'Insert script line should have inserted '+TestValue);
      CheckQuery.Close;
      end;
  finally
    AScript.Free;
    SQLDBConnector.ExecuteDirect('DROP TABLE fpdev_scriptusecommit');
    SQLDBConnector.Transaction.Commit;
  end;
end;

{ TSQLDBTestCase }

function TSQLDBTestCase.GetSQLDBConnector: TSQLDBConnector;
begin
  Result := DBConnector as TSQLDBConnector;
end;

procedure TSQLDBTestCase.SetUp;
begin
  inherited SetUp;
  InitialiseDBConnector;
  DBConnector.StartTest(TestName);
end;

procedure TSQLDBTestCase.TearDown;
begin
  DBConnector.StopTest(TestName);
  if assigned(DBConnector) then
    with SQLDBConnector do
      if Assigned(Transaction) and Transaction.Active and not (stoUseImplicit in Transaction.Options) then
        Transaction.Rollback;
  FreeDBConnector;
  inherited TearDown;
end;


initialization
  if uppercase(dbconnectorname)='SQL' then
  begin
    RegisterTest(TTestTSQLQuery);
    RegisterTest(TTestTSQLConnection);
    RegisterTest(TTestTSQLScript);
  end;
end.
