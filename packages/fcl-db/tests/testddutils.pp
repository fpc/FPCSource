{
  Data dictionary test helpers: fixture scripts, scratch databases and
  dictionary comparison, plus the fixture tests registered under DataDict.
}
unit TestDDUtils;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, db, sqldb, toolsunit, sqldbtoolsunit,
  fpdatadict, fpdddiff;

type
  EDDTestError = class(Exception);

  { TDDFixtureScript }

  // Script runner that commits after every statement and can skip failing statements.
  TDDFixtureScript = class(TSQLScript)
  private
    FIgnoreErrors: Boolean;
    FErrors: TStrings;
    procedure DoException(aSender: TObject; aStatement: TStrings; aException: Exception; var aContinue: Boolean);
  protected
    procedure ExecuteCommit(CommitRetaining: boolean=true); override;
  public
    // Create a script with AutoCommit and SET TERM support.
    constructor Create(aOwner: TComponent); override;
    // Free the error list.
    destructor Destroy; override;
    // Statements that failed while IgnoreErrors was set, with their error messages.
    property Errors: TStrings read FErrors;
    // When set, a failing statement is rolled back and the script continues.
    property IgnoreErrors: Boolean read FIgnoreErrors write FIgnoreErrors;
  end;

  { TDDDiffCollector }

  // Differ that records every difference as a line of text.
  TDDDiffCollector = class(TCustomDDDiffer)
  private
    FDifferences: TStrings;
    procedure AddDifference(aDiffType: TDifferenceType; const aKind, aSource, aTarget: string);
  protected
    procedure DomainDifference(DiffType: TDifferenceType; SourceDomain, TargetDomain: TDDDomainDef); override;
    procedure SequenceDifference(DiffType: TDifferenceType; SourceSequence, TargetSequence: TDDSequenceDef); override;
    procedure TableDifference(DiffType: TDifferenceType; SourceTable, TargetTable: TDDTableDef); override;
    procedure IndexDifference(DiffType: TDifferenceType; SourceIndex, TargetIndex: TDDIndexDef); override;
    procedure FieldDifference(DiffType: TDifferenceType; SourceField, TargetField: TDDFieldDef); override;
  public
    // Create the differ with an empty difference list.
    constructor Create;
    // Free the difference list.
    destructor Destroy; override;
    // Compare tables, fields, indexes, domains and sequences and fill Differences.
    procedure CompareAll;
    // One line per difference found by the last comparison.
    property Differences: TStrings read FDifferences;
  end;

  { TDDScratchDatabase }

  // Empty database, schema or user next to the test database, with its own connection.
  TDDScratchDatabase = class
  private
    FTemplate: TSQLConnection;
    FServerType: TSQLServerType;
    FScratchName: string;
    FConnection: TSQLConnection;
    FTransaction: TSQLTransaction;
    FOraclePassword: string;
    FCreated: Boolean;
    function NewConnection: TSQLConnection;
    procedure ExecuteOnTemplate(const aSQL: string; aImplicit: Boolean = False);
  public
    // Prepare a scratch area for the server of aTemplate; nothing is created yet.
    constructor Create(aTemplate: TSQLConnection; aServerType: TSQLServerType; const aScratchName: string = 'dd_scratch');
    // Drop the scratch area if it was created and free the connection.
    destructor Destroy; override;
    // Drop a leftover scratch area, create a new one and connect to it.
    procedure CreateScratch;
    // Disconnect and remove the scratch area.
    procedure DropScratch;
    // Connection to the scratch area, valid after CreateScratch.
    property Connection: TSQLConnection read FConnection;
    // Transaction of Connection.
    property Transaction: TSQLTransaction read FTransaction;
    // Database, file, schema or user name of the scratch area.
    property ScratchName: string read FScratchName;
    // True between CreateScratch and DropScratch.
    property Created: Boolean read FCreated;
  end;

  { TTestDDFixture }

  // Runs the fixture script of the current server and checks the scratch database helper.
  TTestDDFixture = class(TTestCase)
  private
    function Connector: TSQLDBConnector;
    procedure CheckFixtureAvailable;
  published
    procedure TestFixtureTwice;
    procedure TestFixtureData;
    procedure TestScratchDatabase;
  end;

// Directory with the datadict fixture files, including the trailing path delimiter.
function DDFixtureDir: string;
// Fixture base name for a server type, e.g. 'firebird'; empty when there is no fixture.
function DDFixtureName(aServerType: TSQLServerType): string;
// Full file name of the create (aDrop=False) or drop (aDrop=True) fixture script.
function DDFixtureFileName(aServerType: TSQLServerType; aDrop: Boolean = False): string;
// Qualified name of the fixture audit table, which lives in the second schema where there is one.
function DDAuditLogTable(aServerType: TSQLServerType): string;
// Run a script file on a connection; with aIgnoreErrors failing statements are skipped and counted in the result.
function RunDDScriptFile(aConnection: TSQLConnection; aTransaction: TSQLTransaction; aServerType: TSQLServerType;
  const aFileName: string; aIgnoreErrors: Boolean = False): Integer;
// Run the drop script of the fixture, ignoring errors.
procedure DropDDFixture(aConnection: TSQLConnection; aTransaction: TSQLTransaction; aServerType: TSQLServerType);
// Run the drop script and then the create script of the fixture.
procedure LoadDDFixture(aConnection: TSQLConnection; aTransaction: TSQLTransaction; aServerType: TSQLServerType);
// Fail with a list of differences when the two dictionaries differ.
procedure AssertDictionariesEqual(const aMsg: string; aExpected, aActual: TFPDataDictionary);

implementation

const
  SFixtureDir = 'datadict';
  DiffTypeNames: array[TDifferenceType] of string = ('missing', 'different', 'surplus');


// Name of a collection item or an empty string for nil.
function ItemName(aItem: TCollectionItem): string;

begin
  if aItem = nil then
    Result := ''
  else
    Result := aItem.DisplayName;
end;


function DDFixtureDir: string;

var
  lCandidates: array[0..2] of string;
  lDir: string;
  lIndex: Integer;

begin
  lCandidates[0] := IncludeTrailingPathDelimiter(GetCurrentDir) + SFixtureDir;
  lCandidates[1] := ExtractFilePath(ExpandFileName(ParamStr(0))) + SFixtureDir;
  lCandidates[2] := IncludeTrailingPathDelimiter(GetCurrentDir) + 'tests' + PathDelim + SFixtureDir;
  for lIndex := Low(lCandidates) to High(lCandidates) do
    begin
    lDir := IncludeTrailingPathDelimiter(lCandidates[lIndex]);
    if FileExists(lDir + 'README.txt') then
      Exit(lDir);
    end;
  raise EDDTestError.Create('Cannot locate the datadict fixture directory');
end;


function DDFixtureName(aServerType: TSQLServerType): string;

begin
  case aServerType of
    ssFirebird: Result := 'firebird';
    ssPostgreSQL: Result := 'postgresql';
    ssSQLite: Result := 'sqlite';
    ssMySQL: Result := 'mysql';
    ssMSSQL: Result := 'mssql';
    ssOracle: Result := 'oracle';
  else
    Result := '';
  end;
end;


function DDFixtureFileName(aServerType: TSQLServerType; aDrop: Boolean): string;

var
  lName: string;

begin
  lName := DDFixtureName(aServerType);
  if lName = '' then
    raise EDDTestError.Create('No datadict fixture for this server type');
  Result := DDFixtureDir + 'fixture-' + lName;
  if aDrop then
    Result := Result + '-drop';
  Result := Result + '.sql';
end;


function DDAuditLogTable(aServerType: TSQLServerType): string;

begin
  if aServerType in [ssPostgreSQL, ssMySQL, ssMSSQL] then
    Result := 'dd_extra.dd_audit_log'
  else
    Result := 'dd_audit_log';
end;


function RunDDScriptFile(aConnection: TSQLConnection; aTransaction: TSQLTransaction; aServerType: TSQLServerType;
  const aFileName: string; aIgnoreErrors: Boolean): Integer;

var
  lScript: TDDFixtureScript;

begin
  lScript := TDDFixtureScript.Create(nil);
  try
    lScript.DataBase := aConnection;
    lScript.Transaction := aTransaction;
    lScript.IgnoreErrors := aIgnoreErrors;
    lScript.UseDollarString := (aServerType = ssPostgreSQL);
    lScript.Script.LoadFromFile(aFileName);
    if not aTransaction.Active then
      aTransaction.StartTransaction;
    lScript.Execute;
    if aTransaction.Active then
      aTransaction.Commit;
    Result := lScript.Errors.Count;
  finally
    lScript.Free;
  end;
end;


procedure DropDDFixture(aConnection: TSQLConnection; aTransaction: TSQLTransaction; aServerType: TSQLServerType);

begin
  RunDDScriptFile(aConnection, aTransaction, aServerType, DDFixtureFileName(aServerType, True), True);
end;


procedure LoadDDFixture(aConnection: TSQLConnection; aTransaction: TSQLTransaction; aServerType: TSQLServerType);

begin
  DropDDFixture(aConnection, aTransaction, aServerType);
  RunDDScriptFile(aConnection, aTransaction, aServerType, DDFixtureFileName(aServerType, False), False);
end;


procedure AssertDictionariesEqual(const aMsg: string; aExpected, aActual: TFPDataDictionary);

var
  lDiffer: TDDDiffCollector;

begin
  lDiffer := TDDDiffCollector.Create;
  try
    lDiffer.SourceDD := aExpected;
    lDiffer.TargetDD := aActual;
    lDiffer.CompareAll;
    if lDiffer.Differences.Count > 0 then
      TAssert.Fail(aMsg + ': dictionaries differ:' + LineEnding + lDiffer.Differences.Text);
  finally
    lDiffer.Free;
  end;
end;


{ TDDFixtureScript }

constructor TDDFixtureScript.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FErrors := TStringList.Create;
  AutoCommit := True;
  CommentsInSQL := False;
  UseSetTerm := True;
  OnException := @DoException;
end;


destructor TDDFixtureScript.Destroy;

begin
  FreeAndNil(FErrors);
  inherited Destroy;
end;


procedure TDDFixtureScript.ExecuteCommit(CommitRetaining: boolean);

begin
  inherited ExecuteCommit(False);
end;


procedure TDDFixtureScript.DoException(aSender: TObject; aStatement: TStrings; aException: Exception; var aContinue: Boolean);

begin
  aContinue := FIgnoreErrors;
  if not aContinue then
    aException.Message := aException.Message + LineEnding + 'Statement: ' + Trim(aStatement.Text)
  else
    begin
    FErrors.Add(Trim(aStatement.Text) + ': ' + aException.Message);
    if Transaction.Active then
      TSQLTransaction(Transaction).Rollback;
    TSQLTransaction(Transaction).StartTransaction;
    end;
end;


{ TDDDiffCollector }

constructor TDDDiffCollector.Create;

begin
  inherited Create;
  FDifferences := TStringList.Create;
end;


destructor TDDDiffCollector.Destroy;

begin
  FreeAndNil(FDifferences);
  inherited Destroy;
end;


procedure TDDDiffCollector.CompareAll;

begin
  FDifferences.Clear;
  Compare(diffAll);
  CompareDomains(diffAll);
  CompareSequences(diffAll);
end;


procedure TDDDiffCollector.AddDifference(aDiffType: TDifferenceType; const aKind, aSource, aTarget: string);

begin
  FDifferences.Add(Format('%s %s: expected "%s", actual "%s"', [aKind, DiffTypeNames[aDiffType], aSource, aTarget]));
end;


procedure TDDDiffCollector.DomainDifference(DiffType: TDifferenceType; SourceDomain, TargetDomain: TDDDomainDef);

begin
  AddDifference(DiffType, 'Domain', ItemName(SourceDomain), ItemName(TargetDomain));
end;


procedure TDDDiffCollector.SequenceDifference(DiffType: TDifferenceType; SourceSequence, TargetSequence: TDDSequenceDef);

begin
  AddDifference(DiffType, 'Sequence', ItemName(SourceSequence), ItemName(TargetSequence));
end;


procedure TDDDiffCollector.TableDifference(DiffType: TDifferenceType; SourceTable, TargetTable: TDDTableDef);

begin
  AddDifference(DiffType, 'Table', ItemName(SourceTable), ItemName(TargetTable));
end;


procedure TDDDiffCollector.IndexDifference(DiffType: TDifferenceType; SourceIndex, TargetIndex: TDDIndexDef);

begin
  AddDifference(DiffType, 'Index', ItemName(SourceIndex), ItemName(TargetIndex));
end;


procedure TDDDiffCollector.FieldDifference(DiffType: TDifferenceType; SourceField, TargetField: TDDFieldDef);

var
  lTable: string;

begin
  lTable := '';
  if Assigned(SourceField) then
    lTable := (SourceField.Collection as TDDFieldDefs).TableName + '.'
  else if Assigned(TargetField) then
    lTable := (TargetField.Collection as TDDFieldDefs).TableName + '.';
  AddDifference(DiffType, 'Field ' + lTable, ItemName(SourceField), ItemName(TargetField));
end;


{ TDDScratchDatabase }

constructor TDDScratchDatabase.Create(aTemplate: TSQLConnection; aServerType: TSQLServerType; const aScratchName: string);

begin
  inherited Create;
  FTemplate := aTemplate;
  FServerType := aServerType;
  FScratchName := aScratchName;
  if FServerType in [ssFirebird, ssInterbase, ssSQLite] then
    FScratchName := ExtractFilePath(FTemplate.DatabaseName) + FScratchName
      + ExtractFileExt(FTemplate.DatabaseName);
end;


destructor TDDScratchDatabase.Destroy;

begin
  if FCreated then
    DropScratch;
  FreeAndNil(FConnection);
  FreeAndNil(FTransaction);
  inherited Destroy;
end;


function TDDScratchDatabase.NewConnection: TSQLConnection;

begin
  Result := TSQLConnectionClass(FTemplate.ClassType).Create(nil);
  Result.HostName := FTemplate.HostName;
  Result.UserName := FTemplate.UserName;
  Result.Password := FTemplate.Password;
  Result.CharSet := FTemplate.CharSet;
  Result.Params.Assign(FTemplate.Params);
  Result.DatabaseName := FScratchName;
end;


procedure TDDScratchDatabase.ExecuteOnTemplate(const aSQL: string; aImplicit: Boolean);

var
  lTrans: TSQLTransaction;

begin
  lTrans := TSQLTransaction.Create(nil);
  try
    lTrans.DataBase := FTemplate;
    if aImplicit then
      lTrans.Options := [stoUseImplicit];
    lTrans.StartTransaction;
    FTemplate.ExecuteDirect(aSQL, lTrans);
    lTrans.Commit;
  finally
    lTrans.Free;
  end;
end;


procedure TDDScratchDatabase.CreateScratch;

begin
  if FCreated then
    DropScratch;
  FreeAndNil(FConnection);
  FreeAndNil(FTransaction);
  FConnection := NewConnection;
  FTransaction := TSQLTransaction.Create(nil);
  FTransaction.DataBase := FConnection;
  FConnection.Transaction := FTransaction;
  case FServerType of
    ssSQLite:
      if FileExists(FScratchName) then
        DeleteFile(FScratchName);
    ssOracle:
      begin
      try
        ExecuteOnTemplate('DROP USER ' + FScratchName + ' CASCADE');
      except
        on E: EDatabaseError do ;
      end;
      FOraclePassword := 'Dd' + IntToStr(100000 + Random(800000)) + 'x';
      ExecuteOnTemplate('CREATE USER ' + FScratchName + ' IDENTIFIED BY "' + FOraclePassword
        + '" QUOTA UNLIMITED ON USERS');
      ExecuteOnTemplate('GRANT CREATE SESSION, CREATE TABLE, CREATE VIEW, CREATE SEQUENCE, CREATE PROCEDURE,'
        + ' CREATE TRIGGER, CREATE TYPE, CREATE SYNONYM TO ' + FScratchName);
      FConnection.UserName := FScratchName;
      FConnection.Password := FOraclePassword;
      FConnection.DatabaseName := FTemplate.DatabaseName;
      end;
    ssPostgreSQL:
      begin
      ExecuteOnTemplate('DROP DATABASE IF EXISTS ' + FScratchName, True);
      ExecuteOnTemplate('CREATE DATABASE ' + FScratchName, True);
      end;
  else
    try
      FConnection.DropDB;
    except
      on E: EDatabaseError do ;
    end;
    FConnection.CreateDB;
  end;
  FConnection.Open;
  FCreated := True;
end;


procedure TDDScratchDatabase.DropScratch;

begin
  if not FCreated then
    Exit;
  FCreated := False;
  if FTransaction.Active then
    FTransaction.Rollback;
  FConnection.Close;
  case FServerType of
    ssSQLite:
      DeleteFile(FScratchName);
    ssOracle:
      ExecuteOnTemplate('DROP USER ' + FScratchName + ' CASCADE');
    ssPostgreSQL:
      ExecuteOnTemplate('DROP DATABASE ' + FScratchName, True);
  else
    FConnection.DropDB;
  end;
end;


{ TTestDDFixture }

function TTestDDFixture.Connector: TSQLDBConnector;

begin
  Result := DBConnector as TSQLDBConnector;
end;


procedure TTestDDFixture.CheckFixtureAvailable;

begin
  if DDFixtureName(SQLServerType) = '' then
    Ignore('There is no datadict fixture for this server type');
end;


procedure TTestDDFixture.TestFixtureTwice;

begin
  CheckFixtureAvailable;
  with Connector do
    begin
    LoadDDFixture(Connection, Transaction, SQLServerType);
    LoadDDFixture(Connection, Transaction, SQLServerType);
    DropDDFixture(Connection, Transaction, SQLServerType);
    end;
end;


procedure TTestDDFixture.TestFixtureData;

var
  lQuery: TSQLQuery;

begin
  CheckFixtureAvailable;
  with Connector do
    begin
    LoadDDFixture(Connection, Transaction, SQLServerType);
    try
      lQuery := TSQLQuery.Create(nil);
      try
        lQuery.DataBase := Connection;
        lQuery.Transaction := Transaction;
        lQuery.SQL.Text := 'SELECT CAST(total AS DECIMAL(15,2)) FROM dd_v_customer_total WHERE code = ''ACME''';
        lQuery.Open;
        AssertFalse('Sample customer is in the view on a view', lQuery.EOF);
        AssertEquals('Total of the sample order lines', 46.5, lQuery.Fields[0].AsFloat, 0.001);
        lQuery.Close;
        lQuery.SQL.Text := 'SELECT COUNT(*) FROM ' + DDAuditLogTable(SQLServerType);
        lQuery.Open;
        AssertEquals('Audit trigger wrote one row per sample order line', 2, lQuery.Fields[0].AsInteger);
        lQuery.Close;
      finally
        lQuery.Free;
      end;
      if Transaction.Active then
        Transaction.Commit;
    finally
      DropDDFixture(Connection, Transaction, SQLServerType);
    end;
    end;
end;


procedure TTestDDFixture.TestScratchDatabase;

var
  lScratch: TDDScratchDatabase;

begin
  CheckFixtureAvailable;
  lScratch := TDDScratchDatabase.Create(Connector.Connection, SQLServerType);
  try
    lScratch.CreateScratch;
    AssertTrue('Scratch database is connected', lScratch.Connection.Connected);
    lScratch.Transaction.StartTransaction;
    lScratch.Connection.ExecuteDirect('CREATE TABLE dd_scratch_t (id INTEGER NOT NULL PRIMARY KEY)', lScratch.Transaction);
    lScratch.Transaction.Commit;
    lScratch.DropScratch;
    AssertFalse('Scratch database is dropped', lScratch.Created);
  finally
    lScratch.Free;
  end;
end;


initialization
  if UpperCase(dbconnectorname) = 'SQL' then
    RegisterTest('DataDict', TTestDDFixture);
end.
