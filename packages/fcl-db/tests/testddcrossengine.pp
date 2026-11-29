{
  Data dictionary cross-engine tests: scripts for every registered dialect from
  the reference dictionary of each server, and a live run of the fixture of the
  current server on the server named by [datadict] CrossTarget in database.ini.
}
unit TestDDCrossEngine;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, IniFiles, fpcunit, testregistry, db, sqldb, toolsunit, sqldbtoolsunit,
  fpdatadict, fpddsqldb, fpddscript, fpddtranslate, fpddfb, fpddpq, fpddsqlite3, fpddmssql,
  fpddmysqlbase, fpddoracle, testddutils;

type

  { TTestDDCrossEngineScripts }

  // Scripts for every registered dialect from the reference dictionary of every server type.
  TTestDDCrossEngineScripts = class(TTestCase)
  private
    procedure CheckScripts(aServerType: TSQLServerType);
  published
    procedure TestFromFirebird;
    procedure TestFromPostgreSQL;
    procedure TestFromSQLite;
    procedure TestFromMySQL;
    procedure TestFromMSSQL;
    procedure TestFromOracle;
  end;

  { TTestDDCrossEngineLive }

  // Fixture of the current server recreated on the CrossTarget server and imported back.
  TTestDDCrossEngineLive = class(TTestCase)
  private
    FIssues: TDDTranslateIssues;
    FEquivalence: TDDTypeEquivalence;
    function Connector: TSQLDBConnector;
    procedure DoCompareValue(aSender: TObject; const aPath, aPropName: string; aExpected, aActual: TObject;
      const aExpectedValue, aActualValue: string; var aEqual: Boolean);
    procedure DoIgnoreItem(aSender: TObject; const aPath: string; aItem: TCollectionItem; aMissing: Boolean;
      var aIgnore: Boolean);
  published
    procedure TestCrossTarget;
  end;

// Dialect name of the data dictionary for a server type, empty if there is none.
function DDServerDialect(aServerType: TSQLServerType): string;

implementation

uses
  ibconnection, pqconnection, sqlite3conn, mssqlconn;


function DDServerDialect(aServerType: TSQLServerType): string;

begin
  case aServerType of
    ssFirebird, ssInterbase: Result := 'Firebird';
    ssPostgreSQL: Result := 'PostgreSQL';
    ssSQLite: Result := 'SQLite';
    ssMySQL: Result := 'MySQL';
    ssMSSQL: Result := 'MSSQL';
    ssOracle: Result := 'Oracle';
  else
    Result := '';
  end;
end;


// Data dictionary engine importing from a server type, nil if there is none.
function CreateDDEngine(aServerType: TSQLServerType): TSQLDBDDEngine;

begin
  case aServerType of
    ssFirebird, ssInterbase: Result := TSQLDBFBDDEngine.Create(nil);
    ssPostgreSQL: Result := TSQLDBPostGreSQLDDEngine.Create(nil);
    ssSQLite: Result := TSQLDBSQLite3DDEngine.Create(nil);
    ssMSSQL: Result := TSQLDBMSSQLDDEngine.Create(nil);
  else
    Result := nil;
  end;
end;


// Version of the server an engine is attached to, empty if the engine cannot tell.
function ServerVersion(aEngine: TSQLDBDDEngine): string;

begin
  if aEngine is TSQLDBFBDDEngine then
    Result := TSQLDBFBDDEngine(aEngine).ServerVersion
  else if aEngine is TSQLDBPostGreSQLDDEngine then
    Result := TSQLDBPostGreSQLDDEngine(aEngine).ServerVersion
  else if aEngine is TSQLDBMSSQLDDEngine then
    Result := TSQLDBMSSQLDDEngine(aEngine).ServerVersion
  else
    Result := '';
end;


// True if the item belongs to the fixture: its name starts with dd_.
function IsFixtureItem(aItem: TCollectionItem): Boolean;

var
  lName: string;

begin
  if aItem is TDDGrantDef then
    lName := TDDGrantDef(aItem).ObjectName
  else if aItem is TDDObjectDef then
    lName := TDDObjectDef(aItem).ObjectName
  else if aItem is TDDTableDef then
    lName := TDDTableDef(aItem).TableName
  else if aItem is TDDSequenceDef then
    lName := TDDSequenceDef(aItem).SequenceName
  else if aItem is TDDDomainDef then
    lName := TDDDomainDef(aItem).DomainName
  else
    Exit(True);
  lName := Copy(lName, LastDelimiter('.', lName) + 1, Length(lName));
  Result := SameText(Copy(lName, 1, 3), 'dd_');
end;


// Remove the objects of other tests sharing the database.
procedure KeepFixtureObjects(aDD: TFPDataDictionary);

  procedure Prune(aCollection: TCollection);

  var
    lIndex: Integer;

  begin
    for lIndex := aCollection.Count - 1 downto 0 do
      if not IsFixtureItem(aCollection.Items[lIndex]) then
        aCollection.Items[lIndex].Free;
  end;

begin
  Prune(aDD.Tables);
  Prune(aDD.Sequences);
  Prune(aDD.Domains);
  Prune(aDD.UserTypes);
  Prune(aDD.Views);
  Prune(aDD.Procedures);
  Prune(aDD.Triggers);
  Prune(aDD.Exceptions);
  Prune(aDD.Roles);
  Prune(aDD.Grants);
end;


// Statement text without comments, in uppercase.
function StatementCode(const aSQL: string): string;

var
  lPos, lEnd: Integer;

begin
  Result := aSQL;
  lPos := Pos('/*', Result);
  while lPos > 0 do
    begin
    lEnd := Pos('*/', Result, lPos + 2);
    if lEnd = 0 then
      lEnd := Length(Result);
    Delete(Result, lPos, lEnd - lPos + 2);
    lPos := Pos('/*', Result);
    end;
  Result := UpperCase(Result);
end;


{ TTestDDCrossEngineScripts }

procedure TTestDDCrossEngineScripts.CheckScripts(aServerType: TSQLServerType);

var
  lDialects, lStatements, lScript, lErrors: TStringList;
  lSource, lTranslated: TFPDataDictionary;
  lTranslator: TDDDictionaryTranslator;
  lBuilder: TDDScriptBuilder;
  lSourceDialect, lTarget, lCode, lPair: string;
  lDialect, lIndex, lStatement: Integer;
  lFound: Boolean;

  procedure Check(aCondition: Boolean; const aMessage: string);

  begin
    if not aCondition then
      lErrors.Add(lPair + ': ' + aMessage);
  end;

begin
  lSourceDialect := DDServerDialect(aServerType);
  lDialects := TStringList.Create;
  lStatements := TStringList.Create;
  lScript := TStringList.Create;
  lErrors := TStringList.Create;
  lSource := TFPDataDictionary.Create;
  lTranslated := TFPDataDictionary.Create;
  lTranslator := TDDDictionaryTranslator.Create(nil);
  lBuilder := TDDScriptBuilder.Create(nil);
  try
    BuildDDReference(lSource, aServerType);
    lSource.SourceDialect := lSourceDialect;
    GetSQLDialectList(lDialects);
    for lTarget in ['ANSI', 'Firebird', 'PostgreSQL', 'SQLite', 'MySQL', 'MSSQL', 'Oracle'] do
      AssertTrue('Dialect ' + lTarget + ' is registered', lDialects.IndexOf(lTarget) >= 0);
    for lDialect := 0 to lDialects.Count - 1 do
      begin
      lTarget := lDialects[lDialect];
      if SameText(lTarget, lSourceDialect) then
        Continue;
      lPair := lSourceDialect + ' -> ' + lTarget;
      lTranslator.TargetDialect := lTarget;
      try
        lTranslator.Translate(lSource, lTranslated);
        lBuilder.Dictionary := lTranslated;
        lBuilder.Engine := lTranslator.Engine;
        lBuilder.CreateStatements(lStatements);
        lBuilder.CreateScript(lScript);
      except
        on E: Exception do
          begin
          lErrors.Add(lPair + ': ' + E.ClassName + ': ' + E.Message);
          Continue;
          end;
      end;
      for lIndex := 0 to lTranslated.Tables.Count - 1 do
        begin
        lFound := False;
        for lStatement := 0 to lStatements.Count - 1 do
          if (lStatements.Objects[lStatement] = lTranslated.Tables[lIndex])
             and (Pos('CREATE', UpperCase(lStatements[lStatement])) = 1) then
            lFound := True;
        Check(lFound, 'no CREATE TABLE for ' + lTranslated.Tables[lIndex].TableName);
        end;
      for lStatement := 0 to lStatements.Count - 1 do
        begin
        lCode := StatementCode(lStatements[lStatement]);
        Check(Trim(lCode) <> '', 'empty statement');
        if not SameText(lTarget, 'PostgreSQL') then
          Check(Pos('::', lCode) = 0, 'PostgreSQL cast in ' + lStatements[lStatement]);
        if not SameText(lTarget, 'Firebird') then
          begin
          Check(Pos('COMPUTED BY', lCode) = 0, 'COMPUTED BY in ' + lStatements[lStatement]);
          Check(Pos('GEN_ID', lCode) = 0, 'GEN_ID in ' + lStatements[lStatement]);
          Check(Pos('UNICODE_CI', lCode) = 0, 'Firebird collation in ' + lStatements[lStatement]);
          Check(Pos('BLOB SUB_TYPE', lCode) = 0, 'Firebird blob in ' + lStatements[lStatement]);
          end;
        if not SameText(lTarget, 'MSSQL') then
          Check(Pos('GETDATE', lCode) = 0, 'GETDATE in ' + lStatements[lStatement]);
        if not SameText(lTarget, 'Oracle') then
          Check(Pos('SYSDATE', lCode) = 0, 'SYSDATE in ' + lStatements[lStatement]);
        if SameText(lTarget, 'PostgreSQL') or SameText(lTarget, 'SQLite') then
          Check(Pos('CHARACTER SET', lCode) = 0, 'character set in ' + lStatements[lStatement]);
        Check(Pos('CREATE EXCEPTION', lCode) = 0, 'exception in ' + lStatements[lStatement]);
        end;
      for lIndex := 0 to lTranslated.Procedures.Count - 1 do
        with lTranslated.Procedures[lIndex] do
          if not SameText(SourceDialect, lTarget) then
            begin
            Check(lTranslator.Issues.IsUntranslated(otProcedureDef, ProcedureName),
              'procedure ' + ProcedureName + ' is not reported');
            Check(Pos('WARNING: ', lScript.Text) > 0, 'procedure ' + ProcedureName + ' is not in a comment block');
            end;
      for lIndex := 0 to lTranslated.Triggers.Count - 1 do
        with lTranslated.Triggers[lIndex] do
          if not SameText(SourceDialect, lTarget) then
            Check(Pos('WARNING: trigger ' + TriggerName, lScript.Text) > 0,
              'trigger ' + TriggerName + ' is not in a comment block');
      Check(lTranslated.Exceptions.Count = 0, 'exceptions left');
      end;
    if lErrors.Count > 0 then
      Fail('Scripts from ' + lSourceDialect + ':' + LineEnding + lErrors.Text);
  finally
    lBuilder.Free;
    lTranslator.Free;
    lTranslated.Free;
    lSource.Free;
    lErrors.Free;
    lScript.Free;
    lStatements.Free;
    lDialects.Free;
  end;
end;


procedure TTestDDCrossEngineScripts.TestFromFirebird;

begin
  CheckScripts(ssFirebird);
end;


procedure TTestDDCrossEngineScripts.TestFromPostgreSQL;

begin
  CheckScripts(ssPostgreSQL);
end;


procedure TTestDDCrossEngineScripts.TestFromSQLite;

begin
  CheckScripts(ssSQLite);
end;


procedure TTestDDCrossEngineScripts.TestFromMySQL;

begin
  CheckScripts(ssMySQL);
end;


procedure TTestDDCrossEngineScripts.TestFromMSSQL;

begin
  CheckScripts(ssMSSQL);
end;


procedure TTestDDCrossEngineScripts.TestFromOracle;

begin
  CheckScripts(ssOracle);
end;


{ TTestDDCrossEngineLive }

function TTestDDCrossEngineLive.Connector: TSQLDBConnector;

begin
  Result := TSQLDBConnector(DBConnector);
end;


procedure TTestDDCrossEngineLive.DoCompareValue(aSender: TObject; const aPath, aPropName: string; aExpected,
  aActual: TObject; const aExpectedValue, aActualValue: string; var aEqual: Boolean);

begin
  if not aEqual then
    aEqual := FEquivalence.ValuesEquivalent(aExpected, aActual, aPropName, aExpectedValue, aActualValue);
end;


procedure TTestDDCrossEngineLive.DoIgnoreItem(aSender: TObject; const aPath: string; aItem: TCollectionItem;
  aMissing: Boolean; var aIgnore: Boolean);

begin
  if aIgnore then
    Exit;
  if not aMissing then
    aIgnore := (Pos('].', aPath) = 0) and not IsFixtureItem(aItem)
  else if aItem is TDDProcedureDef then
    aIgnore := FIssues.IsUntranslated(otProcedureDef, TDDProcedureDef(aItem).ProcedureName)
  else if aItem is TDDTriggerDef then
    aIgnore := FIssues.IsUntranslated(otTriggerDef, TDDTriggerDef(aItem).TriggerName);
end;


// Connection class and server type for the connectorparams of a database.ini section.
function TargetConnection(const aParams: string; out aServerType: TSQLServerType): TSQLConnection;

begin
  case LowerCase(aParams) of
    'interbase', 'firebird':
      begin
      Result := TIBConnection.Create(nil);
      aServerType := ssFirebird;
      end;
    'postgresql':
      begin
      Result := TPQConnection.Create(nil);
      aServerType := ssPostgreSQL;
      end;
    'mssql':
      begin
      Result := TMSSQLConnection.Create(nil);
      aServerType := ssMSSQL;
      end;
    'sqlite3':
      begin
      Result := TSQLite3Connection.Create(nil);
      aServerType := ssSQLite;
      end;
  else
    Result := nil;
    aServerType := ssUnknown;
  end;
end;


procedure TTestDDCrossEngineLive.TestCrossTarget;

var
  lIni: TIniFile;
  lSection, lTargetDialect: string;
  lTargetType: TSQLServerType;
  lTemplate: TSQLConnection;
  lScratch: TDDScratchDatabase;
  lEngine, lTargetEngine: TSQLDBDDEngine;
  lSource, lTranslated, lCopy: TFPDataDictionary;
  lTranslator: TDDDictionaryTranslator;
  lBuilder: TDDScriptBuilder;
  lStatements: TStringList;
  lComparer: TDDDictionaryComparer;
  lIndex: Integer;

begin
  lIni := TIniFile.Create(GetCurrentDir + PathDelim + 'database.ini');
  try
    lSection := Trim(lIni.ReadString('datadict', 'CrossTarget', ''));
    if (lSection = '') or SameText(lSection, dbtype) or not lIni.SectionExists(lSection) then
      Ignore('No [datadict] CrossTarget section other than ' + dbtype + ' in database.ini');
    lTemplate := TargetConnection(lIni.ReadString(lSection, 'ConnectorParams', ''), lTargetType);
    if lTemplate = nil then
      Ignore('CrossTarget ' + lSection + ' has no data dictionary engine');
    lTemplate.DatabaseName := lIni.ReadString(lSection, 'Name', '');
    lTemplate.UserName := lIni.ReadString(lSection, 'User', '');
    lTemplate.Password := lIni.ReadString(lSection, 'Password', '');
    lTemplate.HostName := lIni.ReadString(lSection, 'Hostname', '');
    lTemplate.CharSet := lIni.ReadString(lSection, 'CharSet', '');
  finally
    lIni.Free;
  end;
  lEngine := CreateDDEngine(SQLServerType);
  if lEngine = nil then
    begin
    lTemplate.Free;
    Ignore('The current server has no data dictionary engine');
    end;
  lTargetDialect := DDServerDialect(lTargetType);
  lSource := TFPDataDictionary.Create;
  lTranslated := TFPDataDictionary.Create;
  lCopy := TFPDataDictionary.Create;
  lStatements := TStringList.Create;
  lComparer := TDDDictionaryComparer.Create;
  lTranslator := TDDDictionaryTranslator.Create(nil);
  lTargetEngine := CreateDDEngine(lTargetType);
  lScratch := TDDScratchDatabase.Create(lTemplate, lTargetType, 'dd_cross');
  FEquivalence := TDDTypeEquivalence.Create(lTargetDialect, lTargetDialect);
  try
    with Connector do
      LoadDDFixture(Connection, Transaction, SQLServerType);
    try
      lEngine.AttachConnection(Connector.Connection, Connector.Transaction);
      lEngine.ImportDatadict(lSource, DefaultImportOptions, False);
    finally
      with Connector do
        begin
        if Transaction.Active then
          Transaction.Rollback;
        DropDDFixture(Connection, Transaction, SQLServerType);
        end;
    end;
    KeepFixtureObjects(lSource);
    lScratch.CreateScratch;
    lTargetEngine.AttachConnection(lScratch.Connection, lScratch.Transaction);
    lTranslator.TargetDialect := lTargetDialect;
    lTranslator.TargetVersion := ServerVersion(lTargetEngine);
    if lScratch.Transaction.Active then
      lScratch.Transaction.Commit;
    lTranslator.Translate(lSource, lTranslated);
    FIssues := lTranslator.Issues;
    lBuilder := TDDScriptBuilder.Create(nil);
    try
      lBuilder.Dictionary := lTranslated;
      lBuilder.Engine := lTranslator.Engine;
      lBuilder.Options := DefaultScriptOptions - [soRoles, soGrants];
      lBuilder.CreateStatements(lStatements);
    finally
      lBuilder.Free;
    end;
    lScratch.Transaction.StartTransaction;
    for lIndex := 0 to lStatements.Count - 1 do
      try
        lScratch.Connection.ExecuteDirect(lStatements[lIndex], lScratch.Transaction);
        lScratch.Transaction.CommitRetaining;
      except
        on E: Exception do
          Fail(DDServerDialect(SQLServerType) + ' -> ' + lTargetDialect + ': statement ' + IntToStr(lIndex)
            + ' failed: ' + lStatements[lIndex] + LineEnding + E.Message);
      end;
    lScratch.Transaction.Commit;
    lTargetEngine.ImportDatadict(lCopy, DefaultImportOptions, False);
    if lScratch.Transaction.Active then
      lScratch.Transaction.Commit;
    KeepFixtureObjects(lCopy);
    AssertEquals('Tables recreated', 5, lCopy.Tables.Count);
    AssertEquals('Views recreated', 2, lCopy.Views.Count);
    AssertTrue('Procedural objects are reported', lTranslator.Issues.CountOf(tikUntranslated) > 0);
    lComparer.AddImportIgnores(lTargetType);
    lComparer.IgnoreProperties.Add('TDDRoleDef');
    lComparer.IgnoreProperties.Add('TDDGrantDef');
    lComparer.OnCompareValue := @DoCompareValue;
    lComparer.OnIgnoreItem := @DoIgnoreItem;
    AssertDictionariesEqual(DDServerDialect(SQLServerType) + ' fixture recreated on ' + lTargetDialect,
      lTranslated, lCopy, lComparer);
  finally
    FreeAndNil(FEquivalence);
    FIssues := nil;
    lTargetEngine.Free;
    lScratch.Free;
    lTemplate.Free;
    lEngine.Free;
    lTranslator.Free;
    lComparer.Free;
    lStatements.Free;
    lCopy.Free;
    lTranslated.Free;
    lSource.Free;
  end;
end;


initialization
  RegisterTest('DataDict', TTestDDCrossEngineScripts);
  if UpperCase(dbconnectorname) = 'SQL' then
    RegisterTest('DataDict', TTestDDCrossEngineLive);
end.
