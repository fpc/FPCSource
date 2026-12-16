unit utc.opf.datadict;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, typinfo, db, sqldb, sqlite3conn, fpcunit, testregistry,
  fpdatadict, fpddsqldb, fpddsqlite3, fpddpq, fpddfb, fpddoracle, fpddmysqlbase,
  Opf.Types, Opf.Fields, Opf.Schema, Opf.Driver, Opf.Registry, Opf.Relations, Opf.M2M, Opf.Sql, Opf.DDL,
  Opf.DataDict, utc.opf.integration.base;

type

  { TTestDatadictDialect }

  TTestDatadictDialect = class(TTestCase)
  published
    procedure TestDialectNames;
    procedure TestDialectFromName;
    procedure TestCreateSQLEngine;
    procedure TestFirebirdTargetVersion;
    procedure TestCanImport;
    procedure TestCreateImportEngine;
    procedure TestNoImportEngine;
    procedure TestIntrospectNotSupported;
  end;

  { TTestDatadictConversion }

  TTestDatadictConversion = class(TTestCase)
  private
    FDD: TFPDataDictionary;
    FRegistry: TOPRegistry;
    FRelReg: TOPRelationRegistry;
    FM2MReg: TOPManyToManyRegistry;
    FDDL: TOPDDLBuilder;
    function AddField(aTable: TDDTableDef; const aName, aType: String; aRequired: Boolean): TDDFieldDef;
    function MakeSchema: TOPSchemaInfo;
    procedure CheckRegistryRoundTrip(aDialect: TSQLDialect);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestSchemaInfoRoundTrip;
    procedure TestSQLiteSchemaInfoRoundTrip;
    procedure TestColumnTypes;
    procedure TestOracleNumber;
    procedure TestSQLiteDeclaredType;
    procedure TestTypeFromPortableType;
    procedure TestIndexesLeftOut;
    procedure TestPrimaryKey;
    procedure TestSQLiteRowIdPrimaryKey;
    procedure TestSQLiteUniqueConstraints;
    procedure TestForeignKey;
    procedure TestInternalTablesLeftOut;
    procedure TestRegistryTables;
    procedure TestRegistryColumns;
    procedure TestRegistryKeys;
    procedure TestRegistryJunctionTable;
    procedure TestRegistryRoundTripSQLite;
    procedure TestRegistryRoundTripPostgreSQL;
    procedure TestRegistryRoundTripFirebird;
    procedure TestRegistryRoundTripMySQL;
    procedure TestRegistryRoundTripOracle;
  end;

  { TTestDatadictIntrospection }

  TTestDatadictIntrospection = class(TTestIntegration)
  private
    FDialect: TSQLDialect;
    FRegistry: TOPRegistry;
    FRelReg: TOPRelationRegistry;
    FM2MReg: TOPManyToManyRegistry;
    FDDL: TOPDDLBuilder;
    procedure DropModelTables;
    procedure CreateModelTables;
    procedure EndTransaction;
    function ImportDiffs: TOPSchemaDiffArray;
    function DiffText(const aDiffs: TOPSchemaDiffArray): String;
  protected
    procedure SetUpDialect(aHelperClass: TDatabaseSetupHelperClass);
    procedure TearDownDialect;
  published
    procedure TestCreatedSchemaHasNoDifferences;
    procedure TestIntrospectedSchemaHasNoDifferences;
    procedure TestChangedModelDifferences;
    procedure TestMigrateChangedModel;
  end;

  { TTestDatadictIntrospectionSQLite }

  TTestDatadictIntrospectionSQLite = class(TTestDatadictIntrospection)
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  end;

  { TTestDatadictIntrospectionPgSQL }

  TTestDatadictIntrospectionPgSQL = class(TTestDatadictIntrospection)
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  end;

  { TTestDatadictIntrospectionFirebird }

  TTestDatadictIntrospectionFirebird = class(TTestDatadictIntrospection)
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  end;

  { TTestDatadictIntrospectionMySQL }

  TTestDatadictIntrospectionMySQL = class(TTestDatadictIntrospection)
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  end;

  { TTestDatadictIntrospectionOracle }

  TTestDatadictIntrospectionOracle = class(TTestDatadictIntrospection)
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  end;

implementation

type
  TDDACustomer = class(TPersistent);
  TDDAOrder = class(TPersistent);
  TDDATag = class(TPersistent);

const
  ModelTables: array[0..4] of String = ('DDAOrderTag', 'DDAOrder', 'DDAManual', 'DDATag', 'DDACustomer');

{ Helpers }

// Register a persister for aClass with table aTable and an auto-increment key ID
function RegisterModelClass(aRegistry: TOPRegistry; aClass: TClass; const aTable: String): TPersisterDef;

begin
  Result:=aRegistry.RegisterPersister(aClass, nil);
  Result.TableName:=aTable;
  Result.FieldMap.AddField('ID', 'ID', tkInteger, [foInKey, foAutoInc, foRequired]);
end;


// Register the classes, relation and link table of the test model
procedure BuildModel(aRegistry: TOPRegistry; aRelReg: TOPRelationRegistry; aM2MReg: TOPManyToManyRegistry);

var
  lDef: TPersisterDef;
  lIndexes: TOPIndexDefArray;

begin
  lDef:=RegisterModelClass(aRegistry, TDDACustomer, 'DDACustomer');
  lDef.FieldMap.AddField('Name', 'Name', tkAString, [foRequired]).MaxSize:=40;
  lDef.FieldMap.AddField('Email', 'Email', tkAString, [foUnique]).MaxSize:=60;
  lDef.FieldMap.AddField('Active', 'Active', tkBool, []);
  lDef.FieldMap.AddField('Score', 'Score', tkInt64, []);
  with lDef.FieldMap.AddField('Balance', 'Balance', tkFloat, []) do
  begin
    MaxSize:=12;
    MinSize:=3;
  end;
  lDef.FieldMap.AddField('Notes', 'Notes', tkAString, []).MaxSize:=100000;
  lDef:=RegisterModelClass(aRegistry, TDDAOrder, 'DDAOrder');
  lDef.FieldMap.AddField('CustomerID', 'CustomerID', tkInteger, []);
  lDef.FieldMap.AddField('Code', 'Code', tkAString, [foRequired]).MaxSize:=20;
  lDef.FieldMap.AddField('Quantity', 'Quantity', tkInteger, []).MaxSize:=1000;
  lIndexes:=nil;
  SetLength(lIndexes, 1);
  lIndexes[0].IndexName:='DDAOrder_Code';
  lIndexes[0].FieldNames:='Code, CustomerID';
  lDef.Indexes:=lIndexes;
  lDef:=RegisterModelClass(aRegistry, TDDATag, 'DDATag');
  lDef.FieldMap.AddField('Label', 'Label', tkAString, []).MaxSize:=30;
  aRelReg.RegisterRelationship(TDDACustomer, TDDAOrder, 'CustomerID', True);
  aM2MReg.RegisterManyToMany(TDDAOrder, TDDATag, 'DDAOrderTag', 'OrderID', 'TagID', True);
end;


// The names of aNames joined with commas, in upper case
function NameList(const aNames: array of UTF8String): String;

var
  lName: UTF8String;

begin
  Result:='';
  for lName in aNames do
  begin
    if Result<>'' then
      Result:=Result+',';
    Result:=Result+UpperCase(lName);
  end;
end;


// The upper case names of the tables of aSchema, sorted
function TableNames(aSchema: TOPSchemaInfo): String;

var
  lList: TStringList;
  I: Integer;

begin
  lList:=TStringList.Create;
  try
    lList.Sorted:=True;
    for I:=0 to High(aSchema.Tables) do
      lList.Add(UpperCase(aSchema.Tables[I].TableName));
    Result:=lList.CommaText;
  finally
    lList.Free;
  end;
end;


{ TTestDatadictDialect }

procedure TTestDatadictDialect.TestDialectNames;

begin
  AssertEquals('Vanilla', 'ANSI', DatadictDialectName(dVanilla));
  AssertEquals('Firebird 2.5', 'Firebird', DatadictDialectName(dFirebird));
  AssertEquals('Firebird 3', 'Firebird', DatadictDialectName(dFirebird3));
  AssertEquals('PostgreSQL', 'PostgreSQL', DatadictDialectName(dPostGres));
  AssertEquals('SQL Server', 'MSSQL', DatadictDialectName(dSQLServer));
  AssertEquals('MySQL', 'MySQL', DatadictDialectName(dMySQL));
  AssertEquals('Oracle', 'Oracle', DatadictDialectName(dOracle));
  AssertEquals('SQLite', 'SQLite', DatadictDialectName(dSQLite));
end;


procedure TTestDatadictDialect.TestDialectFromName;

begin
  AssertTrue('Firebird 2.5', DialectFromDatadictName('Firebird', '2.5.9')=dFirebird);
  AssertTrue('Firebird 4', DialectFromDatadictName('Firebird', '4.0.5')=dFirebird3);
  AssertTrue('PostgreSQL', DialectFromDatadictName('PostgreSQL', '16.2')=dPostGres);
  AssertTrue('Case insensitive', DialectFromDatadictName('postgresql', '')=dPostGres);
  AssertTrue('MSSQL', DialectFromDatadictName('MSSQL', '')=dSQLServer);
  AssertTrue('MySQL', DialectFromDatadictName('MySQL', '8.0')=dMySQL);
  AssertTrue('Oracle', DialectFromDatadictName('Oracle', '23')=dOracle);
  AssertTrue('SQLite', DialectFromDatadictName('SQLite', '3.45')=dSQLite);
  AssertTrue('ANSI', DialectFromDatadictName('ANSI', '')=dVanilla);
  AssertTrue('Unknown', DialectFromDatadictName('Paradox', '')=dVanilla);
end;


procedure TTestDatadictDialect.TestCreateSQLEngine;

  procedure CheckClass(aDialect: TSQLDialect; aClass: TFPDDSQLEngineClass);

  var
    lEngine: TFPDDSQLEngine;

  begin
    lEngine:=CreateDatadictSQLEngine(aDialect);
    try
      AssertTrue('Engine class of '+aDialect.ToString, lEngine.InheritsFrom(aClass));
      AssertNotNull('Settings of '+aDialect.ToString, DatadictEngineSettings(lEngine));
      AssertTrue('Dialect of the settings', DatadictEngineSettings(lEngine).Dialect=aDialect);
    finally
      lEngine.Free;
    end;
  end;

begin
  CheckClass(dVanilla, TFPDDSQLEngine);
  CheckClass(dFirebird, TFPDDFBSQLEngine);
  CheckClass(dFirebird3, TFPDDFBSQLEngine);
  CheckClass(dPostGres, TFPDDPQSQLEngine);
  CheckClass(dMySQL, TFPDDMySQLSQLEngine);
  CheckClass(dOracle, TFPDDOracleSQLEngine);
  CheckClass(dSQLite, TFPDDSQLiteSQLEngine);
end;


procedure TTestDatadictDialect.TestFirebirdTargetVersion;

var
  lEngine: TFPDDSQLEngine;

begin
  lEngine:=CreateDatadictSQLEngine(dFirebird);
  try
    AssertEquals('Firebird 2.5 target', '2.5', lEngine.TargetVersion);
  finally
    lEngine.Free;
  end;
  lEngine:=CreateDatadictSQLEngine(dFirebird3);
  try
    AssertEquals('Firebird 3 target', '3.0', lEngine.TargetVersion);
  finally
    lEngine.Free;
  end;
  lEngine:=CreateDatadictSQLEngine(dOracle);
  try
    AssertEquals('Oracle 12.1 target', '12.1', lEngine.TargetVersion);
    AssertEquals('Identifiers of Oracle 12.1', 30, lEngine.MaxIdentifierLength);
  finally
    lEngine.Free;
  end;
  lEngine:=CreateDatadictSQLEngine(dPostGres);
  try
    AssertEquals('No target for other dialects', '', lEngine.TargetVersion);
  finally
    lEngine.Free;
  end;
end;


procedure TTestDatadictDialect.TestCanImport;

var
  lDialect: TSQLDialect;

begin
  for lDialect in TSQLDialect do
    AssertEquals('Import of '+lDialect.ToString, lDialect<>dVanilla, DatadictCanImport(lDialect));
end;


procedure TTestDatadictDialect.TestCreateImportEngine;

var
  lConn: TSQLite3Connection;

  procedure CheckEngine(aDialect: TSQLDialect; aClass: TClass);

  var
    lEngine: TSQLDBDDEngine;

  begin
    lEngine:=CreateDatadictImportEngine(aDialect, lConn);
    try
      AssertNotNull('Engine for '+aDialect.ToString, lEngine);
      AssertTrue('Engine class for '+aDialect.ToString, lEngine.InheritsFrom(aClass));
      AssertSame('Attached connection', lConn, lEngine.Connection);
      AssertFalse('Connection not owned', lEngine.OwnsConnection);
      if lEngine is TSQLDBPostGreSQLDDEngine then
        AssertTrue('PostgreSQL: current schema only', TSQLDBPostGreSQLDDEngine(lEngine).DefaultSchemaOnly);
      if lEngine is TSQLDBMySQLDDEngine then
        AssertTrue('MySQL: current database only', TSQLDBMySQLDDEngine(lEngine).DefaultSchemaOnly);
    finally
      lEngine.Free;
    end;
  end;

begin
  lConn:=TSQLite3Connection.Create(nil);
  try
    CheckEngine(dSQLite, TSQLDBSQLite3DDEngine);
    CheckEngine(dPostGres, TSQLDBPostGreSQLDDEngine);
    CheckEngine(dFirebird, TSQLDBFBDDEngine);
    CheckEngine(dFirebird3, TSQLDBFBDDEngine);
    CheckEngine(dMySQL, TSQLDBMySQLDDEngine);
    CheckEngine(dOracle, TSQLDBOracleDDEngine);
  finally
    lConn.Free;
  end;
end;


procedure TTestDatadictDialect.TestNoImportEngine;

begin
  AssertNull('No engine for Vanilla', CreateDatadictImportEngine(dVanilla, nil));
end;


procedure TTestDatadictDialect.TestIntrospectNotSupported;

var
  lDialect: TSQLDialect;
  lDriver: TSQLDriver;
  lRaised: Boolean;

begin
  for lDialect in [dVanilla] do
  begin
    lDriver:=TSQLDriver.CreateDriver(lDialect);
    try
      lRaised:=False;
      try
        lDriver.IntrospectSchema(nil).Free;
      except
        on E: EOPF do
          lRaised:=True;
      end;
      AssertTrue('IntrospectSchema raises for '+lDialect.ToString, lRaised);
    finally
      lDriver.Free;
    end;
  end;
end;


{ TTestDatadictConversion }

procedure TTestDatadictConversion.SetUp;

begin
  FDD:=TFPDataDictionary.Create;
  FRegistry:=TOPRegistry.Create(nil);
  FRelReg:=TOPRelationRegistry.Create(nil);
  FRelReg.Registry:=FRegistry;
  FM2MReg:=TOPManyToManyRegistry.Create(nil);
  FM2MReg.Registry:=FRegistry;
  FDDL:=TOPDDLBuilder.Create(nil);
  FDDL.Registry:=FRegistry;
end;


procedure TTestDatadictConversion.TearDown;

begin
  FreeAndNil(FDDL);
  FreeAndNil(FM2MReg);
  FreeAndNil(FRelReg);
  FreeAndNil(FRegistry);
  FreeAndNil(FDD);
end;


function TTestDatadictConversion.AddField(aTable: TDDTableDef; const aName, aType: String;
  aRequired: Boolean): TDDFieldDef;

begin
  Result:=aTable.Fields.AddField(aName);
  Result.DBTypeName:=aType;
  Result.Required:=aRequired;
end;


function TTestDatadictConversion.MakeSchema: TOPSchemaInfo;

begin
  Result:=TOPSchemaInfo.Create;
  SetLength(Result.Tables, 2);
  Result.Tables[0].TableName:='Parent';
  SetLength(Result.Tables[0].Columns, 3);
  with Result.Tables[0].Columns[0] do
  begin
    ColumnName:='ID';
    DataType:='integer';
  end;
  with Result.Tables[0].Columns[1] do
  begin
    ColumnName:='Name';
    DataType:='character varying';
    MaxLength:=40;
    IsNullable:=True;
    DefaultValue:='''x''';
  end;
  with Result.Tables[0].Columns[2] do
  begin
    ColumnName:='Amount';
    DataType:='numeric';
    NumericPrecision:=12;
    NumericScale:=3;
    IsNullable:=True;
  end;
  SetLength(Result.Tables[0].PrimaryKey, 1);
  Result.Tables[0].PrimaryKey[0]:='ID';
  SetLength(Result.Tables[0].Indexes, 1);
  Result.Tables[0].Indexes[0].IndexName:='Parent_Name';
  SetLength(Result.Tables[0].Indexes[0].Columns, 2);
  Result.Tables[0].Indexes[0].Columns[0]:='Name';
  Result.Tables[0].Indexes[0].Columns[1]:='Amount';
  Result.Tables[0].Indexes[0].IsUnique:=True;
  Result.Tables[1].TableName:='Child';
  SetLength(Result.Tables[1].Columns, 2);
  Result.Tables[1].Columns[0].ColumnName:='ID';
  Result.Tables[1].Columns[0].DataType:='bigint';
  Result.Tables[1].Columns[1].ColumnName:='ParentID';
  Result.Tables[1].Columns[1].DataType:='integer';
  Result.Tables[1].Columns[1].IsNullable:=True;
  SetLength(Result.Tables[1].ForeignKeys, 1);
  with Result.Tables[1].ForeignKeys[0] do
  begin
    ConstraintName:='fk_child_parent';
    ColumnName:='ParentID';
    ReferencedTable:='Parent';
    ReferencedColumn:='ID';
    OnDelete:='CASCADE';
  end;
end;


// Assert that both tables are equal in every field
procedure AssertTablesEqual(aTest: TTestCase; const aMsg: String; const aExpected, aActual: TOPTableInfo);

var
  I, J: Integer;

begin
  aTest.AssertEquals(aMsg+' name', aExpected.TableName, aActual.TableName);
  aTest.AssertEquals(aMsg+' column count', Length(aExpected.Columns), Length(aActual.Columns));
  for I:=0 to High(aExpected.Columns) do
  begin
    aTest.AssertEquals(aMsg+' column name', aExpected.Columns[I].ColumnName, aActual.Columns[I].ColumnName);
    aTest.AssertEquals(aMsg+' data type', aExpected.Columns[I].DataType, aActual.Columns[I].DataType);
    aTest.AssertEquals(aMsg+' nullable', aExpected.Columns[I].IsNullable, aActual.Columns[I].IsNullable);
    aTest.AssertEquals(aMsg+' default', aExpected.Columns[I].DefaultValue, aActual.Columns[I].DefaultValue);
    aTest.AssertEquals(aMsg+' length', aExpected.Columns[I].MaxLength, aActual.Columns[I].MaxLength);
    aTest.AssertEquals(aMsg+' precision', aExpected.Columns[I].NumericPrecision, aActual.Columns[I].NumericPrecision);
    aTest.AssertEquals(aMsg+' scale', aExpected.Columns[I].NumericScale, aActual.Columns[I].NumericScale);
  end;
  aTest.AssertEquals(aMsg+' primary key', NameList(aExpected.PrimaryKey), NameList(aActual.PrimaryKey));
  aTest.AssertEquals(aMsg+' index count', Length(aExpected.Indexes), Length(aActual.Indexes));
  for I:=0 to High(aExpected.Indexes) do
  begin
    aTest.AssertEquals(aMsg+' index name', aExpected.Indexes[I].IndexName, aActual.Indexes[I].IndexName);
    aTest.AssertEquals(aMsg+' index columns', NameList(aExpected.Indexes[I].Columns), NameList(aActual.Indexes[I].Columns));
    aTest.AssertEquals(aMsg+' index unique', aExpected.Indexes[I].IsUnique, aActual.Indexes[I].IsUnique);
  end;
  aTest.AssertEquals(aMsg+' foreign key count', Length(aExpected.ForeignKeys), Length(aActual.ForeignKeys));
  for J:=0 to High(aExpected.ForeignKeys) do
  begin
    aTest.AssertEquals(aMsg+' foreign key name', aExpected.ForeignKeys[J].ConstraintName, aActual.ForeignKeys[J].ConstraintName);
    aTest.AssertEquals(aMsg+' foreign key column', aExpected.ForeignKeys[J].ColumnName, aActual.ForeignKeys[J].ColumnName);
    aTest.AssertEquals(aMsg+' referenced table', aExpected.ForeignKeys[J].ReferencedTable, aActual.ForeignKeys[J].ReferencedTable);
    aTest.AssertEquals(aMsg+' referenced column', aExpected.ForeignKeys[J].ReferencedColumn, aActual.ForeignKeys[J].ReferencedColumn);
    aTest.AssertEquals(aMsg+' on delete', aExpected.ForeignKeys[J].OnDelete, aActual.ForeignKeys[J].OnDelete);
  end;
end;


procedure TTestDatadictConversion.TestSchemaInfoRoundTrip;

var
  lSchema, lBack: TOPSchemaInfo;
  I: Integer;

begin
  lSchema:=MakeSchema;
  lBack:=nil;
  try
    SchemaInfoToDatadict(lSchema, FDD, dPostGres);
    AssertEquals('Tables in the dictionary', 2, FDD.Tables.Count);
    AssertEquals('Native type with length', 'character varying(40)', FDD.Tables[0].Fields[1].DBTypeName);
    AssertTrue('Portable type of the length', FDD.Tables[0].Fields[1].FieldType in [ftString, ftWideString]);
    AssertEquals('Native type with precision', 'numeric(12,3)', FDD.Tables[0].Fields[2].DBTypeName);
    AssertTrue('Required from nullability', FDD.Tables[0].Fields[0].Required);
    AssertNotNull('Primary index', FDD.Tables[0].PrimaryIndexDef);
    AssertTrue('Foreign key action', FDD.Tables[1].ForeignKeys[0].OnDelete=faCascade);
    lBack:=DatadictToSchemaInfo(FDD, dPostGres);
    AssertEquals('Tables back', Length(lSchema.Tables), Length(lBack.Tables));
    for I:=0 to High(lSchema.Tables) do
      AssertTablesEqual(Self, 'Table '+lSchema.Tables[I].TableName, lSchema.Tables[I], lBack.Tables[I]);
  finally
    lBack.Free;
    lSchema.Free;
  end;
end;


procedure TTestDatadictConversion.TestSQLiteSchemaInfoRoundTrip;

var
  lSchema, lBack: TOPSchemaInfo;
  I: Integer;

begin
  lSchema:=MakeSchema;
  lBack:=nil;
  try
    lSchema.Tables[0].Columns[1].DataType:='VARCHAR(40)';
    lSchema.Tables[0].Columns[1].MaxLength:=0;
    lSchema.Tables[0].Columns[2].DataType:='NUMERIC(12,3)';
    lSchema.Tables[0].Columns[2].NumericPrecision:=0;
    lSchema.Tables[0].Columns[2].NumericScale:=0;
    SchemaInfoToDatadict(lSchema, FDD, dSQLite);
    AssertEquals('Declared type kept', 'VARCHAR(40)', FDD.Tables[0].Fields[1].DBTypeName);
    lBack:=DatadictToSchemaInfo(FDD, dSQLite);
    for I:=0 to High(lSchema.Tables) do
      AssertTablesEqual(Self, 'Table '+lSchema.Tables[I].TableName, lSchema.Tables[I], lBack.Tables[I]);
  finally
    lBack.Free;
    lSchema.Free;
  end;
end;


procedure TTestDatadictConversion.TestColumnTypes;

var
  lTable: TDDTableDef;
  lSchema: TOPSchemaInfo;

begin
  lTable:=FDD.Tables.AddTable('T');
  AddField(lTable, 'A', 'character varying(40)', True);
  AddField(lTable, 'B', 'numeric(18,4)', False);
  AddField(lTable, 'C', 'timestamp(3) without time zone', False);
  AddField(lTable, 'D', 'integer', False);
  AddField(lTable, 'E', 'character(10)', False);
  lSchema:=DatadictToSchemaInfo(FDD, dPostGres);
  try
    with lSchema.Tables[0] do
    begin
      AssertEquals('Varchar type', 'character varying', Columns[0].DataType);
      AssertEquals('Varchar length', 40, Columns[0].MaxLength);
      AssertFalse('Required is not nullable', Columns[0].IsNullable);
      AssertEquals('Numeric type', 'numeric', Columns[1].DataType);
      AssertEquals('Numeric precision', 18, Columns[1].NumericPrecision);
      AssertEquals('Numeric scale', 4, Columns[1].NumericScale);
      AssertEquals('Numeric has no length', 0, Columns[1].MaxLength);
      AssertTrue('Not required is nullable', Columns[1].IsNullable);
      AssertEquals('Text after the arguments', 'timestamp without time zone', Columns[2].DataType);
      AssertEquals('Timestamp has no precision', 0, Columns[2].NumericPrecision);
      AssertEquals('Integer', 'integer', Columns[3].DataType);
      AssertEquals('Integer has no precision', 0, Columns[3].NumericPrecision);
      AssertEquals('Char type', 'character', Columns[4].DataType);
      AssertEquals('Char length', 10, Columns[4].MaxLength);
    end;
  finally
    lSchema.Free;
  end;
end;


procedure TTestDatadictConversion.TestOracleNumber;

var
  lTable: TDDTableDef;
  lSchema: TOPSchemaInfo;

begin
  lTable:=FDD.Tables.AddTable('T');
  AddField(lTable, 'A', 'NUMBER(10)', True);
  AddField(lTable, 'B', 'NUMBER(*,0)', False);
  AddField(lTable, 'C', 'NUMBER', False);
  AddField(lTable, 'D', 'VARCHAR2(100 CHAR)', False);
  AddField(lTable, 'E', 'NUMBER(18,4)', False);
  lSchema:=DatadictToSchemaInfo(FDD, dOracle);
  try
    with lSchema.Tables[0] do
    begin
      AssertEquals('Number type', 'NUMBER', Columns[0].DataType);
      AssertEquals('Number precision', 10, Columns[0].NumericPrecision);
      AssertEquals('Number scale', 0, Columns[0].NumericScale);
      AssertEquals('Star precision', 38, Columns[1].NumericPrecision);
      AssertEquals('No precision', 0, Columns[2].NumericPrecision);
      AssertEquals('Varchar2 type', 'VARCHAR2', Columns[3].DataType);
      AssertEquals('Length in characters', 100, Columns[3].MaxLength);
      AssertEquals('Precision with scale', 18, Columns[4].NumericPrecision);
      AssertEquals('Scale', 4, Columns[4].NumericScale);
    end;
  finally
    lSchema.Free;
  end;
end;


procedure TTestDatadictConversion.TestSQLiteDeclaredType;

var
  lTable: TDDTableDef;
  lSchema: TOPSchemaInfo;

begin
  lTable:=FDD.Tables.AddTable('T');
  AddField(lTable, 'A', 'VARCHAR(100)', False);
  AddField(lTable, 'B', 'DECIMAL(18,4)', False);
  lSchema:=DatadictToSchemaInfo(FDD, dSQLite);
  try
    AssertEquals('Declared type', 'VARCHAR(100)', lSchema.Tables[0].Columns[0].DataType);
    AssertEquals('No separate length', 0, lSchema.Tables[0].Columns[0].MaxLength);
    AssertEquals('Declared decimal', 'DECIMAL(18,4)', lSchema.Tables[0].Columns[1].DataType);
    AssertEquals('No separate precision', 0, lSchema.Tables[0].Columns[1].NumericPrecision);
  finally
    lSchema.Free;
  end;
end;


procedure TTestDatadictConversion.TestTypeFromPortableType;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;
  lSchema: TOPSchemaInfo;

begin
  lTable:=FDD.Tables.AddTable('T');
  lField:=lTable.Fields.AddField('A');
  lField.FieldType:=ftString;
  lField.Size:=25;
  lSchema:=DatadictToSchemaInfo(FDD, dPostGres);
  try
    AssertEquals('Type of the dialect', 'VARCHAR', UpperCase(lSchema.Tables[0].Columns[0].DataType));
    AssertEquals('Length of the field', 25, lSchema.Tables[0].Columns[0].MaxLength);
  finally
    lSchema.Free;
  end;
end;


procedure TTestDatadictConversion.TestIndexesLeftOut;

var
  lTable: TDDTableDef;
  lIndex: TDDIndexDef;
  lSchema: TOPSchemaInfo;

begin
  lTable:=FDD.Tables.AddTable('T');
  AddField(lTable, 'A', 'integer', True);
  AddField(lTable, 'B', 'integer', False);
  lIndex:=lTable.Indexes.AddIndex('T_PK');
  lIndex.Fields:='A';
  lIndex.Options:=[ixPrimary, ixUnique];
  lIndex:=lTable.Indexes.AddIndex('T_UQ');
  lIndex.Fields:='B';
  lIndex.Options:=[ixUnique];
  lIndex.ConstraintName:='T_UQ';
  lIndex:=lTable.Indexes.AddIndex('T_EXPR');
  lIndex.Expression:='lower(B)';
  lIndex.Options:=[ixExpression];
  lIndex:=lTable.Indexes.AddIndex('T_AB');
  lIndex.Fields:='A;B';
  lIndex.Options:=[ixUnique];
  lIndex:=lTable.Indexes.AddIndex('T_B');
  lIndex.Fields:='B';
  lSchema:=DatadictToSchemaInfo(FDD, dPostGres);
  try
    with lSchema.Tables[0] do
    begin
      AssertEquals('Only plain indexes', 2, Length(Indexes));
      AssertEquals('Unique index', 'T_AB', Indexes[0].IndexName);
      AssertTrue('Unique flag', Indexes[0].IsUnique);
      AssertEquals('Index columns', 'A,B', NameList(Indexes[0].Columns));
      AssertEquals('Plain index', 'T_B', Indexes[1].IndexName);
      AssertFalse('Not unique', Indexes[1].IsUnique);
    end;
  finally
    lSchema.Free;
  end;
end;


procedure TTestDatadictConversion.TestPrimaryKey;

var
  lTable: TDDTableDef;
  lIndex: TDDIndexDef;
  lSchema: TOPSchemaInfo;

begin
  lTable:=FDD.Tables.AddTable('T');
  AddField(lTable, 'A', 'integer', True);
  AddField(lTable, 'B', 'integer', True);
  lTable.Fields[1].IdentityKind:=ikByDefault;
  lIndex:=lTable.Indexes.AddIndex('T_PK');
  lIndex.Fields:='A;B';
  lIndex.Options:=[ixPrimary, ixUnique];
  lSchema:=DatadictToSchemaInfo(FDD, dFirebird3);
  try
    AssertEquals('Columns of the primary index', 'A,B', NameList(lSchema.Tables[0].PrimaryKey));
  finally
    lSchema.Free;
  end;
  lTable.Indexes.Clear;
  lSchema:=DatadictToSchemaInfo(FDD, dFirebird3);
  try
    AssertEquals('No primary index, no primary key', '', NameList(lSchema.Tables[0].PrimaryKey));
  finally
    lSchema.Free;
  end;
end;


procedure TTestDatadictConversion.TestSQLiteRowIdPrimaryKey;

var
  lTable: TDDTableDef;
  lSchema: TOPSchemaInfo;

begin
  lTable:=FDD.Tables.AddTable('T');
  AddField(lTable, 'ID', 'INTEGER', True).IdentityKind:=ikByDefault;
  AddField(lTable, 'B', 'TEXT', False);
  lSchema:=DatadictToSchemaInfo(FDD, dSQLite);
  try
    AssertEquals('AUTOINCREMENT column is the key', 'ID', NameList(lSchema.Tables[0].PrimaryKey));
  finally
    lSchema.Free;
  end;
end;


procedure TTestDatadictConversion.TestSQLiteUniqueConstraints;

var
  lTable: TDDTableDef;
  lIndex: TDDIndexDef;
  lSchema: TOPSchemaInfo;

begin
  lTable:=FDD.Tables.AddTable('Account');
  AddField(lTable, 'ID', 'INTEGER', True);
  AddField(lTable, 'Email', 'TEXT', False);
  AddField(lTable, 'Code', 'TEXT', False);
  lIndex:=lTable.Indexes.AddIndex('Account_PK');
  lIndex.Fields:='ID';
  lIndex.Options:=[ixPrimary, ixUnique];
  lTable.UniqueConstraints.AddUniqueConstraint('uq_Account_1').Fields:='Email';
  lTable.UniqueConstraints.AddUniqueConstraint('uq_Account_2').Fields:='Code;Email';
  lSchema:=DatadictToSchemaInfo(FDD, dSQLite);
  try
    with lSchema.Tables[0] do
    begin
      AssertEquals('One index per unique constraint', 2, Length(Indexes));
      AssertEquals('First index name', 'sqlite_autoindex_Account_1', Indexes[0].IndexName);
      AssertTrue('Unique', Indexes[0].IsUnique);
      AssertEquals('First index columns', 'EMAIL', NameList(Indexes[0].Columns));
      AssertEquals('Second index name', 'sqlite_autoindex_Account_2', Indexes[1].IndexName);
      AssertEquals('Second index columns', 'CODE,EMAIL', NameList(Indexes[1].Columns));
    end;
  finally
    lSchema.Free;
  end;
  lTable.Fields[0].DBTypeName:='TEXT';
  lSchema:=DatadictToSchemaInfo(FDD, dSQLite);
  try
    AssertEquals('A text key has the first autoindex', 'sqlite_autoindex_Account_2', lSchema.Tables[0].Indexes[0].IndexName);
  finally
    lSchema.Free;
  end;
  lSchema:=DatadictToSchemaInfo(FDD, dPostGres);
  try
    AssertEquals('Other dialects: no index for a unique constraint', 0, Length(lSchema.Tables[0].Indexes));
  finally
    lSchema.Free;
  end;
end;


procedure TTestDatadictConversion.TestForeignKey;

var
  lTable: TDDTableDef;
  lKey: TDDForeignKeyDef;
  lSchema: TOPSchemaInfo;

begin
  lTable:=FDD.Tables.AddTable('Child');
  AddField(lTable, 'A', 'integer', False);
  AddField(lTable, 'B', 'integer', False);
  lKey:=lTable.ForeignKeys.AddForeignKey('fk_child_parent');
  lKey.KeyFields:='A;B';
  lKey.ReferencesTable:='Parent';
  lKey.ReferencedFields:='X;Y';
  lKey.OnDelete:=faSetNull;
  lKey:=lTable.ForeignKeys.AddForeignKey('fk_child_other');
  lKey.KeyFields:='B';
  lKey.ReferencesTable:='Other';
  lKey.ReferencedFields:='ID';
  lSchema:=DatadictToSchemaInfo(FDD, dPostGres);
  try
    with lSchema.Tables[0] do
    begin
      AssertEquals('One entry per foreign key', 2, Length(ForeignKeys));
      AssertEquals('Constraint name', 'fk_child_parent', ForeignKeys[0].ConstraintName);
      AssertEquals('First key column', 'A', ForeignKeys[0].ColumnName);
      AssertEquals('Referenced table', 'Parent', ForeignKeys[0].ReferencedTable);
      AssertEquals('First referenced column', 'X', ForeignKeys[0].ReferencedColumn);
      AssertEquals('Delete action', 'SET NULL', ForeignKeys[0].OnDelete);
      AssertEquals('No action given', '', ForeignKeys[1].OnDelete);
    end;
  finally
    lSchema.Free;
  end;
end;


procedure TTestDatadictConversion.TestInternalTablesLeftOut;

var
  lSchema: TOPSchemaInfo;

begin
  AddField(FDD.Tables.AddTable('UserData'), 'ID', 'integer', True);
  AddField(FDD.Tables.AddTable('_opf_migrations'), 'Version', 'integer', True);
  AddField(FDD.Tables.AddTable('_OPF_OTHER'), 'Version', 'integer', True);
  lSchema:=DatadictToSchemaInfo(FDD, dPostGres);
  try
    AssertEquals('Internal tables left out', 'USERDATA', TableNames(lSchema));
  finally
    lSchema.Free;
  end;
end;


procedure TTestDatadictConversion.TestRegistryTables;

begin
  FDDL.SQLDialect:=dPostGres;
  BuildModel(FRegistry, FRelReg, FM2MReg);
  RegistryToDatadict(FDD, FRegistry, FRelReg, FM2MReg, FDDL);
  AssertEquals('Source dialect', 'PostgreSQL', FDD.SourceDialect);
  AssertEquals('Persister tables and link table', 4, FDD.Tables.Count);
  AssertNotNull('Customer', FDD.Tables.FindTable('DDACustomer'));
  AssertNotNull('Order', FDD.Tables.FindTable('DDAOrder'));
  AssertNotNull('Tag', FDD.Tables.FindTable('DDATag'));
  AssertNotNull('Link table', FDD.Tables.FindTable('DDAOrderTag'));
end;


procedure TTestDatadictConversion.TestRegistryColumns;

var
  lTable: TDDTableDef;

begin
  FDDL.SQLDialect:=dPostGres;
  BuildModel(FRegistry, FRelReg, FM2MReg);
  RegistryToDatadict(FDD, FRegistry, FRelReg, FM2MReg, FDDL);
  lTable:=FDD.Tables.TableByName('DDACustomer');
  AssertEquals('Fields', 7, lTable.Fields.Count);
  AssertTrue('Key is an identity', lTable.Fields[0].IdentityKind=ikByDefault);
  AssertTrue('Key is required', lTable.Fields[0].Required);
  AssertEquals('String type', 'VARCHAR(40)', lTable.Fields[1].DBTypeName);
  AssertTrue('String portable type', lTable.Fields[1].FieldType in [ftString, ftWideString]);
  AssertEquals('String size', 40, lTable.Fields[1].Size);
  AssertTrue('Required string', lTable.Fields[1].Required);
  AssertEquals('Unique left out of the type', 'VARCHAR(60)', lTable.Fields[2].DBTypeName);
  AssertFalse('Not required', lTable.Fields[2].Required);
  AssertEquals('Boolean', 'BOOLEAN', lTable.Fields[3].DBTypeName);
  AssertTrue('Boolean portable type', lTable.Fields[3].FieldType=ftBoolean);
  AssertEquals('Decimal', 'DECIMAL(12,3)', lTable.Fields[5].DBTypeName);
  AssertEquals('Memo', 'TEXT', lTable.Fields[6].DBTypeName);
  AssertTrue('Memo portable type', lTable.Fields[6].FieldType in [ftMemo, ftWideMemo]);
end;


procedure TTestDatadictConversion.TestRegistryKeys;

var
  lTable: TDDTableDef;
  lKey: TDDForeignKeyDef;

begin
  FDDL.SQLDialect:=dPostGres;
  BuildModel(FRegistry, FRelReg, FM2MReg);
  RegistryToDatadict(FDD, FRegistry, FRelReg, FM2MReg, FDDL);
  lTable:=FDD.Tables.TableByName('DDACustomer');
  AssertEquals('Primary key name', 'DDACustomer'+FDDL.PKSuffix, lTable.PrimaryKeyConstraintName);
  AssertNotNull('Primary index', lTable.PrimaryIndexDef);
  AssertEquals('Primary key fields', 'ID', lTable.PrimaryIndexDef.Fields);
  AssertEquals('Unique constraints', 1, lTable.UniqueConstraints.Count);
  AssertEquals('Unique constraint name', FDDL.UQPrefix+'DDACustomer_Email', lTable.UniqueConstraints[0].ConstraintName);
  AssertEquals('Unique field', 'Email', lTable.UniqueConstraints[0].Fields);
  lTable:=FDD.Tables.TableByName('DDAOrder');
  AssertNotNull('Index of the model', lTable.Indexes.FindIndex('DDAOrder_Code'));
  AssertEquals('Index fields', 'Code;CustomerID', lTable.Indexes.FindIndex('DDAOrder_Code').Fields);
  AssertEquals('Foreign keys', 1, lTable.ForeignKeys.Count);
  lKey:=lTable.ForeignKeys[0];
  AssertEquals('Foreign key name', FDDL.FKPrefix+'DDAOrder_DDACustomer', lKey.KeyName);
  AssertEquals('Key field', 'CustomerID', lKey.KeyFields);
  AssertEquals('Referenced table', 'DDACustomer', lKey.ReferencesTable);
  AssertEquals('Referenced field', 'ID', lKey.ReferencedFields);
  AssertTrue('Cascade', lKey.OnDelete=faCascade);
end;


procedure TTestDatadictConversion.TestRegistryJunctionTable;

var
  lTable: TDDTableDef;

begin
  FDDL.SQLDialect:=dFirebird3;
  BuildModel(FRegistry, FRelReg, FM2MReg);
  RegistryToDatadict(FDD, FRegistry, FRelReg, FM2MReg, FDDL);
  lTable:=FDD.Tables.TableByName('DDAOrderTag');
  AssertEquals('Link columns', 2, lTable.Fields.Count);
  AssertEquals('First link column', 'OrderID', lTable.Fields[0].FieldName);
  AssertEquals('Type of the key', 'INTEGER', UpperCase(lTable.Fields[0].DBTypeName));
  AssertTrue('Link columns are required', lTable.Fields[0].Required and lTable.Fields[1].Required);
  AssertEquals('Composite primary key', 'OrderID;TagID', lTable.PrimaryIndexDef.Fields);
  AssertEquals('Foreign keys with cascade', 2, lTable.ForeignKeys.Count);
  AssertEquals('Referenced table', 'DDAOrder', lTable.ForeignKeys[0].ReferencesTable);
  AssertTrue('Cascade', lTable.ForeignKeys[1].OnDelete=faCascade);
end;


procedure TTestDatadictConversion.CheckRegistryRoundTrip(aDialect: TSQLDialect);

var
  lSchema: TOPSchemaInfo;
  lDiffs: TOPSchemaDiffArray;
  lText: String;
  I: Integer;

begin
  FDDL.SQLDialect:=aDialect;
  BuildModel(FRegistry, FRelReg, FM2MReg);
  RegistryToDatadict(FDD, FRegistry, FRelReg, FM2MReg, FDDL);
  lSchema:=DatadictToSchemaInfo(FDD, aDialect);
  try
    lDiffs:=TOPSchemaDiff.Compare(FRegistry, FRelReg, FM2MReg, lSchema, FDDL);
    lText:='';
    for I:=0 to High(lDiffs) do
      lText:=lText+' '+GetEnumName(TypeInfo(TSchemaDiffKind), Ord(lDiffs[I].Kind))+':'+lDiffs[I].TableName+'.'+
        lDiffs[I].ColumnName+' '+lDiffs[I].Detail;
    AssertEquals('No differences between the model and its dictionary on '+aDialect.ToString+':'+lText,
      0, Length(lDiffs));
  finally
    lSchema.Free;
  end;
end;


procedure TTestDatadictConversion.TestRegistryRoundTripSQLite;

begin
  CheckRegistryRoundTrip(dSQLite);
end;


procedure TTestDatadictConversion.TestRegistryRoundTripPostgreSQL;

begin
  CheckRegistryRoundTrip(dPostGres);
end;


procedure TTestDatadictConversion.TestRegistryRoundTripFirebird;

begin
  CheckRegistryRoundTrip(dFirebird3);
end;


procedure TTestDatadictConversion.TestRegistryRoundTripMySQL;

begin
  CheckRegistryRoundTrip(dMySQL);
end;


procedure TTestDatadictConversion.TestRegistryRoundTripOracle;

begin
  CheckRegistryRoundTrip(dOracle);
end;


{ TTestDatadictIntrospection }

procedure TTestDatadictIntrospection.SetUpDialect(aHelperClass: TDatabaseSetupHelperClass);

begin
  SetUpDatabase(aHelperClass);
  FDialect:=aHelperClass.GetDialect;
  FRegistry:=TOPRegistry.Create(nil);
  FRelReg:=TOPRelationRegistry.Create(nil);
  FRelReg.Registry:=FRegistry;
  FM2MReg:=TOPManyToManyRegistry.Create(nil);
  FM2MReg.Registry:=FRegistry;
  FDDL:=TOPDDLBuilder.Create(nil);
  FDDL.SQLDialect:=FDialect;
  FDDL.Registry:=FRegistry;
  BuildModel(FRegistry, FRelReg, FM2MReg);
  DropModelTables;
end;


procedure TTestDatadictIntrospection.TearDownDialect;

begin
  if Assigned(FConn) then
    DropModelTables;
  FreeAndNil(FDDL);
  FreeAndNil(FM2MReg);
  FreeAndNil(FRelReg);
  FreeAndNil(FRegistry);
  TearDownDatabase;
end;


procedure TTestDatadictIntrospection.EndTransaction;

begin
  if Assigned(FConn.Transaction) and FConn.Transaction.Active then
    FConn.Transaction.Commit;
end;


procedure TTestDatadictIntrospection.DropModelTables;

var
  lTable: String;

begin
  EndTransaction;
  for lTable in ModelTables do
    try
      DeleteTables([FDDL.MaybeQuoteIdentifier(lTable, itTable)]);
    except
      on Exception do
        if Assigned(FConn.Transaction) and FConn.Transaction.Active then
          FConn.Transaction.Rollback;
    end;
end;


procedure TTestDatadictIntrospection.CreateModelTables;

var
  lManual: String;

begin
  EndTransaction;
  FDDL.CreateSchema(FConn, FRegistry, FRelReg, FM2MReg);
  lManual:=FDDL.MaybeQuoteIdentifier('DDAManual', itTable);
  FDDL.ExecDDL(FConn, 'CREATE TABLE '+lManual+' (A INTEGER NOT NULL, B INTEGER NOT NULL, Code VARCHAR(20), '+
    'Amount NUMERIC(12,3), Label CHAR(5), CONSTRAINT DDAManual_PK PRIMARY KEY (A, B), '+
    'CONSTRAINT DDAManual_UQ UNIQUE (Code))');
  FDDL.ExecDDL(FConn, 'CREATE INDEX DDAManual_Amount ON '+lManual+' (Amount, Label)');
  EndTransaction;
end;


// Number of differences of kind aKind in aDiffs
function CountKind(const aDiffs: TOPSchemaDiffArray; aKind: TSchemaDiffKind): Integer;

var
  I: Integer;

begin
  Result:=0;
  for I:=0 to High(aDiffs) do
    if aDiffs[I].Kind=aKind then
      Inc(Result);
end;


function TTestDatadictIntrospection.ImportDiffs: TOPSchemaDiffArray;

var
  lDesired, lActual: TFPDataDictionary;
  lDiffs: TOPSchemaDiffArray;
  I: Integer;

begin
  lActual:=nil;
  lDesired:=TFPDataDictionary.Create;
  try
    lActual:=TFPDataDictionary.Create;
    ImportDatadictFromConnection(lActual, FConn, FDialect);
    EndTransaction;
    RegistryToDatadict(lDesired, FRegistry, FRelReg, FM2MReg, FDDL);
    lDiffs:=DatadictSchemaDiff(lDesired, lActual, FRegistry, FM2MReg, FDDL, ['DDAManual']);
    // Only the differences of the tables of the model
    Result:=nil;
    for I:=0 to High(lDiffs) do
      if lDiffs[I].Kind<>sdkDropTable then
        Result:=Concat(Result, [lDiffs[I]]);
  finally
    lActual.Free;
    lDesired.Free;
  end;
end;


function TTestDatadictIntrospection.DiffText(const aDiffs: TOPSchemaDiffArray): String;

var
  I: Integer;

begin
  Result:='';
  for I:=0 to High(aDiffs) do
    Result:=Result+' '+GetEnumName(TypeInfo(TSchemaDiffKind), Ord(aDiffs[I].Kind))+':'+aDiffs[I].TableName+'.'+
      aDiffs[I].ColumnName+' '+aDiffs[I].Detail;
end;


procedure TTestDatadictIntrospection.TestCreatedSchemaHasNoDifferences;

var
  lDiffs: TOPSchemaDiffArray;

begin
  CreateModelTables;
  lDiffs:=ImportDiffs;
  AssertEquals('A schema created from the model has no differences on '+FDialect.ToString+':'+DiffText(lDiffs),
    0, Length(lDiffs));
end;


procedure TTestDatadictIntrospection.TestIntrospectedSchemaHasNoDifferences;

var
  lSchema: TOPSchemaInfo;
  lDiffs: TOPSchemaDiffArray;

begin
  CreateModelTables;
  lSchema:=FDDL.IntrospectSchema(FConn);
  try
    EndTransaction;
    AssertTrue('Model table found', lSchema.TableExists(FDDL.PhysicalIdentifier('DDAOrderTag', itTable)));
    lDiffs:=TOPSchemaDiff.Compare(FRegistry, FRelReg, FM2MReg, lSchema, FDDL, ['DDAManual']);
    AssertEquals('The introspected schema has no differences on '+FDialect.ToString+':'+DiffText(lDiffs),
      0, Length(lDiffs)-CountKind(lDiffs, sdkDropTable));
  finally
    lSchema.Free;
  end;
end;


// Change the model after its tables were created: a longer name, a required
// e-mail, a new and a dropped column, another index, no relation
procedure ChangeModel(aRegistry: TOPRegistry; aRelReg: TOPRelationRegistry);

var
  lDef: TPersisterDef;
  lIndexes: TOPIndexDefArray;

begin
  lDef:=aRegistry.FindPersister(TDDACustomer);
  lDef.FieldMap.FindByFieldName('Name').MaxSize:=60;
  lDef.FieldMap.FindByFieldName('Email').Options:=[foRequired];
  lDef.FieldMap.AddField('Extra', 'Extra', tkInteger, []);
  lDef.FieldMap.Delete(lDef.FieldMap.FindByFieldName('Score').Index);
  lDef:=aRegistry.FindPersister(TDDAOrder);
  lIndexes:=nil;
  SetLength(lIndexes, 1);
  lIndexes[0].IndexName:='DDAOrder_Quantity';
  lIndexes[0].FieldNames:='Quantity';
  lDef.Indexes:=lIndexes;
  aRelReg.Clear;
end;


procedure TTestDatadictIntrospection.TestChangedModelDifferences;

var
  lDiffs: TOPSchemaDiffArray;
  I: Integer;

begin
  CreateModelTables;
  ChangeModel(FRegistry, FRelReg);
  lDiffs:=ImportDiffs;
  AssertEquals('Longer name'+DiffText(lDiffs), 1, CountKind(lDiffs, sdkAlterColumnType));
  for I:=0 to High(lDiffs) do
    if lDiffs[I].Kind=sdkAlterColumnType then
    begin
      AssertEquals('Changed column', 'Name', lDiffs[I].ColumnName);
      AssertFalse('A longer column is no narrowing', lDiffs[I].Narrowing);
    end;
  AssertEquals('Required e-mail'+DiffText(lDiffs), 1, CountKind(lDiffs, sdkAlterColumnNullable));
  AssertEquals('New column'+DiffText(lDiffs), 1, CountKind(lDiffs, sdkAddColumn));
  AssertEquals('Dropped column'+DiffText(lDiffs), 1, CountKind(lDiffs, sdkDropColumn));
  AssertEquals('New index'+DiffText(lDiffs), 1, CountKind(lDiffs, sdkAddIndex));
  AssertEquals('Index no longer in the model'+DiffText(lDiffs), 1, CountKind(lDiffs, sdkDropIndex));
  AssertEquals('Relation no longer in the model'+DiffText(lDiffs), 1, CountKind(lDiffs, sdkDropForeignKey));
  AssertEquals('No other differences'+DiffText(lDiffs), 7, Length(lDiffs));
end;


procedure TTestDatadictIntrospection.TestMigrateChangedModel;

var
  lSQL: TUTF8StringArray;
  lDiffs: TOPSchemaDiffArray;
  lFiltered: TOPSchemaDiffArray;
  I: Integer;

begin
  CreateModelTables;
  ChangeModel(FRegistry, FRelReg);
  lDiffs:=ImportDiffs;
  lFiltered:=nil;
  for I:=0 to High(lDiffs) do
    if (FDDL.Driver.CanAlterColumnType or (lDiffs[I].Kind<>sdkAlterColumnType))
       and (FDDL.Driver.CanAlterNullability or (lDiffs[I].Kind<>sdkAlterColumnNullable))
       and ((FDialect<>dSQLite) or not (lDiffs[I].Kind in [sdkAddForeignKey, sdkDropForeignKey])) then
      lFiltered:=Concat(lFiltered, [lDiffs[I]]);
  lSQL:=FDDL.GenerateMigrationSQL(lFiltered, FRegistry, FRelReg, FM2MReg);
  AssertTrue('Statements for the changes', Length(lSQL)>0);
  FDDL.ExecDDLList(FConn, lSQL);
  lDiffs:=ImportDiffs;
  lFiltered:=nil;
  for I:=0 to High(lDiffs) do
    if not ((not FDDL.Driver.CanAlterColumnType and (lDiffs[I].Kind=sdkAlterColumnType))
            or (not FDDL.Driver.CanAlterNullability and (lDiffs[I].Kind=sdkAlterColumnNullable))
            or ((FDialect=dSQLite) and (lDiffs[I].Kind in [sdkAddForeignKey, sdkDropForeignKey]))
            // The index MySQL keeps of the dropped foreign key
            or ((FDialect=dMySQL) and (lDiffs[I].Kind=sdkDropIndex)
                and SameText(lDiffs[I].Detail, FDDL.FKPrefix+'DDAOrder_DDACustomer'))) then
      lFiltered:=Concat(lFiltered, [lDiffs[I]]);
  AssertEquals('Migrated schema matches the model on '+FDialect.ToString+':'+DiffText(lFiltered), 0, Length(lFiltered));
end;


{ TTestDatadictIntrospectionSQLite }

procedure TTestDatadictIntrospectionSQLite.SetUp;

begin
  SetUpDialect(TSQLiteSetupHelper);
end;


procedure TTestDatadictIntrospectionSQLite.TearDown;

begin
  TearDownDialect;
end;


{ TTestDatadictIntrospectionPgSQL }

procedure TTestDatadictIntrospectionPgSQL.SetUp;

begin
  SetUpDialect(TPgSQLSetupHelper);
end;


procedure TTestDatadictIntrospectionPgSQL.TearDown;

begin
  TearDownDialect;
end;


{ TTestDatadictIntrospectionFirebird }

procedure TTestDatadictIntrospectionFirebird.SetUp;

begin
  SetUpDialect(TFirebirdSetupHelper);
end;


procedure TTestDatadictIntrospectionFirebird.TearDown;

begin
  TearDownDialect;
end;


{ TTestDatadictIntrospectionMySQL }

procedure TTestDatadictIntrospectionMySQL.SetUp;

begin
  SetUpDialect(TMySQLSetupHelper);
end;


procedure TTestDatadictIntrospectionMySQL.TearDown;

begin
  TearDownDialect;
end;


{ TTestDatadictIntrospectionOracle }

procedure TTestDatadictIntrospectionOracle.SetUp;

begin
  SetUpDialect(TOracleSetupHelper);
end;


procedure TTestDatadictIntrospectionOracle.TearDown;

begin
  TearDownDialect;
end;


initialization
  RegisterTest(TTestDatadictDialect);
  RegisterTest(TTestDatadictConversion);
  RegisterTest(TTestDatadictIntrospectionSQLite);
  RegisterTest(TTestDatadictIntrospectionPgSQL);
  RegisterTest(TTestDatadictIntrospectionFirebird);
  RegisterTest(TTestDatadictIntrospectionMySQL);
  RegisterTest(TTestDatadictIntrospectionOracle);
end.
