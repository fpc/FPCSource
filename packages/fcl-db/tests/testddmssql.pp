{
  SQL Server data dictionary tests: golden SQL of the MSSQL dialect engine,
  and import of the fixture schema and of extra objects from the sys catalog.
}
unit TestDDMSSQL;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, db, sqldb, toolsunit, sqldbtoolsunit,
  mssqlconn, fpdatadict, fpddmssql, fpddscript, testddutils;

type

  { TTestDDMSSQLSQL }

  // Golden SQL of the SQL Server dialect engine.
  TTestDDMSSQLSQL = class(TTestCase)
  private
    FDD: TFPDataDictionary;
    FEngine: TFPDDMSSQLEngine;
    function AddTable(const aName: string; const aSchema: string = ''): TDDTableDef;
    function AddField(aTable: TDDTableDef; const aName: string; aType: TFieldType; aSize: Integer = 0;
      aPrecision: Integer = 0; aRequired: Boolean = False): TDDFieldDef;
    procedure CheckType(aType: TFieldType; aSize, aPrecision: Integer; const aExpected: string);
    procedure CheckNative(const aDBType: string; aType: TFieldType; aSize, aPrecision: Integer);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestDialectRegistered;
    procedure TestCapabilities;
    procedure TestQuoting;
    procedure TestTypeMap;
    procedure TestNativeTypes;
    procedure TestTypeDeclaration;
    procedure TestSplitModule;
    procedure TestFieldDeclaration;
    procedure TestIdentity;
    procedure TestComputedField;
    procedure TestNativeTypeName;
    procedure TestEnumField;
    procedure TestForeignDomain;
    procedure TestCreateTable;
    procedure TestCreateDomainAndTypes;
    procedure TestCreateSequence;
    procedure TestCreateIndex;
    procedure TestScriptExpressionIndex;
    procedure TestCreateForeignKey;
    procedure TestCreateConstraints;
    procedure TestCreateView;
    procedure TestCreateProcedure;
    procedure TestCreateFunction;
    procedure TestCreateTrigger;
    procedure TestComments;
    procedure TestGrants;
    procedure TestAlterTable;
    procedure TestDrops;
    procedure TestScriptBatches;
    procedure TestSybaseFallback;
  end;

  { TTestDDMSSQLImport }

  // Import from the sys catalog, compared with the reference dictionary and checked per object.
  TTestDDMSSQLImport = class(TTestCase)
  private
    FDD: TFPDataDictionary;
    FEngine: TSQLDBMSSQLDDEngine;
    FExtraDrops: TStrings;
    function Connector: TSQLDBConnector;
    procedure CheckMSSQL;
    procedure ExecSQL(const aSQL: string);
    procedure CreateExtra(const aCreateSQL, aDropSQL: string);
    procedure Import(aOptions: TDDImportOptions = DefaultImportOptions);
    procedure DoCompareValue(aSender: TObject; const aPath, aPropName: string; aExpected, aActual: TObject;
      const aExpectedValue, aActualValue: string; var aEqual: Boolean);
    procedure DoIgnoreItem(aSender: TObject; const aPath: string; aItem: TCollectionItem; aMissing: Boolean;
      var aIgnore: Boolean);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestImportMatchesReference;
    procedure TestSourceInfo;
    procedure TestSchemaNames;
    procedure TestFields;
    procedure TestIndexes;
    procedure TestForeignKeys;
    procedure TestConstraints;
    procedure TestSequences;
    procedure TestDomains;
    procedure TestViews;
    procedure TestRoutines;
    procedure TestTriggers;
    procedure TestRolesAndGrants;
    procedure TestComments;
    procedure TestSystemObjects;
    procedure TestClusteredAndIncludedIndexes;
    procedure TestTableType;
    procedure TestFunctionKinds;
    procedure TestTriggerOptions;
    procedure TestColumnGrant;
    procedure TestAlterStatements;
    procedure TestUpdateExisting;
    procedure TestRoundTrip;
  end;

// SQL Server expression text reduced for comparison: brackets, parentheses, blanks and case removed.
function MSNormalizeExpression(const aText: string): string;

implementation

function MSNormalizeExpression(const aText: string): string;

var
  lIndex: Integer;

begin
  Result := '';
  for lIndex := 1 to Length(aText) do
    if not (aText[lIndex] in [' ', #9, #10, #13, '(', ')', '[', ']', ';']) then
      Result := Result + LowerCase(aText[lIndex]);
end;


// True if aText ends with aTail.
function EndsWith(const aText, aTail: string): Boolean;

begin
  Result := Copy(aText, Length(aText) - Length(aTail) + 1, Length(aTail)) = aTail;
end;


{ TTestDDMSSQLSQL }

procedure TTestDDMSSQLSQL.SetUp;

begin
  inherited SetUp;
  FDD := TFPDataDictionary.Create;
  FEngine := TFPDDMSSQLEngine.Create;
end;


procedure TTestDDMSSQLSQL.TearDown;

begin
  FreeAndNil(FEngine);
  FreeAndNil(FDD);
  inherited TearDown;
end;


function TTestDDMSSQLSQL.AddTable(const aName: string; const aSchema: string): TDDTableDef;

begin
  Result := FDD.Tables.AddTable(aName);
  Result.SchemaName := aSchema;
end;


function TTestDDMSSQLSQL.AddField(aTable: TDDTableDef; const aName: string; aType: TFieldType; aSize: Integer;
  aPrecision: Integer; aRequired: Boolean): TDDFieldDef;

begin
  Result := aTable.AddField(aName);
  Result.FieldType := aType;
  Result.Size := aSize;
  Result.Precision := aPrecision;
  Result.Required := aRequired;
end;


procedure TTestDDMSSQLSQL.CheckType(aType: TFieldType; aSize, aPrecision: Integer; const aExpected: string);

var
  lTable: TDDTableDef;

begin
  FDD.Clear;
  lTable := AddTable('t');
  AssertEquals('Type of ' + FieldTypeNames[aType], 'ALTER TABLE t ADD f ' + aExpected + ' NULL',
    FEngine.AddFieldSQL(AddField(lTable, 'f', aType, aSize, aPrecision)));
end;


procedure TTestDDMSSQLSQL.CheckNative(const aDBType: string; aType: TFieldType; aSize, aPrecision: Integer);

var
  lSize, lPrecision: Integer;

begin
  AssertEquals('Field type of ' + aDBType, FieldTypeNames[aType],
    FieldTypeNames[FEngine.NativeTypeToFieldType(aDBType, lSize, lPrecision)]);
  AssertEquals('Size of ' + aDBType, aSize, lSize);
  AssertEquals('Precision of ' + aDBType, aPrecision, lPrecision);
end;


procedure TTestDDMSSQLSQL.TestDialectRegistered;

var
  lEngine: TFPDDSQLEngine;
  lDDEngine: TSQLDBMSSQLDDEngine;

begin
  AssertEquals('Dialect name', 'MSSQL', TFPDDMSSQLEngine.DialectName);
  AssertTrue('Dialect is registered', FindSQLDialect('MSSQL') = TFPDDMSSQLEngine);
  AssertEquals('Import engine dialect', 'MSSQL', TSQLDBMSSQLDDEngine.SQLDialect);
  lDDEngine := TSQLDBMSSQLDDEngine.Create(nil);
  try
    lEngine := lDDEngine.CreateSQLEngine;
    try
      AssertEquals('Import engine creates the MSSQL SQL engine', TFPDDMSSQLEngine.ClassName, lEngine.ClassName);
    finally
      lEngine.Free;
    end;
  finally
    lDDEngine.Free;
  end;
  AssertTrue('Engine imports foreign keys', ecForeignKeys in TSQLDBMSSQLDDEngine.EngineCapabilities);
  AssertTrue('Engine imports views', ecViews in TSQLDBMSSQLDDEngine.EngineCapabilities);
  AssertTrue('Engine imports triggers', ecTriggers in TSQLDBMSSQLDDEngine.EngineCapabilities);
  AssertTrue('Engine imports procedures', ecProcedures in TSQLDBMSSQLDDEngine.EngineCapabilities);
  AssertTrue('Engine imports comments', ecComments in TSQLDBMSSQLDDEngine.EngineCapabilities);
  AssertTrue('Engine imports domains', ecDomains in TSQLDBMSSQLDDEngine.EngineCapabilities);
  AssertTrue('Engine imports sequences', ecSequences in TSQLDBMSSQLDDEngine.EngineCapabilities);
  AssertFalse('Engine has no exceptions', ecExceptions in TSQLDBMSSQLDDEngine.EngineCapabilities);
end;


procedure TTestDDMSSQLSQL.TestCapabilities;

begin
  AssertTrue('Schemas', FEngine.SupportsSchemas);
  AssertTrue('Comments', FEngine.SupportsComments);
  AssertFalse('No expression indexes', FEngine.SupportsExpressionIndexes);
  AssertFalse('No IF NOT EXISTS', FEngine.SupportsIfNotExists);
  AssertTrue('Transactional DDL', FEngine.SupportsTransactionalDDL);
  AssertTrue('Identity', FEngine.SupportsIdentity);
  AssertTrue('Alias types are domains', FEngine.SupportsDomains);
  AssertFalse('No enum types', FEngine.SupportsEnumTypes);
  AssertTrue('Alter field type', FEngine.CanAlterFieldType);
  AssertTrue('Alter nullability', FEngine.CanAlterNullability);
  AssertEquals('Identifier length', 128, FEngine.MaxIdentifierLength);
  AssertEquals('Batch separator', LineEnding + 'GO', FEngine.StatementTerminator);
  AssertFalse('No SET TERM', FEngine.NeedsSetTerm);
  AssertTrue('USER is reserved', FEngine.IsReservedWord('user'));
  AssertTrue('KEY is reserved', FEngine.IsReservedWord('key'));
  AssertTrue('NONCLUSTERED is reserved', FEngine.IsReservedWord('nonclustered'));
  AssertFalse('NAME is not reserved', FEngine.IsReservedWord('name'));
  AssertFalse('STATUS is not reserved', FEngine.IsReservedWord('status'));
end;


procedure TTestDDMSSQLSQL.TestQuoting;

begin
  AssertEquals('Plain name', 'dd_customer', FEngine.IdentifierString('dd_customer'));
  AssertEquals('Mixed case is left alone', 'OrderLine', FEngine.IdentifierString('OrderLine'));
  AssertEquals('Reserved word', '[user]', FEngine.IdentifierString('user'));
  AssertEquals('Blank', '[order line]', FEngine.IdentifierString('order line'));
  AssertEquals('Embedded bracket', '[a]]b]', FEngine.QuoteIdentifier('a]b'));
end;


procedure TTestDDMSSQLSQL.TestTypeMap;

begin
  CheckType(ftString, 40, 0, 'VARCHAR(40)');
  CheckType(ftString, 0, 0, 'VARCHAR(MAX)');
  CheckType(ftString, 9000, 0, 'VARCHAR(MAX)');
  CheckType(ftWideString, 40, 0, 'NVARCHAR(40)');
  CheckType(ftWideString, 5000, 0, 'NVARCHAR(MAX)');
  CheckType(ftFixedChar, 8, 0, 'CHAR(8)');
  CheckType(ftFixedWideChar, 2, 0, 'NCHAR(2)');
  CheckType(ftSmallint, 0, 0, 'SMALLINT');
  CheckType(ftShortint, 0, 0, 'SMALLINT');
  CheckType(ftByte, 0, 0, 'TINYINT');
  CheckType(ftWord, 0, 0, 'INT');
  CheckType(ftInteger, 0, 0, 'INT');
  CheckType(ftLongWord, 0, 0, 'BIGINT');
  CheckType(ftLargeint, 0, 0, 'BIGINT');
  CheckType(ftBoolean, 0, 0, 'BIT');
  CheckType(ftFloat, 0, 0, 'FLOAT');
  CheckType(ftExtended, 0, 0, 'FLOAT');
  CheckType(ftSingle, 0, 0, 'REAL');
  CheckType(ftCurrency, 0, 0, 'MONEY');
  CheckType(ftBCD, 4, 12, 'NUMERIC(12,4)');
  CheckType(ftFMTBcd, 6, 30, 'NUMERIC(30,6)');
  CheckType(ftBCD, 0, 0, 'NUMERIC');
  CheckType(ftDate, 0, 0, 'DATE');
  CheckType(ftTime, 0, 0, 'TIME');
  CheckType(ftDateTime, 0, 0, 'DATETIME2');
  CheckType(ftTimeStamp, 0, 0, 'DATETIME2');
  CheckType(ftBlob, 0, 0, 'VARBINARY(MAX)');
  CheckType(ftBytes, 16, 0, 'BINARY(16)');
  CheckType(ftVarBytes, 16, 0, 'VARBINARY(16)');
  CheckType(ftGraphic, 0, 0, 'VARBINARY(MAX)');
  CheckType(ftMemo, 0, 0, 'VARCHAR(MAX)');
  CheckType(ftWideMemo, 0, 0, 'NVARCHAR(MAX)');
  CheckType(ftFmtMemo, 0, 0, 'VARCHAR(MAX)');
  CheckType(ftGuid, 38, 0, 'UNIQUEIDENTIFIER');
  CheckType(ftVariant, 0, 0, 'SQL_VARIANT');
end;


procedure TTestDDMSSQLSQL.TestNativeTypes;

begin
  CheckNative('int', ftInteger, 0, 0);
  CheckNative('smallint', ftSmallint, 0, 0);
  CheckNative('tinyint', ftByte, 0, 0);
  CheckNative('bigint', ftLargeint, 0, 0);
  CheckNative('bit', ftBoolean, 0, 0);
  CheckNative('real', ftSingle, 0, 0);
  CheckNative('float', ftFloat, 0, 0);
  CheckNative('float(24)', ftSingle, 0, 0);
  CheckNative('money', ftCurrency, 0, 0);
  CheckNative('numeric(12,4)', ftBCD, 4, 12);
  CheckNative('decimal(30,6)', ftFMTBcd, 6, 30);
  CheckNative('numeric', ftBCD, 0, 18);
  CheckNative('varchar(100)', ftString, 100, 0);
  CheckNative('varchar(max)', ftMemo, 0, 0);
  CheckNative('NVARCHAR(100)', ftWideString, 100, 0);
  CheckNative('nvarchar(max)', ftWideMemo, 0, 0);
  CheckNative('char(8)', ftFixedChar, 8, 0);
  CheckNative('nchar(2)', ftFixedWideChar, 2, 0);
  CheckNative('sysname', ftWideString, 128, 0);
  CheckNative('text', ftMemo, 0, 0);
  CheckNative('ntext', ftWideMemo, 0, 0);
  CheckNative('xml', ftWideMemo, 0, 0);
  CheckNative('varbinary(16)', ftVarBytes, 16, 0);
  CheckNative('varbinary(max)', ftBlob, 0, 0);
  CheckNative('binary(16)', ftBytes, 16, 0);
  CheckNative('image', ftBlob, 0, 0);
  CheckNative('rowversion', ftBytes, 8, 0);
  CheckNative('date', ftDate, 0, 0);
  CheckNative('time(3)', ftTime, 0, 0);
  CheckNative('datetime', ftDateTime, 0, 0);
  CheckNative('datetime2', ftDateTime, 0, 0);
  CheckNative('datetimeoffset(3)', ftDateTime, 0, 0);
  CheckNative('uniqueidentifier', ftGuid, 38, 0);
  CheckNative('sql_variant', ftVariant, 0, 0);
  CheckNative('geography', ftUnknown, 0, 0);
end;


procedure TTestDDMSSQLSQL.TestTypeDeclaration;

begin
  AssertEquals('nvarchar length is in characters', 'nvarchar(100)', MSSQLTypeDeclaration('nvarchar', 200, 0, 0));
  AssertEquals('nvarchar(max)', 'nvarchar(max)', MSSQLTypeDeclaration('nvarchar', -1, 0, 0));
  AssertEquals('varchar', 'varchar(10)', MSSQLTypeDeclaration('varchar', 10, 0, 0));
  AssertEquals('varbinary(max)', 'varbinary(max)', MSSQLTypeDeclaration('varbinary', -1, 0, 0));
  AssertEquals('numeric', 'numeric(12,4)', MSSQLTypeDeclaration('numeric', 9, 12, 4));
  AssertEquals('Default datetime2 scale is left out', 'datetime2', MSSQLTypeDeclaration('datetime2', 8, 27, 7));
  AssertEquals('Other datetime2 scale', 'datetime2(3)', MSSQLTypeDeclaration('datetime2', 7, 23, 3));
  AssertEquals('Double precision float', 'float', MSSQLTypeDeclaration('float', 8, 53, 0));
  AssertEquals('int', 'int', MSSQLTypeDeclaration('int', 4, 10, 0));
end;


procedure TTestDDMSSQLSQL.TestSplitModule;

var
  lHeader, lBody: string;

begin
  AssertTrue('View', MSSQLSplitModule('CREATE VIEW v (a, b) AS' + LineEnding + 'SELECT 1, 2', lHeader, lBody));
  AssertEquals('View header', 'CREATE VIEW v (a, b)', lHeader);
  AssertEquals('View body', 'SELECT 1, 2', lBody);
  MSSQLSplitModule('CREATE PROCEDURE p @a AS int, @b int = 1 /* AS */ -- AS' + LineEnding
    + 'WITH EXECUTE AS OWNER AS' + LineEnding + 'BEGIN SELECT ''AS'' END', lHeader, lBody);
  AssertEquals('Parameter AS, comments and EXECUTE AS are skipped', 'BEGIN SELECT ''AS'' END', lBody);
  MSSQLSplitModule('CREATE FUNCTION f (@a int) RETURNS @t TABLE (x int) AS BEGIN RETURN END', lHeader, lBody);
  AssertEquals('Table function body', 'BEGIN RETURN END', lBody);
  AssertEquals('Table function header', 'CREATE FUNCTION f (@a int) RETURNS @t TABLE (x int)', lHeader);
  AssertFalse('No AS', MSSQLSplitModule('SELECT 1', lHeader, lBody));
end;


procedure TTestDDMSSQLSQL.TestFieldDeclaration;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  with FDD.Domains.AddDomain('dd_d_code') do
    begin
    FieldType := ftString;
    Size := 10;
    Required := True;
    end;
  with FDD.Domains.AddDomain('dd_d_amount') do
    begin
    FieldType := ftBCD;
    Size := 2;
    Precision := 15;
    end;
  lTable := AddTable('dd_customer');
  lField := AddField(lTable, 'name', ftWideString, 100, 0, True);
  lField.Collation := 'Latin1_General_CS_AS';
  AssertEquals('Collation and NOT NULL',
    'ALTER TABLE dd_customer ADD name NVARCHAR(100) COLLATE Latin1_General_CS_AS NOT NULL', FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'is_active', ftBoolean, 0, 0, True);
  lField.DBDefault := '1';
  AssertEquals('Default', 'ALTER TABLE dd_customer ADD is_active BIT DEFAULT 1 NOT NULL', FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'email', ftString, 200);
  AssertEquals('Explicit NULL', 'ALTER TABLE dd_customer ADD email VARCHAR(200) NULL', FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'code', ftString, 10);
  lField.DomainName := 'dd_d_code';
  AssertEquals('NOT NULL alias type gives the nullability', 'ALTER TABLE dd_customer ADD code dd_d_code',
    FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'credit_limit', ftBCD, 2, 15);
  lField.DomainName := 'dd_d_amount';
  lField.DBDefault := '0';
  AssertEquals('Nullable alias type', 'ALTER TABLE dd_customer ADD credit_limit dd_d_amount DEFAULT 0 NULL',
    FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'user', ftMemo);
  AssertEquals('Reserved field name', 'ALTER TABLE dd_customer ADD [user] VARCHAR(MAX) NULL', FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'qty', ftInteger);
  lField.Constraint := 'qty > 0';
  AssertEquals('Field check', 'ALTER TABLE dd_customer ADD qty INT NULL CHECK (qty > 0)', FEngine.AddFieldSQL(lField));
end;


procedure TTestDDMSSQLSQL.TestIdentity;

var
  lField: TDDFieldDef;

begin
  lField := AddField(AddTable('dd_audit_log', 'dd_extra'), 'id', ftLargeint, 0, 0, True);
  lField.IdentityKind := ikAlways;
  lField.IdentityStart := 1000;
  lField.IdentityIncrement := 5;
  AssertEquals('Identity with seed and increment', 'ALTER TABLE dd_extra.dd_audit_log ADD id BIGINT IDENTITY(1000,5) NOT NULL',
    FEngine.AddFieldSQL(lField));
  lField := AddField(AddTable('dd_customer'), 'id', ftInteger, 0, 0, True);
  lField.IdentityKind := ikByDefault;
  lField.DBDefault := '0';
  AssertEquals('Identity by default, default seed and DBDefault left out',
    'ALTER TABLE dd_customer ADD id INT IDENTITY(1,1) NOT NULL', FEngine.AddFieldSQL(lField));
  lField := AddField(AddTable('t'), 'n', ftAutoInc);
  AssertEquals('Auto-increment type, never NULL', 'ALTER TABLE t ADD n INT IDENTITY(1,1)', FEngine.AddFieldSQL(lField));
  lField := AddField(AddTable('dd_order'), 'invoice_no', ftLargeint);
  lField.IdentityKind := ikSequenceTrigger;
  lField.SequenceName := 'dd_seq_invoice';
  AssertEquals('Sequence default', 'ALTER TABLE dd_order ADD invoice_no BIGINT DEFAULT NEXT VALUE FOR dd_seq_invoice NULL',
    FEngine.AddFieldSQL(lField));
end;


procedure TTestDDMSSQLSQL.TestComputedField;

var
  lField: TDDFieldDef;

begin
  lField := AddField(AddTable('dd_product'), 'price_incl', ftBCD, 6, 16);
  lField.ComputedExpression := '[price]*(1.21)';
  lField.ComputedStored := True;
  AssertEquals('Persisted computed column', 'ALTER TABLE dd_product ADD price_incl AS ([price]*(1.21)) PERSISTED',
    FEngine.AddFieldSQL(lField));
  lField.ComputedStored := False;
  lField.ComputedExpression := 'price * 2';
  AssertEquals('Virtual computed column', 'ALTER TABLE dd_product ADD price_incl AS (price * 2)',
    FEngine.AddFieldSQL(lField));
end;


procedure TTestDDMSSQLSQL.TestNativeTypeName;

var
  lField: TDDFieldDef;

begin
  lField := AddField(AddTable('dd_customer'), 'updated_at', ftDateTime);
  lField.DBTypeName := 'datetimeoffset';
  FDD.SourceDialect := 'PostgreSQL';
  AssertEquals('Native type of another dialect is mapped', 'ALTER TABLE dd_customer ADD updated_at DATETIME2 NULL',
    FEngine.AddFieldSQL(lField));
  FDD.SourceDialect := 'MSSQL';
  AssertEquals('Native type of an MSSQL dictionary is used', 'ALTER TABLE dd_customer ADD updated_at datetimeoffset NULL',
    FEngine.AddFieldSQL(lField));
  lField := AddField(FDD.Tables.TableByName('dd_customer'), 'email', ftString, 250);
  lField.DBTypeName := 'varchar(200)';
  AssertEquals('Native type that no longer matches the size is not used',
    'ALTER TABLE dd_customer ALTER COLUMN email VARCHAR(250) NULL', FEngine.AlterFieldTypeSQL(lField));
end;


procedure TTestDDMSSQLSQL.TestEnumField;

var
  lField: TDDFieldDef;
  lType: TDDUserTypeDef;

begin
  FDD.SourceDialect := 'PostgreSQL';
  lType := FDD.UserTypes.AddUserType('dd_t_status');
  lType.Values.CommaText := 'new,paid';
  lField := AddField(AddTable('dd_order'), 'status', ftString, 0, 0, True);
  lField.DBTypeName := 'dd_t_status';
  lField.DBDefault := '''new''';
  AssertEquals('Enum column uses the alias type with a check',
    'ALTER TABLE dd_order ADD status dd_t_status DEFAULT ''new'' NOT NULL CHECK (status IN (''new'', ''paid''))',
    FEngine.AddFieldSQL(lField));
  AssertEquals('Enum becomes an alias type', 'CREATE TYPE dd_t_status FROM VARCHAR(4)', FEngine.CreateUserTypeSQL(lType));
end;


procedure TTestDDMSSQLSQL.TestForeignDomain;

var
  lDomain: TDDDomainDef;
  lField: TDDFieldDef;

begin
  FDD.SourceDialect := 'Firebird';
  lDomain := FDD.Domains.AddDomain('dd_d_flag');
  lDomain.FieldType := ftSmallint;
  lDomain.Required := True;
  lDomain.DefaultExpression := '0';
  lDomain.CheckConstraint := 'VALUE IN (0, 1)';
  AssertEquals('Alias type keeps base type and nullability', 'CREATE TYPE dd_d_flag FROM SMALLINT NOT NULL',
    FEngine.CreateDomainSQL(lDomain));
  lField := AddField(AddTable('dd_customer'), 'is_vip', ftSmallint);
  lField.DomainName := 'dd_d_flag';
  AssertEquals('Domain default and check move to the column',
    'ALTER TABLE dd_customer ADD is_vip dd_d_flag DEFAULT 0 CHECK (is_vip IN (0, 1))', FEngine.AddFieldSQL(lField));
end;


procedure TTestDDMSSQLSQL.TestCreateTable;

var
  lTable: TDDTableDef;
  lIndex: TDDIndexDef;
  lSQL: string;

begin
  lTable := AddTable('dd_audit_log', 'dd_extra');
  with AddField(lTable, 'id', ftLargeint, 0, 0, True) do
    begin
    IdentityKind := ikAlways;
    IdentityStart := 1000;
    IdentityIncrement := 5;
    end;
  AddField(lTable, 'operation', ftFixedChar, 1, 0, True);
  AddField(lTable, 'logged_at', ftDateTime, 0, 0, True).DBDefault := 'sysdatetime()';
  lIndex := lTable.Indexes.AddIndex('pk_dd_audit_log');
  lIndex.Fields := 'id';
  lIndex.Options := [ixPrimary, ixUnique];
  lTable.PrimaryKeyConstraintName := 'pk_dd_audit_log';
  FEngine.TableDef := lTable;
  lSQL := FEngine.CreateTableSQL;
  AssertTrue('Qualified table name: ' + lSQL, Pos('CREATE TABLE dd_extra.dd_audit_log (', lSQL) > 0);
  AssertTrue('Identity column: ' + lSQL, Pos('id BIGINT IDENTITY(1000,5) NOT NULL,', lSQL) > 0);
  AssertTrue('Char column: ' + lSQL, Pos('operation CHAR(1) NOT NULL,', lSQL) > 0);
  AssertTrue('Default: ' + lSQL, Pos('logged_at DATETIME2 DEFAULT sysdatetime() NOT NULL,', lSQL) > 0);
  AssertTrue('Clustered primary key by default: ' + lSQL, Pos('CONSTRAINT pk_dd_audit_log PRIMARY KEY (id)', lSQL) > 0);
  lIndex.IndexMethod := 'NONCLUSTERED';
  lSQL := FEngine.CreateTableSQL;
  AssertTrue('Nonclustered primary key: ' + lSQL,
    Pos('CONSTRAINT pk_dd_audit_log PRIMARY KEY NONCLUSTERED (id)', lSQL) > 0);
end;


procedure TTestDDMSSQLSQL.TestCreateDomainAndTypes;

var
  lDomain: TDDDomainDef;
  lType: TDDUserTypeDef;

begin
  lDomain := FDD.Domains.AddDomain('dd_d_code');
  lDomain.FieldType := ftString;
  lDomain.Size := 10;
  lDomain.Required := True;
  AssertEquals('Alias type', 'CREATE TYPE dd_d_code FROM VARCHAR(10) NOT NULL', FEngine.CreateDomainSQL(lDomain));
  lDomain.DBTypeName := 'varchar(10)';
  FDD.SourceDialect := 'MSSQL';
  lDomain.SchemaName := 'dd_extra';
  lDomain.Required := False;
  AssertEquals('Native base type and schema', 'CREATE TYPE dd_extra.dd_d_code FROM varchar(10)',
    FEngine.CreateDomainSQL(lDomain));
  AssertEquals('Drop alias type', 'DROP TYPE dd_extra.dd_d_code', FEngine.DropDomainSQL(lDomain));
  lType := FDD.UserTypes.AddUserType('dd_pair');
  lType.Kind := utComposite;
  with lType.Fields.AddField('a') do
    begin
    FieldType := ftInteger;
    Required := True;
    end;
  with lType.Fields.AddField('b') do
    begin
    FieldType := ftString;
    Size := 10;
    end;
  AssertEquals('Table type', 'CREATE TYPE dd_pair AS TABLE (a INT NOT NULL, b VARCHAR(10) NULL)',
    FEngine.CreateUserTypeSQL(lType));
  lType := FDD.UserTypes.AddUserType('dd_money');
  lType.Kind := utAlias;
  lType.FieldType := ftBCD;
  lType.Size := 2;
  lType.Precision := 15;
  AssertEquals('Alias user type', 'CREATE TYPE dd_money FROM NUMERIC(15,2)', FEngine.CreateUserTypeSQL(lType));
  AssertEquals('Drop user type', 'DROP TYPE dd_money', FEngine.DropUserTypeSQL(lType));
  AssertEquals('Schema', 'CREATE SCHEMA dd_extra', FEngine.CreateSchemaSQL(FDD.Schemas.AddSchema('dd_extra')));
  AssertEquals('Role', 'CREATE ROLE dd_r_reader', FEngine.CreateRoleSQL(FDD.Roles.AddRole('dd_r_reader')));
  AssertEquals('No exceptions', '', FEngine.CreateExceptionSQL(FDD.Exceptions.AddException('dd_e')));
end;


procedure TTestDDMSSQLSQL.TestCreateSequence;

var
  lSeq: TDDSequenceDef;

begin
  lSeq := FDD.Sequences.AddSequence('dd_seq_invoice');
  lSeq.StartValue := 1000;
  lSeq.Increment := 10;
  AssertEquals('Plain sequence', 'CREATE SEQUENCE dd_seq_invoice START WITH 1000 INCREMENT BY 10',
    FEngine.CreateSequenceSQL(lSeq));
  lSeq := FDD.Sequences.AddSequence('dd_seq_ticket');
  lSeq.StartValue := 1;
  lSeq.Increment := 1;
  lSeq.MinValue := 1;
  lSeq.MaxValue := 999999;
  lSeq.Cycle := True;
  lSeq.CacheSize := 5;
  AssertEquals('All options',
    'CREATE SEQUENCE dd_seq_ticket START WITH 1 INCREMENT BY 1 MINVALUE 1 MAXVALUE 999999 CYCLE CACHE 5',
    FEngine.CreateSequenceSQL(lSeq));
  lSeq := FDD.Sequences.AddSequence('dd_gen');
  AssertEquals('Start without value begins at 1', 'CREATE SEQUENCE dd_gen START WITH 1', FEngine.CreateSequenceSQL(lSeq));
  lSeq.CacheSize := 1;
  AssertEquals('Cache size 1 is no cache', 'CREATE SEQUENCE dd_gen START WITH 1 NO CACHE', FEngine.CreateSequenceSQL(lSeq));
  lSeq.DataType := ftInteger;
  AssertEquals('Sequence with a data type', 'CREATE SEQUENCE dd_gen AS INT START WITH 1 NO CACHE',
    FEngine.CreateSequenceSQL(lSeq));
  lSeq.DataType := ftSmallint;
  AssertEquals('Smallint sequence', 'CREATE SEQUENCE dd_gen AS SMALLINT START WITH 1 NO CACHE',
    FEngine.CreateSequenceSQL(lSeq));
  lSeq.DataType := ftUnknown;
  AssertEquals('Restart', 'ALTER SEQUENCE dd_gen RESTART WITH 42', FEngine.SetSequenceValueSQL(lSeq, 42));
  AssertEquals('Drop', 'DROP SEQUENCE dd_gen', FEngine.DropSequenceSQL(lSeq));
end;


procedure TTestDDMSSQLSQL.TestCreateIndex;

var
  lTable: TDDTableDef;
  lIndex: TDDIndexDef;

begin
  lTable := AddTable('dd_order');
  lIndex := lTable.Indexes.AddIndex('ix_dd_order_date_desc');
  lIndex.Fields := 'order_date';
  lIndex.DescFields := 'order_date';
  lIndex.Options := [ixDescending];
  AssertEquals('Descending', 'CREATE INDEX ix_dd_order_date_desc ON dd_order (order_date DESC)',
    FEngine.CreateIndexSQL(lIndex));
  lIndex := lTable.Indexes.AddIndex('ix_dd_order_open');
  lIndex.Fields := 'customer_id';
  lIndex.WhereClause := '[status]<>''cancelled''';
  AssertEquals('Filtered', 'CREATE INDEX ix_dd_order_open ON dd_order (customer_id) WHERE [status]<>''cancelled''',
    FEngine.CreateIndexSQL(lIndex));
  lIndex := lTable.Indexes.AddIndex('ux_dd_order');
  lIndex.Fields := 'order_year;order_no';
  lIndex.Options := [ixUnique];
  lIndex.IndexMethod := 'CLUSTERED';
  lIndex.Source := 'CREATE UNIQUE CLUSTERED INDEX [ux_dd_order] ON [dbo].[dd_order] ([order_year], [order_no])'
    + ' INCLUDE ([status], [my col])';
  AssertEquals('Clustered with included columns from an old source',
    'CREATE UNIQUE CLUSTERED INDEX ux_dd_order ON dd_order (order_year, order_no) INCLUDE (status, [my col])',
    FEngine.CreateIndexSQL(lIndex));
  lIndex.IncludedFields := 'total';
  AssertEquals('Included fields win over the source',
    'CREATE UNIQUE CLUSTERED INDEX ux_dd_order ON dd_order (order_year, order_no) INCLUDE (total)',
    FEngine.CreateIndexSQL(lIndex));
  lIndex.Source := '';
  lIndex.IncludedFields := 'status;my col';
  AssertEquals('Included fields',
    'CREATE UNIQUE CLUSTERED INDEX ux_dd_order ON dd_order (order_year, order_no) INCLUDE (status, [my col])',
    FEngine.CreateIndexSQL(lIndex));
  lIndex := lTable.Indexes.AddIndex('ix_expr');
  lIndex.Options := [ixExpression];
  lIndex.Expression := 'LOWER(email)';
  try
    FEngine.CreateIndexSQL(lIndex);
    Fail('An expression index raises EDataDict');
  except
    on E: EDataDict do
      AssertTrue('Message names the index: ' + E.Message, Pos('ix_expr', E.Message) > 0);
  end;
  AssertEquals('Drop', 'DROP INDEX ix_dd_order_open ON dd_order',
    FEngine.DropIndexSQL(lTable.Indexes.IndexByName('ix_dd_order_open')));
end;


procedure TTestDDMSSQLSQL.TestScriptExpressionIndex;

var
  lBuilder: TDDScriptBuilder;
  lStatements: TStringList;
  lIndex: Integer;
  lFound: Boolean;

begin
  with AddTable('dd_customer').Indexes.AddIndex('ix_expr') do
    begin
    Options := [ixExpression];
    Expression := 'LOWER(email)';
    end;
  FDD.Tables.TableByName('dd_customer').AddField('email').FieldType := ftString;
  lBuilder := TDDScriptBuilder.Create(nil);
  lStatements := TStringList.Create;
  try
    lBuilder.Dictionary := FDD;
    lBuilder.Engine := FEngine;
    lBuilder.Options := [soTables, soIndexes];
    lBuilder.CreateStatements(lStatements);
    AssertEquals('Only the table is executed: ' + lStatements.Text, 1, lStatements.Count);
    lFound := False;
    for lIndex := 0 to lBuilder.Statements.Count - 1 do
      with lBuilder.Statements[lIndex] do
        if (Kind = skComment) and (Pos('ix_expr', SQL) > 0) then
          lFound := True;
    AssertTrue('Expression index reported as a comment', lFound);
  finally
    lStatements.Free;
    lBuilder.Free;
  end;
end;


procedure TTestDDMSSQLSQL.TestCreateForeignKey;

var
  lKey: TDDForeignKeyDef;

begin
  AddTable('dd_customer', 'dd_extra');
  lKey := AddTable('dd_order').ForeignKeys.AddForeignKey('fk_dd_order_customer');
  lKey.KeyFields := 'customer_id';
  lKey.ReferencesTable := 'dd_customer';
  lKey.ReferencedFields := 'id';
  lKey.OnDelete := faNoAction;
  lKey.OnUpdate := faCascade;
  AssertEquals('Actions and referenced schema',
    'ALTER TABLE dd_order ADD CONSTRAINT fk_dd_order_customer FOREIGN KEY (customer_id) REFERENCES'
    + ' dd_extra.dd_customer (id) ON DELETE NO ACTION ON UPDATE CASCADE', FEngine.CreateForeignKeySQL(lKey));
  lKey.OnDelete := faRestrict;
  lKey.OnUpdate := faNone;
  lKey.MatchType := 'FULL';
  lKey.Deferrable := dfInitiallyDeferred;
  AssertEquals('RESTRICT becomes NO ACTION, no MATCH or DEFERRABLE',
    'ALTER TABLE dd_order ADD CONSTRAINT fk_dd_order_customer FOREIGN KEY (customer_id) REFERENCES'
    + ' dd_extra.dd_customer (id) ON DELETE NO ACTION', FEngine.CreateForeignKeySQL(lKey));
  AssertEquals('Drop', 'ALTER TABLE dd_order DROP CONSTRAINT fk_dd_order_customer', FEngine.DropForeignKeySQL(lKey));
end;


procedure TTestDDMSSQLSQL.TestCreateConstraints;

var
  lTable: TDDTableDef;

begin
  lTable := AddTable('dd_product');
  lTable.CheckConstraints.AddCheckConstraint('ck_price').Expression := 'price >= 0';
  AssertEquals('Check', 'ALTER TABLE dd_product ADD CONSTRAINT ck_price CHECK (price >= 0)',
    FEngine.CreateCheckConstraintSQL(lTable.CheckConstraints[0]));
  lTable.CheckConstraints[0].Expression := '[price]>=(0)';
  AssertEquals('Check with imported expression', 'ALTER TABLE dd_product ADD CONSTRAINT ck_price CHECK ([price]>=(0))',
    FEngine.CreateCheckConstraintSQL(lTable.CheckConstraints[0]));
  with lTable.UniqueConstraints.AddUniqueConstraint('uq_desc') do
    Fields := 'description';
  AssertEquals('Unique', 'ALTER TABLE dd_product ADD CONSTRAINT uq_desc UNIQUE (description)',
    FEngine.CreateUniqueConstraintSQL(lTable.UniqueConstraints[0]));
  AssertEquals('Drop constraint', 'ALTER TABLE dd_product DROP CONSTRAINT uq_desc',
    FEngine.DropConstraintSQL('dd_product', 'uq_desc'));
end;


procedure TTestDDMSSQLSQL.TestCreateView;

var
  lView: TDDViewDef;

begin
  lView := FDD.Views.AddView('dd_v_order_total');
  lView.ColumnNames := 'order_year;order_no';
  lView.Source := 'SELECT order_year, order_no FROM dd_order';
  AssertEquals('View', 'CREATE VIEW dd_v_order_total (order_year, order_no) AS' + LineEnding
    + 'SELECT order_year, order_no FROM dd_order', FEngine.CreateViewSQL(lView));
  lView.CheckOption := vcLocal;
  lView.SchemaName := 'dd_extra';
  AssertEquals('Check option', 'CREATE VIEW dd_extra.dd_v_order_total (order_year, order_no) AS' + LineEnding
    + 'SELECT order_year, order_no FROM dd_order' + LineEnding + 'WITH CHECK OPTION', FEngine.CreateViewSQL(lView));
  AssertEquals('Drop', 'DROP VIEW dd_extra.dd_v_order_total', FEngine.DropViewSQL(lView));
end;


procedure TTestDDMSSQLSQL.TestCreateProcedure;

var
  lProc: TDDProcedureDef;

begin
  FDD.SourceDialect := 'MSSQL';
  lProc := FDD.Procedures.AddProcedure('dd_p_add_line');
  with lProc.Params.AddParam('@a_order_year') do
    begin
    FieldType := ftSmallint;
    DBTypeName := 'smallint';
    end;
  with lProc.Params.AddParam('a_code') do
    begin
    FieldType := ftFixedChar;
    Size := 8;
    DefaultValue := '''X''';
    end;
  with lProc.Params.AddParam('@a_count') do
    begin
    FieldType := ftInteger;
    Direction := pdOut;
    end;
  lProc.Body := 'BEGIN' + LineEnding + '  SET NOCOUNT ON;' + LineEnding + 'END';
  AssertEquals('Procedure', 'CREATE PROCEDURE dd_p_add_line @a_order_year smallint, @a_code CHAR(8) = ''X'','
    + ' @a_count INT OUTPUT' + LineEnding + 'AS' + LineEnding + 'BEGIN' + LineEnding + '  SET NOCOUNT ON;' + LineEnding
    + 'END', FEngine.CreateProcedureSQL(lProc));
  lProc.Params.Clear;
  lProc.SchemaName := 'dd_extra';
  AssertEquals('Procedure without parameters', 'CREATE PROCEDURE dd_extra.dd_p_add_line' + LineEnding + 'AS'
    + LineEnding + lProc.Body, FEngine.CreateProcedureSQL(lProc));
  AssertEquals('Drop', 'DROP PROCEDURE dd_extra.dd_p_add_line', FEngine.DropProcedureSQL(lProc));
end;


procedure TTestDDMSSQLSQL.TestCreateFunction;

var
  lProc: TDDProcedureDef;

begin
  FDD.SourceDialect := 'MSSQL';
  lProc := FDD.Procedures.AddProcedure('dd_f_order_total');
  lProc.Kind := pkFunction;
  lProc.ReturnType := 'numeric(15,2)';
  lProc.ReturnFieldType := ftBCD;
  with lProc.Params.AddParam('@a_order_year') do
    FieldType := ftSmallint;
  lProc.Body := 'BEGIN RETURN 0 END';
  AssertEquals('Scalar function', 'CREATE FUNCTION dd_f_order_total (@a_order_year SMALLINT)' + LineEnding
    + 'RETURNS numeric(15,2)' + LineEnding + 'AS' + LineEnding + 'BEGIN RETURN 0 END', FEngine.CreateProcedureSQL(lProc));
  FDD.SourceDialect := 'PostgreSQL';
  lProc.ReturnType := 'numeric';
  AssertEquals('Return type of another dialect is mapped', 'CREATE FUNCTION dd_f_order_total (@a_order_year SMALLINT)'
    + LineEnding + 'RETURNS NUMERIC' + LineEnding + 'AS' + LineEnding + 'BEGIN RETURN 0 END',
    FEngine.CreateProcedureSQL(lProc));
  AssertEquals('Drop', 'DROP FUNCTION dd_f_order_total', FEngine.DropProcedureSQL(lProc));
end;


procedure TTestDDMSSQLSQL.TestCreateTrigger;

var
  lTrigger: TDDTriggerDef;

begin
  AddTable('dd_audit_log', 'dd_extra');
  lTrigger := FDD.Triggers.AddTrigger('dd_tr_audit', 'dd_audit_log');
  lTrigger.Timing := trAfter;
  lTrigger.Events := [teInsert, teUpdate, teDelete];
  lTrigger.ForEachRow := False;
  lTrigger.Body := 'BEGIN' + LineEnding + '  SET NOCOUNT ON;' + LineEnding + 'END';
  AssertEquals('After trigger in the schema of its table', 'CREATE TRIGGER dd_extra.dd_tr_audit ON dd_extra.dd_audit_log'
    + ' AFTER INSERT, UPDATE, DELETE' + LineEnding + 'AS' + LineEnding + lTrigger.Body, FEngine.CreateTriggerSQL(lTrigger));
  lTrigger := FDD.Triggers.AddTrigger('dd_tr_view', 'dd_v');
  lTrigger.Timing := trInsteadOf;
  lTrigger.Events := [teInsert];
  lTrigger.Body := 'RETURN';
  AssertEquals('Instead of trigger', 'CREATE TRIGGER dd_tr_view ON dd_v INSTEAD OF INSERT' + LineEnding + 'AS'
    + LineEnding + 'RETURN', FEngine.CreateTriggerSQL(lTrigger));
  AssertEquals('Drop in the schema of its table', 'DROP TRIGGER dd_extra.dd_tr_audit',
    FEngine.DropTriggerSQL(FDD.Triggers.FindTrigger('dd_tr_audit')));
end;


procedure TTestDDMSSQLSQL.TestComments;

const
  TableArgs = '@level0type = N''SCHEMA'', @level0name = N''dbo'', @level1type = N''TABLE'', @level1name = N''dd_customer''';

var
  lSQL: string;

begin
  AssertEquals('Table',
    'IF EXISTS (SELECT 1 FROM sys.fn_listextendedproperty(N''MS_Description'', N''SCHEMA'', N''dbo'', N''TABLE'','
    + ' N''dd_customer'', NULL, NULL))' + LineEnding
    + '  EXEC sys.sp_updateextendedproperty @name = N''MS_Description'', @value = N''Customers'', ' + TableArgs + LineEnding
    + 'ELSE' + LineEnding
    + '  EXEC sys.sp_addextendedproperty @name = N''MS_Description'', @value = N''Customers'', ' + TableArgs,
    FEngine.CreateCommentSQL(otTable, 'dd_customer', 'Customers'));
  AssertEquals('Empty comment drops the property',
    'IF EXISTS (SELECT 1 FROM sys.fn_listextendedproperty(N''MS_Description'', N''SCHEMA'', N''dd_extra'','
    + ' N''TABLE'', N''dd_audit_log'', N''COLUMN'', N''id''))' + LineEnding
    + '  EXEC sys.sp_dropextendedproperty @name = N''MS_Description'', @level0type = N''SCHEMA'','
    + ' @level0name = N''dd_extra'', @level1type = N''TABLE'', @level1name = N''dd_audit_log'','
    + ' @level2type = N''COLUMN'', @level2name = N''id''',
    FEngine.CreateCommentSQL(otField, 'dd_extra.dd_audit_log.id', ''));
  lSQL := FEngine.CreateCommentSQL(otField, 'dd_customer.name', 'Customer''s name');
  AssertTrue('Column of a table in the default schema: ' + lSQL,
    Pos('@level1name = N''dd_customer'', @level2type = N''COLUMN'', @level2name = N''name''', lSQL) > 0);
  AssertTrue('Quoted comment: ' + lSQL, Pos('@value = N''Customer''''s name''', lSQL) > 0);
  lSQL := FEngine.CreateCommentSQL(otCheckConstraintDef, 'dd_product.ck_price', 'Price');
  AssertTrue('Constraint: ' + lSQL, Pos('@level2type = N''CONSTRAINT'', @level2name = N''ck_price''', lSQL) > 0);
  lSQL := FEngine.CreateCommentSQL(otViewDef, 'dd_v', 'V');
  AssertTrue('View: ' + lSQL, Pos('@level1type = N''VIEW'', @level1name = N''dd_v''', lSQL) > 0);
  lSQL := FEngine.CreateCommentSQL(otSequenceDef, 'dd_seq', 'S');
  AssertTrue('Sequence: ' + lSQL, Pos('@level1type = N''SEQUENCE''', lSQL) > 0);
  lSQL := FEngine.CreateCommentSQL(otDomainDef, 'dd_d_code', 'D');
  AssertTrue('Alias type: ' + lSQL, Pos('@level1type = N''TYPE''', lSQL) > 0);
  lSQL := FEngine.CreateCommentSQL(otSchemaDef, 'dd_extra', 'X');
  AssertTrue('Schema: ' + lSQL, Pos('N''SCHEMA'', N''dd_extra'', NULL, NULL, NULL, NULL', lSQL) > 0);
  AssertTrue('Schema has no level 1: ' + lSQL, Pos('@level1type', lSQL) = 0);
  lSQL := FEngine.CreateCommentSQL(otProcedureDef, 'dd_f_order_total', 'Total');
  AssertTrue('Routine kind looked up: ' + lSQL, Pos('DECLARE @dd_type varchar(128) = CASE WHEN OBJECTPROPERTY('
    + 'OBJECT_ID(N''[dbo].[dd_f_order_total]''), ''IsProcedure'') = 1 THEN ''PROCEDURE'' ELSE ''FUNCTION'' END;', lSQL) = 1);
  AssertTrue('Routine level 1 type: ' + lSQL, Pos('@level1type = @dd_type', lSQL) > 0);
  AssertEquals('Index comments need the table', '', FEngine.CreateCommentSQL(otIndexDef, 'ix_dd', 'I'));
  AssertEquals('Trigger comments need the table', '', FEngine.CreateCommentSQL(otTriggerDef, 'dd_tr', 'T'));
end;


procedure TTestDDMSSQLSQL.TestGrants;

var
  lGrant: TDDGrantDef;

begin
  AddTable('dd_audit_log', 'dd_extra');
  lGrant := FDD.Grants.AddGrant(otTable, 'dd_audit_log', 'dd_r_reader');
  lGrant.Privileges := [gpSelect, gpInsert];
  AssertEquals('Table in a schema', 'GRANT SELECT, INSERT ON dd_extra.dd_audit_log TO dd_r_reader',
    FEngine.CreateGrantSQL(lGrant));
  lGrant.FieldNames := 'table_name;operation';
  lGrant.WithGrantOption := True;
  AssertEquals('Columns and grant option',
    'GRANT SELECT, INSERT ON dd_extra.dd_audit_log (table_name, operation) TO dd_r_reader WITH GRANT OPTION',
    FEngine.CreateGrantSQL(lGrant));
  AssertEquals('Revoke', 'REVOKE SELECT, INSERT ON dd_extra.dd_audit_log (table_name, operation) FROM dd_r_reader CASCADE',
    FEngine.RevokeGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otProcedureDef, 'dd_p_add_line', 'dd_r_reader');
  lGrant.Privileges := [gpExecute];
  AssertEquals('Procedure', 'GRANT EXECUTE ON dd_p_add_line TO dd_r_reader', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otSchemaDef, 'dd_extra', 'dd_r_reader');
  lGrant.Privileges := [gpSelect];
  AssertEquals('Schema', 'GRANT SELECT ON SCHEMA::dd_extra TO dd_r_reader', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otDomainDef, 'dd_d_code', 'dd_r_reader');
  lGrant.Privileges := [gpReferences];
  AssertEquals('Alias type', 'GRANT REFERENCES ON TYPE::dd_d_code TO dd_r_reader', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otTable, 'dd_x', 'dd_r_reader');
  lGrant.Privileges := [gpTruncate];
  AssertEquals('Privileges SQL Server does not have give no statement', '', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otRoleDef, 'dd_r_reader', 'dd_user');
  AssertEquals('Role membership', 'ALTER ROLE dd_r_reader ADD MEMBER dd_user', FEngine.CreateGrantSQL(lGrant));
  AssertEquals('Role membership revoke', 'ALTER ROLE dd_r_reader DROP MEMBER dd_user', FEngine.RevokeGrantSQL(lGrant));
end;


procedure TTestDDMSSQLSQL.TestAlterTable;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;
  lSQL: string;

begin
  lTable := AddTable('dd_customer');
  lField := AddField(lTable, 'email', ftString, 250, 0, True);
  AssertEquals('Alter type with nullability', 'ALTER TABLE dd_customer ALTER COLUMN email VARCHAR(250) NOT NULL',
    FEngine.AlterFieldTypeSQL(lField));
  lField.Required := False;
  AssertEquals('Alter nullability repeats the type', 'ALTER TABLE dd_customer ALTER COLUMN email VARCHAR(250) NULL',
    FEngine.AlterFieldNullSQL(lField));
  AssertEquals('Rename column', 'EXEC sp_rename N''dd_customer.email'', N''mail'', N''COLUMN''',
    FEngine.RenameFieldSQL(lField, 'mail'));
  AssertEquals('Rename table', 'EXEC sp_rename N''dd_customer'', N''dd_client''', FEngine.RenameTableSQL(lTable, 'dd_client'));
  AssertEquals('Drop column without default', 'ALTER TABLE dd_customer DROP COLUMN email', FEngine.DropFieldSQL(lField));
  lField := AddField(lTable, 'is_active', ftBoolean, 0, 0, True);
  lField.DBDefault := '1';
  lSQL := FEngine.DropFieldSQL(lField);
  AssertTrue('Drop column drops the default constraint first: ' + lSQL,
    Pos('WHERE dc.parent_object_id = OBJECT_ID(N''dd_customer'') AND c.name = N''is_active'';', lSQL) > 0);
  AssertTrue('Dynamic drop of the constraint: ' + lSQL,
    Pos('IF @dd_default IS NOT NULL EXEC (N''ALTER TABLE dd_customer DROP CONSTRAINT ['' + @dd_default + N'']'');', lSQL) > 0);
  AssertTrue('Drop column at the end: ' + lSQL, EndsWith(lSQL, LineEnding + 'ALTER TABLE dd_customer DROP COLUMN is_active'));
  lSQL := FEngine.AlterFieldDefaultSQL(lField);
  AssertTrue('New default after dropping the old one: ' + lSQL,
    EndsWith(lSQL, LineEnding + 'ALTER TABLE dd_customer ADD DEFAULT 1 FOR is_active'));
  lField.DBDefault := '';
  lSQL := FEngine.AlterFieldDefaultSQL(lField);
  AssertTrue('Removing the default only drops it: ' + lSQL, Pos('ADD DEFAULT', lSQL) = 0);
  AssertTrue('Removing the default ends with the dynamic drop: ' + lSQL, lSQL[Length(lSQL)] = ';');
end;


procedure TTestDDMSSQLSQL.TestDrops;

var
  lTable: TDDTableDef;

begin
  lTable := AddTable('dd_audit_log', 'dd_extra');
  AssertEquals('Table', 'DROP TABLE dd_extra.dd_audit_log', FEngine.DropTableSQL(lTable));
  AssertEquals('Schema', 'DROP SCHEMA dd_extra', FEngine.DropSchemaSQL(FDD.Schemas.AddSchema('dd_extra')));
  AssertEquals('Role', 'DROP ROLE dd_r_reader', FEngine.DropRoleSQL(FDD.Roles.AddRole('dd_r_reader')));
end;


procedure TTestDDMSSQLSQL.TestScriptBatches;

var
  lBuilder: TDDScriptBuilder;
  lScript: TStringList;
  lTable: TDDTableDef;
  lIndex, lGo: Integer;

begin
  FDD.Schemas.AddSchema('dd_extra');
  lTable := AddTable('dd_t', 'dd_extra');
  AddField(lTable, 'id', ftInteger, 0, 0, True);
  with FDD.Views.AddView('dd_v') do
    Source := 'SELECT id FROM dd_extra.dd_t';
  with FDD.Procedures.AddProcedure('dd_p') do
    Body := 'BEGIN' + LineEnding + '  SELECT 1;' + LineEnding + 'END';
  lScript := TStringList.Create;
  lBuilder := TDDScriptBuilder.Create(nil);
  try
    lBuilder.Dictionary := FDD;
    lBuilder.Engine := FEngine;
    lBuilder.CreateScript(lScript);
    lGo := 0;
    for lIndex := 0 to lScript.Count - 1 do
      if lScript[lIndex] = 'GO' then
        Inc(lGo);
    AssertEquals('Each statement ends its batch: ' + lScript.Text, lBuilder.Statements.Count, lGo);
    AssertEquals('Script ends with GO', 'GO', lScript[lScript.Count - 1]);
    AssertEquals('Schema first', 'CREATE SCHEMA dd_extra', lScript[0]);
    AssertEquals('Then its batch separator', 'GO', lScript[1]);
    AssertTrue('Procedure body keeps its semicolons: ' + lScript.Text, lScript.IndexOf('  SELECT 1;') > 0);
  finally
    lBuilder.Free;
    lScript.Free;
  end;
end;


procedure TTestDDMSSQLSQL.TestSybaseFallback;

var
  lEngine: TSQLDBMSSQLDDEngine;
  lConnection: TSybaseConnection;
  lList: TStringList;
  lTable: TDDTableDef;

begin
  lList := TStringList.Create;
  lConnection := TSybaseConnection.Create(nil);
  lEngine := TSQLDBMSSQLDDEngine.Create(nil);
  try
    lEngine.AttachConnection(lConnection, nil);
    AssertTrue('Sybase connection is detected', lEngine.IsSybase);
    AssertEquals('No sys.views on Sybase', 0, lEngine.GetViewList(lList));
    AssertEquals('No sys.sequences on Sybase', 0, lEngine.GetSequenceList(lList));
    AssertEquals('No sys.procedures on Sybase', 0, lEngine.GetProcedureList(lList));
    lTable := FDD.Tables.AddTable('t');
    AssertEquals('No sys.indexes on Sybase', 0, lEngine.ImportIndexes(lTable));
    AssertEquals('No sys.foreign_keys on Sybase', 0, lEngine.ImportForeignKeys(lTable));
  finally
    lEngine.Free;
    lConnection.Free;
    lList.Free;
  end;
end;


{ TTestDDMSSQLImport }

function TTestDDMSSQLImport.Connector: TSQLDBConnector;

begin
  Result := DBConnector as TSQLDBConnector;
end;


procedure TTestDDMSSQLImport.CheckMSSQL;

begin
  if SQLServerType <> ssMSSQL then
    Ignore('SQL Server import tests need an SQL Server connection');
end;


procedure TTestDDMSSQLImport.SetUp;

begin
  inherited SetUp;
  FExtraDrops := TStringList.Create;
  FDD := TFPDataDictionary.Create;
  if SQLServerType <> ssMSSQL then
    Exit;
  with Connector do
    LoadDDFixture(Connection, Transaction, SQLServerType);
  ExecSQL(MSSQLSessionOptions);
  FEngine := TSQLDBMSSQLDDEngine.Create(nil);
  FEngine.AttachConnection(Connector.Connection, Connector.Transaction);
end;


procedure TTestDDMSSQLImport.TearDown;

var
  lIndex: Integer;

begin
  FreeAndNil(FEngine);
  if SQLServerType = ssMSSQL then
    with Connector do
      begin
      if Transaction.Active then
        Transaction.Rollback;
      for lIndex := FExtraDrops.Count - 1 downto 0 do
        try
          ExecSQL(FExtraDrops[lIndex]);
        except
          on E: EDatabaseError do
            if Transaction.Active then
              Transaction.Rollback;
        end;
      DropDDFixture(Connection, Transaction, SQLServerType);
      end;
  FreeAndNil(FDD);
  FreeAndNil(FExtraDrops);
  inherited TearDown;
end;


procedure TTestDDMSSQLImport.ExecSQL(const aSQL: string);

begin
  with Connector do
    begin
    if not Transaction.Active then
      Transaction.StartTransaction;
    Connection.ExecuteDirect(aSQL, Transaction);
    Transaction.Commit;
    end;
end;


procedure TTestDDMSSQLImport.CreateExtra(const aCreateSQL, aDropSQL: string);

begin
  FExtraDrops.Add(aDropSQL);
  ExecSQL(aCreateSQL);
end;


procedure TTestDDMSSQLImport.Import(aOptions: TDDImportOptions);

begin
  FDD.Clear;
  FEngine.ImportDatadict(FDD, aOptions, False);
end;


procedure TTestDDMSSQLImport.DoCompareValue(aSender: TObject; const aPath, aPropName: string; aExpected,
  aActual: TObject; const aExpectedValue, aActualValue: string; var aEqual: Boolean);

begin
  if aEqual then
    Exit;
  if aPropName = 'SchemaName' then
    aEqual := (aExpectedValue = '') and (aActualValue = 'dbo')
  else if TDDDictionaryComparer(aSender).SourceProperties.IndexOf(aPropName) >= 0 then
    aEqual := MSNormalizeExpression(aExpectedValue) = MSNormalizeExpression(aActualValue);
end;


// True if the item belongs to the fixture or to the extra test objects: its name starts with dd_.
function IsFixtureItem(aItem: TCollectionItem): Boolean;

var
  lName: string;
  lPos: Integer;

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
  lPos := LastDelimiter('.', lName);
  Result := SameText(Copy(lName, lPos + 1, 3), 'dd_');
end;


// Remove the objects of other tests sharing the database.
procedure RemoveForeignObjects(aDD: TFPDataDictionary);

  procedure Prune(aCollection: TCollection);

  var
    lIndex: Integer;

  begin
    for lIndex := aCollection.Count - 1 downto 0 do
      if not IsFixtureItem(aCollection.Items[lIndex]) then
        aCollection.Items[lIndex].Free;
  end;

begin
  Prune(aDD.Schemas);
  Prune(aDD.Tables);
  Prune(aDD.Sequences);
  Prune(aDD.Domains);
  Prune(aDD.UserTypes);
  Prune(aDD.Views);
  Prune(aDD.Procedures);
  Prune(aDD.Triggers);
  Prune(aDD.Roles);
  Prune(aDD.Grants);
end;


procedure TTestDDMSSQLImport.DoIgnoreItem(aSender: TObject; const aPath: string; aItem: TCollectionItem;
  aMissing: Boolean; var aIgnore: Boolean);

begin
  if not (aIgnore or aMissing) and (Pos('].', aPath) = 0) then
    aIgnore := not IsFixtureItem(aItem);
end;


procedure TTestDDMSSQLImport.TestImportMatchesReference;

var
  lExpected: TFPDataDictionary;
  lComparer: TDDDictionaryComparer;

begin
  CheckMSSQL;
  Import;
  lExpected := TFPDataDictionary.Create;
  lComparer := TDDDictionaryComparer.Create;
  try
    BuildDDReference(lExpected, ssMSSQL);
    lComparer.AddImportIgnores(ssMSSQL);
    lComparer.OnCompareValue := @DoCompareValue;
    lComparer.OnIgnoreItem := @DoIgnoreItem;
    AssertDictionariesEqual('Import of the SQL Server fixture', lExpected, FDD, lComparer);
  finally
    lComparer.Free;
    lExpected.Free;
  end;
end;


procedure TTestDDMSSQLImport.TestSourceInfo;

begin
  CheckMSSQL;
  Import([ioTables, ioFields]);
  AssertEquals('Source dialect', 'MSSQL', FDD.SourceDialect);
  AssertTrue('Source version is a number: ' + FDD.SourceVersion,
    (FDD.SourceVersion <> '') and (FDD.SourceVersion[1] in ['1'..'9']) and (Pos('.', FDD.SourceVersion) > 0));
  AssertEquals('Engine reports the same version', FDD.SourceVersion, FEngine.ServerVersion);
  AssertEquals('Base class reports the version', FDD.SourceVersion, TFPDDEngine(FEngine).ServerVersion);
  AssertFalse('Not a Sybase connection', FEngine.IsSybase);
end;


procedure TTestDDMSSQLImport.TestSchemaNames;

begin
  CheckMSSQL;
  Import;
  AssertEquals('Second schema', 'dd_extra', FDD.Tables.TableByName('dd_audit_log').SchemaName);
  AssertEquals('Default schema table', 'dbo', FDD.Tables.TableByName('dd_customer').SchemaName);
  AssertEquals('View', 'dbo', FDD.Views.ViewByName('dd_v_order_total').SchemaName);
  AssertEquals('Procedure', 'dbo', FDD.Procedures.ProcedureByName('dd_p_add_line').SchemaName);
  AssertEquals('Sequence', 'dbo', FDD.Sequences.SequenceByName('dd_seq_ticket').SchemaName);
  AssertEquals('Domain', 'dbo', FDD.Domains.DomainByName('dd_d_code').SchemaName);
  AssertNull('The dbo schema is not imported', FDD.Schemas.FindSchema('dbo'));
  AssertNotNull('Second schema is imported', FDD.Schemas.FindSchema('dd_extra'));
end;


procedure TTestDDMSSQLImport.TestFields;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  CheckMSSQL;
  Import;
  lTable := FDD.Tables.TableByName('dd_customer');
  lField := lTable.Fields.FieldByName('name');
  AssertEquals('Collation', 'Latin1_General_CS_AS', lField.Collation);
  AssertEquals('Comment', 'Customer display name', lField.Comment);
  AssertEquals('Native type', 'nvarchar(100)', lField.DBTypeName);
  AssertTrue('Wide string', lField.FieldType = ftWideString);
  AssertEquals('Size in characters', 100, lField.Size);
  AssertTrue('Required', lField.Required);
  AssertEquals('Database collation is left out', '', lTable.Fields.FieldByName('email').Collation);
  lField := lTable.Fields.FieldByName('id');
  AssertTrue('Identity', lField.IdentityKind = ikAlways);
  AssertEquals('Identity seed', 1, lField.IdentityStart);
  AssertEquals('Identity increment', 1, lField.IdentityIncrement);
  lField := lTable.Fields.FieldByName('code');
  AssertEquals('Alias type', 'dd_d_code', lField.DomainName);
  AssertTrue('Alias base type', lField.FieldType = ftString);
  AssertEquals('Alias base size', 10, lField.Size);
  AssertFalse('NOT NULL comes from the alias type', lField.Required);
  AssertEquals('Time zone type', 'datetimeoffset', lTable.Fields.FieldByName('updated_at').DBTypeName);
  AssertEquals('Default without parentheses', '1', lTable.Fields.FieldByName('is_active').DBDefault);
  AssertEquals('Function default', 'sysdatetime()', lTable.Fields.FieldByName('created_at').DBDefault);
  AssertTrue('nvarchar(max)', lTable.Fields.FieldByName('notes').FieldType = ftWideMemo);
  lField := FDD.Tables.TableByName('dd_audit_log').Fields.FieldByName('id');
  AssertEquals('Identity seed 1000', 1000, lField.IdentityStart);
  AssertEquals('Identity increment 5', 5, lField.IdentityIncrement);
  lTable := FDD.Tables.TableByName('dd_product');
  lField := lTable.Fields.FieldByName('price_incl');
  AssertEquals('Computed expression', '[price]*(1.21)', lField.ComputedExpression);
  AssertTrue('Persisted', lField.ComputedStored);
  AssertTrue('Computed type', lField.FieldType = ftBCD);
  AssertEquals('Computed scale', 6, lField.Size);
  AssertEquals('Computed precision', 16, lField.Precision);
  AssertEquals('Column collation', 'Latin1_General_CI_AS', lTable.Fields.FieldByName('legacy_code').Collation);
  AssertTrue('real', lTable.Fields.FieldByName('weight_ratio').FieldType = db.ftSingle);
  AssertTrue('varbinary(max)', lTable.Fields.FieldByName('photo').FieldType = ftBlob);
  AssertEquals('No precision for integers', 0, lTable.Fields.FieldByName('stock').Precision);
  AssertEquals('Converted default', 'CONVERT([date],getdate())',
    FDD.Tables.TableByName('dd_order').Fields.FieldByName('order_date').DBDefault);
end;


procedure TTestDDMSSQLImport.TestIndexes;

var
  lIndexes: TDDIndexDefs;
  lIndex: TDDIndexDef;

begin
  CheckMSSQL;
  Import;
  lIndexes := FDD.Tables.TableByName('dd_order').Indexes;
  lIndex := lIndexes.IndexByName('pk_dd_order');
  AssertTrue('Primary key', lIndex.Options = [ixPrimary, ixUnique]);
  AssertEquals('Primary key constraint', 'pk_dd_order', lIndex.ConstraintName);
  AssertEquals('Primary key fields', 'order_year;order_no', lIndex.Fields);
  AssertEquals('Clustered primary key is the default', '', lIndex.IndexMethod);
  AssertEquals('Table primary key name', 'pk_dd_order', FDD.Tables.TableByName('dd_order').PrimaryKeyConstraintName);
  lIndex := lIndexes.IndexByName('ix_dd_order_date_desc');
  AssertTrue('Descending', lIndex.Options = [ixDescending]);
  AssertEquals('Descending fields', 'order_date', lIndex.DescFields);
  AssertEquals('Nonclustered index is the default', '', lIndex.IndexMethod);
  lIndex := lIndexes.IndexByName('ix_dd_order_open');
  AssertEquals('Filtered', '[status]<>''cancelled''', lIndex.WhereClause);
  AssertEquals('No CREATE text in Source', '', lIndex.Source);
  AssertEquals('No included fields', '', lIndex.IncludedFields);
  lIndexes := FDD.Tables.TableByName('dd_customer').Indexes;
  AssertEquals('Unique constraint index', 'uq_dd_customer_code', lIndexes.IndexByName('uq_dd_customer_code').ConstraintName);
  lIndexes := FDD.Tables.TableByName('dd_product').Indexes;
  AssertTrue('Unique index', lIndexes.IndexByName('ux_dd_product_description').Options = [ixUnique]);
  AssertEquals('Unique index without constraint', '', lIndexes.IndexByName('ux_dd_product_description').ConstraintName);
end;


procedure TTestDDMSSQLImport.TestForeignKeys;

var
  lKey: TDDForeignKeyDef;

begin
  CheckMSSQL;
  Import;
  lKey := FDD.Tables.TableByName('dd_order_line').ForeignKeys.ForeignKeyByName('fk_dd_order_line_order');
  AssertEquals('Key fields', 'order_year;order_no', lKey.KeyFields);
  AssertEquals('Referenced table', 'dd_order', lKey.ReferencesTable);
  AssertEquals('Referenced fields', 'order_year;order_no', lKey.ReferencedFields);
  AssertTrue('On delete cascade', lKey.OnDelete = faCascade);
  AssertTrue('On update cascade', lKey.OnUpdate = faCascade);
  lKey := FDD.Tables.TableByName('dd_order_line').ForeignKeys.ForeignKeyByName('fk_dd_order_line_product');
  AssertTrue('On delete set null', lKey.OnDelete = faSetNull);
  lKey := FDD.Tables.TableByName('dd_order').ForeignKeys.ForeignKeyByName('fk_dd_order_customer');
  AssertTrue('No action', lKey.OnDelete = faNoAction);
end;


procedure TTestDDMSSQLImport.TestConstraints;

var
  lTable: TDDTableDef;

begin
  CheckMSSQL;
  Import;
  lTable := FDD.Tables.TableByName('dd_order_line');
  AssertEquals('Check without outer parentheses', '[quantity]>(0)',
    lTable.CheckConstraints.CheckConstraintByName('ck_dd_order_line_quantity').Expression);
  lTable := FDD.Tables.TableByName('dd_customer');
  AssertEquals('Check on an alias type column', '[code]=upper([code])',
    lTable.CheckConstraints.CheckConstraintByName('ck_dd_customer_code').Expression);
  AssertEquals('Unique constraint fields', 'code', lTable.UniqueConstraints.UniqueConstraintByName('uq_dd_customer_code').Fields);
end;


procedure TTestDDMSSQLImport.TestSequences;

var
  lSeq: TDDSequenceDef;

begin
  CheckMSSQL;
  Import;
  lSeq := FDD.Sequences.SequenceByName('dd_seq_invoice');
  AssertEquals('Start', 1000, lSeq.StartValue);
  AssertEquals('Increment', 10, lSeq.Increment);
  AssertEquals('Default minimum', 0, lSeq.MinValue);
  AssertEquals('Default maximum', 0, lSeq.MaxValue);
  AssertEquals('Default cache', 0, lSeq.CacheSize);
  AssertEquals('Not used yet', 0, lSeq.CurrentValue);
  AssertTrue('Bigint is the default type', lSeq.DataType = ftUnknown);
  lSeq := FDD.Sequences.SequenceByName('dd_seq_ticket');
  AssertTrue('Int sequence', lSeq.DataType = ftInteger);
  AssertEquals('Minimum', 1, lSeq.MinValue);
  AssertEquals('Maximum', 999999, lSeq.MaxValue);
  AssertTrue('Cycle', lSeq.Cycle);
  AssertEquals('Cache', 5, lSeq.CacheSize);
  ExecSQL('DECLARE @v bigint = NEXT VALUE FOR dd_seq_invoice');
  ExecSQL('DECLARE @v bigint = NEXT VALUE FOR dd_seq_invoice');
  Import([ioSequences]);
  AssertEquals('Last handed out value', 1010, FDD.Sequences.SequenceByName('dd_seq_invoice').CurrentValue);
end;


procedure TTestDDMSSQLImport.TestDomains;

var
  lDomain: TDDDomainDef;

begin
  CheckMSSQL;
  Import;
  lDomain := FDD.Domains.DomainByName('dd_d_code');
  AssertTrue('Base type', lDomain.FieldType = ftString);
  AssertEquals('Size', 10, lDomain.Size);
  AssertTrue('NOT NULL', lDomain.Required);
  AssertEquals('Native base type', 'varchar(10)', lDomain.DBTypeName);
  AssertEquals('Database collation is left out', '', lDomain.Collation);
  lDomain := FDD.Domains.DomainByName('dd_d_amount');
  AssertTrue('Numeric', lDomain.FieldType = ftBCD);
  AssertEquals('Scale', 2, lDomain.Size);
  AssertEquals('Precision', 15, lDomain.Precision);
  AssertFalse('Nullable', lDomain.Required);
end;


procedure TTestDDMSSQLImport.TestViews;

var
  lView: TDDViewDef;

begin
  CheckMSSQL;
  Import;
  lView := FDD.Views.ViewByName('dd_v_customer_total');
  AssertEquals('Columns', 'id;code;name;total', lView.ColumnNames);
  AssertTrue('Source is the SELECT: ' + lView.Source, Pos('SELECT c.id, c.code, c.name, SUM(t.line_total)', lView.Source) = 1);
  AssertTrue('Source has no terminator: ' + lView.Source, lView.Source[Length(lView.Source)] <> ';');
  AssertEquals('Source dialect', 'MSSQL', lView.SourceDialect);
  AssertEquals('Result columns', 4, lView.Fields.Count);
  AssertTrue('Result column type', lView.Fields.FieldByName('id').FieldType = ftInteger);
  AssertTrue('No check option', lView.CheckOption = vcNone);
end;


procedure TTestDDMSSQLImport.TestRoutines;

var
  lProc: TDDProcedureDef;

begin
  CheckMSSQL;
  Import;
  lProc := FDD.Procedures.ProcedureByName('dd_p_add_line');
  AssertTrue('Procedure', lProc.Kind = pkProcedure);
  AssertEquals('Parameters', 4, lProc.Params.Count);
  AssertEquals('Parameter name', '@a_order_year', lProc.Params[0].ParamName);
  AssertEquals('Parameter type', 'char(8)', lProc.Params[2].DBTypeName);
  AssertEquals('Parameter size', 8, lProc.Params[2].Size);
  AssertTrue('Input parameter', lProc.Params[0].Direction = pdIn);
  AssertTrue('Body starts after AS: ' + lProc.Body, Pos('BEGIN', lProc.Body) = 1);
  AssertTrue('Body: ' + lProc.Body, Pos('SET NOCOUNT ON;', lProc.Body) > 0);
  lProc := FDD.Procedures.ProcedureByName('dd_f_order_total');
  AssertTrue('Function', lProc.Kind = pkFunction);
  AssertEquals('Return type', 'numeric(15,2)', lProc.ReturnType);
  AssertTrue('Portable return type', lProc.ReturnFieldType = ftBCD);
  AssertEquals('Return value is not a parameter', 2, lProc.Params.Count);
  AssertFalse('Reads data, so not deterministic', lProc.Deterministic);
  AssertEquals('Source dialect', 'MSSQL', lProc.SourceDialect);
end;


procedure TTestDDMSSQLImport.TestTriggers;

var
  lTrigger: TDDTriggerDef;

begin
  CheckMSSQL;
  Import;
  lTrigger := FDD.Triggers.FindTrigger('dd_tr_order_line_audit', 'dd_order_line');
  AssertNotNull('Audit trigger', lTrigger);
  AssertTrue('After', lTrigger.Timing = trAfter);
  AssertTrue('All events', lTrigger.Events = [teInsert, teUpdate, teDelete]);
  AssertFalse('Statement trigger', lTrigger.ForEachRow);
  AssertTrue('Enabled', lTrigger.Active);
  AssertTrue('Body: ' + lTrigger.Body, Pos('BEGIN', lTrigger.Body) = 1);
  lTrigger := FDD.Triggers.FindTrigger('dd_tr_product_stock', 'dd_product');
  AssertTrue('Update only', lTrigger.Events = [teUpdate]);
  AssertTrue('Body raises the message: ' + lTrigger.Body, Pos('Stock cannot become negative', lTrigger.Body) > 0);
end;


procedure TTestDDMSSQLImport.TestRolesAndGrants;

var
  lGrant: TDDGrantDef;

begin
  CheckMSSQL;
  Import;
  AssertNotNull('Role', FDD.Roles.FindRole('dd_r_reader'));
  AssertNull('Fixed roles are not imported', FDD.Roles.FindRole('db_owner'));
  AssertNull('public is not imported', FDD.Roles.FindRole('public'));
  lGrant := FDD.Grants.FindGrant(otTable, 'dd_customer', 'dd_r_reader');
  AssertNotNull('Table grant', lGrant);
  AssertTrue('Select', lGrant.Privileges = [gpSelect]);
  AssertNotNull('View grant', FDD.Grants.FindGrant(otViewDef, 'dd_v_customer_total', 'dd_r_reader'));
  lGrant := FDD.Grants.FindGrant(otProcedureDef, 'dd_p_add_line', 'dd_r_reader');
  AssertNotNull('Procedure grant', lGrant);
  AssertTrue('Execute', lGrant.Privileges = [gpExecute]);
end;


procedure TTestDDMSSQLImport.TestComments;

begin
  CheckMSSQL;
  Import;
  AssertEquals('Table', 'Customers', FDD.Tables.TableByName('dd_customer').Comment);
  AssertEquals('View', 'Order totals per customer', FDD.Views.ViewByName('dd_v_customer_total').Comment);
  Import(DefaultImportOptions - [ioComments]);
  AssertEquals('Without ioComments', '', FDD.Tables.TableByName('dd_customer').Comment);
  AssertEquals('Without ioComments, column', '',
    FDD.Tables.TableByName('dd_customer').Fields.FieldByName('name').Comment);
end;


procedure TTestDDMSSQLImport.TestSystemObjects;

begin
  CheckMSSQL;
  Import(AllImportOptions);
  AssertNotNull('dbo schema with ioSystemObjects', FDD.Schemas.FindSchema('dbo'));
  Import;
  AssertNull('No sys schema', FDD.Schemas.FindSchema('sys'));
end;


procedure TTestDDMSSQLImport.TestClusteredAndIncludedIndexes;

var
  lTable: TDDTableDef;
  lIndex: TDDIndexDef;
  lSQLEngine: TFPDDSQLEngine;
  lSQL: string;

begin
  CheckMSSQL;
  CreateExtra('CREATE TABLE dd_x_items (id int NOT NULL, code varchar(10) NOT NULL, qty int NULL,'
    + ' note varchar(20) NULL, CONSTRAINT pk_dd_x_items PRIMARY KEY NONCLUSTERED (id))', 'DROP TABLE dd_x_items');
  ExecSQL('CREATE CLUSTERED INDEX ix_dd_x_items_code ON dd_x_items (code)');
  ExecSQL('CREATE INDEX ix_dd_x_items_qty ON dd_x_items (qty DESC, code) INCLUDE (note) WHERE qty IS NOT NULL');
  ExecSQL('EXEC sys.sp_addextendedproperty @name = N''MS_Description'', @value = N''By quantity'','
    + ' @level0type = N''SCHEMA'', @level0name = N''dbo'', @level1type = N''TABLE'', @level1name = N''dd_x_items'','
    + ' @level2type = N''INDEX'', @level2name = N''ix_dd_x_items_qty''');
  Import;
  lTable := FDD.Tables.TableByName('dd_x_items');
  AssertEquals('Nonclustered primary key', 'NONCLUSTERED', lTable.Indexes.IndexByName('pk_dd_x_items').IndexMethod);
  AssertEquals('Clustered index', 'CLUSTERED', lTable.Indexes.IndexByName('ix_dd_x_items_code').IndexMethod);
  lIndex := lTable.Indexes.IndexByName('ix_dd_x_items_qty');
  AssertEquals('Key fields only', 'qty;code', lIndex.Fields);
  AssertEquals('Descending field', 'qty', lIndex.DescFields);
  AssertTrue('Not all descending', lIndex.Options = []);
  AssertEquals('Filter', '[qty] IS NOT NULL', lIndex.WhereClause);
  AssertEquals('Included fields', 'note', lIndex.IncludedFields);
  AssertEquals('Index comment', 'By quantity', lIndex.Comment);
  lSQLEngine := FEngine.CreateSQLEngine;
  try
    AssertEquals('Index statement', 'CREATE INDEX ix_dd_x_items_qty ON dbo.dd_x_items (qty DESC, code) INCLUDE (note)'
      + ' WHERE [qty] IS NOT NULL', lSQLEngine.CreateIndexSQL(lIndex));
    AssertEquals('Clustered index statement', 'CREATE CLUSTERED INDEX ix_dd_x_items_code ON dbo.dd_x_items (code)',
      lSQLEngine.CreateIndexSQL(lTable.Indexes.IndexByName('ix_dd_x_items_code')));
    lSQLEngine.TableDef := lTable;
    lSQL := lSQLEngine.CreateTableSQL;
    AssertTrue('Nonclustered primary key in CREATE TABLE: ' + lSQL,
      Pos('CONSTRAINT pk_dd_x_items PRIMARY KEY NONCLUSTERED (id)', lSQL) > 0);
  finally
    lSQLEngine.Free;
  end;
end;


procedure TTestDDMSSQLImport.TestTableType;

var
  lType: TDDUserTypeDef;

begin
  CheckMSSQL;
  CreateExtra('CREATE TYPE dd_x_pair AS TABLE (a int NOT NULL, b varchar(10) NULL)', 'DROP TYPE dd_x_pair');
  Import;
  lType := FDD.UserTypes.UserTypeByName('dd_x_pair');
  AssertTrue('Composite', lType.Kind = utComposite);
  AssertEquals('Fields', 2, lType.Fields.Count);
  AssertTrue('a required', lType.Fields.FieldByName('a').Required);
  AssertEquals('b size', 10, lType.Fields.FieldByName('b').Size);
  AssertNull('Table type is not a domain', FDD.Domains.FindDomain('dd_x_pair'));
end;


procedure TTestDDMSSQLImport.TestFunctionKinds;

var
  lProc: TDDProcedureDef;
  lSQLEngine: TFPDDSQLEngine;

begin
  CheckMSSQL;
  CreateExtra('CREATE FUNCTION dd_x_orders (@a_year smallint) RETURNS TABLE AS'
    + ' RETURN (SELECT order_no FROM dbo.dd_order WHERE order_year = @a_year)', 'DROP FUNCTION dd_x_orders');
  CreateExtra('CREATE FUNCTION dd_x_list (@a_year smallint) RETURNS @r TABLE (n int) AS'
    + ' BEGIN INSERT INTO @r SELECT order_no FROM dbo.dd_order WHERE order_year = @a_year; RETURN; END',
    'DROP FUNCTION dd_x_list');
  CreateExtra('CREATE PROCEDURE dd_x_count @a_year smallint, @a_count int OUTPUT AS'
    + ' SELECT @a_count = COUNT(*) FROM dbo.dd_order WHERE order_year = @a_year', 'DROP PROCEDURE dd_x_count');
  CreateExtra('CREATE FUNCTION dd_x_twice (@a int) RETURNS int WITH SCHEMABINDING AS BEGIN RETURN @a * 2 END',
    'DROP FUNCTION dd_x_twice');
  Import;
  lProc := FDD.Procedures.ProcedureByName('dd_x_orders');
  AssertTrue('Inline table function', lProc.Kind = pkFunction);
  AssertEquals('Inline return type', 'TABLE', lProc.ReturnType);
  AssertTrue('Inline body: ' + lProc.Body, Pos('RETURN (SELECT', lProc.Body) = 1);
  lProc := FDD.Procedures.ProcedureByName('dd_x_list');
  AssertEquals('Table variable return type', '@r TABLE (n int)', lProc.ReturnType);
  lProc := FDD.Procedures.ProcedureByName('dd_x_twice');
  AssertTrue('Schema bound function is deterministic', lProc.Deterministic);
  lProc := FDD.Procedures.ProcedureByName('dd_x_count');
  AssertTrue('Output parameter', lProc.Params.ParamByName('@a_count').Direction = pdOut);
  lSQLEngine := FEngine.CreateSQLEngine;
  try
    AssertTrue('OUTPUT in the statement: ' + lSQLEngine.CreateProcedureSQL(lProc),
      Pos('@a_year smallint, @a_count int OUTPUT', lSQLEngine.CreateProcedureSQL(lProc)) > 0);
    AssertTrue('Table function statement',
      Pos('RETURNS TABLE' + LineEnding + 'AS' + LineEnding + 'RETURN (SELECT',
          lSQLEngine.CreateProcedureSQL(FDD.Procedures.ProcedureByName('dd_x_orders'))) > 0);
  finally
    lSQLEngine.Free;
  end;
end;


procedure TTestDDMSSQLImport.TestTriggerOptions;

var
  lTrigger: TDDTriggerDef;

begin
  CheckMSSQL;
  CreateExtra('CREATE TRIGGER dd_x_tr ON dd_v_order_total INSTEAD OF INSERT AS BEGIN SET NOCOUNT ON; END',
    'DROP TRIGGER dd_x_tr');
  ExecSQL('DISABLE TRIGGER dd_tr_product_stock ON dd_product');
  Import;
  lTrigger := FDD.Triggers.FindTrigger('dd_x_tr', 'dd_v_order_total');
  AssertNotNull('Trigger on a view', lTrigger);
  AssertTrue('Instead of', lTrigger.Timing = trInsteadOf);
  AssertTrue('Insert', lTrigger.Events = [teInsert]);
  AssertFalse('Disabled trigger', FDD.Triggers.FindTrigger('dd_tr_product_stock', 'dd_product').Active);
end;


procedure TTestDDMSSQLImport.TestColumnGrant;

var
  lIndex: Integer;
  lGrant: TDDGrantDef;

begin
  CheckMSSQL;
  ExecSQL('GRANT SELECT ON dd_extra.dd_audit_log (table_name, operation) TO dd_r_reader');
  ExecSQL('GRANT INSERT ON dd_product TO dd_r_reader WITH GRANT OPTION');
  ExecSQL('GRANT SELECT ON SCHEMA::dd_extra TO dd_r_reader');
  Import;
  lGrant := nil;
  for lIndex := 0 to FDD.Grants.Count - 1 do
    if FDD.Grants[lIndex].ObjectName = 'dd_extra.dd_audit_log' then
      lGrant := FDD.Grants[lIndex];
  AssertNotNull('Column grant', lGrant);
  AssertEquals('Columns in table order', 'table_name;operation', lGrant.FieldNames);
  AssertTrue('Column privilege', lGrant.Privileges = [gpSelect]);
  lGrant := FDD.Grants.FindGrant(otTable, 'dd_product', 'dd_r_reader');
  AssertNotNull('Grant with grant option', lGrant);
  AssertTrue('With grant option', lGrant.WithGrantOption);
  lGrant := FDD.Grants.FindGrant(otSchemaDef, 'dd_extra', 'dd_r_reader');
  AssertNotNull('Schema grant', lGrant);
  AssertTrue('Schema privilege', lGrant.Privileges = [gpSelect]);
end;


procedure TTestDDMSSQLImport.TestAlterStatements;

var
  lTable: TDDTableDef;
  lSQLEngine: TFPDDSQLEngine;

begin
  CheckMSSQL;
  CreateExtra('CREATE TABLE dd_x_alter (id int NOT NULL, v int DEFAULT 1 NULL, w varchar(10) NULL)',
    'DROP TABLE dd_x_alter');
  Import([ioTables, ioFields]);
  lTable := FDD.Tables.TableByName('dd_x_alter');
  lSQLEngine := FEngine.CreateSQLEngine;
  try
    lTable.Fields.FieldByName('v').DBDefault := '2';
    ExecSQL(lSQLEngine.AlterFieldDefaultSQL(lTable.Fields.FieldByName('v')));
    lTable.Fields.FieldByName('w').Size := 20;
    lTable.Fields.FieldByName('w').Required := True;
    ExecSQL(lSQLEngine.AlterFieldTypeSQL(lTable.Fields.FieldByName('w')));
    ExecSQL(lSQLEngine.RenameFieldSQL(lTable.Fields.FieldByName('w'), 'w2'));
    Import([ioTables, ioFields]);
    lTable := FDD.Tables.TableByName('dd_x_alter');
    AssertEquals('New default', '2', lTable.Fields.FieldByName('v').DBDefault);
    AssertEquals('New size', 20, lTable.Fields.FieldByName('w2').Size);
    AssertTrue('New nullability', lTable.Fields.FieldByName('w2').Required);
    ExecSQL(lSQLEngine.DropFieldSQL(lTable.Fields.FieldByName('v')));
    lTable.Fields.FieldByName('id').DBDefault := '';
    ExecSQL(lSQLEngine.AlterFieldDefaultSQL(lTable.Fields.FieldByName('id')));
    Import([ioTables, ioFields]);
    AssertNull('Column with default dropped', FDD.Tables.TableByName('dd_x_alter').Fields.FindField('v'));
  finally
    lSQLEngine.Free;
  end;
end;


procedure TTestDDMSSQLImport.TestUpdateExisting;

begin
  CheckMSSQL;
  Import;
  FDD.Tables.TableByName('dd_customer').Fields.FieldByName('email').Size := 1;
  FDD.Tables.AddTable('dd_x_gone');
  FDD.Views.AddView('dd_x_gone_view');
  FEngine.ImportDatadict(FDD, DefaultImportOptions, True);
  AssertEquals('Existing field updated', 200, FDD.Tables.TableByName('dd_customer').Fields.FieldByName('email').Size);
  AssertNull('Missing table removed', FDD.Tables.FindTable('dd_x_gone'));
  AssertNull('Missing view removed', FDD.Views.FindView('dd_x_gone_view'));
  AssertNotNull('Views kept', FDD.Views.FindView('dd_v_order_total'));
end;


procedure TTestDDMSSQLImport.TestRoundTrip;

var
  lScratch: TDDScratchDatabase;
  lBuilder: TDDScriptBuilder;
  lSQLEngine: TFPDDSQLEngine;
  lEngine: TSQLDBMSSQLDDEngine;
  lStatements: TStringList;
  lCopy: TFPDataDictionary;
  lComparer: TDDDictionaryComparer;
  lIndex: Integer;

begin
  CheckMSSQL;
  Import;
  RemoveForeignObjects(FDD);
  lStatements := TStringList.Create;
  lCopy := TFPDataDictionary.Create;
  lComparer := TDDDictionaryComparer.Create;
  lScratch := TDDScratchDatabase.Create(Connector.Connection, ssMSSQL, 'dd_mssql_roundtrip');
  try
    lSQLEngine := FEngine.CreateSQLEngine;
    lBuilder := TDDScriptBuilder.Create(nil);
    try
      lBuilder.Dictionary := FDD;
      lBuilder.Engine := lSQLEngine;
      lBuilder.Options := DefaultScriptOptions;
      lBuilder.CreateStatements(lStatements);
    finally
      lBuilder.Free;
      lSQLEngine.Free;
    end;
    lScratch.CreateScratch;
    lScratch.Transaction.StartTransaction;
    for lIndex := 0 to lStatements.Count - 1 do
      try
        lScratch.Connection.ExecuteDirect(lStatements[lIndex], lScratch.Transaction);
      except
        on E: Exception do
          Fail('Statement ' + IntToStr(lIndex) + ' failed: ' + lStatements[lIndex] + LineEnding + E.Message);
      end;
    lScratch.Transaction.Commit;
    lEngine := TSQLDBMSSQLDDEngine.Create(nil);
    try
      lEngine.AttachConnection(lScratch.Connection, lScratch.Transaction);
      lEngine.ImportDatadict(lCopy, DefaultImportOptions, False);
    finally
      lEngine.Free;
    end;
    if lScratch.Transaction.Active then
      lScratch.Transaction.Commit;
    lCopy.DataDictionaryName := FDD.DataDictionaryName;
    AssertDictionariesEqual('Round trip through the SQL Server script', FDD, lCopy, lComparer);
  finally
    lScratch.Free;
    lComparer.Free;
    lCopy.Free;
    lStatements.Free;
  end;
end;


initialization
  RegisterTest('DataDict', TTestDDMSSQLSQL);
  if UpperCase(dbconnectorname) = 'SQL' then
    RegisterTest('DataDict', TTestDDMSSQLImport);
end.
