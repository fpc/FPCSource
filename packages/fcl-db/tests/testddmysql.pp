{
  MySQL data dictionary tests: golden SQL of the MySQL dialect engine,
  and import of the fixture schema and of extra objects from information_schema.
}
unit TestDDMySQL;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, db, sqldb, toolsunit, sqldbtoolsunit,
  fpdatadict, fpddmysqlbase, fpddmysql51, fpddmysql80, fpddregstd, fpddscript, testddutils;

type

  { TTestDDMySQLSQL }

  // Golden SQL of the MySQL dialect engine.
  TTestDDMySQLSQL = class(TTestCase)
  private
    FDD: TFPDataDictionary;
    FEngine: TFPDDMySQLSQLEngine;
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
    procedure TestStandardEngines;
    procedure TestCapabilities;
    procedure TestQuoting;
    procedure TestTypeMap;
    procedure TestFractionalSeconds;
    procedure TestNativeTypes;
    procedure TestCleanExpression;
    procedure TestDefaultSQL;
    procedure TestFieldDeclaration;
    procedure TestAutoIncrement;
    procedure TestCreateTable;
    procedure TestComputedField;
    procedure TestNativeTypeName;
    procedure TestEnumField;
    procedure TestDomainField;
    procedure TestCreateIndex;
    procedure TestCreateForeignKey;
    procedure TestCreateConstraints;
    procedure TestCreateView;
    procedure TestCreateFunction;
    procedure TestCreateProcedure;
    procedure TestCreateTrigger;
    procedure TestComments;
    procedure TestGrants;
    procedure TestAlterTable;
    procedure TestDrops;
    procedure TestScript;
  end;

  { TTestDDMySQLImport }

  // Import from information_schema, compared with the reference dictionary and checked per object.
  TTestDDMySQLImport = class(TTestCase)
  private
    FDD: TFPDataDictionary;
    FEngine: TSQLDBMySql80DDEngine;
    FExtraDrops: TStrings;
    function Connector: TSQLDBConnector;
    procedure CheckMySQL;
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
    procedure TestDefaultSchemaOnly;
    procedure TestFields;
    procedure TestIndexes;
    procedure TestForeignKeys;
    procedure TestConstraints;
    procedure TestViews;
    procedure TestRoutines;
    procedure TestTriggers;
    procedure TestRolesAndGrants;
    procedure TestComments;
    procedure TestSystemObjects;
    procedure TestExtraColumns;
    procedure TestExtraIndexes;
    procedure TestRoutineCharacteristics;
    procedure TestUpdateExisting;
    procedure TestRoundTrip;
  end;

// MySQL expression text reduced for comparison: case, backticks, aliases, parentheses and blanks removed.
function MyNormalizeExpression(const aText: string): string;

implementation

{ Helpers }

// Remove " as `alias`" column aliases.
function RemoveBacktickAliases(const aText: string): string;

var
  lPos, lEnd: Integer;

begin
  Result := aText;
  lPos := Pos(' as `', Result);
  while lPos > 0 do
    begin
    lEnd := lPos + 5;
    while (lEnd <= Length(Result)) and (Result[lEnd] <> '`') do
      Inc(lEnd);
    Delete(Result, lPos, lEnd - lPos + 1);
    lPos := Pos(' as `', Result);
    end;
end;


function MyNormalizeExpression(const aText: string): string;

var
  lIndex: Integer;
  lText: string;

begin
  lText := LowerCase(aText);
  for lIndex := 1 to Length(lText) do
    if lText[lIndex] in [#9, #10, #13] then
      lText[lIndex] := ' ';
  lText := RemoveBacktickAliases(lText);
  lText := StringReplace(lText, 'curdate()', 'current_date', [rfReplaceAll]);
  lText := StringReplace(lText, 'now()', 'current_timestamp', [rfReplaceAll]);
  Result := '';
  for lIndex := 1 to Length(lText) do
    if not (lText[lIndex] in [' ', '(', ')', ';', '`']) then
      Result := Result + lText[lIndex];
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
  else
    Exit(True);
  lPos := LastDelimiter('.', lName);
  Result := SameText(Copy(lName, lPos + 1, 3), 'dd_');
  if Result and (aItem is TDDTableDef) then
    Result := (TDDTableDef(aItem).SchemaName = '') or SameText(Copy(TDDTableDef(aItem).SchemaName, 1, 3), 'dd_');
end;


// Remove the objects of other tests and databases sharing the server.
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
  Prune(aDD.Views);
  Prune(aDD.Procedures);
  Prune(aDD.Triggers);
  Prune(aDD.Roles);
  Prune(aDD.Grants);
end;


// Number of fixture items in a collection.
function FixtureCount(aCollection: TCollection): Integer;

var
  lIndex: Integer;

begin
  Result := 0;
  for lIndex := 0 to aCollection.Count - 1 do
    if IsFixtureItem(aCollection.Items[lIndex]) then
      Inc(Result);
end;


{ TTestDDMySQLSQL }

procedure TTestDDMySQLSQL.SetUp;

begin
  inherited SetUp;
  FDD := TFPDataDictionary.Create;
  FEngine := TFPDDMySQLSQLEngine.Create;
end;


procedure TTestDDMySQLSQL.TearDown;

begin
  FreeAndNil(FEngine);
  FreeAndNil(FDD);
  inherited TearDown;
end;


function TTestDDMySQLSQL.AddTable(const aName: string; const aSchema: string): TDDTableDef;

begin
  Result := FDD.Tables.AddTable(aName);
  Result.SchemaName := aSchema;
end;


function TTestDDMySQLSQL.AddField(aTable: TDDTableDef; const aName: string; aType: TFieldType; aSize: Integer;
  aPrecision: Integer; aRequired: Boolean): TDDFieldDef;

begin
  Result := aTable.AddField(aName);
  Result.FieldType := aType;
  Result.Size := aSize;
  Result.Precision := aPrecision;
  Result.Required := aRequired;
end;


procedure TTestDDMySQLSQL.CheckType(aType: TFieldType; aSize, aPrecision: Integer; const aExpected: string);

var
  lTable: TDDTableDef;

begin
  FDD.Clear;
  lTable := AddTable('t');
  AssertEquals('Type of ' + FieldTypeNames[aType], 'ALTER TABLE t ADD COLUMN f ' + aExpected,
    FEngine.AddFieldSQL(AddField(lTable, 'f', aType, aSize, aPrecision)));
end;


procedure TTestDDMySQLSQL.CheckNative(const aDBType: string; aType: TFieldType; aSize, aPrecision: Integer);

var
  lSize, lPrecision: Integer;

begin
  AssertEquals('Field type of ' + aDBType, FieldTypeNames[aType],
    FieldTypeNames[FEngine.NativeTypeToFieldType(aDBType, lSize, lPrecision)]);
  AssertEquals('Size of ' + aDBType, aSize, lSize);
  AssertEquals('Precision of ' + aDBType, aPrecision, lPrecision);
end;


procedure TTestDDMySQLSQL.TestDialectRegistered;

var
  lEngine: TFPDDSQLEngine;
  lDDEngine: TSQLDBMySql80DDEngine;

begin
  AssertEquals('Dialect name', 'MySQL', TFPDDMySQLSQLEngine.DialectName);
  AssertTrue('Dialect is registered', FindSQLDialect('MySQL') = TFPDDMySQLSQLEngine);
  AssertEquals('Import engine dialect', 'MySQL', TSQLDBMySql80DDEngine.SQLDialect);
  lDDEngine := TSQLDBMySql80DDEngine.Create(nil);
  try
    lEngine := lDDEngine.CreateSQLEngine;
    try
      AssertEquals('Import engine creates the MySQL SQL engine', TFPDDMySQLSQLEngine.ClassName, lEngine.ClassName);
    finally
      lEngine.Free;
    end;
  finally
    lDDEngine.Free;
  end;
  AssertTrue('Engine imports foreign keys', ecForeignKeys in TSQLDBMySql80DDEngine.EngineCapabilities);
  AssertTrue('Engine imports checks', ecChecks in TSQLDBMySql80DDEngine.EngineCapabilities);
  AssertTrue('Engine imports triggers', ecTriggers in TSQLDBMySql80DDEngine.EngineCapabilities);
  AssertFalse('Engine has no sequences', ecSequences in TSQLDBMySql80DDEngine.EngineCapabilities);
  AssertFalse('Engine has no domains', ecDomains in TSQLDBMySql80DDEngine.EngineCapabilities);
  AssertFalse('Engine has no user types', ecUserTypes in TSQLDBMySql80DDEngine.EngineCapabilities);
end;


procedure TTestDDMySQLSQL.TestStandardEngines;

var
  lRegistered: TDataDictEngines;

begin
  lRegistered := RegisterStdDDEngines([teMySQL51, teMySQL80]);
  try
    AssertTrue('MySQL 5.1 engine is registered', IsDictionaryEngineRegistered(TSQLDBMySql51DDEngine));
    AssertTrue('MySQL 8.0 engine is registered', IsDictionaryEngineRegistered(TSQLDBMySql80DDEngine));
    AssertTrue('MySQL 5.1 engine is a MySQL engine', TSQLDBMySql51DDEngine.InheritsFrom(TSQLDBMySQLDDEngine));
    AssertTrue('MySQL 8.0 engine is a MySQL engine', TSQLDBMySql80DDEngine.InheritsFrom(TSQLDBMySQLDDEngine));
    AssertEquals('MySQL 8.0 engine type', 'MySQL 8.0', TSQLDBMySql80DDEngine.DBType);
  finally
    UnRegisterStdDDEngines(lRegistered);
  end;
end;


procedure TTestDDMySQLSQL.TestFractionalSeconds;

begin
  CheckType(ftDateTime, 0, 3, 'DATETIME(3)');
  CheckType(ftTimeStamp, 0, 6, 'DATETIME(6)');
  CheckType(ftTime, 0, 3, 'TIME(3)');
  CheckType(ftDateTime, 0, 0, 'DATETIME');
  CheckType(ftTime, 0, 7, 'TIME');
end;


procedure TTestDDMySQLSQL.TestCapabilities;

begin
  AssertTrue('Schemas', FEngine.SupportsSchemas);
  AssertTrue('Comments', FEngine.SupportsComments);
  AssertTrue('Expression indexes', FEngine.SupportsExpressionIndexes);
  AssertTrue('IF NOT EXISTS', FEngine.SupportsIfNotExists);
  AssertFalse('No transactional DDL', FEngine.SupportsTransactionalDDL);
  AssertTrue('Identity', FEngine.SupportsIdentity);
  AssertTrue('Alter field type', FEngine.CanAlterFieldType);
  AssertTrue('Alter nullability', FEngine.CanAlterNullability);
  AssertFalse('No domains', FEngine.SupportsDomains);
  AssertFalse('No enum types', FEngine.SupportsEnumTypes);
  AssertEquals('Identifier length', 64, FEngine.MaxIdentifierLength);
  AssertEquals('Terminator', ';', FEngine.StatementTerminator);
  AssertTrue('Procedural statements need a terminator change', FEngine.NeedsSetTerm);
  AssertTrue('ORDER is reserved', FEngine.IsReservedWord('order'));
  AssertTrue('RANK is reserved', FEngine.IsReservedWord('rank'));
  AssertTrue('GENERATED is reserved', FEngine.IsReservedWord('generated'));
  AssertFalse('USER is not reserved', FEngine.IsReservedWord('user'));
  AssertFalse('NAME is not reserved', FEngine.IsReservedWord('name'));
  AssertFalse('STATUS is not reserved', FEngine.IsReservedWord('status'));
  AssertFalse('VALUE is not reserved', FEngine.IsReservedWord('value'));
end;


procedure TTestDDMySQLSQL.TestQuoting;

begin
  AssertEquals('Plain name', 'dd_customer', FEngine.IdentifierString('dd_customer'));
  AssertEquals('Reserved word', '`order`', FEngine.IdentifierString('order'));
  AssertEquals('Mixed case is not quoted', 'OrderLine', FEngine.IdentifierString('OrderLine'));
  AssertEquals('Blank', '`order line`', FEngine.IdentifierString('order line'));
  AssertEquals('Dollar sign', 'a$b', FEngine.IdentifierString('a$b'));
  AssertEquals('Embedded backtick', '`a``b`', FEngine.QuoteIdentifier('a`b'));
end;


procedure TTestDDMySQLSQL.TestTypeMap;

begin
  CheckType(ftString, 40, 0, 'VARCHAR(40)');
  CheckType(ftString, 0, 0, 'LONGTEXT');
  CheckType(ftWideString, 40, 0, 'VARCHAR(40)');
  CheckType(ftFixedChar, 8, 0, 'CHAR(8)');
  CheckType(ftFixedChar, 0, 0, 'CHAR');
  CheckType(ftShortint, 0, 0, 'TINYINT');
  CheckType(ftByte, 0, 0, 'TINYINT UNSIGNED');
  CheckType(ftSmallint, 0, 0, 'SMALLINT');
  CheckType(ftWord, 0, 0, 'SMALLINT UNSIGNED');
  CheckType(ftInteger, 0, 0, 'INT');
  CheckType(ftAutoInc, 0, 0, 'INT AUTO_INCREMENT');
  CheckType(ftLongWord, 0, 0, 'INT UNSIGNED');
  CheckType(ftLargeint, 0, 0, 'BIGINT');
  CheckType(ftBoolean, 0, 0, 'BOOLEAN');
  CheckType(ftFloat, 0, 0, 'DOUBLE');
  CheckType(ftExtended, 0, 0, 'DOUBLE');
  CheckType(ftSingle, 0, 0, 'FLOAT');
  CheckType(ftCurrency, 0, 0, 'DECIMAL(19,4)');
  CheckType(ftBCD, 4, 12, 'DECIMAL(12,4)');
  CheckType(ftFMTBcd, 6, 30, 'DECIMAL(30,6)');
  CheckType(ftBCD, 0, 0, 'DECIMAL(65,30)');
  CheckType(ftDate, 0, 0, 'DATE');
  CheckType(ftTime, 0, 0, 'TIME');
  CheckType(ftDateTime, 0, 0, 'DATETIME');
  CheckType(ftTimeStamp, 0, 0, 'DATETIME');
  CheckType(ftBlob, 0, 0, 'LONGBLOB');
  CheckType(ftBytes, 16, 0, 'BINARY(16)');
  CheckType(ftVarBytes, 16, 0, 'VARBINARY(16)');
  CheckType(ftGraphic, 0, 0, 'LONGBLOB');
  CheckType(ftMemo, 0, 0, 'LONGTEXT');
  CheckType(ftWideMemo, 0, 0, 'LONGTEXT');
  CheckType(ftGuid, 38, 0, 'CHAR(38)');
end;


procedure TTestDDMySQLSQL.TestNativeTypes;

begin
  CheckNative('int', ftInteger, 0, 0);
  CheckNative('int unsigned', ftLargeint, 0, 0);
  CheckNative('smallint', ftSmallint, 0, 0);
  CheckNative('smallint unsigned', ftInteger, 0, 0);
  CheckNative('tinyint(1)', ftBoolean, 0, 0);
  CheckNative('tinyint', ftSmallint, 0, 0);
  CheckNative('mediumint', ftInteger, 0, 0);
  CheckNative('bigint unsigned', ftLargeint, 0, 0);
  CheckNative('decimal(15,2)', ftBCD, 2, 15);
  CheckNative('decimal(30,6)', ftFMTBcd, 6, 30);
  CheckNative('float', ftSingle, 0, 0);
  CheckNative('float(30)', ftFloat, 0, 0);
  CheckNative('double', ftFloat, 0, 0);
  CheckNative('double(10,2)', ftFloat, 0, 0);
  CheckNative('varchar(63)', ftString, 63, 0);
  CheckNative('varchar(20) CHARSET utf8mb4', ftString, 20, 0);
  CheckNative('char(8)', ftFixedChar, 8, 0);
  CheckNative('enum(''new'',''paid'',''shipped'',''cancelled'')', ftString, 9, 0);
  CheckNative('set(''x'',''yy'',''zzz'')', ftString, 8, 0);
  CheckNative('enum(''a,b'',''it''''s'')', ftString, 4, 0);
  CheckNative('text', ftMemo, 0, 0);
  CheckNative('longtext', ftMemo, 0, 0);
  CheckNative('json', ftMemo, 0, 0);
  CheckNative('blob', ftBlob, 0, 0);
  CheckNative('varbinary(16)', ftVarBytes, 16, 0);
  CheckNative('binary(4)', ftBytes, 4, 0);
  CheckNative('date', ftDate, 0, 0);
  CheckNative('time', ftTime, 0, 0);
  CheckNative('datetime(3)', ftDateTime, 0, 0);
  CheckNative('timestamp', ftDateTime, 0, 0);
  CheckNative('year', ftSmallint, 0, 0);
  CheckNative('bit(1)', ftBoolean, 0, 0);
  CheckNative('bit(8)', ftLargeint, 0, 0);
  CheckNative('geometry', ftBlob, 0, 0);
  CheckNative('uuid', ftUnknown, 0, 0);
end;


procedure TTestDDMySQLSQL.TestCleanExpression;

begin
  AssertEquals('Check clause', '`a` <> ''x\''y\\z''', MySQLCleanExpression('(`a` <> _utf8mb4\''x\\\''y\\\\z\'')'));
  AssertEquals('Introducers in a list', '`operation` in (''I'',''U'')',
    MySQLCleanExpression('(`operation` in (_utf8mb4\''I\'',_utf8mb4\''U\''))'));
  AssertEquals('Function call', 'concat(''a\''b'',''c'')',
    MySQLCleanExpression('concat(_utf8mb4\''a\\\''b\'',_utf8mb4\''c\'')'));
  AssertEquals('Identifiers starting with an underscore', '`_x` + _y', MySQLCleanExpression('(`_x` + _y)'));
  AssertEquals('Inner parentheses are kept', '(`a` >= 0) and (`a` <= 100)',
    MySQLCleanExpression('((`a` >= 0) and (`a` <= 100))'));
end;


procedure TTestDDMySQLSQL.TestDefaultSQL;

begin
  AssertEquals('Number', '0', FEngine.DefaultSQL('0'));
  AssertEquals('Negative number', '-1.5', FEngine.DefaultSQL('-1.5'));
  AssertEquals('String', '''a''''b''', FEngine.DefaultSQL('''a''''b'''));
  AssertEquals('String with introducer', '_utf8mb4''x''', FEngine.DefaultSQL('_utf8mb4''x'''));
  AssertEquals('NULL', 'NULL', FEngine.DefaultSQL('NULL'));
  AssertEquals('Boolean', 'TRUE', FEngine.DefaultSQL('TRUE'));
  AssertEquals('Current timestamp with precision', 'CURRENT_TIMESTAMP(3)', FEngine.DefaultSQL('CURRENT_TIMESTAMP(3)'));
  AssertEquals('Hex literal', '0x6162', FEngine.DefaultSQL('0x6162'));
  AssertEquals('Bit literal', 'b''101''', FEngine.DefaultSQL('b''101'''));
  AssertEquals('Function', '(curdate())', FEngine.DefaultSQL('curdate()'));
  AssertEquals('CURRENT_DATE needs parentheses', '(CURRENT_DATE)', FEngine.DefaultSQL('CURRENT_DATE'));
  AssertEquals('Bracketed expression', '(1 + 2)', FEngine.DefaultSQL('(1 + 2)'));
  AssertEquals('On update', 'CURRENT_TIMESTAMP ON UPDATE CURRENT_TIMESTAMP',
    FEngine.DefaultSQL('CURRENT_TIMESTAMP ON UPDATE CURRENT_TIMESTAMP'));
end;


procedure TTestDDMySQLSQL.TestFieldDeclaration;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  lTable := AddTable('dd_customer');
  lField := AddField(lTable, 'name', ftString, 100, 0, True);
  lField.CharacterSet := 'utf8mb4';
  lField.Collation := 'utf8mb4_bin';
  lField.Comment := 'Customer''s name';
  AssertEquals('Character set, collation, NOT NULL and comment',
    'ALTER TABLE dd_customer ADD COLUMN name VARCHAR(100) CHARACTER SET utf8mb4 COLLATE utf8mb4_bin NOT NULL'
    + ' COMMENT ''Customer''''s name''', FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'is_active', ftBoolean, 0, 0, True);
  lField.DBDefault := 'TRUE';
  AssertEquals('Default', 'ALTER TABLE dd_customer ADD COLUMN is_active BOOLEAN NOT NULL DEFAULT TRUE',
    FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'order_date', ftDate);
  lField.DBDefault := 'CURRENT_DATE';
  AssertEquals('Expression default', 'ALTER TABLE dd_customer ADD COLUMN order_date DATE DEFAULT (CURRENT_DATE)',
    FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'created_at', ftDateTime);
  lField.DBDefault := 'CURRENT_TIMESTAMP ON UPDATE CURRENT_TIMESTAMP';
  AssertEquals('On update', 'ALTER TABLE dd_customer ADD COLUMN created_at DATETIME DEFAULT CURRENT_TIMESTAMP'
    + ' ON UPDATE CURRENT_TIMESTAMP', FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'credit_limit', ftBCD, 2, 15);
  lField.DBDefault := '0.00';
  AssertEquals('Numeric default', 'ALTER TABLE dd_customer ADD COLUMN credit_limit DECIMAL(15,2) DEFAULT 0.00',
    FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'order', ftInteger);
  lField.Constraint := 'order > 0';
  AssertEquals('Reserved field name and check', 'ALTER TABLE dd_customer ADD COLUMN `order` INT CHECK (order > 0)',
    FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'notes', ftMemo);
  lField.CharacterSet := 'UTF8';
  lField.Collation := 'UNICODE_CI';
  AssertEquals('Character set of the source dialect', 'ALTER TABLE dd_customer ADD COLUMN notes LONGTEXT'
    + ' CHARACTER SET UTF8 COLLATE UNICODE_CI', FEngine.AddFieldSQL(lField));
  FDD.SourceDialect := 'Firebird';
  AssertEquals('Character set of another dialect is left out', 'ALTER TABLE dd_customer ADD COLUMN notes LONGTEXT',
    FEngine.AddFieldSQL(lField));
  FEngine.TargetVersion := '5.7';
  AssertEquals('No expression default before 8.0', 'ALTER TABLE dd_customer ADD COLUMN order_date DATE',
    FEngine.AddFieldSQL(lTable.Fields.FieldByName('order_date')));
end;


procedure TTestDDMySQLSQL.TestAutoIncrement;

var
  lField: TDDFieldDef;

begin
  lField := AddField(AddTable('dd_audit_log', 'dd_extra'), 'id', ftLargeint, 0, 0, True);
  lField.IdentityKind := ikAlways;
  lField.IdentityStart := 1000;
  lField.IdentityIncrement := 5;
  AssertEquals('Identity', 'ALTER TABLE dd_extra.dd_audit_log ADD COLUMN id BIGINT NOT NULL AUTO_INCREMENT',
    FEngine.AddFieldSQL(lField));
  lField := AddField(AddTable('dd_order'), 'invoice_no', ftLargeint);
  lField.IdentityKind := ikSequenceTrigger;
  lField.SequenceName := 'dd_seq_invoice';
  lField.DBDefault := 'nextval(''dd_seq_invoice'')';
  AssertEquals('Sequence field, default left out', 'ALTER TABLE dd_order ADD COLUMN invoice_no BIGINT AUTO_INCREMENT',
    FEngine.AddFieldSQL(lField));
end;


procedure TTestDDMySQLSQL.TestCreateTable;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;
  lKeys: TFPDDFieldList;

begin
  lTable := AddTable('dd_audit_log', 'dd_extra');
  lTable.Comment := 'Log';
  lField := AddField(lTable, 'id', ftLargeint, 0, 0, True);
  lField.IdentityKind := ikByDefault;
  lField.IdentityStart := 1000;
  AddField(lTable, 'operation', ftFixedChar, 1, 0, True);
  FEngine.TableDef := lTable;
  FEngine.Options := FEngine.Options - [eoAddTerminator];
  lKeys := TFPDDFieldList.Create(False);
  try
    lTable.Fields.FillFieldList('id', lKeys);
    AssertEquals('Create table with primary key and table options',
      'CREATE TABLE dd_extra.dd_audit_log (' + LineEnding
      + '  id BIGINT NOT NULL AUTO_INCREMENT,' + LineEnding
      + '  operation CHAR(1) NOT NULL,' + LineEnding
      + '  PRIMARY KEY (id)' + LineEnding
      + ') AUTO_INCREMENT=1000 COMMENT=''Log''', FEngine.CreateCreateSQL(lKeys));
    lField.IdentityStart := 1;
    lTable.Comment := '';
    lTable.Temporary := tmpLocalPreserveRows;
    AssertEquals('Temporary table without options',
      'CREATE TEMPORARY TABLE dd_extra.dd_audit_log (' + LineEnding
      + '  id BIGINT NOT NULL AUTO_INCREMENT,' + LineEnding
      + '  operation CHAR(1) NOT NULL,' + LineEnding
      + '  PRIMARY KEY (id)' + LineEnding
      + ')', FEngine.CreateCreateSQL(lKeys));
  finally
    lKeys.Free;
  end;
end;


procedure TTestDDMySQLSQL.TestComputedField;

var
  lField: TDDFieldDef;

begin
  lField := AddField(AddTable('dd_product'), 'price_incl', ftBCD, 4, 16);
  lField.ComputedExpression := '`price` * 1.21';
  AssertEquals('Virtual generated column',
    'ALTER TABLE dd_product ADD COLUMN price_incl DECIMAL(16,4) GENERATED ALWAYS AS (`price` * 1.21) VIRTUAL',
    FEngine.AddFieldSQL(lField));
  lField.ComputedStored := True;
  lField.ComputedExpression := '(price * 2)';
  lField.Required := True;
  AssertEquals('Stored generated column',
    'ALTER TABLE dd_product ADD COLUMN price_incl DECIMAL(16,4) GENERATED ALWAYS AS (price * 2) STORED NOT NULL',
    FEngine.AddFieldSQL(lField));
end;


procedure TTestDDMySQLSQL.TestNativeTypeName;

var
  lField: TDDFieldDef;

begin
  lField := AddField(AddTable('dd_customer'), 'is_active', ftBoolean);
  lField.DBTypeName := 'tinyint(1)';
  FDD.SourceDialect := 'Firebird';
  AssertEquals('Native type of another dialect is mapped', 'ALTER TABLE dd_customer ADD COLUMN is_active BOOLEAN',
    FEngine.AddFieldSQL(lField));
  FDD.SourceDialect := 'MySQL';
  AssertEquals('Native type of a MySQL dictionary is used', 'ALTER TABLE dd_customer ADD COLUMN is_active tinyint(1)',
    FEngine.AddFieldSQL(lField));
  lField := AddField(FDD.Tables.TableByName('dd_customer'), 'email', ftString, 250);
  lField.DBTypeName := 'varchar(200)';
  AssertEquals('Native type that no longer matches the size is not used',
    'ALTER TABLE dd_customer MODIFY COLUMN email VARCHAR(250)', FEngine.AlterFieldTypeSQL(lField));
  lField := AddField(FDD.Tables.TableByName('dd_customer'), 'status', ftString, 4, 0, True);
  lField.DBTypeName := 'enum(''new'',''paid'')';
  lField.DBDefault := '''new''';
  AssertEquals('Native enum', 'ALTER TABLE dd_customer ADD COLUMN status enum(''new'',''paid'') NOT NULL DEFAULT ''new''',
    FEngine.AddFieldSQL(lField));
end;


procedure TTestDDMySQLSQL.TestEnumField;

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
  AssertEquals('Enum user type becomes an ENUM column',
    'ALTER TABLE dd_order ADD COLUMN status ENUM(''new'',''paid'') NOT NULL DEFAULT ''new''', FEngine.AddFieldSQL(lField));
  AssertEquals('No CREATE TYPE', '', FEngine.CreateUserTypeSQL(lType));
  AssertEquals('No DROP TYPE', '', FEngine.DropUserTypeSQL(lType));
end;


procedure TTestDDMySQLSQL.TestDomainField;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;
  lDomain: TDDDomainDef;

begin
  lDomain := FDD.Domains.AddDomain('dd_d_code');
  lDomain.FieldType := ftString;
  lDomain.Size := 10;
  lDomain.Required := True;
  lDomain.CheckConstraint := 'VALUE = UPPER(VALUE)';
  lDomain := FDD.Domains.AddDomain('dd_d_amount');
  lDomain.FieldType := ftBCD;
  lDomain.Size := 2;
  lDomain.Precision := 15;
  lDomain.DefaultExpression := '0';
  lDomain.CheckConstraint := 'VALUE >= 0';
  lTable := AddTable('dd_customer');
  lField := AddField(lTable, 'code', ftString, 10);
  lField.DomainName := 'dd_d_code';
  AssertEquals('Domain type, NOT NULL and check',
    'ALTER TABLE dd_customer ADD COLUMN code VARCHAR(10) NOT NULL CHECK (code = UPPER(code))', FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'credit_limit', ftUnknown);
  lField.DomainName := 'dd_d_amount';
  AssertEquals('Domain default and check',
    'ALTER TABLE dd_customer ADD COLUMN credit_limit DECIMAL(15,2) DEFAULT 0 CHECK (credit_limit >= 0)',
    FEngine.AddFieldSQL(lField));
  AssertEquals('No CREATE DOMAIN', '', FEngine.CreateDomainSQL(lDomain));
  AssertEquals('No DROP DOMAIN', '', FEngine.DropDomainSQL(lDomain));
end;


procedure TTestDDMySQLSQL.TestCreateIndex;

var
  lTable: TDDTableDef;
  lIndex: TDDIndexDef;

begin
  lTable := AddTable('dd_customer');
  lIndex := lTable.Indexes.AddIndex('ix_dd_customer_name');
  lIndex.Fields := 'name';
  AssertEquals('Plain index', 'CREATE INDEX ix_dd_customer_name ON dd_customer (name)', FEngine.CreateIndexSQL(lIndex));
  lIndex := lTable.Indexes.AddIndex('ix_dd_customer_email_lower');
  lIndex.Options := [ixExpression];
  lIndex.Expression := 'LOWER(email)';
  AssertEquals('Expression index', 'CREATE INDEX ix_dd_customer_email_lower ON dd_customer ((LOWER(email)))',
    FEngine.CreateIndexSQL(lIndex));
  lIndex := lTable.Indexes.AddIndex('ix_mixed');
  lIndex.Options := [ixExpression];
  lIndex.Expression := 'f, (`f` + 1) DESC';
  lIndex.Comment := 'mixed';
  AssertEquals('Column and expression key parts with a comment',
    'CREATE INDEX ix_mixed ON dd_customer (f, (`f` + 1) DESC) COMMENT ''mixed''', FEngine.CreateIndexSQL(lIndex));
  lIndex := lTable.Indexes.AddIndex('ix_prefix');
  lIndex.Options := [ixExpression];
  lIndex.Expression := 'a(5), `n`(10) DESC';
  AssertEquals('Prefix key parts', 'CREATE INDEX ix_prefix ON dd_customer (a(5), `n`(10) DESC)',
    FEngine.CreateIndexSQL(lIndex));
  lIndex := lTable.Indexes.AddIndex('ux_name_email');
  lIndex.Options := [ixUnique];
  lIndex.Fields := 'name;email';
  lIndex.DescFields := 'email';
  AssertEquals('Unique index with a descending field', 'CREATE UNIQUE INDEX ux_name_email ON dd_customer (name, email DESC)',
    FEngine.CreateIndexSQL(lIndex));
  lIndex := lTable.Indexes.AddIndex('PRIMARY');
  lIndex.Options := [ixPrimary, ixUnique];
  lIndex.Fields := 'id';
  AssertEquals('No statement for the primary key', '', FEngine.CreateIndexSQL(lIndex));
  lTable := AddTable('dd_order');
  lIndex := lTable.Indexes.AddIndex('ix_dd_order_date_desc');
  lIndex.Options := [ixDescending];
  lIndex.Fields := 'order_date';
  AssertEquals('Descending index', 'CREATE INDEX ix_dd_order_date_desc ON dd_order (order_date DESC)',
    FEngine.CreateIndexSQL(lIndex));
  lIndex := lTable.Indexes.AddIndex('ix_dd_order_open');
  lIndex.Fields := 'customer_id';
  lIndex.WhereClause := 'status <> ''cancelled''';
  AssertEquals('Partial index condition is left out', 'CREATE INDEX ix_dd_order_open ON dd_order (customer_id)',
    FEngine.CreateIndexSQL(lIndex));
  lTable := AddTable('dd_product');
  lIndex := lTable.Indexes.AddIndex('ix_hash');
  lIndex.Fields := 'legacy_code';
  lIndex.IndexMethod := 'hash';
  AssertEquals('Hash index', 'CREATE INDEX ix_hash USING HASH ON dd_product (legacy_code)', FEngine.CreateIndexSQL(lIndex));
  lIndex := lTable.Indexes.AddIndex('ix_ft');
  lIndex.Fields := 'description';
  lIndex.IndexMethod := 'fulltext';
  AssertEquals('Full text index', 'CREATE FULLTEXT INDEX ix_ft ON dd_product (description)', FEngine.CreateIndexSQL(lIndex));
  lIndex := lTable.Indexes.AddIndex('ix_gin');
  lIndex.Fields := 'description';
  lIndex.IndexMethod := 'gin';
  AssertEquals('Method of another dialect is left out', 'CREATE INDEX ix_gin ON dd_product (description)',
    FEngine.CreateIndexSQL(lIndex));
  lIndex := AddTable('dd_audit_log', 'dd_extra').Indexes.AddIndex('ix_log');
  lIndex.Fields := 'logged_at';
  AssertEquals('Index on a table in a schema', 'CREATE INDEX ix_log ON dd_extra.dd_audit_log (logged_at)',
    FEngine.CreateIndexSQL(lIndex));
  AssertEquals('Drop index', 'DROP INDEX ix_log ON dd_extra.dd_audit_log', FEngine.DropIndexSQL(lIndex));
end;


procedure TTestDDMySQLSQL.TestCreateForeignKey;

var
  lKey: TDDForeignKeyDef;

begin
  lKey := AddTable('dd_order_line').ForeignKeys.AddForeignKey('fk_dd_order_line_order');
  lKey.KeyFields := 'order_year;order_no';
  lKey.ReferencesTable := 'dd_order';
  lKey.ReferencedFields := 'order_year;order_no';
  lKey.OnDelete := faCascade;
  lKey.OnUpdate := faCascade;
  AssertEquals('Composite key with actions',
    'ALTER TABLE dd_order_line ADD CONSTRAINT fk_dd_order_line_order FOREIGN KEY (order_year, order_no)'
    + ' REFERENCES dd_order (order_year, order_no) ON DELETE CASCADE ON UPDATE CASCADE',
    FEngine.CreateForeignKeySQL(lKey));
  lKey.OnDelete := faNoAction;
  lKey.OnUpdate := faNone;
  AssertEquals('No clause for NO ACTION and unspecified',
    'ALTER TABLE dd_order_line ADD CONSTRAINT fk_dd_order_line_order FOREIGN KEY (order_year, order_no)'
    + ' REFERENCES dd_order (order_year, order_no)', FEngine.CreateForeignKeySQL(lKey));
  lKey := AddTable('dd_x', 'dd_extra').ForeignKeys.AddForeignKey('fk_x');
  lKey.KeyFields := 'log_id';
  lKey.ReferencesTable := 'dd_extra.dd_audit_log';
  lKey.ReferencedFields := 'id';
  lKey.MatchType := 'FULL';
  lKey.OnDelete := faRestrict;
  lKey.OnUpdate := faSetNull;
  lKey.Deferrable := dfInitiallyDeferred;
  AssertEquals('Match type and deferrability are left out',
    'ALTER TABLE dd_extra.dd_x ADD CONSTRAINT fk_x FOREIGN KEY (log_id) REFERENCES dd_extra.dd_audit_log (id)'
    + ' ON DELETE RESTRICT ON UPDATE SET NULL', FEngine.CreateForeignKeySQL(lKey));
  AssertEquals('Drop', 'ALTER TABLE dd_extra.dd_x DROP FOREIGN KEY fk_x', FEngine.DropForeignKeySQL(lKey));
end;


procedure TTestDDMySQLSQL.TestCreateConstraints;

var
  lTable: TDDTableDef;

begin
  lTable := AddTable('dd_product');
  lTable.CheckConstraints.AddCheckConstraint('ck_dd_product_price').Expression := '`price` >= 0';
  AssertEquals('Check', 'ALTER TABLE dd_product ADD CONSTRAINT ck_dd_product_price CHECK (`price` >= 0)',
    FEngine.CreateCheckConstraintSQL(lTable.CheckConstraints[0]));
  lTable := AddTable('dd_customer');
  lTable.UniqueConstraints.AddUniqueConstraint('uq_dd_customer_code').Fields := 'code';
  AssertEquals('Unique', 'ALTER TABLE dd_customer ADD CONSTRAINT uq_dd_customer_code UNIQUE (code)',
    FEngine.CreateUniqueConstraintSQL(lTable.UniqueConstraints[0]));
  AssertEquals('Drop constraint', 'ALTER TABLE dd_extra.dd_audit_log DROP CONSTRAINT ck',
    FEngine.DropConstraintSQL('dd_extra.dd_audit_log', 'ck'));
end;


procedure TTestDDMySQLSQL.TestCreateView;

var
  lView: TDDViewDef;

begin
  lView := FDD.Views.AddView('dd_v_order_total');
  lView.ColumnNames := 'order_year;line_total';
  lView.Source := 'select `order_year`, sum(`quantity`) from `dd_order_line` group by `order_year`';
  AssertEquals('View', 'CREATE OR REPLACE VIEW dd_v_order_total (order_year, line_total) AS' + LineEnding
    + 'select `order_year`, sum(`quantity`) from `dd_order_line` group by `order_year`', FEngine.CreateViewSQL(lView));
  lView.CheckOption := vcCascaded;
  lView.SchemaName := 'dd_extra';
  lView.Source := 'SELECT 1';
  AssertEquals('View with check option', 'CREATE OR REPLACE VIEW dd_extra.dd_v_order_total (order_year, line_total) AS'
    + LineEnding + 'SELECT 1' + LineEnding + 'WITH CASCADED CHECK OPTION', FEngine.CreateViewSQL(lView));
  AssertEquals('Drop view', 'DROP VIEW dd_extra.dd_v_order_total', FEngine.DropViewSQL(lView));
  lView := FDD.Views.AddView('dd_mv');
  lView.Materialized := True;
  lView.Source := 'SELECT 1';
  AssertEquals('Materialized view becomes a view', 'CREATE OR REPLACE VIEW dd_mv AS' + LineEnding + 'SELECT 1',
    FEngine.CreateViewSQL(lView));
  AssertEquals('Drop materialized view', 'DROP VIEW dd_mv', FEngine.DropViewSQL(lView));
end;


procedure TTestDDMySQLSQL.TestCreateFunction;

var
  lProc: TDDProcedureDef;

begin
  FDD.SourceDialect := 'MySQL';
  lProc := FDD.Procedures.AddProcedure('dd_f_order_total');
  lProc.Kind := pkFunction;
  with lProc.Params.AddParam('a_order_year') do
    begin
    FieldType := ftSmallint;
    DBTypeName := 'smallint';
    end;
  with lProc.Params.AddParam('a_order_no') do
    FieldType := ftInteger;
  lProc.ReturnType := 'decimal(15,2)';
  lProc.ReturnFieldType := ftBCD;
  lProc.DataAccess := dacReadsSQLData;
  lProc.Body := 'BEGIN' + LineEnding + '  RETURN 1;' + LineEnding + 'END';
  AssertEquals('Function', 'CREATE FUNCTION dd_f_order_total (a_order_year smallint, a_order_no INT) RETURNS decimal(15,2)'
    + LineEnding + 'READS SQL DATA' + LineEnding + 'BEGIN' + LineEnding + '  RETURN 1;' + LineEnding + 'END',
    FEngine.CreateProcedureSQL(lProc));
  lProc.SQLSecurity := sqsInvoker;
  lProc.Volatility := volStable;
  AssertEquals('SQL security, no volatility', 'CREATE FUNCTION dd_f_order_total (a_order_year smallint, a_order_no INT)'
    + ' RETURNS decimal(15,2)' + LineEnding + 'READS SQL DATA' + LineEnding + 'SQL SECURITY INVOKER' + LineEnding
    + 'BEGIN' + LineEnding + '  RETURN 1;' + LineEnding + 'END', FEngine.CreateProcedureSQL(lProc));
  lProc.SQLSecurity := sqsDefiner;
  lProc.DataAccess := dacModifiesSQLData;
  AssertEquals('Definer, modifies SQL data', 'CREATE FUNCTION dd_f_order_total (a_order_year smallint, a_order_no INT)'
    + ' RETURNS decimal(15,2)' + LineEnding + 'MODIFIES SQL DATA' + LineEnding + 'SQL SECURITY DEFINER' + LineEnding
    + 'BEGIN' + LineEnding + '  RETURN 1;' + LineEnding + 'END', FEngine.CreateProcedureSQL(lProc));
  lProc.SQLSecurity := sqsDefault;
  lProc.DataAccess := dacDefault;
  lProc.Volatility := volDefault;
  AssertEquals('Drop function', 'DROP FUNCTION dd_f_order_total', FEngine.DropProcedureSQL(lProc));
  lProc.Deterministic := True;
  lProc.Comment := 'Total';
  FDD.SourceDialect := 'PostgreSQL';
  lProc.ReturnType := 'numeric';
  lProc.Params.Clear;
  lProc.Body := 'RETURN 1';
  AssertEquals('Deterministic function with a comment, return type of another dialect',
    'CREATE FUNCTION dd_f_order_total () RETURNS DECIMAL(65,30)' + LineEnding + 'DETERMINISTIC' + LineEnding
    + 'COMMENT ''Total''' + LineEnding + 'RETURN 1', FEngine.CreateProcedureSQL(lProc));
end;


procedure TTestDDMySQLSQL.TestCreateProcedure;

var
  lProc: TDDProcedureDef;

begin
  lProc := FDD.Procedures.AddProcedure('dd_p_add_line');
  with lProc.Params.AddParam('a_order_year') do
    FieldType := ftSmallint;
  with lProc.Params.AddParam('a_total') do
    begin
    FieldType := ftInteger;
    Direction := pdOut;
    end;
  with lProc.Params.AddParam('a_x') do
    begin
    FieldType := ftString;
    Size := 10;
    Direction := pdInOut;
    end;
  lProc.Body := 'BEGIN END';
  AssertEquals('Procedure', 'CREATE PROCEDURE dd_p_add_line (IN a_order_year SMALLINT, OUT a_total INT,'
    + ' INOUT a_x VARCHAR(10))' + LineEnding + 'BEGIN END', FEngine.CreateProcedureSQL(lProc));
  AssertEquals('Drop procedure', 'DROP PROCEDURE dd_p_add_line', FEngine.DropProcedureSQL(lProc));
  lProc := FDD.Procedures.AddProcedure('dd_extra.dd_p');
  lProc.Body := 'SELECT 1';
  AssertEquals('Procedure in a schema', 'CREATE PROCEDURE dd_extra.dd_p ()' + LineEnding + 'SELECT 1',
    FEngine.CreateProcedureSQL(lProc));
end;


procedure TTestDDMySQLSQL.TestCreateTrigger;

var
  lTrigger: TDDTriggerDef;

begin
  lTrigger := FDD.Triggers.AddTrigger('dd_tr_order_line_audit', 'dd_order_line');
  lTrigger.Timing := trAfter;
  lTrigger.Events := [teInsert];
  lTrigger.Body := 'INSERT INTO x VALUES (1)';
  AssertEquals('Row trigger', 'CREATE TRIGGER dd_tr_order_line_audit AFTER INSERT ON dd_order_line FOR EACH ROW'
    + LineEnding + 'INSERT INTO x VALUES (1)', FEngine.CreateTriggerSQL(lTrigger));
  AssertEquals('Drop trigger', 'DROP TRIGGER dd_tr_order_line_audit', FEngine.DropTriggerSQL(lTrigger));
  lTrigger := FDD.Triggers.AddTrigger('dd_tr_log', 'dd_extra.dd_audit_log');
  lTrigger.Timing := trBefore;
  lTrigger.Events := [teUpdate, teDelete];
  lTrigger.ForEachRow := False;
  lTrigger.Body := 'BEGIN END';
  AssertEquals('Trigger in the schema of its table, first event only',
    'CREATE TRIGGER dd_extra.dd_tr_log BEFORE UPDATE ON dd_extra.dd_audit_log FOR EACH ROW' + LineEnding + 'BEGIN END',
    FEngine.CreateTriggerSQL(lTrigger));
  AssertEquals('Drop trigger in a schema', 'DROP TRIGGER dd_extra.dd_tr_log', FEngine.DropTriggerSQL(lTrigger));
  AddTable('dd_product', 'dd_extra');
  lTrigger := FDD.Triggers.AddTrigger('dd_tr_a', 'dd_product');
  lTrigger.Events := [teUpdate];
  lTrigger.Position := 1;
  lTrigger.Body := 'SET NEW.stock = 0';
  lTrigger := FDD.Triggers.AddTrigger('dd_tr_b', 'dd_product');
  lTrigger.Events := [teUpdate];
  lTrigger.Position := 2;
  lTrigger.Body := 'SET NEW.stock = 1';
  AssertEquals('Schema from the dictionary and order of triggers',
    'CREATE TRIGGER dd_extra.dd_tr_b BEFORE UPDATE ON dd_extra.dd_product FOR EACH ROW FOLLOWS dd_tr_a' + LineEnding
    + 'SET NEW.stock = 1', FEngine.CreateTriggerSQL(lTrigger));
end;


procedure TTestDDMySQLSQL.TestComments;

begin
  AssertEquals('Table', 'ALTER TABLE dd_customer COMMENT = ''Customers''',
    FEngine.CreateCommentSQL(otTable, 'dd_customer', 'Customers'));
  AssertEquals('Table in a schema', 'ALTER TABLE dd_extra.dd_audit_log COMMENT = ''Log''',
    FEngine.CreateCommentSQL(otTable, 'dd_extra.dd_audit_log', 'Log'));
  AssertEquals('Empty comment removes it', 'ALTER TABLE dd_customer COMMENT = ''''',
    FEngine.CreateCommentSQL(otTable, 'dd_customer', ''));
  AssertEquals('Column comments are part of the column', '', FEngine.CreateCommentSQL(otField, 'dd_customer.name', 'N'));
  AssertEquals('View has no comment', '', FEngine.CreateCommentSQL(otViewDef, 'dd_v', 'V'));
  AssertEquals('Routine comments are part of the routine', '', FEngine.CreateCommentSQL(otProcedureDef, 'dd_p', 'P'));
end;


procedure TTestDDMySQLSQL.TestGrants;

var
  lGrant: TDDGrantDef;

begin
  FDD.Procedures.AddProcedure('dd_p_add_line');
  FDD.Procedures.AddProcedure('dd_f_order_total').Kind := pkFunction;
  AddTable('dd_audit_log', 'dd_extra');
  lGrant := FDD.Grants.AddGrant(otTable, 'dd_customer', 'dd_r_reader');
  lGrant.Privileges := [gpSelect];
  AssertEquals('Table', 'GRANT SELECT ON dd_customer TO dd_r_reader', FEngine.CreateGrantSQL(lGrant));
  AssertEquals('Revoke', 'REVOKE SELECT ON dd_customer FROM dd_r_reader', FEngine.RevokeGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otProcedureDef, 'dd_p_add_line', 'dd_r_reader');
  lGrant.Privileges := [gpExecute];
  AssertEquals('Procedure', 'GRANT EXECUTE ON PROCEDURE dd_p_add_line TO dd_r_reader', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otProcedureDef, 'dd_f_order_total', 'dd_r_reader');
  lGrant.Privileges := [gpExecute];
  AssertEquals('Function', 'GRANT EXECUTE ON FUNCTION dd_f_order_total TO dd_r_reader', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otSchemaDef, 'dd_extra', 'dd_r_reader');
  lGrant.Privileges := [gpSelect, gpInsert];
  AssertEquals('Database', 'GRANT SELECT, INSERT ON dd_extra.* TO dd_r_reader', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otTable, 'dd_audit_log', 'dd_r_reader');
  lGrant.Privileges := [gpSelect, gpUpdate];
  lGrant.FieldNames := 'table_name;operation';
  AssertEquals('Column grant on a table in a schema', 'GRANT SELECT (table_name, operation), UPDATE (table_name, operation)'
    + ' ON dd_extra.dd_audit_log TO dd_r_reader', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otTable, 'dd_product', 'fpc@localhost');
  lGrant.Privileges := [gpInsert];
  lGrant.WithGrantOption := True;
  AssertEquals('User with host and grant option', 'GRANT INSERT ON dd_product TO `fpc`@`localhost` WITH GRANT OPTION',
    FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otRoleDef, 'dd_r_reader', 'fpc@localhost');
  AssertEquals('Role', 'GRANT dd_r_reader TO `fpc`@`localhost`', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otTable, 'dd_order', 'PUBLIC');
  lGrant.Privileges := [gpSelect];
  AssertEquals('No PUBLIC', '', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otSchemaDef, 'dd_extra', 'dd_r_usage');
  lGrant.Privileges := [gpUsage];
  AssertEquals('Only privileges MySQL does not have', '', FEngine.CreateGrantSQL(lGrant));
end;


procedure TTestDDMySQLSQL.TestAlterTable;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  lTable := AddTable('dd_customer');
  lField := AddField(lTable, 'email', ftString, 250, 0, True);
  AssertEquals('Type', 'ALTER TABLE dd_customer MODIFY COLUMN email VARCHAR(250) NOT NULL', FEngine.AlterFieldTypeSQL(lField));
  AssertEquals('Not null', 'ALTER TABLE dd_customer MODIFY COLUMN email VARCHAR(250) NOT NULL',
    FEngine.AlterFieldNullSQL(lField));
  lField.Required := False;
  AssertEquals('Null', 'ALTER TABLE dd_customer MODIFY COLUMN email VARCHAR(250)', FEngine.AlterFieldNullSQL(lField));
  lField.DBDefault := '''x''';
  AssertEquals('Default', 'ALTER TABLE dd_customer ALTER COLUMN email SET DEFAULT ''x''', FEngine.AlterFieldDefaultSQL(lField));
  lField.DBDefault := 'curdate()';
  AssertEquals('Expression default', 'ALTER TABLE dd_customer ALTER COLUMN email SET DEFAULT (curdate())',
    FEngine.AlterFieldDefaultSQL(lField));
  lField.DBDefault := '';
  AssertEquals('Drop default', 'ALTER TABLE dd_customer ALTER COLUMN email DROP DEFAULT', FEngine.AlterFieldDefaultSQL(lField));
  AssertEquals('Rename field', 'ALTER TABLE dd_customer RENAME COLUMN email TO email_address',
    FEngine.RenameFieldSQL(lField, 'email_address'));
  AssertEquals('Drop field', 'ALTER TABLE dd_customer DROP COLUMN email', FEngine.DropFieldSQL(lField));
  lField := AddField(lTable, 'updated_at', ftDateTime);
  lField.DBDefault := 'CURRENT_TIMESTAMP ON UPDATE CURRENT_TIMESTAMP';
  AssertEquals('On update needs the full declaration',
    'ALTER TABLE dd_customer MODIFY COLUMN updated_at DATETIME DEFAULT CURRENT_TIMESTAMP ON UPDATE CURRENT_TIMESTAMP',
    FEngine.AlterFieldDefaultSQL(lField));
  AssertEquals('Rename table in its schema', 'RENAME TABLE dd_extra.dd_audit_log TO dd_extra.dd_log',
    FEngine.RenameTableSQL(AddTable('dd_audit_log', 'dd_extra'), 'dd_log'));
end;


procedure TTestDDMySQLSQL.TestDrops;

begin
  AssertEquals('Table', 'DROP TABLE dd_extra.dd_audit_log', FEngine.DropTableSQL(AddTable('dd_audit_log', 'dd_extra')));
  AssertEquals('Sequence', '', FEngine.DropSequenceSQL(FDD.Sequences.AddSequence('dd_seq')));
  AssertEquals('Create sequence', '', FEngine.CreateSequenceSQL(FDD.Sequences.SequenceByName('dd_seq')));
  AssertEquals('Sequence value', '', FEngine.SetSequenceValueSQL(FDD.Sequences.SequenceByName('dd_seq'), 10));
  AssertEquals('Schema', 'CREATE SCHEMA dd_extra', FEngine.CreateSchemaSQL(FDD.Schemas.AddSchema('dd_extra')));
  AssertEquals('Drop schema', 'DROP SCHEMA dd_extra', FEngine.DropSchemaSQL(FDD.Schemas.SchemaByName('dd_extra')));
  AssertEquals('Role', 'CREATE ROLE dd_r_reader', FEngine.CreateRoleSQL(FDD.Roles.AddRole('dd_r_reader')));
  AssertEquals('Drop role', 'DROP ROLE dd_r_reader', FEngine.DropRoleSQL(FDD.Roles.FindRole('dd_r_reader')));
  AssertEquals('Exception', '', FEngine.CreateExceptionSQL(FDD.Exceptions.AddException('dd_e')));
end;


procedure TTestDDMySQLSQL.TestScript;

var
  lTable: TDDTableDef;
  lProc: TDDProcedureDef;
  lBuilder: TDDScriptBuilder;
  lScript: TStringList;

begin
  lTable := AddTable('dd_t');
  AddField(lTable, 'id', ftInteger, 0, 0, True);
  lProc := FDD.Procedures.AddProcedure('dd_p');
  lProc.Body := 'BEGIN' + LineEnding + '  SELECT 1;' + LineEnding + 'END';
  lScript := TStringList.Create;
  lBuilder := TDDScriptBuilder.Create(nil);
  try
    lBuilder.Dictionary := FDD;
    lBuilder.Engine := FEngine;
    lBuilder.CreateScript(lScript);
    AssertTrue('SET TERM before the procedure: ' + lScript.Text, lScript.IndexOf('SET TERM ^ ;') >= 0);
    AssertTrue('SET TERM after the procedure: ' + lScript.Text, lScript.IndexOf('SET TERM ; ^') > lScript.IndexOf('SET TERM ^ ;'));
    AssertTrue('Procedure ends with ^: ' + lScript.Text, lScript.IndexOf('END^') >= 0);
    lBuilder.SetTermStyle := tsDelimiter;
    lBuilder.CreateScript(lScript);
    AssertTrue('DELIMITER before the procedure: ' + lScript.Text, lScript.IndexOf('DELIMITER ^') >= 0);
    AssertTrue('DELIMITER after the procedure: ' + lScript.Text, lScript.IndexOf('DELIMITER ;') > lScript.IndexOf('DELIMITER ^'));
    AssertEquals('No SET TERM: ' + lScript.Text, -1, lScript.IndexOf('SET TERM ^ ;'));
  finally
    lBuilder.Free;
    lScript.Free;
  end;
end;


{ TTestDDMySQLImport }

function TTestDDMySQLImport.Connector: TSQLDBConnector;

begin
  Result := DBConnector as TSQLDBConnector;
end;


procedure TTestDDMySQLImport.CheckMySQL;

begin
  if SQLServerType <> ssMySQL then
    Ignore('MySQL import tests need a MySQL connection');
end;


procedure TTestDDMySQLImport.SetUp;

begin
  inherited SetUp;
  FExtraDrops := TStringList.Create;
  FDD := TFPDataDictionary.Create;
  if SQLServerType <> ssMySQL then
    Exit;
  with Connector do
    LoadDDFixture(Connection, Transaction, SQLServerType);
  FEngine := TSQLDBMySql80DDEngine.Create(nil);
  FEngine.AttachConnection(Connector.Connection, Connector.Transaction);
end;


procedure TTestDDMySQLImport.TearDown;

var
  lIndex: Integer;

begin
  FreeAndNil(FEngine);
  if SQLServerType = ssMySQL then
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


procedure TTestDDMySQLImport.ExecSQL(const aSQL: string);

begin
  with Connector do
    begin
    if not Transaction.Active then
      Transaction.StartTransaction;
    Connection.ExecuteDirect(aSQL, Transaction);
    Transaction.Commit;
    end;
end;


procedure TTestDDMySQLImport.CreateExtra(const aCreateSQL, aDropSQL: string);

begin
  FExtraDrops.Add(aDropSQL);
  ExecSQL(aCreateSQL);
end;


procedure TTestDDMySQLImport.Import(aOptions: TDDImportOptions);

begin
  FDD.Clear;
  FEngine.ImportDatadict(FDD, aOptions, False);
end;


procedure TTestDDMySQLImport.DoCompareValue(aSender: TObject; const aPath, aPropName: string; aExpected,
  aActual: TObject; const aExpectedValue, aActualValue: string; var aEqual: Boolean);

var
  lExpected, lActual: Double;

begin
  if aEqual then
    Exit;
  if aPropName = 'IdentityStart' then
    aEqual := StrToInt64Def(aActualValue, 0) >= StrToInt64Def(aExpectedValue, 0)
  else if (aPropName = 'DBDefault') and TryStrToFloat(aExpectedValue, lExpected)
          and TryStrToFloat(aActualValue, lActual) then
    aEqual := lExpected = lActual
  else if TDDDictionaryComparer(aSender).SourceProperties.IndexOf(aPropName) >= 0 then
    aEqual := MyNormalizeExpression(aExpectedValue) = MyNormalizeExpression(aActualValue);
end;


procedure TTestDDMySQLImport.DoIgnoreItem(aSender: TObject; const aPath: string; aItem: TCollectionItem;
  aMissing: Boolean; var aIgnore: Boolean);

begin
  if aIgnore then
    Exit;
  if aMissing then
    aIgnore := ((aItem is TDDRoleDef) or (aItem is TDDGrantDef)) and not FEngine.PrivilegeTablesReadable
  else if Pos('].', aPath) = 0 then
    aIgnore := not IsFixtureItem(aItem);
end;


procedure TTestDDMySQLImport.TestImportMatchesReference;

var
  lExpected: TFPDataDictionary;
  lComparer: TDDDictionaryComparer;

begin
  CheckMySQL;
  Import;
  lExpected := TFPDataDictionary.Create;
  lComparer := TDDDictionaryComparer.Create;
  try
    BuildDDReference(lExpected, ssMySQL);
    lComparer.AddImportIgnores(ssMySQL);
    lComparer.OnCompareValue := @DoCompareValue;
    lComparer.OnIgnoreItem := @DoIgnoreItem;
    AssertDictionariesEqual('Import of the MySQL fixture', lExpected, FDD, lComparer);
  finally
    lComparer.Free;
    lExpected.Free;
  end;
end;


procedure TTestDDMySQLImport.TestSourceInfo;

begin
  CheckMySQL;
  Import([ioTables, ioFields]);
  AssertEquals('Source dialect', 'MySQL', FDD.SourceDialect);
  AssertTrue('Source version is a number: ' + FDD.SourceVersion,
    (FDD.SourceVersion <> '') and (FDD.SourceVersion[1] in ['1'..'9']) and (Pos(' ', FDD.SourceVersion) = 0));
  AssertEquals('Engine reports the same version', FDD.SourceVersion, FEngine.ServerVersion);
  AssertEquals('Base class reports the version', FDD.SourceVersion, TFPDDEngine(FEngine).ServerVersion);
  AssertEquals('MariaDB is recognized', Pos('MariaDB', FDD.SourceVersion) > 0, FEngine.IsMariaDB);
end;


procedure TTestDDMySQLImport.TestSchemaNames;

begin
  CheckMySQL;
  Import;
  AssertEquals('Second database', 'dd_extra', FDD.Tables.TableByName('dd_audit_log').SchemaName);
  AssertEquals('Table in the current database', '', FDD.Tables.TableByName('dd_customer').SchemaName);
  AssertEquals('View', '', FDD.Views.ViewByName('dd_v_order_total').SchemaName);
  AssertEquals('Procedure', '', FDD.Procedures.ProcedureByName('dd_p_add_line').SchemaName);
  AssertNotNull('Second database is a schema', FDD.Schemas.FindSchema('dd_extra'));
  AssertNull('The current database is not a schema', FDD.Schemas.FindSchema(Connector.Connection.DatabaseName));
  AssertNull('No system database', FDD.Schemas.FindSchema('mysql'));
end;


procedure TTestDDMySQLImport.TestDefaultSchemaOnly;

begin
  CheckMySQL;
  FEngine.DefaultSchemaOnly := True;
  Import;
  AssertNotNull('Table in the current database', FDD.Tables.FindTable('dd_customer'));
  AssertNull('Table in the second database', FDD.Tables.FindTable('dd_audit_log'));
  AssertNotNull('View in the current database', FDD.Views.FindView('dd_v_order_total'));
  AssertNull('Second database', FDD.Schemas.FindSchema('dd_extra'));
end;


procedure TTestDDMySQLImport.TestFields;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  CheckMySQL;
  Import;
  lTable := FDD.Tables.TableByName('dd_customer');
  lField := lTable.Fields.FieldByName('name');
  AssertEquals('Collation', 'utf8mb4_bin', lField.Collation);
  AssertEquals('Character set', 'utf8mb4', lField.CharacterSet);
  AssertEquals('Comment', 'Customer display name', lField.Comment);
  AssertEquals('Native type', 'varchar(100)', lField.DBTypeName);
  AssertEquals('Size', 100, lField.Size);
  AssertTrue('Required', lField.Required);
  lField := lTable.Fields.FieldByName('code');
  AssertEquals('Default collation is not stored', '', lField.Collation);
  AssertEquals('Default character set is not stored', '', lField.CharacterSet);
  lField := lTable.Fields.FieldByName('id');
  AssertTrue('Auto increment', lField.IdentityKind = ikByDefault);
  AssertEquals('Next value after the sample row', 2, lField.IdentityStart);
  AssertEquals('Increment', 1, lField.IdentityIncrement);
  AssertEquals('Auto increment has no default', '', lField.DBDefault);
  lField := lTable.Fields.FieldByName('is_active');
  AssertTrue('Boolean', lField.FieldType = ftBoolean);
  AssertEquals('Boolean native type', 'tinyint(1)', lField.DBTypeName);
  AssertEquals('Boolean default', 'TRUE', lField.DBDefault);
  AssertEquals('Numeric default as the server shows it', '0.00', lTable.Fields.FieldByName('credit_limit').DBDefault);
  AssertEquals('Timestamp default', 'CURRENT_TIMESTAMP', lTable.Fields.FieldByName('created_at').DBDefault);
  AssertFalse('Nullable timestamp', lTable.Fields.FieldByName('updated_at').Required);
  AssertEquals('No default', '', lTable.Fields.FieldByName('updated_at').DBDefault);
  AssertTrue('Text', lTable.Fields.FieldByName('notes').FieldType = ftMemo);
  lTable := FDD.Tables.TableByName('dd_product');
  lField := lTable.Fields.FieldByName('legacy_code');
  AssertEquals('Character set of a column', 'latin1', lField.CharacterSet);
  AssertEquals('Default collation of that character set', '', lField.Collation);
  lField := lTable.Fields.FieldByName('price_incl');
  AssertEquals('Generated column', '`price` * 1.21', lField.ComputedExpression);
  AssertFalse('Virtual', lField.ComputedStored);
  AssertTrue('Decimal', lField.FieldType = ftBCD);
  AssertEquals('Scale', 4, lField.Size);
  AssertEquals('Precision', 16, lField.Precision);
  AssertTrue('Float', lTable.Fields.FieldByName('weight_ratio').FieldType = ftSingle);
  AssertTrue('Double', lTable.Fields.FieldByName('weight').FieldType = ftFloat);
  AssertTrue('Blob', lTable.Fields.FieldByName('photo').FieldType = ftBlob);
  lField := FDD.Tables.TableByName('dd_order').Fields.FieldByName('status');
  AssertEquals('Enum native type', 'enum(''new'',''paid'',''shipped'',''cancelled'')', lField.DBTypeName);
  AssertEquals('Enum size', 9, lField.Size);
  AssertEquals('Quoted literal default', '''new''', lField.DBDefault);
  AssertEquals('Expression default', 'curdate()', FDD.Tables.TableByName('dd_order').Fields.FieldByName('order_date').DBDefault);
  lField := FDD.Tables.TableByName('dd_audit_log').Fields.FieldByName('id');
  AssertTrue('Big auto increment', lField.FieldType = ftLargeint);
  AssertEquals('Next value of the audit log', 1002, lField.IdentityStart);
end;


procedure TTestDDMySQLImport.TestIndexes;

var
  lIndexes: TDDIndexDefs;
  lIndex: TDDIndexDef;

begin
  CheckMySQL;
  Import;
  lIndexes := FDD.Tables.TableByName('dd_order').Indexes;
  lIndex := lIndexes.IndexByName('PRIMARY');
  AssertTrue('Primary key', lIndex.Options = [ixPrimary, ixUnique]);
  AssertEquals('Primary key constraint', 'PRIMARY', lIndex.ConstraintName);
  AssertEquals('Primary key fields', 'order_year;order_no', lIndex.Fields);
  AssertEquals('Table primary key name', 'PRIMARY', FDD.Tables.TableByName('dd_order').PrimaryKeyConstraintName);
  lIndex := lIndexes.IndexByName('ix_dd_order_date_desc');
  AssertTrue('Descending', lIndex.Options = [ixDescending]);
  AssertEquals('Descending fields', 'order_date', lIndex.DescFields);
  AssertEquals('Default method is left empty', '', lIndex.IndexMethod);
  AssertEquals('Plain index has no constraint', '', lIndex.ConstraintName);
  lIndexes := FDD.Tables.TableByName('dd_customer').Indexes;
  lIndex := lIndexes.IndexByName('ix_dd_customer_email_lower');
  AssertTrue('Expression', lIndex.Options = [ixExpression]);
  AssertEquals('Expression text', 'lower(`email`)', lIndex.Expression);
  AssertEquals('No fields', '', lIndex.Fields);
  AssertEquals('Unique key index', 'uq_dd_customer_code', lIndexes.IndexByName('uq_dd_customer_code').ConstraintName);
  lIndexes := FDD.Tables.TableByName('dd_order_line').Indexes;
  AssertEquals('Foreign key index', 'fk_dd_order_line_product',
    lIndexes.IndexByName('fk_dd_order_line_product').ConstraintName);
  lIndex := FDD.Tables.TableByName('dd_product').Indexes.IndexByName('ux_dd_product_description');
  AssertTrue('Unique index', lIndex.Options = [ixUnique]);
end;


procedure TTestDDMySQLImport.TestForeignKeys;

var
  lKey: TDDForeignKeyDef;

begin
  CheckMySQL;
  Import;
  lKey := FDD.Tables.TableByName('dd_order_line').ForeignKeys.ForeignKeyByName('fk_dd_order_line_order');
  AssertEquals('Key fields', 'order_year;order_no', lKey.KeyFields);
  AssertEquals('Referenced table', 'dd_order', lKey.ReferencesTable);
  AssertEquals('Referenced fields', 'order_year;order_no', lKey.ReferencedFields);
  AssertTrue('On delete', lKey.OnDelete = faCascade);
  AssertTrue('On update', lKey.OnUpdate = faCascade);
  AssertTrue('Not deferrable', lKey.Deferrable = dfNotDeferrable);
  AssertEquals('No match type', '', lKey.MatchType);
  lKey := FDD.Tables.TableByName('dd_order_line').ForeignKeys.ForeignKeyByName('fk_dd_order_line_product');
  AssertTrue('Set null', lKey.OnDelete = faSetNull);
  lKey := FDD.Tables.TableByName('dd_order').ForeignKeys.ForeignKeyByName('fk_dd_order_customer');
  AssertTrue('No action', lKey.OnDelete = faNoAction);
end;


procedure TTestDDMySQLImport.TestConstraints;

var
  lTable: TDDTableDef;

begin
  CheckMySQL;
  Import;
  lTable := FDD.Tables.TableByName('dd_order_line');
  AssertEquals('Check count', 2, lTable.CheckConstraints.Count);
  AssertEquals('Check expression', '`quantity` > 0',
    lTable.CheckConstraints.CheckConstraintByName('ck_dd_order_line_quantity').Expression);
  AssertEquals('Check with literals', '`operation` in (''I'',''U'',''D'')',
    FDD.Tables.TableByName('dd_audit_log').CheckConstraints.CheckConstraintByName('ck_dd_audit_log_operation').Expression);
  lTable := FDD.Tables.TableByName('dd_customer');
  AssertEquals('Unique count', 1, lTable.UniqueConstraints.Count);
  AssertEquals('Unique fields', 'code', lTable.UniqueConstraints.UniqueConstraintByName('uq_dd_customer_code').Fields);
  AssertEquals('Domain checks are table checks', 3, lTable.CheckConstraints.Count);
  AssertEquals('Unique index is a unique key', 'description',
    FDD.Tables.TableByName('dd_product').UniqueConstraints.UniqueConstraintByName('ux_dd_product_description').Fields);
end;


procedure TTestDDMySQLImport.TestViews;

var
  lView: TDDViewDef;

begin
  CheckMySQL;
  Import;
  lView := FDD.Views.ViewByName('dd_v_order_total');
  AssertEquals('Column names', 'order_year;order_no;customer_id;line_total', lView.ColumnNames);
  AssertTrue('Source', Pos('select', LowerCase(TrimLeft(lView.Source))) = 1);
  AssertEquals('Current database is not named in the source', 0,
    Pos('`' + Connector.Connection.DatabaseName + '`.', lView.Source));
  AssertEquals('Result columns', 4, lView.Fields.Count);
  AssertTrue('Result column type', lView.Fields.FieldByName('order_no').FieldType = ftInteger);
  AssertTrue('No check option', lView.CheckOption = vcNone);
  AssertEquals('Source dialect', 'MySQL', lView.SourceDialect);
end;


procedure TTestDDMySQLImport.TestRoutines;

var
  lProc: TDDProcedureDef;

begin
  CheckMySQL;
  Import;
  AssertEquals('Routine count', 2, FixtureCount(FDD.Procedures));
  lProc := FDD.Procedures.ProcedureByName('dd_p_add_line');
  AssertTrue('Procedure', lProc.Kind = pkProcedure);
  AssertEquals('Parameters', 4, lProc.Params.Count);
  AssertEquals('Parameter name', 'a_product_code', lProc.Params[2].ParamName);
  AssertTrue('Parameter type', lProc.Params[2].FieldType = ftFixedChar);
  AssertEquals('Parameter size', 8, lProc.Params[2].Size);
  AssertEquals('Parameter native type', 'char(8)', lProc.Params[2].DBTypeName);
  AssertTrue('Parameter direction', lProc.Params[2].Direction = pdIn);
  AssertTrue('Body', Pos('INSERT INTO dd_order_line', lProc.Body) > 0);
  AssertTrue('Body starts with BEGIN', Pos('BEGIN', lProc.Body) = 1);
  AssertEquals('No return type', '', lProc.ReturnType);
  lProc := FDD.Procedures.ProcedureByName('dd_f_order_total');
  AssertTrue('Function', lProc.Kind = pkFunction);
  AssertEquals('Return type', 'decimal(15,2)', lProc.ReturnType);
  AssertTrue('Return field type', lProc.ReturnFieldType = ftBCD);
  AssertEquals('Function parameters', 2, lProc.Params.Count);
  AssertFalse('Not deterministic', lProc.Deterministic);
  AssertTrue('Data access', lProc.DataAccess = dacReadsSQLData);
  AssertTrue('Definer is the default', lProc.SQLSecurity = sqsDefault);
  AssertTrue('Body starts with BEGIN: ' + lProc.Body, Pos('BEGIN', lProc.Body) = 1);
  AssertTrue('Contains SQL is the default',
    FDD.Procedures.ProcedureByName('dd_p_add_line').DataAccess = dacDefault);
  AssertEquals('Source dialect', 'MySQL', lProc.SourceDialect);
end;


procedure TTestDDMySQLImport.TestTriggers;

var
  lTrigger: TDDTriggerDef;

begin
  CheckMySQL;
  Import;
  AssertEquals('Trigger count', 2, FixtureCount(FDD.Triggers));
  lTrigger := FDD.Triggers.FindTrigger('dd_tr_order_line_audit', 'dd_order_line');
  AssertNotNull('Audit trigger', lTrigger);
  AssertTrue('After', lTrigger.Timing = trAfter);
  AssertTrue('Insert', lTrigger.Events = [teInsert]);
  AssertTrue('Row level', lTrigger.ForEachRow);
  AssertTrue('Active', lTrigger.Active);
  AssertEquals('Position', 1, lTrigger.Position);
  AssertTrue('Body', Pos('INSERT INTO dd_extra.dd_audit_log', lTrigger.Body) = 1);
  lTrigger := FDD.Triggers.FindTrigger('dd_tr_product_stock', 'dd_product');
  AssertTrue('Before', lTrigger.Timing = trBefore);
  AssertTrue('Update', lTrigger.Events = [teUpdate]);
  AssertTrue('Compound body', Pos('BEGIN', lTrigger.Body) = 1);
  AssertEquals('Table trigger list', 1, FDD.Tables.TableByName('dd_product').Triggers.Count);
end;


procedure TTestDDMySQLImport.TestRolesAndGrants;

var
  lGrant: TDDGrantDef;

begin
  CheckMySQL;
  if not FEngine.PrivilegeTablesReadable then
    Ignore('Roles and the grants of other users need SELECT on the mysql privilege tables');
  Import;
  AssertNotNull('Role', FDD.Roles.FindRole('dd_r_reader'));
  lGrant := FDD.Grants.FindGrant(otTable, 'dd_customer', 'dd_r_reader');
  AssertNotNull('Table grant', lGrant);
  AssertTrue('Select', lGrant.Privileges = [gpSelect]);
  AssertFalse('No grant option', lGrant.WithGrantOption);
  AssertNotNull('View grant', FDD.Grants.FindGrant(otViewDef, 'dd_v_customer_total', 'dd_r_reader'));
  AssertNotNull('Routine grant', FDD.Grants.FindGrant(otProcedureDef, 'dd_p_add_line', 'dd_r_reader'));
end;


procedure TTestDDMySQLImport.TestComments;

begin
  CheckMySQL;
  Import;
  AssertEquals('Table comment', 'Customers', FDD.Tables.TableByName('dd_customer').Comment);
  Import(DefaultImportOptions - [ioComments]);
  AssertEquals('Comments not imported', '', FDD.Tables.TableByName('dd_customer').Comment);
  AssertEquals('Field comment not imported', '', FDD.Tables.TableByName('dd_customer').Fields.FieldByName('name').Comment);
end;


procedure TTestDDMySQLImport.TestSystemObjects;

var
  lList: TStringList;

begin
  CheckMySQL;
  lList := TStringList.Create;
  try
    FEngine.GetTableList(lList);
    AssertTrue('Fixture table', lList.IndexOf('dd_customer') >= 0);
    AssertTrue('Table in the second database', lList.IndexOf('dd_extra.dd_audit_log') >= 0);
    AssertEquals('View is not a table', -1, lList.IndexOf('dd_v_order_total'));
    AssertEquals('No catalog table', -1, lList.IndexOf('information_schema.TABLES'));
    FEngine.ImportOptions := FEngine.ImportOptions + [ioSystemObjects];
    FEngine.GetTableList(lList);
    AssertTrue('Catalog table with system objects', lList.IndexOf('information_schema.TABLES') >= 0);
    FEngine.GetSchemaList(lList);
    AssertTrue('Catalog database with system objects', lList.IndexOf('information_schema') >= 0);
    FEngine.ImportOptions := FEngine.ImportOptions - [ioSystemObjects];
    FEngine.GetSchemaList(lList);
    AssertEquals('No catalog database', -1, lList.IndexOf('information_schema'));
    AssertEquals('No current database', -1, lList.IndexOf(Connector.Connection.DatabaseName));
    AssertTrue('Second database', lList.IndexOf('dd_extra') >= 0);
    FEngine.GetViewList(lList);
    AssertTrue('View list', lList.IndexOf('dd_v_customer_total') >= 0);
    FEngine.GetProcedureList(lList);
    AssertTrue('Routine list', lList.IndexOf('dd_f_order_total') >= 0);
    FEngine.GetTriggerList(lList);
    AssertTrue('Trigger list', lList.IndexOf('dd_tr_product_stock') >= 0);
  finally
    lList.Free;
  end;
end;


procedure TTestDDMySQLImport.TestExtraColumns;

var
  lTable: TDDTableDef;

begin
  CheckMySQL;
  CreateExtra('CREATE TABLE dd_my_types (id INT UNSIGNED NOT NULL AUTO_INCREMENT PRIMARY KEY,'
    + ' s SET(''x'',''yy'',''zzz'') DEFAULT ''x,yy'', b BIT(3) DEFAULT b''101'', j JSON,'
    + ' u TIMESTAMP NULL DEFAULT CURRENT_TIMESTAMP ON UPDATE CURRENT_TIMESTAMP,'
    + ' e DATETIME(3) DEFAULT CURRENT_TIMESTAMP(3), c VARCHAR(20) DEFAULT (CONCAT(''a'', ''it''''s'')),'
    + ' q DATE DEFAULT ''2020-01-01'', n TEXT COMMENT ''it''''s'', k INT DEFAULT 1,'
    + ' g INT GENERATED ALWAYS AS (k * 2) STORED)'
    + ' COMMENT=''Types''', 'DROP TABLE IF EXISTS dd_my_types');
  Import;
  lTable := FDD.Tables.TableByName('dd_my_types');
  AssertEquals('Table comment', 'Types', lTable.Comment);
  AssertTrue('Unsigned int', lTable.Fields.FieldByName('id').FieldType = ftLargeint);
  AssertEquals('Auto increment without rows', 1, lTable.Fields.FieldByName('id').IdentityStart);
  AssertTrue('Set', lTable.Fields.FieldByName('s').FieldType = ftString);
  AssertEquals('Set size', 8, lTable.Fields.FieldByName('s').Size);
  AssertEquals('Set default', '''x,yy''', lTable.Fields.FieldByName('s').DBDefault);
  AssertEquals('Bit default', 'b''101''', lTable.Fields.FieldByName('b').DBDefault);
  AssertTrue('Json', lTable.Fields.FieldByName('j').FieldType = ftMemo);
  AssertEquals('On update', 'CURRENT_TIMESTAMP ON UPDATE CURRENT_TIMESTAMP', lTable.Fields.FieldByName('u').DBDefault);
  AssertEquals('Timestamp with precision', 'CURRENT_TIMESTAMP(3)', lTable.Fields.FieldByName('e').DBDefault);
  AssertEquals('Expression default without introducers', 'concat(''a'',''it\''s'')', lTable.Fields.FieldByName('c').DBDefault);
  AssertEquals('Date default', '''2020-01-01''', lTable.Fields.FieldByName('q').DBDefault);
  AssertEquals('Column comment', 'it''s', lTable.Fields.FieldByName('n').Comment);
  AssertEquals('Stored generated column', '`k` * 2',lTable.Fields.FieldByName('g').ComputedExpression);
  AssertTrue('Stored', lTable.Fields.FieldByName('g').ComputedStored);
end;


procedure TTestDDMySQLImport.TestRoutineCharacteristics;

var
  lProc: TDDProcedureDef;

begin
  CheckMySQL;
  CreateExtra('CREATE PROCEDURE dd_my_p_secure () SQL SECURITY INVOKER MODIFIES SQL DATA BEGIN END',
    'DROP PROCEDURE dd_my_p_secure');
  CreateExtra('CREATE FUNCTION dd_my_f_nosql (a INT) RETURNS INT DETERMINISTIC NO SQL RETURN a + 1',
    'DROP FUNCTION dd_my_f_nosql');
  Import;
  lProc := FDD.Procedures.ProcedureByName('dd_my_p_secure');
  AssertTrue('Invoker', lProc.SQLSecurity = sqsInvoker);
  AssertTrue('Modifies SQL data', lProc.DataAccess = dacModifiesSQLData);
  AssertEquals('Body without characteristics', 'BEGIN END', Trim(lProc.Body));
  lProc := FDD.Procedures.ProcedureByName('dd_my_f_nosql');
  AssertTrue('No SQL', lProc.DataAccess = dacNoSQL);
  AssertTrue('Deterministic', lProc.Deterministic);
end;


procedure TTestDDMySQLImport.TestExtraIndexes;

var
  lIndexes: TDDIndexDefs;
  lIndex: TDDIndexDef;

begin
  CheckMySQL;
  CreateExtra('CREATE INDEX ix_dd_my_prefix ON dd_customer (name(5), email(10) DESC)', 'SELECT 1');
  CreateExtra('CREATE INDEX ix_dd_my_mixed ON dd_product (stock, (stock + 1) DESC) COMMENT ''mixed''', 'SELECT 1');
  CreateExtra('CREATE FULLTEXT INDEX ix_dd_my_ft ON dd_product (description)', 'SELECT 1');
  CreateExtra('CREATE UNIQUE INDEX ux_dd_my_commented ON dd_product (qty_small) COMMENT ''note''', 'SELECT 1');
  Import;
  lIndex := FDD.Tables.TableByName('dd_customer').Indexes.IndexByName('ix_dd_my_prefix');
  AssertTrue('Prefix index is an expression index', ixExpression in lIndex.Options);
  AssertEquals('Prefix key parts', 'name(5), email(10) DESC', lIndex.Expression);
  lIndexes := FDD.Tables.TableByName('dd_product').Indexes;
  lIndex := lIndexes.IndexByName('ix_dd_my_mixed');
  AssertEquals('Column and expression key parts', 'stock, (`stock` + 1) DESC', lIndex.Expression);
  AssertEquals('Index comment', 'mixed', lIndex.Comment);
  AssertEquals('Full text', 'fulltext', lIndexes.IndexByName('ix_dd_my_ft').IndexMethod);
  lIndex := lIndexes.IndexByName('ux_dd_my_commented');
  AssertEquals('Unique index with a comment is no constraint', '', lIndex.ConstraintName);
  AssertNull('No unique constraint for it', FDD.Tables.TableByName('dd_product').UniqueConstraints.FindUniqueConstraint('ux_dd_my_commented'));
end;


procedure TTestDDMySQLImport.TestUpdateExisting;

begin
  CheckMySQL;
  Import;
  FDD.Tables.TableByName('dd_customer').Fields.FieldByName('email').Size := 1;
  FDD.Procedures.AddProcedure('dd_f_order_total', True);
  FEngine.ImportDatadict(FDD, DefaultImportOptions, True);
  AssertEquals('Field updated', 200, FDD.Tables.TableByName('dd_customer').Fields.FieldByName('email').Size);
  AssertEquals('Routines replaced', 2, FixtureCount(FDD.Procedures));
  AssertEquals('Indexes not duplicated', 4, FDD.Tables.TableByName('dd_customer').Indexes.Count);
  AssertEquals('Triggers not duplicated', 2, FixtureCount(FDD.Triggers));
  AssertEquals('Table in the second database kept', 'dd_extra', FDD.Tables.TableByName('dd_audit_log').SchemaName);
end;


procedure TTestDDMySQLImport.TestRoundTrip;

var
  lScratch: TDDScratchDatabase;
  lBuilder: TDDScriptBuilder;
  lSQLEngine: TFPDDSQLEngine;
  lEngine: TSQLDBMySql80DDEngine;
  lStatements: TStringList;
  lCopy: TFPDataDictionary;
  lComparer: TDDDictionaryComparer;
  lIndex: Integer;

begin
  CheckMySQL;
  Import;
  RemoveForeignObjects(FDD);
  lIndex := FDD.Schemas.IndexOfSchema('dd_my_roundtrip');
  if lIndex >= 0 then
    FDD.Schemas.Items[lIndex].Free;
  with Connector do
    DropDDFixture(Connection, Transaction, SQLServerType);
  lStatements := TStringList.Create;
  lCopy := TFPDataDictionary.Create;
  lComparer := TDDDictionaryComparer.Create;
  lScratch := TDDScratchDatabase.Create(Connector.Connection, ssMySQL, 'dd_my_roundtrip');
  try
    lSQLEngine := FEngine.CreateSQLEngine;
    lBuilder := TDDScriptBuilder.Create(nil);
    try
      lBuilder.Dictionary := FDD;
      lBuilder.Engine := lSQLEngine;
      lBuilder.Options := DefaultScriptOptions - [soRoles];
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
    lEngine := TSQLDBMySql80DDEngine.Create(nil);
    try
      lEngine.AttachConnection(lScratch.Connection, lScratch.Transaction);
      lEngine.ImportDatadict(lCopy, DefaultImportOptions, False);
    finally
      lEngine.Free;
    end;
    if lScratch.Transaction.Active then
      lScratch.Transaction.Commit;
    RemoveForeignObjects(lCopy);
    lCopy.DataDictionaryName := FDD.DataDictionaryName;
    AssertDictionariesEqual('Round trip through the MySQL script', FDD, lCopy, lComparer);
  finally
    lScratch.Free;
    lComparer.Free;
    lCopy.Free;
    lStatements.Free;
  end;
end;


initialization
  RegisterTest('DataDict', TTestDDMySQLSQL);
  if UpperCase(dbconnectorname) = 'SQL' then
    RegisterTest('DataDict', TTestDDMySQLImport);
end.
