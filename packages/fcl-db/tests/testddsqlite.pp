{
  Data dictionary SQLite tests: golden SQL of the SQLite dialect engine, including
  the table rebuild, and import of the fixture schema from a live SQLite database.
}
unit TestDDSQLite;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, db, sqldb, toolsunit, sqldbtoolsunit,
  fpdatadict, fpddsqlite3, fpddscript, testddutils;

type

  { TTestDDSQLiteSQL }

  // Golden SQL of TFPDDSQLiteSQLEngine; needs no database.
  TTestDDSQLiteSQL = class(TTestCase)
  private
    FDD: TFPDataDictionary;
    FEngine: TFPDDSQLiteSQLEngine;
    function Table(const aName: string): TDDTableDef;
    function TableSQL(const aName: string): string;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestDialectRegistered;
    procedure TestCapabilities;
    procedure TestNativeTypes;
    procedure TestDefaultSQL;
    procedure TestCreateTableIdentity;
    procedure TestCreateTableCollation;
    procedure TestCreateTableComputed;
    procedure TestCreateTableForeignKeys;
    procedure TestCreateIndex;
    procedure TestCreateView;
    procedure TestCreateTrigger;
    procedure TestTriggerNeedsOneEvent;
    procedure TestScriptMultiEventTrigger;
    procedure TestNoSeparateStatements;
    procedure TestAlterTable;
    procedure TestCanAddFieldInPlace;
    procedure TestOtherDialectTypes;
    procedure TestRebuildSequence;
  end;

  { TTestDDSQLiteImport }

  // Import of the fixture schema from the SQLite test database.
  TTestDDSQLiteImport = class(TTestCase)
  private
    FDD: TFPDataDictionary;
    FEngine: TSQLDBSQLite3DDEngine;
    function Connector: TSQLDBConnector;
    procedure CheckSQLite;
    procedure Import(aDD: TFPDataDictionary);
    procedure Execute(const aSQL: string);
    function QueryValue(const aSQL: string): string;
    procedure DoIgnoreOtherObjects(aSender: TObject; const aPath: string; aItem: TCollectionItem; aMissing: Boolean;
      var aIgnore: Boolean);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestImportMatchesReference;
    procedure TestSourceInfo;
    procedure TestImportFields;
    procedure TestImportIdentity;
    procedure TestImportIndexes;
    procedure TestImportForeignKeys;
    procedure TestImportConstraints;
    procedure TestImportViews;
    procedure TestImportTriggers;
    procedure TestImportUnnamedConstraints;
    procedure TestRoundTrip;
    procedure TestRebuildTable;
  end;

implementation

const
  LE = LineEnding;


{ TTestDDSQLiteSQL }

procedure TTestDDSQLiteSQL.SetUp;

begin
  FDD := TFPDataDictionary.Create;
  BuildDDReference(FDD, ssSQLite);
  FEngine := TFPDDSQLiteSQLEngine.Create;
end;


procedure TTestDDSQLiteSQL.TearDown;

begin
  FreeAndNil(FEngine);
  FreeAndNil(FDD);
end;


function TTestDDSQLiteSQL.Table(const aName: string): TDDTableDef;

begin
  Result := FDD.Tables.TableByName(aName);
end;


function TTestDDSQLiteSQL.TableSQL(const aName: string): string;

var
  lKeys: TFPDDFieldList;
  lTable: TDDTableDef;

begin
  lTable := Table(aName);
  lKeys := TFPDDFieldList.Create(False);
  try
    if Assigned(lTable.PrimaryIndexDef) then
      lTable.Fields.FillFieldList(lTable.PrimaryIndexDef.Fields, lKeys);
    FEngine.TableDef := lTable;
    Result := FEngine.CreateCreateSQL(lKeys);
  finally
    lKeys.Free;
  end;
end;


procedure TTestDDSQLiteSQL.TestDialectRegistered;

var
  lEngine: TFPDDSQLEngine;

begin
  lEngine := CreateSQLDialectEngine('SQLite');
  try
    AssertEquals('Dialect SQLite creates the SQLite engine', TFPDDSQLiteSQLEngine, lEngine.ClassType);
  finally
    lEngine.Free;
  end;
  AssertEquals('Import engine uses the SQLite dialect', 'SQLite', TSQLDBSQLite3DDEngine.SQLDialect);
  AssertEquals('Dialect name', 'SQLite', TFPDDSQLiteSQLEngine.DialectName);
  AssertTrue('Import engine imports foreign keys', ecForeignKeys in TSQLDBSQLite3DDEngine.EngineCapabilities);
  AssertTrue('Import engine imports triggers', ecTriggers in TSQLDBSQLite3DDEngine.EngineCapabilities);
  AssertFalse('Import engine has no sequences', ecSequences in TSQLDBSQLite3DDEngine.EngineCapabilities);
  AssertFalse('Import engine has no procedures', ecProcedures in TSQLDBSQLite3DDEngine.EngineCapabilities);
  AssertFalse('Import engine has no domains', ecDomains in TSQLDBSQLite3DDEngine.EngineCapabilities);
end;


procedure TTestDDSQLiteSQL.TestCapabilities;

begin
  AssertFalse('No ALTER COLUMN TYPE', FEngine.CanAlterFieldType);
  AssertFalse('No ALTER COLUMN NULL', FEngine.CanAlterNullability);
  AssertTrue('DDL is transactional', FEngine.SupportsTransactionalDDL);
  AssertTrue('AUTOINCREMENT identity', FEngine.SupportsIdentity);
  AssertFalse('No schemas', FEngine.SupportsSchemas);
  AssertFalse('No comments', FEngine.SupportsComments);
  AssertTrue('Expression indexes', FEngine.SupportsExpressionIndexes);
  AssertTrue('IF NOT EXISTS', FEngine.SupportsIfNotExists);
  AssertTrue('AUTOINCREMENT is reserved', FEngine.IsReservedWord('autoincrement'));
  AssertFalse('NAME is not reserved', FEngine.IsReservedWord('name'));
  AssertEquals('Reserved word is quoted', '"order"', FEngine.IdentifierString('order'));
end;


procedure TTestDDSQLiteSQL.TestNativeTypes;

  procedure Check(const aType: string; aExpected: TFieldType; aSize: Integer = 0; aPrecision: Integer = 0);

  var
    lSize, lPrecision: Integer;

  begin
    AssertEquals(aType + ' field type', Ord(aExpected), Ord(FEngine.NativeTypeToFieldType(aType, lSize, lPrecision)));
    AssertEquals(aType + ' size', aSize, lSize);
    AssertEquals(aType + ' precision', aPrecision, lPrecision);
  end;

begin
  Check('INTEGER', ftInteger);
  Check('BIGINT', ftLargeint);
  Check('SMALLINT', ftSmallint);
  Check('VARCHAR(63)', ftString, 63);
  Check('varying character(5)', ftString, 5);
  Check('CHAR(8)', ftFixedChar, 8);
  Check('NUMERIC(15,2)', ftBCD, 2, 15);
  Check('NUMERIC(20,4)', ftFMTBcd, 4, 20);
  Check('DOUBLE PRECISION', ftFloat);
  Check('REAL', db.ftSingle);
  Check('BOOLEAN', ftBoolean);
  Check('DATE', ftDate);
  Check('TIME', ftTime);
  Check('TIMESTAMP', ftDateTime);
  Check('TIMESTAMP WITH TIME ZONE', ftDateTime);
  Check('TEXT', ftMemo);
  Check('BLOB', ftBlob);
  Check('', ftBlob);
  Check('UNSIGNED BIG INT', ftLargeint);
  Check('MYINTEGER', ftLargeint);
  Check('XCHARX', ftMemo);
  Check('FLOATING', ftFloat);
end;


procedure TTestDDSQLiteSQL.TestDefaultSQL;

begin
  AssertEquals('Number', '0', FEngine.DefaultSQL('0'));
  AssertEquals('Negative number', '-5', FEngine.DefaultSQL('-5'));
  AssertEquals('String', '''new''', FEngine.DefaultSQL('''new'''));
  AssertEquals('Keyword', 'CURRENT_TIMESTAMP', FEngine.DefaultSQL('CURRENT_TIMESTAMP'));
  AssertEquals('Expression', '(1+2)', FEngine.DefaultSQL('1+2'));
  AssertEquals('Function call', '(datetime(''now''))', FEngine.DefaultSQL('datetime(''now'')'));
  AssertEquals('Parenthesized expression', '(1+2)', FEngine.DefaultSQL('(1+2)'));
end;


procedure TTestDDSQLiteSQL.TestCreateTableIdentity;

begin
  FEngine.TableDef := Table('dd_audit_log');
  AssertEquals('Identity is INTEGER PRIMARY KEY AUTOINCREMENT',
    'CREATE TABLE dd_audit_log (' + LE +
    '  id INTEGER PRIMARY KEY AUTOINCREMENT,' + LE +
    '  table_name VARCHAR(63) NOT NULL,' + LE +
    '  operation CHAR(1) NOT NULL,' + LE +
    '  logged_at TIMESTAMP NOT NULL DEFAULT CURRENT_TIMESTAMP,' + LE +
    '  CONSTRAINT ck_dd_audit_log_operation CHECK (operation IN (''I'', ''U'', ''D''))' + LE +
    ')', FEngine.CreateCreateSQL(TFPDDFieldList(nil)));
end;


procedure TTestDDSQLiteSQL.TestCreateTableCollation;

begin
  AssertEquals('Collation, defaults, unique and checks inline',
    'CREATE TABLE dd_customer (' + LE +
    '  id INTEGER PRIMARY KEY AUTOINCREMENT,' + LE +
    '  code VARCHAR(10) NOT NULL,' + LE +
    '  name VARCHAR(100) NOT NULL COLLATE NOCASE,' + LE +
    '  email VARCHAR(200),' + LE +
    '  credit_limit NUMERIC(15,2) DEFAULT 0,' + LE +
    '  is_active BOOLEAN NOT NULL DEFAULT TRUE,' + LE +
    '  is_vip SMALLINT NOT NULL DEFAULT 0,' + LE +
    '  created_at TIMESTAMP NOT NULL DEFAULT CURRENT_TIMESTAMP,' + LE +
    '  updated_at TIMESTAMP,' + LE +
    '  notes TEXT,' + LE +
    '  CONSTRAINT uq_dd_customer_code UNIQUE (code),' + LE +
    '  CONSTRAINT ck_dd_customer_code CHECK (code = UPPER(code)),' + LE +
    '  CONSTRAINT ck_dd_customer_credit_limit CHECK (credit_limit >= 0),' + LE +
    '  CONSTRAINT ck_dd_customer_is_vip CHECK (is_vip IN (0, 1))' + LE +
    ')',
    TableSQL('dd_customer'));
end;


procedure TTestDDSQLiteSQL.TestCreateTableComputed;

begin
  AssertEquals('Generated column and named primary key',
    'CREATE TABLE dd_product (' + LE +
    '  product_code CHAR(8) NOT NULL,' + LE +
    '  description VARCHAR(200) NOT NULL,' + LE +
    '  legacy_code CHAR(4),' + LE +
    '  price NUMERIC(12,4) NOT NULL,' + LE +
    '  price_incl NUMERIC(16,4) GENERATED ALWAYS AS (price * 1.21) VIRTUAL,' + LE +
    '  weight DOUBLE PRECISION,' + LE +
    '  weight_ratio REAL,' + LE +
    '  qty_small SMALLINT,' + LE +
    '  stock INTEGER NOT NULL DEFAULT 0,' + LE +
    '  total_sold BIGINT DEFAULT 0,' + LE +
    '  available_from DATE,' + LE +
    '  available_time TIME,' + LE +
    '  photo BLOB,' + LE +
    '  CONSTRAINT pk_dd_product PRIMARY KEY (product_code),' + LE +
    '  CONSTRAINT ck_dd_product_price CHECK (price >= 0)' + LE +
    ')',
    TableSQL('dd_product'));
  Table('dd_product').Fields.FieldByName('price_incl').ComputedStored := True;
  AssertTrue('Stored generated column', Pos('GENERATED ALWAYS AS (price * 1.21) STORED', TableSQL('dd_product')) > 0);
end;


procedure TTestDDSQLiteSQL.TestCreateTableForeignKeys;

begin
  AssertEquals('Composite primary key and foreign keys with actions inline',
    'CREATE TABLE dd_order_line (' + LE +
    '  order_year SMALLINT NOT NULL,' + LE +
    '  order_no INTEGER NOT NULL,' + LE +
    '  line_no SMALLINT NOT NULL,' + LE +
    '  product_code CHAR(8),' + LE +
    '  quantity INTEGER NOT NULL,' + LE +
    '  unit_price NUMERIC(12,4) NOT NULL,' + LE +
    '  discount NUMERIC(5,2) NOT NULL DEFAULT 0,' + LE +
    '  CONSTRAINT pk_dd_order_line PRIMARY KEY (order_year, order_no, line_no),' + LE +
    '  CONSTRAINT ck_dd_order_line_quantity CHECK (quantity > 0),' + LE +
    '  CONSTRAINT ck_dd_order_line_discount CHECK (discount >= 0 AND discount <= 100),' + LE +
    '  CONSTRAINT fk_dd_order_line_order FOREIGN KEY (order_year, order_no) REFERENCES dd_order (order_year, order_no)'
    + ' ON DELETE CASCADE ON UPDATE CASCADE,' + LE +
    '  CONSTRAINT fk_dd_order_line_product FOREIGN KEY (product_code) REFERENCES dd_product (product_code)'
    + ' ON DELETE SET NULL ON UPDATE CASCADE' + LE +
    ')',
    TableSQL('dd_order_line'));
  with Table('dd_order_line').ForeignKeys.ForeignKeyByName('fk_dd_order_line_product') do
    begin
    OnDelete := faNoAction;
    OnUpdate := faNone;
    Deferrable := dfInitiallyDeferred;
    end;
  AssertTrue('NO ACTION and unspecified give no clause; deferrable is kept',
    Pos('REFERENCES dd_product (product_code) DEFERRABLE INITIALLY DEFERRED' + LE, TableSQL('dd_order_line')) > 0);
end;


procedure TTestDDSQLiteSQL.TestCreateIndex;

var
  lIndexes: TDDIndexDefs;

begin
  lIndexes := Table('dd_order').Indexes;
  AssertEquals('Descending index', 'CREATE INDEX ix_dd_order_date_desc ON dd_order (order_date DESC)',
    FEngine.CreateIndexSQL(lIndexes.IndexByName('ix_dd_order_date_desc')));
  AssertEquals('Composite index', 'CREATE INDEX ix_dd_order_customer_date ON dd_order (customer_id, order_date)',
    FEngine.CreateIndexSQL(lIndexes.IndexByName('ix_dd_order_customer_date')));
  AssertEquals('Partial index', 'CREATE INDEX ix_dd_order_open ON dd_order (customer_id) WHERE status <> ''cancelled''',
    FEngine.CreateIndexSQL(lIndexes.IndexByName('ix_dd_order_open')));
  AssertEquals('Expression index', 'CREATE INDEX ix_dd_customer_email_lower ON dd_customer (LOWER(email))',
    FEngine.CreateIndexSQL(Table('dd_customer').Indexes.IndexByName('ix_dd_customer_email_lower')));
  with Table('dd_customer').Indexes.IndexByName('ix_dd_customer_name') do
    begin
    CaseInsFields := 'name';
    Options := [ixUnique, ixCaseInsensitive];
    end;
  AssertEquals('Case-insensitive unique index', 'CREATE UNIQUE INDEX ix_dd_customer_name ON dd_customer (name COLLATE NOCASE)',
    FEngine.CreateIndexSQL(Table('dd_customer').Indexes.IndexByName('ix_dd_customer_name')));
  AssertEquals('Primary key index is part of CREATE TABLE', '',
    FEngine.CreateIndexSQL(Table('dd_order').Indexes.IndexByName('pk_dd_order')));
  AssertEquals('DROP INDEX', 'DROP INDEX ix_dd_order_open',
    FEngine.DropIndexSQL(lIndexes.IndexByName('ix_dd_order_open')));
end;


procedure TTestDDSQLiteSQL.TestCreateView;

var
  lView: TDDViewDef;

begin
  lView := FDD.Views.ViewByName('dd_v_order_total');
  AssertEquals('View with column names',
    'CREATE VIEW dd_v_order_total (order_year, order_no, customer_id, line_total) AS' + LE + lView.Source,
    FEngine.CreateViewSQL(lView));
  lView.Materialized := True;
  AssertEquals('DROP VIEW', 'DROP VIEW dd_v_order_total', FEngine.DropViewSQL(lView));
end;


procedure TTestDDSQLiteSQL.TestCreateTrigger;

var
  lTrigger: TDDTriggerDef;

begin
  lTrigger := FDD.Triggers.TriggerByName('dd_tr_product_stock');
  lTrigger.Body := 'BEGIN' + LE + '  SELECT RAISE(ABORT, ''Stock cannot become negative'');' + LE + 'END';
  AssertEquals('Trigger with UPDATE OF and WHEN',
    'CREATE TRIGGER dd_tr_product_stock BEFORE UPDATE OF stock ON dd_product FOR EACH ROW WHEN NEW.stock < 0' + LE +
    'BEGIN' + LE + '  SELECT RAISE(ABORT, ''Stock cannot become negative'');' + LE + 'END',
    FEngine.CreateTriggerSQL(lTrigger));
  lTrigger := FDD.Triggers.TriggerByName('dd_tr_order_line_audit');
  lTrigger.Body := 'BEGIN SELECT 1; END';
  AssertEquals('After insert trigger',
    'CREATE TRIGGER dd_tr_order_line_audit AFTER INSERT ON dd_order_line FOR EACH ROW' + LE + 'BEGIN SELECT 1; END',
    FEngine.CreateTriggerSQL(lTrigger));
  AssertEquals('DROP TRIGGER', 'DROP TRIGGER dd_tr_order_line_audit', FEngine.DropTriggerSQL(lTrigger));
end;


procedure TTestDDSQLiteSQL.TestTriggerNeedsOneEvent;

var
  lTrigger: TDDTriggerDef;
  lRaised: Boolean;

begin
  lTrigger := FDD.Triggers.TriggerByName('dd_tr_order_line_audit');
  lTrigger.Events := [teInsert, teUpdate, teDelete];
  lTrigger.SourceDialect := 'SQLite';
  lRaised := False;
  try
    FEngine.CreateTriggerSQL(lTrigger);
  except
    on E: EDataDict do
      lRaised := True;
  end;
  AssertTrue('A SQLite trigger on several events raises EDataDict', lRaised);
  lTrigger.SourceDialect := 'Firebird';
  AssertTrue('Trigger of another dialect gives text to comment out',
    Pos('AFTER INSERT OR UPDATE OR DELETE ON dd_order_line', FEngine.CreateTriggerSQL(lTrigger)) > 0);
end;


procedure TTestDDSQLiteSQL.TestScriptMultiEventTrigger;

var
  lBuilder: TDDScriptBuilder;
  lStatements: TStringList;
  lTrigger: TDDTriggerDef;

  // Number of comment statements that mention the trigger
  function TriggerComments: Integer;

  var
    lIndex: Integer;

  begin
    Result := 0;
    for lIndex := 0 to lBuilder.Statements.Count - 1 do
      with lBuilder.Statements[lIndex] do
        if (Kind = skComment) and (Pos('dd_tr_order_line_audit', SQL) > 0) then
          Inc(Result);
  end;

begin
  lTrigger := FDD.Triggers.TriggerByName('dd_tr_order_line_audit');
  lTrigger.Events := [teInsert, teUpdate, teDelete];
  lBuilder := TDDScriptBuilder.Create(nil);
  lStatements := TStringList.Create;
  try
    lBuilder.Dictionary := FDD;
    lBuilder.Engine := FEngine;
    lBuilder.Options := [soTriggers];
    lTrigger.SourceDialect := 'Firebird';
    lBuilder.CreateStatements(lStatements);
    AssertEquals('Trigger of another dialect commented out', 1, TriggerComments);
    AssertTrue('Statements without the trigger: ' + lStatements.Text,
      Pos('dd_tr_order_line_audit', lStatements.Text) = 0);
    lTrigger.SourceDialect := 'SQLite';
    lBuilder.CreateStatements(lStatements);
    AssertEquals('SQLite trigger on several events reported', 1, TriggerComments);
    AssertTrue('Statements without the trigger: ' + lStatements.Text,
      Pos('dd_tr_order_line_audit', lStatements.Text) = 0);
  finally
    lStatements.Free;
    lBuilder.Free;
  end;
end;


procedure TTestDDSQLiteSQL.TestNoSeparateStatements;

var
  lFull: TFPDataDictionary;

begin
  lFull := TFPDataDictionary.Create;
  try
    BuildDDReference(lFull);
    AssertEquals('No sequences', '', FEngine.CreateSequenceSQL(lFull.Sequences[0]));
    AssertEquals('No sequence drop', '', FEngine.DropSequenceSQL(lFull.Sequences[0]));
    AssertEquals('No sequence values', '', FEngine.SetSequenceValueSQL(lFull.Sequences[0], 10));
    AssertEquals('No domains', '', FEngine.CreateDomainSQL(lFull.Domains[0]));
    AssertEquals('No domain drop', '', FEngine.DropDomainSQL(lFull.Domains[0]));
    AssertEquals('No procedures', '', FEngine.CreateProcedureSQL(lFull.Procedures[0]));
    AssertEquals('No schemas', '', FEngine.CreateSchemaSQL(lFull.Schemas[0]));
    AssertEquals('No roles', '', FEngine.CreateRoleSQL(lFull.Roles[0]));
    AssertEquals('No grants', '', FEngine.CreateGrantSQL(lFull.Grants[0]));
    AssertEquals('No user types', '', FEngine.CreateUserTypeSQL(lFull.UserTypes[0]));
    AssertEquals('No exceptions', '', FEngine.CreateExceptionSQL(lFull.Exceptions[0]));
  finally
    lFull.Free;
  end;
  AssertEquals('No comments', '', FEngine.CreateCommentSQL(otTable, 'dd_customer', 'Customers'));
  AssertEquals('Checks are inline', '',
    FEngine.CreateCheckConstraintSQL(Table('dd_order').CheckConstraints.CheckConstraintByName('ck_dd_order_total')));
  AssertEquals('Uniques are inline', '',
    FEngine.CreateUniqueConstraintSQL(Table('dd_customer').UniqueConstraints.UniqueConstraintByName('uq_dd_customer_code')));
  AssertEquals('Foreign keys are inline', '',
    FEngine.CreateForeignKeySQL(Table('dd_order').ForeignKeys.ForeignKeyByName('fk_dd_order_customer')));
  AssertEquals('Foreign keys cannot be dropped', '',
    FEngine.DropForeignKeySQL(Table('dd_order').ForeignKeys.ForeignKeyByName('fk_dd_order_customer')));
  AssertEquals('Constraints cannot be dropped', '', FEngine.DropConstraintSQL('dd_order', 'ck_dd_order_total'));
end;


procedure TTestDDSQLiteSQL.TestAlterTable;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  lTable := Table('dd_product');
  lField := lTable.AddField('category');
  lField.FieldType := ftString;
  lField.Size := 20;
  lField.Required := True;
  lField.DBDefault := '''misc''';
  AssertEquals('ADD COLUMN', 'ALTER TABLE dd_product ADD COLUMN category VARCHAR(20) NOT NULL DEFAULT ''misc''',
    FEngine.AddFieldSQL(lField));
  lField := lTable.Fields.FieldByName('legacy_code');
  AssertEquals('DROP COLUMN', 'ALTER TABLE dd_product DROP COLUMN legacy_code', FEngine.DropFieldSQL(lField));
  AssertEquals('RENAME COLUMN', 'ALTER TABLE dd_product RENAME COLUMN legacy_code TO old_code',
    FEngine.RenameFieldSQL(lField, 'old_code'));
  AssertEquals('RENAME TABLE', 'ALTER TABLE dd_product RENAME TO dd_item', FEngine.RenameTableSQL(lTable, 'dd_item'));
  AssertEquals('DROP TABLE', 'DROP TABLE dd_product', FEngine.DropTableSQL(lTable));
  AssertEquals('No ALTER COLUMN TYPE', '', FEngine.AlterFieldTypeSQL(lField));
  AssertEquals('No ALTER COLUMN NULL', '', FEngine.AlterFieldNullSQL(lField));
  AssertEquals('No ALTER COLUMN DEFAULT', '', FEngine.AlterFieldDefaultSQL(lField));
  FEngine.TargetVersion := '3.34';
  AssertEquals('DROP COLUMN needs 3.35', '', FEngine.DropFieldSQL(lField));
  AssertEquals('RENAME COLUMN works on 3.34', 'ALTER TABLE dd_product RENAME COLUMN legacy_code TO old_code',
    FEngine.RenameFieldSQL(lField, 'old_code'));
  FEngine.TargetVersion := '3.24.0';
  AssertEquals('RENAME COLUMN needs 3.25', '', FEngine.RenameFieldSQL(lField, 'old_code'));
end;


procedure TTestDDSQLiteSQL.TestCanAddFieldInPlace;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  lTable := Table('dd_product');
  AssertTrue('Nullable column', FEngine.CanAddFieldInPlace(lTable.Fields.FieldByName('legacy_code')));
  AssertTrue('NOT NULL with a default', FEngine.CanAddFieldInPlace(lTable.Fields.FieldByName('stock')));
  AssertFalse('NOT NULL without a default', FEngine.CanAddFieldInPlace(lTable.Fields.FieldByName('price')));
  AssertFalse('Primary key column', FEngine.CanAddFieldInPlace(lTable.Fields.FieldByName('product_code')));
  AssertTrue('Virtual generated column', FEngine.CanAddFieldInPlace(lTable.Fields.FieldByName('price_incl')));
  lTable.Fields.FieldByName('price_incl').ComputedStored := True;
  AssertFalse('Stored generated column', FEngine.CanAddFieldInPlace(lTable.Fields.FieldByName('price_incl')));
  lTable := Table('dd_customer');
  AssertFalse('Identity column', FEngine.CanAddFieldInPlace(lTable.Fields.FieldByName('id')));
  AssertFalse('Unique column', FEngine.CanAddFieldInPlace(lTable.Fields.FieldByName('code')));
  AssertFalse('CURRENT_TIMESTAMP default', FEngine.CanAddFieldInPlace(lTable.Fields.FieldByName('created_at')));
  lField := lTable.Fields.FieldByName('email');
  lField.DBDefault := 'lower(''x'')';
  AssertFalse('Expression default', FEngine.CanAddFieldInPlace(lField));
end;


procedure TTestDDSQLiteSQL.TestOtherDialectTypes;

var
  lPG: TFPDataDictionary;
  lSQL: string;
  lField: TDDFieldDef;

begin
  lPG := TFPDataDictionary.Create;
  try
    BuildDDReference(lPG, ssPostgreSQL);
    lPG.SourceDialect := 'PostgreSQL';
    lField := lPG.Tables.TableByName('dd_customer').Fields.FieldByName('updated_at');
    lField.DBTypeName := 'timestamptz';
    FEngine.TableDef := lPG.Tables.TableByName('dd_customer');
    lSQL := FEngine.CreateTableSQL;
    AssertTrue('Identity with a named primary key: ' + lSQL,
      Pos('  id INTEGER CONSTRAINT pk_dd_customer PRIMARY KEY AUTOINCREMENT,', lSQL) > 0);
    AssertTrue('Domain type, NOT NULL and check: ' + lSQL,
      Pos('  code VARCHAR(10) NOT NULL CHECK (code = UPPER(code)),', lSQL) > 0);
    AssertTrue('Domain default and check: ' + lSQL,
      Pos('  credit_limit NUMERIC(15,2) DEFAULT 0 CHECK (credit_limit >= 0),', lSQL) > 0);
    AssertTrue('Native type of another dialect is mapped: ' + lSQL, Pos('  updated_at TIMESTAMP,', lSQL) > 0);
    AssertTrue('No separate primary key constraint: ' + lSQL, Pos('PRIMARY KEY (id)', lSQL) = 0);
    FEngine.TableDef := lPG.Tables.TableByName('dd_order');
    lSQL := FEngine.CreateTableSQL;
    AssertTrue('Enum becomes VARCHAR with a check: ' + lSQL,
      Pos('  status VARCHAR(9) NOT NULL DEFAULT ''new'' CHECK (status IN (''new'', ''paid'', ''shipped'', ''cancelled'')),',
      lSQL) > 0);
    lPG.SourceDialect := 'SQLite';
    FEngine.TableDef := lPG.Tables.TableByName('dd_customer');
    AssertTrue('Native type of the same dialect is kept', Pos('  updated_at timestamptz,', FEngine.CreateTableSQL) > 0);
  finally
    lPG.Free;
  end;
end;


procedure TTestDDSQLiteSQL.TestRebuildSequence;

var
  lNew: TFPDataDictionary;
  lTable: TDDTableDef;
  lField: TDDFieldDef;
  lSQL, lMap: TStringList;

begin
  lNew := TFPDataDictionary.Create;
  lSQL := TStringList.Create;
  lMap := TStringList.Create;
  try
    BuildDDReference(lNew, ssSQLite);
    lNew.Triggers.TriggerByName('dd_tr_product_stock').Body := 'BEGIN SELECT RAISE(ABORT, ''negative''); END';
    lTable := lNew.Tables.TableByName('dd_product');
    lTable.Fields.FieldByName('legacy_code').Free;
    lTable.Fields.FieldByName('weight').FieldName := 'weight_kg';
    lField := lTable.AddField('category');
    lField.FieldType := ftString;
    lField.Size := 20;
    lField.Required := True;
    lField.DBDefault := '''misc''';
    lMap.Values['weight_kg'] := 'weight';
    FEngine.RebuildTableSQL(Table('dd_product'), lTable, lSQL, lMap);
    AssertEquals('Number of rebuild statements: ' + lSQL.Text, 8, lSQL.Count);
    AssertEquals('Rebuild starts with legacy ALTER TABLE', 'PRAGMA legacy_alter_table = ON', lSQL[0]);
    AssertEquals('New table under a temporary name',
      'CREATE TABLE dd_product__rebuild (' + LE +
      '  product_code CHAR(8) NOT NULL,' + LE +
      '  description VARCHAR(200) NOT NULL,' + LE +
      '  price NUMERIC(12,4) NOT NULL,' + LE +
      '  price_incl NUMERIC(16,4) GENERATED ALWAYS AS (price * 1.21) VIRTUAL,' + LE +
      '  weight_kg DOUBLE PRECISION,' + LE +
      '  weight_ratio REAL,' + LE +
      '  qty_small SMALLINT,' + LE +
      '  stock INTEGER NOT NULL DEFAULT 0,' + LE +
      '  total_sold BIGINT DEFAULT 0,' + LE +
      '  available_from DATE,' + LE +
      '  available_time TIME,' + LE +
      '  photo BLOB,' + LE +
      '  category VARCHAR(20) NOT NULL DEFAULT ''misc'',' + LE +
      '  CONSTRAINT pk_dd_product PRIMARY KEY (product_code),' + LE +
      '  CONSTRAINT ck_dd_product_price CHECK (price >= 0)' + LE +
      ')', lSQL[1]);
    AssertEquals('Data copy of the kept and renamed fields',
      'INSERT INTO dd_product__rebuild (product_code, description, price, weight_kg, weight_ratio, qty_small, stock,'
      + ' total_sold, available_from, available_time, photo) SELECT product_code, description, price, weight,'
      + ' weight_ratio, qty_small, stock, total_sold, available_from, available_time, photo FROM dd_product', lSQL[2]);
    AssertEquals('Old table dropped', 'DROP TABLE dd_product', lSQL[3]);
    AssertEquals('New table renamed', 'ALTER TABLE dd_product__rebuild RENAME TO dd_product', lSQL[4]);
    AssertEquals('Index recreated', 'CREATE UNIQUE INDEX ux_dd_product_description ON dd_product (description)', lSQL[5]);
    AssertEquals('Trigger recreated',
      'CREATE TRIGGER dd_tr_product_stock BEFORE UPDATE OF stock ON dd_product FOR EACH ROW WHEN NEW.stock < 0' + LE +
      'BEGIN SELECT RAISE(ABORT, ''negative''); END', lSQL[6]);
    AssertEquals('Rebuild ends with modern ALTER TABLE', 'PRAGMA legacy_alter_table = OFF', lSQL[7]);
    lSQL.Clear;
    FEngine.Options := FEngine.Options + [eoAddTerminator];
    FEngine.RebuildTableSQL(Table('dd_product'), lTable, lSQL);
    AssertEquals('Terminator added with eoAddTerminator', 'DROP TABLE dd_product;', lSQL[3]);
    AssertTrue('Without a map the renamed field is not copied', Pos('weight_kg', lSQL[2]) = 0);
  finally
    lMap.Free;
    lSQL.Free;
    lNew.Free;
  end;
end;


{ TTestDDSQLiteImport }

function TTestDDSQLiteImport.Connector: TSQLDBConnector;

begin
  Result := DBConnector as TSQLDBConnector;
end;


procedure TTestDDSQLiteImport.CheckSQLite;

begin
  if SQLServerType <> ssSQLite then
    Ignore('SQLite import tests need an SQLite connection');
end;


procedure TTestDDSQLiteImport.SetUp;

begin
  FDD := TFPDataDictionary.Create;
  if SQLServerType <> ssSQLite then
    Exit;
  with Connector do
    LoadDDFixture(Connection, Transaction, SQLServerType);
  FEngine := TSQLDBSQLite3DDEngine.Create(nil);
  FEngine.AttachConnection(Connector.Connection, Connector.Transaction);
end;


procedure TTestDDSQLiteImport.TearDown;

begin
  FreeAndNil(FEngine);
  FreeAndNil(FDD);
  if SQLServerType <> ssSQLite then
    Exit;
  with Connector do
    begin
    if Transaction.Active then
      Transaction.Commit;
    Execute('DROP TABLE IF EXISTS dd_x_child');
    Execute('DROP TABLE IF EXISTS dd_x_parent');
    DropDDFixture(Connection, Transaction, SQLServerType);
    end;
end;


procedure TTestDDSQLiteImport.Import(aDD: TFPDataDictionary);

begin
  FEngine.ImportDatadict(aDD, DefaultImportOptions, False);
end;


procedure TTestDDSQLiteImport.Execute(const aSQL: string);

begin
  with Connector do
    begin
    if not Transaction.Active then
      Transaction.StartTransaction;
    Connection.ExecuteDirect(aSQL, Transaction);
    Transaction.Commit;
    end;
end;


function TTestDDSQLiteImport.QueryValue(const aSQL: string): string;

var
  lQuery: TSQLQuery;

begin
  lQuery := TSQLQuery.Create(nil);
  try
    lQuery.DataBase := Connector.Connection;
    lQuery.Transaction := Connector.Transaction;
    lQuery.SQL.Text := aSQL;
    lQuery.Open;
    if lQuery.EOF then
      Result := ''
    else
      Result := lQuery.Fields[0].AsString;
    lQuery.Close;
  finally
    lQuery.Free;
  end;
end;


procedure TTestDDSQLiteImport.DoIgnoreOtherObjects(aSender: TObject; const aPath: string; aItem: TCollectionItem;
  aMissing: Boolean; var aIgnore: Boolean);

var
  lName: string;

begin
  if aItem is TDDTableDef then
    lName := TDDTableDef(aItem).TableName
  else if aItem is TDDViewDef then
    lName := TDDViewDef(aItem).ViewName
  else if aItem is TDDTriggerDef then
    lName := TDDTriggerDef(aItem).TriggerName
  else
    Exit;
  if not SameText(Copy(lName, 1, 3), 'dd_') then
    aIgnore := True;
end;


procedure TTestDDSQLiteImport.TestImportMatchesReference;

var
  lExpected: TFPDataDictionary;
  lComparer: TDDDictionaryComparer;

begin
  CheckSQLite;
  Import(FDD);
  lExpected := TFPDataDictionary.Create;
  lComparer := TDDDictionaryComparer.Create;
  try
    BuildDDReference(lExpected, ssSQLite);
    lComparer.AddImportIgnores(ssSQLite);
    lComparer.OnIgnoreItem := @DoIgnoreOtherObjects;
    AssertDictionariesEqual('SQLite import equals the reference', lExpected, FDD, lComparer);
  finally
    lComparer.Free;
    lExpected.Free;
  end;
end;


procedure TTestDDSQLiteImport.TestSourceInfo;

begin
  CheckSQLite;
  Import(FDD);
  AssertEquals('Source dialect', 'SQLite', FDD.SourceDialect);
  AssertEquals('Source version from sqlite_version()', QueryValue('SELECT sqlite_version()'), FDD.SourceVersion);
  AssertEquals('Source version is SQLite 3', '3.', Copy(FDD.SourceVersion, 1, 2));
  AssertEquals('Base class reports the version', FDD.SourceVersion, TFPDDEngine(FEngine).ServerVersion);
  AssertFalse('sqlite_sequence is a system table', FDD.Tables.IndexOfTable('sqlite_sequence') >= 0);
end;


procedure TTestDDSQLiteImport.TestImportFields;

var
  lTable: TDDTableDef;

begin
  CheckSQLite;
  Import(FDD);
  lTable := FDD.Tables.TableByName('dd_product');
  with lTable.Fields.FieldByName('price') do
    begin
    AssertEquals('Declared type', 'NUMERIC(12,4)', DBTypeName);
    AssertEquals('NUMERIC is BCD', Ord(ftBCD), Ord(FieldType));
    AssertEquals('Scale', 4, Size);
    AssertEquals('Precision', 12, Precision);
    AssertTrue('NOT NULL', Required);
    end;
  AssertEquals('REAL is single', Ord(db.ftSingle), Ord(lTable.Fields.FieldByName('weight_ratio').FieldType));
  AssertEquals('Size of CHAR(8)', 8, lTable.Fields.FieldByName('product_code').Size);
  with lTable.Fields.FieldByName('price_incl') do
    begin
    AssertEquals('Generated expression', 'price * 1.21', ComputedExpression);
    AssertFalse('Generated column is virtual', ComputedStored);
    end;
  AssertEquals('Numeric default', '0', lTable.Fields.FieldByName('stock').DBDefault);
  AssertEquals('Hidden generated column is a field', 13, lTable.Fields.Count);
  lTable := FDD.Tables.TableByName('dd_customer');
  AssertEquals('Collation', 'NOCASE', lTable.Fields.FieldByName('name').Collation);
  AssertEquals('Keyword default', 'CURRENT_TIMESTAMP', lTable.Fields.FieldByName('created_at').DBDefault);
  AssertEquals('Boolean default', 'TRUE', lTable.Fields.FieldByName('is_active').DBDefault);
  AssertEquals('String default', '''new''', FDD.Tables.TableByName('dd_order').Fields.FieldByName('status').DBDefault);
end;


procedure TTestDDSQLiteImport.TestImportIdentity;

var
  lTable: TDDTableDef;

begin
  CheckSQLite;
  Import(FDD);
  lTable := FDD.Tables.TableByName('dd_customer');
  with lTable.Fields.FieldByName('id') do
    begin
    AssertEquals('INTEGER PRIMARY KEY AUTOINCREMENT is an identity', Ord(ikByDefault), Ord(IdentityKind));
    AssertTrue('Row id is NOT NULL', Required);
    AssertEquals('Row id is INTEGER', Ord(ftInteger), Ord(FieldType));
    end;
  AssertNull('Row id primary key has no index', lTable.PrimaryIndexDef);
  AssertEquals('Plain column is no identity', Ord(ikNone), Ord(lTable.Fields.FieldByName('code').IdentityKind));
end;


procedure TTestDDSQLiteImport.TestImportIndexes;

var
  lIndexes: TDDIndexDefs;
  lIndex: TDDIndexDef;

begin
  CheckSQLite;
  Import(FDD);
  lIndexes := FDD.Tables.TableByName('dd_order').Indexes;
  lIndex := lIndexes.IndexByName('ix_dd_order_date_desc');
  AssertEquals('Descending field', 'order_date', lIndex.DescFields);
  AssertTrue('Descending option', ixDescending in lIndex.Options);
  lIndex := lIndexes.IndexByName('ix_dd_order_open');
  AssertEquals('Partial index condition', 'status <> ''cancelled''', lIndex.WhereClause);
  AssertEquals('Partial index field', 'customer_id', lIndex.Fields);
  AssertEquals('Composite index fields', 'customer_id;order_date', lIndexes.IndexByName('ix_dd_order_customer_date').Fields);
  lIndex := lIndexes.IndexByName('pk_dd_order');
  AssertTrue('Primary key index', ixPrimary in lIndex.Options);
  AssertEquals('Primary key constraint name', 'pk_dd_order', lIndex.ConstraintName);
  AssertEquals('Composite primary key', 'order_year;order_no', lIndex.Fields);
  AssertEquals('Table primary key name', 'pk_dd_order', FDD.Tables.TableByName('dd_order').PrimaryKeyConstraintName);
  lIndex := FDD.Tables.TableByName('dd_customer').Indexes.IndexByName('ix_dd_customer_email_lower');
  AssertEquals('Expression', 'lower(email)', lIndex.Expression);
  AssertTrue('Expression option', ixExpression in lIndex.Options);
  AssertEquals('Expression index has no fields', '', lIndex.Fields);
  AssertEquals('Unique constraint index is not imported', 2, FDD.Tables.TableByName('dd_customer').Indexes.Count);
  AssertTrue('Unique index', ixUnique in FDD.Tables.TableByName('dd_product').Indexes.IndexByName('ux_dd_product_description').Options);
end;


procedure TTestDDSQLiteImport.TestImportForeignKeys;

var
  lKeys: TDDForeignKeyDefs;

begin
  CheckSQLite;
  Import(FDD);
  lKeys := FDD.Tables.TableByName('dd_order_line').ForeignKeys;
  AssertEquals('Two foreign keys', 2, lKeys.Count);
  AssertEquals('Declaration order', 'fk_dd_order_line_order', lKeys[0].KeyName);
  with lKeys.ForeignKeyByName('fk_dd_order_line_order') do
    begin
    AssertEquals('Composite key fields', 'order_year;order_no', KeyFields);
    AssertEquals('Referenced table', 'dd_order', ReferencesTable);
    AssertEquals('Referenced fields', 'order_year;order_no', ReferencedFields);
    AssertEquals('ON DELETE CASCADE', Ord(faCascade), Ord(OnDelete));
    AssertEquals('ON UPDATE CASCADE', Ord(faCascade), Ord(OnUpdate));
    end;
  AssertEquals('ON DELETE SET NULL', Ord(faSetNull), Ord(lKeys.ForeignKeyByName('fk_dd_order_line_product').OnDelete));
  with FDD.Tables.TableByName('dd_order').ForeignKeys.ForeignKeyByName('fk_dd_order_customer') do
    begin
    AssertEquals('Unspecified action is NO ACTION', Ord(faNoAction), Ord(OnDelete));
    AssertEquals('Not deferrable', Ord(dfNotDeferrable), Ord(Deferrable));
    end;
end;


procedure TTestDDSQLiteImport.TestImportConstraints;

var
  lTable: TDDTableDef;

begin
  CheckSQLite;
  Import(FDD);
  lTable := FDD.Tables.TableByName('dd_customer');
  AssertEquals('Check constraints', 3, lTable.CheckConstraints.Count);
  AssertEquals('Check expression', 'code = UPPER(code)',
    lTable.CheckConstraints.CheckConstraintByName('ck_dd_customer_code').Expression);
  AssertEquals('Unique constraints', 1, lTable.UniqueConstraints.Count);
  AssertEquals('Unique fields', 'code', lTable.UniqueConstraints.UniqueConstraintByName('uq_dd_customer_code').Fields);
  AssertEquals('Check with AND', 'discount >= 0 AND discount <= 100', FDD.Tables.TableByName('dd_order_line')
    .CheckConstraints.CheckConstraintByName('ck_dd_order_line_discount').Expression);
end;


procedure TTestDDSQLiteImport.TestImportViews;

var
  lView: TDDViewDef;

begin
  CheckSQLite;
  Import(FDD);
  lView := FDD.Views.ViewByName('dd_v_customer_total');
  AssertEquals('Column names', 'id;code;name;total', lView.ColumnNames);
  AssertEquals('Source is the SELECT', 'SELECT c.id', Copy(lView.Source, 1, 11));
  AssertEquals('Source ends with the GROUP BY', 'c.name', Copy(lView.Source, Length(lView.Source) - 5, 6));
  AssertEquals('Source dialect', 'SQLite', lView.SourceDialect);
  AssertEquals('Result columns', 4, lView.Fields.Count);
  AssertEquals('Result column name', 'total', lView.Fields[3].FieldName);
end;


procedure TTestDDSQLiteImport.TestImportTriggers;

var
  lTrigger: TDDTriggerDef;

begin
  CheckSQLite;
  Import(FDD);
  lTrigger := FDD.Triggers.FindTrigger('dd_tr_product_stock', 'dd_product');
  AssertNotNull('Trigger on its table', lTrigger);
  AssertEquals('BEFORE', Ord(trBefore), Ord(lTrigger.Timing));
  AssertTrue('UPDATE', lTrigger.Events = [teUpdate]);
  AssertEquals('UPDATE OF fields', 'stock', lTrigger.UpdateFields);
  AssertEquals('WHEN clause', 'NEW.stock < 0', lTrigger.WhenClause);
  AssertTrue('Row trigger', lTrigger.ForEachRow);
  AssertEquals('Body starts with BEGIN', 'BEGIN', Copy(lTrigger.Body, 1, 5));
  AssertEquals('Body ends with END', 'END', Copy(lTrigger.Body, Length(lTrigger.Body) - 2, 3));
  AssertTrue('Body contains the statement', Pos('RAISE(ABORT, ''Stock cannot become negative'')', lTrigger.Body) > 0);
  AssertEquals('Source dialect', 'SQLite', lTrigger.SourceDialect);
  lTrigger := FDD.Triggers.FindTrigger('dd_tr_order_line_audit', 'dd_order_line');
  AssertEquals('AFTER', Ord(trAfter), Ord(lTrigger.Timing));
  AssertTrue('INSERT', lTrigger.Events = [teInsert]);
  AssertEquals('No WHEN clause', '', lTrigger.WhenClause);
end;


procedure TTestDDSQLiteImport.TestImportUnnamedConstraints;

var
  lTable: TDDTableDef;
  lIndex: TDDIndexDef;

begin
  CheckSQLite;
  Execute('CREATE TABLE dd_x_parent (id INTEGER PRIMARY KEY, "order" TEXT COLLATE NOCASE UNIQUE)');
  Execute('CREATE TABLE dd_x_child (a INTEGER NOT NULL, b TEXT DEFAULT (1+2) CHECK (length(b) < 10),'
    + ' c INTEGER REFERENCES dd_x_parent DEFERRABLE INITIALLY DEFERRED, d MYINTEGER, /* comment, ( */'
    + ' PRIMARY KEY (a, b), CHECK (a > 0), UNIQUE (c, d))');
  Import(FDD);
  lTable := FDD.Tables.TableByName('dd_x_parent');
  with lTable.Fields.FieldByName('id') do
    begin
    AssertEquals('INTEGER PRIMARY KEY without AUTOINCREMENT is no identity', Ord(ikNone), Ord(IdentityKind));
    AssertTrue('Row id is NOT NULL', Required);
    end;
  lIndex := lTable.PrimaryIndexDef;
  AssertNotNull('Row id primary key becomes an index', lIndex);
  AssertEquals('Unnamed primary key index name', 'dd_x_parent_PK', lIndex.IndexName);
  AssertEquals('Unnamed primary key has no constraint name', '', lIndex.ConstraintName);
  AssertEquals('Row id primary key field', 'id', lIndex.Fields);
  AssertEquals('Quoted column name', 'NOCASE', lTable.Fields.FieldByName('order').Collation);
  AssertEquals('Column UNIQUE gets a name', 'order', lTable.UniqueConstraints.UniqueConstraintByName('uq_dd_x_parent_1').Fields);
  lTable := FDD.Tables.TableByName('dd_x_child');
  AssertEquals('Expression default without its parentheses', '1+2', lTable.Fields.FieldByName('b').DBDefault);
  AssertEquals('Unnamed column check', 'length(b) < 10', lTable.Fields.FieldByName('b').Constraint);
  AssertEquals('Affinity of an unknown type name', Ord(ftLargeint), Ord(lTable.Fields.FieldByName('d').FieldType));
  AssertEquals('Unnamed table check', 'a > 0', lTable.CheckConstraints.CheckConstraintByName('ck_dd_x_child_1').Expression);
  AssertEquals('Unnamed table unique', 'c;d', lTable.UniqueConstraints.UniqueConstraintByName('uq_dd_x_child_1').Fields);
  with lTable.ForeignKeys.ForeignKeyByName('fk_dd_x_child_1') do
    begin
    AssertEquals('Referenced table', 'dd_x_parent', ReferencesTable);
    AssertEquals('Referenced primary key', 'id', ReferencedFields);
    AssertEquals('Deferrable', Ord(dfInitiallyDeferred), Ord(Deferrable));
    end;
  lIndex := lTable.PrimaryIndexDef;
  AssertNotNull('Composite primary key index', lIndex);
  AssertEquals('Composite primary key fields', 'a;b', lIndex.Fields);
  AssertEquals('Unnamed composite primary key', '', lIndex.ConstraintName);
end;


procedure TTestDDSQLiteImport.TestRoundTrip;

var
  lScratch: TDDScratchDatabase;
  lEngine: TSQLDBSQLite3DDEngine;
  lSQL: TFPDDSQLEngine;
  lBuilder: TDDScriptBuilder;
  lActual: TFPDataDictionary;
  lComparer: TDDDictionaryComparer;
  lStatements: TStringList;
  I: Integer;

  // True for objects of the fixture.
  function IsFixture(const aName: string): Boolean;

  begin
    Result := SameText(Copy(aName, 1, 3), 'dd_');
  end;

begin
  CheckSQLite;
  Import(FDD);
  for I := FDD.Tables.Count - 1 downto 0 do
    if not IsFixture(FDD.Tables[I].TableName) then
      FDD.Tables[I].Free;
  for I := FDD.Views.Count - 1 downto 0 do
    if not IsFixture(FDD.Views[I].ViewName) then
      FDD.Views[I].Free;
  for I := FDD.Triggers.Count - 1 downto 0 do
    if not IsFixture(FDD.Triggers[I].TriggerName) then
      FDD.Triggers[I].Free;
  lActual := TFPDataDictionary.Create;
  lComparer := TDDDictionaryComparer.Create;
  lStatements := TStringList.Create;
  lSQL := FEngine.CreateSQLEngine;
  lBuilder := TDDScriptBuilder.Create(nil);
  lScratch := TDDScratchDatabase.Create(Connector.Connection, ssSQLite);
  lEngine := TSQLDBSQLite3DDEngine.Create(nil);
  try
    AssertEquals('Import engine creates the SQLite SQL engine', TFPDDSQLiteSQLEngine, lSQL.ClassType);
    lBuilder.Dictionary := FDD;
    lBuilder.Engine := lSQL;
    lBuilder.CreateStatements(lStatements);
    lScratch.CreateScratch;
    lScratch.Transaction.StartTransaction;
    for I := 0 to lStatements.Count - 1 do
      lScratch.Connection.ExecuteDirect(lStatements[I], lScratch.Transaction);
    lScratch.Transaction.Commit;
    lEngine.AttachConnection(lScratch.Connection, lScratch.Transaction);
    lEngine.ImportDatadict(lActual, DefaultImportOptions, False);
    lScratch.Transaction.Commit;
    AssertDictionariesEqual('Create script recreates the imported schema: ' + LE + lStatements.Text, FDD, lActual,
      lComparer);
  finally
    lEngine.Free;
    lScratch.Free;
    lBuilder.Free;
    lSQL.Free;
    lStatements.Free;
    lComparer.Free;
    lActual.Free;
  end;
end;


procedure TTestDDSQLiteImport.TestRebuildTable;

var
  lNew, lCheck: TFPDataDictionary;
  lTable: TDDTableDef;
  lField: TDDFieldDef;
  lSQL: TFPDDSQLiteSQLEngine;
  lStatements: TStringList;
  lImplicit: TSQLTransaction;
  lRaised: Boolean;
  I: Integer;

begin
  CheckSQLite;
  lNew := TFPDataDictionary.Create;
  lCheck := TFPDataDictionary.Create;
  lStatements := TStringList.Create;
  lSQL := TFPDDSQLiteSQLEngine.Create;
  try
    Import(FDD);
    Import(lNew);
    lTable := lNew.Tables.TableByName('dd_product');
    lTable.Fields.FieldByName('legacy_code').Free;
    lField := lTable.Fields.FieldByName('weight');
    lField.DBTypeName := 'NUMERIC(10,3)';
    lField := lTable.AddField('category');
    lField.FieldType := ftString;
    lField.Size := 20;
    lField.DBTypeName := 'VARCHAR(20)';
    lField.Required := True;
    lField.DBDefault := '''misc''';
    lSQL.RebuildTableSQL(FDD.Tables.TableByName('dd_product'), lTable, lStatements);
    with Connector do
      begin
      if Transaction.Active then
        Transaction.Commit;
      lImplicit := TSQLTransaction.Create(nil);
      try
        lImplicit.DataBase := Connection;
        lImplicit.Options := [stoUseImplicit];
        lImplicit.StartTransaction;
        Connection.ExecuteDirect('PRAGMA foreign_keys = OFF', lImplicit);
        lImplicit.Commit;
      finally
        lImplicit.Free;
      end;
      Transaction.StartTransaction;
      for I := 0 to lStatements.Count - 1 do
        Connection.ExecuteDirect(lStatements[I], Transaction);
      Transaction.Commit;
      end;
    AssertEquals('Rows are kept', '2', QueryValue('SELECT COUNT(*) FROM dd_product'));
    AssertEquals('Values are kept', '10', QueryValue('SELECT price FROM dd_product WHERE product_code = ''P0000001'''));
    AssertEquals('New column has its default', 'misc', QueryValue('SELECT category FROM dd_product WHERE product_code = ''P0000002'''));
    AssertEquals('Generated column still works', '12.1', QueryValue('SELECT price_incl FROM dd_product WHERE product_code = ''P0000001'''));
    AssertEquals('Order lines are kept', '2', QueryValue('SELECT COUNT(*) FROM dd_order_line'));
    AssertEquals('Foreign keys are consistent', '0', QueryValue('SELECT COUNT(*) FROM pragma_foreign_key_check'));
    AssertEquals('View on the table still works', '46.5', QueryValue('SELECT total FROM dd_v_customer_total WHERE code = ''ACME'''));
    AssertEquals('Trigger is recreated', '1',
      QueryValue('SELECT COUNT(*) FROM sqlite_master WHERE type = ''trigger'' AND name = ''dd_tr_product_stock'''));
    Connector.Transaction.Commit;
    FEngine.ImportDatadict(lCheck, DefaultImportOptions, False);
    lTable := lCheck.Tables.TableByName('dd_product');
    AssertNull('Dropped column is gone', lTable.Fields.FindField('legacy_code'));
    AssertEquals('Changed type', 'NUMERIC(10,3)', lTable.Fields.FieldByName('weight').DBTypeName);
    AssertTrue('New column is NOT NULL', lTable.Fields.FieldByName('category').Required);
    AssertNotNull('Unique index is recreated', lTable.Indexes.FindIndex('ux_dd_product_description'));
    AssertEquals('Primary key is kept', 'pk_dd_product', lTable.PrimaryKeyConstraintName);
    AssertEquals('Foreign key to the table is kept', 'dd_product',
      lCheck.Tables.TableByName('dd_order_line').ForeignKeys.ForeignKeyByName('fk_dd_order_line_product').ReferencesTable);
    lRaised := False;
    try
      Execute('UPDATE dd_product SET stock = -1');
    except
      on E: EDatabaseError do
        lRaised := True;
    end;
    if Connector.Transaction.Active then
      Connector.Transaction.Rollback;
    AssertTrue('Recreated trigger fires', lRaised);
  finally
    lSQL.Free;
    lStatements.Free;
    lCheck.Free;
    lNew.Free;
  end;
end;


initialization
  RegisterTest('DataDict', TTestDDSQLiteSQL);
  if UpperCase(dbconnectorname) = 'SQL' then
    RegisterTest('DataDict', TTestDDSQLiteImport);
end.
