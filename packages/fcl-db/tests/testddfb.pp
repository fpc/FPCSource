{
  Firebird data dictionary tests: golden SQL of the Firebird dialect engine for
  every target version, and import of the fixture schema from a live server.
  See the file COPYING.FPC, included in this distribution, for details about the copyright.
}
unit testddfb;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, db, sqldb, fpcunit, testregistry, toolsunit, sqldbtoolsunit,
  fpdatadict, fpddsqldb, fpddfb, fpddscript, testddutils;

type

  { TTestDDFBSQL }

  // Golden SQL of TFPDDFBSQLEngine; needs no database.
  TTestDDFBSQL = class(TTestCase)
  private
    FDD: TFPDataDictionary;
    FEngine: TFPDDFBSQLEngine;
    function AddTable(const aName: string): TDDTableDef;
    function AddField(aTable: TDDTableDef; const aName: string; aType: TFieldType; aSize: Integer = 0;
      aPrecision: Integer = 0): TDDFieldDef;
    procedure SetVersion(const aVersion: string);
    procedure DoRenameTable;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestRegistered;
    procedure TestCapabilities;
    procedure TestReservedWords;
    procedure TestFieldTypes;
    procedure TestFieldDeclaration;
    procedure TestNativeTypeUse;
    procedure TestIdentity;
    procedure TestIdentityEmulation;
    procedure TestIdentityEmulationScript;
    procedure TestBoolean;
    procedure TestSequence;
    procedure TestSequenceValue;
    procedure TestException;
    procedure TestDomain;
    procedure TestUserType;
    procedure TestIndexes;
    procedure TestForeignKey;
    procedure TestConstraints;
    procedure TestView;
    procedure TestTrigger;
    procedure TestDatabaseTrigger;
    procedure TestProcedure;
    procedure TestFunction;
    procedure TestComments;
    procedure TestGrants;
    procedure TestAlterField;
    procedure TestNativeTypeToFieldType;
    procedure TestNoSchemas;
  end;

  { TTestDDFBImport }

  // Import of the fixture schema from the Firebird server of the current connection.
  TTestDDFBImport = class(TTestCase)
  private
    FEngine: TSQLDBFBDDEngine;
    FDD: TFPDataDictionary;
    function Connector: TSQLDBConnector;
    procedure CheckFirebird;
    procedure EnsureFixture;
    procedure ExecDDL(const aSQL: string; aIgnoreErrors: Boolean = False);
    procedure Import;
    procedure PruneToFixture(aDD: TFPDataDictionary);
    procedure BuildExpected(aDD: TFPDataDictionary);
    procedure AssertPartEqual(const aMsg: string; aKinds: TDDImportOptions);
    function Table(const aName: string): TDDTableDef;
    function Field(const aTable, aField: string): TDDFieldDef;
  protected
    procedure TearDown; override;
  published
    procedure TestImportFixture;
    procedure TestImportSource;
    procedure TestServerVersion;
    procedure TestImportDomains;
    procedure TestImportSequences;
    procedure TestImportExceptions;
    procedure TestImportFieldTypes;
    procedure TestImportFieldProperties;
    procedure TestImportIdentity;
    procedure TestImportComputed;
    procedure TestImportCharacterSets;
    procedure TestImportIndexes;
    procedure TestImportForeignKeys;
    procedure TestImportChecksAndUniques;
    procedure TestImportViews;
    procedure TestImportRoutines;
    procedure TestImportTriggers;
    procedure TestImportRolesAndGrants;
    procedure TestImportComments;
    procedure TestImportUpdateExisting;
    procedure TestImportSequenceTrigger;
    procedure TestImportDatabaseTrigger;
    procedure TestImportNewTypes;
    procedure TestImportColumnGrant;
    procedure TestCreateSQLEngine;
    procedure TestRoundTrip;
  end;

implementation

{ TTestDDFBSQL }

procedure TTestDDFBSQL.SetUp;

begin
  FDD := TFPDataDictionary.Create;
  FEngine := TFPDDFBSQLEngine.Create;
end;


procedure TTestDDFBSQL.TearDown;

begin
  FreeAndNil(FEngine);
  FreeAndNil(FDD);
end;


function TTestDDFBSQL.AddTable(const aName: string): TDDTableDef;

begin
  Result := FDD.Tables.FindTable(aName);
  if Result = nil then
    Result := FDD.Tables.AddTable(aName);
end;


function TTestDDFBSQL.AddField(aTable: TDDTableDef; const aName: string; aType: TFieldType; aSize: Integer;
  aPrecision: Integer): TDDFieldDef;

begin
  Result := aTable.AddField(aName);
  Result.FieldType := aType;
  Result.Size := aSize;
  Result.Precision := aPrecision;
end;


procedure TTestDDFBSQL.SetVersion(const aVersion: string);

begin
  FEngine.TargetVersion := aVersion;
end;


procedure TTestDDFBSQL.DoRenameTable;

begin
  FEngine.RenameTableSQL(AddTable('dd_t'), 'dd_t2');
end;


procedure TTestDDFBSQL.TestRegistered;

var
  lEngine: TFPDDSQLEngine;

begin
  AssertTrue('Firebird dialect is registered', FindSQLDialect('Firebird') = TFPDDFBSQLEngine);
  AssertEquals('Dialect name', 'Firebird', TFPDDFBSQLEngine.DialectName);
  AssertEquals('Import engine dialect', 'Firebird', TSQLDBFBDDEngine.SQLDialect);
  lEngine := CreateSQLDialectEngine('Firebird');
  try
    AssertEquals('Dialect engine class', TFPDDFBSQLEngine.ClassName, lEngine.ClassName);
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDFBSQL.TestCapabilities;

begin
  SetVersion('2.5');
  AssertEquals('FB 2.5 identifier length', 31, FEngine.MaxIdentifierLength);
  AssertFalse('FB 2.5 has no identity columns', FEngine.SupportsIdentity);
  AssertFalse('FB 2.5 cannot alter nullability', FEngine.CanAlterNullability);
  SetVersion('3.0');
  AssertEquals('FB 3 identifier length', 31, FEngine.MaxIdentifierLength);
  AssertTrue('FB 3 has identity columns', FEngine.SupportsIdentity);
  AssertTrue('FB 3 alters nullability', FEngine.CanAlterNullability);
  SetVersion('4.0');
  AssertEquals('FB 4 identifier length', 63, FEngine.MaxIdentifierLength);
  SetVersion('5.0');
  AssertEquals('FB 5 identifier length', 63, FEngine.MaxIdentifierLength);
  SetVersion('');
  AssertEquals('Latest version identifier length', 63, FEngine.MaxIdentifierLength);
  AssertTrue('Transactional DDL', FEngine.SupportsTransactionalDDL);
  AssertTrue('Procedural statements need SET TERM', FEngine.NeedsSetTerm);
  AssertFalse('No schemas', FEngine.SupportsSchemas);
  AssertTrue('Comments', FEngine.SupportsComments);
  AssertTrue('Expression indexes', FEngine.SupportsExpressionIndexes);
  AssertFalse('No IF NOT EXISTS', FEngine.SupportsIfNotExists);
  AssertTrue('Field types can be altered', FEngine.CanAlterFieldType);
  AssertEquals('Statement terminator', ';', FEngine.StatementTerminator);
  AssertTrue('Domains', FEngine.SupportsDomains);
  AssertFalse('No enum types', FEngine.SupportsEnumTypes);
end;


procedure TTestDDFBSQL.TestReservedWords;

begin
  AssertTrue('POSITION is reserved', FEngine.IsReservedWord('position'));
  AssertTrue('VALUE is reserved', FEngine.IsReservedWord('VALUE'));
  AssertTrue('RECREATE is reserved', FEngine.IsReservedWord('recreate'));
  AssertFalse('NAME is not reserved', FEngine.IsReservedWord('name'));
  AssertFalse('KEY is not reserved', FEngine.IsReservedWord('key'));
  AssertEquals('Reserved word is quoted', '"POSITION"', FEngine.IdentifierString('POSITION'));
  AssertEquals('Plain name is not quoted', 'dd_customer', FEngine.IdentifierString('dd_customer'));
end;


procedure TTestDDFBSQL.TestFieldTypes;

var
  lTable: TDDTableDef;

begin
  lTable := AddTable('dd_t');
  AssertEquals('Double', 'ALTER TABLE dd_t ADD f1 DOUBLE PRECISION',
    FEngine.AddFieldSQL(AddField(lTable, 'f1', ftFloat)));
  AssertEquals('Single', 'ALTER TABLE dd_t ADD f2 FLOAT', FEngine.AddFieldSQL(AddField(lTable, 'f2', db.ftSingle)));
  AssertEquals('Text blob', 'ALTER TABLE dd_t ADD f3 BLOB SUB_TYPE TEXT',
    FEngine.AddFieldSQL(AddField(lTable, 'f3', ftMemo)));
  AssertEquals('Binary blob', 'ALTER TABLE dd_t ADD f4 BLOB SUB_TYPE BINARY',
    FEngine.AddFieldSQL(AddField(lTable, 'f4', ftBlob)));
  AssertEquals('BCD', 'ALTER TABLE dd_t ADD f5 NUMERIC(15,2)',
    FEngine.AddFieldSQL(AddField(lTable, 'f5', ftBCD, 2, 15)));
  AssertEquals('Large FMTBcd on FB 4', 'ALTER TABLE dd_t ADD f6 NUMERIC(38,6)',
    FEngine.AddFieldSQL(AddField(lTable, 'f6', ftFMTBcd, 6, 38)));
  SetVersion('3.0');
  AssertEquals('Large FMTBcd on FB 3', 'ALTER TABLE dd_t ADD f6 NUMERIC(18,6)',
    FEngine.AddFieldSQL(lTable.Fields.FieldByName('f6')));
  AssertEquals('Bigint', 'ALTER TABLE dd_t ADD f7 BIGINT', FEngine.AddFieldSQL(AddField(lTable, 'f7', ftLargeint)));
  AssertEquals('Bytes', 'ALTER TABLE dd_t ADD f8 CHAR(16) CHARACTER SET OCTETS',
    FEngine.AddFieldSQL(AddField(lTable, 'f8', ftBytes, 16)));
  AssertEquals('Var bytes', 'ALTER TABLE dd_t ADD f9 VARCHAR(20) CHARACTER SET OCTETS',
    FEngine.AddFieldSQL(AddField(lTable, 'f9', ftVarBytes, 20)));
  AssertEquals('Fixed char', 'ALTER TABLE dd_t ADD f10 CHAR(8)',
    FEngine.AddFieldSQL(AddField(lTable, 'f10', ftFixedChar, 8)));
  AssertEquals('Timestamp', 'ALTER TABLE dd_t ADD f11 TIMESTAMP',
    FEngine.AddFieldSQL(AddField(lTable, 'f11', ftDateTime)));
  AssertEquals('Wide memo', 'ALTER TABLE dd_t ADD f12 BLOB SUB_TYPE TEXT CHARACTER SET UTF8',
    FEngine.AddFieldSQL(AddField(lTable, 'f12', ftWideMemo)));
  AssertEquals('Wide string', 'ALTER TABLE dd_t ADD f13 VARCHAR(40) CHARACTER SET UTF8',
    FEngine.AddFieldSQL(AddField(lTable, 'f13', ftWideString, 40)));
  AssertEquals('Fixed wide char', 'ALTER TABLE dd_t ADD f14 CHAR(2) CHARACTER SET UTF8',
    FEngine.AddFieldSQL(AddField(lTable, 'f14', ftFixedWideChar, 2)));
  with AddField(lTable, 'f15', ftWideString, 10) do
    CharacterSet := 'UNICODE_FSS';
  AssertEquals('Character set of the field wins', 'ALTER TABLE dd_t ADD f15 VARCHAR(10) CHARACTER SET UNICODE_FSS',
    FEngine.AddFieldSQL(lTable.Fields.FieldByName('f15')));
  AssertEquals('Plain string has no character set', 'ALTER TABLE dd_t ADD f16 VARCHAR(10)',
    FEngine.AddFieldSQL(AddField(lTable, 'f16', ftString, 10)));
end;


procedure TTestDDFBSQL.TestFieldDeclaration;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  lTable := AddTable('dd_t');
  lField := AddField(lTable, 'name', ftString, 100);
  lField.Required := True;
  lField.CharacterSet := 'UTF8';
  lField.Collation := 'UNICODE_CI';
  AssertEquals('Character set and collation',
    'ALTER TABLE dd_t ADD name VARCHAR(100) CHARACTER SET UTF8 NOT NULL COLLATE UNICODE_CI',
    FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'code', ftString, 10);
  lField.DomainName := 'dd_d_code';
  AssertEquals('Domain', 'ALTER TABLE dd_t ADD code dd_d_code', FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'price_incl', ftBCD, 4, 16);
  lField.ComputedExpression := 'price * 1.21';
  AssertEquals('Computed', 'ALTER TABLE dd_t ADD price_incl COMPUTED BY (price * 1.21)', FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'qty', ftInteger);
  lField.DBDefault := '0';
  lField.Required := True;
  lField.Constraint := 'qty >= 0';
  AssertEquals('Default, not null and check', 'ALTER TABLE dd_t ADD qty INTEGER DEFAULT 0 NOT NULL CHECK (qty >= 0)',
    FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'position', ftInteger);
  AssertEquals('Reserved field name', 'ALTER TABLE dd_t ADD "position" INTEGER', FEngine.AddFieldSQL(lField));
end;


procedure TTestDDFBSQL.TestNativeTypeUse;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  lTable := AddTable('dd_t');
  lField := AddField(lTable, 'updated_at', ftDateTime);
  lField.DBTypeName := 'TIMESTAMP WITH TIME ZONE';
  FDD.SourceDialect := 'Firebird';
  AssertEquals('Native type on FB 4', 'ALTER TABLE dd_t ADD updated_at TIMESTAMP WITH TIME ZONE',
    FEngine.AddFieldSQL(lField));
  SetVersion('3.0');
  AssertEquals('Native type too new for FB 3', 'ALTER TABLE dd_t ADD updated_at TIMESTAMP',
    FEngine.AddFieldSQL(lField));
  SetVersion('');
  FDD.SourceDialect := 'PostgreSQL';
  lField.DBTypeName := 'timestamptz';
  AssertEquals('Native type of another dialect', 'ALTER TABLE dd_t ADD updated_at TIMESTAMP',
    FEngine.AddFieldSQL(lField));
end;


procedure TTestDDFBSQL.TestIdentity;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  lTable := AddTable('dd_t');
  lField := AddField(lTable, 'id', ftInteger);
  lField.Required := True;
  lField.IdentityKind := ikByDefault;
  lField.IdentityStart := 1;
  lField.IdentityIncrement := 1;
  SetVersion('3.0');
  AssertEquals('FB 3 identity', 'ALTER TABLE dd_t ADD id INTEGER GENERATED BY DEFAULT AS IDENTITY NOT NULL',
    FEngine.AddFieldSQL(lField));
  lField.FieldType := ftLargeint;
  lField.IdentityKind := ikAlways;
  lField.IdentityStart := 1000;
  lField.IdentityIncrement := 5;
  AssertEquals('FB 3 has no ALWAYS and no increment',
    'ALTER TABLE dd_t ADD id BIGINT GENERATED BY DEFAULT AS IDENTITY (START WITH 999) NOT NULL',
    FEngine.AddFieldSQL(lField));
  SetVersion('4.0');
  AssertEquals('FB 4 identity',
    'ALTER TABLE dd_t ADD id BIGINT GENERATED ALWAYS AS IDENTITY (START WITH 1000 INCREMENT BY 5) NOT NULL',
    FEngine.AddFieldSQL(lField));
  SetVersion('2.5');
  AssertEquals('FB 2.5 plain column', 'ALTER TABLE dd_t ADD id BIGINT NOT NULL', FEngine.AddFieldSQL(lField));
  lField.IdentityKind := ikSequenceTrigger;
  SetVersion('4.0');
  AssertEquals('Sequence and trigger identity is a plain column', 'ALTER TABLE dd_t ADD id BIGINT NOT NULL',
    FEngine.AddFieldSQL(lField));
end;


procedure TTestDDFBSQL.TestIdentityEmulation;

var
  lField: TDDFieldDef;
  lDDL, lProcedural: TStringList;

begin
  lField := AddField(AddTable('dd_t'), 'id', ftLargeint);
  lField.IdentityKind := ikAlways;
  lField.IdentityStart := 1000;
  lField.IdentityIncrement := 5;
  lDDL := TStringList.Create;
  lProcedural := TStringList.Create;
  try
    SetVersion('3.0');
    FEngine.CreateIdentitySQLStrings(lField, lDDL, lProcedural);
    AssertEquals('No emulation DDL on FB 3', 0, lDDL.Count);
    AssertEquals('No emulation trigger on FB 3', 0, lProcedural.Count);
    SetVersion('2.5');
    FEngine.CreateIdentitySQLStrings(lField, lDDL, lProcedural);
    AssertEquals('Generator and start value', 2, lDDL.Count);
    AssertEquals('Generator', 'CREATE GENERATOR GEN_dd_t_id', lDDL[0]);
    AssertEquals('Start value', 'SET GENERATOR GEN_dd_t_id TO 995', lDDL[1]);
    AssertEquals('One trigger', 1, lProcedural.Count);
    AssertEquals('Trigger',
      'CREATE OR ALTER TRIGGER TRG_dd_t_id FOR dd_t' + LineEnding
      + 'ACTIVE BEFORE INSERT POSITION 0' + LineEnding
      + 'AS' + LineEnding
      + 'BEGIN' + LineEnding
      + '  IF (NEW.id IS NULL) THEN' + LineEnding
      + '    NEW.id = GEN_ID(GEN_dd_t_id, 5);' + LineEnding
      + 'END', lProcedural[0]);
    lDDL.Clear;
    lProcedural.Clear;
    lField.SequenceName := 'dd_seq_id';
    lField.IdentityStart := 1;
    lField.IdentityIncrement := 1;
    FEngine.CreateIdentitySQLStrings(lField, lDDL, lProcedural);
    AssertEquals('Named generator without start value', 1, lDDL.Count);
    AssertEquals('Named generator', 'CREATE GENERATOR dd_seq_id', lDDL[0]);
  finally
    lProcedural.Free;
    lDDL.Free;
  end;
end;


procedure TTestDDFBSQL.TestIdentityEmulationScript;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;
  lBuilder: TDDScriptBuilder;
  lScript: TStringList;

begin
  lTable := AddTable('dd_t');
  lField := AddField(lTable, 'id', ftInteger);
  lField.Required := True;
  lField.IdentityKind := ikByDefault;
  AddField(lTable, 'name', ftString, 10);
  SetVersion('2.5');
  lBuilder := TDDScriptBuilder.Create(nil);
  lScript := TStringList.Create;
  try
    lBuilder.Dictionary := FDD;
    lBuilder.Engine := FEngine;
    lBuilder.Options := [soTables];
    lBuilder.CreateScript(lScript);
    AssertEquals('FB 2.5 script with identity emulation',
      'CREATE TABLE dd_t (' + LineEnding
      + '  id INTEGER NOT NULL,' + LineEnding
      + '  name VARCHAR(10)' + LineEnding
      + ');' + LineEnding
      + 'CREATE GENERATOR GEN_dd_t_id;' + LineEnding
      + 'SET TERM ^ ;' + LineEnding
      + 'CREATE OR ALTER TRIGGER TRG_dd_t_id FOR dd_t' + LineEnding
      + 'ACTIVE BEFORE INSERT POSITION 0' + LineEnding
      + 'AS' + LineEnding
      + 'BEGIN' + LineEnding
      + '  IF (NEW.id IS NULL) THEN' + LineEnding
      + '    NEW.id = GEN_ID(GEN_dd_t_id, 1);' + LineEnding
      + 'END^' + LineEnding
      + 'SET TERM ; ^' + LineEnding, lScript.Text);
    SetVersion('3.0');
    lBuilder.CreateScript(lScript);
    AssertEquals('FB 3 script uses an identity column',
      'CREATE TABLE dd_t (' + LineEnding
      + '  id INTEGER GENERATED BY DEFAULT AS IDENTITY NOT NULL,' + LineEnding
      + '  name VARCHAR(10)' + LineEnding
      + ');' + LineEnding, lScript.Text);
  finally
    lScript.Free;
    lBuilder.Free;
  end;
end;


procedure TTestDDFBSQL.TestBoolean;

var
  lField: TDDFieldDef;

begin
  lField := AddField(AddTable('dd_t'), 'is_active', ftBoolean);
  lField.Required := True;
  SetVersion('3.0');
  AssertEquals('FB 3 boolean', 'ALTER TABLE dd_t ADD is_active BOOLEAN NOT NULL', FEngine.AddFieldSQL(lField));
  SetVersion('2.5');
  AssertEquals('FB 2.5 boolean', 'ALTER TABLE dd_t ADD is_active SMALLINT NOT NULL', FEngine.AddFieldSQL(lField));
end;


procedure TTestDDFBSQL.TestSequence;

var
  lInvoice, lTicket: TDDSequenceDef;

begin
  lInvoice := FDD.Sequences.AddSequence('dd_seq_invoice');
  lInvoice.StartValue := 1000;
  lInvoice.Increment := 10;
  lTicket := FDD.Sequences.AddSequence('dd_seq_ticket');
  lTicket.StartValue := 1;
  lTicket.Increment := 1;
  SetVersion('2.5');
  AssertEquals('FB 2.5 generator', 'CREATE GENERATOR dd_seq_invoice', FEngine.CreateSequenceSQL(lInvoice));
  AssertEquals('FB 2.5 drop', 'DROP GENERATOR dd_seq_invoice', FEngine.DropSequenceSQL(lInvoice));
  SetVersion('3.0');
  AssertEquals('FB 3 start value is one increment before the first value',
    'CREATE SEQUENCE dd_seq_invoice START WITH 990 INCREMENT BY 10', FEngine.CreateSequenceSQL(lInvoice));
  AssertEquals('FB 3 default sequence', 'CREATE SEQUENCE dd_seq_ticket', FEngine.CreateSequenceSQL(lTicket));
  AssertEquals('FB 3 drop', 'DROP SEQUENCE dd_seq_invoice', FEngine.DropSequenceSQL(lInvoice));
  SetVersion('4.0');
  AssertEquals('FB 4 start value is the first value',
    'CREATE SEQUENCE dd_seq_invoice START WITH 1000 INCREMENT BY 10', FEngine.CreateSequenceSQL(lInvoice));
  AssertEquals('FB 4 default sequence', 'CREATE SEQUENCE dd_seq_ticket', FEngine.CreateSequenceSQL(lTicket));
end;


procedure TTestDDFBSQL.TestSequenceValue;

var
  lSeq: TDDSequenceDef;

begin
  lSeq := FDD.Sequences.AddSequence('dd_seq_invoice');
  lSeq.Increment := 10;
  SetVersion('2.5');
  AssertEquals('FB 2.5', 'SET GENERATOR dd_seq_invoice TO 5000', FEngine.SetSequenceValueSQL(lSeq, 5000));
  SetVersion('3.0');
  AssertEquals('FB 3', 'ALTER SEQUENCE dd_seq_invoice RESTART WITH 5000', FEngine.SetSequenceValueSQL(lSeq, 5000));
  SetVersion('4.0');
  AssertEquals('FB 4 restarts at the next value', 'ALTER SEQUENCE dd_seq_invoice RESTART WITH 5010',
    FEngine.SetSequenceValueSQL(lSeq, 5000));
end;


procedure TTestDDFBSQL.TestException;

var
  lException: TDDExceptionDef;

begin
  lException := FDD.Exceptions.AddException('dd_e_negative_stock');
  lException.Message := 'Stock can''t become negative';
  AssertEquals('Create', 'CREATE EXCEPTION dd_e_negative_stock ''Stock can''''t become negative''',
    FEngine.CreateExceptionSQL(lException));
  AssertEquals('Drop', 'DROP EXCEPTION dd_e_negative_stock', FEngine.DropExceptionSQL(lException));
end;


procedure TTestDDFBSQL.TestDomain;

var
  lDomain: TDDDomainDef;

begin
  lDomain := FDD.Domains.AddDomain('dd_d_amount');
  lDomain.FieldType := ftBCD;
  lDomain.Size := 2;
  lDomain.Precision := 15;
  lDomain.DefaultExpression := '0';
  lDomain.CheckConstraint := 'VALUE >= 0';
  AssertEquals('Numeric domain', 'CREATE DOMAIN dd_d_amount AS NUMERIC(15,2) DEFAULT 0 CHECK (VALUE >= 0)',
    FEngine.CreateDomainSQL(lDomain));
  lDomain := FDD.Domains.AddDomain('dd_d_code');
  lDomain.FieldType := ftString;
  lDomain.Size := 10;
  lDomain.Required := True;
  lDomain.CharacterSet := 'UTF8';
  lDomain.Collation := 'UNICODE_CI';
  lDomain.CheckConstraint := 'VALUE = UPPER(VALUE)';
  AssertEquals('Character domain',
    'CREATE DOMAIN dd_d_code AS VARCHAR(10) CHARACTER SET UTF8 NOT NULL CHECK (VALUE = UPPER(VALUE)) COLLATE UNICODE_CI',
    FEngine.CreateDomainSQL(lDomain));
  lDomain.CheckConstraint := '(VALUE <> '''') OR (VALUE IS NULL)';
  lDomain.CharacterSet := '';
  lDomain.Collation := '';
  AssertEquals('Check with two parenthesized terms',
    'CREATE DOMAIN dd_d_code AS VARCHAR(10) NOT NULL CHECK ((VALUE <> '''') OR (VALUE IS NULL))',
    FEngine.CreateDomainSQL(lDomain));
end;


procedure TTestDDFBSQL.TestUserType;

var
  lType: TDDUserTypeDef;

begin
  lType := FDD.UserTypes.AddUserType('dd_t_status');
  lType.Kind := utEnum;
  lType.Values.Add('new');
  lType.Values.Add('cancelled');
  AssertEquals('Enum as domain', 'CREATE DOMAIN dd_t_status AS VARCHAR(9) CHECK (VALUE IN (''new'', ''cancelled''))',
    FEngine.CreateUserTypeSQL(lType));
  lType.Kind := utComposite;
  AssertEquals('No composite types', '', FEngine.CreateUserTypeSQL(lType));
end;


procedure TTestDDFBSQL.TestIndexes;

var
  lOrder, lCustomer: TDDTableDef;
  lIndex: TDDIndexDef;

begin
  lOrder := AddTable('dd_order');
  lIndex := lOrder.Indexes.AddIndex('ix_dd_order_date_desc');
  lIndex.Fields := 'order_date';
  lIndex.Options := [ixDescending];
  AssertEquals('Descending', 'CREATE DESCENDING INDEX ix_dd_order_date_desc ON dd_order (order_date)',
    FEngine.CreateIndexSQL(lIndex));
  lIndex := lOrder.Indexes.AddIndex('ux_dd_order');
  lIndex.Fields := 'customer_id;order_date';
  lIndex.Options := [ixUnique];
  AssertEquals('Unique composite', 'CREATE UNIQUE INDEX ux_dd_order ON dd_order (customer_id, order_date)',
    FEngine.CreateIndexSQL(lIndex));
  lIndex := lOrder.Indexes.AddIndex('ix_dd_order_open');
  lIndex.Fields := 'customer_id';
  lIndex.WhereClause := 'status <> ''cancelled''';
  AssertEquals('Partial index on FB 5', 'CREATE INDEX ix_dd_order_open ON dd_order (customer_id) WHERE status <> ''cancelled''',
    FEngine.CreateIndexSQL(lIndex));
  SetVersion('4.0');
  AssertEquals('No partial index before FB 5', 'CREATE INDEX ix_dd_order_open ON dd_order (customer_id)',
    FEngine.CreateIndexSQL(lIndex));
  lCustomer := AddTable('dd_customer');
  lIndex := lCustomer.Indexes.AddIndex('ix_dd_customer_email_lower');
  lIndex.Options := [ixExpression];
  lIndex.Expression := 'LOWER(email)';
  AssertEquals('Expression', 'CREATE INDEX ix_dd_customer_email_lower ON dd_customer COMPUTED BY (LOWER(email))',
    FEngine.CreateIndexSQL(lIndex));
end;


procedure TTestDDFBSQL.TestForeignKey;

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
  lKey.OnDelete := faRestrict;
  lKey.OnUpdate := faNone;
  AssertEquals('Restrict is NO ACTION and faNone gives no clause',
    'ALTER TABLE dd_order_line ADD CONSTRAINT fk_dd_order_line_order FOREIGN KEY (order_year, order_no)'
    + ' REFERENCES dd_order (order_year, order_no) ON DELETE NO ACTION',
    FEngine.CreateForeignKeySQL(lKey));
  lKey.OnDelete := faSetNull;
  lKey.OnUpdate := faSetDefault;
  AssertEquals('Set null and set default',
    'ALTER TABLE dd_order_line ADD CONSTRAINT fk_dd_order_line_order FOREIGN KEY (order_year, order_no)'
    + ' REFERENCES dd_order (order_year, order_no) ON DELETE SET NULL ON UPDATE SET DEFAULT',
    FEngine.CreateForeignKeySQL(lKey));
end;


procedure TTestDDFBSQL.TestConstraints;

var
  lCheck: TDDCheckConstraintDef;
  lUnique: TDDUniqueConstraintDef;

begin
  lCheck := AddTable('dd_product').CheckConstraints.AddCheckConstraint('ck_dd_product_price');
  lCheck.Expression := 'price >= 0';
  AssertEquals('Check', 'ALTER TABLE dd_product ADD CONSTRAINT ck_dd_product_price CHECK (price >= 0)',
    FEngine.CreateCheckConstraintSQL(lCheck));
  lUnique := AddTable('dd_customer').UniqueConstraints.AddUniqueConstraint('uq_dd_customer_code');
  lUnique.Fields := 'code';
  AssertEquals('Unique', 'ALTER TABLE dd_customer ADD CONSTRAINT uq_dd_customer_code UNIQUE (code)',
    FEngine.CreateUniqueConstraintSQL(lUnique));
end;


procedure TTestDDFBSQL.TestView;

var
  lView: TDDViewDef;

begin
  lView := FDD.Views.AddView('dd_v_open');
  lView.ColumnNames := 'id;code';
  lView.Source := 'SELECT id, code FROM dd_customer WHERE is_active';
  AssertEquals('View', 'CREATE OR ALTER VIEW dd_v_open (id, code) AS' + LineEnding
    + 'SELECT id, code FROM dd_customer WHERE is_active', FEngine.CreateViewSQL(lView));
  lView.CheckOption := vcLocal;
  AssertEquals('Check option', 'CREATE OR ALTER VIEW dd_v_open (id, code) AS' + LineEnding
    + 'SELECT id, code FROM dd_customer WHERE is_active' + LineEnding + 'WITH CHECK OPTION',
    FEngine.CreateViewSQL(lView));
end;


procedure TTestDDFBSQL.TestTrigger;

var
  lTrigger: TDDTriggerDef;

begin
  lTrigger := FDD.Triggers.AddTrigger('dd_tr_order_line_audit', 'dd_order_line');
  lTrigger.Timing := trAfter;
  lTrigger.Events := [teInsert, teUpdate, teDelete];
  lTrigger.Position := 10;
  lTrigger.Body := 'BEGIN' + LineEnding + 'END';
  AssertEquals('Multi-event trigger', 'CREATE OR ALTER TRIGGER dd_tr_order_line_audit FOR dd_order_line' + LineEnding
    + 'ACTIVE AFTER INSERT OR UPDATE OR DELETE POSITION 10' + LineEnding + 'AS' + LineEnding
    + 'BEGIN' + LineEnding + 'END', FEngine.CreateTriggerSQL(lTrigger));
  lTrigger.Timing := trBefore;
  lTrigger.Events := [teUpdate];
  lTrigger.Position := 0;
  lTrigger.Active := False;
  lTrigger.Body := 'AS' + LineEnding + 'BEGIN' + LineEnding + 'END';
  AssertEquals('Inactive trigger with AS in the body', 'CREATE OR ALTER TRIGGER dd_tr_order_line_audit FOR dd_order_line'
    + LineEnding + 'INACTIVE BEFORE UPDATE POSITION 0' + LineEnding + 'AS' + LineEnding
    + 'BEGIN' + LineEnding + 'END', FEngine.CreateTriggerSQL(lTrigger));
end;


procedure TTestDDFBSQL.TestDatabaseTrigger;

var
  lTrigger: TDDTriggerDef;

begin
  lTrigger := FDD.Triggers.AddTrigger('dd_tr_connect');
  lTrigger.Events := [teConnect];
  lTrigger.ForEachRow := False;
  lTrigger.Body := 'BEGIN' + LineEnding + 'END';
  AssertEquals('Connect trigger', 'CREATE OR ALTER TRIGGER dd_tr_connect' + LineEnding
    + 'ACTIVE ON CONNECT POSITION 0' + LineEnding + 'AS' + LineEnding + 'BEGIN' + LineEnding + 'END',
    FEngine.CreateTriggerSQL(lTrigger));
  lTrigger.Events := [teTransactionCommit];
  AssertEquals('Commit trigger', 'CREATE OR ALTER TRIGGER dd_tr_connect' + LineEnding
    + 'ACTIVE ON TRANSACTION COMMIT POSITION 0' + LineEnding + 'AS' + LineEnding + 'BEGIN' + LineEnding + 'END',
    FEngine.CreateTriggerSQL(lTrigger));
  lTrigger.Events := [teDDL];
  lTrigger.Timing := trAfter;
  AssertEquals('DDL trigger', 'CREATE OR ALTER TRIGGER dd_tr_connect' + LineEnding
    + 'ACTIVE AFTER ANY DDL STATEMENT POSITION 0' + LineEnding + 'AS' + LineEnding + 'BEGIN' + LineEnding + 'END',
    FEngine.CreateTriggerSQL(lTrigger));
end;


procedure TTestDDFBSQL.TestProcedure;

var
  lProc: TDDProcedureDef;

begin
  lProc := FDD.Procedures.AddProcedure('dd_p_total');
  with lProc.Params.AddParam('a_year') do
    FieldType := ftSmallint;
  with lProc.Params.AddParam('a_code') do
    begin
    FieldType := ftFixedChar;
    Size := 8;
    DefaultValue := '''X''';
    end;
  with lProc.Params.AddParam('o_total') do
    begin
    Direction := pdOut;
    FieldType := ftBCD;
    Size := 2;
    Precision := 15;
    end;
  lProc.Body := 'BEGIN' + LineEnding + '  SUSPEND;' + LineEnding + 'END';
  AssertEquals('Procedure', 'CREATE OR ALTER PROCEDURE dd_p_total (a_year SMALLINT, a_code CHAR(8) DEFAULT ''X'')'
    + LineEnding + 'RETURNS (o_total NUMERIC(15,2))' + LineEnding + 'AS' + LineEnding
    + 'BEGIN' + LineEnding + '  SUSPEND;' + LineEnding + 'END', FEngine.CreateProcedureSQL(lProc));
  lProc := FDD.Procedures.AddProcedure('dd_p_none');
  lProc.Body := 'BEGIN' + LineEnding + 'END';
  AssertEquals('Procedure without parameters', 'CREATE OR ALTER PROCEDURE dd_p_none' + LineEnding + 'AS'
    + LineEnding + 'BEGIN' + LineEnding + 'END', FEngine.CreateProcedureSQL(lProc));
  AssertEquals('Drop procedure', 'DROP PROCEDURE dd_p_none', FEngine.DropProcedureSQL(lProc));
end;


procedure TTestDDFBSQL.TestFunction;

var
  lProc: TDDProcedureDef;

begin
  FDD.SourceDialect := 'Firebird';
  lProc := FDD.Procedures.AddProcedure('dd_f_order_total');
  lProc.Kind := pkFunction;
  with lProc.Params.AddParam('a_order_year') do
    FieldType := ftSmallint;
  with lProc.Params.AddParam('a_order_no') do
    FieldType := ftInteger;
  lProc.ReturnFieldType := ftBCD;
  lProc.ReturnType := 'NUMERIC(15,2)';
  lProc.Deterministic := True;
  lProc.Body := 'BEGIN' + LineEnding + '  RETURN 0;' + LineEnding + 'END';
  AssertEquals('Function', 'CREATE OR ALTER FUNCTION dd_f_order_total (a_order_year SMALLINT, a_order_no INTEGER)'
    + ' RETURNS NUMERIC(15,2) DETERMINISTIC' + LineEnding + 'AS' + LineEnding
    + 'BEGIN' + LineEnding + '  RETURN 0;' + LineEnding + 'END', FEngine.CreateProcedureSQL(lProc));
  lProc.ReturnType := '';
  lProc.ReturnFieldType := ftInteger;
  lProc.Deterministic := False;
  AssertEquals('Function with portable return type', 'CREATE OR ALTER FUNCTION dd_f_order_total'
    + ' (a_order_year SMALLINT, a_order_no INTEGER) RETURNS INTEGER' + LineEnding + 'AS' + LineEnding
    + 'BEGIN' + LineEnding + '  RETURN 0;' + LineEnding + 'END', FEngine.CreateProcedureSQL(lProc));
  AssertEquals('Drop function', 'DROP FUNCTION dd_f_order_total', FEngine.DropProcedureSQL(lProc));
end;


procedure TTestDDFBSQL.TestComments;

begin
  AssertEquals('Table', 'COMMENT ON TABLE dd_customer IS ''Customers''',
    FEngine.CreateCommentSQL(otTable, 'dd_customer', 'Customers'));
  AssertEquals('Column', 'COMMENT ON COLUMN dd_customer.name IS ''Customer display name''',
    FEngine.CreateCommentSQL(otField, 'dd_customer.name', 'Customer display name'));
  AssertEquals('View', 'COMMENT ON VIEW dd_v_customer_total IS ''Order totals per customer''',
    FEngine.CreateCommentSQL(otViewDef, 'dd_v_customer_total', 'Order totals per customer'));
  AssertEquals('Parameter', 'COMMENT ON PARAMETER dd_p_add_line.a_quantity IS ''Quantity''',
    FEngine.CreateCommentSQL(otProcedureParamDef, 'dd_p_add_line.a_quantity', 'Quantity'));
  AssertEquals('Exception', 'COMMENT ON EXCEPTION dd_e_negative_stock IS ''Raised by a trigger''',
    FEngine.CreateCommentSQL(otExceptionDef, 'dd_e_negative_stock', 'Raised by a trigger'));
  AssertEquals('Removing a comment', 'COMMENT ON TABLE dd_customer IS NULL',
    FEngine.CreateCommentSQL(otTable, 'dd_customer', ''));
  AssertEquals('No comments on constraints', '',
    FEngine.CreateCommentSQL(otCheckConstraintDef, 'dd_product.ck_dd_product_price', 'Price'));
  SetVersion('3.0');
  AssertEquals('FB 3 sequence', 'COMMENT ON SEQUENCE dd_seq_invoice IS ''Invoices''',
    FEngine.CreateCommentSQL(otSequenceDef, 'dd_seq_invoice', 'Invoices'));
  SetVersion('2.5');
  AssertEquals('FB 2.5 generator', 'COMMENT ON GENERATOR dd_seq_invoice IS ''Invoices''',
    FEngine.CreateCommentSQL(otSequenceDef, 'dd_seq_invoice', 'Invoices'));
end;


procedure TTestDDFBSQL.TestGrants;

var
  lGrant: TDDGrantDef;

begin
  FDD.Roles.AddRole('dd_r_reader');
  FDD.Procedures.AddProcedure('dd_p_add_line');
  FDD.Procedures.AddProcedure('dd_f_order_total').Kind := pkFunction;
  lGrant := FDD.Grants.AddGrant(otTable, 'dd_customer', 'dd_r_reader');
  lGrant.Privileges := [gpSelect];
  AssertEquals('Select to a role', 'GRANT SELECT ON dd_customer TO ROLE dd_r_reader', FEngine.CreateGrantSQL(lGrant));
  AssertEquals('Revoke from a role', 'REVOKE SELECT ON dd_customer FROM ROLE dd_r_reader',
    FEngine.RevokeGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otProcedureDef, 'dd_p_add_line', 'dd_r_reader');
  lGrant.Privileges := [gpExecute];
  AssertEquals('Execute procedure', 'GRANT EXECUTE ON PROCEDURE dd_p_add_line TO ROLE dd_r_reader',
    FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otProcedureDef, 'dd_f_order_total', 'dd_user');
  lGrant.Privileges := [gpExecute];
  AssertEquals('Execute function', 'GRANT EXECUTE ON FUNCTION dd_f_order_total TO dd_user',
    FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otTable, 'dd_customer', 'dd_user');
  lGrant.Privileges := [gpUpdate];
  lGrant.FieldNames := 'name;email';
  lGrant.WithGrantOption := True;
  AssertEquals('Column update with grant option', 'GRANT UPDATE (name, email) ON dd_customer TO dd_user WITH GRANT OPTION',
    FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otTable, 'dd_order_line', 'dd_p_add_line');
  lGrant.Privileges := [gpInsert, gpSelect];
  AssertEquals('Grant to a procedure', 'GRANT SELECT, INSERT ON dd_order_line TO PROCEDURE dd_p_add_line',
    FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otViewDef, 'dd_v_customer_total', 'PUBLIC');
  AssertEquals('All privileges to public', 'GRANT ALL ON dd_v_customer_total TO PUBLIC', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otSequenceDef, 'dd_seq_invoice', 'dd_user');
  lGrant.Privileges := [gpUsage];
  AssertEquals('Usage on a sequence', 'GRANT USAGE ON SEQUENCE dd_seq_invoice TO dd_user', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otRoleDef, 'dd_r_reader', 'dd_user');
  lGrant.WithGrantOption := True;
  AssertEquals('Role membership', 'GRANT dd_r_reader TO dd_user WITH ADMIN OPTION', FEngine.CreateGrantSQL(lGrant));
end;


procedure TTestDDFBSQL.TestAlterField;

var
  lField: TDDFieldDef;

begin
  lField := AddField(AddTable('dd_t'), 'name', ftString, 200);
  AssertEquals('Type', 'ALTER TABLE dd_t ALTER COLUMN name TYPE VARCHAR(200)', FEngine.AlterFieldTypeSQL(lField));
  lField.Required := True;
  AssertEquals('Set not null', 'ALTER TABLE dd_t ALTER COLUMN name SET NOT NULL', FEngine.AlterFieldNullSQL(lField));
  lField.Required := False;
  AssertEquals('Drop not null', 'ALTER TABLE dd_t ALTER COLUMN name DROP NOT NULL', FEngine.AlterFieldNullSQL(lField));
  lField.DBDefault := '''new''';
  AssertEquals('Set default', 'ALTER TABLE dd_t ALTER COLUMN name SET DEFAULT ''new''',
    FEngine.AlterFieldDefaultSQL(lField));
  lField.DBDefault := '';
  AssertEquals('Drop default', 'ALTER TABLE dd_t ALTER COLUMN name DROP DEFAULT', FEngine.AlterFieldDefaultSQL(lField));
  AssertEquals('Rename', 'ALTER TABLE dd_t ALTER COLUMN name TO full_name', FEngine.RenameFieldSQL(lField, 'full_name'));
  AssertEquals('Drop', 'ALTER TABLE dd_t DROP name', FEngine.DropFieldSQL(lField));
  SetVersion('2.5');
  lField.Required := True;
  AssertEquals('FB 2.5 not null through the system table',
    'UPDATE RDB$RELATION_FIELDS SET RDB$NULL_FLAG = 1 WHERE RDB$RELATION_NAME = ''DD_T'' AND RDB$FIELD_NAME = ''NAME''',
    FEngine.AlterFieldNullSQL(lField));
  AssertException('Tables cannot be renamed', EDataDict, @DoRenameTable);
end;


procedure TTestDDFBSQL.TestNativeTypeToFieldType;

var
  lSize, lPrecision: Integer;

begin
  AssertTrue('Varchar with character set', FEngine.NativeTypeToFieldType('VARCHAR(40) CHARACTER SET UTF8', lSize,
    lPrecision) = ftString);
  AssertEquals('Varchar size', 40, lSize);
  AssertTrue('Text blob', FEngine.NativeTypeToFieldType('BLOB SUB_TYPE TEXT', lSize, lPrecision) = ftMemo);
  AssertTrue('Binary blob', FEngine.NativeTypeToFieldType('BLOB SUB_TYPE BINARY', lSize, lPrecision) = ftBlob);
  AssertTrue('Float is single precision', FEngine.NativeTypeToFieldType('FLOAT', lSize, lPrecision) = db.ftSingle);
  AssertTrue('Double precision', FEngine.NativeTypeToFieldType('DOUBLE PRECISION', lSize, lPrecision) = ftFloat);
  AssertTrue('Numeric', FEngine.NativeTypeToFieldType('NUMERIC(12,4)', lSize, lPrecision) = ftBCD);
  AssertEquals('Numeric scale', 4, lSize);
  AssertEquals('Numeric precision', 12, lPrecision);
  AssertTrue('Wide numeric', FEngine.NativeTypeToFieldType('NUMERIC(38,6)', lSize, lPrecision) = ftFMTBcd);
  AssertTrue('Int128', FEngine.NativeTypeToFieldType('INT128', lSize, lPrecision) = ftFMTBcd);
  AssertEquals('Int128 precision', 38, lPrecision);
  AssertTrue('Decfloat', FEngine.NativeTypeToFieldType('DECFLOAT(16)', lSize, lPrecision) = ftFMTBcd);
  AssertEquals('Decfloat precision', 16, lPrecision);
  AssertTrue('Timestamp with time zone',
    FEngine.NativeTypeToFieldType('TIMESTAMP WITH TIME ZONE', lSize, lPrecision) = ftDateTime);
  AssertTrue('Time with time zone', FEngine.NativeTypeToFieldType('TIME WITH TIME ZONE', lSize, lPrecision) = ftTime);
  AssertTrue('Octets', FEngine.NativeTypeToFieldType('CHAR(16) CHARACTER SET OCTETS', lSize, lPrecision) = ftBytes);
  AssertEquals('Octets size', 16, lSize);
  AssertTrue('Boolean', FEngine.NativeTypeToFieldType('BOOLEAN', lSize, lPrecision) = ftBoolean);
end;


procedure TTestDDFBSQL.TestNoSchemas;

var
  lSchema: TDDSchemaDef;

begin
  lSchema := FDD.Schemas.AddSchema('dd_extra');
  AssertEquals('No CREATE SCHEMA', '', FEngine.CreateSchemaSQL(lSchema));
  AssertEquals('No DROP SCHEMA', '', FEngine.DropSchemaSQL(lSchema));
end;


{ TTestDDFBImport }

const
  FixturePrefix = 'DD_';


function TTestDDFBImport.Connector: TSQLDBConnector;

begin
  Result := DBConnector as TSQLDBConnector;
end;


procedure TTestDDFBImport.CheckFirebird;

begin
  if not (SQLServerType in [ssFirebird, ssInterbase]) then
    Ignore('Firebird import tests need a Firebird server');
end;


procedure TTestDDFBImport.EnsureFixture;

var
  lQuery: TSQLQuery;
  lComplete: Boolean;

begin
  lQuery := TSQLQuery.Create(nil);
  try
    lQuery.DataBase := Connector.Connection;
    lQuery.Transaction := Connector.Transaction;
    lQuery.SQL.Text := 'SELECT (SELECT COUNT(*) FROM RDB$ROLES WHERE RDB$ROLE_NAME = ''DD_R_READER'')'
      + ' + (SELECT COUNT(*) FROM RDB$RELATIONS WHERE RDB$RELATION_NAME = ''DD_V_CUSTOMER_TOTAL'')'
      + ' + (SELECT COUNT(*) FROM RDB$USER_PRIVILEGES WHERE RDB$RELATION_NAME = ''DD_P_ADD_LINE'''
      + ' AND RDB$USER = ''DD_R_READER'') FROM RDB$DATABASE';
    lQuery.Open;
    lComplete := lQuery.Fields[0].AsInteger = 3;
    lQuery.Close;
  finally
    lQuery.Free;
  end;
  if Connector.Transaction.Active then
    Connector.Transaction.Commit;
  if not lComplete then
    LoadDDFixture(Connector.Connection, Connector.Transaction, SQLServerType);
end;


procedure TTestDDFBImport.ExecDDL(const aSQL: string; aIgnoreErrors: Boolean);

begin
  with Connector do
    try
      if not Transaction.Active then
        Transaction.StartTransaction;
      Connection.ExecuteDirect(aSQL, Transaction);
      Transaction.Commit;
    except
      if Transaction.Active then
        Transaction.Rollback;
      if not aIgnoreErrors then
        raise;
    end;
end;


procedure TTestDDFBImport.Import;

begin
  CheckFirebird;
  EnsureFixture;
  FEngine := TSQLDBFBDDEngine.Create(nil);
  FEngine.AttachConnection(Connector.Connection, Connector.Transaction);
  FDD := TFPDataDictionary.Create;
  FEngine.ImportDatadict(FDD, DefaultImportOptions, True);
  PruneToFixture(FDD);
end;


procedure TTestDDFBImport.PruneToFixture(aDD: TFPDataDictionary);

  // True if aName is not a fixture object name.
  function Foreign(const aName: string): Boolean;

  begin
    Result := not SameText(Copy(aName, 1, Length(FixturePrefix)), FixturePrefix);
  end;

var
  lIndex: Integer;

begin
  for lIndex := aDD.Domains.Count - 1 downto 0 do
    if Foreign(aDD.Domains[lIndex].DomainName) then
      aDD.Domains[lIndex].Free;
  for lIndex := aDD.Sequences.Count - 1 downto 0 do
    if Foreign(aDD.Sequences[lIndex].SequenceName) then
      aDD.Sequences[lIndex].Free;
  for lIndex := aDD.Exceptions.Count - 1 downto 0 do
    if Foreign(aDD.Exceptions[lIndex].ExceptionName) then
      aDD.Exceptions[lIndex].Free;
  for lIndex := aDD.Tables.Count - 1 downto 0 do
    if Foreign(aDD.Tables[lIndex].TableName) then
      aDD.Tables[lIndex].Free;
  for lIndex := aDD.Views.Count - 1 downto 0 do
    if Foreign(aDD.Views[lIndex].ViewName) then
      aDD.Views[lIndex].Free;
  for lIndex := aDD.Procedures.Count - 1 downto 0 do
    if Foreign(aDD.Procedures[lIndex].ProcedureName) then
      aDD.Procedures[lIndex].Free;
  for lIndex := aDD.Triggers.Count - 1 downto 0 do
    if Foreign(aDD.Triggers[lIndex].TriggerName) then
      aDD.Triggers[lIndex].Free;
  for lIndex := aDD.Roles.Count - 1 downto 0 do
    if Foreign(aDD.Roles[lIndex].RoleName) then
      aDD.Roles[lIndex].Free;
  for lIndex := aDD.Grants.Count - 1 downto 0 do
    if Foreign(aDD.Grants[lIndex].ObjectName) then
      aDD.Grants[lIndex].Free;
end;


procedure TTestDDFBImport.BuildExpected(aDD: TFPDataDictionary);

var
  lTable, lField: Integer;

begin
  BuildDDReference(aDD, ssFirebird);
  if not SameText(FEngine.DefaultCharacterSet, 'UTF8') then
    Exit;
  for lField := 0 to aDD.Domains.Count - 1 do
    if SameText(aDD.Domains[lField].CharacterSet, 'UTF8') then
      aDD.Domains[lField].CharacterSet := '';
  for lTable := 0 to aDD.Tables.Count - 1 do
    for lField := 0 to aDD.Tables[lTable].Fields.Count - 1 do
      if SameText(aDD.Tables[lTable].Fields[lField].CharacterSet, 'UTF8') then
        aDD.Tables[lTable].Fields[lField].CharacterSet := '';
end;


procedure TTestDDFBImport.AssertPartEqual(const aMsg: string; aKinds: TDDImportOptions);

  // Remove the collections of aDD that are not in aKinds.
  procedure KeepOnly(aDD: TFPDataDictionary);

  begin
    if not (ioDomains in aKinds) then
      aDD.Domains.Clear;
    if not (ioSequences in aKinds) then
      aDD.Sequences.Clear;
    if not (ioExceptions in aKinds) then
      aDD.Exceptions.Clear;
    if not (ioTables in aKinds) then
      aDD.Tables.Clear;
    if not (ioViews in aKinds) then
      aDD.Views.Clear;
    if not (ioProcedures in aKinds) then
      aDD.Procedures.Clear;
    if not (ioTriggers in aKinds) then
      aDD.Triggers.Clear;
    if not (ioRoles in aKinds) then
      aDD.Roles.Clear;
    if not (ioGrants in aKinds) then
      aDD.Grants.Clear;
  end;

var
  lExpected, lActual: TFPDataDictionary;
  lComparer: TDDDictionaryComparer;

begin
  lExpected := TFPDataDictionary.Create;
  lActual := TFPDataDictionary.Create;
  lComparer := TDDDictionaryComparer.Create;
  try
    BuildExpected(lExpected);
    lActual.Assign(FDD);
    KeepOnly(lExpected);
    KeepOnly(lActual);
    lComparer.AddImportIgnores(ssFirebird);
    AssertDictionariesEqual(aMsg, lExpected, lActual, lComparer);
  finally
    lComparer.Free;
    lActual.Free;
    lExpected.Free;
  end;
end;


function TTestDDFBImport.Table(const aName: string): TDDTableDef;

begin
  Result := FDD.Tables.FindTable(aName);
  AssertNotNull('Table ' + aName + ' is imported', Result);
end;


function TTestDDFBImport.Field(const aTable, aField: string): TDDFieldDef;

begin
  Result := Table(aTable).Fields.FindField(aField);
  AssertNotNull('Field ' + aTable + '.' + aField + ' is imported', Result);
end;


procedure TTestDDFBImport.TearDown;

begin
  FreeAndNil(FDD);
  FreeAndNil(FEngine);
  if (DBConnector is TSQLDBConnector) and (SQLServerType in [ssFirebird, ssInterbase])
     and Connector.Transaction.Active then
    Connector.Transaction.Commit;
end;


procedure TTestDDFBImport.TestImportFixture;

var
  lExpected: TFPDataDictionary;
  lComparer: TDDDictionaryComparer;

begin
  Import;
  lExpected := TFPDataDictionary.Create;
  lComparer := TDDDictionaryComparer.Create;
  try
    BuildExpected(lExpected);
    lComparer.AddImportIgnores(ssFirebird);
    AssertDictionariesEqual('Firebird import of the fixture', lExpected, FDD, lComparer);
  finally
    lComparer.Free;
    lExpected.Free;
  end;
end;


procedure TTestDDFBImport.TestImportSource;

begin
  Import;
  AssertEquals('Source dialect', 'Firebird', FDD.SourceDialect);
  AssertEquals('Source version', FEngine.ServerVersion, FDD.SourceVersion);
  AssertEquals('Base class reports the version', FDD.SourceVersion, TFPDDEngine(FEngine).ServerVersion);
  AssertTrue('Server version is known', FEngine.ServerMajor >= 2);
  AssertEquals('View source dialect', 'Firebird', FDD.Views.ViewByName('dd_v_order_total').SourceDialect);
  AssertEquals('Procedure source dialect', 'Firebird', FDD.Procedures.ProcedureByName('dd_p_add_line').SourceDialect);
  AssertEquals('Trigger source dialect', 'Firebird', FDD.Triggers.TriggerByName('dd_tr_product_stock').SourceDialect);
end;


procedure TTestDDFBImport.TestServerVersion;

var
  lEngine: TSQLDBFBDDEngine;
  lVersion: string;

begin
  CheckFirebird;
  lEngine := TSQLDBFBDDEngine.Create(nil);
  try
    AssertEquals('No version without a connection', '', lEngine.ServerVersion);
    lEngine.AttachConnection(Connector.Connection, Connector.Transaction);
    lVersion := lEngine.ServerVersion;
    AssertTrue('Version after attaching: ' + lVersion, (lVersion <> '') and (lVersion[1] in ['1'..'9']));
    lEngine.Disconnect;
    AssertEquals('No version after disconnecting', '', lEngine.ServerVersion);
    lEngine.AttachConnection(Connector.Connection, Connector.Transaction);
    AssertEquals('Version read again after attaching', lVersion, TFPDDEngine(lEngine).ServerVersion);
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDFBImport.TestImportDomains;

var
  lDomain: TDDDomainDef;

begin
  Import;
  AssertPartEqual('Domains', [ioDomains]);
  lDomain := FDD.Domains.DomainByName('dd_d_amount');
  AssertEquals('Domain default', '0', lDomain.DefaultExpression);
  AssertEquals('Domain check', 'VALUE >= 0', lDomain.CheckConstraint);
  AssertEquals('Domain native type', 'NUMERIC(15,2)', lDomain.DBTypeName);
  lDomain := FDD.Domains.DomainByName('dd_d_code');
  AssertTrue('Domain not null', lDomain.Required);
  AssertEquals('Domain size in characters', 10, lDomain.Size);
end;


procedure TTestDDFBImport.TestImportSequences;

var
  lSeq: TDDSequenceDef;

begin
  Import;
  AssertPartEqual('Sequences', [ioSequences]);
  lSeq := FDD.Sequences.SequenceByName('dd_seq_invoice');
  AssertEquals('Start value', 1000, lSeq.StartValue);
  AssertEquals('Increment', 10, lSeq.Increment);
  if FEngine.ServerMajor >= 4 then
    AssertEquals('Current value of an unused sequence', 990, lSeq.CurrentValue);
  AssertNull('Identity generators are not sequences', FDD.Sequences.FindSequence('RDB$97'));
end;


procedure TTestDDFBImport.TestImportExceptions;

begin
  Import;
  AssertPartEqual('Exceptions', [ioExceptions]);
  AssertEquals('Exception message', 'Stock cannot become negative',
    FDD.Exceptions.ExceptionByName('dd_e_negative_stock').Message);
end;


procedure TTestDDFBImport.TestImportFieldTypes;

begin
  Import;
  AssertTrue('CHAR', Field('dd_product', 'product_code').FieldType = ftFixedChar);
  AssertEquals('CHAR size', 8, Field('dd_product', 'product_code').Size);
  AssertTrue('VARCHAR', Field('dd_product', 'description').FieldType = ftString);
  AssertEquals('VARCHAR size in characters', 200, Field('dd_product', 'description').Size);
  AssertTrue('NUMERIC', Field('dd_product', 'price').FieldType = ftBCD);
  AssertEquals('NUMERIC scale', 4, Field('dd_product', 'price').Size);
  AssertEquals('NUMERIC precision', 12, Field('dd_product', 'price').Precision);
  AssertTrue('DOUBLE PRECISION', Field('dd_product', 'weight').FieldType = ftFloat);
  AssertTrue('FLOAT', Field('dd_product', 'weight_ratio').FieldType = db.ftSingle);
  AssertTrue('SMALLINT', Field('dd_product', 'qty_small').FieldType = ftSmallint);
  AssertTrue('INTEGER', Field('dd_product', 'stock').FieldType = ftInteger);
  AssertTrue('BIGINT', Field('dd_product', 'total_sold').FieldType = ftLargeint);
  AssertTrue('DATE', Field('dd_product', 'available_from').FieldType = ftDate);
  AssertTrue('TIME', Field('dd_product', 'available_time').FieldType = ftTime);
  AssertTrue('Binary blob', Field('dd_product', 'photo').FieldType = ftBlob);
  AssertTrue('Text blob', Field('dd_customer', 'notes').FieldType = ftMemo);
  AssertTrue('BOOLEAN', Field('dd_customer', 'is_active').FieldType = ftBoolean);
  AssertTrue('TIMESTAMP', Field('dd_customer', 'created_at').FieldType = ftDateTime);
  AssertTrue('TIMESTAMP WITH TIME ZONE', Field('dd_customer', 'updated_at').FieldType = ftDateTime);
  AssertEquals('Native type with time zone', 'TIMESTAMP WITH TIME ZONE', Field('dd_customer', 'updated_at').DBTypeName);
  AssertEquals('Native varchar', 'VARCHAR(100)', Field('dd_customer', 'name').DBTypeName);
  AssertEquals('Native text blob', 'BLOB SUB_TYPE TEXT', Field('dd_customer', 'notes').DBTypeName);
end;


procedure TTestDDFBImport.TestImportFieldProperties;

begin
  Import;
  AssertTrue('Declared NOT NULL', Field('dd_product', 'description').Required);
  AssertFalse('Nullable', Field('dd_customer', 'email').Required);
  AssertEquals('Domain name', 'DD_D_CODE', UpperCase(Field('dd_customer', 'code').DomainName));
  AssertFalse('Domain NOT NULL stays on the domain', Field('dd_customer', 'code').Required);
  AssertTrue('Domain NOT NULL is effective', FDD.Domains.DomainByName('dd_d_code').Required);
  AssertEquals('Column default', 'CURRENT_TIMESTAMP', Field('dd_customer', 'created_at').DBDefault);
  AssertEquals('String default', '''new''', Field('dd_order', 'status').DBDefault);
  AssertEquals('Domain default stays on the domain', '', Field('dd_customer', 'credit_limit').DBDefault);
  AssertEquals('Client default is left alone', '', Field('dd_customer', 'created_at').DefaultExpression);
end;


procedure TTestDDFBImport.TestImportIdentity;

var
  lField: TDDFieldDef;

begin
  Import;
  lField := Field('dd_audit_log', 'id');
  AssertTrue('Generated always', lField.IdentityKind = ikAlways);
  AssertEquals('Identity start', 1000, lField.IdentityStart);
  AssertEquals('Identity increment', 5, lField.IdentityIncrement);
  lField := Field('dd_customer', 'id');
  AssertTrue('Generated by default', lField.IdentityKind = ikByDefault);
  AssertEquals('Default identity start', 1, lField.IdentityStart);
  AssertTrue('Plain column', Field('dd_order', 'order_no').IdentityKind = ikNone);
end;


procedure TTestDDFBImport.TestImportComputed;

var
  lField: TDDFieldDef;

begin
  Import;
  lField := Field('dd_product', 'price_incl');
  AssertEquals('Computed expression', 'price * 1.21', lField.ComputedExpression);
  AssertFalse('Computed by is not stored', lField.ComputedStored);
  AssertFalse('Computed column is not required', lField.Required);
end;


procedure TTestDDFBImport.TestImportCharacterSets;

begin
  Import;
  AssertEquals('Collation', 'UNICODE_CI', Field('dd_customer', 'name').Collation);
  AssertEquals('Non-default character set', 'ISO8859_1', Field('dd_product', 'legacy_code').CharacterSet);
  AssertEquals('Default collation is left out', '', Field('dd_product', 'legacy_code').Collation);
  if SameText(FEngine.DefaultCharacterSet, 'UTF8') then
    AssertEquals('Database character set is left out', '', Field('dd_customer', 'notes').CharacterSet)
  else
    AssertEquals('Explicit character set', 'UTF8', Field('dd_customer', 'notes').CharacterSet);
  AssertEquals('Domain field has no character set', '', Field('dd_customer', 'code').CharacterSet);
end;


procedure TTestDDFBImport.TestImportIndexes;

var
  lIndex: TDDIndexDef;

begin
  Import;
  lIndex := Table('dd_customer').Indexes.FindIndex('pk_dd_customer');
  AssertNotNull('Primary key index', lIndex);
  AssertTrue('Primary key options', lIndex.Options = [ixPrimary, ixUnique]);
  AssertEquals('Primary key constraint', 'PK_DD_CUSTOMER', UpperCase(lIndex.ConstraintName));
  AssertEquals('Primary key constraint name of the table', 'PK_DD_CUSTOMER',
    UpperCase(Table('dd_customer').PrimaryKeyConstraintName));
  lIndex := Table('dd_customer').Indexes.FindIndex('uq_dd_customer_code');
  AssertNotNull('Unique constraint index', lIndex);
  AssertEquals('Unique constraint index constraint name', 'UQ_DD_CUSTOMER_CODE', UpperCase(lIndex.ConstraintName));
  lIndex := Table('dd_customer').Indexes.FindIndex('ix_dd_customer_email_lower');
  AssertTrue('Expression index', ixExpression in lIndex.Options);
  AssertEquals('Index expression', 'LOWER(email)', lIndex.Expression);
  lIndex := Table('dd_order').Indexes.FindIndex('ix_dd_order_date_desc');
  AssertTrue('Descending index', ixDescending in lIndex.Options);
  AssertEquals('Descending fields', 'ORDER_DATE', UpperCase(lIndex.DescFields));
  lIndex := Table('dd_order').Indexes.FindIndex('ix_dd_order_customer_date');
  AssertEquals('Composite index', 'CUSTOMER_ID;ORDER_DATE', UpperCase(lIndex.Fields));
  AssertEquals('Plain index has no constraint', '', lIndex.ConstraintName);
  lIndex := Table('dd_order').Indexes.FindIndex('fk_dd_order_customer');
  AssertNotNull('Foreign key index', lIndex);
  AssertEquals('Foreign key index constraint name', 'FK_DD_ORDER_CUSTOMER', UpperCase(lIndex.ConstraintName));
  AssertTrue('Unique index', ixUnique in Table('dd_product').Indexes.FindIndex('ux_dd_product_description').Options);
end;


procedure TTestDDFBImport.TestImportForeignKeys;

var
  lKey: TDDForeignKeyDef;

begin
  Import;
  lKey := Table('dd_order_line').ForeignKeys.FindForeignKey('fk_dd_order_line_order');
  AssertNotNull('Composite foreign key', lKey);
  AssertEquals('Key fields', 'ORDER_YEAR;ORDER_NO', UpperCase(lKey.KeyFields));
  AssertEquals('Referenced table', 'DD_ORDER', UpperCase(lKey.ReferencesTable));
  AssertEquals('Referenced fields', 'ORDER_YEAR;ORDER_NO', UpperCase(lKey.ReferencedFields));
  AssertTrue('On delete cascade', lKey.OnDelete = faCascade);
  AssertTrue('On update cascade', lKey.OnUpdate = faCascade);
  lKey := Table('dd_order_line').ForeignKeys.FindForeignKey('fk_dd_order_line_product');
  AssertTrue('On delete set null', lKey.OnDelete = faSetNull);
  lKey := Table('dd_order').ForeignKeys.FindForeignKey('fk_dd_order_customer');
  AssertTrue('RESTRICT is no action', lKey.OnDelete = faNoAction);
end;


procedure TTestDDFBImport.TestImportChecksAndUniques;

var
  lCheck: TDDCheckConstraintDef;

begin
  Import;
  lCheck := Table('dd_order_line').CheckConstraints.FindCheckConstraint('ck_dd_order_line_discount');
  AssertNotNull('Check constraint', lCheck);
  AssertEquals('Check expression', 'discount >= 0 AND discount <= 100', lCheck.Expression);
  AssertEquals('Check constraints of dd_order_line', 2, Table('dd_order_line').CheckConstraints.Count);
  AssertEquals('Unique constraint fields', 'CODE',
    UpperCase(Table('dd_customer').UniqueConstraints.UniqueConstraintByName('uq_dd_customer_code').Fields));
end;


procedure TTestDDFBImport.TestImportViews;

var
  lView: TDDViewDef;

begin
  Import;
  AssertPartEqual('Views', [ioViews]);
  lView := FDD.Views.ViewByName('dd_v_customer_total');
  AssertEquals('View columns', 'ID;CODE;NAME;TOTAL', UpperCase(lView.ColumnNames));
  AssertEquals('View result columns', 4, lView.Fields.Count);
  AssertTrue('View column type', lView.Fields.FieldByName('id').FieldType = ftInteger);
  AssertTrue('No check option', lView.CheckOption = vcNone);
end;


procedure TTestDDFBImport.TestImportRoutines;

var
  lProc: TDDProcedureDef;

begin
  Import;
  AssertPartEqual('Procedures and functions', [ioProcedures]);
  lProc := FDD.Procedures.ProcedureByName('dd_p_add_line');
  AssertTrue('Procedure', lProc.Kind = pkProcedure);
  AssertEquals('Procedure parameters', 4, lProc.Params.Count);
  AssertEquals('Parameter native type', 'CHAR(8)', lProc.Params.ParamByName('a_product_code').DBTypeName);
  lProc := FDD.Procedures.ProcedureByName('dd_f_order_total');
  AssertTrue('Function', lProc.Kind = pkFunction);
  AssertEquals('Function parameters', 2, lProc.Params.Count);
  AssertEquals('Function return type', 'NUMERIC(15,2)', lProc.ReturnType);
end;


procedure TTestDDFBImport.TestImportTriggers;

var
  lTrigger: TDDTriggerDef;

begin
  Import;
  AssertPartEqual('Triggers', [ioTriggers]);
  lTrigger := FDD.Triggers.TriggerByName('dd_tr_order_line_audit');
  AssertTrue('After trigger', lTrigger.Timing = trAfter);
  AssertTrue('Multi-event trigger', lTrigger.Events = [teInsert, teUpdate, teDelete]);
  AssertEquals('Trigger position', 10, lTrigger.Position);
  AssertTrue('Trigger active', lTrigger.Active);
  AssertEquals('Trigger table', 'DD_ORDER_LINE', UpperCase(lTrigger.TableName));
  AssertEquals('Table trigger list', 1, Table('dd_order_line').Triggers.Count);
  AssertEquals('Check constraint triggers are left out', 2, FDD.Triggers.Count);
end;


procedure TTestDDFBImport.TestImportRolesAndGrants;

var
  lGrant: TDDGrantDef;

begin
  Import;
  AssertPartEqual('Roles and grants', [ioRoles, ioGrants]);
  lGrant := FDD.Grants.FindGrant(otViewDef, 'DD_V_CUSTOMER_TOTAL', 'DD_R_READER');
  AssertNotNull('Grant on a view', lGrant);
  AssertTrue('Select privilege', lGrant.Privileges = [gpSelect]);
  AssertNotNull('Grant on a procedure', FDD.Grants.FindGrant(otProcedureDef, 'DD_P_ADD_LINE', 'DD_R_READER'));
  AssertEquals('Owner privileges are left out', 3, FDD.Grants.Count);
end;


procedure TTestDDFBImport.TestImportComments;

begin
  Import;
  AssertEquals('Table comment', 'Customers', Table('dd_customer').Comment);
  AssertEquals('Field comment', 'Customer display name', Field('dd_customer', 'name').Comment);
  AssertEquals('View comment', 'Order totals per customer', FDD.Views.ViewByName('dd_v_customer_total').Comment);
  FreeAndNil(FDD);
  FDD := TFPDataDictionary.Create;
  FEngine.ImportDatadict(FDD, DefaultImportOptions - [ioComments], True);
  AssertEquals('No table comment without ioComments', '', FDD.Tables.TableByName('dd_customer').Comment);
end;


procedure TTestDDFBImport.TestImportUpdateExisting;

var
  lTables, lFields, lIndexes, lGrants: Integer;

begin
  Import;
  lTables := FDD.Tables.Count;
  lFields := Table('dd_customer').Fields.Count;
  lIndexes := Table('dd_customer').Indexes.Count;
  lGrants := FDD.Grants.Count;
  FEngine.ImportDatadict(FDD, DefaultImportOptions, True);
  PruneToFixture(FDD);
  AssertEquals('Tables after a second import', lTables, FDD.Tables.Count);
  AssertEquals('Fields after a second import', lFields, Table('dd_customer').Fields.Count);
  AssertEquals('Indexes after a second import', lIndexes, Table('dd_customer').Indexes.Count);
  AssertEquals('Grants after a second import', lGrants, FDD.Grants.Count);
end;


procedure TTestDDFBImport.TestImportSequenceTrigger;

var
  lField: TDDFieldDef;

begin
  CheckFirebird;
  ExecDDL('CREATE TABLE dd_x_legacy (id INTEGER NOT NULL, name VARCHAR(10))');
  try
    ExecDDL('CREATE SEQUENCE dd_x_legacy_gen');
    ExecDDL('CREATE TRIGGER dd_x_legacy_bi FOR dd_x_legacy ACTIVE BEFORE INSERT POSITION 0 AS'
      + ' BEGIN IF (NEW.id IS NULL) THEN NEW.id = GEN_ID(dd_x_legacy_gen, 1); END');
    Import;
    lField := Field('dd_x_legacy', 'id');
    AssertTrue('Generator and trigger identity', lField.IdentityKind = ikSequenceTrigger);
    AssertEquals('Generator of the identity', 'DD_X_LEGACY_GEN', UpperCase(lField.SequenceName));
    AssertTrue('Other field', Field('dd_x_legacy', 'name').IdentityKind = ikNone);
  finally
    ExecDDL('DROP TRIGGER dd_x_legacy_bi', True);
    ExecDDL('DROP TABLE dd_x_legacy', True);
    ExecDDL('DROP SEQUENCE dd_x_legacy_gen', True);
  end;
end;


procedure TTestDDFBImport.TestImportDatabaseTrigger;

var
  lTrigger: TDDTriggerDef;

begin
  CheckFirebird;
  ExecDDL('CREATE TRIGGER dd_x_on_commit INACTIVE ON TRANSACTION COMMIT POSITION 3 AS BEGIN END');
  try
    Import;
    lTrigger := FDD.Triggers.TriggerByName('dd_x_on_commit');
    AssertEquals('Database trigger has no table', '', lTrigger.TableName);
    AssertTrue('Commit event', lTrigger.Events = [teTransactionCommit]);
    AssertFalse('Inactive', lTrigger.Active);
    AssertEquals('Position', 3, lTrigger.Position);
    AssertFalse('Not a row trigger', lTrigger.ForEachRow);
  finally
    ExecDDL('DROP TRIGGER dd_x_on_commit', True);
  end;
end;


procedure TTestDDFBImport.TestImportNewTypes;

begin
  CheckFirebird;
  Import;
  if FEngine.ServerMajor < 4 then
    Ignore('INT128, DECFLOAT and time zone types need Firebird 4');
  FreeAndNil(FDD);
  ExecDDL('CREATE TABLE dd_x_types (i128 INT128, n38 NUMERIC(38,4), df DECFLOAT(16), tz TIME WITH TIME ZONE)');
  try
    FDD := TFPDataDictionary.Create;
    FEngine.ImportDatadict(FDD, DefaultImportOptions, True);
    AssertTrue('INT128', Field('dd_x_types', 'i128').FieldType = ftFMTBcd);
    AssertEquals('INT128 native type', 'INT128', Field('dd_x_types', 'i128').DBTypeName);
    AssertTrue('Wide numeric', Field('dd_x_types', 'n38').FieldType = ftFMTBcd);
    AssertEquals('Wide numeric precision', 38, Field('dd_x_types', 'n38').Precision);
    AssertEquals('Wide numeric scale', 4, Field('dd_x_types', 'n38').Size);
    AssertEquals('DECFLOAT native type', 'DECFLOAT(16)', Field('dd_x_types', 'df').DBTypeName);
    AssertTrue('Time with time zone', Field('dd_x_types', 'tz').FieldType = ftTime);
    AssertEquals('Time with time zone native type', 'TIME WITH TIME ZONE', Field('dd_x_types', 'tz').DBTypeName);
  finally
    if Connector.Transaction.Active then
      Connector.Transaction.Commit;
    ExecDDL('DROP TABLE dd_x_types', True);
  end;
end;


procedure TTestDDFBImport.TestImportColumnGrant;

var
  lGrant, lTableGrant: TDDGrantDef;
  lIndex: Integer;

begin
  CheckFirebird;
  EnsureFixture;
  ExecDDL('GRANT UPDATE (email, name) ON dd_customer TO ROLE dd_r_reader');
  try
    Import;
    lGrant := nil;
    lTableGrant := nil;
    for lIndex := 0 to FDD.Grants.Count - 1 do
      if SameText(FDD.Grants[lIndex].ObjectName, 'DD_CUSTOMER') then
        if FDD.Grants[lIndex].FieldNames <> '' then
          lGrant := FDD.Grants[lIndex]
        else
          lTableGrant := FDD.Grants[lIndex];
    AssertNotNull('Column grant', lGrant);
    AssertTrue('Column grant privilege', lGrant.Privileges = [gpUpdate]);
    AssertEquals('Column grant fields', 'EMAIL;NAME', UpperCase(lGrant.FieldNames));
    AssertNotNull('Table-level grant is separate', lTableGrant);
    AssertTrue('Table-level grant privilege', lTableGrant.Privileges = [gpSelect]);
  finally
    if Connector.Transaction.Active then
      Connector.Transaction.Commit;
    ExecDDL('REVOKE UPDATE (email, name) ON dd_customer FROM ROLE dd_r_reader', True);
  end;
end;


procedure TTestDDFBImport.TestCreateSQLEngine;

var
  lEngine: TFPDDSQLEngine;

begin
  Import;
  lEngine := FEngine.CreateSQLEngine;
  try
    AssertEquals('SQL engine class', TFPDDFBSQLEngine.ClassName, lEngine.ClassName);
    AssertEquals('Target version of the server', Format('%d.%d', [FEngine.ServerMajor, FEngine.ServerMinor]),
      lEngine.TargetVersion);
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDFBImport.TestRoundTrip;

var
  lScratch: TDDScratchDatabase;
  lSQLEngine: TFPDDSQLEngine;
  lBuilder: TDDScriptBuilder;
  lStatements: TStringList;
  lEngine: TSQLDBFBDDEngine;
  lCopy: TFPDataDictionary;
  lComparer: TDDDictionaryComparer;
  lIndex: Integer;

begin
  Import;
  lScratch := TDDScratchDatabase.Create(Connector.Connection, SQLServerType);
  lSQLEngine := nil;
  lBuilder := nil;
  lStatements := nil;
  lEngine := nil;
  lCopy := nil;
  lComparer := nil;
  try
    lScratch.CreateScratch;
    lEngine := TSQLDBFBDDEngine.Create(nil);
    lEngine.AttachConnection(lScratch.Connection, lScratch.Transaction);
    if not SameText(lEngine.DefaultCharacterSet, FEngine.DefaultCharacterSet) then
      Ignore('The scratch database has another default character set than the test database');
    lSQLEngine := FEngine.CreateSQLEngine;
    lBuilder := TDDScriptBuilder.Create(nil);
    lBuilder.Dictionary := FDD;
    lBuilder.Engine := lSQLEngine;
    lBuilder.Options := DefaultScriptOptions + [soSequenceValues];
    lStatements := TStringList.Create;
    lBuilder.CreateStatements(lStatements);
    for lIndex := 0 to lStatements.Count - 1 do
      with lScratch do
        try
          if not Transaction.Active then
            Transaction.StartTransaction;
          Connection.ExecuteDirect(lStatements[lIndex], Transaction);
          Transaction.Commit;
        except
          on E: Exception do
            begin
            if Transaction.Active then
              Transaction.Rollback;
            Fail('Generated statement failed: ' + lStatements[lIndex] + LineEnding + E.Message);
            end;
        end;
    lCopy := TFPDataDictionary.Create;
    lEngine.ImportDatadict(lCopy, DefaultImportOptions, True);
    lComparer := TDDDictionaryComparer.Create;
    lComparer.NormalizeSource := True;
    AssertDictionariesEqual('Import of the generated Firebird script', FDD, lCopy, lComparer);
  finally
    lComparer.Free;
    lCopy.Free;
    lEngine.Free;
    lStatements.Free;
    lBuilder.Free;
    lSQLEngine.Free;
    if lScratch.Created and lScratch.Transaction.Active then
      lScratch.Transaction.Commit;
    lScratch.Free;
  end;
end;


initialization
  RegisterTest('DataDict', TTestDDFBSQL);
  if UpperCase(dbconnectorname) = 'SQL' then
    RegisterTest('DataDict', TTestDDFBImport);
end.
