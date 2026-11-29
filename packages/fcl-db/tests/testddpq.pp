{
  PostgreSQL data dictionary tests: golden SQL of the PostgreSQL dialect engine,
  and import of the fixture schema and of extra objects from pg_catalog.
}
unit TestDDPQ;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, db, sqldb, toolsunit, sqldbtoolsunit,
  fpdatadict, fpddpq, fpddscript, testddutils;

type

  { TTestDDPQSQL }

  // Golden SQL of the PostgreSQL dialect engine.
  TTestDDPQSQL = class(TTestCase)
  private
    FDD: TFPDataDictionary;
    FEngine: TFPDDPQSQLEngine;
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
    procedure TestFieldDeclaration;
    procedure TestIdentity;
    procedure TestIdentityBeforeVersion10;
    procedure TestSequenceField;
    procedure TestComputedField;
    procedure TestNativeTypeName;
    procedure TestEnumField;
    procedure TestCreateTable;
    procedure TestCreateSchema;
    procedure TestCreateUserTypes;
    procedure TestCreateDomain;
    procedure TestCreateSequence;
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
  end;

  { TTestDDPQImport }

  // Import from pg_catalog, compared with the reference dictionary and checked per object.
  TTestDDPQImport = class(TTestCase)
  private
    FDD: TFPDataDictionary;
    FEngine: TSQLDBPostGreSQLDDEngine;
    FExtraDrops: TStrings;
    function Connector: TSQLDBConnector;
    procedure CheckPostgreSQL;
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
    procedure TestSequences;
    procedure TestDomains;
    procedure TestUserTypes;
    procedure TestViews;
    procedure TestRoutines;
    procedure TestTriggers;
    procedure TestRolesAndGrants;
    procedure TestComments;
    procedure TestSystemObjects;
    procedure TestSerialColumn;
    procedure TestMaterializedView;
    procedure TestOverloadedFunctions;
    procedure TestFunctionParams;
    procedure TestCompositeType;
    procedure TestForeignKeyOptions;
    procedure TestTriggerOptions;
    procedure TestIncludedIndexColumns;
    procedure TestRoutineCharacteristics;
    procedure TestSequenceDataType;
    procedure TestColumnGrant;
    procedure TestUpdateExisting;
    procedure TestRoundTrip;
  end;

// PostgreSQL expression text reduced for comparison: casts, parentheses, aliases and blanks removed.
function PQNormalizeExpression(const aText: string): string;

implementation

{ Helpers }

// Remove "::type" casts, including multi-word type names and array brackets.
function RemoveCasts(const aText: string): string;

const
  MultiWordTypes: array[0..5] of string = ('character varying', 'double precision',
    'timestamp without time zone', 'timestamp with time zone', 'time without time zone', 'time with time zone');

var
  lIndex, lEnd: Integer;
  lName: string;
  lFound: Boolean;

begin
  Result := '';
  lIndex := 1;
  while lIndex <= Length(aText) do
    if (aText[lIndex] = ':') and (lIndex < Length(aText)) and (aText[lIndex + 1] = ':') then
      begin
      Inc(lIndex, 2);
      lFound := False;
      for lName in MultiWordTypes do
        if (not lFound) and (Copy(aText, lIndex, Length(lName)) = lName) then
          begin
          Inc(lIndex, Length(lName));
          lFound := True;
          end;
      if not lFound then
        begin
        if (lIndex <= Length(aText)) and (aText[lIndex] = '"') then
          begin
          lEnd := lIndex + 1;
          while (lEnd <= Length(aText)) and (aText[lEnd] <> '"') do
            Inc(lEnd);
          lIndex := lEnd + 1;
          end
        else
          while (lIndex <= Length(aText)) and (aText[lIndex] in ['a'..'z', '0'..'9', '_', '.']) do
            Inc(lIndex);
        end;
      while (lIndex < Length(aText)) and (aText[lIndex] = '[') and (aText[lIndex + 1] = ']') do
        Inc(lIndex, 2);
      end
    else
      begin
      Result := Result + aText[lIndex];
      Inc(lIndex);
      end;
end;


// Remove " as <identifier>" column aliases.
function RemoveAliases(const aText: string): string;

var
  lPos, lEnd: Integer;

begin
  Result := aText;
  lPos := Pos(' as ', Result);
  while lPos > 0 do
    begin
    lEnd := lPos + 4;
    while (lEnd <= Length(Result)) and (Result[lEnd] in ['a'..'z', '0'..'9', '_']) do
      Inc(lEnd);
    Delete(Result, lPos, lEnd - lPos);
    lPos := Pos(' as ', Result);
    end;
end;


function PQNormalizeExpression(const aText: string): string;

var
  lIndex: Integer;
  lText: string;

begin
  lText := LowerCase(aText);
  for lIndex := 1 to Length(lText) do
    if lText[lIndex] in [#9, #10, #13] then
      lText[lIndex] := ' ';
  lText := RemoveCasts(lText);
  lText := RemoveAliases(lText);
  lText := StringReplace(lText, '= any (array[', ' in (', [rfReplaceAll]);
  lText := StringReplace(lText, '])', ')', [rfReplaceAll]);
  Result := '';
  for lIndex := 1 to Length(lText) do
    if not (lText[lIndex] in [' ', '(', ')', ';']) then
      Result := Result + lText[lIndex];
end;


{ TTestDDPQSQL }

procedure TTestDDPQSQL.SetUp;

begin
  inherited SetUp;
  FDD := TFPDataDictionary.Create;
  FEngine := TFPDDPQSQLEngine.Create;
end;


procedure TTestDDPQSQL.TearDown;

begin
  FreeAndNil(FEngine);
  FreeAndNil(FDD);
  inherited TearDown;
end;


function TTestDDPQSQL.AddTable(const aName: string; const aSchema: string): TDDTableDef;

begin
  Result := FDD.Tables.AddTable(aName);
  Result.SchemaName := aSchema;
end;


function TTestDDPQSQL.AddField(aTable: TDDTableDef; const aName: string; aType: TFieldType; aSize: Integer;
  aPrecision: Integer; aRequired: Boolean): TDDFieldDef;

begin
  Result := aTable.AddField(aName);
  Result.FieldType := aType;
  Result.Size := aSize;
  Result.Precision := aPrecision;
  Result.Required := aRequired;
end;


procedure TTestDDPQSQL.CheckType(aType: TFieldType; aSize, aPrecision: Integer; const aExpected: string);

var
  lTable: TDDTableDef;

begin
  FDD.Clear;
  lTable := AddTable('t');
  AssertEquals('Type of ' + FieldTypeNames[aType], 'ALTER TABLE t ADD COLUMN f ' + aExpected,
    FEngine.AddFieldSQL(AddField(lTable, 'f', aType, aSize, aPrecision)));
end;


procedure TTestDDPQSQL.CheckNative(const aDBType: string; aType: TFieldType; aSize, aPrecision: Integer);

var
  lSize, lPrecision: Integer;

begin
  AssertEquals('Field type of ' + aDBType, FieldTypeNames[aType],
    FieldTypeNames[FEngine.NativeTypeToFieldType(aDBType, lSize, lPrecision)]);
  AssertEquals('Size of ' + aDBType, aSize, lSize);
  AssertEquals('Precision of ' + aDBType, aPrecision, lPrecision);
end;


procedure TTestDDPQSQL.TestDialectRegistered;

var
  lEngine: TFPDDSQLEngine;
  lDDEngine: TSQLDBPostGreSQLDDEngine;

begin
  AssertEquals('Dialect name', 'PostgreSQL', TFPDDPQSQLEngine.DialectName);
  AssertTrue('Dialect is registered', FindSQLDialect('PostgreSQL') = TFPDDPQSQLEngine);
  AssertEquals('Import engine dialect', 'PostgreSQL', TSQLDBPostGreSQLDDEngine.SQLDialect);
  lDDEngine := TSQLDBPostGreSQLDDEngine.Create(nil);
  try
    lEngine := lDDEngine.CreateSQLEngine;
    try
      AssertEquals('Import engine creates the PostgreSQL SQL engine', TFPDDPQSQLEngine.ClassName, lEngine.ClassName);
    finally
      lEngine.Free;
    end;
  finally
    lDDEngine.Free;
  end;
  AssertTrue('Engine imports foreign keys', ecForeignKeys in TSQLDBPostGreSQLDDEngine.EngineCapabilities);
  AssertTrue('Engine imports user types', ecUserTypes in TSQLDBPostGreSQLDDEngine.EngineCapabilities);
  AssertFalse('Engine has no exceptions', ecExceptions in TSQLDBPostGreSQLDDEngine.EngineCapabilities);
end;


procedure TTestDDPQSQL.TestCapabilities;

begin
  AssertTrue('Schemas', FEngine.SupportsSchemas);
  AssertTrue('Comments', FEngine.SupportsComments);
  AssertTrue('Expression indexes', FEngine.SupportsExpressionIndexes);
  AssertTrue('IF NOT EXISTS', FEngine.SupportsIfNotExists);
  AssertTrue('Transactional DDL', FEngine.SupportsTransactionalDDL);
  AssertTrue('Identity', FEngine.SupportsIdentity);
  AssertTrue('Alter field type', FEngine.CanAlterFieldType);
  AssertTrue('Alter nullability', FEngine.CanAlterNullability);
  AssertEquals('Identifier length', 63, FEngine.MaxIdentifierLength);
  AssertEquals('Terminator', ';', FEngine.StatementTerminator);
  AssertFalse('No SET TERM', FEngine.NeedsSetTerm);
  AssertTrue('USER is reserved', FEngine.IsReservedWord('user'));
  AssertTrue('OFFSET is reserved', FEngine.IsReservedWord('offset'));
  AssertTrue('ANALYSE is reserved', FEngine.IsReservedWord('analyse'));
  AssertFalse('NAME is not reserved', FEngine.IsReservedWord('name'));
  AssertFalse('VALUE is not reserved', FEngine.IsReservedWord('value'));
end;


procedure TTestDDPQSQL.TestQuoting;

begin
  AssertEquals('Plain name', 'dd_customer', FEngine.IdentifierString('dd_customer'));
  AssertEquals('Reserved word', '"user"', FEngine.IdentifierString('user'));
  AssertEquals('Mixed case', '"OrderLine"', FEngine.IdentifierString('OrderLine'));
  AssertEquals('Upper case folds', 'CUSTOMER', FEngine.IdentifierString('CUSTOMER'));
  AssertEquals('Blank', '"order line"', FEngine.IdentifierString('order line'));
  AssertEquals('Embedded quote', '"a""b"', FEngine.QuoteIdentifier('a"b'));
end;


procedure TTestDDPQSQL.TestTypeMap;

begin
  CheckType(ftString, 40, 0, 'VARCHAR(40)');
  CheckType(ftString, 0, 0, 'VARCHAR');
  CheckType(ftWideString, 40, 0, 'VARCHAR(40)');
  CheckType(ftFixedChar, 8, 0, 'CHAR(8)');
  CheckType(ftFixedWideChar, 2, 0, 'CHAR(2)');
  CheckType(ftSmallint, 0, 0, 'SMALLINT');
  CheckType(ftShortint, 0, 0, 'SMALLINT');
  CheckType(ftByte, 0, 0, 'SMALLINT');
  CheckType(ftWord, 0, 0, 'INTEGER');
  CheckType(ftInteger, 0, 0, 'INTEGER');
  CheckType(ftAutoInc, 0, 0, 'INTEGER GENERATED BY DEFAULT AS IDENTITY');
  CheckType(ftLongWord, 0, 0, 'BIGINT');
  CheckType(ftLargeint, 0, 0, 'BIGINT');
  CheckType(ftBoolean, 0, 0, 'BOOLEAN');
  CheckType(ftFloat, 0, 0, 'DOUBLE PRECISION');
  CheckType(ftExtended, 0, 0, 'DOUBLE PRECISION');
  CheckType(ftSingle, 0, 0, 'REAL');
  CheckType(ftCurrency, 0, 0, 'NUMERIC(19,4)');
  CheckType(ftBCD, 4, 12, 'NUMERIC(12,4)');
  CheckType(ftFMTBcd, 6, 30, 'NUMERIC(30,6)');
  CheckType(ftBCD, 0, 0, 'NUMERIC');
  CheckType(ftDate, 0, 0, 'DATE');
  CheckType(ftTime, 0, 0, 'TIME');
  CheckType(ftDateTime, 0, 0, 'TIMESTAMP');
  CheckType(ftTimeStamp, 0, 0, 'TIMESTAMP');
  CheckType(ftBlob, 0, 0, 'BYTEA');
  CheckType(ftBytes, 16, 0, 'BYTEA');
  CheckType(ftVarBytes, 16, 0, 'BYTEA');
  CheckType(ftGraphic, 0, 0, 'BYTEA');
  CheckType(ftMemo, 0, 0, 'TEXT');
  CheckType(ftWideMemo, 0, 0, 'TEXT');
  CheckType(ftFmtMemo, 0, 0, 'TEXT');
  CheckType(ftGuid, 38, 0, 'UUID');
end;


procedure TTestDDPQSQL.TestNativeTypes;

begin
  CheckNative('smallint', ftSmallint, 0, 0);
  CheckNative('int4', ftInteger, 0, 0);
  CheckNative('integer', ftInteger, 0, 0);
  CheckNative('bigint', ftLargeint, 0, 0);
  CheckNative('bigserial', ftLargeint, 0, 0);
  CheckNative('real', ftSingle, 0, 0);
  CheckNative('double precision', ftFloat, 0, 0);
  CheckNative('numeric(12,4)', ftBCD, 4, 12);
  CheckNative('numeric', ftBCD, 0, 0);
  CheckNative('numeric(30,6)', ftFMTBcd, 6, 30);
  CheckNative('money', ftCurrency, 0, 0);
  CheckNative('character varying(100)', ftString, 100, 0);
  CheckNative('character varying', ftString, 0, 0);
  CheckNative('character(8)', ftFixedChar, 8, 0);
  CheckNative('character', ftFixedChar, 0, 0);
  CheckNative('text', ftMemo, 0, 0);
  CheckNative('jsonb', ftMemo, 0, 0);
  CheckNative('bytea', ftBlob, 0, 0);
  CheckNative('boolean', ftBoolean, 0, 0);
  CheckNative('date', ftDate, 0, 0);
  CheckNative('time without time zone', ftTime, 0, 0);
  CheckNative('time(3) with time zone', ftTime, 0, 0);
  CheckNative('timestamp without time zone', ftDateTime, 0, 0);
  CheckNative('timestamp(6) with time zone', ftDateTime, 0, 0);
  CheckNative('timestamptz', ftDateTime, 0, 0);
  CheckNative('uuid', ftGuid, 38, 0);
  CheckNative('integer[]', ftUnknown, 0, 0);
  CheckNative('point', ftUnknown, 0, 0);
end;


procedure TTestDDPQSQL.TestFieldDeclaration;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  lTable := AddTable('dd_customer');
  lField := AddField(lTable, 'name', ftString, 100, 0, True);
  lField.Collation := 'C';
  lField.Comment := 'Customer display name';
  AssertEquals('Collation and NOT NULL', 'ALTER TABLE dd_customer ADD COLUMN name VARCHAR(100) COLLATE "C" NOT NULL',
    FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'is_active', ftBoolean, 0, 0, True);
  lField.DBDefault := 'TRUE';
  AssertEquals('Default', 'ALTER TABLE dd_customer ADD COLUMN is_active BOOLEAN DEFAULT TRUE NOT NULL',
    FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'code', ftString, 10);
  lField.DomainName := 'dd_d_code';
  AssertEquals('Domain', 'ALTER TABLE dd_customer ADD COLUMN code dd_d_code', FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'user', ftMemo);
  AssertEquals('Reserved field name', 'ALTER TABLE dd_customer ADD COLUMN "user" TEXT', FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'qty', ftInteger);
  lField.Constraint := 'qty > 0';
  AssertEquals('Field check', 'ALTER TABLE dd_customer ADD COLUMN qty INTEGER CHECK (qty > 0)', FEngine.AddFieldSQL(lField));
end;


procedure TTestDDPQSQL.TestIdentity;

var
  lField: TDDFieldDef;

begin
  lField := AddField(AddTable('dd_audit_log', 'dd_extra'), 'id', ftLargeint, 0, 0, True);
  lField.IdentityKind := ikAlways;
  lField.IdentityStart := 1000;
  lField.IdentityIncrement := 5;
  AssertEquals('Identity always with options',
    'ALTER TABLE dd_extra.dd_audit_log ADD COLUMN id BIGINT GENERATED ALWAYS AS IDENTITY'
    + ' (START WITH 1000 INCREMENT BY 5) NOT NULL', FEngine.AddFieldSQL(lField));
  lField := AddField(AddTable('dd_customer'), 'id', ftInteger, 0, 0, True);
  lField.IdentityKind := ikByDefault;
  lField.IdentityStart := 1;
  lField.IdentityIncrement := 1;
  lField.DBDefault := '0';
  AssertEquals('Identity by default, default values and DBDefault left out',
    'ALTER TABLE dd_customer ADD COLUMN id INTEGER GENERATED BY DEFAULT AS IDENTITY NOT NULL',
    FEngine.AddFieldSQL(lField));
end;


procedure TTestDDPQSQL.TestIdentityBeforeVersion10;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  FEngine.TargetVersion := '9.6';
  AssertFalse('No identity before 10', FEngine.SupportsIdentity);
  lTable := AddTable('t');
  lField := AddField(lTable, 'id', ftInteger, 0, 0, True);
  lField.IdentityKind := ikByDefault;
  AssertEquals('Serial', 'ALTER TABLE t ADD COLUMN id SERIAL NOT NULL', FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'big', ftLargeint, 0, 0, True);
  lField.IdentityKind := ikAlways;
  AssertEquals('Big serial', 'ALTER TABLE t ADD COLUMN big BIGSERIAL NOT NULL', FEngine.AddFieldSQL(lField));
end;


procedure TTestDDPQSQL.TestSequenceField;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  lTable := AddTable('dd_order');
  lField := AddField(lTable, 'invoice_no', ftLargeint);
  lField.IdentityKind := ikSequenceTrigger;
  lField.SequenceName := 'dd_seq_invoice';
  AssertEquals('Default from the sequence name',
    'ALTER TABLE dd_order ADD COLUMN invoice_no BIGINT DEFAULT nextval(''dd_seq_invoice'')', FEngine.AddFieldSQL(lField));
  lField.SequenceName := 'dd_extra.dd_seq';
  AssertEquals('Default from a qualified sequence name',
    'ALTER TABLE dd_order ADD COLUMN invoice_no BIGINT DEFAULT nextval(''dd_extra.dd_seq'')', FEngine.AddFieldSQL(lField));
  lField.DBDefault := 'nextval(''dd_seq_invoice''::regclass)';
  AssertEquals('Default as imported',
    'ALTER TABLE dd_order ADD COLUMN invoice_no BIGINT DEFAULT nextval(''dd_seq_invoice''::regclass)',
    FEngine.AddFieldSQL(lField));
end;


procedure TTestDDPQSQL.TestComputedField;

var
  lField: TDDFieldDef;

begin
  lField := AddField(AddTable('dd_product'), 'price_incl', ftBCD, 4, 16);
  lField.ComputedExpression := 'price * 1.21';
  lField.ComputedStored := True;
  AssertEquals('Stored generated column',
    'ALTER TABLE dd_product ADD COLUMN price_incl NUMERIC(16,4) GENERATED ALWAYS AS (price * 1.21) STORED',
    FEngine.AddFieldSQL(lField));
  lField.ComputedStored := False;
  lField.ComputedExpression := '(price * 2)';
  AssertEquals('Virtual computed column becomes stored',
    'ALTER TABLE dd_product ADD COLUMN price_incl NUMERIC(16,4) GENERATED ALWAYS AS (price * 2) STORED',
    FEngine.AddFieldSQL(lField));
end;


procedure TTestDDPQSQL.TestNativeTypeName;

var
  lField: TDDFieldDef;

begin
  lField := AddField(AddTable('dd_customer'), 'updated_at', ftDateTime);
  lField.DBTypeName := 'timestamp with time zone';
  FDD.SourceDialect := 'Firebird';
  AssertEquals('Native type of another dialect is mapped', 'ALTER TABLE dd_customer ADD COLUMN updated_at TIMESTAMP',
    FEngine.AddFieldSQL(lField));
  FDD.SourceDialect := 'PostgreSQL';
  AssertEquals('Native type of a PostgreSQL dictionary is used',
    'ALTER TABLE dd_customer ADD COLUMN updated_at timestamp with time zone', FEngine.AddFieldSQL(lField));
  lField := AddField(FDD.Tables.TableByName('dd_customer'), 'email', ftString, 250);
  lField.DBTypeName := 'character varying(200)';
  AssertEquals('Native type that no longer matches the size is not used',
    'ALTER TABLE dd_customer ALTER COLUMN email TYPE VARCHAR(250)', FEngine.AlterFieldTypeSQL(lField));
end;


procedure TTestDDPQSQL.TestEnumField;

var
  lField: TDDFieldDef;

begin
  FDD.SourceDialect := 'Firebird';
  FDD.UserTypes.AddUserType('dd_t_status').Values.CommaText := 'new,paid';
  lField := AddField(AddTable('dd_order'), 'status', ftString, 0, 0, True);
  lField.DBTypeName := 'dd_t_status';
  lField.DBDefault := '''new''';
  AssertEquals('Enum column uses the user type',
    'ALTER TABLE dd_order ADD COLUMN status dd_t_status DEFAULT ''new'' NOT NULL', FEngine.AddFieldSQL(lField));
end;


procedure TTestDDPQSQL.TestCreateTable;

var
  lTable: TDDTableDef;
  lSQL: string;

begin
  lTable := AddTable('dd_audit_log', 'dd_extra');
  with AddField(lTable, 'id', ftLargeint, 0, 0, True) do
    IdentityKind := ikAlways;
  AddField(lTable, 'operation', ftFixedChar, 1, 0, True);
  FEngine.TableDef := lTable;
  lSQL := FEngine.CreateTableSQL;
  AssertTrue('Qualified table name: ' + lSQL, Pos('CREATE TABLE dd_extra.dd_audit_log', lSQL) > 0);
  AssertTrue('Identity column: ' + lSQL, Pos('id BIGINT GENERATED ALWAYS AS IDENTITY NOT NULL', lSQL) > 0);
  AssertTrue('Char column: ' + lSQL, Pos('operation CHAR(1) NOT NULL', lSQL) > 0);
end;


procedure TTestDDPQSQL.TestCreateSchema;

begin
  AssertEquals('Schema', 'CREATE SCHEMA dd_extra', FEngine.CreateSchemaSQL(FDD.Schemas.AddSchema('dd_extra')));
  AssertEquals('Role', 'CREATE ROLE dd_r_reader', FEngine.CreateRoleSQL(FDD.Roles.AddRole('dd_r_reader')));
end;


procedure TTestDDPQSQL.TestCreateUserTypes;

var
  lType: TDDUserTypeDef;

begin
  lType := FDD.UserTypes.AddUserType('dd_t_status');
  lType.Values.Add('new');
  lType.Values.Add('it''s');
  AssertEquals('Enum', 'CREATE TYPE dd_t_status AS ENUM (''new'', ''it''''s'')', FEngine.CreateUserTypeSQL(lType));
  lType.SchemaName := 'dd_extra';
  AssertEquals('Enum in a schema', 'CREATE TYPE dd_extra.dd_t_status AS ENUM (''new'', ''it''''s'')',
    FEngine.CreateUserTypeSQL(lType));
  lType := FDD.UserTypes.AddUserType('dd_pair');
  lType.Kind := utComposite;
  with lType.Fields.AddField('a') do
    FieldType := ftInteger;
  with lType.Fields.AddField('b') do
    begin
    FieldType := ftString;
    Size := 10;
    end;
  AssertEquals('Composite', 'CREATE TYPE dd_pair AS (a INTEGER, b VARCHAR(10))', FEngine.CreateUserTypeSQL(lType));
  lType := FDD.UserTypes.AddUserType('dd_alias');
  lType.Kind := utAlias;
  lType.FieldType := ftBCD;
  lType.Size := 2;
  lType.Precision := 10;
  AssertEquals('Alias', 'CREATE DOMAIN dd_alias AS NUMERIC(10,2)', FEngine.CreateUserTypeSQL(lType));
end;


procedure TTestDDPQSQL.TestCreateDomain;

var
  lDomain: TDDDomainDef;

begin
  lDomain := FDD.Domains.AddDomain('dd_d_code');
  lDomain.FieldType := ftString;
  lDomain.Size := 10;
  lDomain.Required := True;
  lDomain.Collation := 'C';
  lDomain.CheckConstraint := 'VALUE = upper(VALUE)';
  AssertEquals('Domain with collation, not null and check',
    'CREATE DOMAIN dd_d_code AS VARCHAR(10) COLLATE "C" NOT NULL CHECK (VALUE = upper(VALUE))',
    FEngine.CreateDomainSQL(lDomain));
  lDomain := FDD.Domains.AddDomain('dd_d_amount');
  lDomain.FieldType := ftBCD;
  lDomain.Size := 2;
  lDomain.Precision := 15;
  lDomain.DefaultExpression := '0';
  lDomain.CheckConstraint := '(VALUE >= 0)';
  lDomain.SchemaName := 'dd_extra';
  AssertEquals('Domain with default',
    'CREATE DOMAIN dd_extra.dd_d_amount AS NUMERIC(15,2) DEFAULT 0 CHECK (VALUE >= 0)', FEngine.CreateDomainSQL(lDomain));
end;


procedure TTestDDPQSQL.TestCreateSequence;

var
  lSeq: TDDSequenceDef;

begin
  lSeq := FDD.Sequences.AddSequence('dd_seq_invoice');
  lSeq.StartValue := 1000;
  lSeq.Increment := 10;
  AssertEquals('Sequence', 'CREATE SEQUENCE dd_seq_invoice INCREMENT BY 10 START WITH 1000', FEngine.CreateSequenceSQL(lSeq));
  lSeq := FDD.Sequences.AddSequence('dd_seq_ticket');
  lSeq.SchemaName := 'dd_extra';
  lSeq.StartValue := 1;
  lSeq.Increment := 1;
  lSeq.MinValue := 1;
  lSeq.MaxValue := 999999;
  lSeq.CacheSize := 5;
  lSeq.Cycle := True;
  AssertEquals('Sequence with all options',
    'CREATE SEQUENCE dd_extra.dd_seq_ticket INCREMENT BY 1 MINVALUE 1 MAXVALUE 999999 START WITH 1 CACHE 5 CYCLE',
    FEngine.CreateSequenceSQL(lSeq));
  lSeq := FDD.Sequences.AddSequence('dd_seq_down');
  lSeq.StartValue := -1;
  lSeq.Increment := -1;
  AssertEquals('Descending sequence', 'CREATE SEQUENCE dd_seq_down INCREMENT BY -1 START WITH -1',
    FEngine.CreateSequenceSQL(lSeq));
  lSeq := FDD.Sequences.AddSequence('dd_seq_negative');
  lSeq.StartValue := -10;
  lSeq.Increment := 1;
  AssertEquals('Start below the default minimum', 'CREATE SEQUENCE dd_seq_negative INCREMENT BY 1 MINVALUE -10 START WITH -10',
    FEngine.CreateSequenceSQL(lSeq));
  lSeq := FDD.Sequences.AddSequence('dd_seq_small');
  lSeq.DataType := ftSmallint;
  lSeq.StartValue := 1;
  AssertEquals('Sequence with a data type', 'CREATE SEQUENCE dd_seq_small AS SMALLINT START WITH 1',
    FEngine.CreateSequenceSQL(lSeq));
  lSeq.DataType := ftInteger;
  AssertEquals('Integer sequence', 'CREATE SEQUENCE dd_seq_small AS INTEGER START WITH 1', FEngine.CreateSequenceSQL(lSeq));
  lSeq.DataType := ftLargeint;
  AssertEquals('Bigint sequence', 'CREATE SEQUENCE dd_seq_small AS BIGINT START WITH 1', FEngine.CreateSequenceSQL(lSeq));
  FEngine.TargetVersion := '9.6';
  AssertEquals('No data type before PostgreSQL 10', 'CREATE SEQUENCE dd_seq_small START WITH 1',
    FEngine.CreateSequenceSQL(lSeq));
  FEngine.TargetVersion := '';
  AssertEquals('Restart', 'ALTER SEQUENCE dd_seq_invoice RESTART WITH 2000',
    FEngine.SetSequenceValueSQL(FDD.Sequences.SequenceByName('dd_seq_invoice'), 2000));
end;


procedure TTestDDPQSQL.TestCreateIndex;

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
  lIndex.Expression := 'lower(email)';
  AssertEquals('Expression index', 'CREATE INDEX ix_dd_customer_email_lower ON dd_customer (lower(email))',
    FEngine.CreateIndexSQL(lIndex));
  lIndex := lTable.Indexes.AddIndex('ux_name_email');
  lIndex.Options := [ixUnique];
  lIndex.Fields := 'name;email';
  lIndex.DescFields := 'email';
  AssertEquals('Unique index with a descending field', 'CREATE UNIQUE INDEX ux_name_email ON dd_customer (name, email DESC)',
    FEngine.CreateIndexSQL(lIndex));
  lTable := AddTable('dd_order');
  lIndex := lTable.Indexes.AddIndex('ix_dd_order_date_desc');
  lIndex.Options := [ixDescending];
  lIndex.Fields := 'order_date';
  AssertEquals('Descending index', 'CREATE INDEX ix_dd_order_date_desc ON dd_order (order_date DESC)',
    FEngine.CreateIndexSQL(lIndex));
  lIndex := lTable.Indexes.AddIndex('ix_dd_order_open');
  lIndex.Fields := 'customer_id';
  lIndex.WhereClause := 'status <> ''cancelled''';
  AssertEquals('Partial index', 'CREATE INDEX ix_dd_order_open ON dd_order (customer_id) WHERE status <> ''cancelled''',
    FEngine.CreateIndexSQL(lIndex));
  lIndex := AddTable('dd_product').Indexes.AddIndex('ix_dd_product_legacy_hash');
  lIndex.Fields := 'legacy_code';
  lIndex.IndexMethod := 'hash';
  AssertEquals('Index method', 'CREATE INDEX ix_dd_product_legacy_hash ON dd_product USING hash (legacy_code)',
    FEngine.CreateIndexSQL(lIndex));
  lIndex := AddTable('dd_audit_log', 'dd_extra').Indexes.AddIndex('ix_log');
  lIndex.Fields := 'logged_at';
  AssertEquals('Index on a table in a schema', 'CREATE INDEX ix_log ON dd_extra.dd_audit_log (logged_at)',
    FEngine.CreateIndexSQL(lIndex));
  lIndex.IncludedFields := 'table_name;operation';
  lIndex.WhereClause := 'operation = ''D''';
  AssertEquals('Included columns before the WHERE clause',
    'CREATE INDEX ix_log ON dd_extra.dd_audit_log (logged_at) INCLUDE (table_name, operation) WHERE operation = ''D''',
    FEngine.CreateIndexSQL(lIndex));
  FEngine.TargetVersion := '10';
  AssertEquals('No INCLUDE before PostgreSQL 11',
    'CREATE INDEX ix_log ON dd_extra.dd_audit_log (logged_at) WHERE operation = ''D''', FEngine.CreateIndexSQL(lIndex));
  FEngine.TargetVersion := '';
  AssertEquals('Drop index in a schema', 'DROP INDEX dd_extra.ix_log', FEngine.DropIndexSQL(lIndex));
end;


procedure TTestDDPQSQL.TestCreateForeignKey;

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
  lKey.OnUpdate := faSetDefault;
  lKey.Deferrable := dfInitiallyDeferred;
  AssertEquals('Options and qualified names',
    'ALTER TABLE dd_extra.dd_x ADD CONSTRAINT fk_x FOREIGN KEY (log_id) REFERENCES dd_extra.dd_audit_log (id)'
    + ' MATCH FULL ON DELETE RESTRICT ON UPDATE SET DEFAULT DEFERRABLE INITIALLY DEFERRED',
    FEngine.CreateForeignKeySQL(lKey));
  lKey.MatchType := 'SIMPLE';
  lKey.OnDelete := faSetNull;
  lKey.OnUpdate := faNone;
  lKey.Deferrable := dfInitiallyImmediate;
  AssertEquals('Deferrable initially immediate',
    'ALTER TABLE dd_extra.dd_x ADD CONSTRAINT fk_x FOREIGN KEY (log_id) REFERENCES dd_extra.dd_audit_log (id)'
    + ' ON DELETE SET NULL DEFERRABLE', FEngine.CreateForeignKeySQL(lKey));
  AssertEquals('Drop', 'ALTER TABLE dd_extra.dd_x DROP CONSTRAINT fk_x', FEngine.DropForeignKeySQL(lKey));
end;


procedure TTestDDPQSQL.TestCreateConstraints;

var
  lTable: TDDTableDef;

begin
  lTable := AddTable('dd_product');
  lTable.CheckConstraints.AddCheckConstraint('ck_dd_product_price').Expression := 'price >= 0';
  AssertEquals('Check', 'ALTER TABLE dd_product ADD CONSTRAINT ck_dd_product_price CHECK (price >= 0)',
    FEngine.CreateCheckConstraintSQL(lTable.CheckConstraints[0]));
  lTable := AddTable('dd_customer', 'public');
  with lTable.UniqueConstraints.AddUniqueConstraint('uq_dd_customer_code') do
    Fields := 'code';
  AssertEquals('Unique', 'ALTER TABLE public.dd_customer ADD CONSTRAINT uq_dd_customer_code UNIQUE (code)',
    FEngine.CreateUniqueConstraintSQL(lTable.UniqueConstraints[0]));
  AssertEquals('Drop constraint', 'ALTER TABLE dd_extra.dd_audit_log DROP CONSTRAINT ck',
    FEngine.DropConstraintSQL('dd_extra.dd_audit_log', 'ck'));
end;


procedure TTestDDPQSQL.TestCreateView;

var
  lView: TDDViewDef;

begin
  lView := FDD.Views.AddView('dd_v_order_total');
  lView.ColumnNames := 'order_year;line_total';
  lView.Source := 'SELECT order_year, sum(quantity) FROM dd_order_line GROUP BY order_year';
  AssertEquals('View', 'CREATE OR REPLACE VIEW dd_v_order_total (order_year, line_total) AS' + LineEnding
    + 'SELECT order_year, sum(quantity) FROM dd_order_line GROUP BY order_year', FEngine.CreateViewSQL(lView));
  lView.CheckOption := vcCascaded;
  lView.SchemaName := 'dd_extra';
  AssertEquals('View with check option', 'CREATE OR REPLACE VIEW dd_extra.dd_v_order_total (order_year, line_total) AS'
    + LineEnding + 'SELECT order_year, sum(quantity) FROM dd_order_line GROUP BY order_year' + LineEnding
    + 'WITH CASCADED CHECK OPTION', FEngine.CreateViewSQL(lView));
  AssertEquals('Drop view', 'DROP VIEW dd_extra.dd_v_order_total', FEngine.DropViewSQL(lView));
  lView := FDD.Views.AddView('dd_mv');
  lView.Materialized := True;
  lView.Source := 'SELECT 1';
  AssertEquals('Materialized view', 'CREATE MATERIALIZED VIEW dd_mv AS' + LineEnding + 'SELECT 1', FEngine.CreateViewSQL(lView));
  AssertEquals('Drop materialized view', 'DROP MATERIALIZED VIEW dd_mv', FEngine.DropViewSQL(lView));
end;


procedure TTestDDPQSQL.TestCreateFunction;

var
  lProc: TDDProcedureDef;

begin
  lProc := FDD.Procedures.AddProcedure('dd_f_order_total');
  lProc.Kind := pkFunction;
  with lProc.Params.AddParam('a_order_year') do
    begin
    FieldType := ftSmallint;
    DBTypeName := 'smallint';
    end;
  with lProc.Params.AddParam('a_factor') do
    begin
    FieldType := ftBCD;
    DefaultValue := '1';
    end;
  with lProc.Params.AddParam('a_total') do
    begin
    FieldType := ftInteger;
    Direction := pdInOut;
    end;
  lProc.ReturnType := 'numeric';
  lProc.Language := 'sql';
  lProc.Body := LineEnding + '  SELECT 1' + LineEnding;
  AssertEquals('Function', 'CREATE OR REPLACE FUNCTION dd_f_order_total(a_order_year smallint, a_factor NUMERIC DEFAULT 1,'
    + ' INOUT a_total INTEGER)' + LineEnding + 'RETURNS numeric' + LineEnding + 'LANGUAGE sql' + LineEnding
    + 'AS $$' + LineEnding + '  SELECT 1' + LineEnding + '$$', FEngine.CreateProcedureSQL(lProc));
  AssertEquals('Drop function with its signature', 'DROP FUNCTION dd_f_order_total(smallint, NUMERIC, INTEGER)',
    FEngine.DropProcedureSQL(lProc));
  lProc := FDD.Procedures.AddProcedure('dd_f_dollar');
  lProc.Kind := pkFunction;
  lProc.ReturnFieldType := ftInteger;
  lProc.Deterministic := True;
  lProc.Language := 'plpgsql';
  lProc.SchemaName := 'dd_extra';
  lProc.Body := 'BEGIN RETURN length($$x$$); END';
  AssertEquals('Immutable function, body with a dollar quote', 'CREATE OR REPLACE FUNCTION dd_extra.dd_f_dollar()'
    + LineEnding + 'RETURNS INTEGER' + LineEnding + 'LANGUAGE plpgsql' + LineEnding + 'IMMUTABLE' + LineEnding
    + 'AS $body$BEGIN RETURN length($$x$$); END$body$', FEngine.CreateProcedureSQL(lProc));
  lProc := FDD.Procedures.AddProcedure('dd_f_atomic');
  lProc.Kind := pkFunction;
  lProc.ReturnType := 'integer';
  lProc.Language := 'sql';
  lProc.Body := 'RETURN 1';
  AssertEquals('SQL standard body is not quoted', 'CREATE OR REPLACE FUNCTION dd_f_atomic()' + LineEnding
    + 'RETURNS integer' + LineEnding + 'LANGUAGE sql' + LineEnding + 'RETURN 1', FEngine.CreateProcedureSQL(lProc));
  lProc.Volatility := volStable;
  lProc.SQLSecurity := sqsDefiner;
  lProc.DataAccess := dacReadsSQLData;
  AssertEquals('Stable security definer function', 'CREATE OR REPLACE FUNCTION dd_f_atomic()' + LineEnding
    + 'RETURNS integer' + LineEnding + 'LANGUAGE sql' + LineEnding + 'STABLE' + LineEnding + 'SECURITY DEFINER'
    + LineEnding + 'RETURN 1', FEngine.CreateProcedureSQL(lProc));
  lProc.Volatility := volVolatile;
  lProc.SQLSecurity := sqsInvoker;
  AssertEquals('Volatile security invoker function', 'CREATE OR REPLACE FUNCTION dd_f_atomic()' + LineEnding
    + 'RETURNS integer' + LineEnding + 'LANGUAGE sql' + LineEnding + 'VOLATILE' + LineEnding + 'SECURITY INVOKER'
    + LineEnding + 'RETURN 1', FEngine.CreateProcedureSQL(lProc));
  lProc.Volatility := volImmutable;
  lProc.Deterministic := True;
  lProc.SQLSecurity := sqsDefault;
  AssertEquals('Immutable written once', 'CREATE OR REPLACE FUNCTION dd_f_atomic()' + LineEnding
    + 'RETURNS integer' + LineEnding + 'LANGUAGE sql' + LineEnding + 'IMMUTABLE' + LineEnding + 'RETURN 1',
    FEngine.CreateProcedureSQL(lProc));
end;


procedure TTestDDPQSQL.TestCreateProcedure;

var
  lProc: TDDProcedureDef;

begin
  lProc := FDD.Procedures.AddProcedure('dd_p_add_line');
  with lProc.Params.AddParam('a_order_year') do
    FieldType := ftSmallint;
  with lProc.Params.AddParam('a_product_code') do
    begin
    FieldType := ftFixedChar;
    DBTypeName := 'character';
    end;
  lProc.Body := 'BEGIN NULL; END';
  AssertEquals('Procedure, default language', 'CREATE OR REPLACE PROCEDURE dd_p_add_line(a_order_year SMALLINT,'
    + ' a_product_code character)' + LineEnding + 'LANGUAGE plpgsql' + LineEnding + 'AS $$BEGIN NULL; END$$',
    FEngine.CreateProcedureSQL(lProc));
  AssertEquals('Drop procedure', 'DROP PROCEDURE dd_p_add_line(SMALLINT, character)', FEngine.DropProcedureSQL(lProc));
end;


procedure TTestDDPQSQL.TestCreateTrigger;

var
  lTrigger: TDDTriggerDef;

begin
  lTrigger := FDD.Triggers.AddTrigger('dd_tr_order_line_audit', 'dd_order_line');
  lTrigger.Timing := trAfter;
  lTrigger.Events := [teInsert, teUpdate, teDelete];
  lTrigger.Body := 'EXECUTE FUNCTION dd_tf_order_line_audit()';
  AssertEquals('Row trigger', 'CREATE TRIGGER dd_tr_order_line_audit AFTER INSERT OR UPDATE OR DELETE ON dd_order_line'
    + ' FOR EACH ROW EXECUTE FUNCTION dd_tf_order_line_audit()', FEngine.CreateTriggerSQL(lTrigger));
  AssertEquals('Drop trigger', 'DROP TRIGGER dd_tr_order_line_audit ON dd_order_line', FEngine.DropTriggerSQL(lTrigger));
  lTrigger := FDD.Triggers.AddTrigger('dd_tr_product_stock', 'dd_extra.dd_product');
  lTrigger.Timing := trBefore;
  lTrigger.Events := [teUpdate];
  lTrigger.UpdateFields := 'stock;price';
  lTrigger.WhenClause := 'NEW.stock < 0';
  lTrigger.Body := 'dd_tf_product_stock';
  AssertEquals('Trigger function name, columns and condition', 'CREATE TRIGGER dd_tr_product_stock BEFORE UPDATE OF stock,'
    + ' price ON dd_extra.dd_product FOR EACH ROW WHEN (NEW.stock < 0) EXECUTE FUNCTION dd_tf_product_stock()',
    FEngine.CreateTriggerSQL(lTrigger));
  lTrigger.ForEachRow := False;
  lTrigger.WhenClause := '';
  lTrigger.UpdateFields := '';
  lTrigger.Events := [teTruncate];
  lTrigger.Timing := trAfter;
  FEngine.TargetVersion := '10';
  AssertEquals('Statement trigger before version 11', 'CREATE TRIGGER dd_tr_product_stock AFTER TRUNCATE'
    + ' ON dd_extra.dd_product FOR EACH STATEMENT EXECUTE PROCEDURE dd_tf_product_stock()',
    FEngine.CreateTriggerSQL(lTrigger));
end;


procedure TTestDDPQSQL.TestComments;

begin
  AssertEquals('Table', 'COMMENT ON TABLE dd_customer IS ''Customers''',
    FEngine.CreateCommentSQL(otTable, 'dd_customer', 'Customers'));
  AssertEquals('Table in a schema', 'COMMENT ON TABLE dd_extra.dd_audit_log IS ''Log''',
    FEngine.CreateCommentSQL(otTable, 'dd_extra.dd_audit_log', 'Log'));
  AssertEquals('Column', 'COMMENT ON COLUMN dd_customer.name IS ''Customer''''s name''',
    FEngine.CreateCommentSQL(otField, 'dd_customer.name', 'Customer''s name'));
  AssertEquals('Column in a schema', 'COMMENT ON COLUMN dd_extra.dd_audit_log.id IS ''Key''',
    FEngine.CreateCommentSQL(otField, 'dd_extra.dd_audit_log.id', 'Key'));
  AssertEquals('Constraint', 'COMMENT ON CONSTRAINT ck ON dd_product IS ''Price''',
    FEngine.CreateCommentSQL(otCheckConstraintDef, 'dd_product.ck', 'Price'));
  AssertEquals('Trigger', 'COMMENT ON TRIGGER dd_tr ON dd_product IS ''Stock''',
    FEngine.CreateCommentSQL(otTriggerDef, 'dd_product.dd_tr', 'Stock'));
  AssertEquals('Routine', 'COMMENT ON ROUTINE dd_f_order_total IS ''Total''',
    FEngine.CreateCommentSQL(otProcedureDef, 'dd_f_order_total', 'Total'));
  AssertEquals('View', 'COMMENT ON VIEW dd_v IS ''V''', FEngine.CreateCommentSQL(otViewDef, 'dd_v', 'V'));
  AssertEquals('Type', 'COMMENT ON TYPE dd_t_status IS ''S''', FEngine.CreateCommentSQL(otUserTypeDef, 'dd_t_status', 'S'));
  AssertEquals('Schema', 'COMMENT ON SCHEMA dd_extra IS ''X''', FEngine.CreateCommentSQL(otSchemaDef, 'dd_extra', 'X'));
  AssertEquals('Empty comment removes it', 'COMMENT ON TABLE dd_customer IS NULL',
    FEngine.CreateCommentSQL(otTable, 'dd_customer', ''));
end;


procedure TTestDDPQSQL.TestGrants;

var
  lGrant: TDDGrantDef;

begin
  lGrant := FDD.Grants.AddGrant(otTable, 'dd_customer', 'dd_r_reader');
  lGrant.Privileges := [gpSelect];
  AssertEquals('Table', 'GRANT SELECT ON dd_customer TO dd_r_reader', FEngine.CreateGrantSQL(lGrant));
  AssertEquals('Revoke', 'REVOKE SELECT ON dd_customer FROM dd_r_reader', FEngine.RevokeGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otProcedureDef, 'dd_p_add_line', 'dd_r_reader');
  lGrant.Privileges := [gpExecute];
  AssertEquals('Routine', 'GRANT EXECUTE ON ROUTINE dd_p_add_line TO dd_r_reader', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otSchemaDef, 'dd_extra', 'dd_r_reader');
  lGrant.Privileges := [gpUsage];
  AssertEquals('Schema', 'GRANT USAGE ON SCHEMA dd_extra TO dd_r_reader', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otSequenceDef, 'dd_extra.dd_seq', 'PUBLIC');
  lGrant.Privileges := [gpSelect, gpUsage];
  lGrant.WithGrantOption := True;
  AssertEquals('Sequence to PUBLIC with grant option', 'GRANT SELECT, USAGE ON SEQUENCE dd_extra.dd_seq TO PUBLIC'
    + ' WITH GRANT OPTION', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otTable, 'dd_extra.dd_audit_log', 'dd_r_reader');
  lGrant.Privileges := [gpSelect, gpUpdate];
  lGrant.FieldNames := 'table_name;operation';
  AssertEquals('Column grant', 'GRANT SELECT (table_name, operation), UPDATE (table_name, operation)'
    + ' ON dd_extra.dd_audit_log TO dd_r_reader',
    FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otRoleDef, 'dd_r_reader', 'fpc');
  AssertEquals('Role', 'GRANT dd_r_reader TO fpc', FEngine.CreateGrantSQL(lGrant));
end;


procedure TTestDDPQSQL.TestAlterTable;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  lTable := AddTable('dd_customer', 'public');
  lField := AddField(lTable, 'email', ftString, 250, 0, True);
  AssertEquals('Type', 'ALTER TABLE public.dd_customer ALTER COLUMN email TYPE VARCHAR(250)', FEngine.AlterFieldTypeSQL(lField));
  AssertEquals('Not null', 'ALTER TABLE public.dd_customer ALTER COLUMN email SET NOT NULL', FEngine.AlterFieldNullSQL(lField));
  lField.Required := False;
  AssertEquals('Null', 'ALTER TABLE public.dd_customer ALTER COLUMN email DROP NOT NULL', FEngine.AlterFieldNullSQL(lField));
  lField.DBDefault := '''x''';
  AssertEquals('Default', 'ALTER TABLE public.dd_customer ALTER COLUMN email SET DEFAULT ''x''',
    FEngine.AlterFieldDefaultSQL(lField));
  lField.DBDefault := '';
  AssertEquals('Drop default', 'ALTER TABLE public.dd_customer ALTER COLUMN email DROP DEFAULT',
    FEngine.AlterFieldDefaultSQL(lField));
  AssertEquals('Rename field', 'ALTER TABLE public.dd_customer RENAME COLUMN email TO email_address',
    FEngine.RenameFieldSQL(lField, 'email_address'));
  AssertEquals('Drop field', 'ALTER TABLE public.dd_customer DROP COLUMN email', FEngine.DropFieldSQL(lField));
  AssertEquals('Rename table', 'ALTER TABLE public.dd_customer RENAME TO dd_client', FEngine.RenameTableSQL(lTable, 'dd_client'));
end;


procedure TTestDDPQSQL.TestDrops;

var
  lType: TDDUserTypeDef;

begin
  AssertEquals('Table', 'DROP TABLE dd_extra.dd_audit_log', FEngine.DropTableSQL(AddTable('dd_audit_log', 'dd_extra')));
  AssertEquals('Sequence', 'DROP SEQUENCE dd_seq', FEngine.DropSequenceSQL(FDD.Sequences.AddSequence('dd_seq')));
  AssertEquals('Domain', 'DROP DOMAIN dd_d', FEngine.DropDomainSQL(FDD.Domains.AddDomain('dd_d')));
  AssertEquals('Schema', 'DROP SCHEMA dd_extra', FEngine.DropSchemaSQL(FDD.Schemas.AddSchema('dd_extra')));
  lType := FDD.UserTypes.AddUserType('dd_t_status');
  AssertEquals('Enum', 'DROP TYPE dd_t_status', FEngine.DropUserTypeSQL(lType));
  lType.Kind := utAlias;
  AssertEquals('Alias', 'DROP DOMAIN dd_t_status', FEngine.DropUserTypeSQL(lType));
  AssertEquals('Exception', '', FEngine.CreateExceptionSQL(FDD.Exceptions.AddException('dd_e')));
end;


{ TTestDDPQImport }

function TTestDDPQImport.Connector: TSQLDBConnector;

begin
  Result := DBConnector as TSQLDBConnector;
end;


procedure TTestDDPQImport.CheckPostgreSQL;

begin
  if SQLServerType <> ssPostgreSQL then
    Ignore('PostgreSQL import tests need a PostgreSQL connection');
end;


procedure TTestDDPQImport.SetUp;

begin
  inherited SetUp;
  FExtraDrops := TStringList.Create;
  FDD := TFPDataDictionary.Create;
  if SQLServerType <> ssPostgreSQL then
    Exit;
  with Connector do
    LoadDDFixture(Connection, Transaction, SQLServerType);
  FEngine := TSQLDBPostGreSQLDDEngine.Create(nil);
  FEngine.AttachConnection(Connector.Connection, Connector.Transaction);
end;


procedure TTestDDPQImport.TearDown;

var
  lIndex: Integer;

begin
  FreeAndNil(FEngine);
  if SQLServerType = ssPostgreSQL then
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


procedure TTestDDPQImport.ExecSQL(const aSQL: string);

begin
  with Connector do
    begin
    if not Transaction.Active then
      Transaction.StartTransaction;
    Connection.ExecuteDirect(aSQL, Transaction);
    Transaction.Commit;
    end;
end;


procedure TTestDDPQImport.CreateExtra(const aCreateSQL, aDropSQL: string);

begin
  FExtraDrops.Add(aDropSQL);
  ExecSQL(aCreateSQL);
end;


procedure TTestDDPQImport.Import(aOptions: TDDImportOptions);

begin
  FDD.Clear;
  FEngine.ImportDatadict(FDD, aOptions, False);
end;


procedure TTestDDPQImport.DoCompareValue(aSender: TObject; const aPath, aPropName: string; aExpected,
  aActual: TObject; const aExpectedValue, aActualValue: string; var aEqual: Boolean);

begin
  if aEqual then
    Exit;
  if aPropName = 'SchemaName' then
    aEqual := (aExpectedValue = '') and (aActualValue = 'public')
  else if TDDDictionaryComparer(aSender).SourceProperties.IndexOf(aPropName) >= 0 then
    aEqual := PQNormalizeExpression(aExpectedValue) = PQNormalizeExpression(aActualValue);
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


procedure TTestDDPQImport.DoIgnoreItem(aSender: TObject; const aPath: string; aItem: TCollectionItem;
  aMissing: Boolean; var aIgnore: Boolean);

begin
  if not (aIgnore or aMissing) and (Pos('].', aPath) = 0) then
    aIgnore := not IsFixtureItem(aItem);
end;


procedure TTestDDPQImport.TestImportMatchesReference;

var
  lExpected: TFPDataDictionary;
  lComparer: TDDDictionaryComparer;

begin
  CheckPostgreSQL;
  Import;
  lExpected := TFPDataDictionary.Create;
  lComparer := TDDDictionaryComparer.Create;
  try
    BuildDDReference(lExpected, ssPostgreSQL);
    lComparer.AddImportIgnores(ssPostgreSQL);
    lComparer.OnCompareValue := @DoCompareValue;
    lComparer.OnIgnoreItem := @DoIgnoreItem;
    AssertDictionariesEqual('Import of the PostgreSQL fixture', lExpected, FDD, lComparer);
  finally
    lComparer.Free;
    lExpected.Free;
  end;
end;


procedure TTestDDPQImport.TestSourceInfo;

begin
  CheckPostgreSQL;
  Import([ioTables, ioFields]);
  AssertEquals('Source dialect', 'PostgreSQL', FDD.SourceDialect);
  AssertTrue('Source version is a number: ' + FDD.SourceVersion,
    (FDD.SourceVersion <> '') and (FDD.SourceVersion[1] in ['1'..'9']) and (Pos(' ', FDD.SourceVersion) = 0));
  AssertEquals('Engine reports the same version', FDD.SourceVersion, FEngine.ServerVersion);
  AssertEquals('Base class reports the version', FDD.SourceVersion, TFPDDEngine(FEngine).ServerVersion);
end;


procedure TTestDDPQImport.TestSchemaNames;

begin
  CheckPostgreSQL;
  Import;
  AssertEquals('Second schema', 'dd_extra', FDD.Tables.TableByName('dd_audit_log').SchemaName);
  AssertEquals('Public table', 'public', FDD.Tables.TableByName('dd_customer').SchemaName);
  AssertEquals('View', 'public', FDD.Views.ViewByName('dd_v_order_total').SchemaName);
  AssertEquals('Procedure', 'public', FDD.Procedures.ProcedureByName('dd_p_add_line').SchemaName);
  AssertEquals('Sequence', 'public', FDD.Sequences.SequenceByName('dd_seq_ticket').SchemaName);
  AssertEquals('Domain', 'public', FDD.Domains.DomainByName('dd_d_code').SchemaName);
  AssertEquals('User type', 'public', FDD.UserTypes.UserTypeByName('dd_t_status').SchemaName);
  AssertNull('The public schema is not imported', FDD.Schemas.FindSchema('public'));
  AssertNotNull('Second schema is imported', FDD.Schemas.FindSchema('dd_extra'));
end;


procedure TTestDDPQImport.TestDefaultSchemaOnly;

begin
  CheckPostgreSQL;
  FEngine.DefaultSchemaOnly := True;
  Import;
  AssertNotNull('Table in the current schema', FDD.Tables.FindTable('dd_customer'));
  AssertNull('Table in the second schema', FDD.Tables.FindTable('dd_audit_log'));
  AssertNotNull('View in the current schema', FDD.Views.FindView('dd_v_order_total'));
  AssertNull('Second schema', FDD.Schemas.FindSchema('dd_extra'));
end;


procedure TTestDDPQImport.TestFields;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  CheckPostgreSQL;
  Import;
  lTable := FDD.Tables.TableByName('dd_customer');
  lField := lTable.Fields.FieldByName('name');
  AssertEquals('Collation', 'C', lField.Collation);
  AssertEquals('Comment', 'Customer display name', lField.Comment);
  AssertEquals('Native type', 'character varying(100)', lField.DBTypeName);
  AssertEquals('Size', 100, lField.Size);
  AssertTrue('Required', lField.Required);
  lField := lTable.Fields.FieldByName('id');
  AssertTrue('Identity by default', lField.IdentityKind = ikByDefault);
  AssertEquals('Identity start', 1, lField.IdentityStart);
  AssertEquals('Identity has no default', '', lField.DBDefault);
  lField := lTable.Fields.FieldByName('code');
  AssertEquals('Domain', 'dd_d_code', lField.DomainName);
  AssertTrue('Domain base type', lField.FieldType = ftString);
  AssertEquals('Domain base size', 10, lField.Size);
  AssertEquals('Domain native type', 'dd_d_code', lField.DBTypeName);
  AssertEquals('Time zone type', 'timestamp with time zone', lTable.Fields.FieldByName('updated_at').DBTypeName);
  AssertEquals('Boolean default', 'true', lTable.Fields.FieldByName('is_active').DBDefault);
  lField := FDD.Tables.TableByName('dd_audit_log').Fields.FieldByName('id');
  AssertTrue('Identity always', lField.IdentityKind = ikAlways);
  AssertEquals('Identity start', 1000, lField.IdentityStart);
  AssertEquals('Identity increment', 5, lField.IdentityIncrement);
  lField := FDD.Tables.TableByName('dd_product').Fields.FieldByName('price_incl');
  AssertEquals('Computed expression', 'price * 1.21', lField.ComputedExpression);
  AssertTrue('Stored', lField.ComputedStored);
  AssertTrue('BCD type', lField.FieldType = ftBCD);
  AssertEquals('Scale', 4, lField.Size);
  AssertEquals('Precision', 16, lField.Precision);
  lField := FDD.Tables.TableByName('dd_order').Fields.FieldByName('status');
  AssertEquals('Enum native type', 'dd_t_status', lField.DBTypeName);
  AssertEquals('Literal cast to the column type is removed', '''new''', lField.DBDefault);
  AssertTrue('Real', FDD.Tables.TableByName('dd_product').Fields.FieldByName('weight_ratio').FieldType = ftSingle);
end;


procedure TTestDDPQImport.TestIndexes;

var
  lIndexes: TDDIndexDefs;
  lIndex: TDDIndexDef;

begin
  CheckPostgreSQL;
  Import;
  lIndexes := FDD.Tables.TableByName('dd_order').Indexes;
  lIndex := lIndexes.IndexByName('pk_dd_order');
  AssertTrue('Primary key', lIndex.Options = [ixPrimary, ixUnique]);
  AssertEquals('Primary key constraint', 'pk_dd_order', lIndex.ConstraintName);
  AssertEquals('Primary key fields', 'order_year;order_no', lIndex.Fields);
  AssertEquals('Table primary key name', 'pk_dd_order', FDD.Tables.TableByName('dd_order').PrimaryKeyConstraintName);
  lIndex := lIndexes.IndexByName('ix_dd_order_date_desc');
  AssertTrue('Descending', lIndex.Options = [ixDescending]);
  AssertEquals('Descending fields', 'order_date', lIndex.DescFields);
  AssertEquals('Default method is left empty', '', lIndex.IndexMethod);
  lIndex := lIndexes.IndexByName('ix_dd_order_open');
  AssertEquals('Partial', 'status <> ''cancelled''::dd_t_status', lIndex.WhereClause);
  AssertTrue('Source', Pos('CREATE INDEX ix_dd_order_open', lIndex.Source) = 1);
  lIndexes := FDD.Tables.TableByName('dd_customer').Indexes;
  lIndex := lIndexes.IndexByName('ix_dd_customer_email_lower');
  AssertTrue('Expression', lIndex.Options = [ixExpression]);
  AssertEquals('Expression text', 'lower(email::text)', lIndex.Expression);
  AssertEquals('No fields', '', lIndex.Fields);
  AssertEquals('Unique constraint index', 'uq_dd_customer_code', lIndexes.IndexByName('uq_dd_customer_code').ConstraintName);
  lIndexes := FDD.Tables.TableByName('dd_product').Indexes;
  AssertEquals('Hash', 'hash', lIndexes.IndexByName('ix_dd_product_legacy_hash').IndexMethod);
  AssertTrue('Unique index', lIndexes.IndexByName('ux_dd_product_description').Options = [ixUnique]);
  AssertEquals('Unique index without constraint', '', lIndexes.IndexByName('ux_dd_product_description').ConstraintName);
end;


procedure TTestDDPQImport.TestForeignKeys;

var
  lKey: TDDForeignKeyDef;

begin
  CheckPostgreSQL;
  Import;
  lKey := FDD.Tables.TableByName('dd_order_line').ForeignKeys.ForeignKeyByName('fk_dd_order_line_order');
  AssertEquals('Key fields', 'order_year;order_no', lKey.KeyFields);
  AssertEquals('Referenced table', 'dd_order', lKey.ReferencesTable);
  AssertEquals('Referenced fields', 'order_year;order_no', lKey.ReferencedFields);
  AssertTrue('On delete', lKey.OnDelete = faCascade);
  AssertTrue('On update', lKey.OnUpdate = faCascade);
  AssertTrue('Not deferrable', lKey.Deferrable = dfNotDeferrable);
  AssertEquals('Simple match is the default', '', lKey.MatchType);
  lKey := FDD.Tables.TableByName('dd_order_line').ForeignKeys.ForeignKeyByName('fk_dd_order_line_product');
  AssertTrue('Set null', lKey.OnDelete = faSetNull);
  lKey := FDD.Tables.TableByName('dd_order').ForeignKeys.ForeignKeyByName('fk_dd_order_customer');
  AssertTrue('No action', lKey.OnDelete = faNoAction);
end;


procedure TTestDDPQImport.TestConstraints;

var
  lTable: TDDTableDef;

begin
  CheckPostgreSQL;
  Import;
  lTable := FDD.Tables.TableByName('dd_order_line');
  AssertEquals('Check count', 2, lTable.CheckConstraints.Count);
  AssertEquals('Check expression', 'quantity > 0', lTable.CheckConstraints.CheckConstraintByName('ck_dd_order_line_quantity').Expression);
  lTable := FDD.Tables.TableByName('dd_customer');
  AssertEquals('Unique count', 1, lTable.UniqueConstraints.Count);
  AssertEquals('Unique fields', 'code', lTable.UniqueConstraints.UniqueConstraintByName('uq_dd_customer_code').Fields);
  AssertEquals('No check on the customer table', 0, lTable.CheckConstraints.Count);
end;


procedure TTestDDPQImport.TestSequences;

var
  lSeq: TDDSequenceDef;

begin
  CheckPostgreSQL;
  Import;
  AssertEquals('Identity sequences are not imported', 2, FDD.Sequences.Count);
  lSeq := FDD.Sequences.SequenceByName('dd_seq_ticket');
  AssertEquals('Start', 1, lSeq.StartValue);
  AssertEquals('Increment', 1, lSeq.Increment);
  AssertEquals('Default minimum', 0, lSeq.MinValue);
  AssertEquals('Maximum', 999999, lSeq.MaxValue);
  AssertEquals('Cache', 5, lSeq.CacheSize);
  AssertTrue('Cycle', lSeq.Cycle);
  lSeq := FDD.Sequences.SequenceByName('dd_seq_invoice');
  AssertEquals('Start', 1000, lSeq.StartValue);
  AssertEquals('Increment', 10, lSeq.Increment);
  AssertEquals('Default maximum', 0, lSeq.MaxValue);
  AssertEquals('Default cache', 0, lSeq.CacheSize);
  AssertEquals('Not owned', '', lSeq.OwnedByTable);
end;


procedure TTestDDPQImport.TestDomains;

var
  lDomain: TDDDomainDef;

begin
  CheckPostgreSQL;
  Import;
  AssertEquals('Domain count', 3, FDD.Domains.Count);
  lDomain := FDD.Domains.DomainByName('dd_d_amount');
  AssertTrue('Type', lDomain.FieldType = ftBCD);
  AssertEquals('Scale', 2, lDomain.Size);
  AssertEquals('Precision', 15, lDomain.Precision);
  AssertEquals('Default', '0', lDomain.DefaultExpression);
  AssertEquals('Check', 'VALUE >= (0)::numeric', lDomain.CheckConstraint);
  AssertEquals('Native type', 'numeric(15,2)', lDomain.DBTypeName);
  AssertFalse('Nullable', lDomain.Required);
  AssertTrue('Not null', FDD.Domains.DomainByName('dd_d_code').Required);
end;


procedure TTestDDPQImport.TestUserTypes;

var
  lType: TDDUserTypeDef;

begin
  CheckPostgreSQL;
  Import;
  AssertEquals('User type count', 1, FDD.UserTypes.Count);
  lType := FDD.UserTypes.UserTypeByName('dd_t_status');
  AssertTrue('Enum', lType.Kind = utEnum);
  AssertEquals('Values in order', 'new,paid,shipped,cancelled', lType.Values.CommaText);
end;


procedure TTestDDPQImport.TestViews;

var
  lView: TDDViewDef;

begin
  CheckPostgreSQL;
  Import;
  lView := FDD.Views.ViewByName('dd_v_order_total');
  AssertEquals('Column names', 'order_year;order_no;customer_id;line_total', lView.ColumnNames);
  AssertTrue('Source', Pos('SELECT', TrimLeft(lView.Source)) = 1);
  AssertTrue('No terminator', lView.Source[Length(lView.Source)] <> ';');
  AssertEquals('Result columns', 4, lView.Fields.Count);
  AssertTrue('Result column type', lView.Fields.FieldByName('order_no').FieldType = ftInteger);
  AssertFalse('Not materialized', lView.Materialized);
  AssertEquals('Source dialect', 'PostgreSQL', lView.SourceDialect);
  AssertEquals('Comment', 'Order totals per customer', FDD.Views.ViewByName('dd_v_customer_total').Comment);
end;


procedure TTestDDPQImport.TestRoutines;

var
  lProc: TDDProcedureDef;

begin
  CheckPostgreSQL;
  Import;
  AssertEquals('Routine count', 4, FDD.Procedures.Count);
  lProc := FDD.Procedures.ProcedureByName('dd_p_add_line');
  AssertTrue('Procedure', lProc.Kind = pkProcedure);
  AssertEquals('Parameters', 4, lProc.Params.Count);
  AssertEquals('Parameter name', 'a_product_code', lProc.Params[2].ParamName);
  AssertTrue('Parameter type', lProc.Params[2].FieldType = ftFixedChar);
  AssertEquals('Parameter native type', 'character', lProc.Params[2].DBTypeName);
  AssertTrue('Parameter direction', lProc.Params[2].Direction = pdIn);
  AssertEquals('Language', 'plpgsql', lProc.Language);
  AssertTrue('Body', Pos('INSERT INTO dd_order_line', lProc.Body) > 0);
  AssertEquals('No return type', '', lProc.ReturnType);
  lProc := FDD.Procedures.ProcedureByName('dd_f_order_total');
  AssertTrue('Function', lProc.Kind = pkFunction);
  AssertEquals('Return type', 'numeric', lProc.ReturnType);
  AssertTrue('Return field type', lProc.ReturnFieldType = ftBCD);
  AssertFalse('Stable is not deterministic', lProc.Deterministic);
  AssertEquals('Source dialect', 'PostgreSQL', lProc.SourceDialect);
  AssertEquals('Trigger function', 'trigger', FDD.Procedures.ProcedureByName('dd_tf_product_stock').ReturnType);
end;


procedure TTestDDPQImport.TestTriggers;

var
  lTrigger: TDDTriggerDef;

begin
  CheckPostgreSQL;
  Import;
  AssertEquals('Trigger count', 2, FDD.Triggers.Count);
  lTrigger := FDD.Triggers.FindTrigger('dd_tr_order_line_audit', 'dd_order_line');
  AssertNotNull('Audit trigger', lTrigger);
  AssertTrue('After', lTrigger.Timing = trAfter);
  AssertTrue('Events', lTrigger.Events = [teInsert, teUpdate, teDelete]);
  AssertTrue('Row level', lTrigger.ForEachRow);
  AssertTrue('Active', lTrigger.Active);
  AssertEquals('Body executes the trigger function', 'EXECUTE FUNCTION dd_tf_order_line_audit()', lTrigger.Body);
  lTrigger := FDD.Triggers.FindTrigger('dd_tr_product_stock', 'dd_product');
  AssertTrue('Before', lTrigger.Timing = trBefore);
  AssertTrue('Update', lTrigger.Events = [teUpdate]);
  AssertEquals('No condition', '', lTrigger.WhenClause);
  AssertEquals('Table trigger list', 1, FDD.Tables.TableByName('dd_product').Triggers.Count);
end;


procedure TTestDDPQImport.TestRolesAndGrants;

var
  lGrant: TDDGrantDef;

begin
  CheckPostgreSQL;
  Import;
  AssertEquals('Roles', 1, FDD.Roles.Count);
  AssertEquals('Role', 'dd_r_reader', FDD.Roles[0].RoleName);
  AssertEquals('Grants', 4, FDD.Grants.Count);
  lGrant := FDD.Grants.FindGrant(otTable, 'dd_customer', 'dd_r_reader');
  AssertNotNull('Table grant', lGrant);
  AssertTrue('Select', lGrant.Privileges = [gpSelect]);
  AssertFalse('No grant option', lGrant.WithGrantOption);
  AssertNotNull('View grant', FDD.Grants.FindGrant(otViewDef, 'dd_v_customer_total', 'dd_r_reader'));
  AssertNotNull('Routine grant', FDD.Grants.FindGrant(otProcedureDef, 'dd_p_add_line', 'dd_r_reader'));
  lGrant := FDD.Grants.FindGrant(otSchemaDef, 'dd_extra', 'dd_r_reader');
  AssertNotNull('Schema grant', lGrant);
  AssertTrue('Usage', lGrant.Privileges = [gpUsage]);
end;


procedure TTestDDPQImport.TestComments;

begin
  CheckPostgreSQL;
  Import;
  AssertEquals('Table comment', 'Customers', FDD.Tables.TableByName('dd_customer').Comment);
  Import(DefaultImportOptions - [ioComments]);
  AssertEquals('Comments not imported', '', FDD.Tables.TableByName('dd_customer').Comment);
  AssertEquals('Field comment not imported', '', FDD.Tables.TableByName('dd_customer').Fields.FieldByName('name').Comment);
end;


procedure TTestDDPQImport.TestSystemObjects;

var
  lList: TStringList;

begin
  CheckPostgreSQL;
  lList := TStringList.Create;
  try
    FEngine.GetTableList(lList);
    AssertTrue('Fixture table', lList.IndexOf('dd_customer') >= 0);
    AssertTrue('Second schema table', lList.IndexOf('dd_audit_log') >= 0);
    AssertEquals('No catalog table', -1, lList.IndexOf('pg_class'));
    FEngine.ImportOptions := FEngine.ImportOptions + [ioSystemObjects];
    FEngine.GetTableList(lList);
    AssertTrue('Catalog table with system objects', lList.IndexOf('pg_class') >= 0);
    FEngine.GetSchemaList(lList);
    AssertTrue('Public schema with system objects', lList.IndexOf('public') >= 0);
    FEngine.ImportOptions := FEngine.ImportOptions - [ioSystemObjects];
    FEngine.GetSchemaList(lList);
    AssertEquals('No public schema', -1, lList.IndexOf('public'));
    AssertEquals('No catalog schema', -1, lList.IndexOf('pg_catalog'));
  finally
    lList.Free;
  end;
end;


procedure TTestDDPQImport.TestSerialColumn;

var
  lField: TDDFieldDef;
  lSeq: TDDSequenceDef;

begin
  CheckPostgreSQL;
  CreateExtra('CREATE TABLE dd_pq_serial (id serial NOT NULL, big bigserial, name text)', 'DROP TABLE dd_pq_serial');
  CreateExtra('INSERT INTO dd_pq_serial (name) VALUES (''x'')', 'SELECT 1');
  Import;
  lField := FDD.Tables.TableByName('dd_pq_serial').Fields.FieldByName('id');
  AssertTrue('Serial is a sequence default', lField.IdentityKind = ikSequenceTrigger);
  AssertEquals('Sequence name', 'dd_pq_serial_id_seq', lField.SequenceName);
  AssertEquals('Default kept', 'nextval(''dd_pq_serial_id_seq''::regclass)', lField.DBDefault);
  AssertTrue('Big serial type', FDD.Tables.TableByName('dd_pq_serial').Fields.FieldByName('big').FieldType = ftLargeint);
  lSeq := FDD.Sequences.SequenceByName('dd_pq_serial_id_seq');
  AssertEquals('Owner table', 'dd_pq_serial', lSeq.OwnedByTable);
  AssertEquals('Owner field', 'id', lSeq.OwnedByField);
  AssertEquals('Integer sequence maximum is the default', 0, lSeq.MaxValue);
  AssertEquals('Current value after one insert', 1, lSeq.CurrentValue);
  AssertEquals('Unused sequence has no current value', 0, FDD.Sequences.SequenceByName('dd_seq_invoice').CurrentValue);
end;


procedure TTestDDPQImport.TestMaterializedView;

var
  lView: TDDViewDef;

begin
  CheckPostgreSQL;
  CreateExtra('CREATE MATERIALIZED VIEW dd_pq_mv AS SELECT product_code, price FROM dd_product',
    'DROP MATERIALIZED VIEW dd_pq_mv');
  CreateExtra('CREATE VIEW dd_pq_cheap AS SELECT * FROM dd_product WHERE price < 10 WITH LOCAL CHECK OPTION',
    'DROP VIEW dd_pq_cheap');
  CreateExtra('COMMENT ON MATERIALIZED VIEW dd_pq_mv IS ''Snapshot''', 'SELECT 1');
  Import;
  lView := FDD.Views.ViewByName('dd_pq_mv');
  AssertTrue('Materialized', lView.Materialized);
  AssertEquals('Columns', 'product_code;price', lView.ColumnNames);
  AssertEquals('Comment', 'Snapshot', lView.Comment);
  AssertTrue('Local check option', FDD.Views.ViewByName('dd_pq_cheap').CheckOption = vcLocal);
end;


procedure TTestDDPQImport.TestOverloadedFunctions;

var
  lIndex, lCount: Integer;

begin
  CheckPostgreSQL;
  CreateExtra('CREATE FUNCTION dd_pq_twice(a integer) RETURNS integer LANGUAGE sql IMMUTABLE AS $$ SELECT a * 2 $$',
    'DROP FUNCTION dd_pq_twice(integer)');
  CreateExtra('CREATE FUNCTION dd_pq_twice(a text) RETURNS text LANGUAGE sql AS $$ SELECT a || a $$',
    'DROP FUNCTION dd_pq_twice(text)');
  Import;
  lCount := 0;
  for lIndex := 0 to FDD.Procedures.Count - 1 do
    if FDD.Procedures[lIndex].ProcedureName = 'dd_pq_twice' then
      begin
      Inc(lCount);
      if FDD.Procedures[lIndex].ReturnType = 'integer' then
        AssertTrue('Immutable is deterministic', FDD.Procedures[lIndex].Deterministic);
      end;
  AssertEquals('Both overloads', 2, lCount);
end;


procedure TTestDDPQImport.TestFunctionParams;

var
  lProc: TDDProcedureDef;

begin
  CheckPostgreSQL;
  CreateExtra('CREATE FUNCTION dd_pq_params(a integer, INOUT b text, OUT c numeric, d integer DEFAULT 42, '
    + 'e text DEFAULT ''x,y'') LANGUAGE plpgsql AS $$ BEGIN c := a; END $$',
    'DROP FUNCTION dd_pq_params(integer, text, integer, text)');
  CreateExtra('CREATE FUNCTION dd_pq_table(a integer) RETURNS TABLE (x integer, y text) LANGUAGE sql '
    + 'AS $$ SELECT a, ''z'' $$', 'DROP FUNCTION dd_pq_table(integer)');
  Import;
  lProc := FDD.Procedures.ProcedureByName('dd_pq_params');
  AssertEquals('Parameters', 5, lProc.Params.Count);
  AssertTrue('In', lProc.Params[0].Direction = pdIn);
  AssertTrue('In out', lProc.Params[1].Direction = pdInOut);
  AssertTrue('Out', lProc.Params[2].Direction = pdOut);
  AssertEquals('Default', '42', lProc.Params[3].DefaultValue);
  AssertEquals('Default with a comma', '''x,y''::text', lProc.Params[4].DefaultValue);
  AssertEquals('No default', '', lProc.Params[0].DefaultValue);
  AssertEquals('Return type of out parameters', 'record', lProc.ReturnType);
  lProc := FDD.Procedures.ProcedureByName('dd_pq_table');
  AssertEquals('Table columns are not parameters', 1, lProc.Params.Count);
  AssertEquals('Table return type', 'TABLE(x integer, y text)', lProc.ReturnType);
end;


procedure TTestDDPQImport.TestCompositeType;

var
  lType: TDDUserTypeDef;

begin
  CheckPostgreSQL;
  CreateExtra('CREATE TYPE dd_pq_pair AS (a integer, b varchar(10))', 'DROP TYPE dd_pq_pair');
  CreateExtra('COMMENT ON TYPE dd_pq_pair IS ''Pair''', 'SELECT 1');
  Import;
  lType := FDD.UserTypes.UserTypeByName('dd_pq_pair');
  AssertTrue('Composite', lType.Kind = utComposite);
  AssertEquals('Fields', 2, lType.Fields.Count);
  AssertEquals('Field size', 10, lType.Fields.FieldByName('b').Size);
  AssertEquals('Comment', 'Pair', lType.Comment);
  AssertNull('Table row types are not user types', FDD.UserTypes.FindUserType('dd_customer'));
end;


procedure TTestDDPQImport.TestForeignKeyOptions;

var
  lKey: TDDForeignKeyDef;

begin
  CheckPostgreSQL;
  CreateExtra('CREATE TABLE dd_extra.dd_pq_ref (a integer NOT NULL, b integer NOT NULL, '
    + 'CONSTRAINT pk_dd_pq_ref PRIMARY KEY (a, b))', 'DROP TABLE dd_extra.dd_pq_ref');
  CreateExtra('CREATE TABLE dd_pq_child (id integer, a integer DEFAULT 0, b integer, CONSTRAINT fk_dd_pq_child FOREIGN KEY (a, b) '
    + 'REFERENCES dd_extra.dd_pq_ref (a, b) MATCH FULL ON DELETE RESTRICT ON UPDATE SET DEFAULT '
    + 'DEFERRABLE INITIALLY DEFERRED)', 'DROP TABLE dd_pq_child');
  CreateExtra('COMMENT ON CONSTRAINT fk_dd_pq_child ON dd_pq_child IS ''Ref''', 'SELECT 1');
  Import;
  lKey := FDD.Tables.TableByName('dd_pq_child').ForeignKeys.ForeignKeyByName('fk_dd_pq_child');
  AssertEquals('Referenced table in another schema', 'dd_extra.dd_pq_ref', lKey.ReferencesTable);
  AssertEquals('Match', 'FULL', lKey.MatchType);
  AssertTrue('Restrict', lKey.OnDelete = faRestrict);
  AssertTrue('Set default', lKey.OnUpdate = faSetDefault);
  AssertTrue('Deferred', lKey.Deferrable = dfInitiallyDeferred);
  AssertEquals('Comment', 'Ref', lKey.Comment);
  AssertEquals('Table in the second schema', 'dd_extra', FDD.Tables.TableByName('dd_pq_ref').SchemaName);
end;


procedure TTestDDPQImport.TestIncludedIndexColumns;

var
  lIndex: TDDIndexDef;

begin
  CheckPostgreSQL;
  CreateExtra('CREATE INDEX dd_pq_ix_incl ON dd_customer (name) INCLUDE (email, code) WHERE is_active',
    'DROP INDEX dd_pq_ix_incl');
  Import;
  lIndex := FDD.Tables.TableByName('dd_customer').Indexes.IndexByName('dd_pq_ix_incl');
  AssertEquals('Key fields only', 'name', lIndex.Fields);
  AssertEquals('Included fields', 'email;code', lIndex.IncludedFields);
  AssertEquals('Plain index has no included fields', '',
    FDD.Tables.TableByName('dd_customer').Indexes.IndexByName('ix_dd_customer_name').IncludedFields);
end;


procedure TTestDDPQImport.TestRoutineCharacteristics;

var
  lProc: TDDProcedureDef;

begin
  CheckPostgreSQL;
  CreateExtra('CREATE FUNCTION dd_pq_f_secure (a integer) RETURNS integer LANGUAGE sql IMMUTABLE SECURITY DEFINER'
    + ' AS ''SELECT a + 1''', 'DROP FUNCTION dd_pq_f_secure(integer)');
  Import;
  lProc := FDD.Procedures.ProcedureByName('dd_pq_f_secure');
  AssertTrue('Security definer', lProc.SQLSecurity = sqsDefiner);
  AssertTrue('Immutable', lProc.Volatility = volImmutable);
  AssertTrue('Immutable is deterministic', lProc.Deterministic);
  lProc := FDD.Procedures.ProcedureByName('dd_f_order_total');
  AssertTrue('Stable', lProc.Volatility = volStable);
  AssertTrue('Invoker is the default', lProc.SQLSecurity = sqsDefault);
  AssertTrue('Volatile is the default', FDD.Procedures.ProcedureByName('dd_tf_product_stock').Volatility = volDefault);
end;


procedure TTestDDPQImport.TestSequenceDataType;

begin
  CheckPostgreSQL;
  CreateExtra('CREATE SEQUENCE dd_pq_seq_small AS smallint', 'DROP SEQUENCE dd_pq_seq_small');
  Import;
  AssertTrue('Smallint sequence', FDD.Sequences.SequenceByName('dd_pq_seq_small').DataType = ftSmallint);
  AssertTrue('Integer sequence', FDD.Sequences.SequenceByName('dd_seq_ticket').DataType = ftInteger);
  AssertTrue('Bigint is the default', FDD.Sequences.SequenceByName('dd_seq_invoice').DataType = ftUnknown);
end;


procedure TTestDDPQImport.TestTriggerOptions;

var
  lTrigger: TDDTriggerDef;

begin
  CheckPostgreSQL;
  CreateExtra('CREATE TRIGGER dd_pq_tr_price BEFORE UPDATE OF price, stock ON dd_product FOR EACH ROW '
    + 'WHEN (NEW.price > OLD.price * 2) EXECUTE FUNCTION dd_tf_product_stock()',
    'DROP TRIGGER dd_pq_tr_price ON dd_product');
  CreateExtra('CREATE TRIGGER dd_pq_tr_trunc AFTER TRUNCATE ON dd_product FOR EACH STATEMENT '
    + 'EXECUTE FUNCTION dd_tf_product_stock()', 'DROP TRIGGER dd_pq_tr_trunc ON dd_product');
  CreateExtra('ALTER TABLE dd_product DISABLE TRIGGER dd_pq_tr_trunc', 'SELECT 1');
  CreateExtra('COMMENT ON TRIGGER dd_pq_tr_trunc ON dd_product IS ''Truncate''', 'SELECT 1');
  Import;
  lTrigger := FDD.Triggers.FindTrigger('dd_pq_tr_price', 'dd_product');
  AssertEquals('Update fields', 'price;stock', lTrigger.UpdateFields);
  AssertEquals('Condition', 'new.price > (old.price * 2::numeric)', LowerCase(lTrigger.WhenClause));
  lTrigger := FDD.Triggers.FindTrigger('dd_pq_tr_trunc', 'dd_product');
  AssertTrue('Truncate', lTrigger.Events = [teTruncate]);
  AssertFalse('Statement level', lTrigger.ForEachRow);
  AssertFalse('Disabled', lTrigger.Active);
  AssertEquals('Comment', 'Truncate', lTrigger.Comment);
end;


procedure TTestDDPQImport.TestColumnGrant;

var
  lIndex: Integer;
  lGrant: TDDGrantDef;

begin
  CheckPostgreSQL;
  CreateExtra('GRANT SELECT (table_name, operation) ON dd_extra.dd_audit_log TO dd_r_reader', 'SELECT 1');
  CreateExtra('GRANT INSERT ON dd_product TO dd_r_reader WITH GRANT OPTION', 'SELECT 1');
  Import;
  lGrant := nil;
  for lIndex := 0 to FDD.Grants.Count - 1 do
    if FDD.Grants[lIndex].ObjectName = 'dd_extra.dd_audit_log' then
      lGrant := FDD.Grants[lIndex];
  AssertNotNull('Column grant', lGrant);
  AssertEquals('Columns', 'table_name;operation', lGrant.FieldNames);
  AssertTrue('Column privilege', lGrant.Privileges = [gpSelect]);
  lGrant := FDD.Grants.FindGrant(otTable, 'dd_product', 'dd_r_reader');
  AssertNotNull('Grant with grant option', lGrant);
  AssertTrue('With grant option', lGrant.WithGrantOption);
end;


procedure TTestDDPQImport.TestUpdateExisting;

begin
  CheckPostgreSQL;
  Import;
  FDD.Tables.TableByName('dd_customer').Fields.FieldByName('email').Size := 1;
  FDD.Procedures.AddProcedure('dd_f_order_total', True);
  FEngine.ImportDatadict(FDD, DefaultImportOptions, True);
  AssertEquals('Field updated', 200, FDD.Tables.TableByName('dd_customer').Fields.FieldByName('email').Size);
  AssertEquals('Overloads replaced', 4, FDD.Procedures.Count);
  AssertEquals('Indexes not duplicated', 4, FDD.Tables.TableByName('dd_customer').Indexes.Count);
  AssertEquals('Triggers not duplicated', 2, FDD.Triggers.Count);
end;


procedure TTestDDPQImport.TestRoundTrip;

var
  lScratch: TDDScratchDatabase;
  lBuilder: TDDScriptBuilder;
  lSQLEngine: TFPDDSQLEngine;
  lEngine: TSQLDBPostGreSQLDDEngine;
  lStatements: TStringList;
  lCopy: TFPDataDictionary;
  lComparer: TDDDictionaryComparer;
  lIndex: Integer;

begin
  CheckPostgreSQL;
  Import;
  RemoveForeignObjects(FDD);
  lStatements := TStringList.Create;
  lCopy := TFPDataDictionary.Create;
  lComparer := TDDDictionaryComparer.Create;
  lScratch := TDDScratchDatabase.Create(Connector.Connection, ssPostgreSQL, 'dd_pq_roundtrip');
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
    lEngine := TSQLDBPostGreSQLDDEngine.Create(nil);
    try
      lEngine.AttachConnection(lScratch.Connection, lScratch.Transaction);
      lEngine.ImportDatadict(lCopy, DefaultImportOptions, False);
    finally
      lEngine.Free;
    end;
    if lScratch.Transaction.Active then
      lScratch.Transaction.Commit;
    lCopy.DataDictionaryName := FDD.DataDictionaryName;
    AssertDictionariesEqual('Round trip through the PostgreSQL script', FDD, lCopy, lComparer);
  finally
    lScratch.Free;
    lComparer.Free;
    lCopy.Free;
    lStatements.Free;
  end;
end;


initialization
  RegisterTest('DataDict', TTestDDPQSQL);
  if UpperCase(dbconnectorname) = 'SQL' then
    RegisterTest('DataDict', TTestDDPQImport);
end.
