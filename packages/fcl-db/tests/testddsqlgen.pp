{
    Data dictionary SQL generation tests: golden ANSI statements, quoting,
    identity, enum types, schemas, and schema-qualified lookups.
    See the file COPYING.FPC, included in this distribution, for details about the copyright.
 **********************************************************************}
unit testddsqlgen;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, IniFiles, db, fpcunit, testregistry, fpdatadict;

type

  { TTestEnumSQLEngine }

  // ANSI engine with native enum types.
  TTestEnumSQLEngine = class(TFPDDSQLEngine)
  protected
    function GetSupportsEnumTypes : Boolean; override;
  end;

  { TTestPlainSQLEngine }

  // ANSI engine without domains, enum types or schemas.
  TTestPlainSQLEngine = class(TFPDDSQLEngine)
  protected
    function GetSupportsDomains : Boolean; override;
    function GetSupportsSchemas : Boolean; override;
  end;

  { TTestNoCheckSQLEngine }

  // ANSI engine that generates nothing for check constraints and foreign keys.
  TTestNoCheckSQLEngine = class(TFPDDSQLEngine)
  public
    function CreateCheckConstraintSQL(ACheck : TDDCheckConstraintDef) : String; override;
    function CreateForeignKeySQL(ForeignKey : TDDForeignKeyDef) : String; override;
  end;

  { TTestDDSQLGen }

  TTestDDSQLGen = class(TTestCase)
  private
    FDD : TFPDataDictionary;
    FEngine : TFPDDSQLEngine;
    function AddTable(const AName : String; const ASchema : String = '') : TDDTableDef;
    function AddField(ATable : TDDTableDef; const AName : String; AType : TFieldType; ASize : Integer = 0;
      APrecision : Integer = 0; ARequired : Boolean = False) : TDDFieldDef;
    function AddStatusType : TDDUserTypeDef;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestQuoting;
    procedure TestQualifiedNames;
    procedure TestCreateTable;
    procedure TestCreateTableSchema;
    procedure TestCreateTableReserved;
    procedure TestCreateTemporaryTable;
    procedure TestCreateTableSQLStrings;
    procedure TestSQLStringsSkipEmpty;
    procedure TestFieldTypes;
    procedure TestNoIfNotExists;
    procedure TestIdentity;
    procedure TestIdentityUnsupported;
    procedure TestComputed;
    procedure TestCollationCharset;
    procedure TestDefaultAndCheck;
    procedure TestDomainField;
    procedure TestNativeTypeSameDialect;
    procedure TestNativeTypeOtherDialect;
    procedure TestEnumAsDomain;
    procedure TestEnumNative;
    procedure TestEnumAsCheck;
    procedure TestCreateIndex;
    procedure TestCreateIndexDescending;
    procedure TestCreateIndexExpression;
    procedure TestCreateIndexWhere;
    procedure TestCreateIndexesSkipConstraints;
    procedure TestForeignKey;
    procedure TestForeignKeyActions;
    procedure TestForeignKeyDeferrable;
    procedure TestForeignKeySchema;
    procedure TestSequence;
    procedure TestDomain;
    procedure TestDomainSameDialect;
    procedure TestCheckConstraint;
    procedure TestUniqueConstraint;
    procedure TestView;
    procedure TestTrigger;
    procedure TestDatabaseTrigger;
    procedure TestProcedure;
    procedure TestFunction;
    procedure TestException;
    procedure TestSchemaAndRole;
    procedure TestUserTypeComposite;
    procedure TestUserTypeAlias;
    procedure TestComment;
    procedure TestGrant;
    procedure TestRevoke;
    procedure TestDrops;
    procedure TestAlterTable;
    procedure TestSetSequenceValue;
    procedure TestNoSchemaSupport;
    procedure TestSelectInsertQuoted;
  end;

  { TTestDDSchemaLookup }

  TTestDDSchemaLookup = class(TTestCase)
  private
    FDD : TFPDataDictionary;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestTables;
    procedure TestTableByNameAmbiguous;
    procedure TestAddQualifiedTable;
    procedure TestViews;
    procedure TestProcedures;
    procedure TestSequences;
    procedure TestDomains;
    procedure TestUserTypes;
    procedure TestFieldDomainQualified;
    procedure TestIniSectionNames;
    procedure TestIniRoundTrip;
  end;

implementation

{ TTestEnumSQLEngine }

function TTestEnumSQLEngine.GetSupportsEnumTypes: Boolean;

begin
  Result:=True;
end;


{ TTestPlainSQLEngine }

function TTestPlainSQLEngine.GetSupportsDomains: Boolean;

begin
  Result:=False;
end;


function TTestPlainSQLEngine.GetSupportsSchemas: Boolean;

begin
  Result:=False;
end;


function TTestNoCheckSQLEngine.CreateCheckConstraintSQL(ACheck: TDDCheckConstraintDef): String;

begin
  Result:='';
end;


function TTestNoCheckSQLEngine.CreateForeignKeySQL(ForeignKey: TDDForeignKeyDef): String;

begin
  Result:='';
end;


{ TTestDDSQLGen }

procedure TTestDDSQLGen.SetUp;

begin
  FDD:=TFPDataDictionary.Create;
  FEngine:=TFPDDSQLEngine.Create;
end;


procedure TTestDDSQLGen.TearDown;

begin
  FreeAndNil(FEngine);
  FreeAndNil(FDD);
end;


function TTestDDSQLGen.AddTable(const AName: String; const ASchema: String): TDDTableDef;

begin
  Result:=FDD.Tables.AddTable(AName);
  Result.SchemaName:=ASchema;
end;


function TTestDDSQLGen.AddField(ATable: TDDTableDef; const AName: String; AType: TFieldType; ASize: Integer;
  APrecision: Integer; ARequired: Boolean): TDDFieldDef;

begin
  Result:=ATable.AddField(AName);
  Result.FieldType:=AType;
  Result.Size:=ASize;
  Result.Precision:=APrecision;
  Result.Required:=ARequired;
end;


function TTestDDSQLGen.AddStatusType: TDDUserTypeDef;

begin
  Result:=FDD.UserTypes.AddUserType('dd_t_status');
  Result.Kind:=utEnum;
  Result.Values.Add('new');
  Result.Values.Add('paid');
  Result.Values.Add('shipped');
  Result.Values.Add('cancelled');
end;


procedure TTestDDSQLGen.TestQuoting;

begin
  AssertEquals('Plain identifier','dd_customer',FEngine.IdentifierString('dd_customer'));
  AssertEquals('Reserved word','"user"',FEngine.IdentifierString('user'));
  AssertEquals('Reserved word in other case','"Order"',FEngine.IdentifierString('Order'));
  AssertEquals('Special character','"my col"',FEngine.IdentifierString('my col'));
  AssertEquals('Embedded quote','"a""b"',FEngine.IdentifierString('a"b'));
  FEngine.Options:=FEngine.Options+[eoQuoteFieldNames];
  AssertEquals('Always quoted with eoQuoteFieldNames','"dd_customer"',FEngine.IdentifierString('dd_customer'));
end;


procedure TTestDDSQLGen.TestQualifiedNames;

begin
  AssertEquals('DROP TABLE in schema','DROP TABLE sales.customer',FEngine.DropTableSQL(AddTable('customer','sales')));
  AssertEquals('Reserved schema and table','DROP TABLE "user"."order"',FEngine.DropTableSQL(AddTable('order','user')));
  AssertEquals('Without schema','DROP TABLE plain',FEngine.DropTableSQL(AddTable('plain')));
end;


procedure TTestDDSQLGen.TestCreateTable;

var
  lTD : TDDTableDef;

begin
  lTD:=AddTable('T');
  AddField(lTD,'ID',ftInteger,0,0,True);
  AddField(lTD,'NAME',ftString,30);
  with lTD.Indexes.AddIndex('PK_T') do
    begin
    Fields:='ID';
    Options:=[ixPrimary,ixUnique];
    end;
  FEngine.TableDef:=lTD;
  AssertEquals('CREATE TABLE',
    'CREATE TABLE T ('+LineEnding+
    '  ID INT NOT NULL,'+LineEnding+
    '  NAME VARCHAR(30),'+LineEnding+
    '  CONSTRAINT PK_T PRIMARY KEY (ID)'+LineEnding+
    ');'+LineEnding,
    FEngine.CreateTableSQL);
end;


procedure TTestDDSQLGen.TestCreateTableSchema;

var
  lTD : TDDTableDef;

begin
  lTD:=AddTable('dd_order','sales');
  AddField(lTD,'order_year',ftSmallint,0,0,True);
  AddField(lTD,'order_no',ftInteger,0,0,True);
  with lTD.Indexes.AddIndex('pk_dd_order') do
    begin
    Fields:='order_year;order_no';
    Options:=[ixPrimary];
    end;
  FEngine.TableDef:=lTD;
  AssertEquals('CREATE TABLE in schema with composite key',
    'CREATE TABLE sales.dd_order ('+LineEnding+
    '  order_year SMALLINT NOT NULL,'+LineEnding+
    '  order_no INT NOT NULL,'+LineEnding+
    '  CONSTRAINT pk_dd_order PRIMARY KEY (order_year, order_no)'+LineEnding+
    ');'+LineEnding,
    FEngine.CreateTableSQL);
end;


procedure TTestDDSQLGen.TestCreateTableReserved;

var
  lTD : TDDTableDef;

begin
  lTD:=AddTable('select');
  AddField(lTD,'user',ftString,10,0,True);
  AddField(lTD,'my value',ftInteger);
  with lTD.Indexes.AddIndex('primary') do
    begin
    Fields:='user';
    Options:=[ixPrimary];
    end;
  FEngine.TableDef:=lTD;
  AssertEquals('Reserved words quoted in CREATE TABLE',
    'CREATE TABLE "select" ('+LineEnding+
    '  "user" VARCHAR(10) NOT NULL,'+LineEnding+
    '  "my value" INT,'+LineEnding+
    '  CONSTRAINT "primary" PRIMARY KEY ("user")'+LineEnding+
    ');'+LineEnding,
    FEngine.CreateTableSQL);
end;


procedure TTestDDSQLGen.TestCreateTemporaryTable;

var
  lTD : TDDTableDef;

begin
  lTD:=AddTable('tmp');
  lTD.Temporary:=tmpGlobalPreserveRows;
  AddField(lTD,'ID',ftInteger);
  FEngine.TableDef:=lTD;
  AssertEquals('Global temporary table',
    'CREATE GLOBAL TEMPORARY TABLE tmp ('+LineEnding+
    '  ID INT'+LineEnding+
    ') ON COMMIT PRESERVE ROWS;'+LineEnding,
    FEngine.CreateTableSQL);
end;


procedure TTestDDSQLGen.TestSQLStringsSkipEmpty;

var
  lTD : TDDTableDef;
  lSQL : TStringList;
  lEngine : TTestNoCheckSQLEngine;
  lIndex : Integer;

begin
  lTD:=AddTable('T');
  AddField(lTD,'ID',ftInteger,0,0,True);
  lTD.CheckConstraints.AddCheckConstraint('CK_T').Expression:='ID > 0';
  with lTD.ForeignKeys.AddForeignKey('FK_T') do
    begin
    KeyFields:='ID';
    ReferencesTable:='T';
    ReferencedFields:='ID';
    end;
  lEngine:=TTestNoCheckSQLEngine.Create;
  lSQL:=TStringList.Create;
  try
    lEngine.TableDef:=lTD;
    lEngine.CreateTableSQLStrings(lSQL);
    for lIndex:=0 to lSQL.Count-1 do
      AssertTrue('No lone terminator line: '+lSQL.Text,Trim(lSQL[lIndex])<>';');
    AssertTrue('Table is created',Pos('CREATE TABLE',lSQL.Text)>0);
    lSQL.Clear;
    lEngine.CreateForeignKeysSQLStrings(lTD.ForeignKeys,lSQL);
    AssertEquals('Empty foreign keys add no line',0,lSQL.Count);
  finally
    lSQL.Free;
    lEngine.Free;
  end;
end;


procedure TTestDDSQLGen.TestCreateTableSQLStrings;

var
  lTD : TDDTableDef;
  lSQL : TStringList;

begin
  lTD:=AddTable('T');
  AddField(lTD,'ID',ftInteger,0,0,True);
  AddField(lTD,'CODE',ftString,10);
  AddField(lTD,'PARENT',ftInteger);
  with lTD.Indexes.AddIndex('PK_T') do
    begin
    Fields:='ID';
    Options:=[ixPrimary];
    end;
  lTD.Indexes.AddIndex('IX_CODE').Fields:='CODE';
  with lTD.Indexes.AddIndex('UQ_T_INDEX') do
    begin
    Fields:='CODE';
    ConstraintName:='UQ_T';
    end;
  lTD.CheckConstraints.AddCheckConstraint('CK_T').Expression:='ID > 0';
  lTD.UniqueConstraints.AddUniqueConstraint('UQ_T').Fields:='CODE';
  with lTD.ForeignKeys.AddForeignKey('FK_T') do
    begin
    KeyFields:='PARENT';
    ReferencesTable:='T';
    ReferencedFields:='ID';
    end;
  FEngine.TableDef:=lTD;
  lSQL:=TStringList.Create;
  try
    FEngine.CreateTableSQLStrings(lSQL);
    AssertEquals('Line count',10,lSQL.Count);
    AssertEquals('Check constraint after the table','ALTER TABLE T ADD CONSTRAINT CK_T CHECK (ID > 0);',lSQL[6]);
    AssertEquals('Unique constraint','ALTER TABLE T ADD CONSTRAINT UQ_T UNIQUE (CODE);',lSQL[7]);
    AssertEquals('Index, not the constraint index','CREATE INDEX IX_CODE ON T (CODE);',lSQL[8]);
    AssertEquals('Foreign key','ALTER TABLE T ADD CONSTRAINT FK_T FOREIGN KEY (PARENT) REFERENCES T (ID);',lSQL[9]);
  finally
    lSQL.Free;
  end;
end;


procedure TTestDDSQLGen.TestNoIfNotExists;

begin
  AssertFalse('The generic engine has no CREATE TABLE IF NOT EXISTS', FEngine.SupportsIfNotExists);
end;


procedure TTestDDSQLGen.TestFieldTypes;

var
  lTD : TDDTableDef;

  procedure CheckType(const AName : String; AType : TFieldType; ASize, APrecision : Integer; const AExpected : String);
  begin
    AssertEquals(AName,'ALTER TABLE T ADD '+AName+' '+AExpected,
      FEngine.AddFieldSQL(AddField(lTD,AName,AType,ASize,APrecision)));
  end;

begin
  lTD:=AddTable('T');
  CheckType('F_STRING',ftString,40,0,'VARCHAR(40)');
  CheckType('F_FIXED',ftFixedChar,8,0,'CHAR(8)');
  CheckType('F_WIDE',ftWideString,100,0,'VARCHAR(100)');
  CheckType('F_SMALL',ftSmallint,0,0,'SMALLINT');
  CheckType('F_INT',ftInteger,0,0,'INT');
  CheckType('F_WORD',ftWord,0,0,'INT');
  CheckType('F_LARGE',ftLargeint,0,0,'BIGINT');
  CheckType('F_BOOL',ftBoolean,0,0,'BOOLEAN');
  CheckType('F_FLOAT',ftFloat,0,0,'FLOAT');
  CheckType('F_SINGLE',ftSingle,0,0,'REAL');
  CheckType('F_BCD',ftBCD,2,15,'DECIMAL(15,2)');
  CheckType('F_FMTBCD',ftFMTBcd,4,30,'DECIMAL(30,4)');
  CheckType('F_DATE',ftDate,0,0,'DATE');
  CheckType('F_TIME',ftTime,0,0,'TIME');
  CheckType('F_DATETIME',ftDateTime,0,0,'TIMESTAMP');
  CheckType('F_BLOB',ftBlob,0,0,'BLOB');
  CheckType('F_MEMO',ftMemo,0,0,'CLOB');
  CheckType('F_WIDEMEMO',ftWideMemo,0,0,'CLOB');
  CheckType('F_BYTES',ftBytes,16,0,'BINARY(16)');
  CheckType('F_VARBYTES',ftVarBytes,16,0,'VARBINARY(16)');
  CheckType('F_GUID',ftGuid,38,0,'CHAR(38)');
end;


procedure TTestDDSQLGen.TestIdentity;

var
  lTD : TDDTableDef;
  lFD : TDDFieldDef;

begin
  lTD:=AddTable('T');
  lFD:=AddField(lTD,'ID',ftLargeint,0,0,True);
  lFD.IdentityKind:=ikAlways;
  lFD.IdentityStart:=1000;
  lFD.IdentityIncrement:=5;
  AssertEquals('Always identity with options',
    'ALTER TABLE T ADD ID BIGINT GENERATED ALWAYS AS IDENTITY (START WITH 1000 INCREMENT BY 5) NOT NULL',
    FEngine.AddFieldSQL(lFD));
  lFD.IdentityKind:=ikByDefault;
  lFD.IdentityStart:=0;
  lFD.IdentityIncrement:=0;
  lFD.DBDefault:='0';
  AssertEquals('By default identity without options, default left out',
    'ALTER TABLE T ADD ID BIGINT GENERATED BY DEFAULT AS IDENTITY NOT NULL',FEngine.AddFieldSQL(lFD));
  lFD.IdentityKind:=ikSequenceTrigger;
  AssertEquals('Sequence-trigger identity is no column clause',
    'ALTER TABLE T ADD ID BIGINT DEFAULT 0 NOT NULL',FEngine.AddFieldSQL(lFD));
end;


procedure TTestDDSQLGen.TestIdentityUnsupported;

var
  lEngine : TTestPlainSQLEngine;
  lFD : TDDFieldDef;

begin
  lFD:=AddField(AddTable('T'),'ID',ftInteger,0,0,True);
  lFD.IdentityKind:=ikAlways;
  lEngine:=TTestPlainSQLEngine.Create;
  try
    AssertTrue('Plain engine still supports identity',lEngine.SupportsIdentity);
    AssertEquals('Identity of the plain engine','ALTER TABLE T ADD ID INT GENERATED ALWAYS AS IDENTITY NOT NULL',
      lEngine.AddFieldSQL(lFD));
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDSQLGen.TestComputed;

var
  lFD : TDDFieldDef;

begin
  lFD:=AddField(AddTable('dd_product'),'price_incl',ftBCD,4,16);
  lFD.ComputedExpression:='price * 1.21';
  lFD.ComputedStored:=True;
  AssertEquals('Stored computed column',
    'ALTER TABLE dd_product ADD price_incl DECIMAL(16,4) GENERATED ALWAYS AS (price * 1.21) STORED',
    FEngine.AddFieldSQL(lFD));
  lFD.ComputedStored:=False;
  lFD.ComputedExpression:='(price * 1.21)';
  AssertEquals('Virtual computed column, brackets not doubled',
    'ALTER TABLE dd_product ADD price_incl DECIMAL(16,4) GENERATED ALWAYS AS (price * 1.21)',
    FEngine.AddFieldSQL(lFD));
  lFD.ComputedExpression:='(a) + (b)';
  AssertEquals('Expression with separate bracket pairs is bracketed',
    'ALTER TABLE dd_product ADD price_incl DECIMAL(16,4) GENERATED ALWAYS AS ((a) + (b))',
    FEngine.AddFieldSQL(lFD));
end;


procedure TTestDDSQLGen.TestCollationCharset;

var
  lFD : TDDFieldDef;

begin
  lFD:=AddField(AddTable('dd_customer'),'name',ftString,100,0,True);
  lFD.CharacterSet:='UTF8';
  lFD.Collation:='UNICODE_CI';
  AssertEquals('Character set after the type, collation last',
    'ALTER TABLE dd_customer ADD name VARCHAR(100) CHARACTER SET UTF8 NOT NULL COLLATE UNICODE_CI',
    FEngine.AddFieldSQL(lFD));
end;


procedure TTestDDSQLGen.TestDefaultAndCheck;

var
  lFD : TDDFieldDef;

begin
  lFD:=AddField(AddTable('T'),'X',ftInteger,0,0,True);
  lFD.DBDefault:='0';
  lFD.Constraint:='X >= 0';
  AssertEquals('Default, not null and check','ALTER TABLE T ADD X INT DEFAULT 0 NOT NULL CHECK (X >= 0)',
    FEngine.AddFieldSQL(lFD));
end;


procedure TTestDDSQLGen.TestDomainField;

var
  lFD : TDDFieldDef;

begin
  with FDD.Domains.AddDomain('d_code') do
    begin
    SchemaName:='sales';
    FieldType:=ftString;
    Size:=10;
    end;
  lFD:=AddField(AddTable('T'),'CODE',ftString,10);
  lFD.DomainName:='d_code';
  lFD.CharacterSet:='UTF8';
  AssertEquals('Domain type qualified, no character set','ALTER TABLE T ADD CODE sales.d_code',
    FEngine.AddFieldSQL(lFD));
end;


procedure TTestDDSQLGen.TestNativeTypeSameDialect;

var
  lFD : TDDFieldDef;

begin
  FDD.SourceDialect:='ANSI';
  lFD:=AddField(AddTable('T'),'NAME',ftString,10);
  lFD.DBTypeName:='VARCHAR(40) CHARACTER SET UTF8';
  lFD.CharacterSet:='UTF8';
  AssertEquals('Native type used for the source dialect',
    'ALTER TABLE T ADD NAME VARCHAR(40) CHARACTER SET UTF8',FEngine.AddFieldSQL(lFD));
end;


procedure TTestDDSQLGen.TestNativeTypeOtherDialect;

var
  lFD : TDDFieldDef;

begin
  FDD.SourceDialect:='PostgreSQL';
  lFD:=AddField(AddTable('T'),'TS',ftDateTime);
  lFD.DBTypeName:='timestamptz';
  AssertEquals('Portable type used for another dialect','ALTER TABLE T ADD TS TIMESTAMP',FEngine.AddFieldSQL(lFD));
  FDD.SourceDialect:='';
  AssertEquals('Portable type used without source dialect','ALTER TABLE T ADD TS TIMESTAMP',FEngine.AddFieldSQL(lFD));
  lFD.FieldType:=ftUnknown;
  AssertEquals('Native type used without portable type','ALTER TABLE T ADD TS timestamptz',FEngine.AddFieldSQL(lFD));
end;


procedure TTestDDSQLGen.TestEnumAsDomain;

var
  lUT : TDDUserTypeDef;
  lFD : TDDFieldDef;

begin
  lUT:=AddStatusType;
  lFD:=AddField(AddTable('dd_order'),'status',ftString,0,0,True);
  lFD.DBTypeName:='dd_t_status';
  AssertEquals('Enum becomes a domain with a check',
    'CREATE DOMAIN dd_t_status AS VARCHAR(9) CHECK (VALUE IN (''new'', ''paid'', ''shipped'', ''cancelled''))',
    FEngine.CreateUserTypeSQL(lUT));
  AssertEquals('Column uses the domain','ALTER TABLE dd_order ADD status dd_t_status NOT NULL',FEngine.AddFieldSQL(lFD));
  AssertEquals('Drop the domain','DROP DOMAIN dd_t_status',FEngine.DropUserTypeSQL(lUT));
end;


procedure TTestDDSQLGen.TestEnumNative;

var
  lEngine : TTestEnumSQLEngine;
  lUT : TDDUserTypeDef;
  lFD : TDDFieldDef;

begin
  lUT:=AddStatusType;
  lUT.SchemaName:='sales';
  lFD:=AddField(AddTable('dd_order'),'status',ftString,0,0,True);
  lFD.DBTypeName:='dd_t_status';
  lEngine:=TTestEnumSQLEngine.Create;
  try
    AssertEquals('Native enum type',
      'CREATE TYPE sales.dd_t_status AS ENUM (''new'', ''paid'', ''shipped'', ''cancelled'')',
      lEngine.CreateUserTypeSQL(lUT));
    AssertEquals('Column uses the enum type','ALTER TABLE dd_order ADD status sales.dd_t_status NOT NULL',
      lEngine.AddFieldSQL(lFD));
    AssertEquals('Drop the type','DROP TYPE sales.dd_t_status',lEngine.DropUserTypeSQL(lUT));
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDSQLGen.TestEnumAsCheck;

var
  lEngine : TTestPlainSQLEngine;
  lUT : TDDUserTypeDef;
  lFD : TDDFieldDef;

begin
  lUT:=AddStatusType;
  lFD:=AddField(AddTable('dd_order'),'status',ftString,0,0,True);
  lFD.DBTypeName:='dd_t_status';
  lEngine:=TTestPlainSQLEngine.Create;
  try
    AssertEquals('No statement for the enum','',lEngine.CreateUserTypeSQL(lUT));
    AssertEquals('Column check instead of the enum',
      'ALTER TABLE dd_order ADD status VARCHAR(9) NOT NULL CHECK (status IN (''new'', ''paid'', ''shipped'', ''cancelled''))',
      lEngine.AddFieldSQL(lFD));
    AssertEquals('Nothing to drop','',lEngine.DropUserTypeSQL(lUT));
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDSQLGen.TestCreateIndex;

var
  lTD : TDDTableDef;
  lID : TDDIndexDef;

begin
  lTD:=AddTable('dd_customer','sales');
  lID:=lTD.Indexes.AddIndex('ix_dd_customer_name');
  lID.Fields:='name;order';
  AssertEquals('Plain index','CREATE INDEX ix_dd_customer_name ON sales.dd_customer (name, "order")',
    FEngine.CreateIndexSQL(lID));
  lID.Options:=[ixUnique];
  AssertEquals('Unique index','CREATE UNIQUE INDEX ix_dd_customer_name ON sales.dd_customer (name, "order")',
    FEngine.CreateIndexSQL(lID));
end;


procedure TTestDDSQLGen.TestCreateIndexDescending;

var
  lTD : TDDTableDef;
  lID : TDDIndexDef;

begin
  lTD:=AddTable('T');
  lID:=lTD.Indexes.AddIndex('IX');
  lID.Fields:='A;B';
  lID.DescFields:='A';
  AssertEquals('Per-field DESC','CREATE INDEX IX ON T (A DESC, B)',FEngine.CreateIndexSQL(lID));
  lID.Options:=[ixDescending];
  AssertEquals('DescFields wins over ixDescending','CREATE INDEX IX ON T (A DESC, B)',FEngine.CreateIndexSQL(lID));
  lID.DescFields:='';
  AssertEquals('ixDescending without DescFields: every field, no DESCENDING keyword',
    'CREATE INDEX IX ON T (A DESC, B DESC)',FEngine.CreateIndexSQL(lID));
end;


procedure TTestDDSQLGen.TestCreateIndexExpression;

var
  lID : TDDIndexDef;

begin
  lID:=AddTable('dd_customer').Indexes.AddIndex('ix_email_lower');
  lID.Options:=[ixExpression];
  lID.Expression:='LOWER(email)';
  AssertEquals('Expression index','CREATE INDEX ix_email_lower ON dd_customer ((LOWER(email)))',
    FEngine.CreateIndexSQL(lID));
end;


procedure TTestDDSQLGen.TestCreateIndexWhere;

var
  lID : TDDIndexDef;

begin
  lID:=AddTable('dd_order').Indexes.AddIndex('ix_dd_order_open');
  lID.Fields:='customer_id';
  lID.WhereClause:='status <> ''cancelled''';
  lID.IndexMethod:='btree';
  AssertEquals('Partial index, no index method',
    'CREATE INDEX ix_dd_order_open ON dd_order (customer_id) WHERE status <> ''cancelled''',
    FEngine.CreateIndexSQL(lID));
  lID.IncludedFields:='total';
  AssertEquals('No INCLUDE in ANSI',
    'CREATE INDEX ix_dd_order_open ON dd_order (customer_id) WHERE status <> ''cancelled''',
    FEngine.CreateIndexSQL(lID));
end;


procedure TTestDDSQLGen.TestCreateIndexesSkipConstraints;

var
  lTD : TDDTableDef;

begin
  lTD:=AddTable('T');
  AddField(lTD,'ID',ftInteger);
  with lTD.Indexes.AddIndex('PK_T') do
    begin
    Fields:='ID';
    Options:=[ixPrimary];
    end;
  with lTD.Indexes.AddIndex('RDB$FOREIGN1') do
    begin
    Fields:='ID';
    ConstraintName:='FK_T';
    end;
  with lTD.Indexes.AddIndex('IX_ORPHAN') do
    begin
    Fields:='ID';
    ConstraintName:='NO_SUCH_CONSTRAINT';
    end;
  lTD.ForeignKeys.AddForeignKey('FK_T').KeyFields:='ID';
  FEngine.TableDef:=lTD;
  AssertEquals('Only the index without constraint','CREATE INDEX IX_ORPHAN ON T (ID);'+LineEnding,
    FEngine.CreateIndexesSQL(lTD.Indexes));
end;


procedure TTestDDSQLGen.TestForeignKey;

var
  lFK : TDDForeignKeyDef;

begin
  AddTable('dd_order');
  lFK:=AddTable('dd_order_line').ForeignKeys.AddForeignKey('fk_dd_order_line_order');
  lFK.KeyFields:='order_year;order_no';
  lFK.ReferencesTable:='dd_order';
  lFK.ReferencedFields:='order_year;order_no';
  AssertEquals('Composite foreign key without actions',
    'ALTER TABLE dd_order_line ADD CONSTRAINT fk_dd_order_line_order FOREIGN KEY (order_year, order_no)'
    +' REFERENCES dd_order (order_year, order_no)',
    FEngine.CreateForeignKeySQL(lFK));
  lFK.ReferencedFields:='';
  lFK.MatchType:='full';
  AssertEquals('No referenced fields, match type',
    'ALTER TABLE dd_order_line ADD CONSTRAINT fk_dd_order_line_order FOREIGN KEY (order_year, order_no)'
    +' REFERENCES dd_order MATCH FULL',
    FEngine.CreateForeignKeySQL(lFK));
end;


procedure TTestDDSQLGen.TestForeignKeyActions;

const
  Expected : array[TDDForeignKeyAction] of String = ('','NO ACTION','RESTRICT','CASCADE','SET NULL','SET DEFAULT');

var
  lFK : TDDForeignKeyDef;
  A : TDDForeignKeyAction;
  lBase : String;

begin
  lFK:=AddTable('C').ForeignKeys.AddForeignKey('FK');
  lFK.KeyFields:='P_ID';
  lFK.ReferencesTable:='P';
  lFK.ReferencedFields:='ID';
  lBase:='ALTER TABLE C ADD CONSTRAINT FK FOREIGN KEY (P_ID) REFERENCES P (ID)';
  for A in TDDForeignKeyAction do
    begin
    lFK.OnDelete:=A;
    lFK.OnUpdate:=faNone;
    if A=faNone then
      AssertEquals('faNone emits no ON DELETE',lBase,FEngine.CreateForeignKeySQL(lFK))
    else
      AssertEquals('ON DELETE '+Expected[A],lBase+' ON DELETE '+Expected[A],FEngine.CreateForeignKeySQL(lFK));
    end;
  lFK.OnDelete:=faCascade;
  lFK.OnUpdate:=faNoAction;
  AssertEquals('ON DELETE and ON UPDATE',lBase+' ON DELETE CASCADE ON UPDATE NO ACTION',FEngine.CreateForeignKeySQL(lFK));
end;


procedure TTestDDSQLGen.TestForeignKeyDeferrable;

var
  lFK : TDDForeignKeyDef;
  lBase : String;

begin
  lFK:=AddTable('C').ForeignKeys.AddForeignKey('FK');
  lFK.KeyFields:='P_ID';
  lFK.ReferencesTable:='P';
  lFK.ReferencedFields:='ID';
  lBase:='ALTER TABLE C ADD CONSTRAINT FK FOREIGN KEY (P_ID) REFERENCES P (ID)';
  lFK.Deferrable:=dfInitiallyDeferred;
  AssertEquals('Initially deferred',lBase+' DEFERRABLE INITIALLY DEFERRED',FEngine.CreateForeignKeySQL(lFK));
  lFK.Deferrable:=dfInitiallyImmediate;
  AssertEquals('Initially immediate',lBase+' DEFERRABLE INITIALLY IMMEDIATE',FEngine.CreateForeignKeySQL(lFK));
end;


procedure TTestDDSQLGen.TestForeignKeySchema;

var
  lFK : TDDForeignKeyDef;

begin
  AddTable('P','master');
  lFK:=AddTable('C','detail').ForeignKeys.AddForeignKey('FK');
  lFK.KeyFields:='P_ID';
  lFK.ReferencesTable:='P';
  lFK.ReferencedFields:='ID';
  AssertEquals('Referenced table found with its schema',
    'ALTER TABLE detail.C ADD CONSTRAINT FK FOREIGN KEY (P_ID) REFERENCES master.P (ID)',
    FEngine.CreateForeignKeySQL(lFK));
  lFK.ReferencesTable:='other.Q';
  AssertEquals('Qualified referenced table',
    'ALTER TABLE detail.C ADD CONSTRAINT FK FOREIGN KEY (P_ID) REFERENCES other.Q (ID)',
    FEngine.CreateForeignKeySQL(lFK));
end;


procedure TTestDDSQLGen.TestSequence;

var
  lSeq : TDDSequenceDef;

begin
  lSeq:=FDD.Sequences.AddSequence('dd_seq_ticket');
  AssertEquals('Sequence without options','CREATE SEQUENCE dd_seq_ticket',FEngine.CreateSequenceSQL(lSeq));
  lSeq.SchemaName:='sales';
  lSeq.StartValue:=1;
  lSeq.Increment:=1;
  lSeq.MinValue:=1;
  lSeq.MaxValue:=999999;
  lSeq.Cycle:=True;
  lSeq.CacheSize:=5;
  AssertEquals('Sequence with all options',
    'CREATE SEQUENCE sales.dd_seq_ticket START WITH 1 INCREMENT BY 1 MINVALUE 1 MAXVALUE 999999 CYCLE CACHE 5',
    FEngine.CreateSequenceSQL(lSeq));
  lSeq.StartValue:=10000000000;
  AssertTrue('Int64 start value',Pos('START WITH 10000000000 ',FEngine.CreateSequenceSQL(lSeq))>0);
  lSeq.StartValue:=1;
  lSeq.DataType:=ftInteger;
  AssertEquals('Sequence with a data type',
    'CREATE SEQUENCE sales.dd_seq_ticket AS INT START WITH 1 INCREMENT BY 1 MINVALUE 1 MAXVALUE 999999 CYCLE CACHE 5',
    FEngine.CreateSequenceSQL(lSeq));
end;


procedure TTestDDSQLGen.TestDomain;

var
  lDom : TDDDomainDef;

begin
  lDom:=FDD.Domains.AddDomain('dd_d_code');
  lDom.FieldType:=ftString;
  lDom.Size:=10;
  lDom.Required:=True;
  lDom.CheckConstraint:='VALUE = UPPER(VALUE)';
  AssertEquals('Domain with check','CREATE DOMAIN dd_d_code AS VARCHAR(10) NOT NULL CHECK (VALUE = UPPER(VALUE))',
    FEngine.CreateDomainSQL(lDom));
  lDom.SchemaName:='sales';
  lDom.CharacterSet:='UTF8';
  lDom.Collation:='UNICODE_CI';
  lDom.DefaultExpression:='''X''';
  AssertEquals('Domain with every option',
    'CREATE DOMAIN sales.dd_d_code AS VARCHAR(10) CHARACTER SET UTF8 DEFAULT ''X'' NOT NULL'
    +' CHECK (VALUE = UPPER(VALUE)) COLLATE UNICODE_CI',
    FEngine.CreateDomainSQL(lDom));
end;


procedure TTestDDSQLGen.TestDomainSameDialect;

var
  lDom : TDDDomainDef;

begin
  lDom:=FDD.Domains.AddDomain('dd_d_amount');
  lDom.FieldType:=ftBCD;
  lDom.Size:=2;
  lDom.Precision:=15;
  lDom.DBTypeName:='NUMERIC(15,2)';
  AssertEquals('Portable type for another dialect','CREATE DOMAIN dd_d_amount AS DECIMAL(15,2)',
    FEngine.CreateDomainSQL(lDom));
  FDD.SourceDialect:='ansi';
  AssertEquals('Native type for the same dialect','CREATE DOMAIN dd_d_amount AS NUMERIC(15,2)',
    FEngine.CreateDomainSQL(lDom));
end;


procedure TTestDDSQLGen.TestCheckConstraint;

var
  lCK : TDDCheckConstraintDef;

begin
  lCK:=AddTable('dd_order_line','sales').CheckConstraints.AddCheckConstraint('ck_discount');
  lCK.Expression:='discount >= 0 AND discount <= 100';
  AssertEquals('Check constraint',
    'ALTER TABLE sales.dd_order_line ADD CONSTRAINT ck_discount CHECK (discount >= 0 AND discount <= 100)',
    FEngine.CreateCheckConstraintSQL(lCK));
end;


procedure TTestDDSQLGen.TestUniqueConstraint;

var
  lUQ : TDDUniqueConstraintDef;

begin
  lUQ:=AddTable('dd_customer').UniqueConstraints.AddUniqueConstraint('uq_code');
  lUQ.Fields:='code;user';
  AssertEquals('Unique constraint','ALTER TABLE dd_customer ADD CONSTRAINT uq_code UNIQUE (code, "user")',
    FEngine.CreateUniqueConstraintSQL(lUQ));
end;


procedure TTestDDSQLGen.TestView;

var
  lView : TDDViewDef;

begin
  lView:=FDD.Views.AddView('dd_v_total');
  lView.SchemaName:='sales';
  lView.ColumnNames:='id;total';
  lView.Source:='SELECT id, SUM(x) FROM t GROUP BY id';
  AssertEquals('View','CREATE VIEW sales.dd_v_total (id, total) AS'+LineEnding+'SELECT id, SUM(x) FROM t GROUP BY id',
    FEngine.CreateViewSQL(lView));
  lView.CheckOption:=vcCascaded;
  lView.ColumnNames:='';
  AssertEquals('View with check option',
    'CREATE VIEW sales.dd_v_total AS'+LineEnding+'SELECT id, SUM(x) FROM t GROUP BY id'+LineEnding+'WITH CASCADED CHECK OPTION',
    FEngine.CreateViewSQL(lView));
  lView.CheckOption:=vcNone;
  lView.Materialized:=True;
  AssertEquals('Materialized view',
    'CREATE MATERIALIZED VIEW sales.dd_v_total AS'+LineEnding+'SELECT id, SUM(x) FROM t GROUP BY id',
    FEngine.CreateViewSQL(lView));
end;


procedure TTestDDSQLGen.TestTrigger;

var
  lTrig : TDDTriggerDef;

begin
  AddTable('dd_product','sales');
  lTrig:=FDD.Triggers.AddTrigger('dd_tr_stock','dd_product');
  lTrig.Timing:=trBefore;
  lTrig.Events:=[teInsert,teUpdate];
  lTrig.UpdateFields:='stock';
  lTrig.WhenClause:='NEW.stock < 0';
  lTrig.Body:='BEGIN END';
  AssertEquals('Row trigger on a table in a schema',
    'CREATE TRIGGER dd_tr_stock BEFORE INSERT OR UPDATE OF stock ON sales.dd_product FOR EACH ROW WHEN (NEW.stock < 0)'
    +LineEnding+'BEGIN END',
    FEngine.CreateTriggerSQL(lTrig));
  lTrig.ForEachRow:=False;
  lTrig.WhenClause:='';
  lTrig.UpdateFields:='';
  lTrig.Timing:=trAfter;
  lTrig.Events:=[teDelete];
  AssertEquals('Statement trigger',
    'CREATE TRIGGER dd_tr_stock AFTER DELETE ON sales.dd_product FOR EACH STATEMENT'+LineEnding+'BEGIN END',
    FEngine.CreateTriggerSQL(lTrig));
end;


procedure TTestDDSQLGen.TestDatabaseTrigger;

var
  lTrig : TDDTriggerDef;

begin
  lTrig:=FDD.Triggers.AddTrigger('on_connect');
  lTrig.Events:=[teConnect];
  lTrig.Body:='BEGIN END';
  AssertEquals('Database trigger','CREATE TRIGGER on_connect ON CONNECT'+LineEnding+'BEGIN END',
    FEngine.CreateTriggerSQL(lTrig));
end;


procedure TTestDDSQLGen.TestProcedure;

var
  lProc : TDDProcedureDef;

begin
  lProc:=FDD.Procedures.AddProcedure('dd_p_add_line');
  lProc.SchemaName:='sales';
  with lProc.Params.AddParam('a_code') do
    begin
    FieldType:=ftFixedChar;
    Size:=8;
    end;
  with lProc.Params.AddParam('a_qty') do
    begin
    FieldType:=ftInteger;
    Direction:=pdInOut;
    DefaultValue:='1';
    end;
  with lProc.Params.AddParam('a_out') do
    begin
    FieldType:=ftInteger;
    DBTypeName:='int4';
    Direction:=pdOut;
    end;
  lProc.Body:='BEGIN END';
  AssertEquals('Procedure with parameters',
    'CREATE PROCEDURE sales.dd_p_add_line (IN a_code CHAR(8), INOUT a_qty INT DEFAULT 1, OUT a_out INT)'
    +LineEnding+'BEGIN END',
    FEngine.CreateProcedureSQL(lProc));
end;


procedure TTestDDSQLGen.TestFunction;

var
  lProc : TDDProcedureDef;

begin
  lProc:=FDD.Procedures.AddProcedure('dd_f_total');
  lProc.Kind:=pkFunction;
  lProc.ReturnFieldType:=ftFloat;
  lProc.ReturnType:='double precision';
  lProc.Language:='sql';
  lProc.Deterministic:=True;
  lProc.Body:='RETURN 1';
  AssertEquals('Function',
    'CREATE FUNCTION dd_f_total () RETURNS FLOAT LANGUAGE sql DETERMINISTIC'+LineEnding+'RETURN 1',
    FEngine.CreateProcedureSQL(lProc));
  lProc.ReturnFieldType:=ftUnknown;
  lProc.ReturnType:='trigger';
  AssertEquals('Native return type without portable type',
    'CREATE FUNCTION dd_f_total () RETURNS trigger LANGUAGE sql DETERMINISTIC'+LineEnding+'RETURN 1',
    FEngine.CreateProcedureSQL(lProc));
  lProc.DataAccess:=dacReadsSQLData;
  lProc.SQLSecurity:=sqsInvoker;
  lProc.Volatility:=volStable;
  AssertEquals('Data access and SQL security; no volatility in ANSI',
    'CREATE FUNCTION dd_f_total () RETURNS trigger LANGUAGE sql DETERMINISTIC READS SQL DATA SQL SECURITY INVOKER'
    +LineEnding+'RETURN 1',
    FEngine.CreateProcedureSQL(lProc));
  lProc.DataAccess:=dacNoSQL;
  lProc.SQLSecurity:=sqsDefiner;
  AssertEquals('No SQL, definer',
    'CREATE FUNCTION dd_f_total () RETURNS trigger LANGUAGE sql DETERMINISTIC NO SQL SQL SECURITY DEFINER'
    +LineEnding+'RETURN 1',
    FEngine.CreateProcedureSQL(lProc));
end;


procedure TTestDDSQLGen.TestException;

begin
  AssertEquals('ANSI has no exceptions','',FEngine.CreateExceptionSQL(FDD.Exceptions.AddException('E')));
  AssertEquals('ANSI drops no exceptions','',FEngine.DropExceptionSQL(FDD.Exceptions[0]));
end;


procedure TTestDDSQLGen.TestSchemaAndRole;

begin
  AssertEquals('Create schema','CREATE SCHEMA dd_extra',FEngine.CreateSchemaSQL(FDD.Schemas.AddSchema('dd_extra')));
  AssertEquals('Drop schema','DROP SCHEMA dd_extra',FEngine.DropSchemaSQL(FDD.Schemas[0]));
  AssertEquals('Create role','CREATE ROLE dd_r_reader',FEngine.CreateRoleSQL(FDD.Roles.AddRole('dd_r_reader')));
  AssertEquals('Drop role','DROP ROLE dd_r_reader',FEngine.DropRoleSQL(FDD.Roles[0]));
end;


procedure TTestDDSQLGen.TestUserTypeComposite;

var
  lUT : TDDUserTypeDef;

begin
  lUT:=FDD.UserTypes.AddUserType('address');
  lUT.Kind:=utComposite;
  with lUT.Fields.AddField('street') do
    begin
    FieldType:=ftString;
    Size:=60;
    end;
  lUT.Fields.AddField('zip').FieldType:=ftInteger;
  AssertEquals('Composite type','CREATE TYPE address AS (street VARCHAR(60), zip INT)',FEngine.CreateUserTypeSQL(lUT));
  AssertEquals('Drop composite type','DROP TYPE address',FEngine.DropUserTypeSQL(lUT));
end;


procedure TTestDDSQLGen.TestUserTypeAlias;

var
  lUT : TDDUserTypeDef;

begin
  lUT:=FDD.UserTypes.AddUserType('money_t');
  lUT.Kind:=utAlias;
  lUT.FieldType:=ftBCD;
  lUT.Size:=2;
  lUT.Precision:=12;
  AssertEquals('Alias type becomes a domain','CREATE DOMAIN money_t AS DECIMAL(12,2)',FEngine.CreateUserTypeSQL(lUT));
  AssertEquals('Drop alias domain','DROP DOMAIN money_t',FEngine.DropUserTypeSQL(lUT));
end;


procedure TTestDDSQLGen.TestComment;

begin
  AssertEquals('Table','COMMENT ON TABLE dd_customer IS ''Customers''',
    FEngine.CreateCommentSQL(otTable,'dd_customer','Customers'));
  AssertEquals('Table in schema','COMMENT ON TABLE sales.dd_customer IS ''It''''s''',
    FEngine.CreateCommentSQL(otTable,'sales.dd_customer','It''s'));
  AssertEquals('Column','COMMENT ON COLUMN dd_customer.name IS ''Name''',
    FEngine.CreateCommentSQL(otField,'dd_customer.name','Name'));
  AssertEquals('Column in schema','COMMENT ON COLUMN sales.dd_customer."user" IS ''U''',
    FEngine.CreateCommentSQL(otField,'sales.dd_customer.user','U'));
  AssertEquals('Constraint','COMMENT ON CONSTRAINT ck_x ON sales.t IS ''C''',
    FEngine.CreateCommentSQL(otCheckConstraintDef,'sales.t.ck_x','C'));
  AssertEquals('View','COMMENT ON VIEW v IS ''V''',FEngine.CreateCommentSQL(otViewDef,'v','V'));
  AssertEquals('Sequence in schema','COMMENT ON SEQUENCE sales.s IS ''S''',
    FEngine.CreateCommentSQL(otSequenceDef,'sales.s','S'));
end;


procedure TTestDDSQLGen.TestGrant;

var
  lGrant : TDDGrantDef;

begin
  AddTable('dd_customer','sales');
  FDD.Procedures.AddProcedure('dd_p_add_line').SchemaName:='sales';
  lGrant:=FDD.Grants.AddGrant(otTable,'dd_customer','dd_r_reader');
  lGrant.Privileges:=[gpSelect,gpUpdate];
  AssertEquals('Table grant, table found with its schema',
    'GRANT SELECT, UPDATE ON sales.dd_customer TO dd_r_reader',FEngine.CreateGrantSQL(lGrant));
  lGrant.FieldNames:='name;user';
  lGrant.WithGrantOption:=True;
  AssertEquals('Column grant with grant option',
    'GRANT SELECT, UPDATE (name, "user") ON sales.dd_customer TO dd_r_reader WITH GRANT OPTION',
    FEngine.CreateGrantSQL(lGrant));
  lGrant:=FDD.Grants.AddGrant(otProcedureDef,'dd_p_add_line','PUBLIC');
  lGrant.Privileges:=[gpExecute];
  AssertEquals('Procedure grant','GRANT EXECUTE ON PROCEDURE sales.dd_p_add_line TO PUBLIC',FEngine.CreateGrantSQL(lGrant));
  lGrant:=FDD.Grants.AddGrant(otSchemaDef,'dd_extra','dd_r_reader');
  lGrant.Privileges:=[gpUsage];
  AssertEquals('Schema grant','GRANT USAGE ON SCHEMA dd_extra TO dd_r_reader',FEngine.CreateGrantSQL(lGrant));
  lGrant:=FDD.Grants.AddGrant(otRoleDef,'dd_r_reader','john');
  lGrant.WithGrantOption:=True;
  AssertEquals('Role grant','GRANT dd_r_reader TO john WITH ADMIN OPTION',FEngine.CreateGrantSQL(lGrant));
  lGrant:=FDD.Grants.AddGrant(otViewDef,'v','r');
  AssertEquals('All privileges on a view','GRANT ALL PRIVILEGES ON v TO r',FEngine.CreateGrantSQL(lGrant));
end;


procedure TTestDDSQLGen.TestRevoke;

var
  lGrant : TDDGrantDef;

begin
  AddTable('dd_customer','sales');
  lGrant:=FDD.Grants.AddGrant(otTable,'dd_customer','dd_r_reader');
  lGrant.Privileges:=[gpSelect];
  lGrant.WithGrantOption:=True;
  AssertEquals('Revoke','REVOKE SELECT ON sales.dd_customer FROM dd_r_reader',FEngine.RevokeGrantSQL(lGrant));
  lGrant:=FDD.Grants.AddGrant(otRoleDef,'dd_r_reader','john');
  AssertEquals('Revoke role','REVOKE dd_r_reader FROM john',FEngine.RevokeGrantSQL(lGrant));
end;


procedure TTestDDSQLGen.TestDrops;

var
  lTD : TDDTableDef;
  lView : TDDViewDef;
  lProc : TDDProcedureDef;
  lSeq : TDDSequenceDef;
  lDom : TDDDomainDef;
  lTrig : TDDTriggerDef;

begin
  lTD:=AddTable('dd_order','sales');
  lTD.Indexes.AddIndex('ix_date').Fields:='order_date';
  lTD.ForeignKeys.AddForeignKey('fk_customer').KeyFields:='customer_id';
  AssertEquals('Drop table','DROP TABLE sales.dd_order',FEngine.DropTableSQL(lTD));
  AssertEquals('Drop index in the table schema','DROP INDEX sales.ix_date',FEngine.DropIndexSQL(lTD.Indexes[0]));
  AssertEquals('Drop foreign key','ALTER TABLE sales.dd_order DROP CONSTRAINT fk_customer',
    FEngine.DropForeignKeySQL(lTD.ForeignKeys[0]));
  AssertEquals('Drop constraint','ALTER TABLE sales.dd_order DROP CONSTRAINT "check"',
    FEngine.DropConstraintSQL('sales.dd_order','check'));
  lView:=FDD.Views.AddView('v');
  lView.SchemaName:='sales';
  AssertEquals('Drop view','DROP VIEW sales.v',FEngine.DropViewSQL(lView));
  lView.Materialized:=True;
  AssertEquals('Drop materialized view','DROP MATERIALIZED VIEW sales.v',FEngine.DropViewSQL(lView));
  lTrig:=FDD.Triggers.AddTrigger('tr','dd_order');
  AssertEquals('Drop trigger','DROP TRIGGER tr',FEngine.DropTriggerSQL(lTrig));
  lProc:=FDD.Procedures.AddProcedure('p');
  AssertEquals('Drop procedure','DROP PROCEDURE p',FEngine.DropProcedureSQL(lProc));
  lProc.Kind:=pkFunction;
  lProc.SchemaName:='sales';
  AssertEquals('Drop function','DROP FUNCTION sales.p',FEngine.DropProcedureSQL(lProc));
  lSeq:=FDD.Sequences.AddSequence('s');
  lSeq.SchemaName:='sales';
  AssertEquals('Drop sequence','DROP SEQUENCE sales.s',FEngine.DropSequenceSQL(lSeq));
  lDom:=FDD.Domains.AddDomain('d');
  AssertEquals('Drop domain','DROP DOMAIN d',FEngine.DropDomainSQL(lDom));
end;


procedure TTestDDSQLGen.TestAlterTable;

var
  lTD : TDDTableDef;
  lFD : TDDFieldDef;

begin
  lTD:=AddTable('dd_customer','sales');
  lFD:=AddField(lTD,'email',ftString,200);
  AssertEquals('Add field','ALTER TABLE sales.dd_customer ADD email VARCHAR(200)',FEngine.AddFieldSQL(lFD));
  AssertEquals('Drop field','ALTER TABLE sales.dd_customer DROP email',FEngine.DropFieldSQL(lFD));
  AssertEquals('Alter type','ALTER TABLE sales.dd_customer ALTER COLUMN email SET DATA TYPE VARCHAR(200)',
    FEngine.AlterFieldTypeSQL(lFD));
  AssertEquals('Drop not null','ALTER TABLE sales.dd_customer ALTER COLUMN email DROP NOT NULL',
    FEngine.AlterFieldNullSQL(lFD));
  lFD.Required:=True;
  AssertEquals('Set not null','ALTER TABLE sales.dd_customer ALTER COLUMN email SET NOT NULL',
    FEngine.AlterFieldNullSQL(lFD));
  AssertEquals('Drop default','ALTER TABLE sales.dd_customer ALTER COLUMN email DROP DEFAULT',
    FEngine.AlterFieldDefaultSQL(lFD));
  lFD.DBDefault:='''x''';
  AssertEquals('Set default','ALTER TABLE sales.dd_customer ALTER COLUMN email SET DEFAULT ''x''',
    FEngine.AlterFieldDefaultSQL(lFD));
  AssertEquals('Rename field','ALTER TABLE sales.dd_customer RENAME COLUMN email TO "user"',
    FEngine.RenameFieldSQL(lFD,'user'));
  AssertEquals('Rename table','ALTER TABLE sales.dd_customer RENAME TO dd_client',FEngine.RenameTableSQL(lTD,'dd_client'));
end;


procedure TTestDDSQLGen.TestSetSequenceValue;

var
  lSeq : TDDSequenceDef;

begin
  lSeq:=FDD.Sequences.AddSequence('dd_seq_invoice');
  lSeq.SchemaName:='sales';
  AssertEquals('Restart sequence','ALTER SEQUENCE sales.dd_seq_invoice RESTART WITH 10000000000',
    FEngine.SetSequenceValueSQL(lSeq,10000000000));
end;


procedure TTestDDSQLGen.TestNoSchemaSupport;

var
  lEngine : TTestPlainSQLEngine;
  lTD : TDDTableDef;
  lFK : TDDForeignKeyDef;

begin
  AddTable('P','master');
  lTD:=AddTable('C','sales');
  lFK:=lTD.ForeignKeys.AddForeignKey('FK');
  lFK.KeyFields:='P_ID';
  lFK.ReferencesTable:='P';
  lEngine:=TTestPlainSQLEngine.Create;
  try
    AssertEquals('No CREATE SCHEMA','',lEngine.CreateSchemaSQL(FDD.Schemas.AddSchema('sales')));
    AssertEquals('No DROP SCHEMA','',lEngine.DropSchemaSQL(FDD.Schemas[0]));
    AssertEquals('Schema dropped from table name','DROP TABLE C',lEngine.DropTableSQL(lTD));
    AssertEquals('Schema dropped from referenced table','ALTER TABLE C ADD CONSTRAINT FK FOREIGN KEY (P_ID) REFERENCES P',
      lEngine.CreateForeignKeySQL(lFK));
    AssertEquals('Schema dropped from comment','COMMENT ON COLUMN C.X IS ''x''',
      lEngine.CreateCommentSQL(otField,'sales.C.X','x'));
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDSQLGen.TestSelectInsertQuoted;

var
  lTD : TDDTableDef;
  lFields, lKeys : TFPDDFieldList;

begin
  lTD:=AddTable('order','sales');
  AddField(lTD,'id',ftInteger);
  AddField(lTD,'user',ftString,10);
  FEngine.TableDef:=lTD;
  FEngine.Options:=[];
  lFields:=TFPDDFieldList.CreateFromTableDef(lTD);
  lKeys:=TFPDDFieldList.Create(False);
  try
    lFields.OwnsObjects:=False;
    lKeys.Add(lTD.Fields[0]);
    AssertEquals('SELECT with quoted names',
      'SELECT'+LineEnding+'  id, "user"'+LineEnding+'FROM'+LineEnding+'  sales."order"'+LineEnding+'WHERE'+LineEnding+'  id = :id',
      FEngine.CreateSelectSQL(lFields,lKeys));
    AssertEquals('INSERT with quoted names',
      'INSERT INTO sales."order"'+LineEnding+'  (id, "user")'+LineEnding+'VALUES'+LineEnding+'  (:id, :user)',
      FEngine.CreateInsertSQL(lFields));
  finally
    lKeys.Free;
    lFields.Free;
  end;
end;


{ TTestDDSchemaLookup }

procedure TTestDDSchemaLookup.SetUp;

begin
  FDD:=TFPDataDictionary.Create;
end;


procedure TTestDDSchemaLookup.TearDown;

begin
  FreeAndNil(FDD);
end;


procedure TTestDDSchemaLookup.TestTables;

var
  lA, lB, lU : TDDTableDef;

begin
  lA:=FDD.Tables.AddTable('t');
  lA.SchemaName:='a';
  lB:=FDD.Tables.AddTable('t');
  lB.SchemaName:='b';
  lU:=FDD.Tables.AddTable('b.u');
  AssertEquals('Schema from qualified AddTable','b',lU.SchemaName);
  AssertEquals('Name from qualified AddTable','u',lU.TableName);
  AssertSame('Qualified find in schema a',lA,FDD.Tables.FindTable('a.t'));
  AssertSame('Qualified find in schema b, other case',lB,FDD.Tables.FindTable('B.T'));
  AssertNull('Ambiguous bare name',FDD.Tables.FindTable('t'));
  AssertEquals('Ambiguous bare name index',-1,FDD.Tables.IndexOfTable('t'));
  AssertSame('Unique bare name',lU,FDD.Tables.FindTable('u'));
  AssertNull('Wrong schema',FDD.Tables.FindTable('a.u'));
  AssertSame('TableByName qualified',lA,FDD.Tables.TableByName('a.t'));
end;


procedure TTestDDSchemaLookup.TestTableByNameAmbiguous;

var
  lRaised : Boolean;

begin
  FDD.Tables.AddTable('a.t');
  FDD.Tables.AddTable('b.t');
  lRaised:=False;
  try
    FDD.Tables.TableByName('t');
  except
    on E : EDataDict do
      lRaised:=Pos('ambiguous',E.Message)>0;
  end;
  AssertTrue('TableByName raises an ambiguity error',lRaised);
  lRaised:=False;
  try
    FDD.Tables.TableByName('nosuch');
  except
    on E : EDataDict do
      lRaised:=Pos('not found',E.Message)>0;
  end;
  AssertTrue('TableByName raises not found',lRaised);
end;


procedure TTestDDSchemaLookup.TestAddQualifiedTable;

var
  lRaised : Boolean;

begin
  FDD.Tables.AddTable('a.t');
  FDD.Tables.AddTable('t');
  AssertEquals('Bare table next to a schema table',2,FDD.Tables.Count);
  lRaised:=False;
  try
    FDD.Tables.AddTable('A.T');
  except
    on E : EDataDict do
      lRaised:=True;
  end;
  AssertTrue('Duplicate in the same schema raises',lRaised);
  lRaised:=False;
  try
    FDD.Tables.AddTable('T');
  except
    on E : EDataDict do
      lRaised:=True;
  end;
  AssertTrue('Duplicate without schema raises',lRaised);
end;


procedure TTestDDSchemaLookup.TestViews;

var
  lA : TDDViewDef;
  lRaised : Boolean;

begin
  lA:=FDD.Views.AddView('a.v');
  AssertEquals('View schema','a',lA.SchemaName);
  AssertEquals('View name','v',lA.ViewName);
  FDD.Views.AddView('b.v');
  AssertSame('Qualified view',lA,FDD.Views.FindView('a.v'));
  AssertNull('Ambiguous view',FDD.Views.FindView('v'));
  lRaised:=False;
  try
    FDD.Views.ViewByName('v');
  except
    on E : EDataDict do
      lRaised:=Pos('ambiguous',E.Message)>0;
  end;
  AssertTrue('ViewByName raises on ambiguity',lRaised);
  lRaised:=False;
  try
    FDD.Views.AddView('a.v');
  except
    on E : EDataDict do
      lRaised:=True;
  end;
  AssertTrue('Duplicate view in schema raises',lRaised);
end;


procedure TTestDDSchemaLookup.TestProcedures;

var
  lA, lOverload : TDDProcedureDef;
  lRaised : Boolean;

begin
  lA:=FDD.Procedures.AddProcedure('a.p');
  lOverload:=FDD.Procedures.AddProcedure('a.p',True);
  AssertEquals('Overload schema','a',lOverload.SchemaName);
  AssertSame('Overloads in one schema are not ambiguous',lA,FDD.Procedures.FindProcedure('p'));
  FDD.Procedures.AddProcedure('b.p');
  AssertSame('Qualified procedure, first overload',lA,FDD.Procedures.FindProcedure('a.p'));
  AssertNull('Ambiguous procedure',FDD.Procedures.FindProcedure('p'));
  lRaised:=False;
  try
    FDD.Procedures.ProcedureByName('p');
  except
    on E : EDataDict do
      lRaised:=Pos('ambiguous',E.Message)>0;
  end;
  AssertTrue('ProcedureByName raises on ambiguity',lRaised);
end;


procedure TTestDDSchemaLookup.TestSequences;

var
  lA, lB : TDDSequenceDef;
  lRaised : Boolean;

begin
  lA:=FDD.Sequences.AddSequence('s');
  lA.SchemaName:='a';
  lB:=FDD.Sequences.AddSequence('b.s');
  AssertEquals('Sequence schema','b',lB.SchemaName);
  AssertSame('Qualified sequence',lB,FDD.Sequences.FindSequence('b.s'));
  AssertNull('Ambiguous sequence',FDD.Sequences.FindSequence('s'));
  lRaised:=False;
  try
    FDD.Sequences.SequenceByName('s');
  except
    on E : EDataDict do
      lRaised:=Pos('ambiguous',E.Message)>0;
  end;
  AssertTrue('SequenceByName raises on ambiguity',lRaised);
  lRaised:=False;
  try
    FDD.Sequences.AddSequence('a.s');
  except
    on E : EDataDict do
      lRaised:=True;
  end;
  AssertTrue('Duplicate sequence in schema raises',lRaised);
end;


procedure TTestDDSchemaLookup.TestDomains;

var
  lA, lB : TDDDomainDef;
  lRaised : Boolean;

begin
  lA:=FDD.Domains.AddDomain('a.d');
  lB:=FDD.Domains.AddDomain('b.d');
  AssertEquals('Domain schema','a',lA.SchemaName);
  AssertSame('Qualified domain',lB,FDD.Domains.FindDomain('b.d'));
  AssertNull('Ambiguous domain',FDD.Domains.FindDomain('d'));
  lRaised:=False;
  try
    FDD.Domains.DomainByName('d');
  except
    on E : EDataDict do
      lRaised:=Pos('ambiguous',E.Message)>0;
  end;
  AssertTrue('DomainByName raises on ambiguity',lRaised);
end;


procedure TTestDDSchemaLookup.TestUserTypes;

var
  lA : TDDUserTypeDef;
  lRaised : Boolean;

begin
  lA:=FDD.UserTypes.AddUserType('a.t');
  FDD.UserTypes.AddUserType('b.t');
  FDD.UserTypes.AddUserType('b.only');
  AssertSame('Qualified user type',lA,FDD.UserTypes.FindUserType('a.t'));
  AssertNull('Ambiguous user type',FDD.UserTypes.FindUserType('t'));
  AssertNotNull('Unique bare user type',FDD.UserTypes.FindUserType('only'));
  lRaised:=False;
  try
    FDD.UserTypes.UserTypeByName('t');
  except
    on E : EDataDict do
      lRaised:=Pos('ambiguous',E.Message)>0;
  end;
  AssertTrue('UserTypeByName raises on ambiguity',lRaised);
end;


procedure TTestDDSchemaLookup.TestFieldDomainQualified;

var
  lB : TDDDomainDef;
  lFD : TDDFieldDef;

begin
  FDD.Domains.AddDomain('a.d');
  lB:=FDD.Domains.AddDomain('b.d');
  lFD:=FDD.Tables.AddTable('t').AddField('f');
  lFD.DomainName:='b.d';
  AssertSame('Field resolves a qualified domain name',lB,lFD.Domain);
end;


procedure TTestDDSchemaLookup.TestIniSectionNames;

var
  lIni : TMemIniFile;
  lSections : TStringList;

begin
  FDD.Tables.AddTable('a.t').AddField('x');
  FDD.Tables.AddTable('b.t').AddField('y');
  FDD.Tables.AddTable('plain');
  FDD.Sequences.AddSequence('a.s');
  FDD.Domains.AddDomain('a.d');
  FDD.Views.AddView('a.v');
  lIni:=TMemIniFile.Create('');
  lSections:=TStringList.Create;
  try
    FDD.SaveToIni(lIni,'FPDataDict');
    lIni.ReadSections(lSections);
    AssertTrue('Table section with schema: '+lSections.CommaText,lSections.IndexOf('a.t')<>-1);
    AssertTrue('Second table section with schema',lSections.IndexOf('b.t')<>-1);
    AssertTrue('Table section without schema',lSections.IndexOf('plain')<>-1);
    AssertTrue('Field section of a schema table',lSections.IndexOf('a.t_x')<>-1);
    AssertTrue('Sequence section with schema',lSections.IndexOf('Sequence_a.s')<>-1);
    AssertTrue('Domain section with schema',lSections.IndexOf('Domain_a.d')<>-1);
    AssertTrue('View section with schema',lSections.IndexOf('View_a.v')<>-1);
  finally
    lSections.Free;
    lIni.Free;
  end;
end;


procedure TTestDDSchemaLookup.TestIniRoundTrip;

var
  lIni : TMemIniFile;
  lLoaded : TFPDataDictionary;
  lTD : TDDTableDef;

begin
  FDD.Tables.AddTable('a.t').AddField('x');
  FDD.Tables.AddTable('b.t').AddField('y');
  FDD.Sequences.AddSequence('a.s').StartValue:=5;
  FDD.Sequences.AddSequence('b.s').StartValue:=7;
  FDD.Domains.AddDomain('a.d').Size:=3;
  FDD.Domains.AddDomain('b.d').Size:=4;
  FDD.Views.AddView('a.v').Source:='SELECT 1';
  FDD.Views.AddView('b.v').Source:='SELECT 2';
  FDD.UserTypes.AddUserType('a.e').Values.Add('x');
  FDD.Procedures.AddProcedure('a.p').Body:='A';
  FDD.Procedures.AddProcedure('b.p').Body:='B';
  lIni:=TMemIniFile.Create('');
  lLoaded:=TFPDataDictionary.Create;
  try
    FDD.SaveToIni(lIni,'FPDataDict');
    lLoaded.LoadFromIni(lIni,'FPDataDict');
    AssertEquals('Tables loaded',2,lLoaded.Tables.Count);
    lTD:=lLoaded.Tables.TableByName('b.t');
    AssertEquals('Table b.t keeps its own field','y',lTD.Fields[0].FieldName);
    AssertEquals('Table b.t has one field',1,lTD.Fields.Count);
    AssertEquals('Table a.t field','x',lLoaded.Tables.TableByName('a.t').Fields[0].FieldName);
    AssertEquals('Sequence a.s',5,lLoaded.Sequences.SequenceByName('a.s').StartValue);
    AssertEquals('Sequence b.s',7,lLoaded.Sequences.SequenceByName('b.s').StartValue);
    AssertEquals('Sequence name without schema','s',lLoaded.Sequences.SequenceByName('b.s').SequenceName);
    AssertEquals('Domain b.d',4,lLoaded.Domains.DomainByName('b.d').Size);
    AssertEquals('Domain name without schema','d',lLoaded.Domains.DomainByName('b.d').DomainName);
    AssertEquals('View b.v','SELECT 2',lLoaded.Views.ViewByName('b.v').Source);
    AssertEquals('User type a.e','x',Trim(lLoaded.UserTypes.UserTypeByName('a.e').Values.Text));
    AssertEquals('Procedure b.p','B',lLoaded.Procedures.ProcedureByName('b.p').Body);
  finally
    lLoaded.Free;
    lIni.Free;
  end;
end;


initialization
  RegisterTest('DataDict',TTestDDSQLGen);
  RegisterTest('DataDict',TTestDDSchemaLookup);
end.
