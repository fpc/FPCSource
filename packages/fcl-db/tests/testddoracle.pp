{
  Oracle data dictionary tests: golden SQL of the Oracle dialect engine,
  and import of the fixture schema and of extra objects from the USER_* views.
}
unit TestDDOracle;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, db, sqldb, toolsunit, sqldbtoolsunit,
  fpdatadict, fpddoracle, fpddscript, testddutils;

type

  { TTestDDOracleSQL }

  // Golden SQL of the Oracle dialect engine.
  TTestDDOracleSQL = class(TTestCase)
  private
    FDD: TFPDataDictionary;
    FEngine: TFPDDOracleSQLEngine;
    function AddTable(const aName: string): TDDTableDef;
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
    procedure TestIdentityBefore12c;
    procedure TestSequenceField;
    procedure TestComputedField;
    procedure TestNativeTypeName;
    procedure TestUserTypes;
    procedure TestCreateTable;
    procedure TestCreateSequence;
    procedure TestCreateIndex;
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
    procedure TestUnsupportedObjects;
    procedure TestScriptTerminators;
  end;

  { TTestDDOracleImport }

  // Import from the Oracle catalog views, compared with the reference dictionary and checked per object.
  TTestDDOracleImport = class(TTestCase)
  private
    FDD: TFPDataDictionary;
    FEngine: TSQLDBOracleDDEngine;
    FExtraDrops: TStrings;
    function Connector: TSQLDBConnector;
    procedure CheckOracle;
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
    procedure TestFields;
    procedure TestIndexes;
    procedure TestForeignKeys;
    procedure TestConstraints;
    procedure TestSequences;
    procedure TestViews;
    procedure TestRoutines;
    procedure TestTriggers;
    procedure TestRolesAndGrants;
    procedure TestComments;
    procedure TestSequenceTrigger;
    procedure TestMaterializedView;
    procedure TestTemporaryTables;
    procedure TestForeignKeyOptions;
    procedure TestViewCheckOption;
    procedure TestTriggerOptions;
    procedure TestColumnGrant;
    procedure TestRoutineParams;
    procedure TestUpdateExisting;
    procedure TestRoundTrip;
  end;

// Oracle expression text reduced for comparison: case, quotes and blanks removed.
function OracleNormalizeExpression(const aText: string): string;

implementation

function OracleNormalizeExpression(const aText: string): string;

var
  lIndex: Integer;
  lText: string;

begin
  lText := LowerCase(aText);
  Result := '';
  for lIndex := 1 to Length(lText) do
    if not (lText[lIndex] in [' ', #9, #10, #13, '"']) then
      Result := Result + lText[lIndex];
end;


{ TTestDDOracleSQL }

procedure TTestDDOracleSQL.SetUp;

begin
  inherited SetUp;
  FDD := TFPDataDictionary.Create;
  FEngine := TFPDDOracleSQLEngine.Create;
end;


procedure TTestDDOracleSQL.TearDown;

begin
  FreeAndNil(FEngine);
  FreeAndNil(FDD);
  inherited TearDown;
end;


function TTestDDOracleSQL.AddTable(const aName: string): TDDTableDef;

begin
  Result := FDD.Tables.AddTable(aName);
end;


function TTestDDOracleSQL.AddField(aTable: TDDTableDef; const aName: string; aType: TFieldType; aSize: Integer;
  aPrecision: Integer; aRequired: Boolean): TDDFieldDef;

begin
  Result := aTable.AddField(aName);
  Result.FieldType := aType;
  Result.Size := aSize;
  Result.Precision := aPrecision;
  Result.Required := aRequired;
end;


procedure TTestDDOracleSQL.CheckType(aType: TFieldType; aSize, aPrecision: Integer; const aExpected: string);

var
  lTable: TDDTableDef;

begin
  FDD.Clear;
  lTable := AddTable('t');
  AssertEquals('Type of ' + FieldTypeNames[aType], 'ALTER TABLE t ADD f ' + aExpected,
    FEngine.AddFieldSQL(AddField(lTable, 'f', aType, aSize, aPrecision)));
end;


procedure TTestDDOracleSQL.CheckNative(const aDBType: string; aType: TFieldType; aSize, aPrecision: Integer);

var
  lSize, lPrecision: Integer;

begin
  AssertEquals('Field type of ' + aDBType, FieldTypeNames[aType],
    FieldTypeNames[FEngine.NativeTypeToFieldType(aDBType, lSize, lPrecision)]);
  AssertEquals('Size of ' + aDBType, aSize, lSize);
  AssertEquals('Precision of ' + aDBType, aPrecision, lPrecision);
end;


procedure TTestDDOracleSQL.TestDialectRegistered;

var
  lEngine: TFPDDSQLEngine;
  lDDEngine: TSQLDBOracleDDEngine;

begin
  AssertEquals('Dialect name', 'Oracle', TFPDDOracleSQLEngine.DialectName);
  AssertTrue('Dialect is registered', FindSQLDialect('Oracle') = TFPDDOracleSQLEngine);
  AssertEquals('Import engine dialect', 'Oracle', TSQLDBOracleDDEngine.SQLDialect);
  lDDEngine := TSQLDBOracleDDEngine.Create(nil);
  try
    lEngine := lDDEngine.CreateSQLEngine;
    try
      AssertEquals('Import engine creates the Oracle SQL engine', TFPDDOracleSQLEngine.ClassName, lEngine.ClassName);
      AssertEquals('No target version without a connection', '', lEngine.TargetVersion);
    finally
      lEngine.Free;
    end;
  finally
    lDDEngine.Free;
  end;
  AssertTrue('Engine imports foreign keys', ecForeignKeys in TSQLDBOracleDDEngine.EngineCapabilities);
  AssertTrue('Engine imports procedures', ecProcedures in TSQLDBOracleDDEngine.EngineCapabilities);
  AssertTrue('Engine imports identity columns', ecIdentity in TSQLDBOracleDDEngine.EngineCapabilities);
  AssertFalse('Engine has no domains', ecDomains in TSQLDBOracleDDEngine.EngineCapabilities);
  AssertFalse('Engine has no exceptions', ecExceptions in TSQLDBOracleDDEngine.EngineCapabilities);
end;


procedure TTestDDOracleSQL.TestCapabilities;

begin
  AssertFalse('A schema is a user: no schemas', FEngine.SupportsSchemas);
  AssertTrue('Comments', FEngine.SupportsComments);
  AssertTrue('Expression indexes', FEngine.SupportsExpressionIndexes);
  AssertTrue('IF NOT EXISTS on the latest version', FEngine.SupportsIfNotExists);
  FEngine.TargetVersion:='19';
  AssertFalse('No IF NOT EXISTS before 23', FEngine.SupportsIfNotExists);
  FEngine.TargetVersion:='';
  AssertFalse('No transactional DDL', FEngine.SupportsTransactionalDDL);
  AssertTrue('Identity', FEngine.SupportsIdentity);
  AssertFalse('No domains', FEngine.SupportsDomains);
  AssertFalse('No enum types', FEngine.SupportsEnumTypes);
  AssertTrue('Alter field type', FEngine.CanAlterFieldType);
  AssertTrue('Alter nullability', FEngine.CanAlterNullability);
  AssertEquals('Identifier length', 128, FEngine.MaxIdentifierLength);
  AssertEquals('Terminator', ';', FEngine.StatementTerminator);
  AssertFalse('No SET TERM', FEngine.NeedsSetTerm);
  AssertEquals('PL/SQL terminator line', '/', FEngine.ProceduralTerminatorLine);
  AssertTrue('LEVEL is reserved', FEngine.IsReservedWord('level'));
  AssertTrue('ROWNUM is reserved', FEngine.IsReservedWord('rownum'));
  AssertTrue('NUMBER is reserved', FEngine.IsReservedWord('number'));
  AssertTrue('SYSDATE is reserved', FEngine.IsReservedWord('sysdate'));
  AssertFalse('NAME is not reserved', FEngine.IsReservedWord('name'));
  AssertFalse('CODE is not reserved', FEngine.IsReservedWord('code'));
  FEngine.TargetVersion := '12.1';
  AssertTrue('Identity from 12c', FEngine.SupportsIdentity);
  AssertEquals('Identifier length before 12.2', 30, FEngine.MaxIdentifierLength);
  FEngine.TargetVersion := '11.2';
  AssertFalse('No identity before 12c', FEngine.SupportsIdentity);
end;


procedure TTestDDOracleSQL.TestQuoting;

begin
  AssertEquals('Lower case name', 'dd_customer', FEngine.IdentifierString('dd_customer'));
  AssertEquals('Upper case name', 'DD_CUSTOMER', FEngine.IdentifierString('DD_CUSTOMER'));
  AssertEquals('Mixed case', '"OrderLine"', FEngine.IdentifierString('OrderLine'));
  AssertEquals('Reserved word', '"level"', FEngine.IdentifierString('level'));
  AssertEquals('Blank', '"order line"', FEngine.IdentifierString('order line'));
  AssertEquals('Leading underscore', '"_x"', FEngine.IdentifierString('_x'));
  AssertEquals('Dollar and hash', 'A$B#1', FEngine.IdentifierString('A$B#1'));
  AssertEquals('Embedded quote', '"a""b"', FEngine.QuoteIdentifier('a"b'));
end;


procedure TTestDDOracleSQL.TestTypeMap;

begin
  CheckType(ftString, 40, 0, 'VARCHAR2(40 CHAR)');
  CheckType(ftString, 0, 0, 'VARCHAR2(4000)');
  CheckType(ftWideString, 40, 0, 'NVARCHAR2(40)');
  CheckType(ftFixedChar, 8, 0, 'CHAR(8 CHAR)');
  CheckType(ftFixedWideChar, 2, 0, 'NCHAR(2)');
  CheckType(ftSmallint, 0, 0, 'NUMBER(5)');
  CheckType(ftInteger, 0, 0, 'NUMBER(10)');
  CheckType(ftWord, 0, 0, 'NUMBER(10)');
  CheckType(ftLargeint, 0, 0, 'NUMBER(19)');
  CheckType(ftBoolean, 0, 0, 'BOOLEAN');
  CheckType(ftFloat, 0, 0, 'BINARY_DOUBLE');
  CheckType(db.ftSingle, 0, 0, 'BINARY_FLOAT');
  CheckType(ftCurrency, 0, 0, 'NUMBER(19,4)');
  CheckType(ftBCD, 2, 15, 'NUMBER(15,2)');
  CheckType(ftFMTBcd, 0, 0, 'NUMBER');
  CheckType(ftDate, 0, 0, 'DATE');
  CheckType(ftTime, 0, 0, 'TIMESTAMP');
  CheckType(ftDateTime, 0, 0, 'TIMESTAMP');
  CheckType(ftOraInterval, 0, 0, 'INTERVAL DAY TO SECOND');
  CheckType(ftVarBytes, 16, 0, 'RAW(16)');
  CheckType(ftBlob, 0, 0, 'BLOB');
  CheckType(ftMemo, 0, 0, 'CLOB');
  CheckType(ftWideMemo, 0, 0, 'NCLOB');
  CheckType(ftGuid, 0, 0, 'CHAR(38)');
  FEngine.TargetVersion := '19';
  CheckType(ftBoolean, 0, 0, 'NUMBER(1)');
end;


procedure TTestDDOracleSQL.TestNativeTypes;

begin
  CheckNative('NUMBER(5)', ftSmallint, 0, 0);
  CheckNative('NUMBER(10)', ftInteger, 0, 0);
  CheckNative('NUMBER(19)', ftLargeint, 0, 0);
  CheckNative('NUMBER(20)', ftFMTBcd, 0, 20);
  CheckNative('NUMBER(15,2)', ftBCD, 2, 15);
  CheckNative('NUMBER(30,4)', ftFMTBcd, 4, 30);
  CheckNative('NUMBER', ftFMTBcd, 0, 0);
  CheckNative('NUMBER(*,0)', ftFMTBcd, 0, 38);
  CheckNative('FLOAT(126)', ftFloat, 0, 0);
  CheckNative('BINARY_DOUBLE', ftFloat, 0, 0);
  CheckNative('BINARY_FLOAT', db.ftSingle, 0, 0);
  CheckNative('VARCHAR2(10 BYTE)', ftString, 10, 0);
  CheckNative('VARCHAR2(100 CHAR)', ftString, 100, 0);
  CheckNative('NVARCHAR2(50)', ftWideString, 50, 0);
  CheckNative('CHAR(8 BYTE)', ftFixedChar, 8, 0);
  CheckNative('NCHAR(3)', ftFixedWideChar, 3, 0);
  CheckNative('DATE', ftDate, 0, 0);
  CheckNative('TIMESTAMP(6)', ftDateTime, 0, 0);
  CheckNative('TIMESTAMP(6) WITH TIME ZONE', ftDateTime, 0, 0);
  CheckNative('TIMESTAMP(3) WITH LOCAL TIME ZONE', ftDateTime, 0, 0);
  CheckNative('INTERVAL DAY(2) TO SECOND(6)', ftOraInterval, 0, 0);
  CheckNative('CLOB', ftMemo, 0, 0);
  CheckNative('NCLOB', ftWideMemo, 0, 0);
  CheckNative('LONG', ftMemo, 0, 0);
  CheckNative('BLOB', ftBlob, 0, 0);
  CheckNative('RAW(16)', ftVarBytes, 16, 0);
  CheckNative('BOOLEAN', ftBoolean, 0, 0);
  CheckNative('SDO_GEOMETRY', ftUnknown, 0, 0);
end;


procedure TTestDDOracleSQL.TestFieldDeclaration;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  lTable := AddTable('dd_order');
  lField := AddField(lTable, 'status', ftString, 10, 0, True);
  lField.DBDefault := '''new''';
  AssertEquals('Default and NOT NULL', 'ALTER TABLE dd_order ADD status VARCHAR2(10 CHAR) DEFAULT ''new'' NOT NULL',
    FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'name', ftString, 40);
  lField.Collation := 'BINARY_CI';
  AssertEquals('Collation after the type', 'ALTER TABLE dd_order ADD name VARCHAR2(40 CHAR) COLLATE BINARY_CI',
    FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'qty', ftInteger);
  lField.Constraint := 'qty > 0';
  AssertEquals('Field check', 'ALTER TABLE dd_order ADD qty NUMBER(10) CHECK (qty > 0)', FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'level', ftSmallint);
  AssertEquals('Reserved field name', 'ALTER TABLE dd_order ADD "level" NUMBER(5)', FEngine.AddFieldSQL(lField));
end;


procedure TTestDDOracleSQL.TestIdentity;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  lTable := AddTable('dd_audit_log');
  lField := AddField(lTable, 'id', ftLargeint, 0, 0, True);
  lField.IdentityKind := ikAlways;
  lField.IdentityStart := 1000;
  lField.IdentityIncrement := 5;
  AssertEquals('Always with options', 'ALTER TABLE dd_audit_log ADD id NUMBER(19) GENERATED ALWAYS AS IDENTITY'
    + ' (START WITH 1000 INCREMENT BY 5) NOT NULL', FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'id2', ftInteger, 0, 0, True);
  lField.IdentityKind := ikByDefault;
  lField.IdentityStart := 1;
  lField.IdentityIncrement := 1;
  AssertEquals('By default', 'ALTER TABLE dd_audit_log ADD id2 NUMBER(10) GENERATED BY DEFAULT ON NULL AS IDENTITY NOT NULL',
    FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'id3', ftAutoInc);
  AssertEquals('Auto-increment type', 'ALTER TABLE dd_audit_log ADD id3 NUMBER(10) GENERATED BY DEFAULT ON NULL AS IDENTITY',
    FEngine.AddFieldSQL(lField));
  lField.DBDefault := '0';
  AssertEquals('Identity wins over a default', 'ALTER TABLE dd_audit_log ADD id3 NUMBER(10)'
    + ' GENERATED BY DEFAULT ON NULL AS IDENTITY', FEngine.AddFieldSQL(lField));
end;


procedure TTestDDOracleSQL.TestIdentityBefore12c;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;
  lDDL, lProcedural: TStringList;

begin
  FEngine.TargetVersion := '11.2';
  lDDL := TStringList.Create;
  lProcedural := TStringList.Create;
  try
    lTable := AddTable('dd_t');
    lField := AddField(lTable, 'id', ftInteger, 0, 0, True);
    lField.IdentityKind := ikByDefault;
    AddField(lTable, 'name', ftString, 20);
    AssertEquals('No identity clause', 'ALTER TABLE dd_t ADD id NUMBER(10) NOT NULL', FEngine.AddFieldSQL(lField));
    FEngine.CreateTableExtraSQLStrings(lTable, lDDL, lProcedural);
    AssertEquals('One sequence', 1, lDDL.Count);
    AssertEquals('Sequence', 'CREATE SEQUENCE SEQ_DD_T_ID START WITH 1 INCREMENT BY 1', lDDL[0]);
    AssertEquals('One trigger', 1, lProcedural.Count);
    AssertEquals('Trigger fills the field when it is empty', 'CREATE OR REPLACE TRIGGER TRG_DD_T_ID BEFORE INSERT ON dd_t'
      + LineEnding + 'FOR EACH ROW' + LineEnding + 'WHEN (NEW.id IS NULL)' + LineEnding + 'BEGIN' + LineEnding
      + '  SELECT SEQ_DD_T_ID.NEXTVAL INTO :NEW.id FROM DUAL;' + LineEnding + 'END;', lProcedural[0]);
    lDDL.Clear;
    lProcedural.Clear;
    lTable := AddTable('dd_u');
    lField := AddField(lTable, 'id', ftLargeint, 0, 0, True);
    lField.IdentityKind := ikAlways;
    lField.IdentityStart := 100;
    lField.IdentityIncrement := 10;
    lField.SequenceName := 'my_seq';
    FEngine.CreateTableExtraSQLStrings(lTable, lDDL, lProcedural);
    AssertEquals('Named sequence with options', 'CREATE SEQUENCE my_seq START WITH 100 INCREMENT BY 10', lDDL[0]);
    AssertEquals('Trigger always fills the field', 'CREATE OR REPLACE TRIGGER TRG_DD_U_ID BEFORE INSERT ON dd_u'
      + LineEnding + 'FOR EACH ROW' + LineEnding + 'BEGIN' + LineEnding
      + '  SELECT my_seq.NEXTVAL INTO :NEW.id FROM DUAL;' + LineEnding + 'END;', lProcedural[0]);
    lDDL.Clear;
    lProcedural.Clear;
    lTable := AddTable('a_very_long_table_name_for_ids');
    AddField(lTable, 'identifier', ftInteger, 0, 0, True).IdentityKind := ikByDefault;
    FEngine.CreateTableExtraSQLStrings(lTable, lDDL, lProcedural);
    AssertEquals('Sequence name cut to 30 characters', 'CREATE SEQUENCE SEQ_A_VERY_LONG_TABLE_NAME_FOR START WITH 1 INCREMENT BY 1',
      lDDL[0]);
    lDDL.Clear;
    lProcedural.Clear;
    FEngine.TargetVersion := '23';
    FEngine.CreateTableExtraSQLStrings(lTable, lDDL, lProcedural);
    AssertEquals('No sequence with identity columns', 0, lDDL.Count);
    AssertEquals('No trigger with identity columns', 0, lProcedural.Count);
  finally
    lProcedural.Free;
    lDDL.Free;
  end;
end;


procedure TTestDDOracleSQL.TestSequenceField;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  lTable := AddTable('dd_t');
  lField := AddField(lTable, 'id', ftInteger, 0, 0, True);
  lField.IdentityKind := ikSequenceTrigger;
  lField.SequenceName := 'DD_SEQ';
  lField.DBDefault := 'DD_SEQ.NEXTVAL';
  AssertEquals('Sequence default', 'ALTER TABLE dd_t ADD id NUMBER(10) DEFAULT DD_SEQ.NEXTVAL NOT NULL',
    FEngine.AddFieldSQL(lField));
  lField := AddField(lTable, 'id2', ftInteger);
  lField.IdentityKind := ikSequenceTrigger;
  lField.SequenceName := 'DD_SEQ';
  AssertEquals('Filled by a trigger', 'ALTER TABLE dd_t ADD id2 NUMBER(10)', FEngine.AddFieldSQL(lField));
end;


procedure TTestDDOracleSQL.TestComputedField;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  lTable := AddTable('dd_product');
  lField := AddField(lTable, 'price_incl', ftBCD, 4, 16);
  lField.ComputedExpression := '(price * 1.21)';
  AssertEquals('Virtual column', 'ALTER TABLE dd_product ADD price_incl NUMBER(16,4) GENERATED ALWAYS AS'
    + ' (price * 1.21) VIRTUAL', FEngine.AddFieldSQL(lField));
  lField.ComputedStored := True;
  AssertEquals('Stored columns become virtual columns', 'ALTER TABLE dd_product ADD price_incl NUMBER(16,4)'
    + ' GENERATED ALWAYS AS (price * 1.21) VIRTUAL', FEngine.AddFieldSQL(lField));
end;


procedure TTestDDOracleSQL.TestNativeTypeName;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  lTable := AddTable('dd_t');
  lField := AddField(lTable, 'code', ftString, 10);
  lField.DBTypeName := 'VARCHAR2(10 BYTE)';
  AssertEquals('Native type ignored for another source dialect', 'ALTER TABLE dd_t ADD code VARCHAR2(10 CHAR)',
    FEngine.AddFieldSQL(lField));
  FDD.SourceDialect := 'Oracle';
  AssertEquals('Native type of the same dialect', 'ALTER TABLE dd_t ADD code VARCHAR2(10 BYTE)', FEngine.AddFieldSQL(lField));
  lField.Size := 20;
  AssertEquals('Stale native type', 'ALTER TABLE dd_t ADD code VARCHAR2(20 CHAR)', FEngine.AddFieldSQL(lField));
  FDD.SourceDialect := 'PostgreSQL';
  lField := AddField(lTable, 'shape', ftUnknown);
  lField.DBTypeName := 'SDO_GEOMETRY';
  AssertEquals('Native type without portable type', 'ALTER TABLE dd_t ADD shape SDO_GEOMETRY', FEngine.AddFieldSQL(lField));
end;


procedure TTestDDOracleSQL.TestUserTypes;

var
  lType: TDDUserTypeDef;
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  lType := FDD.UserTypes.AddUserType('dd_t_status');
  lType.Kind := utEnum;
  lType.Values.Add('new');
  lType.Values.Add('paid');
  lType.Values.Add('cancelled');
  AssertEquals('No enum types', '', FEngine.CreateUserTypeSQL(lType));
  AssertEquals('No enum type to drop', '', FEngine.DropUserTypeSQL(lType));
  lTable := AddTable('dd_order');
  lField := AddField(lTable, 'status', ftString, 0, 0, True);
  lField.DBTypeName := 'dd_t_status';
  AssertEquals('Enum field becomes a string with a check', 'ALTER TABLE dd_order ADD status VARCHAR2(9 CHAR) NOT NULL'
    + ' CHECK (status IN (''new'', ''paid'', ''cancelled''))', FEngine.AddFieldSQL(lField));
  lType := FDD.UserTypes.AddUserType('dd_t_point');
  lType.Kind := utComposite;
  lField := lType.Fields.AddField('x');
  lField.FieldType := ftInteger;
  lField := lType.Fields.AddField('y');
  lField.FieldType := ftInteger;
  AssertEquals('Object type', 'CREATE TYPE dd_t_point AS OBJECT (x NUMBER(10), y NUMBER(10))',
    FEngine.CreateUserTypeSQL(lType));
  AssertEquals('Drop object type', 'DROP TYPE dd_t_point', FEngine.DropUserTypeSQL(lType));
  lType.Kind := utAlias;
  AssertEquals('No alias types', '', FEngine.CreateUserTypeSQL(lType));
end;


procedure TTestDDOracleSQL.TestCreateTable;

var
  lTable: TDDTableDef;
  lSQL: string;

begin
  lTable := AddTable('dd_audit_log');
  with AddField(lTable, 'id', ftLargeint, 0, 0, True) do
    begin
    IdentityKind := ikAlways;
    IdentityStart := 1000;
    IdentityIncrement := 5;
    end;
  AddField(lTable, 'operation', ftFixedChar, 1, 0, True);
  lTable.PrimaryKeyConstraintName := 'pk_dd_audit_log';
  lTable.Indexes.AddIndex('pk_dd_audit_log').Fields := 'id';
  lTable.Indexes[0].Options := [ixPrimary, ixUnique];
  FEngine.TableDef := lTable;
  lSQL := FEngine.CreateTableSQL;
  AssertTrue('Table name: ' + lSQL, Pos('CREATE TABLE dd_audit_log (', lSQL) > 0);
  AssertTrue('Identity column: ' + lSQL, Pos('id NUMBER(19) GENERATED ALWAYS AS IDENTITY'
    + ' (START WITH 1000 INCREMENT BY 5) NOT NULL', lSQL) > 0);
  AssertTrue('Char column: ' + lSQL, Pos('operation CHAR(1 CHAR) NOT NULL', lSQL) > 0);
  lTable.Temporary := tmpGlobalPreserveRows;
  lSQL := FEngine.CreateTableSQL;
  AssertTrue('Global temporary table: ' + lSQL, Pos('CREATE GLOBAL TEMPORARY TABLE dd_audit_log (', lSQL) > 0);
  AssertTrue('Preserve rows: ' + lSQL, Pos(') ON COMMIT PRESERVE ROWS', lSQL) > 0);
  lTable.Temporary := tmpLocalDeleteRows;
  lSQL := FEngine.CreateTableSQL;
  AssertTrue('Local temporary table becomes global: ' + lSQL, Pos('CREATE GLOBAL TEMPORARY TABLE dd_audit_log (', lSQL) > 0);
  AssertTrue('Delete rows: ' + lSQL, Pos(') ON COMMIT DELETE ROWS', lSQL) > 0);
end;


procedure TTestDDOracleSQL.TestCreateSequence;

var
  lSeq: TDDSequenceDef;

begin
  lSeq := FDD.Sequences.AddSequence('dd_seq_invoice');
  lSeq.StartValue := 1000;
  lSeq.Increment := 10;
  AssertEquals('Start and increment', 'CREATE SEQUENCE dd_seq_invoice START WITH 1000 INCREMENT BY 10',
    FEngine.CreateSequenceSQL(lSeq));
  lSeq := FDD.Sequences.AddSequence('dd_seq_ticket');
  lSeq.StartValue := 1;
  lSeq.Increment := 1;
  lSeq.MinValue := 1;
  lSeq.MaxValue := 999999;
  lSeq.Cycle := True;
  lSeq.CacheSize := 5;
  AssertEquals('All options', 'CREATE SEQUENCE dd_seq_ticket START WITH 1 INCREMENT BY 1 MINVALUE 1 MAXVALUE 999999'
    + ' CYCLE CACHE 5', FEngine.CreateSequenceSQL(lSeq));
  lSeq.CacheSize := 1;
  lSeq.Cycle := False;
  lSeq.MinValue := 0;
  lSeq.MaxValue := 0;
  AssertEquals('Cache size 1 means no cache', 'CREATE SEQUENCE dd_seq_ticket START WITH 1 INCREMENT BY 1 NOCACHE',
    FEngine.CreateSequenceSQL(lSeq));
  lSeq.CacheSize := 0;
  lSeq.StartValue := -5;
  AssertEquals('Negative start gets a minimum', 'CREATE SEQUENCE dd_seq_ticket START WITH -5 INCREMENT BY 1 MINVALUE -5',
    FEngine.CreateSequenceSQL(lSeq));
  lSeq.StartValue := 100;
  lSeq.Increment := -1;
  AssertEquals('Descending sequence gets a maximum', 'CREATE SEQUENCE dd_seq_ticket START WITH 100 INCREMENT BY -1'
    + ' MAXVALUE 100', FEngine.CreateSequenceSQL(lSeq));
  lSeq.Increment := 10;
  AssertEquals('Restart after the current value', 'ALTER SEQUENCE dd_seq_ticket RESTART START WITH 60',
    FEngine.SetSequenceValueSQL(lSeq, 50));
end;


procedure TTestDDOracleSQL.TestCreateIndex;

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
  AssertEquals('Function-based index', 'CREATE INDEX ix_dd_customer_email_lower ON dd_customer (LOWER(email))',
    FEngine.CreateIndexSQL(lIndex));
  lIndex := lTable.Indexes.AddIndex('ix_dd_customer_mixed');
  lIndex.Fields := 'code;created_at';
  lIndex.DescFields := 'created_at';
  AssertEquals('Descending field', 'CREATE INDEX ix_dd_customer_mixed ON dd_customer (code, created_at DESC)',
    FEngine.CreateIndexSQL(lIndex));
  lIndex := lTable.Indexes.AddIndex('ux_dd_customer_code');
  lIndex.Options := [ixUnique, ixDescending];
  lIndex.Fields := 'code';
  AssertEquals('Unique descending', 'CREATE UNIQUE INDEX ux_dd_customer_code ON dd_customer (code DESC)',
    FEngine.CreateIndexSQL(lIndex));
  lIndex := lTable.Indexes.AddIndex('bx_dd_customer_active');
  lIndex.Fields := 'is_active';
  lIndex.IndexMethod := 'BITMAP';
  AssertEquals('Bitmap index', 'CREATE BITMAP INDEX bx_dd_customer_active ON dd_customer (is_active)',
    FEngine.CreateIndexSQL(lIndex));
  lIndex.WhereClause := 'is_active = 1';
  AssertEquals('No partial indexes', 'CREATE BITMAP INDEX bx_dd_customer_active ON dd_customer (is_active)',
    FEngine.CreateIndexSQL(lIndex));
  AssertEquals('Drop index', 'DROP INDEX bx_dd_customer_active', FEngine.DropIndexSQL(lIndex));
end;


procedure TTestDDOracleSQL.TestCreateForeignKey;

var
  lTable: TDDTableDef;
  lKey: TDDForeignKeyDef;

begin
  AddTable('dd_order');
  lTable := AddTable('dd_order_line');
  lKey := lTable.ForeignKeys.AddForeignKey('fk_dd_order_line_order');
  lKey.KeyFields := 'order_year;order_no';
  lKey.ReferencesTable := 'dd_order';
  lKey.ReferencedFields := 'order_year;order_no';
  lKey.OnDelete := faCascade;
  lKey.OnUpdate := faCascade;
  AssertEquals('Cascade, no ON UPDATE', 'ALTER TABLE dd_order_line ADD CONSTRAINT fk_dd_order_line_order'
    + ' FOREIGN KEY (order_year, order_no) REFERENCES dd_order (order_year, order_no) ON DELETE CASCADE',
    FEngine.CreateForeignKeySQL(lKey));
  lKey.OnDelete := faSetNull;
  lKey.Deferrable := dfInitiallyDeferred;
  lKey.MatchType := 'FULL';
  AssertEquals('Set null, deferred, no MATCH', 'ALTER TABLE dd_order_line ADD CONSTRAINT fk_dd_order_line_order'
    + ' FOREIGN KEY (order_year, order_no) REFERENCES dd_order (order_year, order_no) ON DELETE SET NULL'
    + ' DEFERRABLE INITIALLY DEFERRED', FEngine.CreateForeignKeySQL(lKey));
  lKey.OnDelete := faNoAction;
  lKey.Deferrable := dfInitiallyImmediate;
  AssertEquals('No action is the default', 'ALTER TABLE dd_order_line ADD CONSTRAINT fk_dd_order_line_order'
    + ' FOREIGN KEY (order_year, order_no) REFERENCES dd_order (order_year, order_no) DEFERRABLE',
    FEngine.CreateForeignKeySQL(lKey));
  lKey.OnDelete := faRestrict;
  lKey.Deferrable := dfNotDeferrable;
  AssertEquals('Restrict is the default', 'ALTER TABLE dd_order_line ADD CONSTRAINT fk_dd_order_line_order'
    + ' FOREIGN KEY (order_year, order_no) REFERENCES dd_order (order_year, order_no)',
    FEngine.CreateForeignKeySQL(lKey));
  AssertEquals('Drop foreign key', 'ALTER TABLE dd_order_line DROP CONSTRAINT fk_dd_order_line_order',
    FEngine.DropForeignKeySQL(lKey));
end;


procedure TTestDDOracleSQL.TestCreateConstraints;

var
  lTable: TDDTableDef;
  lCheck: TDDCheckConstraintDef;
  lUnique: TDDUniqueConstraintDef;

begin
  lTable := AddTable('dd_customer');
  lCheck := lTable.CheckConstraints.AddCheckConstraint('ck_dd_customer_code');
  lCheck.Expression := 'code = UPPER(code)';
  AssertEquals('Check', 'ALTER TABLE dd_customer ADD CONSTRAINT ck_dd_customer_code CHECK (code = UPPER(code))',
    FEngine.CreateCheckConstraintSQL(lCheck));
  lUnique := lTable.UniqueConstraints.AddUniqueConstraint('uq_dd_customer_code');
  lUnique.Fields := 'code;name';
  AssertEquals('Unique', 'ALTER TABLE dd_customer ADD CONSTRAINT uq_dd_customer_code UNIQUE (code, name)',
    FEngine.CreateUniqueConstraintSQL(lUnique));
  AssertEquals('Drop constraint', 'ALTER TABLE dd_customer DROP CONSTRAINT uq_dd_customer_code',
    FEngine.DropConstraintSQL('dd_customer', 'uq_dd_customer_code'));
end;


procedure TTestDDOracleSQL.TestCreateView;

var
  lView: TDDViewDef;

begin
  lView := FDD.Views.AddView('dd_v_order_total');
  lView.ColumnNames := 'order_year;order_no;line_total';
  lView.Source := 'SELECT order_year, order_no, SUM(quantity) FROM dd_order_line GROUP BY order_year, order_no;';
  AssertEquals('View with columns', 'CREATE OR REPLACE VIEW dd_v_order_total (order_year, order_no, line_total) AS'
    + LineEnding + 'SELECT order_year, order_no, SUM(quantity) FROM dd_order_line GROUP BY order_year, order_no',
    FEngine.CreateViewSQL(lView));
  lView.CheckOption := vcLocal;
  AssertEquals('Check option', 'CREATE OR REPLACE VIEW dd_v_order_total (order_year, order_no, line_total) AS'
    + LineEnding + 'SELECT order_year, order_no, SUM(quantity) FROM dd_order_line GROUP BY order_year, order_no'
    + LineEnding + 'WITH CHECK OPTION', FEngine.CreateViewSQL(lView));
  lView.Materialized := True;
  AssertEquals('Materialized view', 'CREATE MATERIALIZED VIEW dd_v_order_total (order_year, order_no, line_total) AS'
    + LineEnding + 'SELECT order_year, order_no, SUM(quantity) FROM dd_order_line GROUP BY order_year, order_no',
    FEngine.CreateViewSQL(lView));
  AssertEquals('Drop materialized view', 'DROP MATERIALIZED VIEW dd_v_order_total', FEngine.DropViewSQL(lView));
  lView.Materialized := False;
  AssertEquals('Drop view', 'DROP VIEW dd_v_order_total', FEngine.DropViewSQL(lView));
end;


procedure TTestDDOracleSQL.TestCreateProcedure;

var
  lProc: TDDProcedureDef;
  lParam: TDDProcedureParamDef;

begin
  lProc := FDD.Procedures.AddProcedure('dd_p_add_line');
  lProc.Kind := pkProcedure;
  lParam := lProc.Params.AddParam('a_order_year');
  lParam.FieldType := ftSmallint;
  lParam := lProc.Params.AddParam('a_product_code');
  lParam.FieldType := ftFixedChar;
  lParam.Size := 8;
  lParam := lProc.Params.AddParam('a_total');
  lParam.FieldType := ftBCD;
  lParam.Size := 2;
  lParam.Precision := 15;
  lParam.Direction := pdInOut;
  lParam := lProc.Params.AddParam('a_note');
  lParam.FieldType := ftString;
  lParam.Size := 40;
  lParam.DefaultValue := '''none''';
  lProc.Body := 'BEGIN' + LineEnding + '  NULL;' + LineEnding + 'END;';
  AssertEquals('Procedure, parameter types without size', 'CREATE OR REPLACE PROCEDURE dd_p_add_line'
    + ' (a_order_year IN NUMBER, a_product_code IN CHAR, a_total IN OUT NUMBER, a_note IN VARCHAR2 DEFAULT ''none'')'
    + LineEnding + 'AS' + LineEnding + 'BEGIN' + LineEnding + '  NULL;' + LineEnding + 'END;',
    FEngine.CreateProcedureSQL(lProc));
  FDD.SourceDialect := 'Oracle';
  lProc.Params.Clear;
  lParam := lProc.Params.AddParam('a_stamp');
  lParam.FieldType := ftDateTime;
  lParam.DBTypeName := 'TIMESTAMP(6) WITH TIME ZONE';
  lParam.Direction := pdOut;
  lProc.Body := '  v NUMBER;' + LineEnding + 'BEGIN' + LineEnding + '  a_stamp := SYSTIMESTAMP;' + LineEnding + 'END;';
  AssertEquals('Native parameter type, declarations in the body', 'CREATE OR REPLACE PROCEDURE dd_p_add_line'
    + ' (a_stamp OUT TIMESTAMP WITH TIME ZONE)' + LineEnding + 'AS' + LineEnding + '  v NUMBER;' + LineEnding
    + 'BEGIN' + LineEnding + '  a_stamp := SYSTIMESTAMP;' + LineEnding + 'END;', FEngine.CreateProcedureSQL(lProc));
  lProc.Params.Clear;
  lProc.Body := '';
  AssertEquals('No parameters, empty body', 'CREATE OR REPLACE PROCEDURE dd_p_add_line' + LineEnding + 'AS'
    + LineEnding + 'BEGIN' + LineEnding + '  NULL;' + LineEnding + 'END;', FEngine.CreateProcedureSQL(lProc));
  AssertEquals('Drop procedure', 'DROP PROCEDURE dd_p_add_line', FEngine.DropProcedureSQL(lProc));
end;


procedure TTestDDOracleSQL.TestCreateFunction;

var
  lProc: TDDProcedureDef;
  lParam: TDDProcedureParamDef;

begin
  lProc := FDD.Procedures.AddProcedure('dd_f_order_total');
  lProc.Kind := pkFunction;
  lProc.ReturnFieldType := ftBCD;
  lProc.ReturnType := 'NUMERIC(15,2)';
  lProc.Deterministic := True;
  lParam := lProc.Params.AddParam('a_order_no');
  lParam.FieldType := ftInteger;
  lParam := lProc.Params.AddParam('a_flag');
  lParam.FieldType := ftBoolean;
  lProc.Body := 'BEGIN' + LineEnding + '  RETURN 0;' + LineEnding + 'END;';
  AssertEquals('Function from another dialect', 'CREATE OR REPLACE FUNCTION dd_f_order_total'
    + ' (a_order_no IN NUMBER, a_flag IN BOOLEAN) RETURN NUMBER DETERMINISTIC' + LineEnding + 'AS' + LineEnding
    + 'BEGIN' + LineEnding + '  RETURN 0;' + LineEnding + 'END;', FEngine.CreateProcedureSQL(lProc));
  FDD.SourceDialect := 'Oracle';
  lProc.ReturnType := 'VARCHAR2';
  lProc.ReturnFieldType := ftString;
  lProc.Deterministic := False;
  lProc.Body := '';
  AssertEquals('Native return type, empty body', 'CREATE OR REPLACE FUNCTION dd_f_order_total'
    + ' (a_order_no IN NUMBER, a_flag IN BOOLEAN) RETURN VARCHAR2' + LineEnding + 'AS' + LineEnding
    + 'BEGIN' + LineEnding + '  RETURN NULL;' + LineEnding + 'END;', FEngine.CreateProcedureSQL(lProc));
  AssertEquals('Drop function', 'DROP FUNCTION dd_f_order_total', FEngine.DropProcedureSQL(lProc));
end;


procedure TTestDDOracleSQL.TestCreateTrigger;

var
  lTrigger: TDDTriggerDef;

begin
  lTrigger := FDD.Triggers.AddTrigger('dd_tr_order_line_audit', 'dd_order_line');
  lTrigger.Timing := trAfter;
  lTrigger.Events := [teInsert, teUpdate, teDelete];
  lTrigger.Body := 'BEGIN' + LineEnding + '  NULL;' + LineEnding + 'END;';
  AssertEquals('Row trigger', 'CREATE OR REPLACE TRIGGER dd_tr_order_line_audit AFTER INSERT OR UPDATE OR DELETE'
    + ' ON dd_order_line' + LineEnding + 'FOR EACH ROW' + LineEnding + 'BEGIN' + LineEnding + '  NULL;' + LineEnding
    + 'END;', FEngine.CreateTriggerSQL(lTrigger));
  AssertEquals('Drop trigger', 'DROP TRIGGER dd_tr_order_line_audit', FEngine.DropTriggerSQL(lTrigger));
  lTrigger := FDD.Triggers.AddTrigger('dd_tr_product_stock', 'dd_product');
  lTrigger.Timing := trBefore;
  lTrigger.Events := [teUpdate];
  lTrigger.UpdateFields := 'stock;price';
  lTrigger.WhenClause := '(NEW.stock < 0)';
  lTrigger.Active := False;
  lTrigger.Body := 'BEGIN' + LineEnding + '  RAISE_APPLICATION_ERROR(-20001, ''Negative'');' + LineEnding + 'END;';
  AssertEquals('Columns, disabled, condition', 'CREATE OR REPLACE TRIGGER dd_tr_product_stock BEFORE UPDATE OF stock,'
    + ' price ON dd_product' + LineEnding + 'FOR EACH ROW' + LineEnding + 'DISABLE' + LineEnding + 'WHEN (NEW.stock < 0)'
    + LineEnding + 'BEGIN' + LineEnding + '  RAISE_APPLICATION_ERROR(-20001, ''Negative'');' + LineEnding + 'END;',
    FEngine.CreateTriggerSQL(lTrigger));
  lTrigger.Active := True;
  lTrigger.ForEachRow := False;
  lTrigger.WhenClause := '';
  lTrigger.UpdateFields := '';
  lTrigger.Events := [teDelete];
  lTrigger.Timing := trAfter;
  lTrigger.Body := '';
  AssertEquals('Statement trigger with an empty body', 'CREATE OR REPLACE TRIGGER dd_tr_product_stock AFTER DELETE'
    + ' ON dd_product' + LineEnding + 'BEGIN' + LineEnding + '  NULL;' + LineEnding + 'END;',
    FEngine.CreateTriggerSQL(lTrigger));
  lTrigger := FDD.Triggers.AddTrigger('dd_tr_logon');
  lTrigger.Timing := trAfter;
  lTrigger.Events := [teConnect];
  lTrigger.Body := 'BEGIN NULL; END;';
  AssertEquals('Schema trigger', 'CREATE OR REPLACE TRIGGER dd_tr_logon AFTER LOGON ON SCHEMA' + LineEnding
    + 'BEGIN NULL; END;', FEngine.CreateTriggerSQL(lTrigger));
  lTrigger := FDD.Triggers.AddTrigger('dd_tr_compound', 'dd_product');
  lTrigger.Events := [teInsert];
  lTrigger.Body := 'COMPOUND TRIGGER' + LineEnding + 'END dd_tr_compound;';
  AssertEquals('Compound trigger', 'CREATE OR REPLACE TRIGGER dd_tr_compound FOR INSERT ON dd_product' + LineEnding
    + 'COMPOUND TRIGGER' + LineEnding + 'END dd_tr_compound;', FEngine.CreateTriggerSQL(lTrigger));
end;


procedure TTestDDOracleSQL.TestComments;

begin
  AssertEquals('Table', 'COMMENT ON TABLE dd_customer IS ''Customers''',
    FEngine.CreateCommentSQL(otTable, 'dd_customer', 'Customers'));
  AssertEquals('Table in a schema', 'COMMENT ON TABLE fpc.dd_audit_log IS ''Log''',
    FEngine.CreateCommentSQL(otTable, 'fpc.dd_audit_log', 'Log'));
  AssertEquals('View', 'COMMENT ON TABLE dd_v IS ''V''', FEngine.CreateCommentSQL(otViewDef, 'dd_v', 'V'));
  AssertEquals('Column', 'COMMENT ON COLUMN dd_customer.name IS ''Customer''''s name''',
    FEngine.CreateCommentSQL(otField, 'dd_customer.name', 'Customer''s name'));
  AssertEquals('Empty comment removes it', 'COMMENT ON TABLE dd_customer IS ''''',
    FEngine.CreateCommentSQL(otTable, 'dd_customer', ''));
  AssertEquals('No sequence comments', '', FEngine.CreateCommentSQL(otSequenceDef, 'dd_seq', 'S'));
  AssertEquals('No procedure comments', '', FEngine.CreateCommentSQL(otProcedureDef, 'dd_p', 'P'));
  AssertEquals('No constraint comments', '', FEngine.CreateCommentSQL(otCheckConstraintDef, 'dd_product.ck', 'C'));
end;


procedure TTestDDOracleSQL.TestGrants;

var
  lGrant: TDDGrantDef;

begin
  lGrant := FDD.Grants.AddGrant(otTable, 'dd_customer', 'dd_r_reader');
  lGrant.Privileges := [gpSelect];
  AssertEquals('Table', 'GRANT SELECT ON dd_customer TO dd_r_reader', FEngine.CreateGrantSQL(lGrant));
  AssertEquals('Revoke', 'REVOKE SELECT ON dd_customer FROM dd_r_reader', FEngine.RevokeGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otProcedureDef, 'dd_p_add_line', 'dd_r_reader');
  lGrant.Privileges := [gpExecute];
  AssertEquals('Procedure without object kind', 'GRANT EXECUTE ON dd_p_add_line TO dd_r_reader',
    FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otSequenceDef, 'dd_seq', 'PUBLIC');
  lGrant.Privileges := [gpSelect, gpAlter, gpUsage];
  lGrant.WithGrantOption := True;
  AssertEquals('Sequence to PUBLIC, unknown privilege left out', 'GRANT SELECT, ALTER ON dd_seq TO PUBLIC'
    + ' WITH GRANT OPTION', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otSchemaDef, 'dd_extra', 'dd_r_reader');
  lGrant.Privileges := [gpUsage];
  AssertEquals('No statement without an Oracle privilege', '', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otTable, 'dd_audit_log', 'dd_r_reader');
  lGrant.Privileges := [gpInsert, gpUpdate];
  lGrant.FieldNames := 'table_name;operation';
  AssertEquals('Column grant', 'GRANT INSERT (table_name, operation), UPDATE (table_name, operation)'
    + ' ON dd_audit_log TO dd_r_reader', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otTable, 'dd_order', 'dd_r_writer');
  AssertEquals('All privileges', 'GRANT ALL PRIVILEGES ON dd_order TO dd_r_writer', FEngine.CreateGrantSQL(lGrant));
  lGrant := FDD.Grants.AddGrant(otRoleDef, 'dd_r_reader', 'fpc');
  lGrant.WithGrantOption := True;
  AssertEquals('Role', 'GRANT dd_r_reader TO fpc WITH ADMIN OPTION', FEngine.CreateGrantSQL(lGrant));
  AssertEquals('Revoke role', 'REVOKE dd_r_reader FROM fpc', FEngine.RevokeGrantSQL(lGrant));
  AssertEquals('Create role', 'CREATE ROLE dd_r_reader', FEngine.CreateRoleSQL(FDD.Roles.AddRole('dd_r_reader')));
end;


procedure TTestDDOracleSQL.TestAlterTable;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  lTable := AddTable('dd_customer');
  lField := AddField(lTable, 'email', ftString, 250, 0, True);
  AssertEquals('Add', 'ALTER TABLE dd_customer ADD email VARCHAR2(250 CHAR) NOT NULL', FEngine.AddFieldSQL(lField));
  AssertEquals('Type', 'ALTER TABLE dd_customer MODIFY (email VARCHAR2(250 CHAR))', FEngine.AlterFieldTypeSQL(lField));
  AssertEquals('Not null', 'ALTER TABLE dd_customer MODIFY (email NOT NULL)', FEngine.AlterFieldNullSQL(lField));
  lField.Required := False;
  AssertEquals('Null', 'ALTER TABLE dd_customer MODIFY (email NULL)', FEngine.AlterFieldNullSQL(lField));
  lField.DBDefault := '''x''';
  AssertEquals('Default', 'ALTER TABLE dd_customer MODIFY (email DEFAULT ''x'')', FEngine.AlterFieldDefaultSQL(lField));
  lField.DBDefault := '';
  AssertEquals('Drop default', 'ALTER TABLE dd_customer MODIFY (email DEFAULT NULL)', FEngine.AlterFieldDefaultSQL(lField));
  AssertEquals('Rename field', 'ALTER TABLE dd_customer RENAME COLUMN email TO email_address',
    FEngine.RenameFieldSQL(lField, 'email_address'));
  AssertEquals('Drop field', 'ALTER TABLE dd_customer DROP COLUMN email', FEngine.DropFieldSQL(lField));
  AssertEquals('Rename table', 'ALTER TABLE dd_customer RENAME TO dd_client', FEngine.RenameTableSQL(lTable, 'dd_client'));
end;


procedure TTestDDOracleSQL.TestDrops;

begin
  AssertEquals('Table', 'DROP TABLE dd_audit_log', FEngine.DropTableSQL(AddTable('dd_audit_log')));
  AssertEquals('Sequence', 'DROP SEQUENCE dd_seq', FEngine.DropSequenceSQL(FDD.Sequences.AddSequence('dd_seq')));
  AssertEquals('Role', 'DROP ROLE dd_r_reader', FEngine.DropRoleSQL(FDD.Roles.AddRole('dd_r_reader')));
end;


procedure TTestDDOracleSQL.TestUnsupportedObjects;

begin
  AssertEquals('No domains', '', FEngine.CreateDomainSQL(FDD.Domains.AddDomain('dd_d_code')));
  AssertEquals('No domain to drop', '', FEngine.DropDomainSQL(FDD.Domains[0]));
  AssertEquals('No schemas', '', FEngine.CreateSchemaSQL(FDD.Schemas.AddSchema('dd_extra')));
  AssertEquals('No schema to drop', '', FEngine.DropSchemaSQL(FDD.Schemas[0]));
  AssertEquals('No exceptions', '', FEngine.CreateExceptionSQL(FDD.Exceptions.AddException('dd_e')));
end;


procedure TTestDDOracleSQL.TestScriptTerminators;

var
  lBuilder: TDDScriptBuilder;
  lScript: TStringList;
  lTable: TDDTableDef;
  lProc: TDDProcedureDef;
  lText: string;
  lIndex, lSlashes: Integer;

begin
  lTable := AddTable('dd_t');
  AddField(lTable, 'id', ftInteger, 0, 0, True);
  lProc := FDD.Procedures.AddProcedure('dd_p');
  lProc.Body := 'BEGIN' + LineEnding + '  NULL;' + LineEnding + 'END;';
  with FDD.Triggers.AddTrigger('dd_tr', 'dd_t') do
    begin
    Timing := trBefore;
    Events := [teInsert];
    Body := 'BEGIN' + LineEnding + '  NULL;' + LineEnding + 'END;';
    end;
  lScript := TStringList.Create;
  lBuilder := TDDScriptBuilder.Create(nil);
  try
    lBuilder.Dictionary := FDD;
    lBuilder.Engine := FEngine;
    lBuilder.CreateScript(lScript);
    lText := lScript.Text;
    AssertTrue('Table ends with a semicolon: ' + lText, Pos(')' + ';' + LineEnding, lText) > 0);
    AssertTrue('Procedure ends with a slash line: ' + lText,
      Pos('CREATE OR REPLACE PROCEDURE dd_p' + LineEnding + 'AS' + LineEnding + 'BEGIN' + LineEnding + '  NULL;'
        + LineEnding + 'END;' + LineEnding + '/' + LineEnding, lText) > 0);
    AssertTrue('Trigger ends with a slash line: ' + lText,
      Pos('END;' + LineEnding + '/' + LineEnding, Copy(lText, Pos('TRIGGER dd_tr', lText), Length(lText))) > 0);
    AssertTrue('No SET TERM: ' + lText, Pos('SET TERM', lText) = 0);
    lSlashes := 0;
    for lIndex := 0 to lScript.Count - 1 do
      if lScript[lIndex] = '/' then
        Inc(lSlashes);
    AssertEquals('One slash line per procedural statement', 2, lSlashes);
  finally
    lBuilder.Free;
    lScript.Free;
  end;
end;


{ TTestDDOracleImport }

function TTestDDOracleImport.Connector: TSQLDBConnector;

begin
  Result := DBConnector as TSQLDBConnector;
end;


procedure TTestDDOracleImport.CheckOracle;

begin
  if SQLServerType <> ssOracle then
    Ignore('Oracle import tests need an Oracle connection');
end;


procedure TTestDDOracleImport.SetUp;

begin
  inherited SetUp;
  FExtraDrops := TStringList.Create;
  FDD := TFPDataDictionary.Create;
  if SQLServerType <> ssOracle then
    Exit;
  with Connector do
    LoadDDFixture(Connection, Transaction, SQLServerType);
  FEngine := TSQLDBOracleDDEngine.Create(nil);
  FEngine.AttachConnection(Connector.Connection, Connector.Transaction);
end;


procedure TTestDDOracleImport.TearDown;

var
  lIndex: Integer;

begin
  FreeAndNil(FEngine);
  if SQLServerType = ssOracle then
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


procedure TTestDDOracleImport.ExecSQL(const aSQL: string);

begin
  with Connector do
    begin
    if not Transaction.Active then
      Transaction.StartTransaction;
    Connection.ExecuteDirect(aSQL, Transaction);
    Transaction.Commit;
    end;
end;


procedure TTestDDOracleImport.CreateExtra(const aCreateSQL, aDropSQL: string);

begin
  FExtraDrops.Add(aDropSQL);
  ExecSQL(aCreateSQL);
end;


procedure TTestDDOracleImport.Import(aOptions: TDDImportOptions);

begin
  FDD.Clear;
  FEngine.ImportDatadict(FDD, aOptions, False);
end;


procedure TTestDDOracleImport.DoCompareValue(aSender: TObject; const aPath, aPropName: string; aExpected,
  aActual: TObject; const aExpectedValue, aActualValue: string; var aEqual: Boolean);

begin
  if aEqual then
    Exit;
  if TDDDictionaryComparer(aSender).SourceProperties.IndexOf(aPropName) >= 0 then
    aEqual := OracleNormalizeExpression(aExpectedValue) = OracleNormalizeExpression(aActualValue);
end;


// True if the item belongs to the fixture or to the extra test objects: its name starts with dd_.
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
  else
    Exit(True);
  Result := SameText(Copy(lName, 1, 3), 'dd_');
end;


// Remove the objects of other tests sharing the schema.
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
  Prune(aDD.Views);
  Prune(aDD.Procedures);
  Prune(aDD.Triggers);
  Prune(aDD.Roles);
  Prune(aDD.Grants);
end;


procedure TTestDDOracleImport.DoIgnoreItem(aSender: TObject; const aPath: string; aItem: TCollectionItem;
  aMissing: Boolean; var aIgnore: Boolean);

begin
  if not (aIgnore or aMissing) and (Pos('].', aPath) = 0) then
    aIgnore := not IsFixtureItem(aItem);
end;


procedure TTestDDOracleImport.TestImportMatchesReference;

var
  lExpected: TFPDataDictionary;
  lComparer: TDDDictionaryComparer;

begin
  CheckOracle;
  Import;
  lExpected := TFPDataDictionary.Create;
  lComparer := TDDDictionaryComparer.Create;
  try
    BuildDDReference(lExpected, ssOracle);
    lComparer.AddImportIgnores(ssOracle);
    lComparer.OnCompareValue := @DoCompareValue;
    lComparer.OnIgnoreItem := @DoIgnoreItem;
    AssertDictionariesEqual('Import of the Oracle fixture', lExpected, FDD, lComparer);
  finally
    lComparer.Free;
    lExpected.Free;
  end;
end;


procedure TTestDDOracleImport.TestSourceInfo;

var
  lEngine: TFPDDSQLEngine;

begin
  CheckOracle;
  Import([ioTables, ioFields]);
  AssertEquals('Source dialect', 'Oracle', FDD.SourceDialect);
  AssertTrue('Source version is a number: ' + FDD.SourceVersion,
    (FDD.SourceVersion <> '') and (FDD.SourceVersion[1] in ['1'..'9']) and (Pos(' ', FDD.SourceVersion) = 0));
  AssertEquals('Engine reports the same version', FDD.SourceVersion, FEngine.ServerVersion);
  AssertEquals('Base class reports the version', FDD.SourceVersion, TFPDDEngine(FEngine).ServerVersion);
  lEngine := FEngine.CreateSQLEngine;
  try
    AssertTrue('Target version of the SQL engine: ' + lEngine.TargetVersion,
      (lEngine.TargetVersion <> '') and (Pos(Copy(lEngine.TargetVersion, 1, Pos('.', lEngine.TargetVersion)),
      FDD.SourceVersion) = 1));
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDOracleImport.TestFields;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  CheckOracle;
  Import;
  lTable := FDD.Tables.TableByName('dd_customer');
  AssertEquals('Names as stored', 'DD_CUSTOMER', lTable.TableName);
  AssertEquals('Primary key name', 'PK_DD_CUSTOMER', lTable.PrimaryKeyConstraintName);
  AssertEquals('Not temporary', Ord(tmpNone), Ord(lTable.Temporary));
  lField := lTable.Fields.FieldByName('id');
  AssertEquals('Identity by default', Ord(ikByDefault), Ord(lField.IdentityKind));
  AssertEquals('Identity start', 1, lField.IdentityStart);
  AssertEquals('Identity sequence is not a default', '', lField.DBDefault);
  lField := lTable.Fields.FieldByName('name');
  AssertEquals('Character semantics', 'VARCHAR2(100 CHAR)', lField.DBTypeName);
  AssertEquals('Size in characters', 100, lField.Size);
  AssertEquals('No default collation', '', lField.Collation);
  lField := lTable.Fields.FieldByName('code');
  AssertEquals('Byte semantics', 'VARCHAR2(10 BYTE)', lField.DBTypeName);
  AssertTrue('Required', lField.Required);
  lField := lTable.Fields.FieldByName('is_active');
  AssertEquals('Boolean', FieldTypeNames[ftBoolean], FieldTypeNames[lField.FieldType]);
  AssertEquals('Boolean default', 'TRUE', lField.DBDefault);
  lField := lTable.Fields.FieldByName('updated_at');
  AssertEquals('Time zone type', 'TIMESTAMP(6) WITH TIME ZONE', lField.DBTypeName);
  AssertEquals('Time zone portable type', FieldTypeNames[ftDateTime], FieldTypeNames[lField.FieldType]);
  AssertFalse('Nullable', lField.Required);
  AssertEquals('CLOB', FieldTypeNames[ftMemo], FieldTypeNames[lTable.Fields.FieldByName('notes').FieldType]);
  lField := FDD.Tables.TableByName('dd_audit_log').Fields.FieldByName('id');
  AssertEquals('Identity always', Ord(ikAlways), Ord(lField.IdentityKind));
  AssertEquals('Identity start value', 1000, lField.IdentityStart);
  AssertEquals('Identity increment', 5, lField.IdentityIncrement);
  AssertEquals('NUMBER(19)', FieldTypeNames[ftLargeint], FieldTypeNames[lField.FieldType]);
  lTable := FDD.Tables.TableByName('dd_product');
  lField := lTable.Fields.FieldByName('price_incl');
  AssertEquals('Virtual column expression without quotes', 'PRICE*1.21', lField.ComputedExpression);
  AssertFalse('Virtual columns are not stored', lField.ComputedStored);
  AssertEquals('Virtual column has no default', '', lField.DBDefault);
  AssertEquals('Virtual column type', 'NUMBER(16,4)', lField.DBTypeName);
  AssertEquals('BINARY_DOUBLE', FieldTypeNames[ftFloat], FieldTypeNames[lTable.Fields.FieldByName('weight').FieldType]);
  AssertEquals('BINARY_FLOAT', FieldTypeNames[db.ftSingle],
    FieldTypeNames[lTable.Fields.FieldByName('weight_ratio').FieldType]);
  AssertEquals('DATE', FieldTypeNames[ftDate], FieldTypeNames[lTable.Fields.FieldByName('available_from').FieldType]);
  AssertEquals('BLOB', FieldTypeNames[ftBlob], FieldTypeNames[lTable.Fields.FieldByName('photo').FieldType]);
  AssertEquals('Fixed char', 'CHAR(8 BYTE)', lTable.Fields.FieldByName('product_code').DBTypeName);
  lTable := FDD.Tables.TableByName('dd_order');
  AssertEquals('Function default', 'TRUNC(SYSDATE)', lTable.Fields.FieldByName('order_date').DBDefault);
  AssertEquals('String default', '''new''', lTable.Fields.FieldByName('status').DBDefault);
  AssertEquals('Field order', 'ORDER_YEAR', lTable.Fields[0].FieldName);
end;


procedure TTestDDOracleImport.TestIndexes;

var
  lTable: TDDTableDef;
  lIndex: TDDIndexDef;

begin
  CheckOracle;
  Import;
  lTable := FDD.Tables.TableByName('dd_customer');
  AssertEquals('Indexes without LOB indexes', 4, lTable.Indexes.Count);
  lIndex := lTable.Indexes.FindIndex('pk_dd_customer');
  AssertNotNull('Primary key index', lIndex);
  AssertTrue('Primary key options', lIndex.Options = [ixPrimary, ixUnique]);
  AssertEquals('Primary key constraint', 'PK_DD_CUSTOMER', lIndex.ConstraintName);
  AssertEquals('Primary key field', 'ID', lIndex.Fields);
  lIndex := lTable.Indexes.FindIndex('uq_dd_customer_code');
  AssertNotNull('Unique constraint index', lIndex);
  AssertTrue('Unique constraint index options', lIndex.Options = [ixUnique]);
  AssertEquals('Unique constraint name', 'UQ_DD_CUSTOMER_CODE', lIndex.ConstraintName);
  lIndex := lTable.Indexes.FindIndex('ix_dd_customer_email_lower');
  AssertTrue('Function-based index', lIndex.Options = [ixExpression]);
  AssertEquals('Expression without quotes', 'LOWER(EMAIL)', lIndex.Expression);
  AssertEquals('No fields', '', lIndex.Fields);
  lTable := FDD.Tables.TableByName('dd_order');
  lIndex := lTable.Indexes.FindIndex('ix_dd_order_date_desc');
  AssertTrue('Descending index', lIndex.Options = [ixDescending]);
  AssertEquals('Descending field', 'ORDER_DATE', lIndex.Fields);
  AssertEquals('Descending fields', 'ORDER_DATE', lIndex.DescFields);
  lIndex := lTable.Indexes.FindIndex('ix_dd_order_customer_date');
  AssertEquals('Composite index', 'CUSTOMER_ID;ORDER_DATE', lIndex.Fields);
  AssertEquals('B-tree index method', '', lIndex.IndexMethod);
  lIndex := FDD.Tables.TableByName('dd_product').Indexes.FindIndex('ux_dd_product_description');
  AssertTrue('Unique index', lIndex.Options = [ixUnique]);
  AssertEquals('Unique index has no constraint', '', lIndex.ConstraintName);
end;


procedure TTestDDOracleImport.TestForeignKeys;

var
  lTable: TDDTableDef;
  lKey: TDDForeignKeyDef;

begin
  CheckOracle;
  Import;
  lTable := FDD.Tables.TableByName('dd_order_line');
  AssertEquals('Foreign keys', 2, lTable.ForeignKeys.Count);
  lKey := lTable.ForeignKeys.ForeignKeyByName('fk_dd_order_line_order');
  AssertEquals('Key fields', 'ORDER_YEAR;ORDER_NO', lKey.KeyFields);
  AssertEquals('Referenced table', 'DD_ORDER', lKey.ReferencesTable);
  AssertEquals('Referenced fields', 'ORDER_YEAR;ORDER_NO', lKey.ReferencedFields);
  AssertEquals('On delete cascade', Ord(faCascade), Ord(lKey.OnDelete));
  AssertEquals('No update action', Ord(faNoAction), Ord(lKey.OnUpdate));
  AssertEquals('Not deferrable', Ord(dfNotDeferrable), Ord(lKey.Deferrable));
  lKey := lTable.ForeignKeys.ForeignKeyByName('fk_dd_order_line_product');
  AssertEquals('On delete set null', Ord(faSetNull), Ord(lKey.OnDelete));
  lKey := FDD.Tables.TableByName('dd_order').ForeignKeys.ForeignKeyByName('fk_dd_order_customer');
  AssertEquals('No delete action', Ord(faNoAction), Ord(lKey.OnDelete));
end;


procedure TTestDDOracleImport.TestConstraints;

var
  lTable: TDDTableDef;

begin
  CheckOracle;
  Import;
  lTable := FDD.Tables.TableByName('dd_customer');
  AssertEquals('Checks without the NOT NULL checks', 3, lTable.CheckConstraints.Count);
  AssertEquals('Check text as written', 'code = UPPER(code)',
    lTable.CheckConstraints.FindCheckConstraint('ck_dd_customer_code').Expression);
  AssertEquals('Unique constraints', 1, lTable.UniqueConstraints.Count);
  AssertEquals('Unique fields', 'CODE', lTable.UniqueConstraints[0].Fields);
  lTable := FDD.Tables.TableByName('dd_order_line');
  AssertEquals('Two checks', 2, lTable.CheckConstraints.Count);
end;


procedure TTestDDOracleImport.TestSequences;

var
  lSeq: TDDSequenceDef;
  lIndex: Integer;

begin
  CheckOracle;
  Import;
  for lIndex := 0 to FDD.Sequences.Count - 1 do
    AssertFalse('No identity sequences: ' + FDD.Sequences[lIndex].SequenceName,
      Pos('ISEQ$$', FDD.Sequences[lIndex].SequenceName) = 1);
  lSeq := FDD.Sequences.SequenceByName('dd_seq_invoice');
  AssertEquals('Start', 1000, lSeq.StartValue);
  AssertEquals('Increment', 10, lSeq.Increment);
  AssertEquals('Current value before the first use', 990, lSeq.CurrentValue);
  AssertEquals('Default minimum', 0, lSeq.MinValue);
  AssertEquals('Default maximum', 0, lSeq.MaxValue);
  AssertEquals('Default cache', 0, lSeq.CacheSize);
  AssertFalse('No cycle', lSeq.Cycle);
  lSeq := FDD.Sequences.SequenceByName('dd_seq_ticket');
  AssertEquals('Maximum', 999999, lSeq.MaxValue);
  AssertEquals('Cache', 5, lSeq.CacheSize);
  AssertTrue('Cycle', lSeq.Cycle);
end;


procedure TTestDDOracleImport.TestViews;

var
  lView: TDDViewDef;

begin
  CheckOracle;
  Import;
  lView := FDD.Views.ViewByName('dd_v_order_total');
  AssertEquals('Columns', 'ORDER_YEAR;ORDER_NO;CUSTOMER_ID;LINE_TOTAL', lView.ColumnNames);
  AssertTrue('Source as written: ' + lView.Source, Pos('SELECT o.order_year, o.order_no', lView.Source) = 1);
  AssertFalse('Not materialized', lView.Materialized);
  AssertEquals('No check option', Ord(vcNone), Ord(lView.CheckOption));
  AssertEquals('Source dialect', 'Oracle', lView.SourceDialect);
  AssertEquals('View fields', 4, lView.Fields.Count);
  AssertEquals('View field type', FieldTypeNames[ftSmallint], FieldTypeNames[lView.Fields[0].FieldType]);
  AssertEquals('View comment', 'Order totals per customer', FDD.Views.ViewByName('dd_v_customer_total').Comment);
end;


procedure TTestDDOracleImport.TestRoutines;

var
  lProc: TDDProcedureDef;

begin
  CheckOracle;
  Import;
  lProc := FDD.Procedures.ProcedureByName('dd_p_add_line');
  AssertEquals('Procedure', Ord(pkProcedure), Ord(lProc.Kind));
  AssertEquals('Parameters', 4, lProc.Params.Count);
  AssertEquals('Parameter name', 'A_ORDER_YEAR', lProc.Params[0].ParamName);
  AssertEquals('Parameter type', 'NUMBER', lProc.Params[0].DBTypeName);
  AssertEquals('Unconstrained number', FieldTypeNames[ftFMTBcd], FieldTypeNames[lProc.Params[0].FieldType]);
  AssertEquals('Char parameter', 'CHAR', lProc.Params[2].DBTypeName);
  AssertEquals('Input parameter', Ord(pdIn), Ord(lProc.Params[2].Direction));
  AssertTrue('Body starts after AS: ' + lProc.Body, Pos('  v_line_no NUMBER(5);', lProc.Body) = 1);
  AssertTrue('Body ends with END: ' + lProc.Body, Copy(lProc.Body, Length(lProc.Body) - 3, 4) = 'END;');
  AssertEquals('Source dialect', 'Oracle', lProc.SourceDialect);
  lProc := FDD.Procedures.ProcedureByName('dd_f_order_total');
  AssertEquals('Function', Ord(pkFunction), Ord(lProc.Kind));
  AssertEquals('Return type', 'NUMBER', lProc.ReturnType);
  AssertEquals('Function parameters', 2, lProc.Params.Count);
  AssertFalse('Not deterministic', lProc.Deterministic);
end;


procedure TTestDDOracleImport.TestTriggers;

var
  lTrigger: TDDTriggerDef;

begin
  CheckOracle;
  Import;
  lTrigger := FDD.Triggers.FindTrigger('dd_tr_order_line_audit', 'dd_order_line');
  AssertNotNull('Audit trigger', lTrigger);
  AssertEquals('After', Ord(trAfter), Ord(lTrigger.Timing));
  AssertTrue('Three events', lTrigger.Events = [teInsert, teUpdate, teDelete]);
  AssertTrue('Row trigger', lTrigger.ForEachRow);
  AssertTrue('Active', lTrigger.Active);
  AssertTrue('Body is the PL/SQL block: ' + lTrigger.Body, Pos('DECLARE', lTrigger.Body) = 1);
  AssertEquals('Source dialect', 'Oracle', lTrigger.SourceDialect);
  lTrigger := FDD.Triggers.FindTrigger('dd_tr_product_stock', 'dd_product');
  AssertEquals('Before', Ord(trBefore), Ord(lTrigger.Timing));
  AssertTrue('Update', lTrigger.Events = [teUpdate]);
  AssertEquals('Condition', 'NEW.stock < 0', lTrigger.WhenClause);
  AssertEquals('No update columns', '', lTrigger.UpdateFields);
  AssertTrue('Body: ' + lTrigger.Body, Pos('BEGIN', lTrigger.Body) = 1);
end;


procedure TTestDDOracleImport.TestRolesAndGrants;

var
  lGrant: TDDGrantDef;

begin
  CheckOracle;
  Import;
  AssertNotNull('Role', FDD.Roles.FindRole('dd_r_reader'));
  lGrant := FDD.Grants.FindGrant(otTable, 'dd_customer', 'dd_r_reader');
  AssertNotNull('Table grant', lGrant);
  AssertTrue('Select', lGrant.Privileges = [gpSelect]);
  AssertFalse('No grant option', lGrant.WithGrantOption);
  lGrant := FDD.Grants.FindGrant(otViewDef, 'dd_v_customer_total', 'dd_r_reader');
  AssertNotNull('View grant', lGrant);
  lGrant := FDD.Grants.FindGrant(otProcedureDef, 'dd_p_add_line', 'dd_r_reader');
  AssertNotNull('Procedure grant', lGrant);
  AssertTrue('Execute', lGrant.Privileges = [gpExecute]);
end;


procedure TTestDDOracleImport.TestComments;

begin
  CheckOracle;
  Import(DefaultImportOptions - [ioComments]);
  AssertEquals('No table comment without ioComments', '', FDD.Tables.TableByName('dd_customer').Comment);
  Import;
  AssertEquals('Table comment', 'Customers', FDD.Tables.TableByName('dd_customer').Comment);
  AssertEquals('Field comment', 'Customer display name',
    FDD.Tables.TableByName('dd_customer').Fields.FieldByName('name').Comment);
end;


procedure TTestDDOracleImport.TestSequenceTrigger;

var
  lField: TDDFieldDef;

begin
  CheckOracle;
  CreateExtra('CREATE SEQUENCE dd_x_legacy_seq', 'DROP SEQUENCE dd_x_legacy_seq');
  CreateExtra('CREATE TABLE dd_x_legacy (id NUMBER(10) NOT NULL, name VARCHAR2(20), CONSTRAINT pk_dd_x_legacy'
    + ' PRIMARY KEY (id))', 'DROP TABLE dd_x_legacy PURGE');
  CreateExtra('CREATE TRIGGER dd_x_legacy_bi BEFORE INSERT ON dd_x_legacy FOR EACH ROW' + LineEnding
    + 'BEGIN' + LineEnding + '  SELECT dd_x_legacy_seq.NEXTVAL INTO :NEW.id FROM dual;' + LineEnding + 'END;',
    'DROP TRIGGER dd_x_legacy_bi');
  CreateExtra('CREATE TABLE dd_x_seqdefault (id NUMBER(10) DEFAULT dd_x_legacy_seq.NEXTVAL NOT NULL)',
    'DROP TABLE dd_x_seqdefault PURGE');
  Import;
  lField := FDD.Tables.TableByName('dd_x_legacy').Fields.FieldByName('id');
  AssertEquals('Filled by a trigger', Ord(ikSequenceTrigger), Ord(lField.IdentityKind));
  AssertEquals('Trigger sequence', 'DD_X_LEGACY_SEQ', lField.SequenceName);
  AssertEquals('No default', '', lField.DBDefault);
  AssertNotNull('Trigger is imported', FDD.Triggers.FindTrigger('dd_x_legacy_bi', 'dd_x_legacy'));
  lField := FDD.Tables.TableByName('dd_x_seqdefault').Fields.FieldByName('id');
  AssertEquals('Sequence default', Ord(ikSequenceTrigger), Ord(lField.IdentityKind));
  AssertEquals('Default sequence', 'DD_X_LEGACY_SEQ', lField.SequenceName);
  AssertTrue('Default without schema: ' + lField.DBDefault, SameText('DD_X_LEGACY_SEQ.NEXTVAL', lField.DBDefault));
end;


procedure TTestDDOracleImport.TestMaterializedView;

var
  lView: TDDViewDef;

begin
  CheckOracle;
  try
    CreateExtra('CREATE MATERIALIZED VIEW dd_x_mv AS SELECT id, code FROM dd_customer', 'DROP MATERIALIZED VIEW dd_x_mv');
  except
    on E: EDatabaseError do
      Ignore('Cannot create a materialized view: ' + E.Message);
  end;
  ExecSQL('COMMENT ON MATERIALIZED VIEW dd_x_mv IS ''Codes''');
  Import;
  lView := FDD.Views.FindView('dd_x_mv');
  AssertNotNull('Materialized view', lView);
  AssertTrue('Materialized', lView.Materialized);
  AssertEquals('Columns', 'ID;CODE', lView.ColumnNames);
  AssertTrue('Query: ' + lView.Source, Pos('SELECT id, code FROM dd_customer', lView.Source) = 1);
  AssertEquals('Comment', 'Codes', lView.Comment);
  AssertNull('Container table is not a table', FDD.Tables.FindTable('dd_x_mv'));
end;


procedure TTestDDOracleImport.TestTemporaryTables;

begin
  CheckOracle;
  CreateExtra('CREATE GLOBAL TEMPORARY TABLE dd_x_tmp_session (id NUMBER(10)) ON COMMIT PRESERVE ROWS',
    'DROP TABLE dd_x_tmp_session PURGE');
  CreateExtra('CREATE GLOBAL TEMPORARY TABLE dd_x_tmp_transaction (id NUMBER(10)) ON COMMIT DELETE ROWS',
    'DROP TABLE dd_x_tmp_transaction PURGE');
  Import;
  AssertEquals('Preserve rows', Ord(tmpGlobalPreserveRows), Ord(FDD.Tables.TableByName('dd_x_tmp_session').Temporary));
  AssertEquals('Delete rows', Ord(tmpGlobalDeleteRows), Ord(FDD.Tables.TableByName('dd_x_tmp_transaction').Temporary));
end;


procedure TTestDDOracleImport.TestForeignKeyOptions;

var
  lKey: TDDForeignKeyDef;

begin
  CheckOracle;
  CreateExtra('CREATE TABLE dd_x_child (id NUMBER(10) PRIMARY KEY, customer_id NUMBER(10)'
    + ' CONSTRAINT fk_dd_x_child_deferred REFERENCES dd_customer (id) DEFERRABLE INITIALLY DEFERRED,'
    + ' other_id NUMBER(10) CONSTRAINT fk_dd_x_child_immediate REFERENCES dd_customer (id) DEFERRABLE)',
    'DROP TABLE dd_x_child PURGE');
  Import;
  lKey := FDD.Tables.TableByName('dd_x_child').ForeignKeys.ForeignKeyByName('fk_dd_x_child_deferred');
  AssertEquals('Initially deferred', Ord(dfInitiallyDeferred), Ord(lKey.Deferrable));
  AssertEquals('No action', Ord(faNoAction), Ord(lKey.OnDelete));
  lKey := FDD.Tables.TableByName('dd_x_child').ForeignKeys.ForeignKeyByName('fk_dd_x_child_immediate');
  AssertEquals('Initially immediate', Ord(dfInitiallyImmediate), Ord(lKey.Deferrable));
  AssertEquals('System name of the primary key', 1, FDD.Tables.TableByName('dd_x_child').Indexes.Count);
end;


procedure TTestDDOracleImport.TestViewCheckOption;

begin
  CheckOracle;
  CreateExtra('CREATE VIEW dd_x_v_vip AS SELECT id, is_vip FROM dd_customer WHERE is_vip = 1 WITH CHECK OPTION',
    'DROP VIEW dd_x_v_vip');
  Import;
  AssertEquals('Check option', Ord(vcCascaded), Ord(FDD.Views.ViewByName('dd_x_v_vip').CheckOption));
end;


procedure TTestDDOracleImport.TestTriggerOptions;

var
  lTrigger: TDDTriggerDef;

begin
  CheckOracle;
  CreateExtra('CREATE TRIGGER dd_x_tr_columns BEFORE UPDATE OF email, name ON dd_customer FOR EACH ROW DISABLE'
    + LineEnding + 'BEGIN' + LineEnding + '  NULL;' + LineEnding + 'END;', 'DROP TRIGGER dd_x_tr_columns');
  CreateExtra('CREATE TRIGGER dd_x_tr_statement AFTER DELETE ON dd_customer' + LineEnding + 'BEGIN' + LineEnding
    + '  NULL;' + LineEnding + 'END;', 'DROP TRIGGER dd_x_tr_statement');
  Import;
  lTrigger := FDD.Triggers.FindTrigger('dd_x_tr_columns', 'dd_customer');
  AssertEquals('Update columns', 'EMAIL;NAME', lTrigger.UpdateFields);
  AssertFalse('Disabled', lTrigger.Active);
  AssertTrue('Row trigger', lTrigger.ForEachRow);
  lTrigger := FDD.Triggers.FindTrigger('dd_x_tr_statement', 'dd_customer');
  AssertFalse('Statement trigger', lTrigger.ForEachRow);
  AssertEquals('After', Ord(trAfter), Ord(lTrigger.Timing));
  AssertTrue('Delete', lTrigger.Events = [teDelete]);
end;


procedure TTestDDOracleImport.TestColumnGrant;

var
  lGrant, lColumnGrant: TDDGrantDef;
  lIndex: Integer;

begin
  CheckOracle;
  CreateExtra('GRANT UPDATE (email, name) ON dd_customer TO dd_r_reader',
    'REVOKE UPDATE ON dd_customer FROM dd_r_reader');
  CreateExtra('CREATE USER dd_x_grantee IDENTIFIED BY "Dd' + IntToStr(100000 + Random(800000)) + 'x"',
    'DROP USER dd_x_grantee CASCADE');
  CreateExtra('GRANT INSERT, DELETE ON dd_product TO dd_x_grantee WITH GRANT OPTION',
    'REVOKE INSERT, DELETE ON dd_product FROM dd_x_grantee');
  Import;
  lColumnGrant := nil;
  for lIndex := 0 to FDD.Grants.Count - 1 do
    if (FDD.Grants[lIndex].FieldNames <> '') and SameText(FDD.Grants[lIndex].ObjectName, 'dd_customer') then
      lColumnGrant := FDD.Grants[lIndex];
  AssertNotNull('Column grant', lColumnGrant);
  AssertEquals('Columns', 'EMAIL;NAME', lColumnGrant.FieldNames);
  AssertTrue('Column privilege', lColumnGrant.Privileges = [gpUpdate]);
  lGrant := FDD.Grants.FindGrant(otTable, 'dd_product', 'dd_x_grantee');
  AssertNotNull('Grant with grant option', lGrant);
  AssertTrue('Privileges', lGrant.Privileges = [gpInsert, gpDelete]);
  AssertTrue('With grant option', lGrant.WithGrantOption);
  AssertNull('A user is not a role', FDD.Roles.FindRole('dd_x_grantee'));
end;


procedure TTestDDOracleImport.TestRoutineParams;

var
  lProc: TDDProcedureDef;
  lEngine: TFPDDSQLEngine;

begin
  CheckOracle;
  CreateExtra('CREATE FUNCTION dd_x_f (a IN NUMBER, b IN VARCHAR2 DEFAULT ''x'', c OUT DATE) RETURN VARCHAR2'
    + ' DETERMINISTIC IS BEGIN c := SYSDATE; RETURN b; END;', 'DROP FUNCTION dd_x_f');
  Import;
  lProc := FDD.Procedures.ProcedureByName('dd_x_f');
  AssertEquals('Parameters', 3, lProc.Params.Count);
  AssertEquals('Default', '''x''', lProc.Params[1].DefaultValue);
  AssertEquals('No default', '', lProc.Params[0].DefaultValue);
  AssertEquals('Out parameter', Ord(pdOut), Ord(lProc.Params[2].Direction));
  AssertEquals('Out parameter type', 'DATE', lProc.Params[2].DBTypeName);
  AssertEquals('Return type', 'VARCHAR2', lProc.ReturnType);
  AssertEquals('Return portable type', FieldTypeNames[ftString], FieldTypeNames[lProc.ReturnFieldType]);
  AssertTrue('Deterministic', lProc.Deterministic);
  AssertEquals('Body after IS', 'BEGIN c := SYSDATE; RETURN b; END;', lProc.Body);
  lEngine := FEngine.CreateSQLEngine;
  try
    AssertEquals('Generated function', 'CREATE OR REPLACE FUNCTION DD_X_F (A IN NUMBER, B IN VARCHAR2 DEFAULT ''x'','
      + ' C OUT DATE) RETURN VARCHAR2 DETERMINISTIC' + LineEnding + 'AS' + LineEnding
      + 'BEGIN c := SYSDATE; RETURN b; END;', lEngine.CreateProcedureSQL(lProc));
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDOracleImport.TestUpdateExisting;

begin
  CheckOracle;
  Import;
  FDD.Tables.TableByName('dd_customer').Fields.FieldByName('email').Size := 1;
  FDD.Procedures.ProcedureByName('dd_p_add_line').Params.Clear;
  FEngine.ImportDatadict(FDD, DefaultImportOptions, True);
  AssertEquals('Field updated', 200, FDD.Tables.TableByName('dd_customer').Fields.FieldByName('email').Size);
  AssertEquals('Parameters updated', 4, FDD.Procedures.ProcedureByName('dd_p_add_line').Params.Count);
  AssertEquals('Indexes not duplicated', 4, FDD.Tables.TableByName('dd_customer').Indexes.Count);
  AssertEquals('Checks not duplicated', 3, FDD.Tables.TableByName('dd_customer').CheckConstraints.Count);
  AssertNotNull('Trigger still there', FDD.Triggers.FindTrigger('dd_tr_product_stock', 'dd_product'));
end;


procedure TTestDDOracleImport.TestRoundTrip;

var
  lScratch: TDDScratchDatabase;
  lBuilder: TDDScriptBuilder;
  lSQLEngine: TFPDDSQLEngine;
  lEngine: TSQLDBOracleDDEngine;
  lStatements: TStringList;
  lCopy: TFPDataDictionary;
  lComparer: TDDDictionaryComparer;
  lIndex: Integer;

begin
  CheckOracle;
  Import;
  if Connector.Transaction.Active then
    Connector.Transaction.Commit;
  RemoveForeignObjects(FDD);
  lStatements := TStringList.Create;
  lCopy := TFPDataDictionary.Create;
  lComparer := TDDDictionaryComparer.Create;
  lScratch := TDDScratchDatabase.Create(Connector.Connection, ssOracle, 'dd_ora_roundtrip');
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
    lEngine := TSQLDBOracleDDEngine.Create(nil);
    try
      lEngine.AttachConnection(lScratch.Connection, lScratch.Transaction);
      lEngine.ImportDatadict(lCopy, DefaultImportOptions, False);
    finally
      lEngine.Free;
    end;
    if lScratch.Transaction.Active then
      lScratch.Transaction.Commit;
    lCopy.DataDictionaryName := FDD.DataDictionaryName;
    AssertDictionariesEqual('Round trip through the Oracle script', FDD, lCopy, lComparer);
  finally
    lScratch.Free;
    lComparer.Free;
    lCopy.Free;
    lStatements.Free;
  end;
end;


initialization
  RegisterTest('DataDict', TTestDDOracleSQL);
  if UpperCase(dbconnectorname) = 'SQL' then
    RegisterTest('DataDict', TTestDDOracleImport);
end.
