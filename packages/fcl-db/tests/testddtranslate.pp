{
  Data dictionary translation tests: expressions between dialects, dictionary
  translation to another dialect, and type equivalence in the diff.
}
unit TestDDTranslate;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, db, sqltypes, sqldbtoolsunit, fpdatadict, fpdddiff, fpddscript, fpddtranslate,
  fpddfb, fpddpq, fpddsqlite3, fpddoracle, fpddmssql, fpddmysqlbase, testddutils;

type

  { TTestDDTranslateExpression }

  // Translation of single expressions between dialects.
  TTestDDTranslateExpression = class(TTestCase)
  private
    function Translate(const aText, aSource, aTarget: string): string;
    procedure CheckTranslation(const aMsg, aText, aSource, aTarget, aExpected: string);
    procedure CheckUntranslatable(const aMsg, aText, aSource, aTarget: string);
  published
    procedure TestSameDialect;
    procedure TestPlainExpression;
    procedure TestCommentsKept;
    procedure TestFirebirdSequenceToPostgreSQL;
    procedure TestPostgreSQLSequenceToFirebird;
    procedure TestSequenceToSQLite;
    procedure TestSubstring;
    procedure TestNowToCurrentTimestamp;
    procedure TestDateKeywords;
    procedure TestPostgreSQLAnyArray;
    procedure TestPostgreSQLNotAll;
    procedure TestPostgreSQLLike;
    procedure TestPostgreSQLCastsDropped;
    procedure TestCastMapped;
    procedure TestUnknownCast;
    procedure TestCastToDomain;
    procedure TestBooleans;
    procedure TestConcatPlus;
    procedure TestConcatFunction;
    procedure TestConcatFromMySQL;
    procedure TestPlusFromMSSQL;
    procedure TestFunctionNames;
    procedure TestOracleSource;
    procedure TestQuotedIdentifiers;
    procedure TestReservedColumnQuoted;
    procedure TestDialectOnlyOperators;
    procedure TestUnbalanced;
    procedure TestViewSource;
    procedure TestCanonical;
    procedure TestRulesRegistry;
  end;

  { TTestDDTranslateDictionary }

  // Translation of whole dictionaries to another dialect.
  TTestDDTranslateDictionary = class(TTestCase)
  private
    FSource: TFPDataDictionary;
    FTarget: TFPDataDictionary;
    FTranslator: TDDDictionaryTranslator;
    procedure Build(aServerType: TSQLServerType; const aDialect: string);
    procedure TranslateTo(const aDialect: string; const aVersion: string = '');
    procedure CheckIssue(const aMsg: string; aKind: TDDTranslateIssueKind; aObjectType: TObjectType;
      const aName: string; const aPropName: string = '');
    procedure DoTranslateTrigger(Sender: TObject; aObject: TDDObjectDef; const aSourceDialect: string;
      var aSQL: string; var aHandled: Boolean);
    procedure DoTranslateExpression(Sender: TObject; aObject: TPersistent; const aPropName, aSourceText: string;
      var aTargetText: string; var aHandled: Boolean);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestSameDialectCopies;
    procedure TestFirebirdToPostgreSQL;
    procedure TestFirebirdToPostgreSQLProcedural;
    procedure TestPostgreSQLToFirebird;
    procedure TestPartialIndexVersion;
    procedure TestEnumToCheck;
    procedure TestDomainsInlined;
    procedure TestSequencesDropped;
    procedure TestCollationMap;
    procedure TestCharacterSetMap;
    procedure TestNativeTypeMapped;
    procedure TestUnknownNativeType;
    procedure TestVarcharWithoutLength;
    procedure TestSerialToFirebird;
    procedure TestBooleanDefault;
    procedure TestUntranslatableCheck;
    procedure TestUntranslatableView;
    procedure TestIndexExpressionParens;
    procedure TestSchemaQualifiedReferences;
    procedure TestSchemasNotCreated;
    procedure TestOnTranslateSource;
    procedure TestOnTranslateExpression;
    procedure TestKeepGrants;
    procedure TestCreateScript;
    procedure TestTargetServer;
    procedure TestCommentsDroppedWithoutSupport;
    procedure TestExpressionIndexWithoutSupport;
    procedure TestIncludedFieldsDropped;
    procedure TestIncludedFieldsKept;
    procedure TestRoutineCharacteristicsDropped;
    procedure TestRoutineCharacteristicsKept;
    procedure TestSequenceDataTypeDropped;
    procedure TestSequenceDataTypeKept;
    procedure TestDefaultCharacterSets;
    procedure TestCharacterSetMapOverridesDefault;
  end;

  { TTargetServerEngine }

  // Engine with a fixed dialect and server version, without a connection.
  TTargetServerEngine = class(TFPDDEngine)
  protected
    function GetServerVersion: string; override;
  public
    class function Description: string; override;
    class function DBType: string; override;
    class function SQLDialect: string; override;
    function Connect(const aConnectString: string): Boolean; override;
    procedure Disconnect; override;
    function GetTableList(aList: TStrings): Integer; override;
    function GetObjectList(aSchemaType: TSchemaType; aList: TSqlObjectIdentifierList): Integer; override;
    function ImportFields(aTable: TDDTableDef): Integer; override;
    function ImportIndexes(aTable: TDDTableDef): Integer; override;
  end;

  { TTestDDTypeEquivalence }

  // Type and expression equivalence across dialects in the diff.
  TTestDDTypeEquivalence = class(TTestCase)
  private
    FSource: TFPDataDictionary;
    FTarget: TFPDataDictionary;
    FDiffer: TDDCrossDiffer;
    function AddField(aDD: TFPDataDictionary; const aName: string; aType: TFieldType; aSize: Integer = 0;
      aPrecision: Integer = 0): TDDFieldDef;
    procedure CheckNoDifferences(const aMsg: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestBlobTextVersusText;
    procedure TestWideString;
    procedure TestIntegerTypes;
    procedure TestIdentityVersusSerial;
    procedure TestComputedTypes;
    procedure TestExpressions;
    procedure TestSchemaNames;
    procedure TestCollationDropped;
    procedure TestRealDifference;
    procedure TestSameDialectTypes;
    procedure TestCompareValueHook;
    procedure TestReferenceAcrossDialects;
  end;

implementation

const
  SFirebird = 'Firebird';
  SPostgreSQL = 'PostgreSQL';
  SSQLite = 'SQLite';
  SMySQL = 'MySQL';
  SMSSQL = 'MSSQL';
  SOracle = 'Oracle';

type
  // PostgreSQL engine without comments and expression indexes.
  TLimitedPQEngine = class(TFPDDPQSQLEngine)
  protected
    function GetSupportsComments: Boolean; override;
    function GetSupportsExpressionIndexes: Boolean; override;
  end;


function TLimitedPQEngine.GetSupportsComments: Boolean;

begin
  Result := False;
end;


function TLimitedPQEngine.GetSupportsExpressionIndexes: Boolean;

begin
  Result := False;
end;


{ TTargetServerEngine }

function TTargetServerEngine.GetServerVersion: string;

begin
  Result := '11.2';
end;


class function TTargetServerEngine.Description: string;

begin
  Result := 'Target server';
end;


class function TTargetServerEngine.DBType: string;

begin
  Result := 'Target';
end;


class function TTargetServerEngine.SQLDialect: string;

begin
  Result := SPostgreSQL;
end;


function TTargetServerEngine.Connect(const aConnectString: string): Boolean;

begin
  Result := False;
end;


procedure TTargetServerEngine.Disconnect;

begin
end;


function TTargetServerEngine.GetTableList(aList: TStrings): Integer;

begin
  Result := 0;
end;


function TTargetServerEngine.GetObjectList(aSchemaType: TSchemaType; aList: TSqlObjectIdentifierList): Integer;

begin
  Result := 0;
end;


function TTargetServerEngine.ImportFields(aTable: TDDTableDef): Integer;

begin
  Result := 0;
end;


function TTargetServerEngine.ImportIndexes(aTable: TDDTableDef): Integer;

begin
  Result := 0;
end;


{ TTestDDTranslateExpression }

function TTestDDTranslateExpression.Translate(const aText, aSource, aTarget: string): string;

begin
  Result := DDTranslateExpression(aText, aSource, aTarget);
end;


procedure TTestDDTranslateExpression.CheckTranslation(const aMsg, aText, aSource, aTarget, aExpected: string);

begin
  AssertEquals(aMsg, aExpected, Translate(aText, aSource, aTarget));
end;


procedure TTestDDTranslateExpression.CheckUntranslatable(const aMsg, aText, aSource, aTarget: string);

var
  lTranslator: TDDExpressionTranslator;
  lResult: string;

begin
  lTranslator := TDDExpressionTranslator.Create(aSource, aTarget);
  try
    AssertFalse(aMsg + ' is rejected', lTranslator.Translate(aText, lResult));
    AssertTrue(aMsg + ' has a reason', lTranslator.LastError <> '');
  finally
    lTranslator.Free;
  end;
end;


procedure TTestDDTranslateExpression.TestSameDialect;

begin
  CheckTranslation('Same dialect is not touched', 'x::text = ANY (ARRAY[''a''])', SPostgreSQL, SPostgreSQL,
    'x::text = ANY (ARRAY[''a''])');
end;


procedure TTestDDTranslateExpression.TestPlainExpression;

begin
  CheckTranslation('Comparison', 'discount >= 0 AND discount <= 100', SFirebird, SPostgreSQL,
    'discount >= 0 AND discount <= 100');
  CheckTranslation('IN list', 'operation IN (''I'', ''U'', ''D'')', SFirebird, SPostgreSQL,
    'operation IN (''I'', ''U'', ''D'')');
  CheckTranslation('Keyword', 'CURRENT_TIMESTAMP', SPostgreSQL, SFirebird, 'CURRENT_TIMESTAMP');
  CheckTranslation('Computed', 'price * 1.21', SFirebird, SPostgreSQL, 'price * 1.21');
  CheckTranslation('Domain check', 'VALUE = UPPER(VALUE)', SFirebird, SPostgreSQL, 'VALUE = UPPER(VALUE)');
  CheckTranslation('String with quote', '''it''''s''', SFirebird, SPostgreSQL, '''it''''s''');
end;


procedure TTestDDTranslateExpression.TestCommentsKept;

begin
  CheckTranslation('Comments and line breaks', '/* start */ a +' + LineEnding + '  1 -- one', SFirebird,
    SPostgreSQL, '/* start */ a +' + LineEnding + '  1 -- one');
end;


procedure TTestDDTranslateExpression.TestFirebirdSequenceToPostgreSQL;

begin
  CheckTranslation('GEN_ID', 'GEN_ID(dd_seq_invoice, 1)', SFirebird, SPostgreSQL, 'nextval(''dd_seq_invoice'')');
  CheckTranslation('NEXT VALUE FOR', 'NEXT VALUE FOR dd_seq_invoice', SFirebird, SPostgreSQL,
    'nextval(''dd_seq_invoice'')');
  CheckTranslation('GEN_ID with another step is kept', 'GEN_ID(dd_seq_invoice, 10)', SFirebird, SPostgreSQL,
    'GEN_ID(dd_seq_invoice, 10)');
end;


procedure TTestDDTranslateExpression.TestPostgreSQLSequenceToFirebird;

begin
  CheckTranslation('nextval with regclass', 'nextval(''dd_seq_invoice''::regclass)', SPostgreSQL, SFirebird,
    'NEXT VALUE FOR dd_seq_invoice');
  CheckTranslation('nextval in an expression', 'nextval(''s'') + 1', SPostgreSQL, SFirebird,
    'NEXT VALUE FOR s + 1');
end;


procedure TTestDDTranslateExpression.TestSequenceToSQLite;

begin
  CheckUntranslatable('Sequence in SQLite', 'GEN_ID(dd_seq_invoice, 1)', SFirebird, SSQLite);
end;


procedure TTestDDTranslateExpression.TestSubstring;

begin
  CheckTranslation('FROM FOR to commas', 'SUBSTRING(name FROM 1 FOR 3)', SFirebird, SPostgreSQL,
    'SUBSTRING(name, 1, 3)');
  CheckTranslation('Commas to FROM FOR', 'substr(name, 1, 3)', SPostgreSQL, SFirebird,
    'SUBSTRING(name FROM 1 FOR 3)');
  CheckTranslation('To SQLite', 'SUBSTRING(name FROM 2 FOR 3)', SFirebird, SSQLite, 'SUBSTR(name, 2, 3)');
end;


procedure TTestDDTranslateExpression.TestNowToCurrentTimestamp;

begin
  CheckTranslation('PostgreSQL now()', 'now()', SPostgreSQL, SFirebird, 'CURRENT_TIMESTAMP');
  CheckTranslation('SQLite datetime(''now'')', 'datetime(''now'')', SSQLite, SFirebird, 'CURRENT_TIMESTAMP');
  CheckTranslation('MSSQL SYSDATETIME()', 'SYSDATETIME()', 'MSSQL', SPostgreSQL, 'CURRENT_TIMESTAMP');
  CheckTranslation('MySQL NOW()', 'NOW()', 'MySQL', SFirebird, 'CURRENT_TIMESTAMP');
end;


procedure TTestDDTranslateExpression.TestDateKeywords;

begin
  CheckTranslation('MSSQL date of today', 'CAST(GETDATE() AS date)', 'MSSQL', SFirebird, 'CURRENT_DATE');
  CheckTranslation('MSSQL CONVERT', 'CONVERT([date], GETDATE())', 'MSSQL', SPostgreSQL, 'CURRENT_DATE');
  CheckTranslation('MSSQL CONVERT to a type', 'CONVERT(varchar(10), code)', 'MSSQL', SFirebird,
    'CAST(code AS VARCHAR(10))');
  CheckTranslation('Oracle date of today', 'TRUNC(SYSDATE)', 'Oracle', SPostgreSQL, 'CURRENT_DATE');
  CheckTranslation('To MSSQL', 'CURRENT_DATE', SFirebird, 'MSSQL', 'CAST(GETDATE() AS DATE)');
end;


procedure TTestDDTranslateExpression.TestPostgreSQLAnyArray;

begin
  CheckTranslation('Check as deparsed by PostgreSQL',
    '((operation)::text = ANY ((ARRAY[''I''::character varying, ''U''::character varying])::text[]))',
    SPostgreSQL, SFirebird, '((operation) IN (''I'', ''U''))');
  CheckTranslation('Without casts', 'operation = ANY (ARRAY[''I'', ''U''])', SPostgreSQL, SFirebird,
    'operation IN (''I'', ''U'')');
end;


procedure TTestDDTranslateExpression.TestPostgreSQLNotAll;

begin
  CheckTranslation('<> ALL', 'status <> ALL (ARRAY[''x''::text, ''y''::text])', SPostgreSQL, SFirebird,
    'status NOT IN (''x'', ''y'')');
end;


procedure TTestDDTranslateExpression.TestPostgreSQLLike;

begin
  CheckTranslation('~~', 'name ~~ ''A%''::text', SPostgreSQL, SFirebird, 'name LIKE ''A%''');
  CheckTranslation('!~~', 'name !~~ ''A%''', SPostgreSQL, SFirebird, 'name NOT LIKE ''A%''');
end;


procedure TTestDDTranslateExpression.TestPostgreSQLCastsDropped;

begin
  CheckTranslation('Numeric literal', '((discount >= (0)::numeric) AND (discount <= (100)::numeric))',
    SPostgreSQL, SFirebird, '((discount >= (0)) AND (discount <= (100)))');
  CheckTranslation('Identifier to text', 'lower((email)::text)', SPostgreSQL, SFirebird, 'lower((email))');
  CheckTranslation('Domain value', '((VALUE)::text = upper((VALUE)::text))', SPostgreSQL, SFirebird,
    '((VALUE) = upper((VALUE)))');
  CheckTranslation('Enum literal', '''new''::dd_t_status', SPostgreSQL, SFirebird, '''new''');
  CheckTranslation('Qualified column', 'o.amount::numeric * 2', SPostgreSQL, SFirebird, 'o.amount * 2');
end;


procedure TTestDDTranslateExpression.TestCastMapped;

begin
  CheckTranslation('PostgreSQL cast with length', 'code::varchar(10)', SPostgreSQL, SFirebird,
    'CAST(code AS VARCHAR(10))');
  CheckTranslation('Firebird text blob', 'CAST(notes AS BLOB SUB_TYPE TEXT)', SFirebird, SPostgreSQL,
    'CAST(notes AS TEXT)');
  CheckTranslation('Multi-word type', 'x::double precision', SPostgreSQL, SFirebird,
    'CAST(x AS DOUBLE PRECISION)');
  CheckTranslation('Date literal', '''2024-01-01''::date', SPostgreSQL, SFirebird, 'CAST(''2024-01-01'' AS DATE)');
end;


procedure TTestDDTranslateExpression.TestUnknownCast;

begin
  CheckUntranslatable('Cast to an unknown type', 'x::tsvector', SPostgreSQL, SFirebird);
end;


procedure TTestDDTranslateExpression.TestCastToDomain;

var
  lTranslator: TDDExpressionTranslator;
  lDD: TFPDataDictionary;

begin
  lDD := TFPDataDictionary.Create;
  lTranslator := TDDExpressionTranslator.Create(SFirebird, SPostgreSQL);
  try
    lDD.Domains.AddDomain('dd_d_code').FieldType := ftString;
    lTranslator.Dictionary := lDD;
    AssertEquals('Domain cast', 'CAST(x AS dd_d_code)', lTranslator.TranslateText('CAST(x AS dd_d_code)'));
  finally
    lTranslator.Free;
    lDD.Free;
  end;
end;


procedure TTestDDTranslateExpression.TestBooleans;

var
  lTranslator: TDDExpressionTranslator;
  lEngine: TFPDDSQLEngine;

begin
  CheckTranslation('Kept for PostgreSQL', 'is_active = TRUE', SFirebird, SPostgreSQL, 'is_active = TRUE');
  CheckTranslation('Numbers for MSSQL', 'is_active = TRUE OR x = FALSE', SFirebird, 'MSSQL', 'is_active = 1 OR x = 0');
  lEngine := CreateSQLDialectEngine(SFirebird);
  lTranslator := TDDExpressionTranslator.Create(SPostgreSQL, SFirebird);
  try
    lEngine.TargetVersion := '2.5';
    lTranslator.TargetEngine := lEngine;
    AssertEquals('Numbers for Firebird 2.5', '1', lTranslator.TranslateText('true'));
  finally
    lTranslator.Free;
    lEngine.Free;
  end;
end;


procedure TTestDDTranslateExpression.TestConcatPlus;

begin
  CheckTranslation('|| to +', 'first_name || '' '' || last_name', SFirebird, 'MSSQL',
    'first_name + '' '' + last_name');
end;


procedure TTestDDTranslateExpression.TestConcatFunction;

begin
  CheckTranslation('|| to CONCAT', 'a || b || c', SFirebird, 'MySQL', 'CONCAT(a, b, c)');
  CheckTranslation('Only the concatenation', 'x = a || b AND y = 1', SFirebird, 'MySQL',
    'x = CONCAT(a, b) AND y = 1');
end;


procedure TTestDDTranslateExpression.TestConcatFromMySQL;

begin
  CheckTranslation('CONCAT to ||', 'CONCAT(a, b)', 'MySQL', SPostgreSQL, '(a || b)');
end;


procedure TTestDDTranslateExpression.TestPlusFromMSSQL;

begin
  CheckTranslation('String + to ||', 'name + ''x''', 'MSSQL', SFirebird, 'name || ''x''');
  CheckTranslation('Numeric + kept', 'a + 1', 'MSSQL', SFirebird, 'a + 1');
end;


procedure TTestDDTranslateExpression.TestFunctionNames;

begin
  CheckTranslation('length to CHAR_LENGTH', 'length(name) > 3', SPostgreSQL, SFirebird, 'CHAR_LENGTH(name) > 3');
  CheckTranslation('CHAR_LENGTH to LENGTH', 'CHAR_LENGTH(name)', SFirebird, SSQLite, 'LENGTH(name)');
  CheckTranslation('LEN', 'LEN(name)', 'MSSQL', SPostgreSQL, 'CHAR_LENGTH(name)');
  CheckTranslation('ISNULL', 'ISNULL(a, 0)', 'MSSQL', SFirebird, 'COALESCE(a, 0)');
  CheckTranslation('IFNULL', 'IFNULL(a, 0)', SSQLite, SPostgreSQL, 'COALESCE(a, 0)');
  CheckTranslation('Unknown functions are kept', 'my_func(a)', SFirebird, SPostgreSQL, 'my_func(a)');
end;


procedure TTestDDTranslateExpression.TestOracleSource;

begin
  CheckTranslation('Oracle NEXTVAL', 'dd_seq.NEXTVAL', 'Oracle', SPostgreSQL, 'nextval(''dd_seq'')');
  CheckTranslation('NVL', 'NVL(a, 0)', 'Oracle', SFirebird, 'COALESCE(a, 0)');
  CheckTranslation('To Oracle', 'SUBSTRING(a FROM 1 FOR 2)', SFirebird, 'Oracle', 'SUBSTR(a, 1, 2)');
end;


procedure TTestDDTranslateExpression.TestQuotedIdentifiers;

begin
  CheckTranslation('Mixed case stays quoted', '"Amount" > 0', SFirebird, SPostgreSQL, '"Amount" > 0');
  CheckTranslation('Plain name loses its quotes', '"AMOUNT" > 0', SFirebird, SPostgreSQL, 'AMOUNT > 0');
end;


procedure TTestDDTranslateExpression.TestReservedColumnQuoted;

var
  lTranslator: TDDExpressionTranslator;
  lDD: TFPDataDictionary;

begin
  lDD := TFPDataDictionary.Create;
  lTranslator := TDDExpressionTranslator.Create(SFirebird, SPostgreSQL);
  try
    lDD.Tables.AddTable('t').AddField('limit').FieldType := ftInteger;
    lTranslator.Dictionary := lDD;
    AssertEquals('Column reserved in the target', '"limit" > 0', lTranslator.TranslateText('limit > 0'));
  finally
    lTranslator.Free;
    lDD.Free;
  end;
end;


procedure TTestDDTranslateExpression.TestDialectOnlyOperators;

begin
  CheckUntranslatable('Regular expression', 'name ~ ''^A''', SPostgreSQL, SFirebird);
  CheckUntranslatable('ILIKE', 'name ILIKE ''a%''', SPostgreSQL, SFirebird);
  CheckUntranslatable('JSON operator', 'data ->> ''x'' = ''1''', SPostgreSQL, SSQLite);
end;


procedure TTestDDTranslateExpression.TestUnbalanced;

begin
  CheckUntranslatable('Missing parenthesis', '(a + 1', SFirebird, SPostgreSQL);
  CheckUntranslatable('Unterminated string', 'a = ''x', SFirebird, SPostgreSQL);
end;


procedure TTestDDTranslateExpression.TestViewSource;

const
  PGView = ' SELECT o.order_year,' + LineEnding
    + '    sum((l.quantity)::numeric * l.unit_price) AS line_total' + LineEnding
    + '   FROM (dd_order o' + LineEnding
    + '     JOIN dd_order_line l ON (((l.order_year = o.order_year) AND (l.order_no = o.order_no))))' + LineEnding
    + '  GROUP BY o.order_year;';

var
  lResult: string;

begin
  lResult := Translate(PGView, SPostgreSQL, SFirebird);
  AssertTrue('No casts left: ' + lResult, Pos('::', lResult) = 0);
  AssertTrue('Join kept: ' + lResult, Pos('JOIN dd_order_line l ON', lResult) > 0);
  AssertTrue('Sum kept: ' + lResult, Pos('sum((l.quantity) * l.unit_price) AS line_total', lResult) > 0);
end;


procedure TTestDDTranslateExpression.TestCanonical;

var
  lFB, lPG: TDDExpressionTranslator;

begin
  lFB := TDDExpressionTranslator.Create(SFirebird, SFirebird);
  lPG := TDDExpressionTranslator.Create(SPostgreSQL, SPostgreSQL);
  try
    AssertEquals('Check constraint', lFB.CanonicalExpression('operation IN (''I'', ''U'', ''D'')'),
      lPG.CanonicalExpression('((operation)::text = ANY ((ARRAY[''I''::character varying, ''U''::character varying, '
        + '''D''::character varying])::text[]))'));
    AssertEquals('AND of comparisons', lFB.CanonicalExpression('discount >= 0 AND discount <= 100'),
      lPG.CanonicalExpression('((discount >= (0)::numeric) AND (discount <= (100)::numeric))'));
    AssertEquals('Index expression', lFB.CanonicalExpression('LOWER(email)'),
      lPG.CanonicalExpression('lower((email)::text)'));
    AssertEquals('View source', lFB.CanonicalExpression(
      'SELECT o.order_year, SUM(l.quantity * l.unit_price) FROM dd_order o JOIN dd_order_line l '
      + 'ON l.order_year = o.order_year AND l.order_no = o.order_no GROUP BY o.order_year'),
      lPG.CanonicalExpression(' SELECT o.order_year,' + LineEnding
      + '    sum((l.quantity)::numeric * l.unit_price) AS line_total' + LineEnding
      + '   FROM (dd_order o JOIN dd_order_line l ON (((l.order_year = o.order_year) AND (l.order_no = o.order_no))))'
      + LineEnding + '  GROUP BY o.order_year;'));
    AssertFalse('Precedence is kept', lFB.CanonicalExpression('(a + b) * c') = lFB.CanonicalExpression('a + b * c'));
    AssertFalse('OR inside AND is kept',
      lFB.CanonicalExpression('a = 1 AND (b = 2 OR c = 3)') = lFB.CanonicalExpression('a = 1 AND b = 2 OR c = 3'));
    AssertEquals('Redundant parentheses', lFB.CanonicalExpression('a + b * c'),
      lFB.CanonicalExpression('(a + (b * c))'));
  finally
    lPG.Free;
    lFB.Free;
  end;
end;


procedure TTestDDTranslateExpression.TestRulesRegistry;

begin
  AssertEquals('Firebird rules', TDDFirebirdRules.ClassName, FindDDDialectRules('firebird').ClassName);
  AssertEquals('PostgreSQL rules', TDDPostgreSQLRules.ClassName, FindDDDialectRules(SPostgreSQL).ClassName);
  AssertEquals('Unknown dialect gets ANSI rules', TDDDialectRules.ClassName, FindDDDialectRules('Nope').ClassName);
end;


{ TTestDDTranslateDictionary }

procedure TTestDDTranslateDictionary.SetUp;

begin
  inherited SetUp;
  FSource := TFPDataDictionary.Create;
  FTarget := TFPDataDictionary.Create;
  FTranslator := TDDDictionaryTranslator.Create(nil);
end;


procedure TTestDDTranslateDictionary.TearDown;

begin
  FreeAndNil(FTranslator);
  FreeAndNil(FTarget);
  FreeAndNil(FSource);
  inherited TearDown;
end;


procedure TTestDDTranslateDictionary.Build(aServerType: TSQLServerType; const aDialect: string);

begin
  BuildDDReference(FSource, aServerType);
  FSource.SourceDialect := aDialect;
end;


procedure TTestDDTranslateDictionary.TranslateTo(const aDialect: string; const aVersion: string);

begin
  FTranslator.TargetDialect := aDialect;
  FTranslator.TargetVersion := aVersion;
  FTranslator.Translate(FSource, FTarget);
end;


procedure TTestDDTranslateDictionary.CheckIssue(const aMsg: string; aKind: TDDTranslateIssueKind;
  aObjectType: TObjectType; const aName: string; const aPropName: string);

var
  lIssue: TDDTranslateIssue;
  lList: TStringList;

begin
  lIssue := FTranslator.Issues.FindIssue(aObjectType, aName, aPropName);
  if lIssue = nil then
    begin
    lList := TStringList.Create;
    try
      FTranslator.Issues.ToStrings(lList);
      Fail(aMsg + ': no issue for ' + aName + ' ' + aPropName + '. Issues:' + LineEnding + lList.Text);
    finally
      lList.Free;
    end;
    end;
  AssertTrue(aMsg + ': kind of ' + lIssue.AsString, lIssue.Kind = aKind);
end;


procedure TTestDDTranslateDictionary.DoTranslateTrigger(Sender: TObject; aObject: TDDObjectDef;
  const aSourceDialect: string; var aSQL: string; var aHandled: Boolean);

begin
  if (aObject is TDDTriggerDef) and SameText(TDDTriggerDef(aObject).TriggerName, 'dd_tr_product_stock') then
    begin
    aSQL := 'EXECUTE FUNCTION dd_tf_product_stock()';
    aHandled := True;
    end;
end;


procedure TTestDDTranslateDictionary.DoTranslateExpression(Sender: TObject; aObject: TPersistent;
  const aPropName, aSourceText: string; var aTargetText: string; var aHandled: Boolean);

begin
  if (aObject is TDDCheckConstraintDef) and (aSourceText = 'price >= 0') then
    begin
    aTargetText := 'price >= 0.0';
    aHandled := True;
    end;
end;


procedure TTestDDTranslateDictionary.TestSameDialectCopies;

var
  lComparer: TDDDictionaryComparer;

begin
  Build(ssFirebird, SFirebird);
  TranslateTo(SFirebird);
  AssertEquals('No issues', 0, FTranslator.Issues.Count);
  lComparer := TDDDictionaryComparer.Create;
  try
    AssertDictionariesEqual('Copy', FSource, FTarget, lComparer);
  finally
    lComparer.Free;
  end;
end;


procedure TTestDDTranslateDictionary.TestFirebirdToPostgreSQL;

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;

begin
  Build(ssFirebird, SFirebird);
  TranslateTo(SPostgreSQL);
  AssertEquals('Dialect of the result', SPostgreSQL, FTarget.SourceDialect);
  AssertEquals('Exception left out', 0, FTarget.Exceptions.Count);
  CheckIssue('Exception', tikUntranslated, otExceptionDef, 'dd_e_negative_stock');
  lTable := FTarget.Tables.TableByName('dd_customer');
  lField := lTable.Fields.FieldByName('name');
  AssertEquals('Collation dropped', '', lField.Collation);
  CheckIssue('Collation', tikWarning, otField, 'dd_customer.name', 'Collation');
  AssertEquals('Character set dropped', '', lField.CharacterSet);
  CheckIssue('Character set', tikInfo, otField, 'dd_customer.name', 'CharacterSet');
  AssertEquals('Domain character set dropped', '', FTarget.Domains.DomainByName('dd_d_code').CharacterSet);
  lField := FTarget.Tables.TableByName('dd_product').Fields.FieldByName('price_incl');
  AssertTrue('Computed field stored', lField.ComputedStored);
  AssertEquals('Computed expression', 'price * 1.21', lField.ComputedExpression);
  AssertEquals('Grants left out', 0, FTarget.Grants.Count);
  AssertEquals('Roles kept', 1, FTarget.Roles.Count);
  AssertEquals('Views kept', 2, FTarget.Views.Count);
  AssertEquals('View dialect', SPostgreSQL, FTarget.Views[0].SourceDialect);
  AssertEquals('Default kept', 'CURRENT_TIMESTAMP',
    FTarget.Tables.TableByName('dd_audit_log').Fields.FieldByName('logged_at').DBDefault);
  AssertEquals('Source dictionary unchanged', 'UNICODE_CI',
    FSource.Tables.TableByName('dd_customer').Fields.FieldByName('name').Collation);
end;


procedure TTestDDTranslateDictionary.TestFirebirdToPostgreSQLProcedural;

var
  lIndex: Integer;

begin
  Build(ssFirebird, SFirebird);
  TranslateTo(SPostgreSQL);
  AssertEquals('Procedures kept for the comment block', 2, FTarget.Procedures.Count);
  for lIndex := 0 to FTarget.Procedures.Count - 1 do
    begin
    AssertEquals('Procedure keeps its dialect', SFirebird, FTarget.Procedures[lIndex].SourceDialect);
    CheckIssue('Procedure', tikUntranslated, otProcedureDef, FTarget.Procedures[lIndex].ProcedureName);
    end;
  for lIndex := 0 to FTarget.Triggers.Count - 1 do
    begin
    AssertEquals('Trigger keeps its dialect', SFirebird, FTarget.Triggers[lIndex].SourceDialect);
    CheckIssue('Trigger', tikUntranslated, otTriggerDef, FTarget.Triggers[lIndex].TriggerName);
    end;
  AssertTrue('Translate reports untranslated objects', not FTranslator.Translate(FSource, FTarget));
end;


procedure TTestDDTranslateDictionary.TestPostgreSQLToFirebird;

var
  lDomain: TDDDomainDef;
  lField: TDDFieldDef;
  lIndex: TDDIndexDef;

begin
  Build(ssPostgreSQL, SPostgreSQL);
  TranslateTo(SFirebird, '4.0');
  AssertEquals('Schemas left out', 0, FTarget.Schemas.Count);
  AssertEquals('Schema of the table', '', FTarget.Tables.TableByName('dd_audit_log').SchemaName);
  AssertEquals('Enum type left out', 0, FTarget.UserTypes.Count);
  lDomain := FTarget.Domains.FindDomain('dd_t_status');
  AssertNotNull('Enum type becomes a domain', lDomain);
  AssertEquals('Domain size', 9, lDomain.Size);
  AssertEquals('Domain check', 'VALUE IN (''new'', ''paid'', ''shipped'', ''cancelled'')', lDomain.CheckConstraint);
  lField := FTarget.Tables.TableByName('dd_order').Fields.FieldByName('status');
  AssertEquals('Field uses the domain', 'dd_t_status', lField.DomainName);
  AssertEquals('Field has no native type', '', lField.DBTypeName);
  CheckIssue('Sequence options', tikWarning, otSequenceDef, 'dd_seq_ticket');
  AssertEquals('Cycle cleared', False, FTarget.Sequences.SequenceByName('dd_seq_ticket').Cycle);
  lIndex := FTarget.Tables.TableByName('dd_product').Indexes.FindIndex('ix_dd_product_legacy_hash');
  AssertEquals('Index method dropped', '', lIndex.IndexMethod);
  AssertFalse('Computed field not stored',
    FTarget.Tables.TableByName('dd_product').Fields.FieldByName('price_incl').ComputedStored);
  AssertEquals('Collation C dropped', '', FTarget.Tables.TableByName('dd_customer').Fields.FieldByName('name').Collation);
end;


procedure TTestDDTranslateDictionary.TestPartialIndexVersion;

begin
  Build(ssPostgreSQL, SPostgreSQL);
  TranslateTo(SFirebird, '4.0');
  AssertEquals('Firebird 4 has no partial index', '',
    FTarget.Tables.TableByName('dd_order').Indexes.FindIndex('ix_dd_order_open').WhereClause);
  CheckIssue('Where clause', tikWarning, otIndexDef, 'dd_order.ix_dd_order_open', 'WhereClause');
  TranslateTo(SFirebird, '5.0');
  AssertEquals('Firebird 5 has partial indexes', 'status <> ''cancelled''',
    FTarget.Tables.TableByName('dd_order').Indexes.FindIndex('ix_dd_order_open').WhereClause);
end;


procedure TTestDDTranslateDictionary.TestEnumToCheck;

var
  lField: TDDFieldDef;

begin
  Build(ssPostgreSQL, SPostgreSQL);
  TranslateTo(SSQLite);
  lField := FTarget.Tables.TableByName('dd_order').Fields.FieldByName('status');
  AssertEquals('No domain', '', lField.DomainName);
  AssertEquals('Check on the field', 'status IN (''new'', ''paid'', ''shipped'', ''cancelled'')', lField.Constraint);
  AssertTrue('String type', lField.FieldType = ftString);
  CheckIssue('Enum', tikInfo, otUserTypeDef, 'dd_t_status');
end;


procedure TTestDDTranslateDictionary.TestDomainsInlined;

var
  lField: TDDFieldDef;

begin
  Build(ssFirebird, SFirebird);
  TranslateTo(SSQLite);
  AssertEquals('Domains left out', 0, FTarget.Domains.Count);
  lField := FTarget.Tables.TableByName('dd_customer').Fields.FieldByName('code');
  AssertEquals('No domain', '', lField.DomainName);
  AssertTrue('Required from the domain', lField.Required);
  AssertEquals('Size from the domain', 10, lField.Size);
  AssertEquals('Check from the domain', 'code = UPPER(code)', lField.Constraint);
  lField := FTarget.Tables.TableByName('dd_customer').Fields.FieldByName('credit_limit');
  AssertEquals('Default from the domain', '0', lField.DBDefault);
  CheckIssue('Domain', tikInfo, otDomainDef, 'dd_d_code');
end;


procedure TTestDDTranslateDictionary.TestSequencesDropped;

begin
  Build(ssFirebird, SFirebird);
  TranslateTo(SSQLite);
  AssertEquals('Sequences left out', 0, FTarget.Sequences.Count);
  CheckIssue('Sequence', tikUntranslated, otSequenceDef, 'dd_seq_invoice');
end;


procedure TTestDDTranslateDictionary.TestCollationMap;

begin
  Build(ssFirebird, SFirebird);
  FTranslator.CollationMap.Values['UNICODE_CI'] := 'C';
  TranslateTo(SPostgreSQL);
  AssertEquals('Mapped collation', 'C', FTarget.Tables.TableByName('dd_customer').Fields.FieldByName('name').Collation);
  AssertNull('No issue', FTranslator.Issues.FindIssue(otField, 'dd_customer.name', 'Collation'));
end;


procedure TTestDDTranslateDictionary.TestCharacterSetMap;

var
  lField: TDDFieldDef;

begin
  FSource.SourceDialect := 'MySQL';
  lField := FSource.Tables.AddTable('t').AddField('a');
  lField.FieldType := ftString;
  lField.Size := 10;
  lField.CharacterSet := 'utf8mb4';
  FTranslator.CharacterSetMap.Values['utf8mb4'] := 'UTF8';
  TranslateTo(SFirebird);
  AssertEquals('Mapped character set', 'UTF8', FTarget.Tables[0].Fields[0].CharacterSet);
  FTranslator.CharacterSetMap.Clear;
  FSource.Tables[0].Fields[0].CharacterSet := 'koi8r';
  TranslateTo(SFirebird);
  AssertEquals('Unmapped character set dropped', '', FTarget.Tables[0].Fields[0].CharacterSet);
  CheckIssue('Character set', tikWarning, otField, 't.a', 'CharacterSet');
end;


procedure TTestDDTranslateDictionary.TestNativeTypeMapped;

var
  lField: TDDFieldDef;

begin
  FSource.SourceDialect := SFirebird;
  lField := FSource.Tables.AddTable('t').AddField('notes');
  lField.FieldType := ftUnknown;
  lField.DBTypeName := 'BLOB SUB_TYPE TEXT';
  lField := FSource.Tables[0].AddField('code');
  lField.FieldType := ftString;
  lField.Size := 20;
  lField.DBTypeName := 'VARCHAR(20) CHARACTER SET UTF8';
  TranslateTo(SPostgreSQL);
  lField := FTarget.Tables[0].Fields.FieldByName('notes');
  AssertTrue('Portable type from the native type', lField.FieldType = ftMemo);
  AssertEquals('Native type cleared', '', lField.DBTypeName);
  AssertEquals('Native type of a known type cleared', '', FTarget.Tables[0].Fields.FieldByName('code').DBTypeName);
end;


procedure TTestDDTranslateDictionary.TestUnknownNativeType;

var
  lField: TDDFieldDef;

begin
  FSource.SourceDialect := SPostgreSQL;
  lField := FSource.Tables.AddTable('t').AddField('doc');
  lField.FieldType := ftUnknown;
  lField.DBTypeName := 'tsvector';
  TranslateTo(SFirebird);
  CheckIssue('Unknown type', tikWarning, otField, 't.doc', 'DBTypeName');
  AssertEquals('Native type kept', 'tsvector', FTarget.Tables[0].Fields[0].DBTypeName);
end;


procedure TTestDDTranslateDictionary.TestVarcharWithoutLength;

var
  lField: TDDFieldDef;

begin
  FSource.SourceDialect := SPostgreSQL;
  lField := FSource.Tables.AddTable('t').AddField('s');
  lField.FieldType := ftString;
  lField.DBTypeName := 'character varying';
  TranslateTo(SFirebird);
  AssertTrue('Declared as memo', FTarget.Tables[0].Fields[0].FieldType = ftMemo);
  CheckIssue('Varchar', tikWarning, otField, 't.s', 'Size');
end;


procedure TTestDDTranslateDictionary.TestSerialToFirebird;

var
  lField: TDDFieldDef;
  lSeq: TDDSequenceDef;

begin
  FSource.SourceDialect := SPostgreSQL;
  lField := FSource.Tables.AddTable('t').AddField('id');
  lField.FieldType := ftInteger;
  lField.Required := True;
  lField.IdentityKind := ikSequenceTrigger;
  lField.SequenceName := 't_id_seq';
  lField.DBDefault := 'nextval(''t_id_seq''::regclass)';
  lSeq := FSource.Sequences.AddSequence('t_id_seq');
  lSeq.OwnedByTable := 't';
  lSeq.OwnedByField := 'id';
  TranslateTo(SFirebird);
  lField := FTarget.Tables[0].Fields[0];
  AssertEquals('Default dropped', '', lField.DBDefault);
  AssertTrue('Identity column', lField.IdentityKind = ikByDefault);
  AssertEquals('Owned sequence left out', 0, FTarget.Sequences.Count);
  TranslateTo(SPostgreSQL);
  AssertEquals('Same dialect keeps the default', 'nextval(''t_id_seq''::regclass)', FTarget.Tables[0].Fields[0].DBDefault);
end;


procedure TTestDDTranslateDictionary.TestBooleanDefault;

var
  lField: TDDFieldDef;

begin
  BuildDDReference(FSource, ssMSSQL);
  FSource.SourceDialect := 'MSSQL';
  TranslateTo(SPostgreSQL);
  lField := FTarget.Tables.TableByName('dd_customer').Fields.FieldByName('is_active');
  AssertEquals('Boolean literal', 'TRUE', lField.DBDefault);
  AssertEquals('Date default', 'CURRENT_DATE',
    FTarget.Tables.TableByName('dd_order').Fields.FieldByName('order_date').DBDefault);
  AssertEquals('Timestamp default', 'CURRENT_TIMESTAMP',
    FTarget.Tables.TableByName('dd_customer').Fields.FieldByName('created_at').DBDefault);
end;


procedure TTestDDTranslateDictionary.TestUntranslatableCheck;

begin
  FSource.SourceDialect := SPostgreSQL;
  FSource.Tables.AddTable('t').AddField('name').FieldType := ftString;
  FSource.Tables[0].CheckConstraints.AddCheckConstraint('ck_name').Expression := 'name ~ ''^[A-Z]''';
  FSource.Tables[0].CheckConstraints.AddCheckConstraint('ck_len').Expression := 'length(name) > 1';
  TranslateTo(SFirebird);
  AssertEquals('Untranslatable check left out', 1, FTarget.Tables[0].CheckConstraints.Count);
  AssertEquals('Other check translated', 'CHAR_LENGTH(name) > 1', FTarget.Tables[0].CheckConstraints[0].Expression);
  CheckIssue('Check', tikUntranslated, otCheckConstraintDef, 't.ck_name');
end;


procedure TTestDDTranslateDictionary.TestUntranslatableView;

begin
  FSource.SourceDialect := SPostgreSQL;
  FSource.Views.AddView('v1').Source := 'SELECT name FROM t WHERE name ~ ''x''';
  FSource.Views.AddView('v2').Source := 'SELECT name FROM v1';
  FSource.Views.AddView('v3').Source := 'SELECT now() AS ts';
  TranslateTo(SFirebird);
  AssertEquals('Only the translatable view is left', 1, FTarget.Views.Count);
  AssertEquals('Translated view', 'SELECT CURRENT_TIMESTAMP AS ts', FTarget.Views[0].Source);
  CheckIssue('View', tikUntranslated, otViewDef, 'v1');
  CheckIssue('Dependent view', tikUntranslated, otViewDef, 'v2');
end;


procedure TTestDDTranslateDictionary.TestIndexExpressionParens;

var
  lTable: TDDTableDef;

begin
  FSource.SourceDialect := SFirebird;
  lTable := FSource.Tables.AddTable('t');
  lTable.AddField('a').FieldType := ftInteger;
  with lTable.Indexes.AddIndex('ix_sum') do
    begin
    Expression := 'a + 1';
    Options := [ixExpression];
    end;
  with lTable.Indexes.AddIndex('ix_lower') do
    begin
    Expression := 'LOWER(a)';
    Options := [ixExpression];
    end;
  TranslateTo(SPostgreSQL);
  AssertEquals('Expression enclosed', '(a + 1)', FTarget.Tables[0].Indexes.FindIndex('ix_sum').Expression);
  AssertEquals('Call kept', 'LOWER(a)', FTarget.Tables[0].Indexes.FindIndex('ix_lower').Expression);
end;


procedure TTestDDTranslateDictionary.TestSchemaQualifiedReferences;

begin
  FSource.SourceDialect := SPostgreSQL;
  FSource.Tables.AddTable('a').SchemaName := 'public';
  FSource.Tables.AddTable('b').SchemaName := 'other';
  FSource.Tables[1].ForeignKeys.AddForeignKey('fk_b_a').ReferencesTable := 'public.a';
  FSource.Triggers.AddTrigger('tr', 'other.b');
  TranslateTo(SFirebird);
  AssertEquals('Default schema dropped', '', FTarget.Tables[0].SchemaName);
  AssertEquals('Other schema dropped', '', FTarget.Tables[1].SchemaName);
  AssertEquals('Reference without schema', 'a', FTarget.Tables[1].ForeignKeys[0].ReferencesTable);
  AssertEquals('Trigger table without schema', 'b', FTarget.Triggers[0].TableName);
end;


procedure TTestDDTranslateDictionary.TestSchemasNotCreated;

begin
  Build(ssPostgreSQL, SPostgreSQL);
  TranslateTo('Oracle');
  AssertEquals('Schema left out', 0, FTarget.Schemas.Count);
  AssertEquals('Table without schema', '', FTarget.Tables.TableByName('dd_audit_log').SchemaName);
  CheckIssue('Schema', tikInfo, otSchemaDef, 'dd_extra');
end;


procedure TTestDDTranslateDictionary.TestOnTranslateSource;

var
  lTrigger: TDDTriggerDef;

begin
  Build(ssFirebird, SFirebird);
  FTranslator.OnTranslateSource := @DoTranslateTrigger;
  TranslateTo(SPostgreSQL);
  lTrigger := FTarget.Triggers.FindTrigger('dd_tr_product_stock');
  AssertEquals('Handled trigger has the target dialect', SPostgreSQL, lTrigger.SourceDialect);
  AssertEquals('Handled body', 'EXECUTE FUNCTION dd_tf_product_stock()', lTrigger.Body);
  AssertFalse('No issue for the handled trigger',
    FTranslator.Issues.IsUntranslated(otTriggerDef, 'dd_tr_product_stock'));
  CheckIssue('Other trigger', tikUntranslated, otTriggerDef, 'dd_tr_order_line_audit');
end;


procedure TTestDDTranslateDictionary.TestOnTranslateExpression;

begin
  Build(ssFirebird, SFirebird);
  FTranslator.OnTranslateExpression := @DoTranslateExpression;
  TranslateTo(SPostgreSQL);
  AssertEquals('Handled expression', 'price >= 0.0',
    FTarget.Tables.TableByName('dd_product').CheckConstraints.FindCheckConstraint('ck_dd_product_price').Expression);
end;


procedure TTestDDTranslateDictionary.TestKeepGrants;

begin
  Build(ssFirebird, SFirebird);
  FTranslator.Options := [toKeepGrants];
  TranslateTo(SPostgreSQL);
  AssertEquals('Table and view grants kept', 2, FTarget.Grants.Count);
  CheckIssue('Procedure grant', tikInfo, otGrantDef, 'dd_p_add_line');
end;


procedure TTestDDTranslateDictionary.TestCreateScript;

var
  lScript: TStringList;
  lText: string;

begin
  Build(ssFirebird, SFirebird);
  lScript := TStringList.Create;
  try
    FTranslator.TargetDialect := SPostgreSQL;
    FTranslator.CreateScript(FSource, lScript);
    lText := lScript.Text;
    AssertTrue('Generated column', Pos('GENERATED ALWAYS AS (price * 1.21) STORED', lText) > 0);
    AssertTrue('No COMPUTED BY', Pos('COMPUTED BY', lText) = 0);
    AssertTrue('No collation of Firebird', Pos('UNICODE_CI', lText) = 0);
    AssertTrue('No exception', Pos('CREATE EXCEPTION', lText) = 0);
    AssertTrue('Untranslated trigger in a comment', Pos('/* WARNING: trigger dd_tr_product_stock', lText) > 0);
    AssertTrue('Issues of the script', FTranslator.Issues.Count > 0);
  finally
    lScript.Free;
  end;
end;



procedure TTestDDTranslateDictionary.TestTargetServer;

var
  lEngine: TTargetServerEngine;

begin
  lEngine := TTargetServerEngine.Create(nil);
  try
    FTranslator.SetTargetServer(lEngine);
    AssertEquals('Dialect of the engine', SPostgreSQL, FTranslator.TargetDialect);
    AssertEquals('Version of the server', '11.2', FTranslator.TargetVersion);
    AssertEquals('SQL engine generates for the server version', '11.2', FTranslator.Engine.TargetVersion);
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDTranslateDictionary.TestCommentsDroppedWithoutSupport;

var
  lEngine: TLimitedPQEngine;

begin
  Build(ssFirebird, SFirebird);
  lEngine := TLimitedPQEngine.Create;
  try
    FTranslator.TargetEngine := lEngine;
    FTranslator.Translate(FSource, FTarget);
    AssertEquals('Table comment dropped', '', FTarget.Tables.TableByName('dd_customer').Comment);
    CheckIssue('Comments', tikInfo, otUnknown, '', 'Comment');
  finally
    FTranslator.TargetEngine := nil;
    lEngine.Free;
  end;
  FTranslator.TargetDialect := '';
  TranslateTo(SPostgreSQL);
  AssertEquals('Table comment kept', 'Customers', FTarget.Tables.TableByName('dd_customer').Comment);
end;


procedure TTestDDTranslateDictionary.TestExpressionIndexWithoutSupport;

var
  lEngine: TLimitedPQEngine;

begin
  Build(ssFirebird, SFirebird);
  lEngine := TLimitedPQEngine.Create;
  try
    FTranslator.TargetEngine := lEngine;
    FTranslator.Translate(FSource, FTarget);
    AssertNull('Expression index dropped',
      FTarget.Tables.TableByName('dd_customer').Indexes.FindIndex('ix_dd_customer_email_lower'));
    CheckIssue('Expression index', tikUntranslated, otIndexDef, 'dd_customer.ix_dd_customer_email_lower');
  finally
    FTranslator.TargetEngine := nil;
    lEngine.Free;
  end;
  FTranslator.TargetDialect := '';
  TranslateTo(SMSSQL);
  AssertNull('No expression index on SQL Server',
    FTarget.Tables.TableByName('dd_customer').Indexes.FindIndex('ix_dd_customer_email_lower'));
  CheckIssue('Expression index on SQL Server', tikUntranslated, otIndexDef, 'dd_customer.ix_dd_customer_email_lower');
end;


procedure TTestDDTranslateDictionary.TestIncludedFieldsDropped;

begin
  Build(ssMSSQL, SMSSQL);
  FSource.Tables.TableByName('dd_customer').Indexes.IndexByName('ix_dd_customer_name').IncludedFields := 'email';
  TranslateTo(SFirebird);
  AssertEquals('No INCLUDE on Firebird', '',
    FTarget.Tables.TableByName('dd_customer').Indexes.IndexByName('ix_dd_customer_name').IncludedFields);
  CheckIssue('Included fields', tikWarning, otIndexDef, 'dd_customer.ix_dd_customer_name', 'IncludedFields');
  TranslateTo(SPostgreSQL, '10');
  AssertEquals('No INCLUDE before PostgreSQL 11', '',
    FTarget.Tables.TableByName('dd_customer').Indexes.IndexByName('ix_dd_customer_name').IncludedFields);
end;


procedure TTestDDTranslateDictionary.TestIncludedFieldsKept;

begin
  Build(ssMSSQL, SMSSQL);
  FSource.Tables.TableByName('dd_customer').Indexes.IndexByName('ix_dd_customer_name').IncludedFields := 'email';
  TranslateTo(SPostgreSQL);
  AssertEquals('INCLUDE on PostgreSQL', 'email',
    FTarget.Tables.TableByName('dd_customer').Indexes.IndexByName('ix_dd_customer_name').IncludedFields);
  AssertNull('No issue', FTranslator.Issues.FindIssue(otIndexDef, 'dd_customer.ix_dd_customer_name', 'IncludedFields'));
end;


procedure TTestDDTranslateDictionary.TestRoutineCharacteristicsDropped;

var
  lProc: TDDProcedureDef;

begin
  Build(ssPostgreSQL, SPostgreSQL);
  lProc := FSource.Procedures.ProcedureByName('dd_f_order_total');
  lProc.Volatility := volStable;
  lProc.SQLSecurity := sqsDefiner;
  lProc.DataAccess := dacReadsSQLData;
  TranslateTo(SFirebird);
  lProc := FTarget.Procedures.ProcedureByName('dd_f_order_total');
  AssertTrue('No volatility on Firebird', lProc.Volatility = volDefault);
  AssertTrue('No data access on Firebird', lProc.DataAccess = dacDefault);
  CheckIssue('Volatility', tikInfo, otProcedureDef, 'dd_f_order_total', 'Volatility');
  CheckIssue('Data access', tikInfo, otProcedureDef, 'dd_f_order_total', 'DataAccess');
  TranslateTo(SMSSQL);
  lProc := FTarget.Procedures.ProcedureByName('dd_f_order_total');
  AssertTrue('No SQL security on SQL Server', lProc.SQLSecurity = sqsDefault);
  CheckIssue('SQL security', tikInfo, otProcedureDef, 'dd_f_order_total', 'SQLSecurity');
end;


procedure TTestDDTranslateDictionary.TestRoutineCharacteristicsKept;

var
  lProc: TDDProcedureDef;

begin
  Build(ssPostgreSQL, SPostgreSQL);
  lProc := FSource.Procedures.ProcedureByName('dd_f_order_total');
  lProc.SQLSecurity := sqsDefiner;
  lProc.DataAccess := dacReadsSQLData;
  TranslateTo(SMySQL);
  lProc := FTarget.Procedures.ProcedureByName('dd_f_order_total');
  AssertTrue('SQL security on MySQL', lProc.SQLSecurity = sqsDefiner);
  AssertTrue('Data access on MySQL', lProc.DataAccess = dacReadsSQLData);
  FSource.SourceDialect := SMySQL;
  lProc := FSource.Procedures.ProcedureByName('dd_f_order_total');
  lProc.Volatility := volDefault;
  lProc.DataAccess := dacDefault;
  lProc.SQLSecurity := sqsInvoker;
  TranslateTo(SPostgreSQL);
  AssertTrue('SQL security on PostgreSQL',
    FTarget.Procedures.ProcedureByName('dd_f_order_total').SQLSecurity = sqsInvoker);
end;


procedure TTestDDTranslateDictionary.TestSequenceDataTypeDropped;

begin
  Build(ssPostgreSQL, SPostgreSQL);
  FSource.Sequences.SequenceByName('dd_seq_ticket').DataType := ftInteger;
  TranslateTo(SFirebird);
  AssertTrue('No sequence type on Firebird', FTarget.Sequences.SequenceByName('dd_seq_ticket').DataType = ftUnknown);
  CheckIssue('Sequence type', tikInfo, otSequenceDef, 'dd_seq_ticket', 'DataType');
end;


procedure TTestDDTranslateDictionary.TestSequenceDataTypeKept;

begin
  Build(ssPostgreSQL, SPostgreSQL);
  FSource.Sequences.SequenceByName('dd_seq_ticket').DataType := ftInteger;
  TranslateTo(SMSSQL);
  AssertTrue('Sequence type on SQL Server', FTarget.Sequences.SequenceByName('dd_seq_ticket').DataType = ftInteger);
  AssertNull('No issue', FTranslator.Issues.FindIssue(otSequenceDef, 'dd_seq_ticket', 'DataType'));
end;


procedure TTestDDTranslateDictionary.TestDefaultCharacterSets;

var
  lField: TDDFieldDef;

begin
  FSource.SourceDialect := SFirebird;
  lField := FSource.Tables.AddTable('t').AddField('a');
  lField.FieldType := ftString;
  lField.Size := 10;
  lField.CharacterSet := 'UTF8';
  lField := FSource.Tables[0].AddField('b');
  lField.FieldType := ftString;
  lField.Size := 10;
  lField.CharacterSet := 'ISO8859_1';
  TranslateTo(SMySQL);
  AssertEquals('Firebird UTF8 on MySQL', 'utf8mb4', FTarget.Tables[0].Fields[0].CharacterSet);
  AssertEquals('Firebird ISO8859_1 on MySQL', 'latin1', FTarget.Tables[0].Fields[1].CharacterSet);
  AssertNull('No issue for a mapped character set', FTranslator.Issues.FindIssue(otField, 't.a', 'CharacterSet'));
  TranslateTo(SOracle);
  AssertEquals('Firebird UTF8 on Oracle', 'AL32UTF8', FTarget.Tables[0].Fields[0].CharacterSet);
  TranslateTo(SMSSQL);
  AssertEquals('No character sets on SQL Server', '', FTarget.Tables[0].Fields[0].CharacterSet);
  CheckIssue('SQL Server character set', tikInfo, otField, 't.a', 'CharacterSet');
  TranslateTo(SPostgreSQL);
  AssertEquals('No column character sets on PostgreSQL', '', FTarget.Tables[0].Fields[0].CharacterSet);
  FSource.SourceDialect := SMySQL;
  FSource.Tables[0].Fields[0].CharacterSet := 'utf8mb4';
  FSource.Tables[0].Fields[1].CharacterSet := 'latin1';
  TranslateTo(SFirebird);
  AssertEquals('MySQL utf8mb4 on Firebird', 'UTF8', FTarget.Tables[0].Fields[0].CharacterSet);
  AssertEquals('MySQL latin1 on Firebird', 'ISO8859_1', FTarget.Tables[0].Fields[1].CharacterSet);
  FSource.SourceDialect := SOracle;
  FSource.Tables[0].Fields[0].CharacterSet := 'AL32UTF8';
  TranslateTo(SFirebird);
  AssertEquals('Oracle AL32UTF8 on Firebird', 'UTF8', FTarget.Tables[0].Fields[0].CharacterSet);
end;


procedure TTestDDTranslateDictionary.TestCharacterSetMapOverridesDefault;

var
  lField: TDDFieldDef;

begin
  FSource.SourceDialect := SMySQL;
  lField := FSource.Tables.AddTable('t').AddField('a');
  lField.FieldType := ftString;
  lField.Size := 10;
  lField.CharacterSet := 'utf8mb4';
  FTranslator.CharacterSetMap.Values['utf8mb4'] := 'UNICODE_FSS';
  TranslateTo(SFirebird);
  AssertEquals('Map wins over the default', 'UNICODE_FSS', FTarget.Tables[0].Fields[0].CharacterSet);
end;


{ TTestDDTypeEquivalence }

procedure TTestDDTypeEquivalence.SetUp;

begin
  inherited SetUp;
  FSource := TFPDataDictionary.Create;
  FSource.SourceDialect := SFirebird;
  FTarget := TFPDataDictionary.Create;
  FTarget.SourceDialect := SPostgreSQL;
  FSource.Tables.AddTable('t');
  FTarget.Tables.AddTable('t');
  FDiffer := TDDCrossDiffer.Create;
  FDiffer.IgnoreClientProperties;
end;


procedure TTestDDTypeEquivalence.TearDown;

begin
  FreeAndNil(FDiffer);
  FreeAndNil(FTarget);
  FreeAndNil(FSource);
  inherited TearDown;
end;


function TTestDDTypeEquivalence.AddField(aDD: TFPDataDictionary; const aName: string; aType: TFieldType;
  aSize: Integer; aPrecision: Integer): TDDFieldDef;

begin
  Result := aDD.Tables[0].AddField(aName);
  Result.FieldType := aType;
  Result.Size := aSize;
  Result.Precision := aPrecision;
end;


procedure TTestDDTypeEquivalence.CheckNoDifferences(const aMsg: string);

var
  lList: TStringList;

begin
  FDiffer.CompareDictionaries(FSource, FTarget);
  if FDiffer.Differences.Count = 0 then
    Exit;
  lList := TStringList.Create;
  try
    FDiffer.Differences.ToStrings(lList);
    Fail(aMsg + ':' + LineEnding + lList.Text);
  finally
    lList.Free;
  end;
end;


procedure TTestDDTypeEquivalence.TestBlobTextVersusText;

begin
  AddField(FSource, 'notes', ftMemo).DBTypeName := 'BLOB SUB_TYPE TEXT';
  AddField(FTarget, 'notes', ftMemo).DBTypeName := 'text';
  AddField(FSource, 'photo', ftBlob).DBTypeName := 'BLOB SUB_TYPE BINARY';
  AddField(FTarget, 'photo', ftBlob).DBTypeName := 'bytea';
  CheckNoDifferences('Text and binary blobs');
end;


procedure TTestDDTypeEquivalence.TestWideString;

begin
  AddField(FSource, 'name', ftWideString, 100).DBTypeName := 'VARCHAR(100) CHARACTER SET UTF8';
  AddField(FTarget, 'name', ftString, 100).DBTypeName := 'character varying(100)';
  AddField(FSource, 'memo', ftWideMemo);
  AddField(FTarget, 'memo', ftMemo);
  CheckNoDifferences('Wide and plain strings');
end;


procedure TTestDDTypeEquivalence.TestIntegerTypes;

begin
  AddField(FSource, 'small', ftSmallint).DBTypeName := 'SMALLINT';
  AddField(FTarget, 'small', ftSmallint).DBTypeName := 'int2';
  AddField(FSource, 'big', ftLargeint).DBTypeName := 'BIGINT';
  AddField(FTarget, 'big', ftLargeint).DBTypeName := 'bigint';
  CheckNoDifferences('Integer types');
end;


procedure TTestDDTypeEquivalence.TestIdentityVersusSerial;

var
  lField: TDDFieldDef;

begin
  lField := AddField(FSource, 'id', ftInteger);
  lField.IdentityKind := ikByDefault;
  lField.IdentityStart := 1;
  lField.DBTypeName := 'INTEGER';
  lField := AddField(FTarget, 'id', ftInteger);
  lField.IdentityKind := ikSequenceTrigger;
  lField.SequenceName := 't_id_seq';
  lField.DBDefault := 'nextval(''t_id_seq''::regclass)';
  lField.DBTypeName := 'integer';
  CheckNoDifferences('Identity and serial');
end;


procedure TTestDDTypeEquivalence.TestComputedTypes;

var
  lField: TDDFieldDef;

begin
  lField := AddField(FSource, 'total', ftFMTBcd, 6, 38);
  lField.ComputedExpression := 'price * 1.21';
  lField := AddField(FTarget, 'total', ftBCD, 4, 16);
  lField.ComputedExpression := '(price * 1.21)';
  lField.ComputedStored := True;
  CheckNoDifferences('Computed field of Firebird');
end;


procedure TTestDDTypeEquivalence.TestExpressions;

begin
  FSource.Tables[0].CheckConstraints.AddCheckConstraint('ck').Expression := 'operation IN (''I'', ''U'')';
  FTarget.Tables[0].CheckConstraints.AddCheckConstraint('ck').Expression :=
    '((operation)::text = ANY ((ARRAY[''I''::character varying, ''U''::character varying])::text[]))';
  AddField(FSource, 'created', ftDateTime).DBDefault := 'CURRENT_TIMESTAMP';
  AddField(FTarget, 'created', ftDateTime).DBDefault := 'now()';
  with FSource.Tables[0].Indexes.AddIndex('ix') do
    begin
    Expression := 'LOWER(email)';
    Options := [ixExpression];
    end;
  with FTarget.Tables[0].Indexes.AddIndex('ix') do
    begin
    Expression := 'lower((email)::text)';
    Options := [ixExpression];
    end;
  CheckNoDifferences('Equivalent expressions');
end;


procedure TTestDDTypeEquivalence.TestSchemaNames;

begin
  FTarget.Tables[0].SchemaName := 'public';
  FSource.Views.AddView('v').Source := 'SELECT 1 FROM t';
  FTarget.Views.AddView('v').Source := ' SELECT 1 FROM t;';
  FTarget.Views[0].SchemaName := 'public';
  CheckNoDifferences('Default schema');
end;


procedure TTestDDTypeEquivalence.TestCollationDropped;

begin
  with AddField(FSource, 'name', ftString, 10) do
    begin
    Collation := 'UNICODE_CI';
    CharacterSet := 'UTF8';
    end;
  AddField(FTarget, 'name', ftString, 10);
  CheckNoDifferences('Collation and character set left out');
end;


procedure TTestDDTypeEquivalence.TestRealDifference;

var
  lDiff: TDDDifference;

begin
  AddField(FSource, 'name', ftString, 10);
  AddField(FTarget, 'name', ftString, 20);
  AddField(FSource, 'price', ftBCD, 2, 10).DBDefault := '0';
  AddField(FTarget, 'price', ftBCD, 2, 10).DBDefault := '1';
  FDiffer.CompareDictionaries(FSource, FTarget);
  lDiff := FDiffer.Differences.FindDifference(otField, 'name', 't');
  AssertNotNull('Size difference found', lDiff);
  AssertTrue('Size changed', lDiff.IsChanged('Size'));
  lDiff := FDiffer.Differences.FindDifference(otField, 'price', 't');
  AssertNotNull('Default difference found', lDiff);
  AssertTrue('Default changed', lDiff.IsChanged('DBDefault'));
end;


procedure TTestDDTypeEquivalence.TestSameDialectTypes;

var
  lDiff: TDDDifference;

begin
  FTarget.SourceDialect := SFirebird;
  AddField(FSource, 'a', ftInteger).Collation := 'UNICODE_CI';
  AddField(FTarget, 'a', ftInteger);
  FDiffer.CompareDictionaries(FSource, FTarget);
  lDiff := FDiffer.Differences.FindDifference(otField, 'a', 't');
  AssertNotNull('Collation counts within one dialect', lDiff);
  AssertTrue('Collation changed', lDiff.IsChanged('Collation'));
end;


procedure TTestDDTypeEquivalence.TestCompareValueHook;

var
  lDiffer: TDDDiffer;
  lEquivalence: TDDTypeEquivalence;

begin
  AddField(FSource, 'notes', ftMemo).DBTypeName := 'BLOB SUB_TYPE TEXT';
  AddField(FTarget, 'notes', ftMemo).DBTypeName := 'text';
  lDiffer := TDDDiffer.Create;
  lEquivalence := TDDTypeEquivalence.Create(SFirebird, SPostgreSQL);
  try
    lDiffer.IgnoreClientProperties;
    lDiffer.CompareDictionaries(FSource, FTarget);
    AssertEquals('Plain differ sees the native types', 1, lDiffer.Differences.Count);
    lDiffer.OnCompareValue := @lEquivalence.CompareValue;
    lDiffer.CompareDictionaries(FSource, FTarget);
    AssertEquals('Differ with the equivalence hook', 0, lDiffer.Differences.Count);
  finally
    lEquivalence.Free;
    lDiffer.Free;
  end;
end;


procedure TTestDDTypeEquivalence.TestReferenceAcrossDialects;

var
  lTranslator: TDDDictionaryTranslator;
  lIndex: Integer;
  lDiff: TDDDifference;
  lList: TStringList;

begin
  BuildDDReference(FSource, ssFirebird);
  FSource.SourceDialect := SFirebird;
  lTranslator := TDDDictionaryTranslator.Create(nil);
  lList := TStringList.Create;
  try
    lTranslator.TargetDialect := SPostgreSQL;
    lTranslator.Translate(FSource, FTarget);
    FDiffer.CompareDictionaries(FSource, FTarget, diffAll - [DiffGrants, DiffProcedures, DiffTriggers, DiffExceptions]);
    for lIndex := 0 to FDiffer.Differences.Count - 1 do
      begin
      lDiff := FDiffer.Differences[lIndex];
      lList.Add(lDiff.AsString);
      end;
    AssertEquals('Translated reference differs only in what was left out:' + LineEnding + lList.Text, 0, lList.Count);
  finally
    lList.Free;
    lTranslator.Free;
  end;
end;


initialization
  RegisterTest('DataDict', TTestDDTranslateExpression);
  RegisterTest('DataDict', TTestDDTranslateDictionary);
  RegisterTest('DataDict', TTestDDTypeEquivalence);
end.
