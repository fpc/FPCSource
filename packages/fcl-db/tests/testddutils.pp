{
  Data dictionary test helpers: fixture scripts, scratch databases, the
  reference dictionary of the fixture schema and dictionary comparison,
  plus the fixture and reference tests registered under DataDict.
}
unit TestDDUtils;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, db, sqldb, toolsunit, sqldbtoolsunit,
  fpdatadict;

type
  EDDTestError = class(Exception);

  { TDDFixtureScript }

  // Script runner that commits after every statement and can skip failing statements.
  TDDFixtureScript = class(TSQLScript)
  private
    FIgnoreErrors: Boolean;
    FErrors: TStrings;
    procedure DoException(aSender: TObject; aStatement: TStrings; aException: Exception; var aContinue: Boolean);
  protected
    procedure ExecuteCommit(CommitRetaining: boolean=true); override;
  public
    // Create a script with AutoCommit and SET TERM support.
    constructor Create(aOwner: TComponent); override;
    // Free the error list.
    destructor Destroy; override;
    // Statements that failed while IgnoreErrors was set, with their error messages.
    property Errors: TStrings read FErrors;
    // When set, a failing statement is rolled back and the script continues.
    property IgnoreErrors: Boolean read FIgnoreErrors write FIgnoreErrors;
  end;

  // Parts of the fixture schema that depend on the server type.
  TDDFixtureFeature = (ffSchemas, ffDomains, ffDomainChecks, ffUserTypes, ffSequences, ffSequenceOptions,
    ffExceptions, ffRoutines, ffRoles, ffComments, ffViewComments, ffExpressionIndexes, ffPartialIndexes,
    ffIndexMethods, ffMultiEventTriggers, ffBeforeTriggers, ffTimeType, ffOnUpdateActions, ffCharacterSets,
    ffRowIdPrimaryKeys);
  TDDFixtureFeatures = set of TDDFixtureFeature;

  // Decides whether two property values are equivalent; aEqual holds the result of the default rules.
  TDDCompareValueEvent = procedure(aSender: TObject; const aPath, aPropName: string; aExpected, aActual: TObject;
    const aExpectedValue, aActualValue: string; var aEqual: Boolean) of object;
  // Decides whether a missing (aMissing=True) or surplus item is left out of the comparison.
  TDDIgnoreItemEvent = procedure(aSender: TObject; const aPath: string; aItem: TCollectionItem; aMissing: Boolean;
    var aIgnore: Boolean) of object;

  { TDDDictionaryComparer }

  // Compares two dictionaries object by object and published property by published property.
  TDDDictionaryComparer = class
  private
    FDifferences: TStrings;
    FIgnoreProperties: TStringList;
    FNameProperties: TStringList;
    FSourceProperties: TStringList;
    FNamesCaseSensitive: Boolean;
    FNormalizeSource: Boolean;
    FIgnoreConstraintIndexes: Boolean;
    FIgnoreOwnedSequences: Boolean;
    FCompareViewFields: Boolean;
    FOnCompareValue: TDDCompareValueEvent;
    FOnIgnoreItem: TDDIgnoreItemEvent;
    function SameKey(const aKey1, aKey2: string): Boolean;
  protected
    // Key that identifies an item within its collection.
    function ItemKey(aItem: TCollectionItem): string; virtual;
    // True if the property is in IgnoreProperties as Name or as ClassName.Name.
    function IsIgnoredProperty(aObject: TObject; const aPropName: string): Boolean; virtual;
    // True if a missing or surplus item does not count as a difference.
    function IgnoreItem(const aPath: string; aItem: TCollectionItem; aMissing: Boolean): Boolean; virtual;
    // True if the expected and actual value of a property are equivalent.
    function ValuesEqual(const aPath, aPropName: string; aExpected, aActual: TObject;
      const aExpectedValue, aActualValue: string): Boolean; virtual;
    // Record one difference.
    procedure AddDifference(const aPath, aText: string);
    // Compare all published properties of two objects of the same class.
    procedure CompareProperties(const aPath: string; aExpected, aActual: TObject);
    // Match the items of two collections by key and compare them.
    procedure CompareCollections(const aPath: string; aExpected, aActual: TCollection);
    // Compare two matched items, including their nested collections.
    procedure CompareItems(const aPath: string; aExpected, aActual: TCollectionItem); virtual;
  public
    // Create a comparer that compares everything exactly, apart from case in names.
    constructor Create;
    // Free the lists.
    destructor Destroy; override;
    // Compare the dictionaries; returns True when no differences were found.
    function Compare(aExpected, aActual: TFPDataDictionary): Boolean;
    // Settings for comparing the reference dictionary with an import from aServerType.
    procedure AddImportIgnores(aServerType: TSQLServerType);
    // One line per difference of the last comparison: object path, property, expected and actual value.
    property Differences: TStrings read FDifferences;
    // Properties left out: Name, ClassName.Name, or ClassName to leave out all items of that class.
    property IgnoreProperties: TStringList read FIgnoreProperties;
    // Properties holding identifiers, compared without case unless NamesCaseSensitive is set.
    property NameProperties: TStringList read FNameProperties;
    // Properties holding SQL text, compared with collapsed white space and without case when NormalizeSource is set.
    property SourceProperties: TStringList read FSourceProperties;
    // Match items and compare identifiers with case.
    property NamesCaseSensitive: Boolean read FNamesCaseSensitive write FNamesCaseSensitive;
    // Compare SourceProperties with collapsed white space and without case.
    property NormalizeSource: Boolean read FNormalizeSource write FNormalizeSource;
    // Leave out surplus indexes that back a constraint (ConstraintName set).
    property IgnoreConstraintIndexes: Boolean read FIgnoreConstraintIndexes write FIgnoreConstraintIndexes;
    // Leave out surplus sequences owned by a table column.
    property IgnoreOwnedSequences: Boolean read FIgnoreOwnedSequences write FIgnoreOwnedSequences;
    // Compare the result columns of views.
    property CompareViewFields: Boolean read FCompareViewFields write FCompareViewFields;
    // Type-equivalence hook, called for every compared property value.
    property OnCompareValue: TDDCompareValueEvent read FOnCompareValue write FOnCompareValue;
    // Hook to leave out missing or surplus items.
    property OnIgnoreItem: TDDIgnoreItemEvent read FOnIgnoreItem write FOnIgnoreItem;
  end;

  { TDDScratchDatabase }

  // Empty database, schema or user next to the test database, with its own connection.
  TDDScratchDatabase = class
  private
    FTemplate: TSQLConnection;
    FServerType: TSQLServerType;
    FScratchName: string;
    FConnection: TSQLConnection;
    FTransaction: TSQLTransaction;
    FOraclePassword: string;
    FCreated: Boolean;
    function NewConnection: TSQLConnection;
    procedure ExecuteOnTemplate(const aSQL: string; aImplicit: Boolean = False);
  public
    // Prepare a scratch area for the server of aTemplate; nothing is created yet.
    constructor Create(aTemplate: TSQLConnection; aServerType: TSQLServerType; const aScratchName: string = 'dd_scratch');
    // Drop the scratch area if it was created and free the connection.
    destructor Destroy; override;
    // Drop a leftover scratch area, create a new one and connect to it.
    procedure CreateScratch;
    // Disconnect and remove the scratch area.
    procedure DropScratch;
    // Connection to the scratch area, valid after CreateScratch.
    property Connection: TSQLConnection read FConnection;
    // Transaction of Connection.
    property Transaction: TSQLTransaction read FTransaction;
    // Database, file, schema or user name of the scratch area.
    property ScratchName: string read FScratchName;
    // True between CreateScratch and DropScratch.
    property Created: Boolean read FCreated;
  end;

  { TTestDDFixture }

  // Runs the fixture script of the current server and checks the scratch database helper.
  TTestDDFixture = class(TTestCase)
  private
    function Connector: TSQLDBConnector;
    procedure CheckFixtureAvailable;
  published
    procedure TestFixtureTwice;
    procedure TestFixtureData;
    procedure TestScratchDatabase;
  end;

  { TTestDDReference }

  // Database-free tests of the reference dictionary and the dictionary comparer.
  TTestDDReference = class(TTestCase)
  private
    FExpected: TFPDataDictionary;
    FActual: TFPDataDictionary;
    FComparer: TDDDictionaryComparer;
    procedure CheckDetected(const aWhat, aPath: string);
    procedure DoSizeEquivalent(aSender: TObject; const aPath, aPropName: string; aExpected, aActual: TObject;
      const aExpectedValue, aActualValue: string; var aEqual: Boolean);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestEveryObjectType;
    procedure TestLogicalSchema;
    procedure TestServerDifferences;
    procedure TestEqualPerServer;
    procedure TestIniRoundTrip;
    procedure TestAssignRoundTrip;
    procedure TestDetectDictionary;
    procedure TestDetectSchema;
    procedure TestDetectDomain;
    procedure TestDetectUserType;
    procedure TestDetectSequence;
    procedure TestDetectSequenceDataType;
    procedure TestDetectException;
    procedure TestDetectTable;
    procedure TestDetectField;
    procedure TestDetectIdentity;
    procedure TestDetectComputed;
    procedure TestDetectIndex;
    procedure TestDetectIncludedFields;
    procedure TestDetectForeignKey;
    procedure TestDetectCheckConstraint;
    procedure TestDetectUniqueConstraint;
    procedure TestDetectView;
    procedure TestDetectViewField;
    procedure TestDetectProcedure;
    procedure TestDetectRoutineCharacteristics;
    procedure TestDetectParam;
    procedure TestDetectTrigger;
    procedure TestDetectRole;
    procedure TestDetectGrant;
    procedure TestDetectMissing;
    procedure TestDetectSurplus;
    procedure TestIgnoreProperty;
    procedure TestIgnoreClass;
    procedure TestCompareValueHook;
    procedure TestNameCase;
    procedure TestImportIgnores;
  end;

// Directory with the datadict fixture files, including the trailing path delimiter.
function DDFixtureDir: string;
// Fixture base name for a server type, e.g. 'firebird'; empty when there is no fixture.
function DDFixtureName(aServerType: TSQLServerType): string;
// Full file name of the create (aDrop=False) or drop (aDrop=True) fixture script.
function DDFixtureFileName(aServerType: TSQLServerType; aDrop: Boolean = False): string;
// Qualified name of the fixture audit table, which lives in the second schema where there is one.
function DDAuditLogTable(aServerType: TSQLServerType): string;
// Run a script file on a connection; with aIgnoreErrors failing statements are skipped and counted in the result.
function RunDDScriptFile(aConnection: TSQLConnection; aTransaction: TSQLTransaction; aServerType: TSQLServerType;
  const aFileName: string; aIgnoreErrors: Boolean = False): Integer;
// Run the drop script of the fixture, ignoring errors.
procedure DropDDFixture(aConnection: TSQLConnection; aTransaction: TSQLTransaction; aServerType: TSQLServerType);
// Run the drop script and then the create script of the fixture.
procedure LoadDDFixture(aConnection: TSQLConnection; aTransaction: TSQLTransaction; aServerType: TSQLServerType);
// Server-dependent features of the fixture schema; ssUnknown gives the logical schema with every feature.
function DDFixtureFeatures(aServerType: TSQLServerType): TDDFixtureFeatures;
// Clear aDD and fill it with the fixture schema of datadict/README.txt as seen on aServerType.
procedure BuildDDReference(aDD: TFPDataDictionary; aServerType: TSQLServerType = ssUnknown);
// Fail with a list of differences when the two dictionaries differ; aComparer sets ignores and equivalences.
procedure AssertDictionariesEqual(const aMsg: string; aExpected, aActual: TFPDataDictionary;
  aComparer: TDDDictionaryComparer = nil);

implementation

uses
  TypInfo, Variants;

const
  SFixtureDir = 'datadict';


function DDFixtureDir: string;

var
  lCandidates: array[0..2] of string;
  lDir: string;
  lIndex: Integer;

begin
  lCandidates[0] := IncludeTrailingPathDelimiter(GetCurrentDir) + SFixtureDir;
  lCandidates[1] := ExtractFilePath(ExpandFileName(ParamStr(0))) + SFixtureDir;
  lCandidates[2] := IncludeTrailingPathDelimiter(GetCurrentDir) + 'tests' + PathDelim + SFixtureDir;
  for lIndex := Low(lCandidates) to High(lCandidates) do
    begin
    lDir := IncludeTrailingPathDelimiter(lCandidates[lIndex]);
    if FileExists(lDir + 'README.txt') then
      Exit(lDir);
    end;
  raise EDDTestError.Create('Cannot locate the datadict fixture directory');
end;


function DDFixtureName(aServerType: TSQLServerType): string;

begin
  case aServerType of
    ssFirebird: Result := 'firebird';
    ssPostgreSQL: Result := 'postgresql';
    ssSQLite: Result := 'sqlite';
    ssMySQL: Result := 'mysql';
    ssMSSQL: Result := 'mssql';
    ssOracle: Result := 'oracle';
  else
    Result := '';
  end;
end;


function DDFixtureFileName(aServerType: TSQLServerType; aDrop: Boolean): string;

var
  lName: string;

begin
  lName := DDFixtureName(aServerType);
  if lName = '' then
    raise EDDTestError.Create('No datadict fixture for this server type');
  Result := DDFixtureDir + 'fixture-' + lName;
  if aDrop then
    Result := Result + '-drop';
  Result := Result + '.sql';
end;


function DDAuditLogTable(aServerType: TSQLServerType): string;

begin
  if aServerType in [ssPostgreSQL, ssMySQL, ssMSSQL] then
    Result := 'dd_extra.dd_audit_log'
  else
    Result := 'dd_audit_log';
end;


function RunDDScriptFile(aConnection: TSQLConnection; aTransaction: TSQLTransaction; aServerType: TSQLServerType;
  const aFileName: string; aIgnoreErrors: Boolean): Integer;

var
  lScript: TDDFixtureScript;

begin
  lScript := TDDFixtureScript.Create(nil);
  try
    lScript.DataBase := aConnection;
    lScript.Transaction := aTransaction;
    lScript.IgnoreErrors := aIgnoreErrors;
    lScript.UseDollarString := (aServerType = ssPostgreSQL);
    lScript.Script.LoadFromFile(aFileName);
    if not aTransaction.Active then
      aTransaction.StartTransaction;
    try
      lScript.Execute;
    except
      if aTransaction.Active then
        aTransaction.Rollback;
      raise;
    end;
    if aTransaction.Active then
      aTransaction.Commit;
    Result := lScript.Errors.Count;
  finally
    lScript.Free;
  end;
end;


procedure DropDDFixture(aConnection: TSQLConnection; aTransaction: TSQLTransaction; aServerType: TSQLServerType);

begin
  RunDDScriptFile(aConnection, aTransaction, aServerType, DDFixtureFileName(aServerType, True), True);
end;


procedure LoadDDFixture(aConnection: TSQLConnection; aTransaction: TSQLTransaction; aServerType: TSQLServerType);

begin
  DropDDFixture(aConnection, aTransaction, aServerType);
  RunDDScriptFile(aConnection, aTransaction, aServerType, DDFixtureFileName(aServerType, False), False);
end;


{ TDDFixtureScript }

constructor TDDFixtureScript.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FErrors := TStringList.Create;
  AutoCommit := True;
  CommentsInSQL := False;
  UseSetTerm := True;
  OnException := @DoException;
end;


destructor TDDFixtureScript.Destroy;

begin
  FreeAndNil(FErrors);
  inherited Destroy;
end;


procedure TDDFixtureScript.ExecuteCommit(CommitRetaining: boolean);

begin
  inherited ExecuteCommit(False);
end;


procedure TDDFixtureScript.DoException(aSender: TObject; aStatement: TStrings; aException: Exception; var aContinue: Boolean);

begin
  aContinue := FIgnoreErrors;
  if not aContinue then
    aException.Message := aException.Message + LineEnding + 'Statement: ' + Trim(aStatement.Text)
  else
    begin
    FErrors.Add(Trim(aStatement.Text) + ': ' + aException.Message);
    if Transaction.Active then
      TSQLTransaction(Transaction).Rollback;
    TSQLTransaction(Transaction).StartTransaction;
    end;
end;


{ TDDDictionaryComparer }

const
  DefaultNameProperties: array[0..32] of string = (
    'TableName', 'FieldName', 'IndexName', 'KeyName', 'Fields', 'KeyFields', 'ReferencedFields',
    'ReferencesTable', 'DescFields', 'CaseInsFields', 'ConstraintName', 'PrimaryKeyConstraintName',
    'DomainName', 'SequenceName', 'SchemaName', 'ViewName', 'ColumnNames', 'ProcedureName', 'ParamName',
    'TriggerName', 'ExceptionName', 'RoleName', 'ObjectName', 'Grantee', 'TypeName', 'UpdateFields',
    'OwnedByTable', 'OwnedByField', 'Collation', 'CharacterSet', 'FieldNames', 'IndexMethod',
    'IncludedFields');
  DefaultSourceProperties: array[0..9] of string = (
    'Source', 'Body', 'Expression', 'WhereClause', 'ComputedExpression', 'CheckConstraint', 'WhenClause',
    'DBDefault', 'DefaultExpression', 'ReturnType');


// Collapse white space to single blanks and trim.
function NormalizeSpace(const aText: string): string;

var
  lIndex: Integer;
  lBlank: Boolean;

begin
  Result := '';
  lBlank := False;
  for lIndex := 1 to Length(aText) do
    if aText[lIndex] in [#9, #10, #13, ' '] then
      lBlank := True
    else
      begin
      if lBlank and (Result <> '') then
        Result := Result + ' ';
      lBlank := False;
      Result := Result + aText[lIndex];
      end;
end;


// Text form of a published property; False for properties that are not compared.
function PropertyText(aObject: TObject; aProp: PPropInfo; out aText: string): Boolean;

var
  lObject: TObject;

begin
  Result := True;
  aText := '';
  case aProp^.PropType^.Kind of
    tkClass:
      begin
      lObject := GetObjectProp(aObject, aProp);
      if lObject is TStrings then
        aText := TStrings(lObject).Text
      else
        Result := (lObject = nil);
      end;
    tkInteger, tkChar, tkWChar, tkEnumeration, tkSet, tkInt64, tkQWord, tkBool, tkFloat,
    tkSString, tkLString, tkAString, tkUString, tkWString, tkUChar:
      aText := VarToStr(GetPropValue(aObject, aProp^.Name, True));
  else
    Result := False;
  end;
end;


constructor TDDDictionaryComparer.Create;

var
  lName: string;

begin
  inherited Create;
  FDifferences := TStringList.Create;
  FIgnoreProperties := TStringList.Create;
  FIgnoreProperties.CaseSensitive := False;
  FNameProperties := TStringList.Create;
  FNameProperties.CaseSensitive := False;
  for lName in DefaultNameProperties do
    FNameProperties.Add(lName);
  FSourceProperties := TStringList.Create;
  FSourceProperties.CaseSensitive := False;
  for lName in DefaultSourceProperties do
    FSourceProperties.Add(lName);
  FCompareViewFields := True;
end;


destructor TDDDictionaryComparer.Destroy;

begin
  FreeAndNil(FSourceProperties);
  FreeAndNil(FNameProperties);
  FreeAndNil(FIgnoreProperties);
  FreeAndNil(FDifferences);
  inherited Destroy;
end;


procedure TDDDictionaryComparer.AddImportIgnores(aServerType: TSQLServerType);

const
  ImportIgnores: array[0..15] of string = (
    'DBTypeName', 'SourceDialect', 'TFPDataDictionary.DataDictionaryName', 'TFPDataDictionary.SourceVersion',
    'TDDFieldDef.AlignMent', 'TDDFieldDef.CustomConstraint', 'TDDFieldDef.ConstraintErrorMessage',
    'TDDFieldDef.DisplayLabel', 'TDDFieldDef.DisplayWidth', 'TDDFieldDef.ReadOnly', 'TDDFieldDef.Visible',
    'TDDFieldDef.Hint', 'TDDFieldDef.ProviderFlags', 'TDDFieldDef.DefaultExpression', 'TDDIndexDef.Source',
    'TDDSequenceDef.CurrentValue');

var
  lName: string;

begin
  for lName in ImportIgnores do
    FIgnoreProperties.Add(lName);
  if not (aServerType in [ssFirebird, ssInterbase, ssUnknown]) then
    begin
    FIgnoreProperties.Add('TDDProcedureDef.Body');
    FIgnoreProperties.Add('TDDTriggerDef.Body');
    end;
  FNormalizeSource := True;
  FIgnoreConstraintIndexes := True;
  FIgnoreOwnedSequences := True;
  FCompareViewFields := False;
end;


function TDDDictionaryComparer.SameKey(const aKey1, aKey2: string): Boolean;

begin
  if FNamesCaseSensitive then
    Result := (aKey1 = aKey2)
  else
    Result := SameText(aKey1, aKey2);
end;


function TDDDictionaryComparer.ItemKey(aItem: TCollectionItem): string;

begin
  if aItem is TDDTriggerDef then
    Result := TDDTriggerDef(aItem).TableName + '.' + TDDTriggerDef(aItem).TriggerName
  else if aItem is TDDGrantDef then
    with TDDGrantDef(aItem) do
      Result := GetEnumName(TypeInfo(TObjectType), Ord(ObjectType)) + ':' + ObjectName + ':' + Grantee
  else if aItem is TDDObjectDef then
    Result := TDDObjectDef(aItem).ObjectName
  else if aItem is TDDTableDef then
    Result := TDDTableDef(aItem).TableName
  else if aItem is TDDFieldDef then
    Result := TDDFieldDef(aItem).FieldName
  else if aItem is TDDIndexDef then
    Result := TDDIndexDef(aItem).IndexName
  else if aItem is TDDForeignKeyDef then
    Result := TDDForeignKeyDef(aItem).KeyName
  else if aItem is TDDSequenceDef then
    Result := TDDSequenceDef(aItem).SequenceName
  else if aItem is TDDDomainDef then
    Result := TDDDomainDef(aItem).DomainName
  else
    Result := IntToStr(aItem.Index);
end;


function TDDDictionaryComparer.IsIgnoredProperty(aObject: TObject; const aPropName: string): Boolean;

begin
  Result := (FIgnoreProperties.IndexOf(aPropName) >= 0)
    or (FIgnoreProperties.IndexOf(aObject.ClassName + '.' + aPropName) >= 0);
end;


function TDDDictionaryComparer.IgnoreItem(const aPath: string; aItem: TCollectionItem; aMissing: Boolean): Boolean;

begin
  Result := FIgnoreProperties.IndexOf(aItem.ClassName) >= 0;
  if not (Result or aMissing) then
    begin
    if FIgnoreConstraintIndexes and (aItem is TDDIndexDef) then
      Result := TDDIndexDef(aItem).ConstraintName <> '';
    if FIgnoreOwnedSequences and (aItem is TDDSequenceDef) then
      Result := TDDSequenceDef(aItem).OwnedByTable <> '';
    end;
  if Assigned(FOnIgnoreItem) then
    FOnIgnoreItem(Self, aPath, aItem, aMissing, Result);
end;


function TDDDictionaryComparer.ValuesEqual(const aPath, aPropName: string; aExpected, aActual: TObject;
  const aExpectedValue, aActualValue: string): Boolean;

begin
  if (not FNamesCaseSensitive) and (FNameProperties.IndexOf(aPropName) >= 0) then
    Result := SameText(aExpectedValue, aActualValue)
  else if FNormalizeSource and (FSourceProperties.IndexOf(aPropName) >= 0) then
    Result := SameText(NormalizeSpace(aExpectedValue), NormalizeSpace(aActualValue))
  else
    Result := (aExpectedValue = aActualValue);
  if Assigned(FOnCompareValue) then
    FOnCompareValue(Self, aPath, aPropName, aExpected, aActual, aExpectedValue, aActualValue, Result);
end;


procedure TDDDictionaryComparer.AddDifference(const aPath, aText: string);

begin
  FDifferences.Add(aPath + ': ' + aText);
end;


procedure TDDDictionaryComparer.CompareProperties(const aPath: string; aExpected, aActual: TObject);

var
  lList: PPropList;
  lCount, lIndex: Integer;
  lProp: PPropInfo;
  lExpected, lActual: string;

begin
  lCount := GetPropList(aExpected, lList);
  try
    for lIndex := 0 to lCount - 1 do
      begin
      lProp := lList^[lIndex];
      if IsIgnoredProperty(aExpected, lProp^.Name) then
        Continue;
      if not PropertyText(aExpected, lProp, lExpected) then
        Continue;
      PropertyText(aActual, lProp, lActual);
      if not ValuesEqual(aPath, lProp^.Name, aExpected, aActual, lExpected, lActual) then
        AddDifference(aPath + '.' + lProp^.Name,
          Format('expected "%s", actual "%s"', [TrimRight(lExpected), TrimRight(lActual)]));
      end;
  finally
    if lCount > 0 then
      FreeMem(lList);
  end;
end;


procedure TDDDictionaryComparer.CompareCollections(const aPath: string; aExpected, aActual: TCollection);

var
  lMatched: array of Boolean;
  lIndex, lFound: Integer;
  lKey, lPath: string;

begin
  lMatched := nil;
  SetLength(lMatched, aActual.Count);
  for lIndex := 0 to aExpected.Count - 1 do
    begin
    lKey := ItemKey(aExpected.Items[lIndex]);
    lPath := aPath + '[' + lKey + ']';
    lFound := 0;
    while (lFound < aActual.Count)
      and (lMatched[lFound] or not SameKey(lKey, ItemKey(aActual.Items[lFound]))) do
      Inc(lFound);
    if lFound < aActual.Count then
      begin
      lMatched[lFound] := True;
      if not IgnoreItem(lPath, aExpected.Items[lIndex], False) then
        CompareItems(lPath, aExpected.Items[lIndex], aActual.Items[lFound]);
      end
    else if not IgnoreItem(lPath, aExpected.Items[lIndex], True) then
      AddDifference(lPath, 'missing');
    end;
  for lIndex := 0 to aActual.Count - 1 do
    if not lMatched[lIndex] then
      begin
      lPath := aPath + '[' + ItemKey(aActual.Items[lIndex]) + ']';
      if not IgnoreItem(lPath, aActual.Items[lIndex], False) then
        AddDifference(lPath, 'surplus');
      end;
end;


procedure TDDDictionaryComparer.CompareItems(const aPath: string; aExpected, aActual: TCollectionItem);

var
  lExpectedTable, lActualTable: TDDTableDef;

begin
  CompareProperties(aPath, aExpected, aActual);
  if aExpected is TDDTableDef then
    begin
    lExpectedTable := TDDTableDef(aExpected);
    lActualTable := TDDTableDef(aActual);
    CompareCollections(aPath + '.Fields', lExpectedTable.Fields, lActualTable.Fields);
    CompareCollections(aPath + '.Indexes', lExpectedTable.Indexes, lActualTable.Indexes);
    CompareCollections(aPath + '.ForeignKeys', lExpectedTable.ForeignKeys, lActualTable.ForeignKeys);
    CompareCollections(aPath + '.CheckConstraints', lExpectedTable.CheckConstraints, lActualTable.CheckConstraints);
    CompareCollections(aPath + '.UniqueConstraints', lExpectedTable.UniqueConstraints, lActualTable.UniqueConstraints);
    end
  else if (aExpected is TDDViewDef) and FCompareViewFields then
    CompareCollections(aPath + '.Fields', TDDViewDef(aExpected).Fields, TDDViewDef(aActual).Fields)
  else if aExpected is TDDProcedureDef then
    CompareCollections(aPath + '.Params', TDDProcedureDef(aExpected).Params, TDDProcedureDef(aActual).Params)
  else if aExpected is TDDUserTypeDef then
    CompareCollections(aPath + '.Fields', TDDUserTypeDef(aExpected).Fields, TDDUserTypeDef(aActual).Fields);
end;


function TDDDictionaryComparer.Compare(aExpected, aActual: TFPDataDictionary): Boolean;

begin
  FDifferences.Clear;
  CompareProperties('Dictionary', aExpected, aActual);
  CompareCollections('Schemas', aExpected.Schemas, aActual.Schemas);
  CompareCollections('Domains', aExpected.Domains, aActual.Domains);
  CompareCollections('UserTypes', aExpected.UserTypes, aActual.UserTypes);
  CompareCollections('Sequences', aExpected.Sequences, aActual.Sequences);
  CompareCollections('Exceptions', aExpected.Exceptions, aActual.Exceptions);
  CompareCollections('Tables', aExpected.Tables, aActual.Tables);
  CompareCollections('Views', aExpected.Views, aActual.Views);
  CompareCollections('Procedures', aExpected.Procedures, aActual.Procedures);
  CompareCollections('Triggers', aExpected.Triggers, aActual.Triggers);
  CompareCollections('Roles', aExpected.Roles, aActual.Roles);
  CompareCollections('Grants', aExpected.Grants, aActual.Grants);
  Result := FDifferences.Count = 0;
end;


procedure AssertDictionariesEqual(const aMsg: string; aExpected, aActual: TFPDataDictionary;
  aComparer: TDDDictionaryComparer);

var
  lComparer: TDDDictionaryComparer;

begin
  lComparer := aComparer;
  if lComparer = nil then
    lComparer := TDDDictionaryComparer.Create;
  try
    if not lComparer.Compare(aExpected, aActual) then
      TAssert.Fail(aMsg + ': dictionaries differ:' + LineEnding + lComparer.Differences.Text);
  finally
    if aComparer = nil then
      lComparer.Free;
  end;
end;


{ Reference dictionary }

function DDFixtureFeatures(aServerType: TSQLServerType): TDDFixtureFeatures;

const
  AllFeatures = [Low(TDDFixtureFeature)..High(TDDFixtureFeature)] - [ffRowIdPrimaryKeys];

begin
  case aServerType of
    ssFirebird, ssInterbase:
      Result := AllFeatures - [ffSchemas, ffUserTypes, ffSequenceOptions, ffPartialIndexes, ffIndexMethods];
    ssPostgreSQL:
      Result := AllFeatures - [ffExceptions, ffCharacterSets];
    ssSQLite:
      Result := [ffExpressionIndexes, ffPartialIndexes, ffBeforeTriggers, ffTimeType, ffOnUpdateActions,
        ffRowIdPrimaryKeys];
    ssMySQL:
      Result := [ffSchemas, ffRoutines, ffRoles, ffComments, ffExpressionIndexes, ffBeforeTriggers, ffTimeType,
        ffOnUpdateActions, ffCharacterSets];
    ssMSSQL:
      Result := [ffSchemas, ffDomains, ffSequences, ffSequenceOptions, ffRoutines, ffRoles, ffComments,
        ffViewComments, ffPartialIndexes, ffMultiEventTriggers, ffTimeType, ffOnUpdateActions];
    ssOracle:
      Result := [ffSequences, ffSequenceOptions, ffRoutines, ffRoles, ffComments, ffViewComments,
        ffExpressionIndexes, ffMultiEventTriggers, ffBeforeTriggers];
  else
    Result := AllFeatures;
  end;
end;


// Add a field with its portable type.
function AddRefField(aTable: TDDTableDef; const aName: string; aType: TFieldType; aSize: Integer = 0;
  aPrecision: Integer = 0; aRequired: Boolean = False): TDDFieldDef;

begin
  Result := aTable.AddField(aName);
  Result.FieldType := aType;
  Result.Size := aSize;
  Result.Precision := aPrecision;
  Result.Required := aRequired;
end;


// Add an index on semicolon-separated fields.
function AddRefIndex(aTable: TDDTableDef; const aName, aFields: string; aOptions: TIndexOptions): TDDIndexDef;

begin
  Result := aTable.Indexes.AddIndex(aName);
  Result.Fields := aFields;
  Result.Options := aOptions;
end;


// Add the primary key as index and constraint name, unless the server keeps it in the row id.
procedure AddRefPrimaryKey(aTable: TDDTableDef; const aName, aFields: string; aRowId: Boolean);

var
  lIndex: TDDIndexDef;

begin
  if aRowId then
    Exit;
  lIndex := AddRefIndex(aTable, aName, aFields, [ixPrimary, ixUnique]);
  lIndex.ConstraintName := aName;
  aTable.PrimaryKeyConstraintName := aName;
end;


// Add a foreign key with its referential actions.
procedure AddRefForeignKey(aTable: TDDTableDef; const aName, aFields, aTableName, aRefFields: string;
  aOnDelete, aOnUpdate: TDDForeignKeyAction);

begin
  with aTable.ForeignKeys.AddForeignKey(aName) do
    begin
    KeyFields := aFields;
    ReferencesTable := aTableName;
    ReferencedFields := aRefFields;
    OnDelete := aOnDelete;
    OnUpdate := aOnUpdate;
    end;
end;


// Add a named check constraint.
procedure AddRefCheck(aTable: TDDTableDef; const aName, aExpression: string);

begin
  aTable.CheckConstraints.AddCheckConstraint(aName).Expression := aExpression;
end;


// Add a procedure parameter.
procedure AddRefParam(aProc: TDDProcedureDef; const aName: string; aType: TFieldType; aSize: Integer = 0);

begin
  with aProc.Params.AddParam(aName) do
    begin
    FieldType := aType;
    Size := aSize;
    end;
end;


// Join lines with line endings.
function RefLines(const aLines: array of string): string;

var
  lIndex: Integer;

begin
  Result := '';
  for lIndex := Low(aLines) to High(aLines) do
    begin
    if lIndex > Low(aLines) then
      Result := Result + LineEnding;
    Result := Result + aLines[lIndex];
    end;
end;


procedure BuildDDReference(aDD: TFPDataDictionary; aServerType: TSQLServerType);

var
  lST: TSQLServerType;
  lF: TDDFixtureFeatures;
  lRowId, lFBText: Boolean;
  lTable: TDDTableDef;
  lField: TDDFieldDef;
  lIndex: TDDIndexDef;
  lProc: TDDProcedureDef;
  lTrigger: TDDTriggerDef;
  lSeq: TDDSequenceDef;
  lCurrentTimestamp, lParamPrefix: string;
  lOnUpdate: TDDForeignKeyAction;
  lProcIndex, lParamIndex: Integer;
  lIndexNo: Integer;

  // Use aDomain on servers with domains, otherwise give the field aDefault.
  procedure SetDomainOrDefault(aField: TDDFieldDef; const aDomain, aDefault: string);

  begin
    if ffDomains in lF then
      begin
      aField.DomainName := aDomain;
      if lST = ssMSSQL then
        aField.DBDefault := aDefault;
      end
    else
      aField.DBDefault := aDefault;
  end;

begin
  lST := aServerType;
  if lST = ssInterbase then
    lST := ssFirebird;
  lF := DDFixtureFeatures(lST);
  lRowId := ffRowIdPrimaryKeys in lF;
  lFBText := lST in [ssFirebird, ssUnknown];
  if lST = ssMSSQL then
    lCurrentTimestamp := 'SYSDATETIME()'
  else
    lCurrentTimestamp := 'CURRENT_TIMESTAMP';
  if ffOnUpdateActions in lF then
    lOnUpdate := faCascade
  else
    lOnUpdate := faNoAction;
  aDD.Clear;
  aDD.DataDictionaryName := 'dd_fixture';

  if ffSchemas in lF then
    aDD.Schemas.AddSchema('dd_extra');

  if ffDomains in lF then
    begin
    with aDD.Domains.AddDomain('dd_d_code') do
      begin
      FieldType := ftString;
      Size := 10;
      Required := True;
      if ffDomainChecks in lF then
        CheckConstraint := 'VALUE = UPPER(VALUE)';
      if lFBText then
        CharacterSet := 'UTF8';
      end;
    with aDD.Domains.AddDomain('dd_d_amount') do
      begin
      FieldType := ftBCD;
      Size := 2;
      Precision := 15;
      if ffDomainChecks in lF then
        begin
        DefaultExpression := '0';
        CheckConstraint := 'VALUE >= 0';
        end;
      end;
    with aDD.Domains.AddDomain('dd_d_flag') do
      begin
      FieldType := ftSmallint;
      Required := True;
      if ffDomainChecks in lF then
        begin
        DefaultExpression := '0';
        CheckConstraint := 'VALUE IN (0, 1)';
        end;
      end;
    end;

  if ffUserTypes in lF then
    with aDD.UserTypes.AddUserType('dd_t_status') do
      begin
      Kind := utEnum;
      Values.Add('new');
      Values.Add('paid');
      Values.Add('shipped');
      Values.Add('cancelled');
      end;

  if ffSequences in lF then
    begin
    lSeq := aDD.Sequences.AddSequence('dd_seq_invoice');
    lSeq.StartValue := 1000;
    lSeq.Increment := 10;
    lSeq := aDD.Sequences.AddSequence('dd_seq_ticket');
    lSeq.StartValue := 1;
    lSeq.Increment := 1;
    if ffSequenceOptions in lF then
      begin
      if not (lST in [ssPostgreSQL, ssOracle]) then
        lSeq.MinValue := 1;
      lSeq.MaxValue := 999999;
      lSeq.Cycle := True;
      lSeq.CacheSize := 5;
      end;
    if lST in [ssPostgreSQL, ssMSSQL] then
      lSeq.DataType := ftInteger;
    end;

  if ffExceptions in lF then
    aDD.Exceptions.AddException('dd_e_negative_stock').Message := 'Stock cannot become negative';

  // dd_audit_log
  lTable := aDD.Tables.AddTable('dd_audit_log');
  if ffSchemas in lF then
    lTable.SchemaName := 'dd_extra';
  if lRowId then
    lField := AddRefField(lTable, 'id', ftInteger, 0, 0, True)
  else
    lField := AddRefField(lTable, 'id', ftLargeint, 0, 0, True);
  case lST of
    ssSQLite:
      lField.IdentityKind := ikByDefault;
    ssMySQL:
      begin
      lField.IdentityKind := ikByDefault;
      lField.IdentityStart := 1000;
      lField.IdentityIncrement := 1;
      end;
  else
    lField.IdentityKind := ikAlways;
    lField.IdentityStart := 1000;
    lField.IdentityIncrement := 5;
  end;
  AddRefField(lTable, 'table_name', ftString, 63, 0, True);
  AddRefField(lTable, 'operation', ftFixedChar, 1, 0, True);
  AddRefField(lTable, 'logged_at', ftDateTime, 0, 0, True).DBDefault := lCurrentTimestamp;
  AddRefPrimaryKey(lTable, 'pk_dd_audit_log', 'id', lRowId);
  if lST = ssMSSQL then
    AddRefCheck(lTable, 'ck_dd_audit_log_operation', 'operation = ''D'' OR operation = ''U'' OR operation = ''I''')
  else
    AddRefCheck(lTable, 'ck_dd_audit_log_operation', 'operation IN (''I'', ''U'', ''D'')');

  // dd_customer
  lTable := aDD.Tables.AddTable('dd_customer');
  if ffComments in lF then
    lTable.Comment := 'Customers';
  lField := AddRefField(lTable, 'id', ftInteger, 0, 0, True);
  case lST of
    ssMSSQL:
      lField.IdentityKind := ikAlways;
    ssSQLite:
      lField.IdentityKind := ikByDefault;
  else
    lField.IdentityKind := ikByDefault;
  end;
  if lST <> ssSQLite then
    begin
    lField.IdentityStart := 1;
    lField.IdentityIncrement := 1;
    end;
  lField := AddRefField(lTable, 'code', ftString, 10, 0, not (ffDomains in lF));
  if ffDomains in lF then
    lField.DomainName := 'dd_d_code';
  if lST = ssMSSQL then
    lField := AddRefField(lTable, 'name', ftWideString, 100, 0, True)
  else
    lField := AddRefField(lTable, 'name', ftString, 100, 0, True);
  case lST of
    ssPostgreSQL: lField.Collation := 'C';
    ssSQLite: lField.Collation := 'NOCASE';
    ssMySQL:
      begin
      lField.Collation := 'utf8mb4_bin';
      lField.CharacterSet := 'utf8mb4';
      end;
    ssMSSQL: lField.Collation := 'Latin1_General_CS_AS';
    ssOracle: ;
  else
    lField.Collation := 'UNICODE_CI';
    lField.CharacterSet := 'UTF8';
  end;
  if ffComments in lF then
    lField.Comment := 'Customer display name';
  AddRefField(lTable, 'email', ftString, 200);
  lField := AddRefField(lTable, 'credit_limit', ftBCD, 2, 15);
  SetDomainOrDefault(lField, 'dd_d_amount', '0');
  lField := AddRefField(lTable, 'is_active', ftBoolean, 0, 0, True);
  if lST = ssMSSQL then
    lField.DBDefault := '1'
  else
    lField.DBDefault := 'TRUE';
  lField := AddRefField(lTable, 'is_vip', ftSmallint, 0, 0, not (ffDomains in lF));
  SetDomainOrDefault(lField, 'dd_d_flag', '0');
  AddRefField(lTable, 'created_at', ftDateTime, 0, 0, True).DBDefault := lCurrentTimestamp;
  AddRefField(lTable, 'updated_at', ftDateTime);
  if lST = ssMSSQL then
    AddRefField(lTable, 'notes', ftWideMemo)
  else
    begin
    lField := AddRefField(lTable, 'notes', ftMemo);
    if lFBText then
      lField.CharacterSet := 'UTF8';
    end;
  AddRefPrimaryKey(lTable, 'pk_dd_customer', 'id', lRowId);
  lTable.UniqueConstraints.AddUniqueConstraint('uq_dd_customer_code').Fields := 'code';
  if not (ffDomainChecks in lF) then
    begin
    AddRefCheck(lTable, 'ck_dd_customer_code', 'code = UPPER(code)');
    AddRefCheck(lTable, 'ck_dd_customer_credit_limit', 'credit_limit >= 0');
    if lST = ssMSSQL then
      AddRefCheck(lTable, 'ck_dd_customer_is_vip', 'is_vip = 1 OR is_vip = 0')
    else
      AddRefCheck(lTable, 'ck_dd_customer_is_vip', 'is_vip IN (0, 1)');
    end;
  AddRefIndex(lTable, 'ix_dd_customer_name', 'name', []);
  if ffExpressionIndexes in lF then
    AddRefIndex(lTable, 'ix_dd_customer_email_lower', '', [ixExpression]).Expression := 'LOWER(email)';

  // dd_product
  lTable := aDD.Tables.AddTable('dd_product');
  AddRefField(lTable, 'product_code', ftFixedChar, 8, 0, True);
  AddRefField(lTable, 'description', ftString, 200, 0, True);
  lField := AddRefField(lTable, 'legacy_code', ftFixedChar, 4);
  case lST of
    ssMySQL: lField.CharacterSet := 'latin1';
    ssMSSQL: lField.Collation := 'Latin1_General_CI_AS';
  else
    if ffCharacterSets in lF then
      lField.CharacterSet := 'ISO8859_1';
  end;
  AddRefField(lTable, 'price', ftBCD, 4, 12, True);
  if lST = ssFirebird then
    lField := AddRefField(lTable, 'price_incl', ftFMTBcd, 6, 38)
  else if lST = ssMSSQL then
    lField := AddRefField(lTable, 'price_incl', ftBCD, 6, 16)
  else
    lField := AddRefField(lTable, 'price_incl', ftBCD, 4, 16);
  lField.ComputedExpression := 'price * 1.21';
  lField.ComputedStored := lST in [ssPostgreSQL, ssMSSQL];
  AddRefField(lTable, 'weight', ftFloat);
  AddRefField(lTable, 'weight_ratio', db.ftSingle);
  AddRefField(lTable, 'qty_small', ftSmallint);
  AddRefField(lTable, 'stock', ftInteger, 0, 0, True).DBDefault := '0';
  AddRefField(lTable, 'total_sold', ftLargeint).DBDefault := '0';
  AddRefField(lTable, 'available_from', ftDate);
  if ffTimeType in lF then
    AddRefField(lTable, 'available_time', ftTime);
  AddRefField(lTable, 'photo', ftBlob);
  AddRefPrimaryKey(lTable, 'pk_dd_product', 'product_code', False);
  AddRefCheck(lTable, 'ck_dd_product_price', 'price >= 0');
  if lST = ssMySQL then
    lTable.UniqueConstraints.AddUniqueConstraint('ux_dd_product_description').Fields := 'description'
  else
    AddRefIndex(lTable, 'ux_dd_product_description', 'description', [ixUnique]);
  if ffIndexMethods in lF then
    AddRefIndex(lTable, 'ix_dd_product_legacy_hash', 'legacy_code', []).IndexMethod := 'hash';

  // dd_order
  lTable := aDD.Tables.AddTable('dd_order');
  AddRefField(lTable, 'order_year', ftSmallint, 0, 0, True);
  AddRefField(lTable, 'order_no', ftInteger, 0, 0, True);
  AddRefField(lTable, 'customer_id', ftInteger, 0, 0, True);
  lField := AddRefField(lTable, 'order_date', ftDate, 0, 0, True);
  case lST of
    ssMSSQL: lField.DBDefault := 'CONVERT(date, GETDATE())';
    ssOracle: lField.DBDefault := 'TRUNC(SYSDATE)';
  else
    lField.DBDefault := 'CURRENT_DATE';
  end;
  if ffUserTypes in lF then
    begin
    lField := AddRefField(lTable, 'status', ftString, 0, 0, True);
    lField.DBTypeName := 'dd_t_status';
    end
  else if lST = ssMySQL then
    begin
    lField := AddRefField(lTable, 'status', ftString, 9, 0, True);
    lField.DBTypeName := 'enum(''new'',''paid'',''shipped'',''cancelled'')';
    end
  else
    lField := AddRefField(lTable, 'status', ftString, 10, 0, True);
  lField.DBDefault := '''new''';
  AddRefField(lTable, 'invoice_no', ftLargeint);
  lField := AddRefField(lTable, 'total', ftBCD, 2, 15);
  SetDomainOrDefault(lField, 'dd_d_amount', '0');
  AddRefPrimaryKey(lTable, 'pk_dd_order', 'order_year;order_no', False);
  AddRefForeignKey(lTable, 'fk_dd_order_customer', 'customer_id', 'dd_customer', 'id', faNoAction, lOnUpdate);
  if lST = ssMSSQL then
    AddRefCheck(lTable, 'ck_dd_order_status',
      'status = ''cancelled'' OR status = ''shipped'' OR status = ''paid'' OR status = ''new''')
  else if not ((ffUserTypes in lF) or (lST = ssMySQL)) then
    AddRefCheck(lTable, 'ck_dd_order_status', 'status IN (''new'', ''paid'', ''shipped'', ''cancelled'')');
  if not (ffDomainChecks in lF) then
    AddRefCheck(lTable, 'ck_dd_order_total', 'total >= 0');
  lIndex := AddRefIndex(lTable, 'ix_dd_order_date_desc', 'order_date', [ixDescending]);
  lIndex.DescFields := 'order_date';
  AddRefIndex(lTable, 'ix_dd_order_customer_date', 'customer_id;order_date', []);
  if ffPartialIndexes in lF then
    AddRefIndex(lTable, 'ix_dd_order_open', 'customer_id', []).WhereClause := 'status <> ''cancelled''';

  // dd_order_line
  lTable := aDD.Tables.AddTable('dd_order_line');
  AddRefField(lTable, 'order_year', ftSmallint, 0, 0, True);
  AddRefField(lTable, 'order_no', ftInteger, 0, 0, True);
  AddRefField(lTable, 'line_no', ftSmallint, 0, 0, True);
  AddRefField(lTable, 'product_code', ftFixedChar, 8);
  AddRefField(lTable, 'quantity', ftInteger, 0, 0, True);
  AddRefField(lTable, 'unit_price', ftBCD, 4, 12, True);
  AddRefField(lTable, 'discount', ftBCD, 2, 5, True).DBDefault := '0';
  AddRefPrimaryKey(lTable, 'pk_dd_order_line', 'order_year;order_no;line_no', False);
  AddRefForeignKey(lTable, 'fk_dd_order_line_order', 'order_year;order_no', 'dd_order', 'order_year;order_no',
    faCascade, lOnUpdate);
  AddRefForeignKey(lTable, 'fk_dd_order_line_product', 'product_code', 'dd_product', 'product_code',
    faSetNull, lOnUpdate);
  AddRefCheck(lTable, 'ck_dd_order_line_quantity', 'quantity > 0');
  AddRefCheck(lTable, 'ck_dd_order_line_discount', 'discount >= 0 AND discount <= 100');

  // Views
  with aDD.Views.AddView('dd_v_order_total') do
    begin
    ColumnNames := 'order_year;order_no;customer_id;line_total';
    Source := RefLines([
      'SELECT o.order_year, o.order_no, o.customer_id, SUM(l.quantity * l.unit_price)',
      'FROM dd_order o',
      'JOIN dd_order_line l ON l.order_year = o.order_year AND l.order_no = o.order_no',
      'GROUP BY o.order_year, o.order_no, o.customer_id']);
    end;
  with aDD.Views.AddView('dd_v_customer_total') do
    begin
    ColumnNames := 'id;code;name;total';
    Source := RefLines([
      'SELECT c.id, c.code, c.name, SUM(t.line_total)',
      'FROM dd_customer c',
      'JOIN dd_v_order_total t ON t.customer_id = c.id',
      'GROUP BY c.id, c.code, c.name']);
    if ffViewComments in lF then
      Comment := 'Order totals per customer';
    end;

  // Routines
  if ffRoutines in lF then
    begin
    if lST = ssMSSQL then
      lParamPrefix := '@'
    else
      lParamPrefix := '';
    lProc := aDD.Procedures.AddProcedure('dd_p_add_line');
    lProc.Kind := pkProcedure;
    AddRefParam(lProc, lParamPrefix + 'a_order_year', ftSmallint);
    AddRefParam(lProc, lParamPrefix + 'a_order_no', ftInteger);
    if lST = ssPostgreSQL then
      AddRefParam(lProc, 'a_product_code', ftFixedChar)
    else
      AddRefParam(lProc, lParamPrefix + 'a_product_code', ftFixedChar, 8);
    AddRefParam(lProc, lParamPrefix + 'a_quantity', ftInteger);
    if lST = ssPostgreSQL then
      lProc.Language := 'plpgsql';
    if lFBText then
      lProc.Body := RefLines([
        'DECLARE VARIABLE v_line_no SMALLINT;',
        'BEGIN',
        '  SELECT COALESCE(MAX(line_no), 0) + 1 FROM dd_order_line',
        '    WHERE order_year = :a_order_year AND order_no = :a_order_no',
        '    INTO :v_line_no;',
        '  INSERT INTO dd_order_line (order_year, order_no, line_no, product_code, quantity, unit_price)',
        '    SELECT :a_order_year, :a_order_no, :v_line_no, product_code, :a_quantity, price',
        '    FROM dd_product WHERE product_code = :a_product_code;',
        'END']);
    lProc := aDD.Procedures.AddProcedure('dd_f_order_total');
    lProc.Kind := pkFunction;
    lProc.ReturnFieldType := ftBCD;
    if lST in [ssFirebird, ssMSSQL] then
      lProc.ReturnType := 'NUMERIC(15,2)'
    else if lST = ssMySQL then
      lProc.ReturnType := 'decimal(15,2)';
    AddRefParam(lProc, lParamPrefix + 'a_order_year', ftSmallint);
    AddRefParam(lProc, lParamPrefix + 'a_order_no', ftInteger);
    if lST = ssPostgreSQL then
      begin
      lProc.Language := 'sql';
      lProc.ReturnType := 'numeric';
      lProc.Volatility := volStable;
      end;
    if lST = ssMySQL then
      lProc.DataAccess := dacReadsSQLData;
    if lFBText then
      lProc.Body := RefLines([
        'BEGIN',
        '  RETURN (SELECT COALESCE(SUM(quantity * unit_price), 0) FROM dd_order_line',
        '          WHERE order_year = :a_order_year AND order_no = :a_order_no);',
        'END']);
    if lST = ssPostgreSQL then
      begin
      lProc := aDD.Procedures.AddProcedure('dd_tf_order_line_audit');
      lProc.Kind := pkFunction;
      lProc.ReturnType := 'trigger';
      lProc.Language := 'plpgsql';
      lProc := aDD.Procedures.AddProcedure('dd_tf_product_stock');
      lProc.Kind := pkFunction;
      lProc.ReturnType := 'trigger';
      lProc.Language := 'plpgsql';
      end;
    if lST = ssOracle then
      for lProcIndex := 0 to aDD.Procedures.Count - 1 do
        begin
        lProc := aDD.Procedures[lProcIndex];
        for lParamIndex := 0 to lProc.Params.Count - 1 do
          with lProc.Params[lParamIndex] do
            begin
            if FieldType <> ftFixedChar then
              FieldType := ftFMTBcd;
            Size := 0;
            end;
        if lProc.Kind = pkFunction then
          begin
          lProc.ReturnFieldType := ftFMTBcd;
          lProc.ReturnType := 'NUMBER';
          end;
        end;
    end;

  // Triggers
  lTrigger := aDD.Triggers.AddTrigger('dd_tr_order_line_audit', 'dd_order_line');
  lTrigger.Timing := trAfter;
  if ffMultiEventTriggers in lF then
    lTrigger.Events := [teInsert, teUpdate, teDelete]
  else
    lTrigger.Events := [teInsert];
  lTrigger.ForEachRow := lST <> ssMSSQL;
  if lFBText then
    begin
    lTrigger.Position := 10;
    lTrigger.Body := RefLines([
      'BEGIN',
      '  INSERT INTO dd_audit_log (table_name, operation)',
      '    VALUES (''dd_order_line'', CASE WHEN INSERTING THEN ''I'' WHEN UPDATING THEN ''U'' ELSE ''D'' END);',
      'END']);
    end;
  lTrigger := aDD.Triggers.AddTrigger('dd_tr_product_stock', 'dd_product');
  if ffBeforeTriggers in lF then
    lTrigger.Timing := trBefore
  else
    lTrigger.Timing := trAfter;
  lTrigger.Events := [teUpdate];
  lTrigger.ForEachRow := lST <> ssMSSQL;
  case lST of
    ssOracle:
      lTrigger.WhenClause := 'NEW.stock < 0';
    ssSQLite:
      begin
      lTrigger.WhenClause := 'NEW.stock < 0';
      lTrigger.UpdateFields := 'stock';
      end;
    ssMySQL:
      begin
      lTrigger.Position := 1;
      aDD.Triggers.FindTrigger('dd_tr_order_line_audit', 'dd_order_line').Position := 1;
      end;
  end;
  if lFBText then
    lTrigger.Body := RefLines([
      'BEGIN',
      '  IF (NEW.stock < 0) THEN',
      '    EXCEPTION dd_e_negative_stock;',
      'END']);

  // Roles and grants
  if ffRoles in lF then
    begin
    aDD.Roles.AddRole('dd_r_reader');
    aDD.Grants.AddGrant(otTable, 'dd_customer', 'dd_r_reader').Privileges := [gpSelect];
    aDD.Grants.AddGrant(otViewDef, 'dd_v_customer_total', 'dd_r_reader').Privileges := [gpSelect];
    aDD.Grants.AddGrant(otProcedureDef, 'dd_p_add_line', 'dd_r_reader').Privileges := [gpExecute];
    if lST = ssPostgreSQL then
      aDD.Grants.AddGrant(otSchemaDef, 'dd_extra', 'dd_r_reader').Privileges := [gpUsage];
    end;

  // MySQL names every primary key PRIMARY
  if lST = ssMySQL then
    for lIndexNo := 0 to aDD.Tables.Count - 1 do
      begin
      lTable := aDD.Tables[lIndexNo];
      lIndex := lTable.PrimaryIndexDef;
      if Assigned(lIndex) then
        begin
        lIndex.IndexName := 'PRIMARY';
        lIndex.ConstraintName := 'PRIMARY';
        lTable.PrimaryKeyConstraintName := 'PRIMARY';
        end;
      end;
end;


{ TDDScratchDatabase }

constructor TDDScratchDatabase.Create(aTemplate: TSQLConnection; aServerType: TSQLServerType; const aScratchName: string);

begin
  inherited Create;
  FTemplate := aTemplate;
  FServerType := aServerType;
  FScratchName := aScratchName;
  if FServerType in [ssFirebird, ssInterbase, ssSQLite] then
    FScratchName := ExtractFilePath(FTemplate.DatabaseName) + FScratchName
      + ExtractFileExt(FTemplate.DatabaseName);
end;


destructor TDDScratchDatabase.Destroy;

begin
  if FCreated then
    DropScratch;
  FreeAndNil(FConnection);
  FreeAndNil(FTransaction);
  inherited Destroy;
end;


function TDDScratchDatabase.NewConnection: TSQLConnection;

begin
  Result := TSQLConnectionClass(FTemplate.ClassType).Create(nil);
  Result.HostName := FTemplate.HostName;
  Result.UserName := FTemplate.UserName;
  Result.Password := FTemplate.Password;
  Result.CharSet := FTemplate.CharSet;
  Result.Params.Assign(FTemplate.Params);
  Result.DatabaseName := FScratchName;
end;


procedure TDDScratchDatabase.ExecuteOnTemplate(const aSQL: string; aImplicit: Boolean);

var
  lTrans: TSQLTransaction;

begin
  lTrans := TSQLTransaction.Create(nil);
  try
    lTrans.DataBase := FTemplate;
    if aImplicit then
      lTrans.Options := [stoUseImplicit];
    lTrans.StartTransaction;
    FTemplate.ExecuteDirect(aSQL, lTrans);
    lTrans.Commit;
  finally
    lTrans.Free;
  end;
end;


procedure TDDScratchDatabase.CreateScratch;

begin
  if FCreated then
    DropScratch;
  FreeAndNil(FConnection);
  FreeAndNil(FTransaction);
  FConnection := NewConnection;
  FTransaction := TSQLTransaction.Create(nil);
  FTransaction.DataBase := FConnection;
  FConnection.Transaction := FTransaction;
  case FServerType of
    ssSQLite:
      if FileExists(FScratchName) then
        DeleteFile(FScratchName);
    ssOracle:
      begin
      try
        ExecuteOnTemplate('DROP USER ' + FScratchName + ' CASCADE');
      except
        on E: EDatabaseError do ;
      end;
      FOraclePassword := 'Dd' + IntToStr(100000 + Random(800000)) + 'x';
      ExecuteOnTemplate('CREATE USER ' + FScratchName + ' IDENTIFIED BY "' + FOraclePassword
        + '" QUOTA UNLIMITED ON USERS');
      ExecuteOnTemplate('GRANT CREATE SESSION, CREATE TABLE, CREATE VIEW, CREATE SEQUENCE, CREATE PROCEDURE,'
        + ' CREATE TRIGGER, CREATE TYPE, CREATE SYNONYM TO ' + FScratchName);
      FConnection.UserName := FScratchName;
      FConnection.Password := FOraclePassword;
      FConnection.DatabaseName := FTemplate.DatabaseName;
      end;
    ssPostgreSQL:
      begin
      ExecuteOnTemplate('DROP DATABASE IF EXISTS ' + FScratchName, True);
      ExecuteOnTemplate('CREATE DATABASE ' + FScratchName, True);
      end;
  else
    try
      FConnection.DropDB;
    except
      on E: EDatabaseError do ;
    end;
    FConnection.CreateDB;
  end;
  FConnection.Open;
  if FServerType = ssMSSQL then
    begin
    FTransaction.StartTransaction;
    FConnection.ExecuteDirect('SET ANSI_NULLS, ANSI_PADDING, ANSI_WARNINGS, ARITHABORT, CONCAT_NULL_YIELDS_NULL,'
      + ' QUOTED_IDENTIFIER ON', FTransaction);
    FTransaction.Commit;
    end;
  FCreated := True;
end;


procedure TDDScratchDatabase.DropScratch;

begin
  if not FCreated then
    Exit;
  FCreated := False;
  if FTransaction.Active then
    FTransaction.Rollback;
  FConnection.Close;
  case FServerType of
    ssSQLite:
      DeleteFile(FScratchName);
    ssOracle:
      ExecuteOnTemplate('DROP USER ' + FScratchName + ' CASCADE');
    ssPostgreSQL:
      ExecuteOnTemplate('DROP DATABASE ' + FScratchName, True);
  else
    FConnection.DropDB;
  end;
end;


{ TTestDDFixture }

function TTestDDFixture.Connector: TSQLDBConnector;

begin
  Result := DBConnector as TSQLDBConnector;
end;


procedure TTestDDFixture.CheckFixtureAvailable;

begin
  if DDFixtureName(SQLServerType) = '' then
    Ignore('There is no datadict fixture for this server type');
end;


procedure TTestDDFixture.TestFixtureTwice;

begin
  CheckFixtureAvailable;
  with Connector do
    begin
    LoadDDFixture(Connection, Transaction, SQLServerType);
    LoadDDFixture(Connection, Transaction, SQLServerType);
    DropDDFixture(Connection, Transaction, SQLServerType);
    end;
end;


procedure TTestDDFixture.TestFixtureData;

var
  lQuery: TSQLQuery;

begin
  CheckFixtureAvailable;
  with Connector do
    begin
    LoadDDFixture(Connection, Transaction, SQLServerType);
    try
      lQuery := TSQLQuery.Create(nil);
      try
        lQuery.DataBase := Connection;
        lQuery.Transaction := Transaction;
        lQuery.SQL.Text := 'SELECT CAST(total AS DECIMAL(15,2)) FROM dd_v_customer_total WHERE code = ''ACME''';
        lQuery.Open;
        AssertFalse('Sample customer is in the view on a view', lQuery.EOF);
        AssertEquals('Total of the sample order lines', 46.5, lQuery.Fields[0].AsFloat, 0.001);
        lQuery.Close;
        lQuery.SQL.Text := 'SELECT COUNT(*) FROM ' + DDAuditLogTable(SQLServerType);
        lQuery.Open;
        AssertEquals('Audit trigger wrote one row per sample order line', 2, lQuery.Fields[0].AsInteger);
        lQuery.Close;
      finally
        lQuery.Free;
      end;
      if Transaction.Active then
        Transaction.Commit;
    finally
      DropDDFixture(Connection, Transaction, SQLServerType);
    end;
    end;
end;


procedure TTestDDFixture.TestScratchDatabase;

var
  lScratch: TDDScratchDatabase;

begin
  CheckFixtureAvailable;
  lScratch := TDDScratchDatabase.Create(Connector.Connection, SQLServerType);
  try
    lScratch.CreateScratch;
    AssertTrue('Scratch database is connected', lScratch.Connection.Connected);
    lScratch.Transaction.StartTransaction;
    lScratch.Connection.ExecuteDirect('CREATE TABLE dd_scratch_t (id INTEGER NOT NULL PRIMARY KEY)', lScratch.Transaction);
    lScratch.Transaction.Commit;
    lScratch.DropScratch;
    AssertFalse('Scratch database is dropped', lScratch.Created);
  finally
    lScratch.Free;
  end;
end;


{ TTestDDReference }

const
  ReferenceServerTypes: array[0..6] of TSQLServerType =
    (ssUnknown, ssFirebird, ssPostgreSQL, ssSQLite, ssMySQL, ssMSSQL, ssOracle);


// Name of a server type for messages.
function ServerTypeName(aServerType: TSQLServerType): string;

begin
  Result := GetEnumName(TypeInfo(TSQLServerType), Ord(aServerType));
end;


procedure TTestDDReference.SetUp;

begin
  FExpected := TFPDataDictionary.Create;
  FActual := TFPDataDictionary.Create;
  FComparer := TDDDictionaryComparer.Create;
  BuildDDReference(FExpected);
  BuildDDReference(FActual);
end;


procedure TTestDDReference.TearDown;

begin
  FreeAndNil(FComparer);
  FreeAndNil(FActual);
  FreeAndNil(FExpected);
end;


procedure TTestDDReference.CheckDetected(const aWhat, aPath: string);

begin
  AssertFalse(aWhat + ' change is detected', FComparer.Compare(FExpected, FActual));
  AssertTrue(aWhat + ' difference reports "' + aPath + '", got: ' + FComparer.Differences.Text,
    Pos(aPath, FComparer.Differences.Text) > 0);
  AssertEquals(aWhat + ' change gives one difference: ' + FComparer.Differences.Text, 1, FComparer.Differences.Count);
end;


procedure TTestDDReference.DoSizeEquivalent(aSender: TObject; const aPath, aPropName: string; aExpected,
  aActual: TObject; const aExpectedValue, aActualValue: string; var aEqual: Boolean);

begin
  if (aPropName = 'Size') and (aExpected is TDDFieldDef) then
    aEqual := aEqual or ((aExpectedValue = '10') and (aActualValue = '40'));
end;


procedure TTestDDReference.TestEveryObjectType;

begin
  AssertTrue('Reference has schemas', FExpected.Schemas.Count > 0);
  AssertTrue('Reference has domains', FExpected.Domains.Count > 0);
  AssertTrue('Reference has user types', FExpected.UserTypes.Count > 0);
  AssertTrue('Reference has sequences', FExpected.Sequences.Count > 0);
  AssertTrue('Reference has exceptions', FExpected.Exceptions.Count > 0);
  AssertEquals('Reference has the five fixture tables', 5, FExpected.Tables.Count);
  AssertEquals('Reference has two views', 2, FExpected.Views.Count);
  AssertTrue('Reference has a procedure', FExpected.Procedures.FindProcedure('dd_p_add_line').Kind = pkProcedure);
  AssertTrue('Reference has a function', FExpected.Procedures.FindProcedure('dd_f_order_total').Kind = pkFunction);
  AssertEquals('Reference has two triggers', 2, FExpected.Triggers.Count);
  AssertEquals('Reference has one role', 1, FExpected.Roles.Count);
  AssertTrue('Reference has grants', FExpected.Grants.Count > 0);
  AssertTrue('Reference has check constraints',
    FExpected.Tables.TableByName('dd_order_line').CheckConstraints.Count > 0);
  AssertTrue('Reference has unique constraints',
    FExpected.Tables.TableByName('dd_customer').UniqueConstraints.Count > 0);
  AssertTrue('Reference has foreign keys', FExpected.Tables.TableByName('dd_order_line').ForeignKeys.Count > 0);
  AssertTrue('Reference has a procedure parameter',
    FExpected.Procedures.FindProcedure('dd_p_add_line').Params.Count = 4);
  AssertEquals('Reference has a table comment', 'Customers', FExpected.Tables.TableByName('dd_customer').Comment);
end;


procedure TTestDDReference.TestLogicalSchema;

var
  lTable: TDDTableDef;
  lKey: TDDForeignKeyDef;

begin
  lTable := FExpected.Tables.TableByName('dd_customer');
  AssertTrue('dd_customer.id is an identity', lTable.Fields.FieldByName('id').IdentityKind = ikByDefault);
  AssertEquals('dd_customer.code uses the domain', 'dd_d_code', lTable.Fields.FieldByName('code').DomainName);
  AssertEquals('dd_customer.name has a collation', 'UNICODE_CI', lTable.Fields.FieldByName('name').Collation);
  AssertEquals('Expression index on dd_customer', 'LOWER(email)',
    lTable.Indexes.IndexByName('ix_dd_customer_email_lower').Expression);
  lTable := FExpected.Tables.TableByName('dd_product');
  AssertEquals('dd_product.price_incl is computed', 'price * 1.21',
    lTable.Fields.FieldByName('price_incl').ComputedExpression);
  lTable := FExpected.Tables.TableByName('dd_order');
  AssertEquals('dd_order has a composite primary key', 'order_year;order_no', lTable.PrimaryIndexDef.Fields);
  AssertEquals('Partial index on dd_order', 'status <> ''cancelled''',
    lTable.Indexes.IndexByName('ix_dd_order_open').WhereClause);
  AssertEquals('Descending index on dd_order', 'order_date',
    lTable.Indexes.IndexByName('ix_dd_order_date_desc').DescFields);
  lKey := FExpected.Tables.TableByName('dd_order_line').ForeignKeys.ForeignKeyByName('fk_dd_order_line_order');
  AssertEquals('Composite foreign key fields', 'order_year;order_no', lKey.KeyFields);
  AssertTrue('Composite foreign key cascades on delete', lKey.OnDelete = faCascade);
  AssertTrue('Composite foreign key cascades on update', lKey.OnUpdate = faCascade);
  AssertTrue('View on a view refers to the first view',
    Pos('dd_v_order_total', FExpected.Views.ViewByName('dd_v_customer_total').Source) > 0);
  AssertEquals('Audit table lives in the second schema', 'dd_extra',
    FExpected.Tables.TableByName('dd_audit_log').SchemaName);
end;


procedure TTestDDReference.TestServerDifferences;

var
  lDD: TFPDataDictionary;

begin
  lDD := TFPDataDictionary.Create;
  try
    BuildDDReference(lDD, ssSQLite);
    AssertEquals('SQLite has no procedures', 0, lDD.Procedures.Count);
    AssertEquals('SQLite has no roles', 0, lDD.Roles.Count);
    AssertEquals('SQLite has no domains', 0, lDD.Domains.Count);
    AssertTrue('SQLite keeps the dd_customer key in the row id',
      lDD.Tables.TableByName('dd_customer').PrimaryIndexDef = nil);
    AssertTrue('SQLite domain check becomes a table check',
      lDD.Tables.TableByName('dd_customer').CheckConstraints.FindCheckConstraint('ck_dd_customer_code') <> nil);
    BuildDDReference(lDD, ssFirebird);
    AssertEquals('Firebird has the exception', 1, lDD.Exceptions.Count);
    AssertEquals('Firebird has no schemas', 0, lDD.Schemas.Count);
    AssertEquals('Firebird has no user types', 0, lDD.UserTypes.Count);
    AssertTrue('Firebird has no partial index',
      lDD.Tables.TableByName('dd_order').Indexes.FindIndex('ix_dd_order_open') = nil);
    BuildDDReference(lDD, ssOracle);
    AssertTrue('Oracle foreign keys have no ON UPDATE action',
      lDD.Tables.TableByName('dd_order_line').ForeignKeys.ForeignKeyByName('fk_dd_order_line_order').OnUpdate
      = faNoAction);
    AssertTrue('Oracle has no TIME column',
      lDD.Tables.TableByName('dd_product').Fields.FindField('available_time') = nil);
    BuildDDReference(lDD, ssPostgreSQL);
    AssertEquals('PostgreSQL has the enum type', 1, lDD.UserTypes.Count);
    AssertEquals('PostgreSQL has the trigger functions', 4, lDD.Procedures.Count);
    AssertTrue('PostgreSQL stores the computed column',
      lDD.Tables.TableByName('dd_product').Fields.FieldByName('price_incl').ComputedStored);
    BuildDDReference(lDD, ssMSSQL);
    AssertEquals('SQL Server parameter names start with @', '@a_order_year',
      lDD.Procedures.FindProcedure('dd_p_add_line').Params[0].ParamName);
    AssertFalse('SQL Server triggers are statement triggers', lDD.Triggers[0].ForEachRow);
    BuildDDReference(lDD, ssMySQL);
    AssertEquals('MySQL has the second schema', 1, lDD.Schemas.Count);
    AssertEquals('MySQL has no sequences', 0, lDD.Sequences.Count);
    AssertTrue('MySQL audit trigger fires on insert only', lDD.Triggers[0].Events = [teInsert]);
  finally
    lDD.Free;
  end;
end;


procedure TTestDDReference.TestEqualPerServer;

var
  lServerType: TSQLServerType;

begin
  for lServerType in ReferenceServerTypes do
    begin
    BuildDDReference(FExpected, lServerType);
    BuildDDReference(FActual, lServerType);
    AssertDictionariesEqual('Reference for ' + ServerTypeName(lServerType), FExpected, FActual);
    end;
end;


procedure TTestDDReference.TestIniRoundTrip;

var
  lServerType: TSQLServerType;
  lFileName: string;

begin
  lFileName := GetTempFileName(GetTempDir, 'ddref');
  try
    for lServerType in ReferenceServerTypes do
      begin
      BuildDDReference(FExpected, lServerType);
      FExpected.SaveToFile(lFileName, False);
      FActual.Clear;
      FActual.LoadFromFile(lFileName);
      AssertDictionariesEqual('Ini round trip for ' + ServerTypeName(lServerType), FExpected, FActual);
      end;
  finally
    DeleteFile(lFileName);
  end;
end;


procedure TTestDDReference.TestAssignRoundTrip;

var
  lServerType: TSQLServerType;

begin
  for lServerType in ReferenceServerTypes do
    begin
    BuildDDReference(FExpected, lServerType);
    FActual.Clear;
    FActual.Assign(FExpected);
    AssertDictionariesEqual('Assign for ' + ServerTypeName(lServerType), FExpected, FActual);
    end;
end;


procedure TTestDDReference.TestDetectDictionary;

begin
  FActual.SourceVersion := '9.9';
  CheckDetected('Dictionary', 'Dictionary.SourceVersion');
end;


procedure TTestDDReference.TestDetectSchema;

begin
  FActual.Schemas.SchemaByName('dd_extra').Comment := 'Extra';
  CheckDetected('Schema', 'Schemas[dd_extra].Comment');
end;


procedure TTestDDReference.TestDetectDomain;

begin
  FActual.Domains.DomainByName('dd_d_code').Size := 12;
  CheckDetected('Domain', 'Domains[dd_d_code].Size');
end;


procedure TTestDDReference.TestDetectUserType;

begin
  FActual.UserTypes.UserTypeByName('dd_t_status').Values.Add('returned');
  CheckDetected('User type', 'UserTypes[dd_t_status].Values');
end;


procedure TTestDDReference.TestDetectSequence;

begin
  FActual.Sequences.SequenceByName('dd_seq_ticket').CacheSize := 20;
  CheckDetected('Sequence', 'Sequences[dd_seq_ticket].CacheSize');
end;


procedure TTestDDReference.TestDetectSequenceDataType;

begin
  FActual.Sequences.SequenceByName('dd_seq_ticket').DataType := ftSmallint;
  CheckDetected('Sequence type', 'Sequences[dd_seq_ticket].DataType');
end;


procedure TTestDDReference.TestDetectException;

begin
  FActual.Exceptions.ExceptionByName('dd_e_negative_stock').Message := 'Other text';
  CheckDetected('Exception', 'Exceptions[dd_e_negative_stock].Message');
end;


procedure TTestDDReference.TestDetectTable;

begin
  FActual.Tables.TableByName('dd_customer').Comment := 'Clients';
  CheckDetected('Table', 'Tables[dd_customer].Comment');
end;


procedure TTestDDReference.TestDetectField;

begin
  FActual.Tables.TableByName('dd_customer').Fields.FieldByName('name').Collation := 'UNICODE';
  CheckDetected('Field', 'Tables[dd_customer].Fields[name].Collation');
end;


procedure TTestDDReference.TestDetectIdentity;

begin
  FActual.Tables.TableByName('dd_audit_log').Fields.FieldByName('id').IdentityStart := 1;
  CheckDetected('Identity', 'Tables[dd_audit_log].Fields[id].IdentityStart');
end;


procedure TTestDDReference.TestDetectComputed;

begin
  FActual.Tables.TableByName('dd_product').Fields.FieldByName('price_incl').ComputedStored := True;
  CheckDetected('Computed field', 'Tables[dd_product].Fields[price_incl].ComputedStored');
end;


procedure TTestDDReference.TestDetectIndex;

begin
  FActual.Tables.TableByName('dd_order').Indexes.IndexByName('ix_dd_order_open').WhereClause := 'status = ''new''';
  CheckDetected('Index', 'Tables[dd_order].Indexes[ix_dd_order_open].WhereClause');
end;


procedure TTestDDReference.TestDetectIncludedFields;

begin
  FActual.Tables.TableByName('dd_order').Indexes.IndexByName('ix_dd_order_open').IncludedFields := 'total';
  CheckDetected('Included fields', 'Tables[dd_order].Indexes[ix_dd_order_open].IncludedFields');
  FExpected.Tables.TableByName('dd_order').Indexes.IndexByName('ix_dd_order_open').IncludedFields := 'TOTAL';
  AssertTrue('Included field names compared without case: ' + FComparer.Differences.Text,
    FComparer.Compare(FExpected, FActual));
end;


procedure TTestDDReference.TestDetectForeignKey;

begin
  FActual.Tables.TableByName('dd_order_line').ForeignKeys.ForeignKeyByName('fk_dd_order_line_order').OnDelete :=
    faRestrict;
  CheckDetected('Foreign key', 'Tables[dd_order_line].ForeignKeys[fk_dd_order_line_order].OnDelete');
end;


procedure TTestDDReference.TestDetectCheckConstraint;

begin
  FActual.Tables.TableByName('dd_order_line').CheckConstraints.CheckConstraintByName(
    'ck_dd_order_line_discount').Expression := 'discount >= 0';
  CheckDetected('Check constraint', 'Tables[dd_order_line].CheckConstraints[ck_dd_order_line_discount].Expression');
end;


procedure TTestDDReference.TestDetectUniqueConstraint;

begin
  FActual.Tables.TableByName('dd_customer').UniqueConstraints.UniqueConstraintByName(
    'uq_dd_customer_code').Fields := 'code;name';
  CheckDetected('Unique constraint', 'Tables[dd_customer].UniqueConstraints[uq_dd_customer_code].Fields');
end;


procedure TTestDDReference.TestDetectView;

begin
  FActual.Views.ViewByName('dd_v_customer_total').Source := 'SELECT 1';
  CheckDetected('View', 'Views[dd_v_customer_total].Source');
end;


procedure TTestDDReference.TestDetectViewField;

begin
  FActual.Views.ViewByName('dd_v_order_total').Fields.AddField('extra');
  CheckDetected('View field', 'Views[dd_v_order_total].Fields[extra]: surplus');
  FComparer.CompareViewFields := False;
  AssertTrue('View fields are not compared when switched off', FComparer.Compare(FExpected, FActual));
end;


procedure TTestDDReference.TestDetectProcedure;

begin
  FActual.Procedures.ProcedureByName('dd_p_add_line').Language := 'sql';
  CheckDetected('Procedure', 'Procedures[dd_p_add_line].Language');
end;


procedure TTestDDReference.TestDetectRoutineCharacteristics;

begin
  FActual.Procedures.ProcedureByName('dd_p_add_line').SQLSecurity := sqsInvoker;
  CheckDetected('SQL security', 'Procedures[dd_p_add_line].SQLSecurity');
  FActual.Procedures.ProcedureByName('dd_p_add_line').SQLSecurity := sqsDefault;
  FActual.Procedures.ProcedureByName('dd_p_add_line').DataAccess := dacModifiesSQLData;
  CheckDetected('Data access', 'Procedures[dd_p_add_line].DataAccess');
  FActual.Procedures.ProcedureByName('dd_p_add_line').DataAccess := dacDefault;
  FActual.Procedures.ProcedureByName('dd_p_add_line').Volatility := volImmutable;
  CheckDetected('Volatility', 'Procedures[dd_p_add_line].Volatility');
end;


procedure TTestDDReference.TestDetectParam;

begin
  FActual.Procedures.ProcedureByName('dd_p_add_line').Params.ParamByName('a_product_code').Size := 10;
  CheckDetected('Procedure parameter', 'Procedures[dd_p_add_line].Params[a_product_code].Size');
end;


procedure TTestDDReference.TestDetectTrigger;

begin
  FActual.Triggers.TriggerByName('dd_tr_order_line_audit').Events := [teInsert];
  CheckDetected('Trigger', 'Triggers[dd_order_line.dd_tr_order_line_audit].Events');
end;


procedure TTestDDReference.TestDetectRole;

begin
  FActual.Roles.RoleByName('dd_r_reader').Comment := 'Readers';
  CheckDetected('Role', 'Roles[dd_r_reader].Comment');
end;


procedure TTestDDReference.TestDetectGrant;

begin
  FActual.Grants.FindGrant(otTable, 'dd_customer', 'dd_r_reader').WithGrantOption := True;
  CheckDetected('Grant', 'Grants[otTable:dd_customer:dd_r_reader].WithGrantOption');
end;


procedure TTestDDReference.TestDetectMissing;

begin
  FActual.Tables.TableByName('dd_order').Indexes.IndexByName('ix_dd_order_customer_date').Free;
  CheckDetected('Missing index', 'Tables[dd_order].Indexes[ix_dd_order_customer_date]: missing');
end;


procedure TTestDDReference.TestDetectSurplus;

begin
  FActual.Roles.AddRole('dd_r_writer');
  CheckDetected('Surplus role', 'Roles[dd_r_writer]: surplus');
end;


procedure TTestDDReference.TestIgnoreProperty;

begin
  FActual.Tables.TableByName('dd_customer').Fields.FieldByName('name').Comment := 'Other';
  FActual.Tables.TableByName('dd_customer').Comment := 'Other';
  FComparer.IgnoreProperties.Add('TDDFieldDef.Comment');
  CheckDetected('Table comment with field comments ignored', 'Tables[dd_customer].Comment');
  FComparer.IgnoreProperties.Add('Comment');
  AssertTrue('All comments ignored', FComparer.Compare(FExpected, FActual));
end;


procedure TTestDDReference.TestIgnoreClass;

begin
  FActual.Exceptions.Clear;
  FActual.Roles.AddRole('dd_r_writer');
  FComparer.IgnoreProperties.Add('TDDExceptionDef');
  CheckDetected('Surplus role with exceptions ignored', 'Roles[dd_r_writer]: surplus');
  FComparer.IgnoreProperties.Add('TDDRoleDef');
  AssertTrue('Exceptions and roles ignored', FComparer.Compare(FExpected, FActual));
end;


procedure TTestDDReference.TestCompareValueHook;

begin
  FActual.Domains.DomainByName('dd_d_code').Size := 40;
  FActual.Tables.TableByName('dd_customer').Fields.FieldByName('code').Size := 40;
  FComparer.OnCompareValue := @DoSizeEquivalent;
  CheckDetected('Domain size outside the field rule', 'Domains[dd_d_code].Size');
end;


procedure TTestDDReference.TestNameCase;

begin
  FActual.Tables.TableByName('dd_customer').TableName := 'DD_CUSTOMER';
  FActual.Tables.TableByName('dd_order').Fields.FieldByName('order_no').FieldName := 'ORDER_NO';
  FActual.Tables.TableByName('dd_order').PrimaryIndexDef.Fields := 'ORDER_YEAR;ORDER_NO';
  AssertDictionariesEqual('Names differing in case only', FExpected, FActual);
  FComparer.NamesCaseSensitive := True;
  AssertFalse('Case-sensitive names differ', FComparer.Compare(FExpected, FActual));
end;


procedure TTestDDReference.TestImportIgnores;

begin
  FActual.Tables.TableByName('dd_customer').Fields.FieldByName('name').DBTypeName := 'VARCHAR(100)';
  FActual.Tables.TableByName('dd_customer').Fields.FieldByName('name').DisplayWidth := 30;
  FActual.Views.ViewByName('dd_v_order_total').Source :=
    StringReplace(UpperCase(FExpected.Views.ViewByName('dd_v_order_total').Source), LineEnding, '  ', [rfReplaceAll]);
  FActual.Tables.TableByName('dd_order').Indexes.AddIndex('rdb$foreign10').ConstraintName := 'fk_dd_order_customer';
  with FActual.Sequences.AddSequence('dd_customer_id_seq') do
    begin
    OwnedByTable := 'dd_customer';
    OwnedByField := 'id';
    end;
  FActual.SourceDialect := 'Firebird';
  AssertFalse('Import differences are reported by default', FComparer.Compare(FExpected, FActual));
  FComparer.AddImportIgnores(ssFirebird);
  AssertDictionariesEqual('Import differences are ignored', FExpected, FActual, FComparer);
end;


initialization
  RegisterTest('DataDict', TTestDDReference);
  if UpperCase(dbconnectorname) = 'SQL' then
    RegisterTest('DataDict', TTestDDFixture);
end.
