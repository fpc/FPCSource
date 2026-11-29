{
    Data dictionary JSON persistence tests: round trip of the reference
    dictionary of every server type, object layout and error handling.
    See the file COPYING.FPC, included in this distribution, for details about the copyright.
 **********************************************************************}
unit testddjson;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, db, sqldb, fpcunit, testregistry, sqldbtoolsunit, fpjson, fpdatadict, fpddjson, testddutils;

type

  { TTestDDJSON }

  TTestDDJSON = class(TTestCase)
  private
    FExpected : TFPDataDictionary;
    FActual : TFPDataDictionary;
    FStreamer : TFPDDJSONStreamer;
    procedure CheckRoundTrip(aServerType : TSQLServerType);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestRoundTripLogical;
    procedure TestRoundTripFirebird;
    procedure TestRoundTripPostgreSQL;
    procedure TestRoundTripSQLite;
    procedure TestRoundTripMySQL;
    procedure TestRoundTripMSSQL;
    procedure TestRoundTripOracle;
    procedure TestRoundTripExtras;
    procedure TestSchemasRoundTrip;
    procedure TestLayout;
    procedure TestStringRoundTrip;
    procedure TestFileRoundTrip;
    procedure TestLoadClears;
    procedure TestNotAnObject;
    procedure TestNewerVersion;
  end;

implementation

{ TTestDDJSON }

procedure TTestDDJSON.SetUp;

begin
  FExpected:=TFPDataDictionary.Create;
  FActual:=TFPDataDictionary.Create;
  FStreamer:=TFPDDJSONStreamer.Create;
end;


procedure TTestDDJSON.TearDown;

begin
  FreeAndNil(FStreamer);
  FreeAndNil(FActual);
  FreeAndNil(FExpected);
end;


procedure TTestDDJSON.CheckRoundTrip(aServerType: TSQLServerType);

var
  lJSON : TJSONObject;

begin
  BuildDDReference(FExpected,aServerType);
  lJSON:=FStreamer.DictionaryToJSON(FExpected);
  try
    FStreamer.JSONToDictionary(lJSON,FActual);
  finally
    lJSON.Free;
  end;
  AssertDictionariesEqual('JSON round trip',FExpected,FActual);
end;


procedure TTestDDJSON.TestRoundTripLogical;

begin
  CheckRoundTrip(ssUnknown);
end;


procedure TTestDDJSON.TestRoundTripFirebird;

begin
  CheckRoundTrip(ssFirebird);
end;


procedure TTestDDJSON.TestRoundTripPostgreSQL;

begin
  CheckRoundTrip(ssPostgreSQL);
end;


procedure TTestDDJSON.TestRoundTripSQLite;

begin
  CheckRoundTrip(ssSQLite);
end;


procedure TTestDDJSON.TestRoundTripMySQL;

begin
  CheckRoundTrip(ssMySQL);
end;


procedure TTestDDJSON.TestRoundTripMSSQL;

begin
  CheckRoundTrip(ssMSSQL);
end;


procedure TTestDDJSON.TestRoundTripOracle;

begin
  CheckRoundTrip(ssOracle);
end;


procedure TTestDDJSON.TestRoundTripExtras;

var
  lTD : TDDTableDef;
  lComparer : TDDDictionaryComparer;

begin
  BuildDDReference(FExpected);
  FExpected.SourceDialect:='Firebird';
  FExpected.SourceVersion:='4.0';
  lTD:=FExpected.Tables.TableByName('dd_order');
  lTD.Temporary:=tmpGlobalDeleteRows;
  with lTD.ForeignKeys[0] do
    begin
    Deferrable:=dfInitiallyDeferred;
    MatchType:='FULL';
    Comment:='Line'+LineEnding+'two "quoted"';
    end;
  with FExpected.Views[0].Fields.AddField('order_year') do
    begin
    FieldType:=ftSmallint;
    Required:=True;
    end;
  with FExpected.UserTypes.AddUserType('address') do
    begin
    Kind:=utComposite;
    Fields.AddField('street').Size:=60;
    end;
  with FExpected.Procedures[0].Params[0] do
    begin
    Direction:=pdInOut;
    DefaultValue:='0';
    DBTypeName:='SMALLINT';
    end;
  with FExpected.Grants[0] do
    begin
    Privileges:=[gpSelect,gpUpdate,gpReferences];
    FieldNames:='name;code';
    WithGrantOption:=True;
    end;
  FExpected.Triggers[0].Events:=[teInsert,teUpdate,teDelete];
  FExpected.Sequences[0].CurrentValue:=Int64(8000000000);
  FExpected.Sequences[0].DataType:=ftInteger;
  FExpected.Tables.TableByName('dd_customer').Indexes.IndexByName('ix_dd_customer_name').IncludedFields:='email;code';
  with FExpected.Procedures[0] do
    begin
    SQLSecurity:=sqsInvoker;
    DataAccess:=dacModifiesSQLData;
    Volatility:=volVolatile;
    end;
  FStreamer.StringToDictionary(FStreamer.DictionaryToString(FExpected),FActual);
  lComparer:=TDDDictionaryComparer.Create;
  try
    lComparer.CompareViewFields:=True;
    AssertDictionariesEqual('JSON round trip with every property set',FExpected,FActual,lComparer);
  finally
    lComparer.Free;
  end;
  AssertEquals('Composite type field',60,FActual.UserTypes.UserTypeByName('address').Fields[0].Size);
  AssertEquals('Included fields','email;code',
    FActual.Tables.TableByName('dd_customer').Indexes.IndexByName('ix_dd_customer_name').IncludedFields);
  AssertTrue('Sequence type',FActual.Sequences[0].DataType=ftInteger);
  AssertTrue('SQL security',FActual.Procedures[0].SQLSecurity=sqsInvoker);
  AssertTrue('Data access',FActual.Procedures[0].DataAccess=dacModifiesSQLData);
  AssertTrue('Volatility',FActual.Procedures[0].Volatility=volVolatile);
end;


procedure TTestDDJSON.TestSchemasRoundTrip;

begin
  FExpected.Tables.AddTable('a.t').AddField('x').FieldType:=ftInteger;
  FExpected.Tables.AddTable('b.t').AddField('y').FieldType:=ftString;
  FExpected.Sequences.AddSequence('s');
  FExpected.Sequences.AddSequence('a.s');
  FExpected.Domains.AddDomain('d');
  FExpected.Domains.AddDomain('b.d');
  FStreamer.StringToDictionary(FStreamer.DictionaryToString(FExpected),FActual);
  AssertEquals('Field of b.t','y',FActual.Tables.TableByName('b.t').Fields[0].FieldName);
  AssertEquals('Sequence in schema a','a',FActual.Sequences[1].SchemaName);
  AssertEquals('Domain in schema b','b',FActual.Domains[1].SchemaName);
end;


procedure TTestDDJSON.TestLayout;

var
  lJSON, lTable : TJSONObject;
  lTables : TJSONArray;

begin
  BuildDDReference(FExpected);
  lJSON:=FStreamer.DictionaryToJSON(FExpected);
  try
    AssertEquals('Format version',DDJSONFormatVersion,lJSON.Get('FormatVersion',0));
    AssertEquals('Dictionary name','dd_fixture',lJSON.Get('DataDictionaryName',''));
    lTables:=lJSON.Arrays['Tables'];
    AssertEquals('Tables array',FExpected.Tables.Count,lTables.Count);
    lTable:=lTables.Objects[1];
    AssertEquals('Table name','dd_customer',lTable.Get('TableName',''));
    AssertEquals('Fields array',FExpected.Tables[1].Fields.Count,lTable.Arrays['Fields'].Count);
    AssertEquals('Enum as name','ikByDefault',lTable.Arrays['Fields'].Objects[0].Get('IdentityKind',''));
    AssertEquals('Enum values as array',4,lJSON.Arrays['UserTypes'].Objects[0].Arrays['Values'].Count);
    AssertEquals('Set as array','gpSelect',lJSON.Arrays['Grants'].Objects[0].Arrays['Privileges'].Strings[0]);
    AssertTrue('Empty strings left out',lTable.IndexOfName('SchemaName')=-1);
    AssertTrue('Events left out',lJSON.IndexOfName('OnApplyDataDictEvent')=-1);
  finally
    lJSON.Free;
  end;
end;


procedure TTestDDJSON.TestStringRoundTrip;

var
  S : String;

begin
  BuildDDReference(FExpected,ssPostgreSQL);
  S:=FStreamer.DictionaryToString(FExpected);
  FStreamer.StringToDictionary(S,FActual);
  AssertDictionariesEqual('String round trip',FExpected,FActual);
  AssertEquals('Saved again identically',S,FStreamer.DictionaryToString(FActual));
end;


procedure TTestDDJSON.TestFileRoundTrip;

var
  lFileName : String;

begin
  lFileName:=GetTempFileName('','ddjson');
  try
    BuildDDReference(FExpected,ssFirebird);
    SaveDataDictionaryToJSONFile(FExpected,lFileName);
    LoadDataDictionaryFromJSONFile(FActual,lFileName);
    AssertDictionariesEqual('File round trip',FExpected,FActual);
  finally
    DeleteFile(lFileName);
  end;
end;


procedure TTestDDJSON.TestLoadClears;

begin
  FActual.Tables.AddTable('leftover');
  FActual.Roles.AddRole('old');
  FStreamer.StringToDictionary('{"DataDictionaryName":"x","Tables":[{"TableName":"t"}]}',FActual);
  AssertEquals('Name','x',FActual.DataDictionaryName);
  AssertEquals('One table',1,FActual.Tables.Count);
  AssertEquals('Table name','t',FActual.Tables[0].TableName);
  AssertEquals('Roles cleared',0,FActual.Roles.Count);
end;


procedure TTestDDJSON.TestNotAnObject;

var
  lRaised : Boolean;

begin
  lRaised:=False;
  try
    FStreamer.StringToDictionary('[1,2]',FActual);
  except
    on E : EDDJSON do
      lRaised:=True;
  end;
  AssertTrue('A JSON array is refused',lRaised);
end;


procedure TTestDDJSON.TestNewerVersion;

var
  lRaised : Boolean;

begin
  lRaised:=False;
  try
    FStreamer.StringToDictionary('{"FormatVersion":99}',FActual);
  except
    on E : EDDJSON do
      lRaised:=True;
  end;
  AssertTrue('A newer format version is refused',lRaised);
end;


initialization
  RegisterTest('DataDict',TTestDDJSON);
end.
