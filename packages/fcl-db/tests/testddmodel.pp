{
    Data dictionary model tests: object creation, Assign, ini persistence,
    SQL dialect registry, ImportDatadict option dispatch, AttachConnection.
    See the file COPYING.FPC, included in this distribution, for details about the copyright.
 **********************************************************************}
unit testddmodel;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, TypInfo, db, sqldb, sqltypes, fpcunit, testregistry, fpdatadict, fpddsqldb;

type

  { TDDModelTestCase }

  TDDModelTestCase = class(TTestCase)
  private
    FDD : TFPDataDictionary;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
    // Set every published simple property of AObject to a non-default value.
    procedure FillProps(AObject : TObject; ASeed : Integer);
    // Compare all published properties, and the owned collections, of two objects.
    procedure AssertSameObject(const APath : String; AExpected, AActual : TObject);
    // Compare two collections item by item.
    procedure AssertSameCollection(const APath : String; AExpected, AActual : TCollection);
    // Fill ADD with at least one object of every kind, with multi-line source text.
    procedure BuildFullDictionary(ADD : TFPDataDictionary);
    property DD : TFPDataDictionary read FDD;
  end;

  { TTestDDObjects }

  TTestDDObjects = class(TDDModelTestCase)
  published
    procedure TestTables;
    procedure TestFields;
    procedure TestIndexes;
    procedure TestForeignKeys;
    procedure TestCheckConstraints;
    procedure TestUniqueConstraints;
    procedure TestSequences;
    procedure TestDomains;
    procedure TestSchemas;
    procedure TestViews;
    procedure TestProcedures;
    procedure TestProcedureOverload;
    procedure TestProcedureParams;
    procedure TestTriggers;
    procedure TestTableTriggers;
    procedure TestExceptions;
    procedure TestRoles;
    procedure TestGrants;
    procedure TestUserTypes;
    procedure TestDuplicateDomain;
    procedure TestDuplicateSequence;
    procedure TestDomainResolution;
    procedure TestNewProperties;
    procedure TestIncludedFields;
    procedure TestRoutineCharacteristics;
    procedure TestSequenceDataType;
  end;

  { TTestDDAssign }

  TTestDDAssign = class(TDDModelTestCase)
  private
    procedure CheckAssign(ASource, ADest : TPersistent);
  published
    procedure TestAssignField;
    procedure TestAssignIndex;
    procedure TestAssignForeignKey;
    procedure TestAssignCheckConstraint;
    procedure TestAssignUniqueConstraint;
    procedure TestAssignSequence;
    procedure TestAssignDomain;
    procedure TestAssignSchema;
    procedure TestAssignView;
    procedure TestAssignTrigger;
    procedure TestAssignProcedureParam;
    procedure TestAssignProcedure;
    procedure TestAssignException;
    procedure TestAssignRole;
    procedure TestAssignGrant;
    procedure TestAssignUserType;
    procedure TestAssignTable;
    procedure TestAssignDictionary;
  end;

  { TTestDDIni }

  TTestDDIni = class(TDDModelTestCase)
  private
    FFileName : String;
    function FixtureFileName : String;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestEscape;
    procedure TestUnescape;
    procedure TestFormatVersionWritten;
    procedure TestRoundTrip;
    procedure TestRoundTripFileIdentical;
    procedure TestMultiLineSource;
    procedure TestSequenceInt64;
    procedure TestDomainResolvedAfterLoad;
    procedure TestLoadV1;
    procedure TestLoadV1NoUnescape;
    procedure TestLoadV1Defaults;
  end;

  { TTestDDDialects }

  TTestDDDialects = class(TTestCase)
  published
    procedure TestANSIRegistered;
    procedure TestRegisterUnregister;
    procedure TestCreateUnknownDialect;
    procedure TestDialectListSorted;
    procedure TestEngineDefaultSQLEngine;
    procedure TestCapabilityDefaults;
    procedure TestPublicFieldTypeString;
    procedure TestServerVersionDefault;
    procedure TestQuoteIdentifier;
    procedure TestReservedWords;
    procedure TestTargetVersion;
    procedure TestNativeTypeToFieldType;
    procedure TestSQLMethodsReturnStatements;
  end;

  { TTestDDImport }

  TTestDDImport = class(TDDModelTestCase)
  private
    FCalls : TStrings;
    function CallCount(const AName : String) : Integer;
    procedure DoImport(ACaps : TFPDDEngineCapabilities; AOptions : TDDImportOptions; AUpdate : Boolean = False);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestAllOptions;
    procedure TestTableOptionsOnly;
    procedure TestNoTables;
    procedure TestCapabilityGuard;
    procedure TestOldSignature;
    procedure TestUpdateExistingRemoves;
    procedure TestNoUpdateKeeps;
    procedure TestOptionsPassedToEngine;
    procedure TestBaseImportsReturnZero;
  end;

  { TTestDDAttach }

  TTestDDAttach = class(TTestCase)
  published
    procedure TestAttach;
    procedure TestAttachDefaultTransaction;
    procedure TestDisconnectDoesNotFree;
    procedure TestDestroyDoesNotFree;
  end;

implementation

const
  SMultiLine = 'first line'#10'  second \ line'#13#10'third ''quoted'' ; # line';

type

  { TCountingEngine }

  TCountingEngine = class(TFPDDEngine)
  private
    procedure Log(const AName : String);
    function FillList(const AName : String; List : TStrings; const AItems : array of String) : Integer;
  public
    class function Description : string; override;
    class function DBType : String; override;
    class function EngineCapabilities : TFPDDEngineCapabilities; override;
    function Connect(const AConnectString : String) : Boolean; override;
    procedure Disconnect; override;
    function GetTableList(List : TStrings) : Integer; override;
    function GetObjectList(ASchemaType : TSchemaType; AList : TSqlObjectIdentifierList) : Integer; override;
    function ImportFields(Table : TDDTableDef) : Integer; override;
    function ImportIndexes(Table : TDDTableDef) : Integer; override;
    function ImportForeignKeys(Table : TDDTableDef) : Integer; override;
    function ImportCheckConstraints(Table : TDDTableDef) : Integer; override;
    function ImportUniqueConstraints(Table : TDDTableDef) : Integer; override;
    function GetDomainList(List : TStrings) : Integer; override;
    function ImportDomains(Domains : TDDDomainDefs; List : TStrings; UpdateExisting : Boolean) : Integer; override;
    function GetSequenceList(List : TStrings) : Integer; override;
    function ImportSequences(Sequences : TDDSequenceDefs; List : TStrings; UpdateExisting : Boolean) : Integer; override;
    function GetSchemaList(List : TStrings) : Integer; override;
    function ImportSchemas(Schemas : TDDSchemaDefs; List : TStrings; UpdateExisting : Boolean) : Integer; override;
    function GetUserTypeList(List : TStrings) : Integer; override;
    function ImportUserTypes(UserTypes : TDDUserTypeDefs; List : TStrings; UpdateExisting : Boolean) : Integer; override;
    function GetExceptionList(List : TStrings) : Integer; override;
    function ImportExceptions(Exceptions : TDDExceptionDefs; List : TStrings; UpdateExisting : Boolean) : Integer; override;
    function GetViewList(List : TStrings) : Integer; override;
    function ImportViews(Views : TDDViewDefs; List : TStrings; UpdateExisting : Boolean) : Integer; override;
    function GetProcedureList(List : TStrings) : Integer; override;
    function ImportProcedures(Procedures : TDDProcedureDefs; List : TStrings; UpdateExisting : Boolean) : Integer; override;
    function GetTriggerList(List : TStrings) : Integer; override;
    function ImportTriggers(Triggers : TDDTriggerDefs; List : TStrings; UpdateExisting : Boolean) : Integer; override;
    function GetRoleList(List : TStrings) : Integer; override;
    function ImportRoles(Roles : TDDRoleDefs; List : TStrings; UpdateExisting : Boolean) : Integer; override;
    function ImportGrants(Grants : TDDGrantDefs; List : TStrings; UpdateExisting : Boolean) : Integer; override;
  end;

  { TBareEngine }

  TBareEngine = class(TFPDDEngine)
  public
    class function Description : string; override;
    class function DBType : String; override;
    function Connect(const AConnectString : String) : Boolean; override;
    procedure Disconnect; override;
    function GetTableList(List : TStrings) : Integer; override;
    function GetObjectList(ASchemaType : TSchemaType; AList : TSqlObjectIdentifierList) : Integer; override;
    function ImportFields(Table : TDDTableDef) : Integer; override;
    function ImportIndexes(Table : TDDTableDef) : Integer; override;
  end;

  { TTestSQLEngine }

  TTestSQLEngine = class(TFPDDSQLEngine);

  { TFlagConnection }

  TFlagConnection = class(TSQLConnector)
  public
    destructor Destroy; override;
  end;

  { TTestSQLDBEngine }

  TTestSQLDBEngine = class(TSQLDBDDEngine)
  protected
    function CreateConnection(AConnectString : String) : TSQLConnection; override;
  public
    class function Description : string; override;
    class function DBType : String; override;
  end;

var
  GCalls : TStrings;
  GCaps : TFPDDEngineCapabilities;
  GConnectionDestroyed : Boolean;
  GLastImportOptions : TDDImportOptions;

{ ---------------------------------------------------------------------
  TCountingEngine
  ---------------------------------------------------------------------}

procedure TCountingEngine.Log(const AName : String);

begin
  if Assigned(GCalls) then
    GCalls.Add(AName);
  GLastImportOptions:=ImportOptions;
end;


function TCountingEngine.FillList(const AName : String; List : TStrings; const AItems : array of String) : Integer;

var
  lItem : String;

begin
  Log(AName);
  List.Clear;
  for lItem in AItems do
    List.Add(lItem);
  Result:=List.Count;
end;


class function TCountingEngine.Description : string;

begin
  Result:='Counting test engine';
end;


class function TCountingEngine.DBType : String;

begin
  Result:='Counting';
end;


class function TCountingEngine.EngineCapabilities : TFPDDEngineCapabilities;

begin
  Result:=GCaps;
end;


function TCountingEngine.Connect(const AConnectString : String) : Boolean;

begin
  Result:=True;
end;


procedure TCountingEngine.Disconnect;

begin
end;


function TCountingEngine.GetTableList(List : TStrings) : Integer;

begin
  Result:=FillList('GetTableList',List,['T1','T2']);
end;


function TCountingEngine.GetObjectList(ASchemaType : TSchemaType; AList : TSqlObjectIdentifierList) : Integer;

begin
  Result:=0;
end;


function TCountingEngine.ImportFields(Table : TDDTableDef) : Integer;

begin
  Log('ImportFields');
  Result:=0;
end;


function TCountingEngine.ImportIndexes(Table : TDDTableDef) : Integer;

begin
  Log('ImportIndexes');
  Result:=0;
end;


function TCountingEngine.ImportForeignKeys(Table : TDDTableDef) : Integer;

begin
  Log('ImportForeignKeys');
  Result:=0;
end;


function TCountingEngine.ImportCheckConstraints(Table : TDDTableDef) : Integer;

begin
  Log('ImportCheckConstraints');
  Result:=0;
end;


function TCountingEngine.ImportUniqueConstraints(Table : TDDTableDef) : Integer;

begin
  Log('ImportUniqueConstraints');
  Result:=0;
end;


function TCountingEngine.GetDomainList(List : TStrings) : Integer;

begin
  Result:=FillList('GetDomainList',List,['D1']);
end;


function TCountingEngine.ImportDomains(Domains : TDDDomainDefs; List : TStrings; UpdateExisting : Boolean) : Integer;

begin
  Log('ImportDomains');
  Result:=0;
end;


function TCountingEngine.GetSequenceList(List : TStrings) : Integer;

begin
  Result:=FillList('GetSequenceList',List,['S1']);
end;


function TCountingEngine.ImportSequences(Sequences : TDDSequenceDefs; List : TStrings; UpdateExisting : Boolean) : Integer;

begin
  Log('ImportSequences');
  Result:=0;
end;


function TCountingEngine.GetSchemaList(List : TStrings) : Integer;

begin
  Result:=FillList('GetSchemaList',List,['SCH1']);
end;


function TCountingEngine.ImportSchemas(Schemas : TDDSchemaDefs; List : TStrings; UpdateExisting : Boolean) : Integer;

begin
  Log('ImportSchemas');
  Result:=0;
end;


function TCountingEngine.GetUserTypeList(List : TStrings) : Integer;

begin
  Result:=FillList('GetUserTypeList',List,['UT1']);
end;


function TCountingEngine.ImportUserTypes(UserTypes : TDDUserTypeDefs; List : TStrings; UpdateExisting : Boolean) : Integer;

begin
  Log('ImportUserTypes');
  Result:=0;
end;


function TCountingEngine.GetExceptionList(List : TStrings) : Integer;

begin
  Result:=FillList('GetExceptionList',List,['E1']);
end;


function TCountingEngine.ImportExceptions(Exceptions : TDDExceptionDefs; List : TStrings; UpdateExisting : Boolean) : Integer;

begin
  Log('ImportExceptions');
  Result:=0;
end;


function TCountingEngine.GetViewList(List : TStrings) : Integer;

begin
  Result:=FillList('GetViewList',List,['V1']);
end;


function TCountingEngine.ImportViews(Views : TDDViewDefs; List : TStrings; UpdateExisting : Boolean) : Integer;

begin
  Log('ImportViews');
  Result:=0;
end;


function TCountingEngine.GetProcedureList(List : TStrings) : Integer;

begin
  Result:=FillList('GetProcedureList',List,['P1']);
end;


function TCountingEngine.ImportProcedures(Procedures : TDDProcedureDefs; List : TStrings; UpdateExisting : Boolean) : Integer;

begin
  Log('ImportProcedures');
  Result:=0;
end;


function TCountingEngine.GetTriggerList(List : TStrings) : Integer;

begin
  Result:=FillList('GetTriggerList',List,['TR1']);
end;


function TCountingEngine.ImportTriggers(Triggers : TDDTriggerDefs; List : TStrings; UpdateExisting : Boolean) : Integer;

begin
  Log('ImportTriggers');
  Result:=0;
end;


function TCountingEngine.GetRoleList(List : TStrings) : Integer;

begin
  Result:=FillList('GetRoleList',List,['R1']);
end;


function TCountingEngine.ImportRoles(Roles : TDDRoleDefs; List : TStrings; UpdateExisting : Boolean) : Integer;

begin
  Log('ImportRoles');
  Result:=0;
end;


function TCountingEngine.ImportGrants(Grants : TDDGrantDefs; List : TStrings; UpdateExisting : Boolean) : Integer;

begin
  Log('ImportGrants');
  Result:=0;
end;


{ ---------------------------------------------------------------------
  TBareEngine
  ---------------------------------------------------------------------}

class function TBareEngine.Description : string;

begin
  Result:='Bare test engine';
end;


class function TBareEngine.DBType : String;

begin
  Result:='Bare';
end;


function TBareEngine.Connect(const AConnectString : String) : Boolean;

begin
  Result:=True;
end;


procedure TBareEngine.Disconnect;

begin
end;


function TBareEngine.GetTableList(List : TStrings) : Integer;

begin
  List.Clear;
  Result:=0;
end;


function TBareEngine.GetObjectList(ASchemaType : TSchemaType; AList : TSqlObjectIdentifierList) : Integer;

begin
  Result:=0;
end;


function TBareEngine.ImportFields(Table : TDDTableDef) : Integer;

begin
  Result:=0;
end;


function TBareEngine.ImportIndexes(Table : TDDTableDef) : Integer;

begin
  Result:=0;
end;


{ ---------------------------------------------------------------------
  TFlagConnection, TTestSQLDBEngine
  ---------------------------------------------------------------------}

destructor TFlagConnection.Destroy;

begin
  GConnectionDestroyed:=True;
  inherited Destroy;
end;


function TTestSQLDBEngine.CreateConnection(AConnectString : String) : TSQLConnection;

begin
  Result:=TSQLConnector.Create(Self);
end;


class function TTestSQLDBEngine.Description : string;

begin
  Result:='SQLDB test engine';
end;


class function TTestSQLDBEngine.DBType : String;

begin
  Result:='SQLDBTest';
end;


{ ---------------------------------------------------------------------
  TDDModelTestCase
  ---------------------------------------------------------------------}

procedure TDDModelTestCase.SetUp;

begin
  inherited SetUp;
  FDD:=TFPDataDictionary.Create;
end;


procedure TDDModelTestCase.TearDown;

begin
  FreeAndNil(FDD);
  inherited TearDown;
end;


procedure TDDModelTestCase.FillProps(AObject : TObject; ASeed : Integer);

var
  lList : PPropList;
  lCount, I : Integer;
  lInfo : PPropInfo;
  lTypeData : PTypeData;
  lObj : TObject;

begin
  lCount:=GetPropList(AObject,lList);
  try
    for I:=0 to lCount-1 do
      begin
      lInfo:=lList^[I];
      if (lInfo^.SetProc=nil) and (lInfo^.PropType^.Kind<>tkClass) then
        continue;
      case lInfo^.PropType^.Kind of
        tkAString, tkSString, tkLString, tkUString :
          SetStrProp(AObject,lInfo,lInfo^.Name+' '+IntToStr(ASeed)+' '+SMultiLine);
        tkInteger :
          SetOrdProp(AObject,lInfo,1000+ASeed*10+I);
        tkInt64 :
          SetInt64Prop(AObject,lInfo,Int64(5000000000)+ASeed*10+I);
        tkBool :
          SetOrdProp(AObject,lInfo,Ord(GetOrdProp(AObject,lInfo)=0));
        tkEnumeration :
          begin
          lTypeData:=GetTypeData(lInfo^.PropType);
          SetOrdProp(AObject,lInfo,lTypeData^.MinValue+((GetOrdProp(AObject,lInfo)-lTypeData^.MinValue+1+ASeed) mod (lTypeData^.MaxValue-lTypeData^.MinValue+1)));
          end;
        tkSet :
          SetOrdProp(AObject,lInfo,1 shl (ASeed mod 2));
        tkClass :
          begin
          lObj:=GetObjectProp(AObject,lInfo);
          if lObj is TStrings then
            TStrings(lObj).Text:='value'+IntToStr(ASeed)+'a'#10'value'+IntToStr(ASeed)+'b';
          end;
      else
        ;
      end;
      end;
  finally
    FreeMem(lList);
  end;
end;


procedure TDDModelTestCase.AssertSameCollection(const APath : String; AExpected, AActual : TCollection);

var
  I : Integer;

begin
  AssertNotNull(APath+': expected collection',AExpected);
  AssertNotNull(APath+': actual collection',AActual);
  AssertEquals(APath+': item count',AExpected.Count,AActual.Count);
  for I:=0 to AExpected.Count-1 do
    AssertSameObject(APath+'['+IntToStr(I)+']',AExpected.Items[I],AActual.Items[I]);
end;


procedure TDDModelTestCase.AssertSameObject(const APath : String; AExpected, AActual : TObject);

var
  lList : PPropList;
  lCount, I : Integer;
  lInfo : PPropInfo;
  lPath : String;
  lExp, lAct : TObject;
  lEDD, lADD : TFPDataDictionary;
  lETD, lATD : TDDTableDef;

begin
  AssertNotNull(APath+': expected object',AExpected);
  AssertNotNull(APath+': actual object',AActual);
  AssertEquals(APath+': class',AExpected.ClassName,AActual.ClassName);
  lCount:=GetPropList(AExpected,lList);
  try
    for I:=0 to lCount-1 do
      begin
      lInfo:=lList^[I];
      lPath:=APath+'.'+lInfo^.Name;
      case lInfo^.PropType^.Kind of
        tkAString, tkSString, tkLString, tkUString :
          AssertEquals(lPath,GetStrProp(AExpected,lInfo),GetStrProp(AActual,lInfo));
        tkInteger, tkBool, tkEnumeration, tkSet, tkChar, tkWChar :
          AssertEquals(lPath,GetOrdProp(AExpected,lInfo),GetOrdProp(AActual,lInfo));
        tkInt64, tkQWord :
          AssertEquals(lPath,GetInt64Prop(AExpected,lInfo),GetInt64Prop(AActual,lInfo));
        tkFloat :
          AssertEquals(lPath,GetFloatProp(AExpected,lInfo),GetFloatProp(AActual,lInfo),1e-9);
        tkClass :
          begin
          lExp:=GetObjectProp(AExpected,lInfo);
          lAct:=GetObjectProp(AActual,lInfo);
          if lExp is TStrings then
            AssertEquals(lPath,TStrings(lExp).Text,TStrings(lAct).Text)
          else if lExp is TCollection then
            AssertSameCollection(lPath,TCollection(lExp),TCollection(lAct));
          end;
      else
        ;
      end;
      end;
  finally
    FreeMem(lList);
  end;
  if AExpected is TDDTableDef then
    begin
    lETD:=TDDTableDef(AExpected);
    lATD:=TDDTableDef(AActual);
    AssertSameCollection(APath+'.Fields',lETD.Fields,lATD.Fields);
    AssertSameCollection(APath+'.Indexes',lETD.Indexes,lATD.Indexes);
    AssertSameCollection(APath+'.ForeignKeys',lETD.ForeignKeys,lATD.ForeignKeys);
    AssertSameCollection(APath+'.CheckConstraints',lETD.CheckConstraints,lATD.CheckConstraints);
    AssertSameCollection(APath+'.UniqueConstraints',lETD.UniqueConstraints,lATD.UniqueConstraints);
    end
  else if AExpected is TDDViewDef then
    AssertSameCollection(APath+'.Fields',TDDViewDef(AExpected).Fields,TDDViewDef(AActual).Fields)
  else if AExpected is TDDProcedureDef then
    AssertSameCollection(APath+'.Params',TDDProcedureDef(AExpected).Params,TDDProcedureDef(AActual).Params)
  else if AExpected is TDDUserTypeDef then
    AssertSameCollection(APath+'.Fields',TDDUserTypeDef(AExpected).Fields,TDDUserTypeDef(AActual).Fields)
  else if AExpected is TFPDataDictionary then
    begin
    lEDD:=TFPDataDictionary(AExpected);
    lADD:=TFPDataDictionary(AActual);
    AssertSameCollection(APath+'.Schemas',lEDD.Schemas,lADD.Schemas);
    AssertSameCollection(APath+'.Domains',lEDD.Domains,lADD.Domains);
    AssertSameCollection(APath+'.UserTypes',lEDD.UserTypes,lADD.UserTypes);
    AssertSameCollection(APath+'.Sequences',lEDD.Sequences,lADD.Sequences);
    AssertSameCollection(APath+'.Exceptions',lEDD.Exceptions,lADD.Exceptions);
    AssertSameCollection(APath+'.Tables',lEDD.Tables,lADD.Tables);
    AssertSameCollection(APath+'.Views',lEDD.Views,lADD.Views);
    AssertSameCollection(APath+'.Procedures',lEDD.Procedures,lADD.Procedures);
    AssertSameCollection(APath+'.Triggers',lEDD.Triggers,lADD.Triggers);
    AssertSameCollection(APath+'.Roles',lEDD.Roles,lADD.Roles);
    AssertSameCollection(APath+'.Grants',lEDD.Grants,lADD.Grants);
    end;
end;


procedure TDDModelTestCase.BuildFullDictionary(ADD : TFPDataDictionary);

var
  lTD : TDDTableDef;
  lFD : TDDFieldDef;
  lID : TDDIndexDef;
  lFK : TDDForeignKeyDef;
  lCK : TDDCheckConstraintDef;
  lUQ : TDDUniqueConstraintDef;
  lSeq : TDDSequenceDef;
  lDom : TDDDomainDef;
  lSch : TDDSchemaDef;
  lView : TDDViewDef;
  lProc : TDDProcedureDef;
  lParam : TDDProcedureParamDef;
  lTrig : TDDTriggerDef;
  lExc : TDDExceptionDef;
  lRole : TDDRoleDef;
  lGrant : TDDGrantDef;
  lUT : TDDUserTypeDef;
  I : Integer;

begin
  FillProps(ADD,1);
  ADD.DataDictionaryName:='full';
  ADD.SourceDialect:='Firebird';
  ADD.SourceVersion:='3.0';
  lSch:=ADD.Schemas.AddSchema('');
  FillProps(lSch,2);
  lSch.SchemaName:='SALES';
  lDom:=ADD.Domains.AddDomain('');
  FillProps(lDom,3);
  lDom.DomainName:='D_NAME';
  lDom.FieldType:=ftString;
  lUT:=ADD.UserTypes.AddUserType('');
  FillProps(lUT,4);
  lUT.TypeName:='MOOD';
  lUT.Kind:=utEnum;
  lUT:=ADD.UserTypes.AddUserType('');
  FillProps(lUT,5);
  lUT.TypeName:='ADDRESS';
  lUT.Kind:=utComposite;
  lFD:=lUT.Fields.AddField('');
  FillProps(lFD,6);
  lFD.FieldName:='STREET';
  lFD.FieldType:=ftString;
  lFD.DomainName:='';
  lSeq:=ADD.Sequences.AddSequence('');
  FillProps(lSeq,7);
  lSeq.SequenceName:='SEQ_CUSTOMER';
  lExc:=ADD.Exceptions.AddException('');
  FillProps(lExc,8);
  lExc.ExceptionName:='E_NOT_FOUND';
  for I:=1 to 2 do
    begin
    lTD:=ADD.Tables.AddTable('');
    FillProps(lTD,10*I);
    lTD.TableName:='TABLE'+IntToStr(I);
    lFD:=lTD.AddField('');
    FillProps(lFD,10*I+1);
    lFD.FieldName:='ID';
    lFD.FieldType:=ftBCD;
    lFD.DomainName:='';
    lFD:=lTD.AddField('');
    FillProps(lFD,10*I+2);
    lFD.FieldName:='NAME';
    lFD.FieldType:=ftString;
    lFD.DomainName:='D_NAME';
    lID:=lTD.Indexes.AddIndex('');
    FillProps(lID,10*I+3);
    lID.IndexName:='IDX_T'+IntToStr(I);
    lCK:=lTD.CheckConstraints.AddCheckConstraint('');
    FillProps(lCK,10*I+4);
    lCK.ConstraintName:='CK_T'+IntToStr(I);
    lUQ:=lTD.UniqueConstraints.AddUniqueConstraint('');
    FillProps(lUQ,10*I+5);
    lUQ.ConstraintName:='UQ_T'+IntToStr(I);
    end;
  lFK:=lTD.ForeignKeys.AddForeignKey('');
  FillProps(lFK,30);
  lFK.KeyName:='FK_T2_T1';
  lFK.ReferencesTable:='TABLE1';
  lView:=ADD.Views.AddView('');
  FillProps(lView,40);
  lView.ViewName:='V_CUSTOMER';
  lFD:=lView.Fields.AddField('');
  FillProps(lFD,41);
  lFD.FieldName:='ID';
  lFD.FieldType:=ftInteger;
  lFD.DomainName:='';
  for I:=1 to 2 do
    begin
    lProc:=ADD.Procedures.AddProcedure('');
    FillProps(lProc,50+I);
    lProc.ProcedureName:='PROC'+IntToStr(I);
    lParam:=lProc.Params.AddParam('');
    FillProps(lParam,55+I);
    lParam.ParamName:='P_ID';
    lParam:=lProc.Params.AddParam('');
    FillProps(lParam,57+I);
    lParam.ParamName:='P_NAME';
    end;
  lTrig:=ADD.Triggers.AddTrigger('');
  FillProps(lTrig,60);
  lTrig.TriggerName:='TR_T1_BI';
  lTrig.TableName:='TABLE1';
  lTrig:=ADD.Triggers.AddTrigger('');
  FillProps(lTrig,61);
  lTrig.TriggerName:='TR_CONNECT';
  lTrig.TableName:='';
  lRole:=ADD.Roles.AddRole('');
  FillProps(lRole,70);
  lRole.RoleName:='R_READER';
  lGrant:=ADD.Grants.AddGrant(otTable,'TABLE1','R_READER');
  FillProps(lGrant,80);
  lGrant.ObjectType:=otTable;
  lGrant.ObjectName:='TABLE1';
  lGrant.Grantee:='R_READER';
  lGrant:=ADD.Grants.AddGrant(otProcedureDef,'PROC1','PUBLIC');
  FillProps(lGrant,81);
  lGrant.ObjectType:=otProcedureDef;
  lGrant.ObjectName:='PROC1';
  lGrant.Grantee:='PUBLIC';
end;


{ ---------------------------------------------------------------------
  TTestDDObjects
  ---------------------------------------------------------------------}

procedure TTestDDObjects.TestTables;

var
  lTD : TDDTableDef;

begin
  lTD:=DD.Tables.AddTable('CUSTOMER');
  AssertEquals('Table count',1,DD.Tables.Count);
  AssertSame('Find table',lTD,DD.Tables.FindTable('customer'));
  AssertEquals('IndexOf table',0,DD.Tables.IndexOfTable('CUSTOMER'));
  AssertSame('TableByName',lTD,DD.Tables.TableByName('Customer'));
  AssertSame('Table knows dictionary',DD,lTD.DataDictionary);
  AssertEquals('Generated name','NewTable1',DD.Tables.AddTable('').TableName);
  lTD.Free;
  AssertNull('Deleted table not found',DD.Tables.FindTable('CUSTOMER'));
  AssertEquals('IndexOf deleted table',-1,DD.Tables.IndexOfTable('CUSTOMER'));
end;


procedure TTestDDObjects.TestFields;

var
  lTD : TDDTableDef;
  lFD : TDDFieldDef;

begin
  lTD:=DD.Tables.AddTable('CUSTOMER');
  lFD:=lTD.AddField('ID');
  AssertSame('Find field',lFD,lTD.Fields.FindField('id'));
  AssertSame('FieldByName',lFD,lTD.Fields.FieldByName('ID'));
  AssertEquals('Field table name','CUSTOMER',lTD.Fields.TableName);
  lFD.Free;
  AssertNull('Deleted field',lTD.Fields.FindField('ID'));
end;


procedure TTestDDObjects.TestIndexes;

var
  lTD : TDDTableDef;
  lID : TDDIndexDef;

begin
  lTD:=DD.Tables.AddTable('CUSTOMER');
  lID:=lTD.Indexes.AddIndex('IDX_1');
  AssertSame('Find index',lID,lTD.Indexes.FindIndex('idx_1'));
  AssertEquals('IndexOfIndex',0,lTD.Indexes.IndexOfIndex('IDX_1'));
  AssertSame('IndexByName',lID,lTD.Indexes.IndexByName('IDX_1'));
  lID.Free;
  AssertNull('Deleted index',lTD.Indexes.FindIndex('IDX_1'));
end;


procedure TTestDDObjects.TestForeignKeys;

var
  lTD : TDDTableDef;
  lFK, lFK2 : TDDForeignKeyDef;

begin
  lTD:=DD.Tables.AddTable('ORDERS');
  AssertTrue('Foreign keys are a table collection',lTD.ForeignKeys is TDDTableCollection);
  AssertSame('FK collection knows table',lTD,lTD.ForeignKeys.TableDef);
  AssertEquals('FK table name','ORDERS',lTD.ForeignKeys.TableName);
  lFK:=lTD.ForeignKeys.AddForeignKeyDef('FK_1');
  AssertSame('FindForeignKey',lFK,lTD.ForeignKeys.FindForeignKey('fk_1'));
  AssertEquals('IndexOfForeignKey',0,lTD.ForeignKeys.IndexOfForeignKey('FK_1'));
  AssertSame('ForeignKeyByName',lFK,lTD.ForeignKeys.ForeignKeyByName('FK_1'));
  lFK2:=lTD.ForeignKeys.AddForeignKey('FK_2');
  AssertSame('AddForeignKey',lFK2,lTD.ForeignKeys.FindForeignKey('FK_2'));
  try
    lTD.ForeignKeys.AddForeignKey('fk_2');
    Fail('Duplicate foreign key raises');
  except
    on E : EDataDict do ;
  end;
  AssertSame('Dictionary through FK collection',DD,lTD.ForeignKeys.DataDictionary);
  lTD.TableName:='ORDERS2';
  AssertEquals('FK table name follows table','ORDERS2',lTD.ForeignKeys.TableName);
  lFK.Free;
  AssertNull('Deleted FK',lTD.ForeignKeys.FindForeignKey('FK_1'));
  try
    lTD.ForeignKeys.ForeignKeyByName('FK_1');
    Fail('ForeignKeyByName of unknown key raises');
  except
    on E : EDataDict do ;
  end;
end;


procedure TTestDDObjects.TestCheckConstraints;

var
  lTD : TDDTableDef;
  lCK : TDDCheckConstraintDef;

begin
  lTD:=DD.Tables.AddTable('T');
  lCK:=lTD.CheckConstraints.AddCheckConstraint('CK_1');
  lCK.Expression:='A > 0';
  AssertSame('Collection knows table',lTD,lTD.CheckConstraints.TableDef);
  AssertSame('FindCheckConstraint',lCK,lTD.CheckConstraints.FindCheckConstraint('ck_1'));
  AssertEquals('IndexOfCheckConstraint',0,lTD.CheckConstraints.IndexOfCheckConstraint('CK_1'));
  AssertSame('CheckConstraintByName',lCK,lTD.CheckConstraints.CheckConstraintByName('CK_1'));
  AssertEquals('Generated name','NewCheck1',lTD.CheckConstraints.AddCheckConstraint('').ConstraintName);
  lCK.Free;
  AssertNull('Deleted check',lTD.CheckConstraints.FindCheckConstraint('CK_1'));
  try
    lTD.CheckConstraints.AddCheckConstraint('NewCheck1');
    Fail('Duplicate check constraint raises');
  except
    on E : EDataDict do ;
  end;
end;


procedure TTestDDObjects.TestUniqueConstraints;

var
  lTD : TDDTableDef;
  lUQ : TDDUniqueConstraintDef;

begin
  lTD:=DD.Tables.AddTable('T');
  lUQ:=lTD.UniqueConstraints.AddUniqueConstraint('UQ_1');
  lUQ.Fields:='A;B';
  AssertSame('FindUniqueConstraint',lUQ,lTD.UniqueConstraints.FindUniqueConstraint('uq_1'));
  AssertEquals('IndexOfUniqueConstraint',0,lTD.UniqueConstraints.IndexOfUniqueConstraint('UQ_1'));
  AssertSame('UniqueConstraintByName',lUQ,lTD.UniqueConstraints.UniqueConstraintByName('UQ_1'));
  lUQ.Free;
  AssertNull('Deleted unique',lTD.UniqueConstraints.FindUniqueConstraint('UQ_1'));
end;


procedure TTestDDObjects.TestSequences;

var
  lSeq : TDDSequenceDef;

begin
  lSeq:=DD.Sequences.AddSequence('S1');
  lSeq.StartValue:=Int64(10000000000);
  lSeq.Increment:=Int64(-3000000000);
  AssertEquals('Int64 start',Int64(10000000000),lSeq.StartValue);
  AssertEquals('Int64 increment',Int64(-3000000000),lSeq.Increment);
  AssertSame('FindSequence',lSeq,DD.Sequences.FindSequence('s1'));
  AssertSame('SequenceByName',lSeq,DD.Sequences.SequenceByName('S1'));
  lSeq.Free;
  AssertNull('Deleted sequence',DD.Sequences.FindSequence('S1'));
end;


procedure TTestDDObjects.TestDomains;

var
  lDom : TDDDomainDef;

begin
  lDom:=DD.Domains.AddDomain('D1');
  AssertSame('FindDomain',lDom,DD.Domains.FindDomain('d1'));
  AssertSame('DomainByName',lDom,DD.Domains.DomainByName('D1'));
  lDom.Free;
  AssertNull('Deleted domain',DD.Domains.FindDomain('D1'));
end;


procedure TTestDDObjects.TestSchemas;

var
  lSch : TDDSchemaDef;

begin
  lSch:=DD.Schemas.AddSchema('SALES');
  AssertSame('Schemas know dictionary',DD,DD.Schemas.DataDictionary);
  AssertSame('FindSchema',lSch,DD.Schemas.FindSchema('sales'));
  AssertEquals('IndexOfSchema',0,DD.Schemas.IndexOfSchema('SALES'));
  AssertSame('SchemaByName',lSch,DD.Schemas.SchemaByName('SALES'));
  AssertSame('Default property',lSch,DD.Schemas[0]);
  AssertEquals('Generated name','NewSchema1',DD.Schemas.AddSchema('').SchemaName);
  lSch.Free;
  AssertNull('Deleted schema',DD.Schemas.FindSchema('SALES'));
  try
    DD.Schemas.SchemaByName('SALES');
    Fail('SchemaByName of unknown schema raises');
  except
    on E : EDataDict do ;
  end;
end;


procedure TTestDDObjects.TestViews;

var
  lView : TDDViewDef;

begin
  lView:=DD.Views.AddView('V1');
  lView.Source:='SELECT 1 FROM RDB$DATABASE';
  lView.Fields.AddField('ONE');
  AssertSame('FindView',lView,DD.Views.FindView('v1'));
  AssertEquals('IndexOfView',0,DD.Views.IndexOfView('V1'));
  AssertSame('ViewByName',lView,DD.Views.ViewByName('V1'));
  AssertEquals('View field',1,lView.Fields.Count);
  AssertEquals('View fields named after view','V1',lView.Fields.TableName);
  lView.Free;
  AssertNull('Deleted view',DD.Views.FindView('V1'));
  try
    DD.Views.AddView('X');
    DD.Views.AddView('x');
    Fail('Duplicate view raises');
  except
    on E : EDataDict do ;
  end;
end;


procedure TTestDDObjects.TestProcedures;

var
  lProc : TDDProcedureDef;

begin
  lProc:=DD.Procedures.AddProcedure('P1');
  lProc.Kind:=pkFunction;
  AssertSame('FindProcedure',lProc,DD.Procedures.FindProcedure('p1'));
  AssertEquals('IndexOfProcedure',0,DD.Procedures.IndexOfProcedure('P1'));
  AssertSame('ProcedureByName',lProc,DD.Procedures.ProcedureByName('P1'));
  lProc.Free;
  AssertNull('Deleted procedure',DD.Procedures.FindProcedure('P1'));
  try
    DD.Procedures.AddProcedure('X');
    DD.Procedures.AddProcedure('X');
    Fail('Duplicate procedure raises unless allowed');
  except
    on E : EDataDict do ;
  end;
end;


procedure TTestDDObjects.TestProcedureOverload;

var
  lP1, lP2, lLoaded : TFPDataDictionary;
  lFN : String;

begin
  lP1:=nil;
  lLoaded:=nil;
  lFN:=GetTempFileName;
  try
    lP1:=TFPDataDictionary.Create;
    lP1.DataDictionaryName:='overloads';
    lP1.Procedures.AddProcedure('F').Params.AddParam('A').FieldType:=ftInteger;
    lP1.Procedures.AddProcedure('F',True).Params.AddParam('A').FieldType:=ftString;
    AssertEquals('Overloads allowed',2,lP1.Procedures.Count);
    lP1.SaveToFile(lFN,False);
    lLoaded:=TFPDataDictionary.Create;
    lLoaded.LoadFromFile(lFN);
    AssertEquals('Both overloads saved',2,lLoaded.Procedures.Count);
    AssertEquals('First overload name','F',lLoaded.Procedures[0].ProcedureName);
    AssertEquals('Second overload name','F',lLoaded.Procedures[1].ProcedureName);
    AssertTrue('First overload param',ftInteger=lLoaded.Procedures[0].Params[0].FieldType);
    AssertTrue('Second overload param',ftString=lLoaded.Procedures[1].Params[0].FieldType);
    lP2:=lLoaded;
    AssertSameObject('Overloads',lP1,lP2);
  finally
    lP1.Free;
    lLoaded.Free;
    DeleteFile(lFN);
  end;
end;


procedure TTestDDObjects.TestProcedureParams;

var
  lProc : TDDProcedureDef;
  lParam : TDDProcedureParamDef;

begin
  lProc:=DD.Procedures.AddProcedure('P1');
  lParam:=lProc.Params.AddParam('A');
  lParam.Direction:=pdOut;
  AssertSame('FindParam',lParam,lProc.Params.FindParam('a'));
  AssertEquals('IndexOfParam',0,lProc.Params.IndexOfParam('A'));
  AssertSame('ParamByName',lParam,lProc.Params.ParamByName('A'));
  AssertSame('Params know procedure',lProc,lProc.Params.ProcedureDef);
  lParam.Free;
  AssertNull('Deleted param',lProc.Params.FindParam('A'));
end;


procedure TTestDDObjects.TestTriggers;

var
  lTrig : TDDTriggerDef;

begin
  lTrig:=DD.Triggers.AddTrigger('TR1','T1');
  lTrig.Events:=[teInsert,teUpdate];
  lTrig.Timing:=trBefore;
  AssertEquals('Trigger table','T1',lTrig.TableName);
  AssertSame('FindTrigger',lTrig,DD.Triggers.FindTrigger('tr1'));
  AssertSame('FindTrigger with table',lTrig,DD.Triggers.FindTrigger('TR1','t1'));
  AssertNull('FindTrigger with other table',DD.Triggers.FindTrigger('TR1','T2'));
  AssertEquals('IndexOfTrigger',0,DD.Triggers.IndexOfTrigger('TR1'));
  AssertSame('TriggerByName',lTrig,DD.Triggers.TriggerByName('TR1'));
  AssertNotNull('Same name on other table allowed',DD.Triggers.AddTrigger('TR1','T2'));
  try
    DD.Triggers.AddTrigger('TR1','T1');
    Fail('Duplicate trigger on same table raises');
  except
    on E : EDataDict do ;
  end;
  lTrig.Free;
  AssertNull('Deleted trigger',DD.Triggers.FindTrigger('TR1','T1'));
end;


procedure TTestDDObjects.TestTableTriggers;

var
  lT1, lT2 : TDDTableDef;

begin
  lT1:=DD.Tables.AddTable('T1');
  lT2:=DD.Tables.AddTable('T2');
  DD.Triggers.AddTrigger('TR_A','T1');
  DD.Triggers.AddTrigger('TR_B','t1');
  DD.Triggers.AddTrigger('TR_C','T2');
  DD.Triggers.AddTrigger('TR_DB','');
  AssertEquals('T1 triggers',2,lT1.Triggers.Count);
  AssertEquals('T1 first trigger','TR_A',lT1.Triggers[0].TriggerName);
  AssertEquals('T1 second trigger','TR_B',lT1.Triggers[1].TriggerName);
  AssertEquals('T2 triggers',1,lT2.Triggers.Count);
  DD.Triggers.FindTrigger('TR_C').Free;
  AssertEquals('T2 triggers after delete',0,lT2.Triggers.Count);
end;


procedure TTestDDObjects.TestExceptions;

var
  lExc : TDDExceptionDef;

begin
  lExc:=DD.Exceptions.AddException('E1');
  lExc.Message:='Not found';
  AssertSame('FindException',lExc,DD.Exceptions.FindException('e1'));
  AssertEquals('IndexOfException',0,DD.Exceptions.IndexOfException('E1'));
  AssertSame('ExceptionByName',lExc,DD.Exceptions.ExceptionByName('E1'));
  lExc.Free;
  AssertNull('Deleted exception',DD.Exceptions.FindException('E1'));
end;


procedure TTestDDObjects.TestRoles;

var
  lRole : TDDRoleDef;

begin
  lRole:=DD.Roles.AddRole('R1');
  AssertSame('FindRole',lRole,DD.Roles.FindRole('r1'));
  AssertEquals('IndexOfRole',0,DD.Roles.IndexOfRole('R1'));
  AssertSame('RoleByName',lRole,DD.Roles.RoleByName('R1'));
  lRole.Free;
  AssertNull('Deleted role',DD.Roles.FindRole('R1'));
end;


procedure TTestDDObjects.TestGrants;

var
  lG1, lG2 : TDDGrantDef;

begin
  lG1:=DD.Grants.AddGrant(otTable,'T1','R1');
  lG1.Privileges:=[gpSelect,gpUpdate];
  lG2:=DD.Grants.AddGrant(otProcedureDef,'P1','R1');
  lG2.Privileges:=[gpExecute];
  AssertEquals('Grant object type',Ord(otTable),Ord(lG1.ObjectType));
  AssertEquals('Grant object','T1',lG1.ObjectName);
  AssertEquals('Grant grantee','R1',lG1.Grantee);
  AssertSame('FindGrant',lG1,DD.Grants.FindGrant(otTable,'t1','r1'));
  AssertSame('FindGrant procedure',lG2,DD.Grants.FindGrant(otProcedureDef,'P1','R1'));
  AssertNull('FindGrant other type',DD.Grants.FindGrant(otViewDef,'T1','R1'));
  AssertEquals('IndexOfGrant',1,DD.Grants.IndexOfGrant(otProcedureDef,'P1','R1'));
  lG1.Free;
  AssertNull('Deleted grant',DD.Grants.FindGrant(otTable,'T1','R1'));
end;


procedure TTestDDObjects.TestUserTypes;

var
  lUT : TDDUserTypeDef;

begin
  lUT:=DD.UserTypes.AddUserType('MOOD');
  lUT.Kind:=utEnum;
  lUT.Values.Add('happy');
  lUT.Values.Add('sad');
  AssertSame('FindUserType',lUT,DD.UserTypes.FindUserType('mood'));
  AssertEquals('IndexOfUserType',0,DD.UserTypes.IndexOfUserType('MOOD'));
  AssertSame('UserTypeByName',lUT,DD.UserTypes.UserTypeByName('MOOD'));
  AssertEquals('Values',2,lUT.Values.Count);
  lUT.Free;
  AssertNull('Deleted user type',DD.UserTypes.FindUserType('MOOD'));
end;


procedure TTestDDObjects.TestDuplicateDomain;

begin
  DD.Domains.AddDomain('D1');
  try
    DD.Domains.AddDomain('d1');
    Fail('Duplicate domain raises');
  except
    on E : EDataDict do ;
  end;
end;


procedure TTestDDObjects.TestDuplicateSequence;

begin
  DD.Sequences.AddSequence('S1');
  try
    DD.Sequences.AddSequence('S1');
    Fail('Duplicate sequence raises');
  except
    on E : EDataDict do ;
  end;
end;


procedure TTestDDObjects.TestDomainResolution;

var
  lDom : TDDDomainDef;
  lFD : TDDFieldDef;

begin
  lDom:=DD.Domains.AddDomain('D_REQ');
  lDom.Required:=True;
  lFD:=DD.Tables.AddTable('T').AddField('F');
  lFD.DomainName:='D_REQ';
  AssertSame('Domain resolved',lDom,lFD.Domain);
  AssertTrue('Required through domain',lFD.FieldIsRequired);
  lFD.DomainName:='D_UNKNOWN';
  AssertNull('Unknown domain not resolved',lFD.Domain);
  AssertEquals('Unknown domain name kept','D_UNKNOWN',lFD.DomainName);
  try
    lFD.FieldIsRequired;
    Fail('Unknown domain raises when it must be resolved');
  except
    on E : EDataDict do ;
  end;
end;


procedure TTestDDObjects.TestNewProperties;

var
  lTD : TDDTableDef;
  lFD : TDDFieldDef;
  lID : TDDIndexDef;
  lFK : TDDForeignKeyDef;
  lSeq : TDDSequenceDef;
  lDom : TDDDomainDef;

begin
  DD.SourceDialect:='PostgreSQL';
  DD.SourceVersion:='16';
  lTD:=DD.Tables.AddTable('T');
  lTD.SchemaName:='public';
  lTD.Comment:='A table';
  lTD.Temporary:=tmpGlobalDeleteRows;
  lFD:=lTD.AddField('ID');
  lFD.DBTypeName:='bigint';
  lFD.IdentityKind:=ikAlways;
  lFD.IdentityStart:=10;
  lFD.IdentityIncrement:=5;
  lFD.SequenceName:='T_ID_SEQ';
  lFD.ComputedExpression:='A+B';
  lFD.ComputedStored:=True;
  lFD.Collation:='C';
  lFD.CharacterSet:='UTF8';
  lFD.Comment:='Key';
  lID:=lTD.Indexes.AddIndex('I');
  lID.WhereClause:='ID > 0';
  lID.IndexMethod:='btree';
  lID.ConstraintName:='PK_T';
  lID.Comment:='Index';
  lFK:=lTD.ForeignKeys.AddForeignKey('FK');
  lFK.OnDelete:=faCascade;
  lFK.OnUpdate:=faSetNull;
  lFK.Deferrable:=dfInitiallyDeferred;
  lFK.MatchType:='FULL';
  lFK.Comment:='FK';
  lSeq:=DD.Sequences.AddSequence('S');
  lSeq.MinValue:=1;
  lSeq.MaxValue:=High(Int64);
  lSeq.Cycle:=True;
  lSeq.CacheSize:=20;
  lSeq.OwnedByTable:='T';
  lSeq.OwnedByField:='ID';
  lSeq.Comment:='Seq';
  lDom:=DD.Domains.AddDomain('D');
  lDom.DefaultExpression:='0';
  lDom.Collation:='C';
  lDom.CharacterSet:='UTF8';
  lDom.Comment:='Dom';
  AssertEquals('Source dialect','PostgreSQL',DD.SourceDialect);
  AssertTrue('Identity kind',ikAlways=lFD.IdentityKind);
  AssertTrue('FK action',faCascade=lFK.OnDelete);
  AssertEquals('Sequence max',High(Int64),lSeq.MaxValue);
end;


procedure TTestDDObjects.TestIncludedFields;

var
  lTD : TDDTableDef;
  lID : TDDIndexDef;
  lLoaded : TFPDataDictionary;
  lFileName : String;

begin
  lTD:=DD.Tables.AddTable('T');
  lID:=lTD.Indexes.AddIndex('I');
  AssertEquals('No included fields by default','',lID.IncludedFields);
  lID.Fields:='A';
  lID.IncludedFields:='B;C';
  lFileName:=GetTempFileName(GetTempDir,'ddinc');
  lLoaded:=TFPDataDictionary.Create;
  try
    DD.SaveToFile(lFileName,False);
    lLoaded.LoadFromFile(lFileName);
    AssertEquals('Included fields after ini round trip','B;C',
      lLoaded.Tables.TableByName('T').Indexes.IndexByName('I').IncludedFields);
  finally
    lLoaded.Free;
    DeleteFile(lFileName);
  end;
end;


procedure TTestDDObjects.TestRoutineCharacteristics;

var
  lProc : TDDProcedureDef;
  lLoaded : TFPDataDictionary;
  lFileName : String;

begin
  lProc:=DD.Procedures.AddProcedure('P');
  AssertTrue('Default SQL security',lProc.SQLSecurity=sqsDefault);
  AssertTrue('Default data access',lProc.DataAccess=dacDefault);
  AssertTrue('Default volatility',lProc.Volatility=volDefault);
  lProc.SQLSecurity:=sqsInvoker;
  lProc.DataAccess:=dacReadsSQLData;
  lProc.Volatility:=volStable;
  lFileName:=GetTempFileName(GetTempDir,'ddproc');
  lLoaded:=TFPDataDictionary.Create;
  try
    DD.SaveToFile(lFileName,False);
    lLoaded.LoadFromFile(lFileName);
    lProc:=lLoaded.Procedures.ProcedureByName('P');
    AssertTrue('SQL security after ini round trip',lProc.SQLSecurity=sqsInvoker);
    AssertTrue('Data access after ini round trip',lProc.DataAccess=dacReadsSQLData);
    AssertTrue('Volatility after ini round trip',lProc.Volatility=volStable);
  finally
    lLoaded.Free;
    DeleteFile(lFileName);
  end;
end;


procedure TTestDDObjects.TestSequenceDataType;

var
  lSeq : TDDSequenceDef;
  lLoaded : TFPDataDictionary;
  lFileName : String;

begin
  lSeq:=DD.Sequences.AddSequence('S');
  AssertTrue('Database default type',lSeq.DataType=ftUnknown);
  lSeq.DataType:=ftSmallint;
  lFileName:=GetTempFileName(GetTempDir,'ddseq');
  lLoaded:=TFPDataDictionary.Create;
  try
    DD.SaveToFile(lFileName,False);
    lLoaded.LoadFromFile(lFileName);
    AssertTrue('Data type after ini round trip',lLoaded.Sequences.SequenceByName('S').DataType=ftSmallint);
  finally
    lLoaded.Free;
    DeleteFile(lFileName);
  end;
end;


{ ---------------------------------------------------------------------
  TTestDDAssign
  ---------------------------------------------------------------------}

procedure TTestDDAssign.CheckAssign(ASource, ADest : TPersistent);

begin
  ADest.Assign(ASource);
  AssertSameObject(ASource.ClassName,ASource,ADest);
end;


procedure TTestDDAssign.TestAssignField;

var
  lTD : TDDTableDef;
  lSrc : TDDFieldDef;

begin
  lTD:=DD.Tables.AddTable('T');
  lSrc:=lTD.AddField('A');
  FillProps(lSrc,1);
  lSrc.FieldType:=ftBCD;
  CheckAssign(lSrc,lTD.AddField('B'));
end;


procedure TTestDDAssign.TestAssignIndex;

var
  lTD : TDDTableDef;
  lSrc : TDDIndexDef;

begin
  lTD:=DD.Tables.AddTable('T');
  lSrc:=lTD.Indexes.AddIndex('A');
  FillProps(lSrc,1);
  CheckAssign(lSrc,lTD.Indexes.AddIndex('B'));
end;


procedure TTestDDAssign.TestAssignForeignKey;

var
  lTD : TDDTableDef;
  lSrc : TDDForeignKeyDef;

begin
  lTD:=DD.Tables.AddTable('T');
  lSrc:=lTD.ForeignKeys.AddForeignKey('A');
  FillProps(lSrc,1);
  CheckAssign(lSrc,lTD.ForeignKeys.AddForeignKey('B'));
end;


procedure TTestDDAssign.TestAssignCheckConstraint;

var
  lTD : TDDTableDef;
  lSrc : TDDCheckConstraintDef;

begin
  lTD:=DD.Tables.AddTable('T');
  lSrc:=lTD.CheckConstraints.AddCheckConstraint('A');
  FillProps(lSrc,1);
  CheckAssign(lSrc,DD.Tables.AddTable('T2').CheckConstraints.AddCheckConstraint('B'));
end;


procedure TTestDDAssign.TestAssignUniqueConstraint;

var
  lTD : TDDTableDef;
  lSrc : TDDUniqueConstraintDef;

begin
  lTD:=DD.Tables.AddTable('T');
  lSrc:=lTD.UniqueConstraints.AddUniqueConstraint('A');
  FillProps(lSrc,1);
  CheckAssign(lSrc,DD.Tables.AddTable('T2').UniqueConstraints.AddUniqueConstraint('B'));
end;


procedure TTestDDAssign.TestAssignSequence;

var
  lSrc : TDDSequenceDef;
  lOther : TFPDataDictionary;

begin
  lSrc:=DD.Sequences.AddSequence('A');
  FillProps(lSrc,1);
  lOther:=TFPDataDictionary.Create;
  try
    CheckAssign(lSrc,lOther.Sequences.AddSequence('B'));
  finally
    lOther.Free;
  end;
end;


procedure TTestDDAssign.TestAssignDomain;

var
  lSrc : TDDDomainDef;
  lOther : TFPDataDictionary;

begin
  lSrc:=DD.Domains.AddDomain('A');
  FillProps(lSrc,1);
  lOther:=TFPDataDictionary.Create;
  try
    CheckAssign(lSrc,lOther.Domains.AddDomain('B'));
  finally
    lOther.Free;
  end;
end;


procedure TTestDDAssign.TestAssignSchema;

var
  lSrc : TDDSchemaDef;
  lOther : TFPDataDictionary;

begin
  lSrc:=DD.Schemas.AddSchema('A');
  FillProps(lSrc,1);
  lOther:=TFPDataDictionary.Create;
  try
    CheckAssign(lSrc,lOther.Schemas.AddSchema('B'));
  finally
    lOther.Free;
  end;
end;


procedure TTestDDAssign.TestAssignView;

var
  lSrc : TDDViewDef;
  lOther : TFPDataDictionary;

begin
  lSrc:=DD.Views.AddView('A');
  FillProps(lSrc,1);
  FillProps(lSrc.Fields.AddField('F1'),2);
  FillProps(lSrc.Fields.AddField('F2'),3);
  lOther:=TFPDataDictionary.Create;
  try
    CheckAssign(lSrc,lOther.Views.AddView('B'));
  finally
    lOther.Free;
  end;
end;


procedure TTestDDAssign.TestAssignTrigger;

var
  lSrc : TDDTriggerDef;
  lOther : TFPDataDictionary;

begin
  lSrc:=DD.Triggers.AddTrigger('A','T');
  FillProps(lSrc,1);
  lOther:=TFPDataDictionary.Create;
  try
    CheckAssign(lSrc,lOther.Triggers.AddTrigger('B','T'));
  finally
    lOther.Free;
  end;
end;


procedure TTestDDAssign.TestAssignProcedureParam;

var
  lProc : TDDProcedureDef;
  lSrc : TDDProcedureParamDef;

begin
  lProc:=DD.Procedures.AddProcedure('P');
  lSrc:=lProc.Params.AddParam('A');
  FillProps(lSrc,1);
  CheckAssign(lSrc,lProc.Params.AddParam('B'));
end;


procedure TTestDDAssign.TestAssignProcedure;

var
  lSrc : TDDProcedureDef;
  lOther : TFPDataDictionary;

begin
  lSrc:=DD.Procedures.AddProcedure('A');
  FillProps(lSrc,1);
  FillProps(lSrc.Params.AddParam('X'),2);
  FillProps(lSrc.Params.AddParam('Y'),3);
  lOther:=TFPDataDictionary.Create;
  try
    CheckAssign(lSrc,lOther.Procedures.AddProcedure('B'));
  finally
    lOther.Free;
  end;
end;


procedure TTestDDAssign.TestAssignException;

var
  lSrc : TDDExceptionDef;
  lOther : TFPDataDictionary;

begin
  lSrc:=DD.Exceptions.AddException('A');
  FillProps(lSrc,1);
  lOther:=TFPDataDictionary.Create;
  try
    CheckAssign(lSrc,lOther.Exceptions.AddException('B'));
  finally
    lOther.Free;
  end;
end;


procedure TTestDDAssign.TestAssignRole;

var
  lSrc : TDDRoleDef;
  lOther : TFPDataDictionary;

begin
  lSrc:=DD.Roles.AddRole('A');
  FillProps(lSrc,1);
  lOther:=TFPDataDictionary.Create;
  try
    CheckAssign(lSrc,lOther.Roles.AddRole('B'));
  finally
    lOther.Free;
  end;
end;


procedure TTestDDAssign.TestAssignGrant;

var
  lSrc : TDDGrantDef;
  lOther : TFPDataDictionary;

begin
  lSrc:=DD.Grants.AddGrant(otTable,'T','R');
  FillProps(lSrc,1);
  lOther:=TFPDataDictionary.Create;
  try
    CheckAssign(lSrc,lOther.Grants.AddGrant(otViewDef,'V','S'));
  finally
    lOther.Free;
  end;
end;


procedure TTestDDAssign.TestAssignUserType;

var
  lSrc : TDDUserTypeDef;
  lOther : TFPDataDictionary;

begin
  lSrc:=DD.UserTypes.AddUserType('A');
  FillProps(lSrc,1);
  FillProps(lSrc.Fields.AddField('F'),2);
  lOther:=TFPDataDictionary.Create;
  try
    CheckAssign(lSrc,lOther.UserTypes.AddUserType('B'));
  finally
    lOther.Free;
  end;
end;


procedure TTestDDAssign.TestAssignTable;

var
  lSrc : TDDTableDef;
  lOther : TFPDataDictionary;

begin
  BuildFullDictionary(DD);
  lSrc:=DD.Tables.TableByName('TABLE2');
  lOther:=TFPDataDictionary.Create;
  try
    CheckAssign(lSrc,lOther.Tables.AddTable('X'));
    AssertEquals('Assigned table fields know table','TABLE2',lOther.Tables[0].Fields.TableName);
    AssertEquals('Assigned table FKs know table','TABLE2',lOther.Tables[0].ForeignKeys.TableName);
  finally
    lOther.Free;
  end;
end;


procedure TTestDDAssign.TestAssignDictionary;

var
  lOther : TFPDataDictionary;

begin
  BuildFullDictionary(DD);
  lOther:=TFPDataDictionary.Create;
  try
    lOther.Tables.AddTable('JUNK');
    CheckAssign(DD,lOther);
    AssertSame('Assigned field domain resolved in new dictionary',
      lOther.Domains.FindDomain('D_NAME'),lOther.Tables[0].Fields.FieldByName('NAME').Domain);
  finally
    lOther.Free;
  end;
end;


{ ---------------------------------------------------------------------
  TTestDDIni
  ---------------------------------------------------------------------}

procedure TTestDDIni.SetUp;

begin
  inherited SetUp;
  FFileName:=GetTempFileName(GetTempDir,'ddmodel');
end;


procedure TTestDDIni.TearDown;

begin
  if FileExists(FFileName) then
    DeleteFile(FFileName);
  if FileExists(FFileName+'.bak') then
    DeleteFile(FFileName+'.bak');
  inherited TearDown;
end;


function TTestDDIni.FixtureFileName : String;

var
  lDir : String;

begin
  lDir:=ExtractFilePath(ParamStr(0));
  Result:='datadict'+PathDelim+'v1-sample.fpd';
  if not FileExists(Result) then
    Result:=lDir+'datadict'+PathDelim+'v1-sample.fpd';
  AssertTrue('Fixture file v1-sample.fpd found',FileExists(Result));
end;


procedure TTestDDIni.TestEscape;

begin
  AssertEquals('Plain text unchanged','abc',EscapeDDText('abc'));
  AssertEquals('Backslash doubled','a\\b',EscapeDDText('a\b'));
  AssertEquals('Line feed','a\nb',EscapeDDText('a'#10'b'));
  AssertEquals('CR LF pair','a\r\nb',EscapeDDText('a'#13#10'b'));
end;


procedure TTestDDIni.TestUnescape;

begin
  AssertEquals('Plain text unchanged','abc',UnescapeDDText('abc'));
  AssertEquals('Backslash','a\b',UnescapeDDText('a\\b'));
  AssertEquals('Line feed','a'#10'b',UnescapeDDText('a\nb'));
  AssertEquals('CR LF pair','a'#13#10'b',UnescapeDDText('a\r\nb'));
  AssertEquals('Unknown escape kept','a\xb',UnescapeDDText('a\xb'));
  AssertEquals('Trailing backslash kept','ab\',UnescapeDDText('ab\'));
  AssertEquals('Round trip',SMultiLine,UnescapeDDText(EscapeDDText(SMultiLine)));
end;


procedure TTestDDIni.TestFormatVersionWritten;

var
  lList : TStringList;

begin
  DD.Tables.AddTable('T');
  DD.SaveToFile(FFileName,False);
  lList:=TStringList.Create;
  try
    lList.LoadFromFile(FFileName);
    AssertTrue('FormatVersion key written',lList.IndexOf('FormatVersion=2')<>-1);
  finally
    lList.Free;
  end;
  AssertEquals('Current format version',2,DDFormatVersion);
end;


procedure TTestDDIni.TestRoundTrip;

var
  lLoaded : TFPDataDictionary;

begin
  BuildFullDictionary(DD);
  DD.SaveToFile(FFileName,False);
  lLoaded:=TFPDataDictionary.Create;
  try
    lLoaded.LoadFromFile(FFileName);
    AssertEquals('Loaded format version',2,lLoaded.FormatVersion);
    AssertSameObject('Dictionary',DD,lLoaded);
  finally
    lLoaded.Free;
  end;
end;


procedure TTestDDIni.TestRoundTripFileIdentical;

var
  lLoaded : TFPDataDictionary;
  lFN2 : String;
  lL1, lL2 : TStringList;

begin
  BuildFullDictionary(DD);
  DD.SaveToFile(FFileName,False);
  lFN2:=FFileName+'2';
  lLoaded:=TFPDataDictionary.Create;
  lL1:=TStringList.Create;
  lL2:=TStringList.Create;
  try
    lLoaded.LoadFromFile(FFileName);
    lLoaded.SaveToFile(lFN2,False);
    lL1.LoadFromFile(FFileName);
    lL2.LoadFromFile(lFN2);
    AssertEquals('Saved file identical after reload',lL1.Text,lL2.Text);
  finally
    lL1.Free;
    lL2.Free;
    lLoaded.Free;
    DeleteFile(lFN2);
  end;
end;


procedure TTestDDIni.TestMultiLineSource;

var
  lLoaded : TFPDataDictionary;
  lList : TStringList;
  lBody : String;

begin
  lBody:='AS'#10'BEGIN'#10'  IF (NEW.ID IS NULL) THEN'#13#10'    NEW.ID = GEN_ID(G, 1); -- \ comment'#10'END';
  DD.Triggers.AddTrigger('TR','T').Body:=lBody;
  DD.Views.AddView('V').Source:='SELECT *'#10'FROM T';
  DD.SaveToFile(FFileName,False);
  lList:=TStringList.Create;
  try
    lList.LoadFromFile(FFileName);
    AssertTrue('Escaped body on one line',
      Pos('Body=AS\nBEGIN\n  IF (NEW.ID IS NULL) THEN\r\n    NEW.ID = GEN_ID(G, 1); -- \\ comment\nEND',lList.Text)>0);
  finally
    lList.Free;
  end;
  lLoaded:=TFPDataDictionary.Create;
  try
    lLoaded.LoadFromFile(FFileName);
    AssertEquals('Trigger body',lBody,lLoaded.Triggers.TriggerByName('TR').Body);
    AssertEquals('View source','SELECT *'#10'FROM T',lLoaded.Views.ViewByName('V').Source);
  finally
    lLoaded.Free;
  end;
end;


procedure TTestDDIni.TestSequenceInt64;

var
  lLoaded : TFPDataDictionary;
  lSeq : TDDSequenceDef;

begin
  lSeq:=DD.Sequences.AddSequence('S');
  lSeq.StartValue:=Int64(9000000000);
  lSeq.Increment:=7;
  lSeq.MinValue:=-Int64(9000000000);
  lSeq.CurrentValue:=Int64(8000000000);
  DD.SaveToFile(FFileName,False);
  lLoaded:=TFPDataDictionary.Create;
  try
    lLoaded.LoadFromFile(FFileName);
    lSeq:=lLoaded.Sequences.SequenceByName('S');
    AssertEquals('Start value',Int64(9000000000),lSeq.StartValue);
    AssertEquals('Increment',7,lSeq.Increment);
    AssertEquals('Min value',-Int64(9000000000),lSeq.MinValue);
    AssertEquals('Current value',Int64(8000000000),lSeq.CurrentValue);
  finally
    lLoaded.Free;
  end;
end;


procedure TTestDDIni.TestDomainResolvedAfterLoad;

var
  lLoaded : TFPDataDictionary;

begin
  BuildFullDictionary(DD);
  DD.SaveToFile(FFileName,False);
  lLoaded:=TFPDataDictionary.Create;
  try
    lLoaded.LoadFromFile(FFileName);
    AssertSame('Field domain resolved after load',lLoaded.Domains.DomainByName('D_NAME'),
      lLoaded.Tables.TableByName('TABLE1').Fields.FieldByName('NAME').Domain);
  finally
    lLoaded.Free;
  end;
end;


procedure TTestDDIni.TestLoadV1;

var
  lTD : TDDTableDef;
  lFD : TDDFieldDef;
  lID : TDDIndexDef;
  lFK : TDDForeignKeyDef;
  lSeq : TDDSequenceDef;
  lDom : TDDDomainDef;

begin
  DD.LoadFromFile(FixtureFileName);
  AssertEquals('Format version of v1 file',1,DD.FormatVersion);
  AssertEquals('Dictionary name','v1sample',DD.DataDictionaryName);
  AssertEquals('Domain count',1,DD.Domains.Count);
  lDom:=DD.Domains.DomainByName('D_NAME');
  AssertTrue('Domain type',ftString=lDom.FieldType);
  AssertEquals('Domain size',40,lDom.Size);
  AssertTrue('Domain required',lDom.Required);
  AssertEquals('Domain check','VALUE <> ''''',lDom.CheckConstraint);
  lSeq:=DD.Sequences.SequenceByName('SEQ_CUSTOMER');
  AssertEquals('Sequence start',100,lSeq.StartValue);
  AssertEquals('Sequence increment as written by v1',100,lSeq.Increment);
  AssertEquals('Table count',2,DD.Tables.Count);
  lTD:=DD.Tables.TableByName('CUSTOMER');
  AssertEquals('PK constraint','PK_CUSTOMER',lTD.PrimaryKeyConstraintName);
  AssertEquals('Field count',3,lTD.Fields.Count);
  lFD:=lTD.Fields.FieldByName('ID');
  AssertTrue('ID type',ftInteger=lFD.FieldType);
  AssertTrue('ID required',lFD.Required);
  AssertTrue('ID provider flags',lFD.ProviderFlags=[pfInWhere,pfInKey]);
  lFD:=lTD.Fields.FieldByName('NAME');
  AssertEquals('NAME size',40,lFD.Size);
  AssertEquals('NAME domain','D_NAME',lFD.DomainName);
  AssertSame('NAME domain resolved',lDom,lFD.Domain);
  AssertEquals('NAME label','Customer name',lFD.DisplayLabel);
  AssertEquals('NAME hint','The name',lFD.Hint);
  lFD:=lTD.Fields.FieldByName('BALANCE');
  AssertTrue('BALANCE type',ftBCD=lFD.FieldType);
  AssertEquals('BALANCE size',2,lFD.Size);
  AssertEquals('BALANCE precision',18,lFD.Precision);
  AssertEquals('BALANCE default','0',lFD.DBDefault);
  AssertEquals('Index count',2,lTD.Indexes.Count);
  lID:=lTD.Indexes.IndexByName('PK_CUSTOMER');
  AssertEquals('PK fields','ID',lID.Fields);
  AssertTrue('PK options',lID.Options=[ixPrimary,ixUnique]);
  lID:=lTD.Indexes.IndexByName('IDX_CUSTOMER_NAME');
  AssertTrue('Index options',lID.Options=[ixDescending]);
  lTD:=DD.Tables.TableByName('ORDERS');
  AssertEquals('FK count',1,lTD.ForeignKeys.Count);
  lFK:=lTD.ForeignKeys.ForeignKeyByName('FK_ORDERS_CUSTOMER');
  AssertEquals('FK fields','CUSTOMER_ID',lFK.KeyFields);
  AssertEquals('FK references','CUSTOMER',lFK.ReferencesTable);
  AssertEquals('FK referenced fields','ID',lFK.ReferencedFields);
  AssertTrue('FK action default',faNone=lFK.OnDelete);
end;


procedure TTestDDIni.TestLoadV1NoUnescape;

var
  lList : TStringList;

begin
  lList:=TStringList.Create;
  try
    lList.LoadFromFile(FixtureFileName);
    lList[lList.IndexOf('Hint=The name')]:='Hint=C:\new\dir';
    lList.SaveToFile(FFileName);
  finally
    lList.Free;
  end;
  DD.LoadFromFile(FFileName);
  AssertEquals('v1 backslashes are not escapes','C:\new\dir',
    DD.Tables.TableByName('CUSTOMER').Fields.FieldByName('NAME').Hint);
end;


procedure TTestDDIni.TestLoadV1Defaults;

var
  lFD : TDDFieldDef;

begin
  DD.LoadFromFile(FixtureFileName);
  AssertEquals('No source dialect in v1','',DD.SourceDialect);
  AssertEquals('No schemas in v1',0,DD.Schemas.Count);
  AssertEquals('No views in v1',0,DD.Views.Count);
  AssertEquals('No triggers in v1',0,DD.Triggers.Count);
  lFD:=DD.Tables.TableByName('CUSTOMER').Fields.FieldByName('ID');
  AssertTrue('No identity in v1',ikNone=lFD.IdentityKind);
  AssertEquals('No checks in v1',0,DD.Tables.TableByName('CUSTOMER').CheckConstraints.Count);
end;


{ ---------------------------------------------------------------------
  TTestDDDialects
  ---------------------------------------------------------------------}

procedure TTestDDDialects.TestANSIRegistered;

var
  lEngine : TFPDDSQLEngine;

begin
  AssertTrue('ANSI registered',FindSQLDialect('ANSI')=TFPDDSQLEngine);
  lEngine:=CreateSQLDialectEngine('ansi');
  try
    AssertEquals('ANSI engine class',TFPDDSQLEngine.ClassName,lEngine.ClassName);
    AssertEquals('ANSI dialect name','ANSI',lEngine.DialectName);
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDDialects.TestRegisterUnregister;

var
  lEngine : TFPDDSQLEngine;
  lList : TStringList;

begin
  RegisterSQLDialect('TestDialect',TTestSQLEngine);
  try
    lEngine:=CreateSQLDialectEngine('TestDialect');
    try
      AssertEquals('Registered class',TTestSQLEngine.ClassName,lEngine.ClassName);
    finally
      lEngine.Free;
    end;
    lList:=TStringList.Create;
    try
      AssertEquals('Count returned',lList.Count,GetSQLDialectList(lList));
      AssertTrue('Listed',lList.IndexOf('TestDialect')<>-1);
      AssertTrue('ANSI listed',lList.IndexOf('ANSI')<>-1);
    finally
      lList.Free;
    end;
    RegisterSQLDialect('TestDialect',TFPDDSQLEngine);
    AssertTrue('Re-registering replaces',FindSQLDialect('TestDialect')=TFPDDSQLEngine);
  finally
    UnRegisterSQLDialect('TestDialect');
  end;
  AssertTrue('Unregistered',FindSQLDialect('TestDialect')=nil);
end;


procedure TTestDDDialects.TestCreateUnknownDialect;

begin
  try
    CreateSQLDialectEngine('NoSuchDialect').Free;
    Fail('Unknown dialect raises');
  except
    on E : EDataDict do ;
  end;
end;


procedure TTestDDDialects.TestDialectListSorted;

var
  lList : TStringList;

begin
  RegisterSQLDialect('AAA',TTestSQLEngine);
  lList:=TStringList.Create;
  try
    GetSQLDialectList(lList);
    AssertEquals('Sorted list','AAA',lList[0]);
  finally
    lList.Free;
    UnRegisterSQLDialect('AAA');
  end;
end;


procedure TTestDDDialects.TestEngineDefaultSQLEngine;

var
  lEngine : TBareEngine;
  lSQL : TFPDDSQLEngine;

begin
  lEngine:=TBareEngine.Create(nil);
  try
    AssertEquals('Default dialect','ANSI',lEngine.SQLDialect);
    lSQL:=lEngine.CreateSQLEngine;
    try
      AssertEquals('Default SQL engine',TFPDDSQLEngine.ClassName,lSQL.ClassName);
    finally
      lSQL.Free;
    end;
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDDialects.TestCapabilityDefaults;

var
  lEngine : TFPDDSQLEngine;

begin
  lEngine:=TFPDDSQLEngine.Create;
  try
    AssertTrue('Can alter field type',lEngine.CanAlterFieldType);
    AssertTrue('Can alter nullability',lEngine.CanAlterNullability);
    AssertFalse('No transactional DDL by default',lEngine.SupportsTransactionalDDL);
    AssertTrue('Supports identity',lEngine.SupportsIdentity);
    AssertTrue('Supports schemas',lEngine.SupportsSchemas);
    AssertEquals('Statement terminator',';',lEngine.StatementTerminator);
    AssertFalse('No SET TERM',lEngine.NeedsSetTerm);
    AssertEquals('Max identifier length',128,lEngine.MaxIdentifierLength);
    AssertTrue('Supports comments',lEngine.SupportsComments);
    AssertTrue('Supports expression indexes',lEngine.SupportsExpressionIndexes);
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDDialects.TestPublicFieldTypeString;

var
  lEngine : TFPDDSQLEngine;

begin
  lEngine:=TFPDDSQLEngine.Create;
  try
    AssertEquals('Portable integer type','INT',lEngine.FieldTypeString(ftInteger,0,0));
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDDialects.TestServerVersionDefault;

var
  lEngine : TBareEngine;

begin
  lEngine:=TBareEngine.Create(nil);
  try
    AssertEquals('No server version without a connection','',lEngine.ServerVersion);
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDDialects.TestQuoteIdentifier;

var
  lEngine : TFPDDSQLEngine;

begin
  lEngine:=TFPDDSQLEngine.Create;
  try
    AssertEquals('Quoted','"Name"',lEngine.QuoteIdentifier('Name'));
    AssertEquals('Embedded quote doubled','"a""b"',lEngine.QuoteIdentifier('a"b'));
    AssertEquals('Plain identifier not quoted','NAME',lEngine.IdentifierString('NAME'));
    AssertEquals('Reserved word quoted','"SELECT"',lEngine.IdentifierString('SELECT'));
    AssertEquals('Space quoted','"A B"',lEngine.IdentifierString('A B'));
    AssertEquals('Leading digit quoted','"1A"',lEngine.IdentifierString('1A'));
    lEngine.Options:=lEngine.Options+[eoQuoteFieldNames];
    AssertEquals('Always quoted with option','"NAME"',lEngine.IdentifierString('NAME'));
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDDialects.TestReservedWords;

var
  lEngine : TFPDDSQLEngine;

begin
  lEngine:=TFPDDSQLEngine.Create;
  try
    AssertTrue('SELECT reserved',lEngine.IsReservedWord('select'));
    AssertTrue('TABLE reserved',lEngine.IsReservedWord('TABLE'));
    AssertFalse('CUSTOMER not reserved',lEngine.IsReservedWord('CUSTOMER'));
    AssertTrue('Reserved word list filled',lEngine.ReservedWords.Count>50);
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDDialects.TestTargetVersion;

var
  lEngine : TFPDDSQLEngine;

begin
  lEngine:=TFPDDSQLEngine.Create;
  try
    AssertTrue('Empty version is latest',lEngine.TargetVersionAtLeast(99));
    lEngine.TargetVersion:='3.0';
    AssertTrue('3.0 >= 2.5',lEngine.TargetVersionAtLeast(2,5));
    AssertTrue('3.0 >= 3',lEngine.TargetVersionAtLeast(3));
    AssertFalse('3.0 < 4',lEngine.TargetVersionAtLeast(4));
    lEngine.TargetVersion:='2.5';
    AssertFalse('2.5 < 3',lEngine.TargetVersionAtLeast(3));
    AssertFalse('2.5 < 2.6',lEngine.TargetVersionAtLeast(2,6));
    lEngine.TargetVersion:='16';
    AssertTrue('16 >= 12',lEngine.TargetVersionAtLeast(12));
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDDialects.TestNativeTypeToFieldType;

var
  lEngine : TFPDDSQLEngine;
  lSize, lPrec : Integer;

begin
  lEngine:=TFPDDSQLEngine.Create;
  try
    AssertTrue('VARCHAR',ftString=lEngine.NativeTypeToFieldType('VARCHAR(40)',lSize,lPrec));
    AssertEquals('VARCHAR size',40,lSize);
    AssertTrue('CHARACTER VARYING',ftString=lEngine.NativeTypeToFieldType('character varying(10)',lSize,lPrec));
    AssertEquals('CHARACTER VARYING size',10,lSize);
    AssertTrue('CHAR',ftFixedChar=lEngine.NativeTypeToFieldType('CHAR(2)',lSize,lPrec));
    AssertTrue('INTEGER',ftInteger=lEngine.NativeTypeToFieldType('integer',lSize,lPrec));
    AssertTrue('BIGINT',ftLargeint=lEngine.NativeTypeToFieldType('BIGINT',lSize,lPrec));
    AssertTrue('SMALLINT',ftSmallint=lEngine.NativeTypeToFieldType('SMALLINT',lSize,lPrec));
    AssertTrue('NUMERIC',ftBCD=lEngine.NativeTypeToFieldType('NUMERIC(18,2)',lSize,lPrec));
    AssertEquals('NUMERIC precision',18,lPrec);
    AssertEquals('NUMERIC scale in size',2,lSize);
    AssertTrue('Wide NUMERIC',ftFMTBcd=lEngine.NativeTypeToFieldType('DECIMAL(30,4)',lSize,lPrec));
    AssertTrue('TIMESTAMP',ftDateTime=lEngine.NativeTypeToFieldType('TIMESTAMP',lSize,lPrec));
    AssertTrue('DATE',ftDate=lEngine.NativeTypeToFieldType('DATE',lSize,lPrec));
    AssertTrue('BOOLEAN',ftBoolean=lEngine.NativeTypeToFieldType('BOOLEAN',lSize,lPrec));
    AssertTrue('DOUBLE PRECISION',ftFloat=lEngine.NativeTypeToFieldType('DOUBLE PRECISION',lSize,lPrec));
    AssertTrue('BLOB',ftBlob=lEngine.NativeTypeToFieldType('BLOB',lSize,lPrec));
    AssertTrue('CLOB',ftMemo=lEngine.NativeTypeToFieldType('CLOB',lSize,lPrec));
    AssertTrue('Unknown',ftUnknown=lEngine.NativeTypeToFieldType('GEOMETRY',lSize,lPrec));
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDDialects.TestSQLMethodsReturnStatements;

var
  lEngine : TFPDDSQLEngine;
  lDD : TFPDataDictionary;
  lTD : TDDTableDef;
  lFD : TDDFieldDef;
  lProc : TDDProcedureDef;
  lTrig : TDDTriggerDef;
  lUT : TDDUserTypeDef;
  lGrant : TDDGrantDef;

  procedure CheckSQL(const AName, ASQL, AExpectedStart : String);
  begin
    AssertTrue(AName+' starts with '+AExpectedStart+': '+ASQL,Pos(AExpectedStart,ASQL)=1);
  end;

begin
  lDD:=TFPDataDictionary.Create;
  lEngine:=TFPDDSQLEngine.Create;
  try
    lTD:=lDD.Tables.AddTable('T');
    lFD:=lTD.AddField('ID');
    lFD.FieldType:=ftInteger;
    lFD.Required:=True;
    lFD.DBDefault:='0';
    lTD.Indexes.AddIndex('IDX').Fields:='ID';
    lTD.CheckConstraints.AddCheckConstraint('CK').Expression:='ID > 0';
    lTD.UniqueConstraints.AddUniqueConstraint('UQ').Fields:='ID';
    lTD.ForeignKeys.AddForeignKey('FK').KeyFields:='ID';
    lDD.Sequences.AddSequence('S');
    lDD.Domains.AddDomain('D').FieldType:=ftInteger;
    lDD.Views.AddView('V').Source:='SELECT ID FROM T';
    lProc:=lDD.Procedures.AddProcedure('P');
    lProc.Params.AddParam('A').FieldType:=ftInteger;
    lProc.Body:='BEGIN END';
    lTrig:=lDD.Triggers.AddTrigger('TR','T');
    lTrig.Events:=[teInsert,teUpdate];
    lTrig.Body:='BEGIN END';
    lUT:=lDD.UserTypes.AddUserType('MOOD');
    lUT.Values.CommaText:='happy,sad';
    lGrant:=lDD.Grants.AddGrant(otTable,'T','R');
    lGrant.Privileges:=[gpSelect,gpInsert];
    lEngine.TableDef:=lTD;
    CheckSQL('CreateCheckConstraintSQL',lEngine.CreateCheckConstraintSQL(lTD.CheckConstraints[0]),'ALTER TABLE');
    CheckSQL('CreateUniqueConstraintSQL',lEngine.CreateUniqueConstraintSQL(lTD.UniqueConstraints[0]),'ALTER TABLE');
    CheckSQL('CreateViewSQL',lEngine.CreateViewSQL(lDD.Views[0]),'CREATE VIEW');
    CheckSQL('CreateTriggerSQL',lEngine.CreateTriggerSQL(lTrig),'CREATE TRIGGER');
    CheckSQL('CreateProcedureSQL',lEngine.CreateProcedureSQL(lProc),'CREATE PROCEDURE');
    AssertEquals('ANSI has no exceptions','',lEngine.CreateExceptionSQL(lDD.Exceptions.AddException('E')));
    CheckSQL('CreateSchemaSQL',lEngine.CreateSchemaSQL(lDD.Schemas.AddSchema('SC')),'CREATE SCHEMA');
    CheckSQL('CreateRoleSQL',lEngine.CreateRoleSQL(lDD.Roles.AddRole('R')),'CREATE ROLE');
    CheckSQL('CreateUserTypeSQL',lEngine.CreateUserTypeSQL(lUT),'CREATE ');
    CheckSQL('CreateCommentSQL',lEngine.CreateCommentSQL(otTable,'T','It''s'),'COMMENT ON TABLE');
    AssertTrue('Comment quotes doubled',Pos('''It''''s''',lEngine.CreateCommentSQL(otTable,'T','It''s'))>0);
    CheckSQL('CreateGrantSQL',lEngine.CreateGrantSQL(lGrant),'GRANT');
    CheckSQL('RevokeGrantSQL',lEngine.RevokeGrantSQL(lGrant),'REVOKE');
    CheckSQL('DropTableSQL',lEngine.DropTableSQL(lTD),'DROP TABLE');
    CheckSQL('DropIndexSQL',lEngine.DropIndexSQL(lTD.Indexes[0]),'DROP INDEX');
    CheckSQL('DropForeignKeySQL',lEngine.DropForeignKeySQL(lTD.ForeignKeys[0]),'ALTER TABLE');
    CheckSQL('DropConstraintSQL',lEngine.DropConstraintSQL('T','CK'),'ALTER TABLE');
    CheckSQL('DropViewSQL',lEngine.DropViewSQL(lDD.Views[0]),'DROP VIEW');
    CheckSQL('DropTriggerSQL',lEngine.DropTriggerSQL(lTrig),'DROP TRIGGER');
    CheckSQL('DropProcedureSQL',lEngine.DropProcedureSQL(lProc),'DROP PROCEDURE');
    CheckSQL('DropSequenceSQL',lEngine.DropSequenceSQL(lDD.Sequences[0]),'DROP SEQUENCE');
    CheckSQL('DropDomainSQL',lEngine.DropDomainSQL(lDD.Domains[0]),'DROP DOMAIN');
    CheckSQL('DropSchemaSQL',lEngine.DropSchemaSQL(lDD.Schemas[0]),'DROP SCHEMA');
    CheckSQL('DropRoleSQL',lEngine.DropRoleSQL(lDD.Roles[0]),'DROP ROLE');
    CheckSQL('DropUserTypeSQL',lEngine.DropUserTypeSQL(lUT),'DROP ');
    AssertEquals('ANSI has no exceptions to drop','',lEngine.DropExceptionSQL(lDD.Exceptions[0]));
    CheckSQL('AddFieldSQL',lEngine.AddFieldSQL(lFD),'ALTER TABLE T ADD');
    CheckSQL('DropFieldSQL',lEngine.DropFieldSQL(lFD),'ALTER TABLE T DROP');
    CheckSQL('AlterFieldTypeSQL',lEngine.AlterFieldTypeSQL(lFD),'ALTER TABLE T ALTER');
    CheckSQL('AlterFieldNullSQL',lEngine.AlterFieldNullSQL(lFD),'ALTER TABLE T ALTER');
    CheckSQL('AlterFieldDefaultSQL',lEngine.AlterFieldDefaultSQL(lFD),'ALTER TABLE T ALTER');
    CheckSQL('RenameFieldSQL',lEngine.RenameFieldSQL(lFD,'ID2'),'ALTER TABLE T');
    CheckSQL('RenameTableSQL',lEngine.RenameTableSQL(lTD,'T2'),'ALTER TABLE T');
    CheckSQL('SetSequenceValueSQL',lEngine.SetSequenceValueSQL(lDD.Sequences[0],Int64(10000000000)),'ALTER SEQUENCE');
    AssertTrue('Sequence value is Int64',Pos('10000000000',lEngine.SetSequenceValueSQL(lDD.Sequences[0],Int64(10000000000)))>0);
  finally
    lEngine.Free;
    lDD.Free;
  end;
end;


{ ---------------------------------------------------------------------
  TTestDDImport
  ---------------------------------------------------------------------}

procedure TTestDDImport.SetUp;

begin
  inherited SetUp;
  FCalls:=TStringList.Create;
  GCalls:=FCalls;
end;


procedure TTestDDImport.TearDown;

begin
  GCalls:=nil;
  FreeAndNil(FCalls);
  inherited TearDown;
end;


function TTestDDImport.CallCount(const AName : String) : Integer;

var
  I : Integer;

begin
  Result:=0;
  for I:=0 to FCalls.Count-1 do
    if FCalls[I]=AName then
      Inc(Result);
end;


procedure TTestDDImport.DoImport(ACaps : TFPDDEngineCapabilities; AOptions : TDDImportOptions; AUpdate : Boolean = False);

var
  lEngine : TCountingEngine;

begin
  GCaps:=ACaps;
  lEngine:=TCountingEngine.Create(nil);
  try
    lEngine.ImportDatadict(DD,AOptions,AUpdate);
  finally
    lEngine.Free;
  end;
end;


procedure TTestDDImport.TestAllOptions;

const
  Single : array[0..20] of String = (
    'GetSchemaList','ImportSchemas','GetDomainList','ImportDomains',
    'GetUserTypeList','ImportUserTypes','GetSequenceList','ImportSequences',
    'GetExceptionList','ImportExceptions','GetTableList','GetViewList','ImportViews',
    'GetProcedureList','ImportProcedures','GetTriggerList','ImportTriggers',
    'GetRoleList','ImportRoles','ImportGrants','GetTableList');

var
  I : Integer;

begin
  DoImport(AllEngineCapabilities,AllImportOptions);
  for I:=0 to High(Single)-1 do
    AssertEquals(Single[I]+' called once',1,CallCount(Single[I]));
  AssertEquals('Tables imported',2,DD.Tables.Count);
  AssertEquals('ImportFields per table',2,CallCount('ImportFields'));
  AssertEquals('ImportIndexes per table',2,CallCount('ImportIndexes'));
  AssertEquals('ImportForeignKeys per table',2,CallCount('ImportForeignKeys'));
  AssertEquals('ImportCheckConstraints per table',2,CallCount('ImportCheckConstraints'));
  AssertEquals('ImportUniqueConstraints per table',2,CallCount('ImportUniqueConstraints'));
  AssertTrue('Schemas before tables',FCalls.IndexOf('ImportSchemas')<FCalls.IndexOf('GetTableList'));
  AssertTrue('Domains before tables',FCalls.IndexOf('ImportDomains')<FCalls.IndexOf('GetTableList'));
  AssertTrue('Views after tables',FCalls.IndexOf('ImportViews')>FCalls.IndexOf('ImportFields'));
  AssertTrue('Triggers after procedures',FCalls.IndexOf('ImportTriggers')>FCalls.IndexOf('ImportProcedures'));
  AssertTrue('Grants last',FCalls.IndexOf('ImportGrants')=FCalls.Count-1);
end;


procedure TTestDDImport.TestTableOptionsOnly;

begin
  DoImport(AllEngineCapabilities,[ioTables,ioFields]);
  AssertEquals('Fields imported',2,CallCount('ImportFields'));
  AssertEquals('No indexes',0,CallCount('ImportIndexes'));
  AssertEquals('No foreign keys',0,CallCount('ImportForeignKeys'));
  AssertEquals('No checks',0,CallCount('ImportCheckConstraints'));
  AssertEquals('No domains',0,CallCount('ImportDomains'));
  AssertEquals('No sequences',0,CallCount('ImportSequences'));
  AssertEquals('No views',0,CallCount('ImportViews'));
  AssertEquals('No grants',0,CallCount('ImportGrants'));
end;


procedure TTestDDImport.TestNoTables;

begin
  DoImport(AllEngineCapabilities,[ioViews,ioFields,ioIndexes]);
  AssertEquals('No table list without ioTables',0,CallCount('GetTableList'));
  AssertEquals('No fields without ioTables',0,CallCount('ImportFields'));
  AssertEquals('Views imported',1,CallCount('ImportViews'));
end;


procedure TTestDDImport.TestCapabilityGuard;

begin
  DoImport([ecImport,ecTableIndexes],AllImportOptions);
  AssertEquals('Fields imported',2,CallCount('ImportFields'));
  AssertEquals('Indexes imported',2,CallCount('ImportIndexes'));
  AssertEquals('FKs need ecForeignKeys',0,CallCount('ImportForeignKeys'));
  AssertEquals('Checks need ecChecks',0,CallCount('ImportCheckConstraints'));
  AssertEquals('Uniques need ecUniques',0,CallCount('ImportUniqueConstraints'));
  AssertEquals('Domains need ecDomains',0,CallCount('ImportDomains'));
  AssertEquals('Sequences need ecSequences',0,CallCount('ImportSequences'));
  AssertEquals('Schemas need ecSchemas',0,CallCount('ImportSchemas'));
  AssertEquals('User types need ecUserTypes',0,CallCount('ImportUserTypes'));
  AssertEquals('Exceptions need ecExceptions',0,CallCount('ImportExceptions'));
  AssertEquals('Views need ecViews',0,CallCount('ImportViews'));
  AssertEquals('Procedures need ecProcedures',0,CallCount('ImportProcedures'));
  AssertEquals('Triggers need ecTriggers',0,CallCount('ImportTriggers'));
  AssertEquals('Roles need ecRoles',0,CallCount('ImportRoles'));
  AssertEquals('Grants need ecGrants',0,CallCount('ImportGrants'));
end;


procedure TTestDDImport.TestOldSignature;

var
  lEngine : TCountingEngine;

begin
  GCaps:=AllEngineCapabilities;
  lEngine:=TCountingEngine.Create(nil);
  try
    lEngine.ImportDatadict(DD,False);
  finally
    lEngine.Free;
  end;
  AssertEquals('Domains',1,CallCount('ImportDomains'));
  AssertEquals('Sequences',1,CallCount('ImportSequences'));
  AssertEquals('Fields',2,CallCount('ImportFields'));
  AssertEquals('Indexes',2,CallCount('ImportIndexes'));
  AssertTrue('Default options used',GLastImportOptions=DefaultImportOptions);
end;


procedure TTestDDImport.TestUpdateExistingRemoves;

begin
  DD.Tables.AddTable('OLD');
  DD.Tables.AddTable('T1');
  DD.Views.AddView('OLDVIEW');
  DD.Views.AddView('V1');
  DD.Procedures.AddProcedure('OLDPROC');
  DD.Triggers.AddTrigger('OLDTRIGGER','T1');
  DD.Schemas.AddSchema('OLDSCHEMA');
  DD.Roles.AddRole('OLDROLE');
  DoImport(AllEngineCapabilities,AllImportOptions,True);
  AssertNull('Old table removed',DD.Tables.FindTable('OLD'));
  AssertNotNull('Existing table kept',DD.Tables.FindTable('T1'));
  AssertNull('Old view removed',DD.Views.FindView('OLDVIEW'));
  AssertNotNull('Existing view kept',DD.Views.FindView('V1'));
  AssertNull('Old procedure removed',DD.Procedures.FindProcedure('OLDPROC'));
  AssertNull('Old trigger removed',DD.Triggers.FindTrigger('OLDTRIGGER'));
  AssertNull('Old schema removed',DD.Schemas.FindSchema('OLDSCHEMA'));
  AssertNull('Old role removed',DD.Roles.FindRole('OLDROLE'));
end;


procedure TTestDDImport.TestNoUpdateKeeps;

begin
  DD.Tables.AddTable('OLD');
  DD.Views.AddView('OLDVIEW');
  DoImport(AllEngineCapabilities,AllImportOptions,False);
  AssertNotNull('Old table kept',DD.Tables.FindTable('OLD'));
  AssertNotNull('Old view kept',DD.Views.FindView('OLDVIEW'));
end;


procedure TTestDDImport.TestOptionsPassedToEngine;

begin
  DoImport(AllEngineCapabilities,[ioTables,ioFields,ioComments]);
  AssertTrue('Engine sees import options',GLastImportOptions=[ioTables,ioFields,ioComments]);
end;


procedure TTestDDImport.TestBaseImportsReturnZero;

var
  lEngine : TBareEngine;
  lList : TStringList;
  lTD : TDDTableDef;

begin
  lEngine:=TBareEngine.Create(nil);
  lList:=TStringList.Create;
  try
    lList.Add('X');
    lTD:=DD.Tables.AddTable('T');
    AssertEquals('ImportForeignKeys',0,lEngine.ImportForeignKeys(lTD));
    AssertEquals('ImportCheckConstraints',0,lEngine.ImportCheckConstraints(lTD));
    AssertEquals('ImportUniqueConstraints',0,lEngine.ImportUniqueConstraints(lTD));
    AssertEquals('ImportViews',0,lEngine.ImportViews(DD.Views,lList,True));
    AssertEquals('ImportTriggers',0,lEngine.ImportTriggers(DD.Triggers,lList,True));
    AssertEquals('ImportProcedures',0,lEngine.ImportProcedures(DD.Procedures,lList,True));
    AssertEquals('ImportExceptions',0,lEngine.ImportExceptions(DD.Exceptions,lList,True));
    AssertEquals('ImportRoles',0,lEngine.ImportRoles(DD.Roles,lList,True));
    AssertEquals('ImportGrants',0,lEngine.ImportGrants(DD.Grants,nil,True));
    AssertEquals('ImportSchemas',0,lEngine.ImportSchemas(DD.Schemas,lList,True));
    AssertEquals('ImportUserTypes',0,lEngine.ImportUserTypes(DD.UserTypes,lList,True));
    AssertEquals('GetViewList',0,lEngine.GetViewList(lList));
    AssertEquals('GetViewList clears',0,lList.Count);
    lList.Add('X');
    AssertEquals('GetProcedureList',0,lEngine.GetProcedureList(lList));
    AssertEquals('GetTriggerList',0,lEngine.GetTriggerList(lList));
    AssertEquals('GetExceptionList',0,lEngine.GetExceptionList(lList));
    AssertEquals('GetRoleList',0,lEngine.GetRoleList(lList));
    AssertEquals('GetSchemaList',0,lEngine.GetSchemaList(lList));
    AssertEquals('GetUserTypeList',0,lEngine.GetUserTypeList(lList));
    AssertTrue('Bare engine has no capabilities',lEngine.EngineCapabilities=[]);
  finally
    lList.Free;
    lEngine.Free;
  end;
end;


{ ---------------------------------------------------------------------
  TTestDDAttach
  ---------------------------------------------------------------------}

procedure TTestDDAttach.TestAttach;

var
  lEngine : TTestSQLDBEngine;
  lConn : TSQLConnector;
  lTrans : TSQLTransaction;

begin
  lConn:=TSQLConnector.Create(nil);
  lTrans:=TSQLTransaction.Create(nil);
  lEngine:=TTestSQLDBEngine.Create(nil);
  try
    lEngine.AttachConnection(lConn,lTrans);
    AssertTrue('Connected after attach',lEngine.Connected);
    AssertSame('Connection',lConn,lEngine.Connection);
    AssertSame('Transaction',lTrans,lEngine.Transaction);
    AssertFalse('Attached connection not owned',lEngine.OwnsConnection);
  finally
    lEngine.Free;
    lTrans.Free;
    lConn.Free;
  end;
end;


procedure TTestDDAttach.TestAttachDefaultTransaction;

var
  lEngine : TTestSQLDBEngine;
  lConn : TSQLConnector;
  lTrans : TSQLTransaction;

begin
  lConn:=TSQLConnector.Create(nil);
  lTrans:=TSQLTransaction.Create(nil);
  lEngine:=TTestSQLDBEngine.Create(nil);
  try
    lConn.Transaction:=lTrans;
    lEngine.AttachConnection(lConn,nil);
    AssertSame('Connection transaction used',lTrans,lEngine.Transaction);
  finally
    lEngine.Free;
    lConn.Free;
    lTrans.Free;
  end;
end;


procedure TTestDDAttach.TestDisconnectDoesNotFree;

var
  lEngine : TTestSQLDBEngine;
  lConn : TFlagConnection;
  lTrans : TSQLTransaction;

begin
  GConnectionDestroyed:=False;
  lConn:=TFlagConnection.Create(nil);
  lTrans:=TSQLTransaction.Create(nil);
  lEngine:=TTestSQLDBEngine.Create(nil);
  try
    lEngine.AttachConnection(lConn,lTrans);
    lEngine.Disconnect;
    AssertFalse('Connection not freed by Disconnect',GConnectionDestroyed);
    AssertFalse('Not connected after disconnect',lEngine.Connected);
    AssertNull('Connection released',lEngine.Connection);
    AssertNull('Transaction released',lEngine.Transaction);
  finally
    lEngine.Free;
    lTrans.Free;
    lConn.Free;
  end;
  AssertTrue('Connection freed by owner',GConnectionDestroyed);
end;


procedure TTestDDAttach.TestDestroyDoesNotFree;

var
  lEngine : TTestSQLDBEngine;
  lConn : TFlagConnection;
  lTrans : TSQLTransaction;

begin
  GConnectionDestroyed:=False;
  lConn:=TFlagConnection.Create(nil);
  lTrans:=TSQLTransaction.Create(nil);
  try
    lEngine:=TTestSQLDBEngine.Create(nil);
    lEngine.AttachConnection(lConn,lTrans);
    lEngine.Free;
    AssertFalse('Connection not freed by engine destructor',GConnectionDestroyed);
  finally
    lTrans.Free;
    lConn.Free;
  end;
end;


initialization
  RegisterTest('DataDict',TTestDDObjects);
  RegisterTest('DataDict',TTestDDAssign);
  RegisterTest('DataDict',TTestDDIni);
  RegisterTest('DataDict',TTestDDDialects);
  RegisterTest('DataDict',TTestDDImport);
  RegisterTest('DataDict',TTestDDAttach);
end.
