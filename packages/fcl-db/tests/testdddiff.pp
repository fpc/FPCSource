{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2008 by the Free Pascal development team

    FPCUnit fpdddiff test.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit testdddiff;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, testregistry, fpcunit, fpdddiff, fpdatadict;

type

  { TMyDiff }

  TMyDiff = class (TCustomDDDiffer)
  private
    FMsg: TStringlist;
    function GetIndexName (ID : TDDIndexDef) : string;
    function GetFieldName (FD : TDDFieldDef) : string;
  protected
    procedure TableDifference (DiffType: TDifferenceType; SourceTable, TargetTable: TDDTableDef); override;
    procedure IndexDifference (DiffType: TDifferenceType; SourceIndex, TargetIndex: TDDIndexDef); override;
    procedure FieldDifference (DiffType: TDifferenceType; SourceField, TargetField: TDDFieldDef); override;
  public
    Constructor create;
    destructor destroy; override;
  public
    property Messages : TStringlist read FMsg;
  end;

  { TTestDDDiff }

  TTestDDDiff = class (TTestcase)
  private
    Differ : TMyDiff;
    SourceDD, TargetDD : TFPDataDictionary;
    procedure SetupSourceDD;
    procedure SetupTargetDD;
    function CreateTable (DD: TFPDataDictionary; tablename:string) : TDDTableDef;
    procedure AssertMessageCount (ACount: integer);
    procedure AssertMessage (AMessage: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestEquals;
    procedure TestSourceTable;
    procedure TestTargetTable;
    procedure TestSourceField;
    procedure TestTargetField;
    procedure TestSourceIndex;
    procedure TestTargetIndex;
    procedure TestFieldType;
    procedure TestFieldSize;
    procedure TestFieldPrecision;
    procedure TestFieldDefExpression;
    procedure TestFieldRequired;
    procedure TestIndexOptions;
    procedure TestIndexExpression;
    procedure TestIndexFields;
    procedure TestIndexDescFields;
    procedure TestIndexCaseInsFields;
  end;

  { TObjectDiff }

  // Differ recording every typed callback as 'Kind:Type:Name'
  TObjectDiff = class (TCustomDDDiffer)
  private
    FMsg: TStringList;
    procedure Rec(const aKind: String; aDiffType: TDifferenceType; aSource, aTarget: TPersistent);
  protected
    procedure DomainDifference (DiffType: TDifferenceType; SourceDomain, TargetDomain: TDDDomainDef); override;
    procedure SequenceDifference (DiffType: TDifferenceType; SourceSequence, TargetSequence: TDDSequenceDef); override;
    procedure ForeignKeyDifference (DiffType: TDifferenceType; SourceKey, TargetKey: TDDForeignKeyDef); override;
    procedure CheckConstraintDifference (DiffType: TDifferenceType; SourceCheck, TargetCheck: TDDCheckConstraintDef); override;
    procedure UniqueConstraintDifference (DiffType: TDifferenceType; SourceUnique, TargetUnique: TDDUniqueConstraintDef); override;
    procedure SchemaDifference (DiffType: TDifferenceType; SourceSchema, TargetSchema: TDDSchemaDef); override;
    procedure ViewDifference (DiffType: TDifferenceType; SourceView, TargetView: TDDViewDef); override;
    procedure ProcedureDifference (DiffType: TDifferenceType; SourceProc, TargetProc: TDDProcedureDef); override;
    procedure TriggerDifference (DiffType: TDifferenceType; SourceTrigger, TargetTrigger: TDDTriggerDef); override;
    procedure ExceptionDifference (DiffType: TDifferenceType; SourceException, TargetException: TDDExceptionDef); override;
    procedure RoleDifference (DiffType: TDifferenceType; SourceRole, TargetRole: TDDRoleDef); override;
    procedure GrantDifference (DiffType: TDifferenceType; SourceGrant, TargetGrant: TDDGrantDef); override;
    procedure UserTypeDifference (DiffType: TDifferenceType; SourceType, TargetType: TDDUserTypeDef); override;
  public
    constructor Create;
    destructor Destroy; override;
    property Messages : TStringList read FMsg;
  end;

  { TTestDDDiffer }

  // Tests of TDDDiffer and TDDDifferenceList for every object type
  TTestDDDiffer = class (TTestcase)
  private
    FDiffer : TDDDiffer;
    FSource, FTarget : TFPDataDictionary;
    function Diffs : TDDDifferenceList;
    procedure DoCompare;
    procedure AssertSingle(const aMsg: String; aDiffType: TDifferenceType; aObjectType: TObjectType;
      const aName: String; const aChanged: String = '');
    procedure DoTypeEquivalent(Sender: TObject; aSource, aTarget: TObject; const aPropName, aSourceValue,
      aTargetValue: String; var aEqual: Boolean);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestEqual;
    procedure TestCallbacksForEveryType;
    procedure TestDomainsAndSequencesCompared;
    procedure TestTableMissing;
    procedure TestTableSurplus;
    procedure TestTableDifferent;
    procedure TestFieldMissing;
    procedure TestFieldSurplus;
    procedure TestFieldDifferent;
    procedure TestFieldBlobSize;
    procedure TestIndexDifferent;
    procedure TestIncludedFieldsDifferent;
    procedure TestIncludedFieldsCase;
    procedure TestForeignKeyMissing;
    procedure TestForeignKeyDifferent;
    procedure TestCheckDifferent;
    procedure TestUniqueSurplus;
    procedure TestSequenceDifferent;
    procedure TestSequenceDataType;
    procedure TestDomainDifferent;
    procedure TestSchemaMissing;
    procedure TestViewDifferent;
    procedure TestViewFields;
    procedure TestProcedureParams;
    procedure TestProcedureSurplus;
    procedure TestRoutineCharacteristics;
    procedure TestTriggerDifferent;
    procedure TestExceptionDifferent;
    procedure TestRoleSurplus;
    procedure TestGrantDifferent;
    procedure TestUserTypeValues;
    procedure TestKindFilter;
    procedure TestIgnoreProperty;
    procedure TestIgnoreClassProperty;
    procedure TestIgnoreClass;
    procedure TestIgnoreClientProperties;
    procedure TestCaseInsensitiveNames;
    procedure TestCaseSensitiveNames;
    procedure TestSourceExact;
    procedure TestSourceWhiteSpace;
    procedure TestSourceCase;
    procedure TestTypeEquivalenceHook;
    procedure TestSchemaQualifiedMatch;
    procedure TestListHelpers;
    procedure TestCompareClearsList;
  end;

// Fill aDD with a dictionary that has one object of every type
procedure BuildDiffDictionary(aDD: TFPDataDictionary);


implementation

uses db;

{ TMyDiff }

function TMyDiff.GetIndexName(ID: TDDIndexDef): string;
begin
  result := TDDIndexdefs(ID.Collection).TableName + '.' + ID.IndexName;
end;

function TMyDiff.GetFieldName(FD: TDDFieldDef): string;
begin
  result := TDDFielddefs(FD.Collection).TableName + '.' + FD.FieldName;
end;

procedure TMyDiff.TableDifference(DiffType: TDifferenceType; SourceTable,
  TargetTable: TDDTableDef);
begin
  case DiffType of
    dtMissing: FMsg.Add (format('ST %s', [SourceTable.TableName]));
    dtSurplus: FMsg.Add (format('TT %s', [TargetTable.TableName]));
    dtDifferent: FMsg.Add (format('DT', [TargetTable.TableName]));
  end;
end;

procedure TMyDiff.IndexDifference(DiffType: TDifferenceType; SourceIndex,
  TargetIndex: TDDIndexDef);
begin
  case DiffType of
    dtMissing: FMsg.Add (format('SI %s', [getindexname(SourceIndex)]));
    dtSurplus: FMsg.Add (format('TI %s', [getindexname(TargetIndex)]));
    dtDifferent: FMsg.Add (format('DI %s', [getindexname(TargetIndex)]));
  end;
end;

procedure TMyDiff.FieldDifference(DiffType: TDifferenceType; SourceField,
  TargetField: TDDFieldDef);
begin
  case DiffType of
    dtMissing: FMsg.Add (format('SF %s', [getfieldname(SourceField)]));
    dtSurplus: FMsg.Add (format('TF %s', [getfieldname(TargetField)]));
    dtDifferent: FMsg.Add (format('DF %s', [getfieldname(TargetField)]));
  end;
end;

constructor TMyDiff.create;
begin
  inherited;
  FMsg := TStringlist.Create;
end;

destructor TMyDiff.destroy;
begin
  FMsg.Free;
  inherited destroy;
end;

{ TTestDDDiff }

procedure TTestDDDiff.SetupSourceDD;
begin
  SourceDD := TFPDataDictionary.Create;
  CreateTable (SourceDD, 'EERSTE');
  CreateTable (SourceDD, 'TWEEDE');
end;

procedure TTestDDDiff.SetupTargetDD;
begin
  TargetDD := TFPDataDictionary.Create;
  CreateTable (TargetDD, 'EERSTE');
  CreateTable (TargetDD, 'TWEEDE');
end;

function TTestDDDiff.CreateTable(DD: TFPDataDictionary; tablename: string): TDDTableDef;
begin
  result := dd.Tables.AddTable(tablename);
  with result.Fields.AddField('ID') do
    begin
    FieldType := ftLargeint;
    Required:=True;
    end;
  with result.Fields.AddField('eerste') do
    begin
    FieldType := ftString;
    Required:=True;
    Size := 25;
    end;
  with result.Fields.AddField('Tweede') do
    begin
    FieldType := ftFloat;
    Required:=False;
    Size := 12;
    Precision := 4;
    end;
  with result.Fields.AddField('Extralang') do
    begin
    FieldType := ftString;
    Required:=false;
    Size := 1024;
    end;
  with result.Indexes.AddDDIndexDef('Primary') do
    begin
    Fields:='ID';
    options := [ixPrimary];
    end;
  with result.Indexes.AddDDIndexDef('UniqueEerste') do
    begin
    Fields:='eerste,tweede';
    DescFields:='eerste';
    options := [ixUnique];
    end;
end;

procedure TTestDDDiff.AssertMessageCount(ACount: integer);
begin
  AssertEquals('Number of differences', ACount, Differ.Messages.count);
end;

procedure TTestDDDiff.AssertMessage(AMessage: string);
begin
  if Differ.Messages.count > 1 then
    Fail ('More differences then expected: expected '+AMessage+', got '+differ.Messages.Commatext)
  else if Differ.messages.count = 0 then
    Fail ('No differences found, expected 1: '+AMessage);
  AssertEquals ('Difference detected,', AMessage, Differ.Messages[0])
end;

procedure TTestDDDiff.SetUp;
begin
  inherited SetUp;
  SetupSourceDD;
  SetupTargetDD;
  Differ := TMyDiff.Create;
  Differ.SourceDD := SourceDD;
  Differ.TargetDD := TargetDD;
end;

procedure TTestDDDiff.TearDown;
begin
  Differ.Free;
  FreeAndNil(SourceDD);
  FreeAndNil(TargetDD);
  inherited TearDown;
end;

procedure TTestDDDiff.TestEquals;
begin
  Differ.Compare(diffAll);
  AssertMessageCount (0);
end;

procedure TTestDDDiff.TestSourceTable;
begin
  SourceDD.Tables.AddTable ('eentabel');
  Differ.Compare(diffAll);
  AssertMessageCount (1);
  AssertMessage ('ST eentabel');
end;

procedure TTestDDDiff.TestTargetTable;
begin
  TargetDD.Tables.AddTable ('eentabel');
  Differ.Compare(diffAll);
  AssertMessageCount (1);
  AssertMessage ('TT eentabel');
end;

procedure TTestDDDiff.TestSourceField;
begin
  with SourceDD.Tables.TableByName('TWEEDE').AddField ('extra') do
    begin
    FieldType := ftCurrency;
    size := 12;
    precision := 2;
    required := true;
    end;
  Differ.Compare(diffAll);
  AssertMessageCount (1);
  AssertMessage ('SF TWEEDE.extra');
end;

procedure TTestDDDiff.TestTargetField;
begin
  with TargetDD.Tables.TableByName('TWEEDE').AddField ('extra') do
    begin
    FieldType := ftCurrency;
    size := 12;
    precision := 2;
    required := true;
    end;
  Differ.Compare(diffAll);
  AssertMessageCount (1);
  AssertMessage ('TF TWEEDE.extra');
end;

procedure TTestDDDiff.TestSourceIndex;
begin
  with SourceDD.Tables.TableByName('TWEEDE').Indexes.AddIndex ('extra') do
    begin
    Fields := 'Tweede';
    Options := [ixUnique];
    end;
  Differ.Compare(diffAll);
  AssertMessageCount (1);
  AssertMessage ('SI TWEEDE.extra');
end;

procedure TTestDDDiff.TestTargetIndex;
begin
  with TargetDD.Tables.TableByName('TWEEDE').Indexes.AddIndex ('extra') do
    begin
    Fields := 'Tweede';
    Options := [ixUnique];
    end;
  Differ.Compare(diffAll);
  AssertMessageCount (1);
  AssertMessage ('TI TWEEDE.extra');
end;

procedure TTestDDDiff.TestFieldType;
begin
  with SourceDD.Tables.TableByName('TWEEDE').Fields.FieldByName ('tweede') do
    FieldType := ftCurrency;
  Differ.Compare(diffAll);
  AssertMessageCount (1);
  AssertMessage ('DF TWEEDE.Tweede');
end;

procedure TTestDDDiff.TestFieldSize;
begin
  with SourceDD.Tables.TableByName('TWEEDE').Fields.FieldByName ('tweede') do
    Size := 16;
  Differ.Compare(diffAll);
  AssertMessageCount (1);
  AssertMessage ('DF TWEEDE.Tweede');
end;

procedure TTestDDDiff.TestFieldPrecision;
begin
  with SourceDD.Tables.TableByName('TWEEDE').Fields.FieldByName ('tweede') do
    Precision := 0;
  Differ.Compare(diffAll);
  AssertMessageCount (1);
  AssertMessage ('DF TWEEDE.Tweede');
end;

procedure TTestDDDiff.TestFieldDefExpression;
begin
  with SourceDD.Tables.TableByName('TWEEDE').Fields.FieldByName ('tweede') do
    DefaultExpression := '258.2345';
  Differ.Compare(diffAll);
  AssertMessageCount (1);
  AssertMessage ('DF TWEEDE.Tweede');
end;

procedure TTestDDDiff.TestFieldRequired;
begin
  with SourceDD.Tables.TableByName('TWEEDE').Fields.FieldByName ('tweede') do
    Required := true;
  Differ.Compare(diffAll);
  AssertMessageCount (1);
  AssertMessage ('DF TWEEDE.Tweede');
end;

procedure TTestDDDiff.TestIndexOptions;
begin
  with SourceDD.Tables.TableByName('TWEEDE').Indexes.IndexByName('UniqueEerste') do
    Options := [ixUnique, ixDescending];
  Differ.Compare(diffAll);
  AssertMessageCount (1);
  AssertMessage ('DI TWEEDE.UniqueEerste');
end;

procedure TTestDDDiff.TestIndexExpression;
begin
  with SourceDD.Tables.TableByName('TWEEDE').Indexes.IndexByName('UniqueEerste') do
    Expression := 'Eerste+Tweede';
  Differ.Compare(diffAll);
  AssertMessageCount (1);
  AssertMessage ('DI TWEEDE.UniqueEerste');
end;

procedure TTestDDDiff.TestIndexFields;
begin
  with SourceDD.Tables.TableByName('TWEEDE').Indexes.IndexByName('UniqueEerste') do
    Fields := 'Eerste';
  Differ.Compare(diffAll);
  AssertMessageCount (1);
  AssertMessage ('DI TWEEDE.UniqueEerste');
end;

procedure TTestDDDiff.TestIndexDescFields;
begin
  with SourceDD.Tables.TableByName('TWEEDE').Indexes.IndexByName('UniqueEerste') do
    DescFields := 'Tweede';
  Differ.Compare(diffAll);
  AssertMessageCount (1);
  AssertMessage ('DI TWEEDE.UniqueEerste');
end;

procedure TTestDDDiff.TestIndexCaseInsFields;
begin
  with SourceDD.Tables.TableByName('TWEEDE').Indexes.IndexByName('UniqueEerste') do
    CaseInsFields := 'Eesrte';
  Differ.Compare(diffAll);
  AssertMessageCount (1);
  AssertMessage ('DI TWEEDE.UniqueEerste');
end;

{ Shared dictionary }

procedure BuildDiffDictionary(aDD: TFPDataDictionary);

var
  lTable, lDetail: TDDTableDef;
  lProc: TDDProcedureDef;
  lType: TDDUserTypeDef;

begin
  aDD.Clear;
  aDD.Schemas.AddSchema('S1');
  with aDD.Domains.AddDomain('D_CODE') do
    begin
    FieldType:=ftString;
    Size:=10;
    Required:=True;
    CheckConstraint:='VALUE = UPPER(VALUE)';
    end;
  lType:=aDD.UserTypes.AddUserType('T_STATUS');
  lType.Kind:=utEnum;
  lType.Values.Add('new');
  lType.Values.Add('paid');
  with aDD.Sequences.AddSequence('SEQ_ID') do
    begin
    StartValue:=1;
    Increment:=1;
    end;
  aDD.Exceptions.AddException('E_STOCK').Message:='No stock';
  lTable:=aDD.Tables.AddTable('MASTER');
  with lTable.Fields.AddField('ID') do
    begin
    FieldType:=ftInteger;
    Required:=True;
    end;
  with lTable.Fields.AddField('NAME') do
    begin
    FieldType:=ftString;
    Size:=40;
    end;
  with lTable.Fields.AddField('NOTES') do
    FieldType:=ftMemo;
  with lTable.Indexes.AddIndex('PK_MASTER') do
    begin
    Fields:='ID';
    Options:=[ixPrimary];
    end;
  lTable.Indexes.AddIndex('IDX_MASTER_NAME').Fields:='NAME';
  lTable.CheckConstraints.AddCheckConstraint('CK_MASTER_ID').Expression:='ID > 0';
  lTable.UniqueConstraints.AddUniqueConstraint('UQ_MASTER_NAME').Fields:='NAME';
  lDetail:=aDD.Tables.AddTable('DETAIL');
  with lDetail.Fields.AddField('ID') do
    begin
    FieldType:=ftInteger;
    Required:=True;
    end;
  with lDetail.Fields.AddField('MASTER_ID') do
    FieldType:=ftInteger;
  with lDetail.ForeignKeys.AddForeignKey('FK_DETAIL_MASTER') do
    begin
    KeyFields:='MASTER_ID';
    ReferencesTable:='MASTER';
    ReferencedFields:='ID';
    OnDelete:=faCascade;
    end;
  with aDD.Views.AddView('V_MASTER') do
    Source:='SELECT ID, NAME FROM MASTER';
  lProc:=aDD.Procedures.AddProcedure('P_COUNT');
  lProc.Kind:=pkFunction;
  lProc.ReturnFieldType:=ftInteger;
  lProc.Body:='BEGIN RETURN 1; END';
  with lProc.Params.AddParam('A_ID') do
    FieldType:=ftInteger;
  with aDD.Triggers.AddTrigger('TR_MASTER','MASTER') do
    begin
    Timing:=trBefore;
    Events:=[teInsert];
    Body:='BEGIN END';
    end;
  aDD.Roles.AddRole('R_READER');
  aDD.Grants.AddGrant(otTable,'MASTER','R_READER').Privileges:=[gpSelect];
end;


{ TObjectDiff }

constructor TObjectDiff.Create;

begin
  inherited Create;
  FMsg:=TStringList.Create;
end;


destructor TObjectDiff.Destroy;

begin
  FMsg.Free;
  inherited Destroy;
end;


procedure TObjectDiff.Rec(const aKind: String; aDiffType: TDifferenceType; aSource, aTarget: TPersistent);

const
  TypeNames : array[TDifferenceType] of String = ('Missing','Different','Surplus');

var
  lObject: TPersistent;

begin
  lObject:=aSource;
  if lObject=nil then
    lObject:=aTarget;
  FMsg.Add(aKind+':'+TypeNames[aDiffType]+':'+DDObjectName(lObject));
end;


procedure TObjectDiff.DomainDifference(DiffType: TDifferenceType; SourceDomain, TargetDomain: TDDDomainDef);

begin
  Rec('Domain',DiffType,SourceDomain,TargetDomain);
end;


procedure TObjectDiff.SequenceDifference(DiffType: TDifferenceType; SourceSequence, TargetSequence: TDDSequenceDef);

begin
  Rec('Sequence',DiffType,SourceSequence,TargetSequence);
end;


procedure TObjectDiff.ForeignKeyDifference(DiffType: TDifferenceType; SourceKey, TargetKey: TDDForeignKeyDef);

begin
  Rec('ForeignKey',DiffType,SourceKey,TargetKey);
end;


procedure TObjectDiff.CheckConstraintDifference(DiffType: TDifferenceType; SourceCheck, TargetCheck: TDDCheckConstraintDef);

begin
  Rec('Check',DiffType,SourceCheck,TargetCheck);
end;


procedure TObjectDiff.UniqueConstraintDifference(DiffType: TDifferenceType; SourceUnique, TargetUnique: TDDUniqueConstraintDef);

begin
  Rec('Unique',DiffType,SourceUnique,TargetUnique);
end;


procedure TObjectDiff.SchemaDifference(DiffType: TDifferenceType; SourceSchema, TargetSchema: TDDSchemaDef);

begin
  Rec('Schema',DiffType,SourceSchema,TargetSchema);
end;


procedure TObjectDiff.ViewDifference(DiffType: TDifferenceType; SourceView, TargetView: TDDViewDef);

begin
  Rec('View',DiffType,SourceView,TargetView);
end;


procedure TObjectDiff.ProcedureDifference(DiffType: TDifferenceType; SourceProc, TargetProc: TDDProcedureDef);

begin
  Rec('Procedure',DiffType,SourceProc,TargetProc);
end;


procedure TObjectDiff.TriggerDifference(DiffType: TDifferenceType; SourceTrigger, TargetTrigger: TDDTriggerDef);

begin
  Rec('Trigger',DiffType,SourceTrigger,TargetTrigger);
end;


procedure TObjectDiff.ExceptionDifference(DiffType: TDifferenceType; SourceException, TargetException: TDDExceptionDef);

begin
  Rec('Exception',DiffType,SourceException,TargetException);
end;


procedure TObjectDiff.RoleDifference(DiffType: TDifferenceType; SourceRole, TargetRole: TDDRoleDef);

begin
  Rec('Role',DiffType,SourceRole,TargetRole);
end;


procedure TObjectDiff.GrantDifference(DiffType: TDifferenceType; SourceGrant, TargetGrant: TDDGrantDef);

begin
  Rec('Grant',DiffType,SourceGrant,TargetGrant);
end;


procedure TObjectDiff.UserTypeDifference(DiffType: TDifferenceType; SourceType, TargetType: TDDUserTypeDef);

begin
  Rec('UserType',DiffType,SourceType,TargetType);
end;


{ TTestDDDiffer }

procedure TTestDDDiffer.SetUp;

begin
  inherited SetUp;
  FSource:=TFPDataDictionary.Create;
  FTarget:=TFPDataDictionary.Create;
  BuildDiffDictionary(FSource);
  BuildDiffDictionary(FTarget);
  FDiffer:=TDDDiffer.Create;
  FDiffer.SourceDD:=FSource;
  FDiffer.TargetDD:=FTarget;
end;


procedure TTestDDDiffer.TearDown;

begin
  FreeAndNil(FDiffer);
  FreeAndNil(FSource);
  FreeAndNil(FTarget);
  inherited TearDown;
end;


function TTestDDDiffer.Diffs: TDDDifferenceList;

begin
  Result:=FDiffer.Differences;
end;


procedure TTestDDDiffer.DoCompare;

begin
  FDiffer.Compare(diffAll);
end;


procedure TTestDDDiffer.AssertSingle(const aMsg: String; aDiffType: TDifferenceType; aObjectType: TObjectType;
  const aName: String; const aChanged: String);

var
  lList: TStringList;

begin
  lList:=TStringList.Create;
  try
    Diffs.ToStrings(lList);
    AssertEquals(aMsg+': one difference, got '+lList.CommaText,1,Diffs.Count);
  finally
    lList.Free;
  end;
  AssertTrue(aMsg+': difference type',aDiffType=Diffs[0].DifferenceType);
  AssertTrue(aMsg+': object type',aObjectType=Diffs[0].ObjectType);
  AssertEquals(aMsg+': object name',aName,Diffs[0].ObjectName);
  AssertEquals(aMsg+': changed properties',aChanged,Diffs[0].ChangedProperties.CommaText);
  case aDiffType of
    dtMissing:
      begin
      AssertNotNull(aMsg+': source object',Diffs[0].SourceObject);
      AssertNull(aMsg+': no target object',Diffs[0].TargetObject);
      end;
    dtSurplus:
      begin
      AssertNull(aMsg+': no source object',Diffs[0].SourceObject);
      AssertNotNull(aMsg+': target object',Diffs[0].TargetObject);
      end;
    dtDifferent:
      begin
      AssertNotNull(aMsg+': source object',Diffs[0].SourceObject);
      AssertNotNull(aMsg+': target object',Diffs[0].TargetObject);
      end;
  end;
end;


procedure TTestDDDiffer.DoTypeEquivalent(Sender: TObject; aSource, aTarget: TObject; const aPropName,
  aSourceValue, aTargetValue: String; var aEqual: Boolean);

begin
  if (aPropName='DBTypeName') and SameText(aSourceValue,'VARCHAR(40)')
     and SameText(aTargetValue,'character varying(40)') then
    aEqual:=True;
end;


procedure TTestDDDiffer.TestEqual;

begin
  DoCompare;
  AssertEquals('Equal dictionaries have no differences',0,Diffs.Count);
end;


procedure TTestDDDiffer.TestCallbacksForEveryType;

var
  lDiff: TObjectDiff;

begin
  FTarget.Clear;
  lDiff:=TObjectDiff.Create;
  try
    lDiff.SourceDD:=FSource;
    lDiff.TargetDD:=FTarget;
    lDiff.Compare(diffAll);
    AssertTrue('Schema callback',lDiff.Messages.IndexOf('Schema:Missing:S1')>=0);
    AssertTrue('Domain callback',lDiff.Messages.IndexOf('Domain:Missing:D_CODE')>=0);
    AssertTrue('User type callback',lDiff.Messages.IndexOf('UserType:Missing:T_STATUS')>=0);
    AssertTrue('Sequence callback',lDiff.Messages.IndexOf('Sequence:Missing:SEQ_ID')>=0);
    AssertTrue('Exception callback',lDiff.Messages.IndexOf('Exception:Missing:E_STOCK')>=0);
    AssertTrue('View callback',lDiff.Messages.IndexOf('View:Missing:V_MASTER')>=0);
    AssertTrue('Procedure callback',lDiff.Messages.IndexOf('Procedure:Missing:P_COUNT')>=0);
    AssertTrue('Trigger callback',lDiff.Messages.IndexOf('Trigger:Missing:TR_MASTER')>=0);
    AssertTrue('Role callback',lDiff.Messages.IndexOf('Role:Missing:R_READER')>=0);
    AssertTrue('Grant callback',lDiff.Messages.IndexOf('Grant:Missing:MASTER:R_READER')>=0);
    lDiff.Messages.Clear;
    BuildDiffDictionary(FTarget);
    FTarget.Tables.TableByName('DETAIL').ForeignKeys[0].OnDelete:=faNoAction;
    FTarget.Tables.TableByName('MASTER').CheckConstraints[0].Expression:='ID >= 0';
    FTarget.Tables.TableByName('MASTER').UniqueConstraints[0].Fields:='ID';
    lDiff.Compare(diffAll);
    AssertEquals('Table-level callbacks','Check:Different:CK_MASTER_ID,Unique:Different:UQ_MASTER_NAME,ForeignKey:Different:FK_DETAIL_MASTER',
                 lDiff.Messages.CommaText);
  finally
    lDiff.Free;
  end;
end;


procedure TTestDDDiffer.TestDomainsAndSequencesCompared;

var
  lDiff: TObjectDiff;

begin
  FSource.Domains.AddDomain('D_EXTRA').FieldType:=ftInteger;
  FTarget.Sequences.AddSequence('SEQ_EXTRA');
  lDiff:=TObjectDiff.Create;
  try
    lDiff.SourceDD:=FSource;
    lDiff.TargetDD:=FTarget;
    lDiff.Compare(diffAll);
    AssertEquals('Compare reports domains and sequences','Domain:Missing:D_EXTRA,Sequence:Surplus:SEQ_EXTRA',
                 lDiff.Messages.CommaText);
    lDiff.Messages.Clear;
    lDiff.Compare(diffAll-[DiffDomains,DiffSequences]);
    AssertEquals('Domains and sequences follow the kind set',0,lDiff.Messages.Count);
  finally
    lDiff.Free;
  end;
end;


procedure TTestDDDiffer.TestTableMissing;

begin
  FSource.Tables.AddTable('EXTRA').AddField('ID').FieldType:=ftInteger;
  DoCompare;
  AssertSingle('Missing table',dtMissing,otTable,'EXTRA');
  AssertSame('Owning table of a table is the table itself',FSource.Tables.TableByName('EXTRA'),Diffs[0].SourceTable);
end;


procedure TTestDDDiffer.TestTableSurplus;

begin
  FTarget.Tables.AddTable('EXTRA');
  DoCompare;
  AssertSingle('Surplus table',dtSurplus,otTable,'EXTRA');
  AssertSame('Target table',FTarget.Tables.TableByName('EXTRA'),Diffs[0].TargetTable);
end;


procedure TTestDDDiffer.TestTableDifferent;

begin
  FSource.Tables.TableByName('MASTER').Comment:='Masters';
  DoCompare;
  AssertSingle('Table comment',dtDifferent,otTable,'MASTER','Comment');
end;


procedure TTestDDDiffer.TestFieldMissing;

begin
  FSource.Tables.TableByName('MASTER').AddField('EXTRA').FieldType:=ftDate;
  DoCompare;
  AssertSingle('Missing field',dtMissing,otField,'EXTRA');
  AssertEquals('Table of the field','MASTER',Diffs[0].TableName);
  AssertSame('Source table',FSource.Tables.TableByName('MASTER'),Diffs[0].SourceTable);
  AssertNull('No target table for a missing field',Diffs[0].TargetTable);
end;


procedure TTestDDDiffer.TestFieldSurplus;

begin
  FTarget.Tables.TableByName('MASTER').AddField('EXTRA').FieldType:=ftDate;
  DoCompare;
  AssertSingle('Surplus field',dtSurplus,otField,'EXTRA');
  AssertSame('Target table',FTarget.Tables.TableByName('MASTER'),Diffs[0].TargetTable);
end;


procedure TTestDDDiffer.TestFieldDifferent;

begin
  with FSource.Tables.TableByName('MASTER').Fields.FieldByName('NAME') do
    begin
    Size:=60;
    Required:=True;
    end;
  DoCompare;
  AssertSingle('Changed field',dtDifferent,otField,'NAME','Required,Size');
  AssertSame('Source table',FSource.Tables.TableByName('MASTER'),Diffs[0].SourceTable);
  AssertSame('Target table',FTarget.Tables.TableByName('MASTER'),Diffs[0].TargetTable);
  AssertTrue('IsChanged',Diffs[0].IsChanged('size'));
  AssertFalse('IsChanged on an unchanged property',Diffs[0].IsChanged('FieldType'));
end;


procedure TTestDDDiffer.TestFieldBlobSize;

begin
  FSource.Tables.TableByName('MASTER').Fields.FieldByName('NOTES').Size:=80;
  DoCompare;
  AssertEquals('Size of a memo field is not compared',0,Diffs.Count);
end;


procedure TTestDDDiffer.TestIndexDifferent;

begin
  FSource.Tables.TableByName('MASTER').Indexes.IndexByName('IDX_MASTER_NAME').WhereClause:='NAME IS NOT NULL';
  DoCompare;
  AssertSingle('Changed index',dtDifferent,otIndexDef,'IDX_MASTER_NAME','WhereClause');
end;


procedure TTestDDDiffer.TestIncludedFieldsDifferent;

begin
  FSource.Tables.TableByName('MASTER').Indexes.IndexByName('IDX_MASTER_NAME').IncludedFields:='ID';
  DoCompare;
  AssertSingle('Changed included fields',dtDifferent,otIndexDef,'IDX_MASTER_NAME','IncludedFields');
end;


procedure TTestDDDiffer.TestIncludedFieldsCase;

begin
  FSource.Tables.TableByName('MASTER').Indexes.IndexByName('IDX_MASTER_NAME').IncludedFields:='ID';
  FTarget.Tables.TableByName('MASTER').Indexes.IndexByName('IDX_MASTER_NAME').IncludedFields:='id';
  DoCompare;
  AssertEquals('Included field names compared without case',0,Diffs.Count);
end;


procedure TTestDDDiffer.TestForeignKeyMissing;

begin
  with FSource.Tables.TableByName('MASTER').ForeignKeys.AddForeignKey('FK_SELF') do
    begin
    KeyFields:='ID';
    ReferencesTable:='MASTER';
    ReferencedFields:='ID';
    end;
  DoCompare;
  AssertSingle('Missing foreign key',dtMissing,otForeignKeyDef,'FK_SELF');
  AssertEquals('Table of the key','MASTER',Diffs[0].TableName);
end;


procedure TTestDDDiffer.TestForeignKeyDifferent;

begin
  with FSource.Tables.TableByName('DETAIL').ForeignKeys[0] do
    begin
    OnDelete:=faSetNull;
    OnUpdate:=faCascade;
    end;
  DoCompare;
  AssertSingle('Changed foreign key',dtDifferent,otForeignKeyDef,'FK_DETAIL_MASTER','OnDelete,OnUpdate');
  AssertEquals('Table of the key','DETAIL',Diffs[0].TableName);
end;


procedure TTestDDDiffer.TestCheckDifferent;

begin
  FSource.Tables.TableByName('MASTER').CheckConstraints[0].Expression:='ID > 10';
  DoCompare;
  AssertSingle('Changed check',dtDifferent,otCheckConstraintDef,'CK_MASTER_ID','Expression');
end;


procedure TTestDDDiffer.TestUniqueSurplus;

begin
  FTarget.Tables.TableByName('MASTER').UniqueConstraints.AddUniqueConstraint('UQ_EXTRA').Fields:='ID;NAME';
  DoCompare;
  AssertSingle('Surplus unique',dtSurplus,otUniqueConstraintDef,'UQ_EXTRA');
  AssertSame('Target table',FTarget.Tables.TableByName('MASTER'),Diffs[0].TargetTable);
end;


procedure TTestDDDiffer.TestSequenceDifferent;

begin
  with FSource.Sequences.SequenceByName('SEQ_ID') do
    begin
    Increment:=10;
    Cycle:=True;
    end;
  DoCompare;
  AssertSingle('Changed sequence',dtDifferent,otSequenceDef,'SEQ_ID','Increment,Cycle');
  AssertNull('No table for a sequence',Diffs[0].OwnerTable);
end;


procedure TTestDDDiffer.TestSequenceDataType;

begin
  FSource.Sequences.SequenceByName('SEQ_ID').DataType:=ftInteger;
  DoCompare;
  AssertSingle('Changed sequence type',dtDifferent,otSequenceDef,'SEQ_ID','DataType');
end;


procedure TTestDDDiffer.TestDomainDifferent;

begin
  FSource.Domains.DomainByName('D_CODE').DefaultExpression:='''X''';
  DoCompare;
  AssertSingle('Changed domain',dtDifferent,otDomainDef,'D_CODE','DefaultExpression');
end;


procedure TTestDDDiffer.TestSchemaMissing;

begin
  FSource.Schemas.AddSchema('S2');
  DoCompare;
  AssertSingle('Missing schema',dtMissing,otSchemaDef,'S2');
end;


procedure TTestDDDiffer.TestViewDifferent;

begin
  FSource.Views.ViewByName('V_MASTER').Source:='SELECT ID FROM MASTER';
  DoCompare;
  AssertSingle('Changed view',dtDifferent,otViewDef,'V_MASTER','Source');
end;


procedure TTestDDDiffer.TestViewFields;

begin
  FSource.Views.ViewByName('V_MASTER').Fields.AddField('ID').FieldType:=ftInteger;
  DoCompare;
  AssertEquals('View fields are not compared by default',0,Diffs.Count);
  FDiffer.CompareViewFields:=True;
  DoCompare;
  AssertSingle('View fields compared',dtDifferent,otViewDef,'V_MASTER','Fields');
end;


procedure TTestDDDiffer.TestProcedureParams;

begin
  FSource.Procedures.ProcedureByName('P_COUNT').Params[0].FieldType:=ftLargeint;
  DoCompare;
  AssertSingle('Changed parameter',dtDifferent,otProcedureDef,'P_COUNT','Params');
  FSource.Procedures.ProcedureByName('P_COUNT').Params[0].FieldType:=ftInteger;
  FSource.Procedures.ProcedureByName('P_COUNT').Params.AddParam('A_EXTRA');
  DoCompare;
  AssertSingle('Extra parameter',dtDifferent,otProcedureDef,'P_COUNT','Params');
end;


procedure TTestDDDiffer.TestProcedureSurplus;

begin
  FTarget.Procedures.AddProcedure('P_OLD').Body:='BEGIN END';
  DoCompare;
  AssertSingle('Surplus procedure',dtSurplus,otProcedureDef,'P_OLD');
end;


procedure TTestDDDiffer.TestRoutineCharacteristics;

begin
  with FSource.Procedures.ProcedureByName('P_COUNT') do
    begin
    SQLSecurity:=sqsDefiner;
    DataAccess:=dacReadsSQLData;
    Volatility:=volStable;
    end;
  DoCompare;
  AssertSingle('Changed routine characteristics',dtDifferent,otProcedureDef,'P_COUNT',
    'SQLSecurity,DataAccess,Volatility');
end;


procedure TTestDDDiffer.TestTriggerDifferent;

begin
  FSource.Triggers.FindTrigger('TR_MASTER','MASTER').Events:=[teInsert,teUpdate];
  DoCompare;
  AssertSingle('Changed trigger',dtDifferent,otTriggerDef,'TR_MASTER','Events');
  AssertSame('Source table of the trigger',FSource.Tables.TableByName('MASTER'),Diffs[0].SourceTable);
  AssertSame('Target table of the trigger',FTarget.Tables.TableByName('MASTER'),Diffs[0].TargetTable);
  AssertEquals('Description','Different Trigger MASTER.TR_MASTER (Events)',Diffs[0].AsString);
end;


procedure TTestDDDiffer.TestExceptionDifferent;

begin
  FSource.Exceptions.ExceptionByName('E_STOCK').Message:='Out of stock';
  DoCompare;
  AssertSingle('Changed exception',dtDifferent,otExceptionDef,'E_STOCK','Message');
end;


procedure TTestDDDiffer.TestRoleSurplus;

begin
  FTarget.Roles.AddRole('R_WRITER');
  DoCompare;
  AssertSingle('Surplus role',dtSurplus,otRoleDef,'R_WRITER');
end;


procedure TTestDDDiffer.TestGrantDifferent;

begin
  FSource.Grants.FindGrant(otTable,'MASTER','R_READER').Privileges:=[gpSelect,gpInsert];
  DoCompare;
  AssertSingle('Changed grant',dtDifferent,otGrantDef,'MASTER:R_READER','Privileges');
end;


procedure TTestDDDiffer.TestUserTypeValues;

begin
  FSource.UserTypes.UserTypeByName('T_STATUS').Values.Add('shipped');
  DoCompare;
  AssertSingle('Changed enum values',dtDifferent,otUserTypeDef,'T_STATUS','Values');
end;


procedure TTestDDDiffer.TestKindFilter;

begin
  FSource.Views.ViewByName('V_MASTER').Source:='SELECT 1';
  FSource.Tables.TableByName('MASTER').Fields.FieldByName('NAME').Size:=10;
  FDiffer.Compare([DiffTables,DiffFields]);
  AssertSingle('Only fields compared',dtDifferent,otField,'NAME','Size');
  FDiffer.Compare([DiffViews]);
  AssertSingle('Only views compared',dtDifferent,otViewDef,'V_MASTER','Source');
end;


procedure TTestDDDiffer.TestIgnoreProperty;

begin
  FSource.Tables.TableByName('MASTER').Fields.FieldByName('NAME').Size:=10;
  FSource.Sequences.SequenceByName('SEQ_ID').Comment:='x';
  FDiffer.IgnoreProperties.Add('Size');
  FDiffer.IgnoreProperties.Add('Comment');
  DoCompare;
  AssertEquals('Ignored properties are not compared',0,Diffs.Count);
end;


procedure TTestDDDiffer.TestIgnoreClassProperty;

begin
  FSource.Tables.TableByName('MASTER').Fields.FieldByName('NAME').Size:=10;
  FSource.Domains.DomainByName('D_CODE').Size:=12;
  FDiffer.IgnoreProperties.Add('TDDFieldDef.Size');
  DoCompare;
  AssertSingle('Only the field size is ignored',dtDifferent,otDomainDef,'D_CODE','Size');
end;


procedure TTestDDDiffer.TestIgnoreClass;

begin
  FSource.Views.AddView('V_EXTRA').Source:='SELECT 1';
  FSource.Views.ViewByName('V_MASTER').Source:='SELECT 2';
  FDiffer.IgnoreProperties.Add('TDDViewDef');
  DoCompare;
  AssertEquals('Ignored class is left out',0,Diffs.Count);
end;


procedure TTestDDDiffer.TestIgnoreClientProperties;

begin
  with FSource.Tables.TableByName('MASTER').Fields.FieldByName('NAME') do
    begin
    DisplayWidth:=12;
    DisplayLabel:='Name';
    Visible:=False;
    end;
  DoCompare;
  AssertSingle('Client properties are compared by default',dtDifferent,otField,'NAME','DisplayLabel,DisplayWidth,Visible');
  FDiffer.IgnoreClientProperties;
  DoCompare;
  AssertEquals('Client properties ignored',0,Diffs.Count);
end;


procedure TTestDDDiffer.TestCaseInsensitiveNames;

begin
  FTarget.Tables.TableByName('MASTER').TableName:='master';
  FTarget.Tables.TableByName('master').Fields.FieldByName('NAME').FieldName:='Name';
  FTarget.Tables.TableByName('DETAIL').ForeignKeys[0].ReferencesTable:='master';
  DoCompare;
  AssertEquals('Names compared without case',0,Diffs.Count);
end;


procedure TTestDDDiffer.TestCaseSensitiveNames;

begin
  FTarget.Tables.TableByName('MASTER').Fields.FieldByName('NAME').FieldName:='Name';
  FDiffer.CaseSensitive:=True;
  DoCompare;
  AssertEquals('Missing and surplus field',2,Diffs.Count);
  AssertTrue('Missing field',(Diffs[0].DifferenceType=dtMissing) and (Diffs[0].ObjectName='NAME'));
  AssertTrue('Surplus field',(Diffs[1].DifferenceType=dtSurplus) and (Diffs[1].ObjectName='Name'));
end;


procedure TTestDDDiffer.TestSourceExact;

begin
  FSource.Views.ViewByName('V_MASTER').Source:='SELECT ID,  NAME'+LineEnding+'FROM MASTER';
  DoCompare;
  AssertSingle('White space differs',dtDifferent,otViewDef,'V_MASTER','Source');
end;


procedure TTestDDDiffer.TestSourceWhiteSpace;

begin
  FSource.Views.ViewByName('V_MASTER').Source:='  SELECT ID,  NAME'+LineEnding+'FROM MASTER ';
  FDiffer.SourceNormalization:=[snWhiteSpace];
  DoCompare;
  AssertEquals('White space normalised',0,Diffs.Count);
  FSource.Views.ViewByName('V_MASTER').Source:='select ID, NAME from MASTER';
  DoCompare;
  AssertSingle('Case still differs',dtDifferent,otViewDef,'V_MASTER','Source');
end;


procedure TTestDDDiffer.TestSourceCase;

begin
  FSource.Views.ViewByName('V_MASTER').Source:='select id,'+LineEnding+' name from master';
  FDiffer.SourceNormalization:=[snWhiteSpace,snCase];
  DoCompare;
  AssertEquals('White space and case normalised',0,Diffs.Count);
end;


procedure TTestDDDiffer.TestTypeEquivalenceHook;

begin
  FSource.Tables.TableByName('MASTER').Fields.FieldByName('NAME').DBTypeName:='VARCHAR(40)';
  FTarget.Tables.TableByName('MASTER').Fields.FieldByName('NAME').DBTypeName:='character varying(40)';
  DoCompare;
  AssertSingle('Native types differ',dtDifferent,otField,'NAME','DBTypeName');
  FDiffer.OnCompareValue:=@DoTypeEquivalent;
  DoCompare;
  AssertEquals('Hook declares the types equivalent',0,Diffs.Count);
end;


procedure TTestDDDiffer.TestSchemaQualifiedMatch;

begin
  FSource.Tables.TableByName('DETAIL').SchemaName:='S1';
  FSource.Tables.AddTable('DETAIL2').SchemaName:='S1';
  FTarget.Tables.AddTable('DETAIL2').SchemaName:='S2';
  with FTarget.Tables.AddTable('DETAIL3') do
    begin
    TableName:='DETAIL2';
    SchemaName:='S1';
    end;
  DoCompare;
  AssertEquals('Schema change and a surplus table, got '+IntToStr(Diffs.Count),2,Diffs.Count);
  AssertEquals('Unqualified table matched by name','Different Table DETAIL (SchemaName)',Diffs[0].AsString);
  AssertTrue('Qualified match first: S2.DETAIL2 is surplus',
             (Diffs[1].DifferenceType=dtSurplus) and (TDDTableDef(Diffs[1].TargetObject).SchemaName='S2'));
end;


procedure TTestDDDiffer.TestListHelpers;

var
  lList: TStringList;

begin
  FSource.Tables.TableByName('MASTER').AddField('A').FieldType:=ftInteger;
  FSource.Tables.TableByName('DETAIL').AddField('A').FieldType:=ftInteger;
  FTarget.Views.AddView('V_OLD');
  DoCompare;
  AssertEquals('Three differences',3,Diffs.Count);
  AssertEquals('CountOf missing fields',2,Diffs.CountOf(dtMissing,otField));
  AssertEquals('CountOf surplus views',1,Diffs.CountOf(dtSurplus,otViewDef));
  AssertEquals('IndexOfDifference with table',1,Diffs.IndexOfDifference(otField,'a','DETAIL'));
  AssertEquals('IndexOfDifference without table',0,Diffs.IndexOfDifference(otField,'A'));
  AssertEquals('IndexOfDifference not found',-1,Diffs.IndexOfDifference(otField,'B'));
  AssertNotNull('FindDifference',Diffs.FindDifference(otViewDef,'V_OLD'));
  lList:=TStringList.Create;
  try
    Diffs.ToStrings(lList);
    AssertEquals('ToStrings','Missing Field MASTER.A|Missing Field DETAIL.A|Surplus View V_OLD',
                 StringReplace(Trim(lList.Text),LineEnding,'|',[rfReplaceAll]));
  finally
    lList.Free;
  end;
end;


procedure TTestDDDiffer.TestCompareClearsList;

var
  lResult: TDDDifferenceList;

begin
  FSource.Roles.AddRole('R_EXTRA');
  DoCompare;
  DoCompare;
  AssertEquals('Each Compare starts with an empty list',1,Diffs.Count);
  lResult:=FDiffer.CompareDictionaries(FTarget,FSource);
  AssertSame('CompareDictionaries returns the list',Diffs,lResult);
  AssertSingle('Reversed comparison',dtSurplus,otRoleDef,'R_EXTRA');
end;


initialization

  RegisterTest('DataDict', TTestDDDiff);
  RegisterTest('DataDict', TTestDDDiffer);

end.

