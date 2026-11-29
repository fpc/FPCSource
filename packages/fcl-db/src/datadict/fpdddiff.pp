{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2008 by the Free Pascal development team

    Data Dictionary diff mechanism, compare 2 data dictionaries.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

  **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit FPDDDiff;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.Contnrs, Data.Dict.Base;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, contnrs, fpdatadict;
{$ENDIF FPC_DOTTEDUNITS}

type

  TDiffKind = (DiffTables, DiffFields, DiffIndexes, DiffSequences, DiffDomains,
               DiffForeignKeys, DiffChecks, DiffUniques, DiffSchemas, DiffViews,
               DiffProcedures, DiffTriggers, DiffExceptions, DiffRoles, DiffGrants,
               DiffUserTypes);
  TDiffKindSet = set of TDiffKind;

  // dtMissing: only in the source; dtSurplus: only in the target; dtDifferent: in both, with other properties
  TDifferenceType = (dtMissing, dtDifferent, dtSurplus);

  // Normalisation applied to source-text properties before comparing them
  TDDSourceNormalization = (snWhiteSpace, snCase);
  TDDSourceNormalizations = set of TDDSourceNormalization;

  // Decides whether two property values are equivalent; aEqual holds the result of the default rules
  TDDCompareValueEvent = procedure(Sender : TObject; aSource, aTarget : TObject; const aPropName, aSourceValue, aTargetValue : String; var aEqual : Boolean) of object;

const
  diffAll = [Low(TDiffKind)..High(TDiffKind)];

type

  { TCustomDDDiffer }

  TCustomDDDiffer = class
  private
    FSourceDD: TFPdatadictionary;
    FTargetDD: TFPdatadictionary;
    FCaseSensitive: Boolean;
    FCompareViewFields: Boolean;
    FIgnoreProperties: TStringList;
    FNameProperties: TStringList;
    FSourceProperties: TStringList;
    FSourceNormalization: TDDSourceNormalizations;
    FOnCompareValue: TDDCompareValueEvent;
    procedure SetIgnoreProperties(const aValue: TStringList);
    procedure SetNameProperties(const aValue: TStringList);
    procedure SetSourceProperties(const aValue: TStringList);
    function SameKey(const aKey1, aKey2: String): Boolean;
    function FindTriggerTable(aDD: TFPDataDictionary; aTrigger: TDDTriggerDef): TDDTableDef;
  protected
    procedure DomainDifference (DiffType: TDifferenceType; SourceDomain, TargetDomain: TDDDomainDef); virtual;
    procedure SequenceDifference (DiffType: TDifferenceType; SourceSequence, TargetSequence: TDDSequenceDef); virtual;
    procedure TableDifference (DiffType: TDifferenceType; SourceTable, TargetTable: TDDTableDef); virtual;
    procedure IndexDifference (DiffType: TDifferenceType; SourceIndex, TargetIndex: TDDIndexDef); virtual;
    procedure FieldDifference (DiffType: TDifferenceType; SourceField, TargetField: TDDFieldDef); virtual;
    procedure ForeignKeyDifference (DiffType: TDifferenceType; SourceKey, TargetKey: TDDForeignKeyDef); virtual;
    procedure CheckConstraintDifference (DiffType: TDifferenceType; SourceCheck, TargetCheck: TDDCheckConstraintDef); virtual;
    procedure UniqueConstraintDifference (DiffType: TDifferenceType; SourceUnique, TargetUnique: TDDUniqueConstraintDef); virtual;
    procedure SchemaDifference (DiffType: TDifferenceType; SourceSchema, TargetSchema: TDDSchemaDef); virtual;
    procedure ViewDifference (DiffType: TDifferenceType; SourceView, TargetView: TDDViewDef); virtual;
    procedure ProcedureDifference (DiffType: TDifferenceType; SourceProc, TargetProc: TDDProcedureDef); virtual;
    procedure TriggerDifference (DiffType: TDifferenceType; SourceTrigger, TargetTrigger: TDDTriggerDef); virtual;
    procedure ExceptionDifference (DiffType: TDifferenceType; SourceException, TargetException: TDDExceptionDef); virtual;
    procedure RoleDifference (DiffType: TDifferenceType; SourceRole, TargetRole: TDDRoleDef); virtual;
    procedure GrantDifference (DiffType: TDifferenceType; SourceGrant, TargetGrant: TDDGrantDef); virtual;
    procedure UserTypeDifference (DiffType: TDifferenceType; SourceType, TargetType: TDDUserTypeDef); virtual;
    // Called for every difference; aChanged is Nil for dtMissing and dtSurplus. Calls the typed callback.
    procedure Difference(aDiffType: TDifferenceType; aObjectType: TObjectType; aSource, aTarget: TPersistent;
      aSourceTable, aTargetTable: TDDTableDef; aChanged: TStrings); virtual;
    // Called by Compare before anything is compared
    procedure BeginCompare; virtual;
    // Key matching an item with its counterpart; aQualified includes the schema name
    function ItemKey(aItem: TCollectionItem; aQualified: Boolean): String; virtual;
    // True if the property is in IgnoreProperties as Name or as ClassName.Name
    function IsIgnoredProperty(aObject: TObject; const aPropName: String): Boolean; virtual;
    // True if two property values are equivalent; calls OnCompareValue
    function ValuesEqual(aSource, aTarget: TObject; const aPropName, aSourceValue, aTargetValue: String): Boolean; virtual;
    // Add the names of the properties that differ to aChanged, returns True if there are any
    function GetChangedProperties(aSource, aTarget: TObject; aChanged: TStrings): Boolean; virtual;
    // True if two collections hold the same items with the same properties
    function SameCollections(aSource, aTarget: TCollection): Boolean;
    // Report the difference between two matched items, or a missing (aTarget Nil) or surplus (aSource Nil) item
    procedure ComparePair(aObjectType: TObjectType; aSource, aTarget: TCollectionItem; aSourceTable, aTargetTable: TDDTableDef);
    // Match the items of two collections and report their differences
    procedure CompareCollections(aObjectType: TObjectType; aSource, aTarget: TCollection; aSourceTable, aTargetTable: TDDTableDef);
    // Compare two matched tables, or report a missing or surplus table
    procedure CompareTableDefs(aSource, aTarget: TDDTableDef; Kind: TDiffKindSet); virtual;
    procedure CompareTables (Kind: TDiffKindSet);
    procedure CompareTable (const TableName: string; Kind: TDiffKindSet);
    procedure CompareFields (Source, Target: TDDFieldDefs; Kind: TDiffKindSet);
    procedure CompareField (Source, Target: TDDFieldDefs; const Fieldname: string; Kind: TDiffKindSet);
    procedure CompareIndexes (Source, Target: TDDIndexDefs; Kind: TDiffKindSet);
    procedure CompareIndex (Source, Target: TDDIndexDefs; const Indexname: string; Kind: TDiffKindSet);
    procedure CompareDomains (Kind: TDiffKindSet);
    procedure CompareDomain (Source, Target: TDDDomainDefs; const DomainName: string; Kind: TDiffKindSet);
    procedure CompareSequences (Kind: TDiffKindSet);
    procedure CompareSequence (Source, Target: TDDSequenceDefs; const SequenceName: string; Kind: TDiffKindSet);
    procedure CompareTriggers (Kind: TDiffKindSet);
  public
    // Create a differ that compares names without case and source text exactly
    constructor Create;
    // Free the property lists
    destructor Destroy; override;
    // Compare the object kinds in Kind of SourceDD and TargetDD
    procedure Compare (Kind: TDiffKindSet);
    // Add the client-side field and index properties, which have no database counterpart, to IgnoreProperties
    procedure IgnoreClientProperties;
    // Dictionary holding the desired state
    property SourceDD : TFPdatadictionary read FSourceDD write FSourceDD;
    // Dictionary holding the current state
    property TargetDD : TFPdatadictionary read FTargetDD write FTargetDD;
    // Properties left out: Name, ClassName.Name, or ClassName to leave out all items of that class
    property IgnoreProperties : TStringList read FIgnoreProperties write SetIgnoreProperties;
    // Properties holding identifiers, compared without case unless CaseSensitive is set
    property NameProperties : TStringList read FNameProperties write SetNameProperties;
    // Properties holding SQL text, compared after SourceNormalization
    property SourceProperties : TStringList read FSourceProperties write SetSourceProperties;
    // Match objects and compare identifiers with case
    property CaseSensitive : Boolean read FCaseSensitive write FCaseSensitive;
    // Normalisation of SourceProperties values before comparing
    property SourceNormalization : TDDSourceNormalizations read FSourceNormalization write FSourceNormalization;
    // Compare the result columns of views
    property CompareViewFields : Boolean read FCompareViewFields write FCompareViewFields;
    // Type-equivalence hook, called for every compared property value
    property OnCompareValue : TDDCompareValueEvent read FOnCompareValue write FOnCompareValue;
  end;

  { TDDDifference }

  TDDDifference = class
  private
    FDifferenceType: TDifferenceType;
    FObjectType: TObjectType;
    FSourceObject: TPersistent;
    FTargetObject: TPersistent;
    FSourceTable: TDDTableDef;
    FTargetTable: TDDTableDef;
    FChangedProperties: TStringList;
  public
    // Create a difference; the changed property names are copied from aChanged when it is assigned
    constructor Create(aDiffType: TDifferenceType; aObjectType: TObjectType; aSource, aTarget: TPersistent;
      aSourceTable, aTargetTable: TDDTableDef; aChanged: TStrings);
    // Free the property list
    destructor Destroy; override;
    // Source object if assigned, else the target object
    function DDObject : TPersistent;
    // Name of the object
    function ObjectName : String;
    // Owning table, from the source if assigned, else from the target; Nil for objects without a table
    function OwnerTable : TDDTableDef;
    // Name of the owning table, empty for objects without a table
    function TableName : String;
    // True if aPropName is in ChangedProperties
    function IsChanged(const aPropName : String) : Boolean;
    // Readable one-line description
    function AsString : String;
    // Kind of difference
    property DifferenceType : TDifferenceType read FDifferenceType;
    // Kind of object: otTable, otField, otIndexDef, otSequenceDef, ...
    property ObjectType : TObjectType read FObjectType;
    // Object in the source dictionary, Nil for dtSurplus
    property SourceObject : TPersistent read FSourceObject;
    // Object in the target dictionary, Nil for dtMissing
    property TargetObject : TPersistent read FTargetObject;
    // Table owning the source object, for table-level objects and triggers
    property SourceTable : TDDTableDef read FSourceTable;
    // Table owning the target object, for table-level objects and triggers
    property TargetTable : TDDTableDef read FTargetTable;
    // Names of the properties that differ, for dtDifferent
    property ChangedProperties : TStringList read FChangedProperties;
  end;

  { TDDDifferenceList }

  TDDDifferenceList = class(TFPObjectList)
  private
    function GetDifference(aIndex: Integer): TDDDifference;
  public
    // Add a difference; the list owns it
    function AddDifference(aDifference : TDDDifference) : Integer;
    // Index of the first difference of aObjectType for an object named aName, on table aTableName if not empty; -1 if none
    function IndexOfDifference(aObjectType : TObjectType; const aName : String; const aTableName : String = '') : Integer;
    // First difference of aObjectType for an object named aName, on table aTableName if not empty; Nil if none
    function FindDifference(aObjectType : TObjectType; const aName : String; const aTableName : String = '') : TDDDifference;
    // Number of differences of the given kind and object type
    function CountOf(aDiffType : TDifferenceType; aObjectType : TObjectType) : Integer;
    // Add AsString of every difference to aList
    procedure ToStrings(aList : TStrings);
    // Indexed access to the differences
    property Differences[aIndex : Integer] : TDDDifference read GetDifference; default;
  end;

  { TDDDiffer }

  TDDDiffer = class(TCustomDDDiffer)
  private
    FDifferences: TDDDifferenceList;
  protected
    procedure Difference(aDiffType: TDifferenceType; aObjectType: TObjectType; aSource, aTarget: TPersistent;
      aSourceTable, aTargetTable: TDDTableDef; aChanged: TStrings); override;
    procedure BeginCompare; override;
  public
    // Create a differ with an empty difference list
    constructor Create;
    // Free the difference list
    destructor Destroy; override;
    // Compare aSource (desired) with aTarget (current) and return the differences
    function CompareDictionaries(aSource, aTarget : TFPDataDictionary; aKind : TDiffKindSet = diffAll) : TDDDifferenceList;
    // Differences found by the last Compare
    property Differences : TDDDifferenceList read FDifferences;
  end;

  EDataDictDiff = Class(EDataDict);

// Readable name of an object type, e.g. 'Field' for otField
function DDObjectTypeName(aObjectType : TObjectType) : String;
// Name of a dictionary object
function DDObjectName(aObject : TPersistent) : String;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses System.TypInfo, Data.Db;
{$ELSE FPC_DOTTEDUNITS}
uses typinfo, db;
{$ENDIF FPC_DOTTEDUNITS}

resourcestring
  SErrMissingDatadict = 'Source and/or target datadictionary not assigned.';

const
  DefaultNameProperties : array[0..32] of String = (
    'TableName', 'FieldName', 'IndexName', 'KeyName', 'Fields', 'KeyFields', 'ReferencedFields',
    'ReferencesTable', 'DescFields', 'CaseInsFields', 'ConstraintName', 'PrimaryKeyConstraintName',
    'DomainName', 'SequenceName', 'SchemaName', 'ViewName', 'ColumnNames', 'ProcedureName', 'ParamName',
    'TriggerName', 'ExceptionName', 'RoleName', 'ObjectName', 'Grantee', 'TypeName', 'UpdateFields',
    'OwnedByTable', 'OwnedByField', 'Collation', 'CharacterSet', 'FieldNames', 'IndexMethod',
    'IncludedFields');
  DefaultSourceProperties : array[0..10] of String = (
    'Source', 'Body', 'Expression', 'WhereClause', 'ComputedExpression', 'CheckConstraint', 'WhenClause',
    'DBDefault', 'DefaultExpression', 'ReturnType', 'Constraint');
  ClientProperties : array[0..10] of String = (
    'TDDFieldDef.AlignMent', 'TDDFieldDef.CustomConstraint', 'TDDFieldDef.ConstraintErrorMessage',
    'TDDFieldDef.DefaultExpression', 'TDDFieldDef.DisplayLabel', 'TDDFieldDef.DisplayWidth',
    'TDDFieldDef.ReadOnly', 'TDDFieldDef.Visible', 'TDDFieldDef.Hint', 'TDDFieldDef.ProviderFlags',
    'TDDIndexDef.Source');
  BlobFieldTypes = [ftBlob, ftMemo, ftWideMemo, ftGraphic, ftFmtMemo];


// Readable name of an object type.
function DDObjectTypeName(aObjectType: TObjectType): String;

begin
  case aObjectType of
    otTable : Result:='Table';
    otField : Result:='Field';
    otIndexDef : Result:='Index';
    otSequenceDef : Result:='Sequence';
    otForeignKeyDef : Result:='ForeignKey';
    otDomainDef : Result:='Domain';
    otCheckConstraintDef : Result:='Check';
    otUniqueConstraintDef : Result:='Unique';
    otSchemaDef : Result:='Schema';
    otViewDef : Result:='View';
    otProcedureDef : Result:='Procedure';
    otProcedureParamDef : Result:='Parameter';
    otTriggerDef : Result:='Trigger';
    otExceptionDef : Result:='Exception';
    otRoleDef : Result:='Role';
    otGrantDef : Result:='Grant';
    otUserTypeDef : Result:='UserType';
  else
    Result:=GetEnumName(TypeInfo(TObjectType),Ord(aObjectType));
  end;
end;


// Name of a dictionary object.
function DDObjectName(aObject: TPersistent): String;

begin
  if aObject is TDDGrantDef then
    with TDDGrantDef(aObject) do
      Result:=ObjectName+':'+Grantee
  else if aObject is TDDObjectDef then
    Result:=TDDObjectDef(aObject).ObjectName
  else if aObject is TDDTableDef then
    Result:=TDDTableDef(aObject).TableName
  else if aObject is TDDFieldDef then
    Result:=TDDFieldDef(aObject).FieldName
  else if aObject is TDDIndexDef then
    Result:=TDDIndexDef(aObject).IndexName
  else if aObject is TDDForeignKeyDef then
    Result:=TDDForeignKeyDef(aObject).KeyName
  else if aObject is TDDSequenceDef then
    Result:=TDDSequenceDef(aObject).SequenceName
  else if aObject is TDDDomainDef then
    Result:=TDDDomainDef(aObject).DomainName
  else
    Result:='';
end;


// Collapse white space to single blanks and trim.
function NormalizeSpace(const aText: String): String;

var
  lIndex: Integer;
  lBlank: Boolean;

begin
  Result:='';
  lBlank:=False;
  for lIndex:=1 to Length(aText) do
    if aText[lIndex] in [#9, #10, #13, ' '] then
      lBlank:=True
    else
      begin
      if lBlank and (Result<>'') then
        Result:=Result+' ';
      lBlank:=False;
      Result:=Result+aText[lIndex];
      end;
end;


// Text form of a published property; False for properties that are not compared.
function PropertyText(aObject: TObject; aProp: PPropInfo; out aText: String): Boolean;

var
  lObject: TObject;

begin
  Result:=True;
  aText:='';
  case aProp^.PropType^.Kind of
    tkClass:
      begin
      lObject:=GetObjectProp(aObject,aProp);
      if lObject is TStrings then
        aText:=TStrings(lObject).Text
      else
        Result:=False;
      end;
    tkInteger, tkChar, tkWChar:
      aText:=IntToStr(GetOrdProp(aObject,aProp));
    tkEnumeration, tkBool:
      aText:=GetEnumProp(aObject,aProp);
    tkSet:
      aText:=GetSetProp(aObject,aProp,False);
    tkInt64, tkQWord:
      aText:=IntToStr(GetInt64Prop(aObject,aProp));
    tkFloat:
      aText:=FloatToStr(GetFloatProp(aObject,aProp));
    tkSString, tkLString, tkAString:
      aText:=GetStrProp(aObject,aProp);
    tkUString, tkWString, tkUChar:
      aText:=String(GetUnicodeStrProp(aObject,aProp));
  else
    Result:=False;
  end;
end;


{ TCustomDDDiffer }

constructor TCustomDDDiffer.Create;

var
  lName: String;

begin
  inherited Create;
  FIgnoreProperties:=TStringList.Create;
  FIgnoreProperties.CaseSensitive:=False;
  FNameProperties:=TStringList.Create;
  FNameProperties.CaseSensitive:=False;
  for lName in DefaultNameProperties do
    FNameProperties.Add(lName);
  FSourceProperties:=TStringList.Create;
  FSourceProperties.CaseSensitive:=False;
  for lName in DefaultSourceProperties do
    FSourceProperties.Add(lName);
end;


destructor TCustomDDDiffer.Destroy;

begin
  FreeAndNil(FSourceProperties);
  FreeAndNil(FNameProperties);
  FreeAndNil(FIgnoreProperties);
  inherited Destroy;
end;


procedure TCustomDDDiffer.SetIgnoreProperties(const aValue: TStringList);

begin
  FIgnoreProperties.Assign(aValue);
end;


procedure TCustomDDDiffer.SetNameProperties(const aValue: TStringList);

begin
  FNameProperties.Assign(aValue);
end;


procedure TCustomDDDiffer.SetSourceProperties(const aValue: TStringList);

begin
  FSourceProperties.Assign(aValue);
end;


procedure TCustomDDDiffer.IgnoreClientProperties;

var
  lName: String;

begin
  for lName in ClientProperties do
    if FIgnoreProperties.IndexOf(lName)<0 then
      FIgnoreProperties.Add(lName);
end;


function TCustomDDDiffer.SameKey(const aKey1, aKey2: String): Boolean;

begin
  if FCaseSensitive then
    Result:=(aKey1=aKey2)
  else
    Result:=SameText(aKey1,aKey2);
end;


function TCustomDDDiffer.FindTriggerTable(aDD: TFPDataDictionary; aTrigger: TDDTriggerDef): TDDTableDef;

begin
  Result:=nil;
  if Assigned(aTrigger) and (aTrigger.TableName<>'') then
    Result:=aDD.Tables.FindTable(aTrigger.TableName);
end;


procedure TCustomDDDiffer.DomainDifference(DiffType: TDifferenceType;
  SourceDomain, TargetDomain: TDDDomainDef);
begin
end;


procedure TCustomDDDiffer.SequenceDifference(DiffType: TDifferenceType;
  SourceSequence, TargetSequence: TDDSequenceDef);
begin
end;


procedure TCustomDDDiffer.TableDifference(DiffType: TDifferenceType;
  SourceTable, TargetTable: TDDTableDef);
begin
end;


procedure TCustomDDDiffer.IndexDifference(DiffType: TDifferenceType;
  SourceIndex, TargetIndex: TDDIndexDef);
begin
end;


procedure TCustomDDDiffer.FieldDifference(DiffType: TDifferenceType;
  SourceField, TargetField: TDDFieldDef);
begin
end;


procedure TCustomDDDiffer.ForeignKeyDifference(DiffType: TDifferenceType;
  SourceKey, TargetKey: TDDForeignKeyDef);
begin
end;


procedure TCustomDDDiffer.CheckConstraintDifference(DiffType: TDifferenceType;
  SourceCheck, TargetCheck: TDDCheckConstraintDef);
begin
end;


procedure TCustomDDDiffer.UniqueConstraintDifference(DiffType: TDifferenceType;
  SourceUnique, TargetUnique: TDDUniqueConstraintDef);
begin
end;


procedure TCustomDDDiffer.SchemaDifference(DiffType: TDifferenceType;
  SourceSchema, TargetSchema: TDDSchemaDef);
begin
end;


procedure TCustomDDDiffer.ViewDifference(DiffType: TDifferenceType;
  SourceView, TargetView: TDDViewDef);
begin
end;


procedure TCustomDDDiffer.ProcedureDifference(DiffType: TDifferenceType;
  SourceProc, TargetProc: TDDProcedureDef);
begin
end;


procedure TCustomDDDiffer.TriggerDifference(DiffType: TDifferenceType;
  SourceTrigger, TargetTrigger: TDDTriggerDef);
begin
end;


procedure TCustomDDDiffer.ExceptionDifference(DiffType: TDifferenceType;
  SourceException, TargetException: TDDExceptionDef);
begin
end;


procedure TCustomDDDiffer.RoleDifference(DiffType: TDifferenceType;
  SourceRole, TargetRole: TDDRoleDef);
begin
end;


procedure TCustomDDDiffer.GrantDifference(DiffType: TDifferenceType;
  SourceGrant, TargetGrant: TDDGrantDef);
begin
end;


procedure TCustomDDDiffer.UserTypeDifference(DiffType: TDifferenceType;
  SourceType, TargetType: TDDUserTypeDef);
begin
end;


procedure TCustomDDDiffer.Difference(aDiffType: TDifferenceType; aObjectType: TObjectType;
  aSource, aTarget: TPersistent; aSourceTable, aTargetTable: TDDTableDef; aChanged: TStrings);

begin
  case aObjectType of
    otTable : TableDifference(aDiffType,TDDTableDef(aSource),TDDTableDef(aTarget));
    otField : FieldDifference(aDiffType,TDDFieldDef(aSource),TDDFieldDef(aTarget));
    otIndexDef : IndexDifference(aDiffType,TDDIndexDef(aSource),TDDIndexDef(aTarget));
    otSequenceDef : SequenceDifference(aDiffType,TDDSequenceDef(aSource),TDDSequenceDef(aTarget));
    otDomainDef : DomainDifference(aDiffType,TDDDomainDef(aSource),TDDDomainDef(aTarget));
    otForeignKeyDef : ForeignKeyDifference(aDiffType,TDDForeignKeyDef(aSource),TDDForeignKeyDef(aTarget));
    otCheckConstraintDef : CheckConstraintDifference(aDiffType,TDDCheckConstraintDef(aSource),TDDCheckConstraintDef(aTarget));
    otUniqueConstraintDef : UniqueConstraintDifference(aDiffType,TDDUniqueConstraintDef(aSource),TDDUniqueConstraintDef(aTarget));
    otSchemaDef : SchemaDifference(aDiffType,TDDSchemaDef(aSource),TDDSchemaDef(aTarget));
    otViewDef : ViewDifference(aDiffType,TDDViewDef(aSource),TDDViewDef(aTarget));
    otProcedureDef : ProcedureDifference(aDiffType,TDDProcedureDef(aSource),TDDProcedureDef(aTarget));
    otTriggerDef : TriggerDifference(aDiffType,TDDTriggerDef(aSource),TDDTriggerDef(aTarget));
    otExceptionDef : ExceptionDifference(aDiffType,TDDExceptionDef(aSource),TDDExceptionDef(aTarget));
    otRoleDef : RoleDifference(aDiffType,TDDRoleDef(aSource),TDDRoleDef(aTarget));
    otGrantDef : GrantDifference(aDiffType,TDDGrantDef(aSource),TDDGrantDef(aTarget));
    otUserTypeDef : UserTypeDifference(aDiffType,TDDUserTypeDef(aSource),TDDUserTypeDef(aTarget));
  else
    ;
  end;
end;


procedure TCustomDDDiffer.BeginCompare;

begin
end;


function TCustomDDDiffer.ItemKey(aItem: TCollectionItem; aQualified: Boolean): String;

var
  lSchema: String;

begin
  if aItem is TDDTriggerDef then
    Result:=TDDTriggerDef(aItem).TableName+'.'+TDDTriggerDef(aItem).TriggerName
  else if aItem is TDDGrantDef then
    with TDDGrantDef(aItem) do
      Result:=GetEnumName(TypeInfo(TObjectType),Ord(ObjectType))+':'+ObjectName+':'+Grantee
  else
    begin
    Result:=DDObjectName(aItem);
    if aQualified and IsPublishedProp(aItem,'SchemaName') then
      begin
      lSchema:=GetStrProp(aItem,'SchemaName');
      if lSchema<>'' then
        Result:=lSchema+'.'+Result;
      end;
    end;
end;


function TCustomDDDiffer.IsIgnoredProperty(aObject: TObject; const aPropName: String): Boolean;

begin
  Result:=(FIgnoreProperties.IndexOf(aPropName)>=0)
          or (FIgnoreProperties.IndexOf(aObject.ClassName+'.'+aPropName)>=0);
end;


function TCustomDDDiffer.ValuesEqual(aSource, aTarget: TObject; const aPropName, aSourceValue,
  aTargetValue: String): Boolean;

var
  lSource, lTarget: String;

begin
  if SameText(aPropName,'Size') and (aSource is TDDFieldDef)
     and (TDDFieldDef(aSource).FieldType in BlobFieldTypes)
     and (TDDFieldDef(aTarget).FieldType in BlobFieldTypes) then
    Result:=True
  else if (not FCaseSensitive) and (FNameProperties.IndexOf(aPropName)>=0) then
    Result:=SameText(aSourceValue,aTargetValue)
  else if (FSourceNormalization<>[]) and (FSourceProperties.IndexOf(aPropName)>=0) then
    begin
    lSource:=aSourceValue;
    lTarget:=aTargetValue;
    if snWhiteSpace in FSourceNormalization then
      begin
      lSource:=NormalizeSpace(lSource);
      lTarget:=NormalizeSpace(lTarget);
      end;
    if snCase in FSourceNormalization then
      Result:=SameText(lSource,lTarget)
    else
      Result:=(lSource=lTarget);
    end
  else
    Result:=(aSourceValue=aTargetValue);
  if Assigned(FOnCompareValue) then
    FOnCompareValue(Self,aSource,aTarget,aPropName,aSourceValue,aTargetValue,Result);
end;


function TCustomDDDiffer.SameCollections(aSource, aTarget: TCollection): Boolean;

var
  lMatched: array of Boolean;
  lIndex, lFound: Integer;
  lKey: String;
  lChanged: TStringList;

begin
  Result:=aSource.Count=aTarget.Count;
  if not Result then
    Exit;
  lMatched:=nil;
  SetLength(lMatched,aTarget.Count);
  lChanged:=TStringList.Create;
  try
    lIndex:=0;
    while Result and (lIndex<aSource.Count) do
      begin
      lKey:=ItemKey(aSource.Items[lIndex],False);
      lFound:=0;
      while (lFound<aTarget.Count)
            and (lMatched[lFound] or not SameKey(lKey,ItemKey(aTarget.Items[lFound],False))) do
        Inc(lFound);
      Result:=lFound<aTarget.Count;
      if Result then
        begin
        lMatched[lFound]:=True;
        lChanged.Clear;
        Result:=not GetChangedProperties(aSource.Items[lIndex],aTarget.Items[lFound],lChanged);
        end;
      Inc(lIndex);
      end;
  finally
    lChanged.Free;
  end;
end;


function TCustomDDDiffer.GetChangedProperties(aSource, aTarget: TObject; aChanged: TStrings): Boolean;

var
  lList: PPropList;
  lCount, lIndex, lStart: Integer;
  lProp: PPropInfo;
  lSource, lTarget: String;

begin
  lStart:=aChanged.Count;
  lCount:=GetPropList(aSource,lList);
  try
    for lIndex:=0 to lCount-1 do
      begin
      lProp:=lList^[lIndex];
      if IsIgnoredProperty(aSource,lProp^.Name) then
        Continue;
      if not PropertyText(aSource,lProp,lSource) then
        Continue;
      PropertyText(aTarget,lProp,lTarget);
      if not ValuesEqual(aSource,aTarget,lProp^.Name,lSource,lTarget) then
        aChanged.Add(lProp^.Name);
      end;
  finally
    if lCount>0 then
      FreeMem(lList);
  end;
  if (aSource is TDDProcedureDef) and not IsIgnoredProperty(aSource,'Params') then
    if not SameCollections(TDDProcedureDef(aSource).Params,TDDProcedureDef(aTarget).Params) then
      aChanged.Add('Params');
  if (aSource is TDDUserTypeDef) and not IsIgnoredProperty(aSource,'Fields') then
    if not SameCollections(TDDUserTypeDef(aSource).Fields,TDDUserTypeDef(aTarget).Fields) then
      aChanged.Add('Fields');
  if (aSource is TDDViewDef) and FCompareViewFields and not IsIgnoredProperty(aSource,'Fields') then
    if not SameCollections(TDDViewDef(aSource).Fields,TDDViewDef(aTarget).Fields) then
      aChanged.Add('Fields');
  Result:=aChanged.Count>lStart;
end;


procedure TCustomDDDiffer.ComparePair(aObjectType: TObjectType; aSource, aTarget: TCollectionItem;
  aSourceTable, aTargetTable: TDDTableDef);

var
  lChanged: TStringList;
  lItem: TCollectionItem;

begin
  if Assigned(aSource) then
    lItem:=aSource
  else
    lItem:=aTarget;
  if (lItem=nil) or (FIgnoreProperties.IndexOf(lItem.ClassName)>=0) then
    Exit;
  if not Assigned(aTarget) then
    Difference(dtMissing,aObjectType,aSource,nil,aSourceTable,nil,nil)
  else if not Assigned(aSource) then
    Difference(dtSurplus,aObjectType,nil,aTarget,nil,aTargetTable,nil)
  else
    begin
    lChanged:=TStringList.Create;
    try
      if GetChangedProperties(aSource,aTarget,lChanged) then
        Difference(dtDifferent,aObjectType,aSource,aTarget,aSourceTable,aTargetTable,lChanged);
    finally
      lChanged.Free;
    end;
    end;
end;


procedure TCustomDDDiffer.CompareCollections(aObjectType: TObjectType; aSource, aTarget: TCollection;
  aSourceTable, aTargetTable: TDDTableDef);

var
  lPartner: array of Integer;
  lMatched: array of Boolean;
  lPass, lIndex, lFound: Integer;
  lKey: String;
  lSourceTable, lTargetTable: TDDTableDef;

begin
  lPartner:=nil;
  lMatched:=nil;
  SetLength(lPartner,aSource.Count);
  SetLength(lMatched,aTarget.Count);
  for lIndex:=0 to aSource.Count-1 do
    lPartner[lIndex]:=-1;
  for lPass:=0 to 1 do
    for lIndex:=0 to aSource.Count-1 do
      if lPartner[lIndex]<0 then
        begin
        lKey:=ItemKey(aSource.Items[lIndex],lPass=0);
        lFound:=0;
        while (lFound<aTarget.Count)
              and (lMatched[lFound] or not SameKey(lKey,ItemKey(aTarget.Items[lFound],lPass=0))) do
          Inc(lFound);
        if lFound<aTarget.Count then
          begin
          lMatched[lFound]:=True;
          lPartner[lIndex]:=lFound;
          end;
        end;
  for lIndex:=0 to aSource.Count-1 do
    begin
    lSourceTable:=aSourceTable;
    lTargetTable:=aTargetTable;
    if aObjectType=otTriggerDef then
      lSourceTable:=FindTriggerTable(FSourceDD,TDDTriggerDef(aSource.Items[lIndex]));
    if lPartner[lIndex]>=0 then
      begin
      if aObjectType=otTriggerDef then
        lTargetTable:=FindTriggerTable(FTargetDD,TDDTriggerDef(aTarget.Items[lPartner[lIndex]]));
      ComparePair(aObjectType,aSource.Items[lIndex],aTarget.Items[lPartner[lIndex]],lSourceTable,lTargetTable);
      end
    else
      ComparePair(aObjectType,aSource.Items[lIndex],nil,lSourceTable,nil);
    end;
  for lIndex:=0 to aTarget.Count-1 do
    if not lMatched[lIndex] then
      begin
      lTargetTable:=aTargetTable;
      if aObjectType=otTriggerDef then
        lTargetTable:=FindTriggerTable(FTargetDD,TDDTriggerDef(aTarget.Items[lIndex]));
      ComparePair(aObjectType,nil,aTarget.Items[lIndex],nil,lTargetTable);
      end;
end;


procedure TCustomDDDiffer.CompareTableDefs(aSource, aTarget: TDDTableDef; Kind: TDiffKindSet);

begin
  if not Assigned(aTarget) then
    begin
    if (DiffTables in Kind) and Assigned(aSource) then
      ComparePair(otTable,aSource,nil,aSource,nil);
    end
  else if not Assigned(aSource) then
    begin
    if DiffTables in Kind then
      ComparePair(otTable,nil,aTarget,nil,aTarget);
    end
  else
    begin
    if DiffTables in Kind then
      ComparePair(otTable,aSource,aTarget,aSource,aTarget);
    if DiffFields in Kind then
      CompareFields(aSource.Fields,aTarget.Fields,Kind);
    if DiffIndexes in Kind then
      CompareIndexes(aSource.Indexes,aTarget.Indexes,Kind);
    if DiffForeignKeys in Kind then
      CompareCollections(otForeignKeyDef,aSource.ForeignKeys,aTarget.ForeignKeys,aSource,aTarget);
    if DiffChecks in Kind then
      CompareCollections(otCheckConstraintDef,aSource.CheckConstraints,aTarget.CheckConstraints,aSource,aTarget);
    if DiffUniques in Kind then
      CompareCollections(otUniqueConstraintDef,aSource.UniqueConstraints,aTarget.UniqueConstraints,aSource,aTarget);
    end;
end;


procedure TCustomDDDiffer.CompareTables(Kind: TDiffKindSet);

var
  lPartner: array of Integer;
  lMatched: array of Boolean;
  lPass, lIndex, lFound: Integer;
  lKey: String;

begin
  lPartner:=nil;
  lMatched:=nil;
  SetLength(lPartner,SourceDD.Tables.Count);
  SetLength(lMatched,TargetDD.Tables.Count);
  for lIndex:=0 to SourceDD.Tables.Count-1 do
    lPartner[lIndex]:=-1;
  for lPass:=0 to 1 do
    for lIndex:=0 to SourceDD.Tables.Count-1 do
      if lPartner[lIndex]<0 then
        begin
        lKey:=ItemKey(SourceDD.Tables[lIndex],lPass=0);
        lFound:=0;
        while (lFound<TargetDD.Tables.Count)
              and (lMatched[lFound] or not SameKey(lKey,ItemKey(TargetDD.Tables[lFound],lPass=0))) do
          Inc(lFound);
        if lFound<TargetDD.Tables.Count then
          begin
          lMatched[lFound]:=True;
          lPartner[lIndex]:=lFound;
          end;
        end;
  for lIndex:=0 to SourceDD.Tables.Count-1 do
    if lPartner[lIndex]>=0 then
      CompareTableDefs(SourceDD.Tables[lIndex],TargetDD.Tables[lPartner[lIndex]],Kind)
    else
      CompareTableDefs(SourceDD.Tables[lIndex],nil,Kind);
  for lIndex:=0 to TargetDD.Tables.Count-1 do
    if not lMatched[lIndex] then
      CompareTableDefs(nil,TargetDD.Tables[lIndex],Kind);
end;


procedure TCustomDDDiffer.CompareTable(const TableName: string; Kind: TDiffKindSet);

begin
  CompareTableDefs(FSourceDD.Tables.FindTable(TableName),FTargetDD.Tables.FindTable(TableName),Kind);
end;


procedure TCustomDDDiffer.CompareFields(Source, Target: TDDFieldDefs;
  Kind: TDiffKindSet);

begin
  CompareCollections(otField,Source,Target,Source.TableDef,Target.TableDef);
end;


procedure TCustomDDDiffer.CompareField(Source, Target: TDDFieldDefs;
  const Fieldname: string; Kind: TDiffKindSet);

begin
  ComparePair(otField,Source.FindField(FieldName),Target.FindField(FieldName),Source.TableDef,Target.TableDef);
end;


procedure TCustomDDDiffer.CompareIndexes(Source, Target: TDDIndexDefs;
  Kind: TDiffKindSet);

begin
  CompareCollections(otIndexDef,Source,Target,Source.TableDef,Target.TableDef);
end;


procedure TCustomDDDiffer.CompareIndex(Source, Target: TDDIndexDefs;
  const Indexname: string; Kind: TDiffKindSet);

begin
  ComparePair(otIndexDef,Source.FindIndex(IndexName),Target.FindIndex(IndexName),Source.TableDef,Target.TableDef);
end;


procedure TCustomDDDiffer.CompareDomains(Kind: TDiffKindSet);

begin
  CompareCollections(otDomainDef,SourceDD.Domains,TargetDD.Domains,nil,nil);
end;


procedure TCustomDDDiffer.CompareDomain(Source, Target: TDDDomainDefs;
  const DomainName: string; Kind: TDiffKindSet);

begin
  ComparePair(otDomainDef,Source.FindDomain(DomainName),Target.FindDomain(DomainName),nil,nil);
end;


procedure TCustomDDDiffer.CompareSequences(Kind: TDiffKindSet);

begin
  CompareCollections(otSequenceDef,SourceDD.Sequences,TargetDD.Sequences,nil,nil);
end;


procedure TCustomDDDiffer.CompareSequence(Source, Target: TDDSequenceDefs;
  const SequenceName: string; Kind: TDiffKindSet);

begin
  ComparePair(otSequenceDef,Source.FindSequence(SequenceName),Target.FindSequence(SequenceName),nil,nil);
end;


procedure TCustomDDDiffer.CompareTriggers(Kind: TDiffKindSet);

begin
  CompareCollections(otTriggerDef,SourceDD.Triggers,TargetDD.Triggers,nil,nil);
end;


procedure TCustomDDDiffer.Compare (Kind: TDiffKindSet);

begin
  if not assigned (FSourceDD) or not assigned (FTargetDD) then
    raise EDataDictDiff.Create(SErrMissingDatadict);
  BeginCompare;
  if DiffSchemas in Kind then
    CompareCollections(otSchemaDef,SourceDD.Schemas,TargetDD.Schemas,nil,nil);
  if DiffDomains in Kind then
    CompareDomains(Kind);
  if DiffUserTypes in Kind then
    CompareCollections(otUserTypeDef,SourceDD.UserTypes,TargetDD.UserTypes,nil,nil);
  if DiffSequences in Kind then
    CompareSequences(Kind);
  if DiffExceptions in Kind then
    CompareCollections(otExceptionDef,SourceDD.Exceptions,TargetDD.Exceptions,nil,nil);
  CompareTables(Kind);
  if DiffViews in Kind then
    CompareCollections(otViewDef,SourceDD.Views,TargetDD.Views,nil,nil);
  if DiffProcedures in Kind then
    CompareCollections(otProcedureDef,SourceDD.Procedures,TargetDD.Procedures,nil,nil);
  if DiffTriggers in Kind then
    CompareTriggers(Kind);
  if DiffRoles in Kind then
    CompareCollections(otRoleDef,SourceDD.Roles,TargetDD.Roles,nil,nil);
  if DiffGrants in Kind then
    CompareCollections(otGrantDef,SourceDD.Grants,TargetDD.Grants,nil,nil);
end;


{ TDDDifference }

constructor TDDDifference.Create(aDiffType: TDifferenceType; aObjectType: TObjectType; aSource,
  aTarget: TPersistent; aSourceTable, aTargetTable: TDDTableDef; aChanged: TStrings);

begin
  inherited Create;
  FDifferenceType:=aDiffType;
  FObjectType:=aObjectType;
  FSourceObject:=aSource;
  FTargetObject:=aTarget;
  FSourceTable:=aSourceTable;
  FTargetTable:=aTargetTable;
  FChangedProperties:=TStringList.Create;
  FChangedProperties.CaseSensitive:=False;
  if Assigned(aChanged) then
    FChangedProperties.Assign(aChanged);
end;


destructor TDDDifference.Destroy;

begin
  FreeAndNil(FChangedProperties);
  inherited Destroy;
end;


function TDDDifference.DDObject: TPersistent;

begin
  if Assigned(FSourceObject) then
    Result:=FSourceObject
  else
    Result:=FTargetObject;
end;


function TDDDifference.ObjectName: String;

begin
  Result:=DDObjectName(DDObject);
end;


function TDDDifference.OwnerTable: TDDTableDef;

begin
  if Assigned(FSourceTable) then
    Result:=FSourceTable
  else
    Result:=FTargetTable;
end;


function TDDDifference.TableName: String;

begin
  if Assigned(OwnerTable) then
    Result:=OwnerTable.TableName
  else
    Result:='';
end;


function TDDDifference.IsChanged(const aPropName: String): Boolean;

begin
  Result:=FChangedProperties.IndexOf(aPropName)>=0;
end;


function TDDDifference.AsString: String;

const
  TypeNames : array[TDifferenceType] of String = ('Missing','Different','Surplus');

begin
  Result:=TypeNames[FDifferenceType]+' '+DDObjectTypeName(FObjectType)+' ';
  if (TableName<>'') and (FObjectType<>otTable) then
    Result:=Result+TableName+'.';
  Result:=Result+ObjectName;
  if FChangedProperties.Count>0 then
    Result:=Result+' ('+FChangedProperties.CommaText+')';
end;


{ TDDDifferenceList }

function TDDDifferenceList.GetDifference(aIndex: Integer): TDDDifference;

begin
  Result:=TDDDifference(Items[aIndex]);
end;


function TDDDifferenceList.AddDifference(aDifference: TDDDifference): Integer;

begin
  Result:=Add(aDifference);
end;


function TDDDifferenceList.IndexOfDifference(aObjectType: TObjectType; const aName: String;
  const aTableName: String): Integer;

begin
  Result:=0;
  while (Result<Count)
        and not ((Differences[Result].ObjectType=aObjectType)
                 and SameText(Differences[Result].ObjectName,aName)
                 and ((aTableName='') or SameText(Differences[Result].TableName,aTableName))) do
    Inc(Result);
  if Result>=Count then
    Result:=-1;
end;


function TDDDifferenceList.FindDifference(aObjectType: TObjectType; const aName: String;
  const aTableName: String): TDDDifference;

var
  lIndex: Integer;

begin
  lIndex:=IndexOfDifference(aObjectType,aName,aTableName);
  if lIndex>=0 then
    Result:=Differences[lIndex]
  else
    Result:=nil;
end;


function TDDDifferenceList.CountOf(aDiffType: TDifferenceType; aObjectType: TObjectType): Integer;

var
  lIndex: Integer;

begin
  Result:=0;
  for lIndex:=0 to Count-1 do
    if (Differences[lIndex].DifferenceType=aDiffType) and (Differences[lIndex].ObjectType=aObjectType) then
      Inc(Result);
end;


procedure TDDDifferenceList.ToStrings(aList: TStrings);

var
  lIndex: Integer;

begin
  for lIndex:=0 to Count-1 do
    aList.Add(Differences[lIndex].AsString);
end;


{ TDDDiffer }

constructor TDDDiffer.Create;

begin
  inherited Create;
  FDifferences:=TDDDifferenceList.Create(True);
end;


destructor TDDDiffer.Destroy;

begin
  FreeAndNil(FDifferences);
  inherited Destroy;
end;


procedure TDDDiffer.Difference(aDiffType: TDifferenceType; aObjectType: TObjectType; aSource,
  aTarget: TPersistent; aSourceTable, aTargetTable: TDDTableDef; aChanged: TStrings);

begin
  inherited Difference(aDiffType,aObjectType,aSource,aTarget,aSourceTable,aTargetTable,aChanged);
  FDifferences.AddDifference(TDDDifference.Create(aDiffType,aObjectType,aSource,aTarget,aSourceTable,aTargetTable,aChanged));
end;


procedure TDDDiffer.BeginCompare;

begin
  inherited BeginCompare;
  FDifferences.Clear;
end;


function TDDDiffer.CompareDictionaries(aSource, aTarget: TFPDataDictionary; aKind: TDiffKindSet): TDDDifferenceList;

begin
  SourceDD:=aSource;
  TargetDD:=aTarget;
  Compare(aKind);
  Result:=FDifferences;
end;

end.
