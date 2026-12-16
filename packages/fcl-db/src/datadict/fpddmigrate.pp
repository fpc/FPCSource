{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2026 by the Free Pascal development team

    Data Dictionary migration: turn a difference list into ordered DDL.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

  **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit FPDDMigrate;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}
{$INTERFACES CORBA}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.Contnrs, Data.Dict.Base, Data.Dict.Diff, Data.Dict.Script;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, contnrs, fpdatadict, fpdddiff, fpddscript;
{$ENDIF FPC_DOTTEDUNITS}

type
  // Destructive or lossy changes the generator may make
  TDDMigrateOption = (dmoAllowDropColumn, dmoAllowDropTable, dmoAllowNarrowing, dmoKeepIndexes, dmoKeepObjects);
  TDDMigrateOptions = set of TDDMigrateOption;

  // Why a change produced no statements
  TDDSkipReason = (srNotAllowed, srNarrowing, srNotSupported);

  // Groups of statements, in the order they are emitted
  TDDMigrationPhase = (mpRevokeGrants, mpDropTriggers, mpDropViews, mpDropProcedures, mpDropExceptions,
                       mpDropForeignKeys, mpDropConstraints, mpDropIndexes,
                       mpCreateSchemas, mpCreateDomains, mpCreateUserTypes, mpCreateSequences,
                       mpCreateExceptions, mpCreateRoles, mpCreateTables,
                       mpAlterColumns, mpCreateIndexes, mpCreateConstraints, mpCreateForeignKeys,
                       mpCreateViews, mpCreateProcedures, mpCreateTriggers,
                       mpDropColumns, mpDropTables, mpDropSequences, mpDropDomains, mpDropUserTypes,
                       mpDropRoles, mpDropSchemas, mpComments, mpGrants);

  // Programmable objects that may be changed with CREATE OR REPLACE instead of DROP and CREATE
  TDDReplaceKind = (rkView, rkProcedure, rkTrigger);
  TDDReplaceKinds = set of TDDReplaceKind;

  // Add the statements that turn aCurrent into aDesired to aSQL and set aHandled
  TDDRebuildTableEvent = procedure(Sender : TObject; aCurrent, aDesired : TDDTableDef; aSQL : TStrings; var aHandled : Boolean) of object;

  { TDDSkippedChange }

  TDDSkippedChange = class
  private
    FDifference: TDDDifference;
    FMessage: String;
    FReason: TDDSkipReason;
  public
    // Create a skipped change for aDifference
    constructor Create(aDifference : TDDDifference; aReason : TDDSkipReason; const aMessage : String);
    // Difference that was not applied
    property Difference : TDDDifference read FDifference;
    // Why it was not applied
    property Reason : TDDSkipReason read FReason;
    // Readable explanation
    property Message : String read FMessage;
  end;

  { TDDSkippedChangeList }

  TDDSkippedChangeList = class(TFPObjectList)
  private
    function GetChange(aIndex : Integer) : TDDSkippedChange;
  public
    // Index of the first skipped change of aObjectType for an object named aName, -1 if none
    function IndexOfChange(aObjectType : TObjectType; const aName : String) : Integer;
    // First skipped change of aObjectType for an object named aName, Nil if none
    function FindChange(aObjectType : TObjectType; const aName : String) : TDDSkippedChange;
    // Add the message of every skipped change to aList
    procedure ToStrings(aList : TStrings);
    // Indexed access to the skipped changes
    property Changes[aIndex : Integer] : TDDSkippedChange read GetChange; default;
  end;

  { TDDMigrationGenerator }

  TDDMigrationGenerator = class
  private
    FEngine: TFPDDSQLEngine;
    FOptions: TDDMigrateOptions;
    FSkipped: TDDSkippedChangeList;
    FReplaceKinds: TDDReplaceKinds;
    FReplaceClause: String;
    FOnRebuildTable: TDDRebuildTableEvent;
    FSourceDD: TFPDataDictionary;
    FTargetDD: TFPDataDictionary;
    FPhases: array[TDDMigrationPhase] of TStringList;
    FTables: TFPObjectList;
    FDropTables: TFPList;
    FAlteredTables: TStringList;
    FDropRoutines: TFPList;
    FCreateRoutines: TFPList;
    FReplaceRoutines: TFPList;
    FEmittedGrants: TStringList;
    FActiveSourceDD: TFPDataDictionary;
    FActiveTargetDD: TFPDataDictionary;
    FCurrentDiffs: TDDDifferenceList;
    FExtraDiffs: TDDDifferenceList;
    FDiffer: TDDDiffer;
    function GetDifferences: TDDDifferenceList;
    procedure ClearState;
    procedure ResolveDictionaries(aDiffs : TDDDifferenceList);
    function TableState(aDiff : TDDDifference) : TObject;
    procedure AddAction(aDiff : TDDDifference; aPhase : TDDMigrationPhase; const aSQL, aWhat : String; aStructural : Boolean = False);
    procedure AddRebuildAction(aDiff : TDDDifference; const aWhat : String);
    procedure BlockRebuild(aDiff : TDDDifference; const aReason : String);
    procedure ProcessTable(aDiff : TDDDifference);
    procedure ProcessField(aDiff : TDDDifference);
    procedure ProcessIndex(aDiff : TDDDifference);
    procedure ProcessForeignKey(aDiff : TDDDifference);
    procedure ProcessConstraint(aDiff : TDDDifference);
    procedure ProcessRoutine(aDiff : TDDDifference);
    procedure ProcessObject(aDiff : TDDDifference);
    procedure ProcessGrant(aDiff : TDDDifference);
    procedure CreateTable(aDiff : TDDDifference; aTable : TDDTableDef);
    procedure ResolveTables;
    procedure ResolveRoutines;
    procedure ResolveDropTables;
    procedure EmitComment(aDiff : TDDDifference; aObjectType : TObjectType; const aName, aComment : String);
    procedure EmitObjectComment(aDiff : TDDDifference; aObject : TPersistent; aForce : Boolean = False);
    procedure EmitGrantsFor(aObject : TPersistent);
    function IsReplaceable(aDiff : TDDDifference) : Boolean;
    function FindCounterpart(aDD : TFPDataDictionary; aObject : TPersistent) : TPersistent;
    function IndexBacksConstraint(aDiff : TDDDifference) : Boolean;
    function RoutineDiff(aObject : TPersistent) : TDDDifference;
    procedure SortViewList(aList : TFPList; aReverse : Boolean);
  protected
    // Add a statement to a phase; False and a skipped change (srNotSupported) if aSQL is empty
    function Emit(aPhase : TDDMigrationPhase; const aSQL : String; aDiff : TDDDifference; const aWhat : String) : Boolean;
    // Record a change that produces no statements
    procedure Skip(aDiff : TDDDifference; aReason : TDDSkipReason; const aMessage : String); virtual;
    // True if changing the type of aCurrent to that of aDesired can lose data
    function IsNarrowing(aCurrent, aDesired : TDDFieldDef) : Boolean; virtual;
    // True if a table rebuild is available through OnRebuildTable or IDDTableRebuilder
    function CanRebuild : Boolean; virtual;
    // Add the statements that turn aCurrent into aDesired; False if no rebuild is available
    function RebuildTable(aCurrent, aDesired : TDDTableDef; aSQL : TStrings) : Boolean; virtual;
    // aCreateSQL with ReplaceClause after its leading CREATE; empty if it does not start with CREATE
    function ReplaceSQL(const aCreateSQL : String) : String; virtual;
    // Set ReplaceKinds and ReplaceClause from the dialect of Engine
    procedure InitReplaceDefaults; virtual;
  public
    // Create a generator for aEngine; the engine is not owned
    constructor Create(aEngine : TFPDDSQLEngine); virtual;
    // Free the lists
    destructor Destroy; override;
    // Turn aDiffs (source is the desired state, target the current state) into statements, one per item of aSQL.
    // Objects[I] of aSQL holds the TDDMigrationPhase of the statement. Skipped lists the changes that were not applied.
    procedure Generate(aDiffs : TDDDifferenceList; aSQL : TStrings);
    // Compare aDesired with aCurrent and generate the statements that turn aCurrent into aDesired
    procedure GenerateFromDictionaries(aDesired, aCurrent : TFPDataDictionary; aSQL : TStrings);
    // SQL engine generating the statements
    property Engine : TFPDDSQLEngine read FEngine;
    // Destructive or lossy changes that are allowed
    property Options : TDDMigrateOptions read FOptions write FOptions;
    // Changes of the last Generate that produced no statements, with the reason
    property Skipped : TDDSkippedChangeList read FSkipped;
    // Kinds of objects changed with CREATE <ReplaceClause>; set from the engine dialect
    property ReplaceKinds : TDDReplaceKinds read FReplaceKinds write FReplaceKinds;
    // Clause inserted after CREATE for ReplaceKinds, e.g. OR REPLACE or OR ALTER
    property ReplaceClause : String read FReplaceClause write FReplaceClause;
    // Differences found by the last GenerateFromDictionaries; Nil before the first call
    property Differences : TDDDifferenceList read GetDifferences;
    // Dictionary with the desired state; taken from the differences when not set
    property SourceDD : TFPDataDictionary read FSourceDD write FSourceDD;
    // Dictionary with the current state; taken from the differences when not set
    property TargetDD : TFPDataDictionary read FTargetDD write FTargetDD;
    // Table rebuild hook, tried before IDDTableRebuilder of the engine
    property OnRebuildTable : TDDRebuildTableEvent read FOnRebuildTable write FOnRebuildTable;
  end;

  EDDMigration = class(EDataDict);

// True if changing the type of aCurrent to that of aDesired can lose data; aEngine maps DBTypeName when FieldType is unknown
function IsNarrowingFieldChange(aCurrent, aDesired : TDDFieldDef; aEngine : TFPDDSQLEngine = nil) : Boolean;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses Data.Db;
{$ELSE FPC_DOTTEDUNITS}
uses db;
{$ENDIF FPC_DOTTEDUNITS}

resourcestring
  SErrNoEngine = 'The migration generator needs an SQL engine.';
  SDropTableNotAllowed = 'dropping tables is not allowed (dmoAllowDropTable)';
  SDropColumnNotAllowed = 'dropping columns is not allowed (dmoAllowDropColumn)';
  SKeepIndexes = 'surplus index kept (dmoKeepIndexes)';
  SKeepObjects = 'surplus object kept (dmoKeepObjects)';
  SNarrowing = 'type change from %s to %s can lose data (dmoAllowNarrowing)';
  SNotSupported = '%s is not supported by the SQL engine';
  SNeedsRebuild = '%s needs a table rebuild, which the SQL engine does not provide';
  SRebuildBlocked = '%s needs a table rebuild, which would also apply a change that is not allowed: %s';
  SRebuildFailed = '%s needs a table rebuild, which the SQL engine could not generate';
  SCannotAlter = 'changing %s is not supported';
  SNoSchemas = 'the SQL engine has no schemas';
  SNoDomains = 'the SQL engine has no domains';
  SExpressionIndex = 'an expression index';

const
  FieldTypeProps : array[0..6] of String = ('FieldType','Size','Precision','DBTypeName','DomainName','Collation','CharacterSet');
  FieldRebuildProps : array[0..6] of String = ('IdentityKind','IdentityStart','IdentityIncrement','SequenceName',
                                               'ComputedExpression','ComputedStored','Constraint');

type

  { TDDTableAction }

  TDDTableAction = class
    Diff : TDDDifference;
    Phase : TDDMigrationPhase;
    SQL : String;
    What : String;
    NeedsRebuild : Boolean;
    Structural : Boolean;
  end;

  { TDDTableState }

  TDDTableState = class
    Current : TDDTableDef;
    Desired : TDDTableDef;
    Actions : TFPObjectList;
    NeedsRebuild : Boolean;
    BlockReason : String;
    constructor Create(aCurrent, aDesired : TDDTableDef);
    destructor Destroy; override;
  end;


constructor TDDTableState.Create(aCurrent, aDesired: TDDTableDef);

begin
  Current:=aCurrent;
  Desired:=aDesired;
  Actions:=TFPObjectList.Create(True);
end;


destructor TDDTableState.Destroy;

begin
  Actions.Free;
  inherited Destroy;
end;


// Readable description of the object of a difference, e.g. 'Field T.F'.
function DiffDescription(aDiff: TDDDifference): String;

begin
  Result:=DDObjectTypeName(aDiff.ObjectType)+' ';
  if (aDiff.TableName<>'') and (aDiff.ObjectType<>otTable) then
    Result:=Result+aDiff.TableName+'.';
  Result:=Result+aDiff.ObjectName;
end;


// True if any of aProps is a changed property of aDiff.
function AnyChanged(aDiff: TDDDifference; const aProps: array of String): Boolean;

var
  lProp: String;

begin
  Result:=False;
  for lProp in aProps do
    if aDiff.IsChanged(lProp) then
      Exit(True);
end;


// True if aDiff has changed properties other than aProps.
function OtherChanged(aDiff: TDDDifference; const aProps: array of String): Boolean;

var
  lIndex: Integer;
  lProp: String;
  lFound: Boolean;

begin
  Result:=False;
  for lIndex:=0 to aDiff.ChangedProperties.Count-1 do
    begin
    lFound:=False;
    for lProp in aProps do
      if SameText(lProp,aDiff.ChangedProperties[lIndex]) then
        lFound:=True;
    if not lFound then
      Exit(True);
    end;
end;


// Portable type, size and precision of a field, mapping DBTypeName when the type is unknown.
procedure ResolveFieldType(aField: TDDFieldDef; aEngine: TFPDDSQLEngine; out aType: TFieldType; out aSize, aPrecision: Integer);

begin
  aType:=aField.FieldType;
  aSize:=aField.Size;
  aPrecision:=aField.Precision;
  if (aType=ftUnknown) and (aField.DBTypeName<>'') and Assigned(aEngine) then
    aType:=aEngine.NativeTypeToFieldType(aField.DBTypeName,aSize,aPrecision);
end;


// Readable type of a field, e.g. String(40).
function FieldTypeText(aField: TDDFieldDef): String;

begin
  if aField.DBTypeName<>'' then
    Result:=aField.DBTypeName
  else
    begin
    Result:=FieldTypeNames[aField.FieldType];
    if aField.Precision<>0 then
      Result:=Result+Format('(%d,%d)',[aField.Precision,aField.Size])
    else if aField.Size<>0 then
      Result:=Result+Format('(%d)',[aField.Size]);
    end;
end;


// Family of a portable type and its rank within the family; family 0 is unknown.
procedure TypeFamily(aType: TFieldType; out aFamily, aRank: Integer);

begin
  aFamily:=0;
  aRank:=0;
  case aType of
    ftShortint, ftByte : begin aFamily:=1; aRank:=1; end;
    ftSmallint, ftWord : begin aFamily:=1; aRank:=2; end;
    ftInteger, ftAutoInc, ftLongWord : begin aFamily:=1; aRank:=3; end;
    ftLargeint : begin aFamily:=1; aRank:=4; end;
    ftFixedChar, ftFixedWideChar : begin aFamily:=2; aRank:=1; end;
    ftString, ftWideString, ftGuid : begin aFamily:=2; aRank:=2; end;
    ftMemo, ftWideMemo, ftFmtMemo : begin aFamily:=2; aRank:=3; end;
    ftSingle : begin aFamily:=3; aRank:=1; end;
    ftFloat, ftExtended : begin aFamily:=3; aRank:=2; end;
    ftBCD, ftFMTBcd : begin aFamily:=4; aRank:=1; end;
    ftDate : begin aFamily:=5; aRank:=1; end;
    ftDateTime, ftTimeStamp : begin aFamily:=5; aRank:=2; end;
    ftTime : begin aFamily:=6; aRank:=1; end;
    ftBytes : begin aFamily:=7; aRank:=1; end;
    ftVarBytes : begin aFamily:=7; aRank:=2; end;
    ftBlob, ftGraphic, ftTypedBinary : begin aFamily:=7; aRank:=3; end;
    ftBoolean : begin aFamily:=8; aRank:=1; end;
    ftCurrency : begin aFamily:=9; aRank:=1; end;
  else
    ;
  end;
end;


function IsNarrowingFieldChange(aCurrent, aDesired: TDDFieldDef; aEngine: TFPDDSQLEngine): Boolean;

var
  lCurType, lNewType: TFieldType;
  lCurSize, lCurPrec, lNewSize, lNewPrec: Integer;
  lCurFamily, lCurRank, lNewFamily, lNewRank: Integer;

begin
  ResolveFieldType(aCurrent,aEngine,lCurType,lCurSize,lCurPrec);
  ResolveFieldType(aDesired,aEngine,lNewType,lNewSize,lNewPrec);
  TypeFamily(lCurType,lCurFamily,lCurRank);
  TypeFamily(lNewType,lNewFamily,lNewRank);
  if (lCurFamily=0) or (lNewFamily=0) then
    Exit((lCurType<>lNewType) or (lCurSize<>lNewSize) or (lCurPrec<>lNewPrec)
         or not SameText(aCurrent.DBTypeName,aDesired.DBTypeName));
  if lCurFamily<>lNewFamily then
    Exit(True);
  if lNewRank<lCurRank then
    Exit(True);
  case lNewFamily of
    2, 7 :
      Result:=(lNewRank<3) and (lNewSize>0) and ((lCurRank=3) or ((lCurSize>0) and (lNewSize<lCurSize)));
    4 :
      Result:=(lNewPrec>0) and (lCurPrec>0) and ((lNewSize<lCurSize) or ((lNewPrec-lNewSize)<(lCurPrec-lCurSize)));
  else
    Result:=False;
  end;
end;


// Schema-qualified lookup key Schema.Name, or Name without a schema.
function QualifiedKey(const aSchema, aName: String): String;

begin
  if aSchema<>'' then
    Result:=aSchema+'.'+aName
  else
    Result:=aName;
end;


// Source text of a programmable object.
function RoutineText(aObject: TPersistent): String;

begin
  if aObject is TDDViewDef then
    Result:=TDDViewDef(aObject).Source
  else if aObject is TDDProcedureDef then
    Result:=TDDProcedureDef(aObject).Body
  else if aObject is TDDTriggerDef then
    Result:=TDDTriggerDef(aObject).WhenClause+' '+TDDTriggerDef(aObject).Body
  else
    Result:='';
end;


// Name by which other objects refer to a programmable object or exception.
function RoutineName(aObject: TPersistent): String;

begin
  if aObject is TDDObjectDef then
    Result:=TDDObjectDef(aObject).ObjectName
  else
    Result:='';
end;


// Order aList so that an object comes after the objects of the list it references; aReverse gives the opposite order.
procedure OrderByReferences(aList: TFPList; aReverse: Boolean);

var
  lDone: array of Boolean;
  lOrdered: TFPList;
  lIndex, lOther: Integer;
  lReady, lProgress: Boolean;

begin
  lDone:=nil;
  SetLength(lDone,aList.Count);
  lOrdered:=TFPList.Create;
  try
    repeat
      lProgress:=False;
      for lIndex:=0 to aList.Count-1 do
        if not lDone[lIndex] then
          begin
          lReady:=True;
          for lOther:=0 to aList.Count-1 do
            if (lOther<>lIndex) and not lDone[lOther]
               and DDSourceRefersTo(RoutineText(TPersistent(aList[lIndex])),RoutineName(TPersistent(aList[lOther]))) then
              lReady:=False;
          if lReady then
            begin
            lOrdered.Add(aList[lIndex]);
            lDone[lIndex]:=True;
            lProgress:=True;
            end;
          end;
    until not lProgress;
    for lIndex:=0 to aList.Count-1 do
      if not lDone[lIndex] then
        lOrdered.Add(aList[lIndex]);
    aList.Clear;
    if aReverse then
      for lIndex:=lOrdered.Count-1 downto 0 do
        aList.Add(lOrdered[lIndex])
    else
      for lIndex:=0 to lOrdered.Count-1 do
        aList.Add(lOrdered[lIndex]);
  finally
    lOrdered.Free;
  end;
end;


// Dictionary an object belongs to, Nil if unknown.
function DictionaryOf(aObject: TPersistent): TFPDataDictionary;

begin
  Result:=nil;
  if aObject is TDDTableDef then
    Result:=TDDTableDef(aObject).DataDictionary
  else if aObject is TCollectionItem then
    begin
    if TCollectionItem(aObject).Collection is TDDObjectDefs then
      Result:=TDDObjectDefs(TCollectionItem(aObject).Collection).DataDictionary
    else if TCollectionItem(aObject).Collection is TDDTableCollection then
      Result:=TDDTableCollection(TCollectionItem(aObject).Collection).DataDictionary
    else if TCollectionItem(aObject).Collection is TDDSequenceDefs then
      Result:=TDDSequenceDefs(TCollectionItem(aObject).Collection).DataDictionary
    else if TCollectionItem(aObject).Collection is TDDDomainDefs then
      Result:=TDDDomainDefs(TCollectionItem(aObject).Collection).DataDictionary;
    end;
end;


// Kind of programmable object, for ReplaceKinds.
function ReplaceKindOf(aObject: TPersistent; out aKind: TDDReplaceKind): Boolean;

begin
  Result:=True;
  if aObject is TDDViewDef then
    aKind:=rkView
  else if aObject is TDDProcedureDef then
    aKind:=rkProcedure
  else if aObject is TDDTriggerDef then
    aKind:=rkTrigger
  else
    Result:=False;
end;


{ TDDSkippedChange }

constructor TDDSkippedChange.Create(aDifference: TDDDifference; aReason: TDDSkipReason; const aMessage: String);

begin
  inherited Create;
  FDifference:=aDifference;
  FReason:=aReason;
  FMessage:=aMessage;
end;


{ TDDSkippedChangeList }

function TDDSkippedChangeList.GetChange(aIndex: Integer): TDDSkippedChange;

begin
  Result:=TDDSkippedChange(Items[aIndex]);
end;


function TDDSkippedChangeList.IndexOfChange(aObjectType: TObjectType; const aName: String): Integer;

begin
  Result:=0;
  while (Result<Count)
        and not ((Changes[Result].Difference.ObjectType=aObjectType)
                 and SameText(Changes[Result].Difference.ObjectName,aName)) do
    Inc(Result);
  if Result>=Count then
    Result:=-1;
end;


function TDDSkippedChangeList.FindChange(aObjectType: TObjectType; const aName: String): TDDSkippedChange;

var
  lIndex: Integer;

begin
  lIndex:=IndexOfChange(aObjectType,aName);
  if lIndex>=0 then
    Result:=Changes[lIndex]
  else
    Result:=nil;
end;


procedure TDDSkippedChangeList.ToStrings(aList: TStrings);

var
  lIndex: Integer;

begin
  for lIndex:=0 to Count-1 do
    aList.Add(Changes[lIndex].Message);
end;


{ TDDMigrationGenerator }

constructor TDDMigrationGenerator.Create(aEngine: TFPDDSQLEngine);

var
  lPhase: TDDMigrationPhase;

begin
  inherited Create;
  if aEngine=nil then
    raise EDDMigration.Create(SErrNoEngine);
  FEngine:=aEngine;
  FSkipped:=TDDSkippedChangeList.Create(True);
  for lPhase in TDDMigrationPhase do
    FPhases[lPhase]:=TStringList.Create;
  FTables:=TFPObjectList.Create(True);
  FDropTables:=TFPList.Create;
  FAlteredTables:=TStringList.Create;
  FAlteredTables.CaseSensitive:=False;
  FDropRoutines:=TFPList.Create;
  FCreateRoutines:=TFPList.Create;
  FReplaceRoutines:=TFPList.Create;
  FEmittedGrants:=TStringList.Create;
  FEmittedGrants.CaseSensitive:=False;
  FExtraDiffs:=TDDDifferenceList.Create(True);
  InitReplaceDefaults;
end;


destructor TDDMigrationGenerator.Destroy;

var
  lPhase: TDDMigrationPhase;

begin
  FreeAndNil(FDiffer);
  FreeAndNil(FExtraDiffs);
  FreeAndNil(FEmittedGrants);
  FreeAndNil(FReplaceRoutines);
  FreeAndNil(FCreateRoutines);
  FreeAndNil(FDropRoutines);
  FreeAndNil(FAlteredTables);
  FreeAndNil(FDropTables);
  FreeAndNil(FTables);
  for lPhase in TDDMigrationPhase do
    FreeAndNil(FPhases[lPhase]);
  FreeAndNil(FSkipped);
  inherited Destroy;
end;


procedure TDDMigrationGenerator.InitReplaceDefaults;

var
  lDialect: String;

begin
  lDialect:=UpperCase(FEngine.DialectName);
  FReplaceKinds:=[];
  FReplaceClause:='OR REPLACE';
  if Pos('FIREBIRD',lDialect)>0 then
    begin
    FReplaceKinds:=[rkView,rkProcedure,rkTrigger];
    FReplaceClause:='OR ALTER';
    end
  else if (Pos('POSTGRES',lDialect)>0) or (lDialect='PQ') then
    begin
    FReplaceKinds:=[rkProcedure];
    if FEngine.TargetVersionAtLeast(14) then
      Include(FReplaceKinds,rkTrigger);
    end
  else if Pos('ORACLE',lDialect)>0 then
    FReplaceKinds:=[rkView,rkProcedure,rkTrigger]
  else if Pos('MYSQL',lDialect)>0 then
    FReplaceKinds:=[rkView]
  else if Pos('MSSQL',lDialect)>0 then
    begin
    FReplaceKinds:=[rkView,rkProcedure,rkTrigger];
    FReplaceClause:='OR ALTER';
    end;
end;


procedure TDDMigrationGenerator.ClearState;

var
  lPhase: TDDMigrationPhase;

begin
  FSkipped.Clear;
  for lPhase in TDDMigrationPhase do
    FPhases[lPhase].Clear;
  FTables.Clear;
  FDropTables.Clear;
  FAlteredTables.Clear;
  FDropRoutines.Clear;
  FCreateRoutines.Clear;
  FReplaceRoutines.Clear;
  FEmittedGrants.Clear;
  FExtraDiffs.Clear;
  FActiveSourceDD:=FSourceDD;
  FActiveTargetDD:=FTargetDD;
end;


function TDDMigrationGenerator.GetDifferences: TDDDifferenceList;

begin
  if Assigned(FDiffer) then
    Result:=FDiffer.Differences
  else
    Result:=nil;
end;


function TDDMigrationGenerator.RoutineDiff(aObject: TPersistent): TDDDifference;

var
  lIndex: Integer;
  lDiff: TDDDifference;
  lSource, lTarget: TPersistent;
  lType: TObjectType;

begin
  for lIndex:=0 to FCurrentDiffs.Count-1 do
    begin
    lDiff:=FCurrentDiffs[lIndex];
    if (lDiff.SourceObject=aObject) or (lDiff.TargetObject=aObject) then
      Exit(lDiff);
    end;
  for lIndex:=0 to FExtraDiffs.Count-1 do
    begin
    lDiff:=FExtraDiffs[lIndex];
    if (lDiff.SourceObject=aObject) or (lDiff.TargetObject=aObject) then
      Exit(lDiff);
    end;
  if DictionaryOf(aObject)=FActiveTargetDD then
    begin
    lTarget:=aObject;
    lSource:=FindCounterpart(FActiveSourceDD,aObject);
    end
  else
    begin
    lSource:=aObject;
    lTarget:=FindCounterpart(FActiveTargetDD,aObject);
    end;
  if aObject is TDDViewDef then
    lType:=otViewDef
  else if aObject is TDDProcedureDef then
    lType:=otProcedureDef
  else if aObject is TDDTriggerDef then
    lType:=otTriggerDef
  else
    lType:=otExceptionDef;
  Result:=TDDDifference.Create(dtDifferent,lType,lSource,lTarget,nil,nil,nil);
  FExtraDiffs.Add(Result);
end;


procedure TDDMigrationGenerator.ResolveDictionaries(aDiffs: TDDDifferenceList);

var
  lIndex: Integer;

begin
  lIndex:=0;
  while (lIndex<aDiffs.Count) and not (Assigned(FActiveSourceDD) and Assigned(FActiveTargetDD)) do
    begin
    if (FActiveSourceDD=nil) and Assigned(aDiffs[lIndex].SourceObject) then
      FActiveSourceDD:=DictionaryOf(aDiffs[lIndex].SourceObject);
    if (FActiveTargetDD=nil) and Assigned(aDiffs[lIndex].TargetObject) then
      FActiveTargetDD:=DictionaryOf(aDiffs[lIndex].TargetObject);
    Inc(lIndex);
    end;
end;


// True if the index is on an expression instead of fields.
function IsExpressionIndex(aIndex: TDDIndexDef): Boolean;

begin
  Result:=(ixExpression in aIndex.Options) or ((aIndex.Expression<>'') and (Trim(aIndex.Fields)=''));
end;


function TDDMigrationGenerator.Emit(aPhase: TDDMigrationPhase; const aSQL: String; aDiff: TDDDifference;
  const aWhat: String): Boolean;

var
  lSQL: String;

begin
  lSQL:=TrimRight(aSQL);
  Result:=lSQL<>'';
  if Result then
    FPhases[aPhase].Add(lSQL)
  else if Assigned(aDiff) then
    Skip(aDiff,srNotSupported,DiffDescription(aDiff)+': '+Format(SNotSupported,[aWhat]));
end;


procedure TDDMigrationGenerator.Skip(aDiff: TDDDifference; aReason: TDDSkipReason; const aMessage: String);

begin
  FSkipped.Add(TDDSkippedChange.Create(aDiff,aReason,aMessage));
end;


function TDDMigrationGenerator.IsNarrowing(aCurrent, aDesired: TDDFieldDef): Boolean;

begin
  Result:=IsNarrowingFieldChange(aCurrent,aDesired,FEngine);
end;


function TDDMigrationGenerator.CanRebuild: Boolean;

var
  lRebuilder: IDDTableRebuilder;

begin
  Result:=Assigned(FOnRebuildTable) or Supports(FEngine,IDDTableRebuilder,lRebuilder);
end;


function TDDMigrationGenerator.RebuildTable(aCurrent, aDesired: TDDTableDef; aSQL: TStrings): Boolean;

var
  lRebuilder: IDDTableRebuilder;

begin
  Result:=False;
  if Assigned(FOnRebuildTable) then
    FOnRebuildTable(Self,aCurrent,aDesired,aSQL,Result);
  if not Result and Supports(FEngine,IDDTableRebuilder,lRebuilder) then
    begin
    aSQL.Clear;
    Result:=lRebuilder.RebuildTableSQL(aCurrent,aDesired,aSQL);
    end;
end;


function TDDMigrationGenerator.ReplaceSQL(const aCreateSQL: String): String;

var
  lSQL: String;

begin
  lSQL:=TrimLeft(aCreateSQL);
  if SameText(Copy(lSQL,1,7),'CREATE ') then
    Result:='CREATE '+FReplaceClause+' '+TrimLeft(Copy(lSQL,8,Length(lSQL)-7))
  else
    Result:='';
end;


function TDDMigrationGenerator.TableState(aDiff: TDDDifference): TObject;

var
  lIndex: Integer;
  lState: TDDTableState;
  lCurrent, lDesired: TDDTableDef;

begin
  lCurrent:=aDiff.TargetTable;
  lDesired:=aDiff.SourceTable;
  for lIndex:=0 to FTables.Count-1 do
    begin
    lState:=TDDTableState(FTables[lIndex]);
    if (Assigned(lCurrent) and (lState.Current=lCurrent)) or (Assigned(lDesired) and (lState.Desired=lDesired)) then
      begin
      if lState.Current=nil then
        lState.Current:=lCurrent;
      if lState.Desired=nil then
        lState.Desired:=lDesired;
      Exit(lState);
      end;
    end;
  if Assigned(lCurrent) and (lDesired=nil) and Assigned(FActiveSourceDD) then
    lDesired:=FActiveSourceDD.Tables.FindTable(QualifiedKey(lCurrent.SchemaName,lCurrent.TableName));
  if Assigned(lDesired) and (lCurrent=nil) and Assigned(FActiveTargetDD) then
    lCurrent:=FActiveTargetDD.Tables.FindTable(QualifiedKey(lDesired.SchemaName,lDesired.TableName));
  lState:=TDDTableState.Create(lCurrent,lDesired);
  FTables.Add(lState);
  Result:=lState;
end;


procedure TDDMigrationGenerator.AddAction(aDiff: TDDDifference; aPhase: TDDMigrationPhase; const aSQL, aWhat: String;
  aStructural: Boolean);

var
  lAction: TDDTableAction;

begin
  lAction:=TDDTableAction.Create;
  lAction.Diff:=aDiff;
  lAction.Phase:=aPhase;
  lAction.SQL:=TrimRight(aSQL);
  lAction.What:=aWhat;
  lAction.Structural:=aStructural;
  lAction.NeedsRebuild:=(lAction.SQL='');
  TDDTableState(TableState(aDiff)).Actions.Add(lAction);
  if lAction.NeedsRebuild then
    TDDTableState(TableState(aDiff)).NeedsRebuild:=True;
end;


procedure TDDMigrationGenerator.AddRebuildAction(aDiff: TDDDifference; const aWhat: String);

begin
  AddAction(aDiff,mpAlterColumns,'',aWhat,True);
end;


procedure TDDMigrationGenerator.BlockRebuild(aDiff: TDDDifference; const aReason: String);

var
  lState: TDDTableState;

begin
  lState:=TDDTableState(TableState(aDiff));
  if lState.BlockReason='' then
    lState.BlockReason:=aReason;
end;


procedure TDDMigrationGenerator.EmitComment(aDiff: TDDDifference; aObjectType: TObjectType; const aName,
  aComment: String);

begin
  Emit(mpComments,FEngine.CreateCommentSQL(aObjectType,aName,aComment),aDiff,'COMMENT ON');
end;


procedure TDDMigrationGenerator.EmitObjectComment(aDiff: TDDDifference; aObject: TPersistent; aForce: Boolean);

var
  lType: TObjectType;
  lName, lComment: String;

begin
  lType:=otUnknown;
  lName:=RoutineName(aObject);
  lComment:='';
  if aObject is TDDViewDef then
    begin
    lType:=otViewDef;
    lComment:=TDDViewDef(aObject).Comment;
    end
  else if aObject is TDDProcedureDef then
    begin
    lType:=otProcedureDef;
    lComment:=TDDProcedureDef(aObject).Comment;
    end
  else if aObject is TDDTriggerDef then
    begin
    lType:=otTriggerDef;
    lComment:=TDDTriggerDef(aObject).Comment;
    end
  else if aObject is TDDSequenceDef then
    begin
    lType:=otSequenceDef;
    lName:=TDDSequenceDef(aObject).SequenceName;
    lComment:=TDDSequenceDef(aObject).Comment;
    end
  else if aObject is TDDDomainDef then
    begin
    lType:=otDomainDef;
    lName:=TDDDomainDef(aObject).DomainName;
    lComment:=TDDDomainDef(aObject).Comment;
    end
  else if aObject is TDDSchemaDef then
    begin
    lType:=otSchemaDef;
    lComment:=TDDSchemaDef(aObject).Comment;
    end
  else if aObject is TDDUserTypeDef then
    begin
    lType:=otUserTypeDef;
    lComment:=TDDUserTypeDef(aObject).Comment;
    end
  else if aObject is TDDExceptionDef then
    begin
    lType:=otExceptionDef;
    lComment:=TDDExceptionDef(aObject).Comment;
    end
  else if aObject is TDDRoleDef then
    begin
    lType:=otRoleDef;
    lComment:=TDDRoleDef(aObject).Comment;
    end;
  if (lType<>otUnknown) and (aForce or (lComment<>'')) then
    EmitComment(aDiff,lType,lName,lComment);
end;


procedure TDDMigrationGenerator.EmitGrantsFor(aObject: TPersistent);

var
  lIndex: Integer;
  lGrant: TDDGrantDef;
  lKey: String;

begin
  if FActiveSourceDD=nil then
    Exit;
  for lIndex:=0 to FActiveSourceDD.Grants.Count-1 do
    begin
    lGrant:=FActiveSourceDD.Grants[lIndex];
    if not SameText(lGrant.ObjectName,RoutineName(aObject)) then
      Continue;
    lKey:=lGrant.ObjectName+':'+lGrant.Grantee+':'+IntToStr(Ord(lGrant.ObjectType));
    if FEmittedGrants.IndexOf(lKey)>=0 then
      Continue;
    FEmittedGrants.Add(lKey);
    Emit(mpGrants,FEngine.CreateGrantSQL(lGrant),RoutineDiff(aObject),'GRANT');
    end;
end;


procedure TDDMigrationGenerator.CreateTable(aDiff: TDDDifference; aTable: TDDTableDef);

var
  lKeys: TFPDDFieldList;
  lIndex: Integer;
  lField: TDDFieldDef;
  lIndexDef: TDDIndexDef;

begin
  FEngine.TableDef:=aTable;
  lKeys:=TFPDDFieldList.Create(False);
  try
    if Assigned(aTable.PrimaryIndexDef) then
      aTable.Fields.FillFieldList(aTable.PrimaryIndexDef.Fields,lKeys)
    else
      for lIndex:=0 to aTable.Fields.Count-1 do
        if pfInKey in aTable.Fields[lIndex].ProviderFlags then
          lKeys.Add(aTable.Fields[lIndex]);
    if not Emit(mpCreateTables,FEngine.CreateCreateSQL(lKeys),aDiff,'CREATE TABLE') then
      Exit;
  finally
    lKeys.Free;
  end;
  for lIndex:=0 to aTable.Indexes.Count-1 do
    begin
    lIndexDef:=aTable.Indexes[lIndex];
    if (ixPrimary in lIndexDef.Options)
       or ((lIndexDef.ConstraintName<>'')
           and (Assigned(aTable.UniqueConstraints.FindUniqueConstraint(lIndexDef.ConstraintName))
                or Assigned(aTable.ForeignKeys.FindForeignKey(lIndexDef.ConstraintName)))) then
      Continue;
    FEngine.TableDef:=aTable;
    if IsExpressionIndex(lIndexDef) and not FEngine.SupportsExpressionIndexes then
      Emit(mpCreateIndexes,'',aDiff,'CREATE INDEX '+lIndexDef.IndexName)
    else
      Emit(mpCreateIndexes,FEngine.CreateIndexSQL(lIndexDef),aDiff,'CREATE INDEX '+lIndexDef.IndexName);
    if lIndexDef.Comment<>'' then
      EmitComment(aDiff,otIndexDef,lIndexDef.IndexName,lIndexDef.Comment);
    end;
  for lIndex:=0 to aTable.CheckConstraints.Count-1 do
    begin
    FEngine.TableDef:=aTable;
    Emit(mpCreateConstraints,FEngine.CreateCheckConstraintSQL(aTable.CheckConstraints[lIndex]),aDiff,
         'adding check constraint '+aTable.CheckConstraints[lIndex].ConstraintName);
    end;
  for lIndex:=0 to aTable.UniqueConstraints.Count-1 do
    begin
    FEngine.TableDef:=aTable;
    Emit(mpCreateConstraints,FEngine.CreateUniqueConstraintSQL(aTable.UniqueConstraints[lIndex]),aDiff,
         'adding unique constraint '+aTable.UniqueConstraints[lIndex].ConstraintName);
    end;
  for lIndex:=0 to aTable.ForeignKeys.Count-1 do
    begin
    FEngine.TableDef:=aTable;
    Emit(mpCreateForeignKeys,FEngine.CreateForeignKeySQL(aTable.ForeignKeys[lIndex]),aDiff,
         'adding foreign key '+aTable.ForeignKeys[lIndex].KeyName);
    end;
  if aTable.Comment<>'' then
    EmitComment(aDiff,otTable,aTable.TableName,aTable.Comment);
  for lIndex:=0 to aTable.Fields.Count-1 do
    begin
    lField:=aTable.Fields[lIndex];
    if lField.Comment<>'' then
      EmitComment(aDiff,otField,aTable.TableName+'.'+lField.FieldName,lField.Comment);
    end;
end;


procedure TDDMigrationGenerator.ProcessTable(aDiff: TDDDifference);

var
  lCurrent, lDesired: TDDTableDef;

begin
  lDesired:=TDDTableDef(aDiff.SourceObject);
  lCurrent:=TDDTableDef(aDiff.TargetObject);
  case aDiff.DifferenceType of
    dtMissing :
      CreateTable(aDiff,lDesired);
    dtSurplus :
      if dmoAllowDropTable in FOptions then
        FDropTables.Add(aDiff)
      else
        Skip(aDiff,srNotAllowed,DiffDescription(aDiff)+': '+SDropTableNotAllowed);
    dtDifferent :
      begin
      if aDiff.IsChanged('TableName') then
        Emit(mpAlterColumns,FEngine.RenameTableSQL(lCurrent,lDesired.TableName),aDiff,'renaming a table');
      if aDiff.IsChanged('Comment') then
        EmitComment(aDiff,otTable,lDesired.TableName,lDesired.Comment);
      if aDiff.IsChanged('PrimaryKeyConstraintName') then
        AddRebuildAction(aDiff,'changing the primary key constraint name');
      if OtherChanged(aDiff,['TableName','Comment','PrimaryKeyConstraintName']) then
        Skip(aDiff,srNotSupported,DiffDescription(aDiff)+': '+Format(SCannotAlter,[aDiff.ChangedProperties.CommaText]));
      end;
  end;
end;


procedure TDDMigrationGenerator.ProcessField(aDiff: TDDDifference);

var
  lCurrent, lDesired: TDDFieldDef;
  lName, lTypeText: String;

begin
  lDesired:=TDDFieldDef(aDiff.SourceObject);
  lCurrent:=TDDFieldDef(aDiff.TargetObject);
  case aDiff.DifferenceType of
    dtMissing :
      begin
      AddAction(aDiff,mpAlterColumns,FEngine.AddFieldSQL(lDesired),'adding a field');
      if lDesired.Comment<>'' then
        EmitComment(aDiff,otField,aDiff.TableName+'.'+lDesired.FieldName,lDesired.Comment);
      end;
    dtSurplus :
      if dmoAllowDropColumn in FOptions then
        AddAction(aDiff,mpDropColumns,FEngine.DropFieldSQL(lCurrent),'dropping a field',True)
      else
        begin
        Skip(aDiff,srNotAllowed,DiffDescription(aDiff)+': '+SDropColumnNotAllowed);
        BlockRebuild(aDiff,SDropColumnNotAllowed);
        end;
    dtDifferent :
      begin
      lName:=aDiff.TableName+'.'+lDesired.FieldName;
      if aDiff.IsChanged('FieldName') then
        AddAction(aDiff,mpAlterColumns,FEngine.RenameFieldSQL(lCurrent,lDesired.FieldName),'renaming a field');
      if AnyChanged(aDiff,FieldTypeProps) then
        begin
        if IsNarrowing(lCurrent,lDesired) and not (dmoAllowNarrowing in FOptions) then
          begin
          lTypeText:=Format(SNarrowing,[FieldTypeText(lCurrent),FieldTypeText(lDesired)]);
          Skip(aDiff,srNarrowing,DiffDescription(aDiff)+': '+lTypeText);
          BlockRebuild(aDiff,lTypeText);
          end
        else if FEngine.CanAlterFieldType then
          AddAction(aDiff,mpAlterColumns,FEngine.AlterFieldTypeSQL(lDesired),'changing the type of a field',True)
        else
          AddRebuildAction(aDiff,'changing the type of a field');
        end;
      if aDiff.IsChanged('Required') then
        begin
        if FEngine.CanAlterNullability then
          AddAction(aDiff,mpAlterColumns,FEngine.AlterFieldNullSQL(lDesired),'changing the nullability of a field')
        else
          AddRebuildAction(aDiff,'changing the nullability of a field');
        end;
      if aDiff.IsChanged('DBDefault') then
        AddAction(aDiff,mpAlterColumns,FEngine.AlterFieldDefaultSQL(lDesired),'changing the default of a field');
      if AnyChanged(aDiff,FieldRebuildProps) then
        AddRebuildAction(aDiff,'changing identity, computed expression or check of a field');
      if aDiff.IsChanged('Comment') then
        EmitComment(aDiff,otField,lName,lDesired.Comment);
      end;
  end;
end;


function TDDMigrationGenerator.IndexBacksConstraint(aDiff: TDDDifference): Boolean;

  function Backs(aIndex: TDDIndexDef; aTable: TDDTableDef): Boolean;

  begin
    Result:=Assigned(aIndex) and Assigned(aTable) and (aIndex.ConstraintName<>'')
            and not (ixPrimary in aIndex.Options)
            and (Assigned(aTable.UniqueConstraints.FindUniqueConstraint(aIndex.ConstraintName))
                 or Assigned(aTable.ForeignKeys.FindForeignKey(aIndex.ConstraintName)));
  end;

begin
  Result:=Backs(TDDIndexDef(aDiff.SourceObject),aDiff.SourceTable)
          or Backs(TDDIndexDef(aDiff.TargetObject),aDiff.TargetTable);
end;


procedure TDDMigrationGenerator.ProcessIndex(aDiff: TDDDifference);

var
  lCurrent, lDesired: TDDIndexDef;
  lPrimary: Boolean;

begin
  if IndexBacksConstraint(aDiff) then
    Exit;
  lDesired:=TDDIndexDef(aDiff.SourceObject);
  lCurrent:=TDDIndexDef(aDiff.TargetObject);
  lPrimary:=(Assigned(lDesired) and (ixPrimary in lDesired.Options))
            or (Assigned(lCurrent) and (ixPrimary in lCurrent.Options));
  if (aDiff.DifferenceType=dtDifferent) and not OtherChanged(aDiff,['Comment']) then
    begin
    EmitComment(aDiff,otIndexDef,lDesired.IndexName,lDesired.Comment);
    Exit;
    end;
  if lPrimary then
    begin
    if aDiff.DifferenceType=dtSurplus then
      AddAction(aDiff,mpDropIndexes,FEngine.DropConstraintSQL(QualifiedKey(aDiff.TargetTable.SchemaName,aDiff.TableName),lCurrent.IndexName),'dropping the primary key')
    else
      AddRebuildAction(aDiff,'changing the primary key');
    Exit;
    end;
  if Assigned(lDesired) and IsExpressionIndex(lDesired) and not FEngine.SupportsExpressionIndexes then
    begin
    Skip(aDiff,srNotSupported,DiffDescription(aDiff)+': '+Format(SNotSupported,[SExpressionIndex]));
    Exit;
    end;
  if aDiff.DifferenceType=dtSurplus then
    begin
    if dmoKeepIndexes in FOptions then
      Skip(aDiff,srNotAllowed,DiffDescription(aDiff)+': '+SKeepIndexes)
    else
      AddAction(aDiff,mpDropIndexes,FEngine.DropIndexSQL(lCurrent),'dropping an index');
    Exit;
    end;
  if aDiff.DifferenceType=dtDifferent then
    AddAction(aDiff,mpDropIndexes,FEngine.DropIndexSQL(lCurrent),'dropping an index');
  FEngine.TableDef:=aDiff.SourceTable;
  AddAction(aDiff,mpCreateIndexes,FEngine.CreateIndexSQL(lDesired),'creating an index');
  if (lDesired.Comment<>'') and ((aDiff.DifferenceType=dtMissing) or aDiff.IsChanged('Comment')) then
    EmitComment(aDiff,otIndexDef,lDesired.IndexName,lDesired.Comment);
end;


procedure TDDMigrationGenerator.ProcessForeignKey(aDiff: TDDDifference);

var
  lCurrent, lDesired: TDDForeignKeyDef;

begin
  lDesired:=TDDForeignKeyDef(aDiff.SourceObject);
  lCurrent:=TDDForeignKeyDef(aDiff.TargetObject);
  if (aDiff.DifferenceType=dtDifferent) and not OtherChanged(aDiff,['Comment']) then
    begin
    EmitComment(aDiff,otForeignKeyDef,aDiff.TableName+'.'+lDesired.KeyName,lDesired.Comment);
    Exit;
    end;
  if aDiff.DifferenceType in [dtSurplus,dtDifferent] then
    begin
    FEngine.TableDef:=aDiff.TargetTable;
    AddAction(aDiff,mpDropForeignKeys,FEngine.DropForeignKeySQL(lCurrent),'dropping a foreign key');
    end;
  if aDiff.DifferenceType in [dtMissing,dtDifferent] then
    begin
    FEngine.TableDef:=aDiff.SourceTable;
    AddAction(aDiff,mpCreateForeignKeys,FEngine.CreateForeignKeySQL(lDesired),'adding a foreign key');
    if lDesired.Comment<>'' then
      EmitComment(aDiff,otForeignKeyDef,aDiff.TableName+'.'+lDesired.KeyName,lDesired.Comment);
    end;
end;


procedure TDDMigrationGenerator.ProcessConstraint(aDiff: TDDDifference);

var
  lName, lComment: String;

begin
  if Assigned(aDiff.SourceObject) then
    begin
    lName:=TDDObjectDef(aDiff.SourceObject).ObjectName;
    if aDiff.SourceObject is TDDCheckConstraintDef then
      lComment:=TDDCheckConstraintDef(aDiff.SourceObject).Comment
    else
      lComment:=TDDUniqueConstraintDef(aDiff.SourceObject).Comment;
    end
  else
    begin
    lName:=TDDObjectDef(aDiff.TargetObject).ObjectName;
    lComment:='';
    end;
  if (aDiff.DifferenceType=dtDifferent) and not OtherChanged(aDiff,['Comment']) then
    begin
    EmitComment(aDiff,aDiff.ObjectType,aDiff.TableName+'.'+lName,lComment);
    Exit;
    end;
  if aDiff.DifferenceType in [dtSurplus,dtDifferent] then
    AddAction(aDiff,mpDropConstraints,FEngine.DropConstraintSQL(QualifiedKey(aDiff.TargetTable.SchemaName,aDiff.TableName),TDDObjectDef(aDiff.TargetObject).ObjectName),
              'dropping a constraint');
  if aDiff.DifferenceType in [dtMissing,dtDifferent] then
    begin
    FEngine.TableDef:=aDiff.SourceTable;
    if aDiff.ObjectType=otCheckConstraintDef then
      AddAction(aDiff,mpCreateConstraints,FEngine.CreateCheckConstraintSQL(TDDCheckConstraintDef(aDiff.SourceObject)),
                'adding a check constraint')
    else
      AddAction(aDiff,mpCreateConstraints,FEngine.CreateUniqueConstraintSQL(TDDUniqueConstraintDef(aDiff.SourceObject)),
                'adding a unique constraint');
    if lComment<>'' then
      EmitComment(aDiff,aDiff.ObjectType,aDiff.TableName+'.'+lName,lComment);
    end;
end;


function TDDMigrationGenerator.IsReplaceable(aDiff: TDDDifference): Boolean;

var
  lKind: TDDReplaceKind;

begin
  Result:=ReplaceKindOf(aDiff.SourceObject,lKind) and (lKind in FReplaceKinds);
  if not Result then
    Exit;
  case lKind of
    rkView : Result:=not AnyChanged(aDiff,['ColumnNames','Materialized','Fields','SchemaName']);
    rkProcedure : Result:=not AnyChanged(aDiff,['Params','ReturnType','ReturnFieldType','Kind','SchemaName']);
    rkTrigger : Result:=not AnyChanged(aDiff,['TableName']);
  end;
end;


procedure TDDMigrationGenerator.ProcessRoutine(aDiff: TDDDifference);

begin
  case aDiff.DifferenceType of
    dtMissing :
      FCreateRoutines.Add(aDiff.SourceObject);
    dtSurplus :
      if dmoKeepObjects in FOptions then
        Skip(aDiff,srNotAllowed,DiffDescription(aDiff)+': '+SKeepObjects)
      else
        FDropRoutines.Add(aDiff.TargetObject);
    dtDifferent :
      if not OtherChanged(aDiff,['Comment']) then
        EmitObjectComment(aDiff,aDiff.SourceObject,True)
      else if IsReplaceable(aDiff) then
        FReplaceRoutines.Add(aDiff.SourceObject)
      else
        begin
        FDropRoutines.Add(aDiff.TargetObject);
        FCreateRoutines.Add(aDiff.SourceObject);
        end;
  end;
end;


procedure TDDMigrationGenerator.ProcessGrant(aDiff: TDDDifference);

var
  lGrant: TDDGrantDef;

begin
  if aDiff.DifferenceType in [dtSurplus,dtDifferent] then
    begin
    if (aDiff.DifferenceType=dtSurplus) and (dmoKeepObjects in FOptions) then
      Skip(aDiff,srNotAllowed,DiffDescription(aDiff)+': '+SKeepObjects)
    else
      Emit(mpRevokeGrants,FEngine.RevokeGrantSQL(TDDGrantDef(aDiff.TargetObject)),aDiff,'REVOKE');
    end;
  if aDiff.DifferenceType in [dtMissing,dtDifferent] then
    begin
    lGrant:=TDDGrantDef(aDiff.SourceObject);
    FEmittedGrants.Add(lGrant.ObjectName+':'+lGrant.Grantee+':'+IntToStr(Ord(lGrant.ObjectType)));
    Emit(mpGrants,FEngine.CreateGrantSQL(lGrant),aDiff,'GRANT');
    end;
end;


procedure TDDMigrationGenerator.ProcessObject(aDiff: TDDDifference);

var
  lObject: TPersistent;
  lCreate, lDrop: String;
  lCreatePhase, lDropPhase: TDDMigrationPhase;

begin
  if (aDiff.ObjectType=otSchemaDef) and not FEngine.SupportsSchemas then
    begin
    Skip(aDiff,srNotSupported,DiffDescription(aDiff)+': '+SNoSchemas);
    Exit;
    end;
  if (aDiff.ObjectType=otDomainDef) and not FEngine.SupportsDomains then
    begin
    Skip(aDiff,srNotSupported,DiffDescription(aDiff)+': '+SNoDomains);
    Exit;
    end;
  if aDiff.DifferenceType=dtDifferent then
    begin
    if not OtherChanged(aDiff,['Comment']) then
      begin
      EmitObjectComment(aDiff,aDiff.SourceObject,True);
      Exit;
      end;
    if aDiff.ObjectType<>otExceptionDef then
      begin
      if aDiff.IsChanged('Comment') then
        EmitObjectComment(aDiff,aDiff.SourceObject,True);
      Skip(aDiff,srNotSupported,DiffDescription(aDiff)+': '+Format(SCannotAlter,[aDiff.ChangedProperties.CommaText]));
      Exit;
      end;
    end;
  if aDiff.ObjectType=otExceptionDef then
    begin
    if (aDiff.DifferenceType=dtSurplus) and (dmoKeepObjects in FOptions) then
      Skip(aDiff,srNotAllowed,DiffDescription(aDiff)+': '+SKeepObjects)
    else if aDiff.DifferenceType in [dtSurplus,dtDifferent] then
      FDropRoutines.Add(aDiff.TargetObject);
    if aDiff.DifferenceType in [dtMissing,dtDifferent] then
      FCreateRoutines.Add(aDiff.SourceObject);
    Exit;
    end;
  if aDiff.DifferenceType=dtMissing then
    begin
    lObject:=aDiff.SourceObject;
    case aDiff.ObjectType of
      otSchemaDef : begin lCreate:=FEngine.CreateSchemaSQL(TDDSchemaDef(lObject)); lCreatePhase:=mpCreateSchemas; end;
      otDomainDef : begin lCreate:=FEngine.CreateDomainSQL(TDDDomainDef(lObject)); lCreatePhase:=mpCreateDomains; end;
      otUserTypeDef : begin lCreate:=FEngine.CreateUserTypeSQL(TDDUserTypeDef(lObject)); lCreatePhase:=mpCreateUserTypes; end;
      otSequenceDef : begin lCreate:=FEngine.CreateSequenceSQL(TDDSequenceDef(lObject)); lCreatePhase:=mpCreateSequences; end;
      otRoleDef : begin lCreate:=FEngine.CreateRoleSQL(TDDRoleDef(lObject)); lCreatePhase:=mpCreateRoles; end;
    else
      Exit;
    end;
    if Emit(lCreatePhase,lCreate,aDiff,'CREATE '+DDObjectTypeName(aDiff.ObjectType)) then
      EmitObjectComment(aDiff,lObject);
    end
  else
    begin
    if dmoKeepObjects in FOptions then
      begin
      Skip(aDiff,srNotAllowed,DiffDescription(aDiff)+': '+SKeepObjects);
      Exit;
      end;
    lObject:=aDiff.TargetObject;
    case aDiff.ObjectType of
      otSchemaDef : begin lDrop:=FEngine.DropSchemaSQL(TDDSchemaDef(lObject)); lDropPhase:=mpDropSchemas; end;
      otDomainDef : begin lDrop:=FEngine.DropDomainSQL(TDDDomainDef(lObject)); lDropPhase:=mpDropDomains; end;
      otUserTypeDef : begin lDrop:=FEngine.DropUserTypeSQL(TDDUserTypeDef(lObject)); lDropPhase:=mpDropUserTypes; end;
      otSequenceDef : begin lDrop:=FEngine.DropSequenceSQL(TDDSequenceDef(lObject)); lDropPhase:=mpDropSequences; end;
      otRoleDef : begin lDrop:=FEngine.DropRoleSQL(TDDRoleDef(lObject)); lDropPhase:=mpDropRoles; end;
    else
      Exit;
    end;
    Emit(lDropPhase,lDrop,aDiff,'DROP '+DDObjectTypeName(aDiff.ObjectType));
    end;
end;


procedure TDDMigrationGenerator.ResolveTables;

var
  lIndex, lAction: Integer;
  lState: TDDTableState;
  lItem: TDDTableAction;
  lRebuild: TStringList;
  lRebuilt: Boolean;
  lStatement: String;

begin
  lRebuild:=TStringList.Create;
  try
    for lIndex:=0 to FTables.Count-1 do
      begin
      lState:=TDDTableState(FTables[lIndex]);
      lRebuilt:=False;
      if lState.NeedsRebuild and (lState.BlockReason='') and CanRebuild
         and Assigned(lState.Current) and Assigned(lState.Desired) then
        begin
        lRebuild.Clear;
        lRebuilt:=RebuildTable(lState.Current,lState.Desired,lRebuild);
        if lRebuilt then
          begin
          for lStatement in lRebuild do
            if Trim(lStatement)<>'' then
              FPhases[mpAlterColumns].Add(TrimRight(lStatement));
          FAlteredTables.Add(lState.Current.TableName);
          end;
        end;
      if lRebuilt then
        Continue;
      for lAction:=0 to lState.Actions.Count-1 do
        begin
        lItem:=TDDTableAction(lState.Actions[lAction]);
        if lItem.NeedsRebuild then
          begin
          if lState.BlockReason<>'' then
            Skip(lItem.Diff,srNotSupported,DiffDescription(lItem.Diff)+': '+Format(SRebuildBlocked,[lItem.What,lState.BlockReason]))
          else if CanRebuild then
            Skip(lItem.Diff,srNotSupported,DiffDescription(lItem.Diff)+': '+Format(SRebuildFailed,[lItem.What]))
          else
            Skip(lItem.Diff,srNotSupported,DiffDescription(lItem.Diff)+': '+Format(SNeedsRebuild,[lItem.What]));
          end
        else
          begin
          FPhases[lItem.Phase].Add(lItem.SQL);
          if lItem.Structural and Assigned(lState.Current) then
            if FAlteredTables.IndexOf(lState.Current.TableName)<0 then
              FAlteredTables.Add(lState.Current.TableName);
          end;
        end;
      end;
  finally
    lRebuild.Free;
  end;
end;


function TDDMigrationGenerator.FindCounterpart(aDD: TFPDataDictionary; aObject: TPersistent): TPersistent;

begin
  Result:=nil;
  if aDD=nil then
    Exit;
  if aObject is TDDViewDef then
    Result:=aDD.Views.FindView(QualifiedKey(TDDViewDef(aObject).SchemaName,TDDViewDef(aObject).ViewName))
  else if aObject is TDDProcedureDef then
    Result:=aDD.Procedures.FindProcedure(QualifiedKey(TDDProcedureDef(aObject).SchemaName,TDDProcedureDef(aObject).ProcedureName))
  else if aObject is TDDTriggerDef then
    Result:=aDD.Triggers.FindTrigger(TDDTriggerDef(aObject).TriggerName,TDDTriggerDef(aObject).TableName)
  else if aObject is TDDExceptionDef then
    Result:=aDD.Exceptions.FindException(TDDExceptionDef(aObject).ExceptionName);
end;


procedure TDDMigrationGenerator.SortViewList(aList: TFPList; aReverse: Boolean);

var
  lBuilder: TDDScriptBuilder;
  lSorted: TFPList;
  lDD: TFPDataDictionary;
  lIndex: Integer;

begin
  if aList.Count<2 then
    Exit;
  lDD:=DictionaryOf(TPersistent(aList[0]));
  if lDD=nil then
    begin
    OrderByReferences(aList,aReverse);
    Exit;
    end;
  lBuilder:=TDDScriptBuilder.Create(nil);
  lSorted:=TFPList.Create;
  try
    lBuilder.Dictionary:=lDD;
    lBuilder.SortViews(lSorted);
    for lIndex:=lSorted.Count-1 downto 0 do
      if aList.IndexOf(lSorted[lIndex])<0 then
        lSorted.Delete(lIndex);
    for lIndex:=0 to aList.Count-1 do
      if lSorted.IndexOf(aList[lIndex])<0 then
        lSorted.Add(aList[lIndex]);
    aList.Clear;
    if aReverse then
      for lIndex:=lSorted.Count-1 downto 0 do
        aList.Add(lSorted[lIndex])
    else
      for lIndex:=0 to lSorted.Count-1 do
        aList.Add(lSorted[lIndex]);
  finally
    lSorted.Free;
    lBuilder.Free;
  end;
end;


procedure TDDMigrationGenerator.ResolveRoutines;

var
  lCandidates, lList: TFPList;
  lIndex, lDropped: Integer;
  lObject, lDesired: TPersistent;
  lAdded, lReferences: Boolean;
  lRecreated: TFPList;

  procedure AddDrop(aCurrent: TPersistent);

  begin
    if FDropRoutines.IndexOf(aCurrent)>=0 then
      Exit;
    FDropRoutines.Add(aCurrent);
    lAdded:=True;
    lDesired:=FindCounterpart(FActiveSourceDD,aCurrent);
    if Assigned(lDesired) then
      begin
      FReplaceRoutines.Remove(lDesired);
      if FCreateRoutines.IndexOf(lDesired)<0 then
        FCreateRoutines.Add(lDesired);
      if lRecreated.IndexOf(lDesired)<0 then
        lRecreated.Add(lDesired);
      end;
  end;

  procedure EmitList(aClass: TClass; aPhase: TDDMigrationPhase; aDrop, aReverse: Boolean; aSource: TFPList);

  var
    lItem: Integer;
    lSQL: String;

  begin
    lList.Clear;
    for lItem:=0 to aSource.Count-1 do
      if TObject(aSource[lItem]).InheritsFrom(aClass) then
        lList.Add(aSource[lItem]);
    if aClass=TDDViewDef then
      SortViewList(lList,aReverse)
    else
      OrderByReferences(lList,aReverse);
    for lItem:=0 to lList.Count-1 do
      begin
      lObject:=TPersistent(lList[lItem]);
      if aDrop then
        begin
        if lObject is TDDViewDef then lSQL:=FEngine.DropViewSQL(TDDViewDef(lObject))
        else if lObject is TDDProcedureDef then lSQL:=FEngine.DropProcedureSQL(TDDProcedureDef(lObject))
        else if lObject is TDDTriggerDef then lSQL:=FEngine.DropTriggerSQL(TDDTriggerDef(lObject))
        else lSQL:=FEngine.DropExceptionSQL(TDDExceptionDef(lObject));
        Emit(aPhase,lSQL,RoutineDiff(lObject),'DROP '+DDObjectTypeName(RoutineDiff(lObject).ObjectType));
        end
      else
        begin
        if lObject is TDDViewDef then lSQL:=FEngine.CreateViewSQL(TDDViewDef(lObject))
        else if lObject is TDDProcedureDef then lSQL:=FEngine.CreateProcedureSQL(TDDProcedureDef(lObject))
        else if lObject is TDDTriggerDef then lSQL:=FEngine.CreateTriggerSQL(TDDTriggerDef(lObject))
        else lSQL:=FEngine.CreateExceptionSQL(TDDExceptionDef(lObject));
        if FReplaceRoutines.IndexOf(lObject)>=0 then
          lSQL:=ReplaceSQL(lSQL);
        if Emit(aPhase,lSQL,RoutineDiff(lObject),'CREATE '+DDObjectTypeName(RoutineDiff(lObject).ObjectType)) then
          begin
          if FReplaceRoutines.IndexOf(lObject)<0 then
            EmitObjectComment(RoutineDiff(lObject),lObject)
          else if RoutineDiff(lObject).IsChanged('Comment') then
            EmitObjectComment(RoutineDiff(lObject),lObject,True);
          if lRecreated.IndexOf(lObject)>=0 then
            EmitGrantsFor(lObject);
          end;
        end;
      end;
  end;

begin
  lCandidates:=TFPList.Create;
  lList:=TFPList.Create;
  lRecreated:=TFPList.Create;
  try
    for lIndex:=0 to FDropRoutines.Count-1 do
      begin
      lDesired:=FindCounterpart(FActiveSourceDD,TPersistent(FDropRoutines[lIndex]));
      if Assigned(lDesired) and (lRecreated.IndexOf(lDesired)<0) then
        lRecreated.Add(lDesired);
      end;
    if Assigned(FActiveTargetDD) then
      begin
      for lIndex:=0 to FActiveTargetDD.Views.Count-1 do
        lCandidates.Add(FActiveTargetDD.Views[lIndex]);
      for lIndex:=0 to FActiveTargetDD.Procedures.Count-1 do
        lCandidates.Add(FActiveTargetDD.Procedures[lIndex]);
      for lIndex:=0 to FActiveTargetDD.Triggers.Count-1 do
        lCandidates.Add(FActiveTargetDD.Triggers[lIndex]);
      for lIndex:=0 to lCandidates.Count-1 do
        begin
        lObject:=TPersistent(lCandidates[lIndex]);
        for lDropped:=0 to FAlteredTables.Count-1 do
          if (lObject is TDDViewDef) and DDSourceRefersTo(RoutineText(lObject),FAlteredTables[lDropped]) then
            AddDrop(lObject);
        end;
      repeat
        lAdded:=False;
        for lIndex:=0 to lCandidates.Count-1 do
          begin
          lObject:=TPersistent(lCandidates[lIndex]);
          if FDropRoutines.IndexOf(lObject)>=0 then
            Continue;
          lReferences:=False;
          for lDropped:=0 to FDropRoutines.Count-1 do
            if DDSourceRefersTo(RoutineText(lObject),RoutineName(TPersistent(FDropRoutines[lDropped]))) then
              lReferences:=True;
          if lReferences then
            AddDrop(lObject);
          end;
      until not lAdded;
      end;
    EmitList(TDDTriggerDef,mpDropTriggers,True,True,FDropRoutines);
    EmitList(TDDViewDef,mpDropViews,True,True,FDropRoutines);
    EmitList(TDDProcedureDef,mpDropProcedures,True,True,FDropRoutines);
    EmitList(TDDExceptionDef,mpDropExceptions,True,True,FDropRoutines);
    for lIndex:=0 to FReplaceRoutines.Count-1 do
      if FCreateRoutines.IndexOf(FReplaceRoutines[lIndex])<0 then
        FCreateRoutines.Add(FReplaceRoutines[lIndex]);
    EmitList(TDDExceptionDef,mpCreateExceptions,False,False,FCreateRoutines);
    EmitList(TDDViewDef,mpCreateViews,False,False,FCreateRoutines);
    EmitList(TDDProcedureDef,mpCreateProcedures,False,False,FCreateRoutines);
    EmitList(TDDTriggerDef,mpCreateTriggers,False,False,FCreateRoutines);
  finally
    lRecreated.Free;
    lList.Free;
    lCandidates.Free;
  end;
end;


procedure TDDMigrationGenerator.ResolveDropTables;

  function DropTable(aIndex: Integer): TDDTableDef;

  begin
    Result:=TDDTableDef(TDDDifference(FDropTables[aIndex]).TargetObject);
  end;

var
  lDone: array of Boolean;
  lIndex, lOther, lKey: Integer;
  lTable, lOtherTable: TDDTableDef;
  lReferenced, lProgress: Boolean;

begin
  lDone:=nil;
  SetLength(lDone,FDropTables.Count);
  repeat
    lProgress:=False;
    for lIndex:=0 to FDropTables.Count-1 do
      if not lDone[lIndex] then
        begin
        lTable:=DropTable(lIndex);
        lReferenced:=False;
        for lOther:=0 to FDropTables.Count-1 do
          if (lOther<>lIndex) and not lDone[lOther] then
            begin
            lOtherTable:=DropTable(lOther);
            for lKey:=0 to lOtherTable.ForeignKeys.Count-1 do
              if SameText(lOtherTable.ForeignKeys[lKey].ReferencesTable,lTable.TableName) then
                lReferenced:=True;
            end;
        if not lReferenced then
          begin
          Emit(mpDropTables,FEngine.DropTableSQL(lTable),TDDDifference(FDropTables[lIndex]),'DROP TABLE');
          lDone[lIndex]:=True;
          lProgress:=True;
          end;
        end;
  until not lProgress;
  for lIndex:=0 to FDropTables.Count-1 do
    if not lDone[lIndex] then
      begin
      lTable:=DropTable(lIndex);
      for lKey:=0 to lTable.ForeignKeys.Count-1 do
        begin
        FEngine.TableDef:=lTable;
        Emit(mpDropForeignKeys,FEngine.DropForeignKeySQL(lTable.ForeignKeys[lKey]),TDDDifference(FDropTables[lIndex]),
             'dropping foreign key '+lTable.ForeignKeys[lKey].KeyName);
        end;
      Emit(mpDropTables,FEngine.DropTableSQL(lTable),TDDDifference(FDropTables[lIndex]),'DROP TABLE');
      end;
end;


procedure TDDMigrationGenerator.Generate(aDiffs: TDDDifferenceList; aSQL: TStrings);

var
  lIndex: Integer;
  lDiff: TDDDifference;
  lPhase: TDDMigrationPhase;
  lStatement: String;

begin
  ClearState;
  FCurrentDiffs:=aDiffs;
  ResolveDictionaries(aDiffs);
  for lIndex:=0 to aDiffs.Count-1 do
    begin
    lDiff:=aDiffs[lIndex];
    case lDiff.ObjectType of
      otTable : ProcessTable(lDiff);
      otField : ProcessField(lDiff);
      otIndexDef : ProcessIndex(lDiff);
      otForeignKeyDef : ProcessForeignKey(lDiff);
      otCheckConstraintDef, otUniqueConstraintDef : ProcessConstraint(lDiff);
      otViewDef, otProcedureDef, otTriggerDef : ProcessRoutine(lDiff);
      otGrantDef : ProcessGrant(lDiff);
    else
      ProcessObject(lDiff);
    end;
    end;
  ResolveTables;
  ResolveRoutines;
  ResolveDropTables;
  for lPhase in TDDMigrationPhase do
    for lStatement in FPhases[lPhase] do
      aSQL.AddObject(lStatement,TObject(PtrInt(Ord(lPhase))));
end;


procedure TDDMigrationGenerator.GenerateFromDictionaries(aDesired, aCurrent: TFPDataDictionary; aSQL: TStrings);

var
  lOldSource, lOldTarget: TFPDataDictionary;

begin
  if FDiffer=nil then
    begin
    FDiffer:=TDDDiffer.Create;
    FDiffer.IgnoreClientProperties;
    end;
  lOldSource:=FSourceDD;
  lOldTarget:=FTargetDD;
  try
    FDiffer.CompareDictionaries(aDesired,aCurrent);
    FSourceDD:=aDesired;
    FTargetDD:=aCurrent;
    Generate(FDiffer.Differences,aSQL);
  finally
    FSourceDD:=lOldSource;
    FTargetDD:=lOldTarget;
  end;
end;

end.
