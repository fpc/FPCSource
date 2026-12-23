{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2007 by Michael Van Canneyt, member of the
    Free Pascal development team

    Data Dictionary Implementation.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpdatadict;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}
{$INTERFACES CORBA}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils,Fcl.IniCollection, System.IniFiles, System.Contnrs, Data.Db, Data.Sql.Types;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils,inicol, inifiles, contnrs, db, sqltypes;
{$ENDIF FPC_DOTTEDUNITS}

Type
  // Supported objects in this data dictionary
  TObjectType = (otUnknown,otDictionary,
                 otTables,otTable,
                 otFields,otField,
                 otConnection,otTableData,
                 otIndexDefs,otIndexDef,
                 otSequenceDefs,otSequenceDef,
                 otForeignKeyDefs,otForeignKeyDef,
                 otDomainDefs,otDomainDef,
                 otCheckConstraintDefs,otCheckConstraintDef,
                 otUniqueConstraintDefs,otUniqueConstraintDef,
                 otSchemaDefs,otSchemaDef,
                 otViewDefs,otViewDef,
                 otProcedureDefs,otProcedureDef,
                 otProcedureParamDefs,otProcedureParamDef,
                 otTriggerDefs,otTriggerDef,
                 otExceptionDefs,otExceptionDef,
                 otRoleDefs,otRoleDef,
                 otGrantDefs,otGrantDef,
                 otUserTypeDefs,otUserTypeDef);

  // How a field gets its value automatically
  TDDIdentityKind = (ikNone, ikByDefault, ikAlways, ikSequenceTrigger);
  // Referential action of a foreign key
  TDDForeignKeyAction = (faNone, faNoAction, faRestrict, faCascade, faSetNull, faSetDefault);
  // Deferrability of a constraint
  TDDDeferrable = (dfNotDeferrable, dfInitiallyImmediate, dfInitiallyDeferred);
  // Temporary table kind
  TDDTemporaryKind = (tmpNone, tmpGlobalDeleteRows, tmpGlobalPreserveRows, tmpLocalDeleteRows, tmpLocalPreserveRows);
  // Moment a trigger fires
  TDDTriggerTiming = (trBefore, trAfter, trInsteadOf);
  // Events a trigger fires on
  TDDTriggerEvent = (teInsert, teUpdate, teDelete, teTruncate, teConnect, teDisconnect,
                     teTransactionStart, teTransactionCommit, teTransactionRollback, teDDL);
  TDDTriggerEvents = Set of TDDTriggerEvent;
  // Stored procedure or function
  TDDProcedureKind = (pkProcedure, pkFunction);
  // Direction of a procedure parameter
  TDDParamDirection = (pdIn, pdOut, pdInOut, pdResult);
  // Kind of user-defined type
  TDDUserTypeKind = (utEnum, utComposite, utAlias);
  // WITH CHECK OPTION of a view
  TDDViewCheckOption = (vcNone, vcLocal, vcCascaded);
  // Privileges of a grant
  TDDGrantPrivilege = (gpSelect, gpInsert, gpUpdate, gpDelete, gpReferences, gpExecute,
                       gpUsage, gpTrigger, gpTruncate, gpCreate, gpAlter, gpDrop);
  TDDGrantPrivileges = Set of TDDGrantPrivilege;
  // SQL SECURITY of a routine: rights it runs with
  TDDSQLSecurity = (sqsDefault, sqsDefiner, sqsInvoker);
  // SQL data access characteristic of a routine
  TDDDataAccess = (dacDefault, dacContainsSQL, dacNoSQL, dacReadsSQLData, dacModifiesSQLData);
  // Volatility of a function: whether its result can change for the same arguments
  TDDVolatility = (volDefault, volImmutable, volStable, volVolatile);

  TDDProgressEvent = Procedure(Sender : TObject; Const Msg : String) of Object;

  TFPDDFieldList = Class;
  TFPDDIndexList = Class;
  TDDTableDef = Class;
  TDDTableDefs = Class;
  TDDFieldDefs = Class;
  TDDDomainDef = Class;
  TDDTriggerDef = Class;
  TDDProcedureDef = Class;
  TFPDataDictionary = Class;

  { TDDObjectDef }

  TDDObjectDef = Class(TIniCollectionItem)
  protected
    function GetObjectName: String; virtual; abstract;
    procedure SetObjectName(const AValue: String); virtual; abstract;
    function GetSectionName: String; override;
    procedure SetSectionName(const Value: String); override;
    function GetDisplayName: string; override;
  Public
    // Object type of this kind of definition
    Class Function DDObjectType : TObjectType; virtual;
    // Copy all published properties from a definition of the same class
    Procedure Assign(Source : TPersistent); override;
    // Write all published properties to the ini section
    Procedure SaveToIni(Ini: TCustomInifile; ASection : String); override;
    // Read all published properties from the ini section
    Procedure LoadFromIni(Ini: TCustomInifile; ASection : String); override;
    // Name of the object, mapped to the name property of the descendant
    Property ObjectName : String Read GetObjectName Write SetObjectName;
  end;
  TDDObjectDefClass = Class of TDDObjectDef;

  { TDDObjectDefs }

  TDDObjectDefs = Class(TIniCollection)
  private
    FDataDictionary: TFPDataDictionary;
    FKindName : String;
  protected
    Function AddObject(const AName : String; AllowDuplicate : Boolean = False) : TDDObjectDef;
  Public
    Constructor Create(AItemClass : TDDObjectDefClass; const AKindName : String);
    // Set the prefix for the section names of the items
    Procedure SetSectionPrefix(const APrefix : String);
    // Index of the object with the given name, case insensitive, -1 if not found
    Function IndexOfObject(const AName : String) : Integer;
    // Object with the given name, Nil if not found
    Function FindObject(const AName : String) : TDDObjectDef;
    // Object with the given name, raises EDataDict if not found
    Function ObjectByName(const AName : String) : TDDObjectDef;
    // Dictionary this collection belongs to, may be Nil
    Property DataDictionary : TFPDataDictionary Read FDataDictionary;
    // Human-readable name of the kind of objects in the collection
    Property KindName : String Read FKindName;
  end;

  { TDDFieldDef }

  TDDFieldDef = Class(TIniCollectionItem)
  private
    FAlignMent: TAlignMent;
    FCharacterSet: String;
    FCollation: String;
    FComment: String;
    FComputedExpression: String;
    FComputedStored: Boolean;
    FConstraint: string;
    FConstraintErrorMessage: string;
    FCustomConstraint: string;
    FDBTypeName: String;
    FDefault: String;
    FDefaultExpression: string;
    FDisplayLabel: string;
    FDisplayWidth: Longint;
    FDomain: TDDDomainDef;
    FDomainName: string;
    FFieldName: string;
    FFieldType: TFieldType;
    FHint: String;
    FIdentityIncrement: Int64;
    FIdentityKind: TDDIdentityKind;
    FIdentityStart: Int64;
    FPrecision: Integer;
    FProviderFlags: TProviderFlags;
    FReadOnly: Boolean;
    FRequired: Boolean;
    FSequenceName: String;
    FSize: Integer;
    FVisible: Boolean;
    function GetDomainName: string;
    Function IsSizeStored : Boolean;
    Function IsPrecisionStored : Boolean;
    procedure SetDomain(const AValue: TDDDomainDef);
    procedure SetDomainName(const AValue: string);
  protected
    function GetSectionName: String; override;
    procedure SetSectionName(const Value: String); override;
    function GetDisplayName: string; override;
  Public
    Constructor Create(ACollection : TCollection); override;
    Function FieldDefs : TDDFieldDefs;
    Function DataDictionary : TFPDataDictionary;
    // Will return True if the field or the domain it is based on is required
    Function FieldIsRequired : Boolean;
    Procedure ResolveDomain(ErrorOnFail : Boolean);
    Procedure ImportFromField(F: TField; Existing : Boolean = True);
    Procedure ApplyToField(F : TField);
    Procedure Assign(Source : TPersistent);  override;
    Procedure SaveToIni(Ini: TCustomInifile; ASection : String); override;
    Procedure LoadFromIni(Ini: TCustomInifile; ASection : String); override;
    Property Domain : TDDDomainDef Read FDomain Write SetDomain;
  Published
    property FieldType : TFieldType Read FFieldType Write FFieldType;
    property AlignMent : TAlignMent Read FAlignMent write FAlignment default taLeftJustify;
    property CustomConstraint: string read FCustomConstraint write FCustomConstraint;
    property ConstraintErrorMessage: string read FConstraintErrorMessage write FConstraintErrorMessage;
    Property DBDefault : String Read FDefault Write FDEfault;
    property DefaultExpression: string read FDefaultExpression write FDefaultExpression;
    property DisplayLabel : string read FDisplayLabel write FDisplayLabel;
    property DisplayWidth: Longint read FDisplayWidth write FDisplayWidth;
    property FieldName: string read FFieldName write FFieldName;
    property DomainName: string read GetDomainName write SetDomainName;
    property Constraint: string read FConstraint write FConstraint;
    property ReadOnly: Boolean read FReadOnly write FReadOnly;
    property Required: Boolean read FRequired write FRequired;
    property Visible: Boolean read FVisible write FVisible default True;
    Property Size : Integer Read FSize Write FSize Stored IsSizeStored;
    Property Precision : Integer Read FPrecision Write FPrecision Stored IsPrecisionStored;
    Property Hint : String Read FHint Write FHint;
    Property ProviderFlags : TProviderFlags Read FProviderFlags Write FProviderFlags;
    // Native type declaration as extracted from the database
    Property DBTypeName : String Read FDBTypeName Write FDBTypeName;
    // Identity (auto-increment) kind
    Property IdentityKind : TDDIdentityKind Read FIdentityKind Write FIdentityKind default ikNone;
    // Start value of the identity
    Property IdentityStart : Int64 Read FIdentityStart Write FIdentityStart;
    // Increment of the identity
    Property IdentityIncrement : Int64 Read FIdentityIncrement Write FIdentityIncrement;
    // Sequence feeding the field, for ikSequenceTrigger and serial columns
    Property SequenceName : String Read FSequenceName Write FSequenceName;
    // Expression of a computed (generated) field
    Property ComputedExpression : String Read FComputedExpression Write FComputedExpression;
    // True if the computed value is stored
    Property ComputedStored : Boolean Read FComputedStored Write FComputedStored;
    // Collation of the field
    Property Collation : String Read FCollation Write FCollation;
    // Character set of the field
    Property CharacterSet : String Read FCharacterSet Write FCharacterSet;
    // Database comment of the field
    Property Comment : String Read FComment Write FComment;
  end;
  TDDFieldDefClass = Class of TDDFieldDef;

  { TDDTableCollection }
  TDDTableCollection = Class(TIniCollection)
  private
    FTableDef : TDDTableDef;
    FTableName: String;
    function GetTableName: String;
  Protected
    Procedure SetTableDef(ATableDef : TDDTableDef);
    procedure SetTableName(const AValue: String); virtual;
  Public
    Function DataDictionary : TFPDataDictionary;
    Property TableDef : TDDTableDef Read FTableDef;
    Property TableName : String Read GetTableName Write SetTableName;
  end;

  { TDDFieldDefs }

  TDDFieldDefs = Class(TDDTableCollection)
  private
    function GetField(Index : Integer): TDDFieldDef;
    procedure SetField(Index : Integer; const AValue: TDDFieldDef);
  Protected
    procedure SetTableName(const AValue: String); override;
  Public
    Constructor Create(ATableDef : TDDTableDef);
    Constructor Create(const ATableName : string);
    Class Function FieldDefClass : TDDFieldDefClass; virtual;
    Property TableDef : TDDTableDef Read FTableDef;
    Property TableName : String Read GetTableName Write SetTableName;
    Function AddField(AFieldName: String = '') : TDDFieldDef;
    Function IndexOfField(const AFieldName : String) : Integer;
    Function FindField(const AFieldName : String) : TDDFieldDef;
    Function FieldByName(const AFieldName : String) : TDDFieldDef;
    Procedure FillFieldList(Const AFieldNames: String; List : TFPDDFieldList);
    Property Fields[Index : Integer] : TDDFieldDef Read GetField Write SetField; default;
  end;

  { TDDIndexDef }
  TDDIndexDef = Class(TIniCollectionItem)
  private
    FCaseinsFields: string;
    FComment: String;
    FConstraintName: String;
    FDescFields: string;
    FExpression: string;
    FFields: string;
    FIncludedFields: String;
    FIndexMethod: String;
    FIndexName: String;
    FOptions: TIndexOptions;
    FSource: string;
    FWhereClause: String;
  protected
    function GetSectionName: String; override;
    procedure SetSectionName(const Value: String); override;
    procedure Assign(ASource : TPersistent); override;
  Public
    Procedure SaveToIni(Ini: TCustomInifile; ASection : String); override;
    Procedure LoadFromIni(Ini: TCustomInifile; ASection : String); override;
  Published
    Property IndexName : String Read FIndexName Write FIndexName;
    property Expression: string read FExpression write FExpression;
    property Fields: string read FFields write FFields;
    property CaseInsFields: string read FCaseinsFields write FCaseInsFields;
    property DescFields: string read FDescFields write FDescFields;
    property Options: TIndexOptions read FOptions write FOptions;
    property Source: string read FSource write FSource;
    // Condition of a partial index
    Property WhereClause : String Read FWhereClause Write FWhereClause;
    // Index method, e.g. btree, hash, gin
    Property IndexMethod : String Read FIndexMethod Write FIndexMethod;
    // Name of the constraint backed by this index
    Property ConstraintName : String Read FConstraintName Write FConstraintName;
    // Database comment of the index
    Property Comment : String Read FComment Write FComment;
    // Semicolon-separated non-key columns stored in the index (INCLUDE)
    Property IncludedFields : String Read FIncludedFields Write FIncludedFields;
  end;

  { TDDIndexDefs }
  TDDIndexDefs = Class(TDDTableCollection)
  private
    function GetIndex(Index : Integer): TDDIndexDef;
    procedure SetIndex(Index : Integer; const AValue: TDDIndexDef);
  Protected
    procedure SetTableName(const AValue: String); override;
  Public
    Constructor Create(ATableDef : TDDTableDef);
    Constructor Create(const ATableName : String);
    Function AddDDIndexDef(AName : String) : TDDIndexDef;
    function AddIndex (const AName: String) : TDDIndexDef;
    function IndexByName(const AIndexName: String): TDDIndexDef;
    function FindIndex(const AIndexName: String): TDDIndexDef;
    function IndexOfIndex(const AIndexName: String): Integer;
    Property Indexes[Index : Integer] : TDDIndexDef Read GetIndex Write SetIndex; default;
  end;

  { TDDForeignKeyDef }

  TDDForeignKeyDef = Class(TIniCollectionItem)
  private
    FComment: String;
    FDeferrable: TDDDeferrable;
    FKeyFields: String;
    FKeyName: String;
    FMatchType: String;
    FOnDelete: TDDForeignKeyAction;
    FOnUpdate: TDDForeignKeyAction;
    FReferencedFields: String;
    FTableName: String;
    procedure SetKeyName(const AValue: String);
  protected
    function GetSectionName: String; override;
    procedure SetSectionName(const Value: String); override;
    procedure Assign(ASource : TPersistent); override;
  Public
    Procedure SaveToIni(Ini: TCustomInifile; ASection : String); override;
    Procedure LoadFromIni(Ini: TCustomInifile; ASection : String); override;
  Published
    Property KeyName : String Read FKeyName Write SetKeyName;
    Property ReferencesTable : String Read FTableName Write FTableName;
    Property KeyFields : String Read FKeyFields Write FKeyFields;
    Property ReferencedFields : String Read FReferencedFields Write FReferencedFields;
    // ON DELETE action
    Property OnDelete : TDDForeignKeyAction Read FOnDelete Write FOnDelete default faNone;
    // ON UPDATE action
    Property OnUpdate : TDDForeignKeyAction Read FOnUpdate Write FOnUpdate default faNone;
    // Deferrability of the constraint
    Property Deferrable : TDDDeferrable Read FDeferrable Write FDeferrable default dfNotDeferrable;
    // MATCH type: FULL, PARTIAL or SIMPLE
    Property MatchType : String Read FMatchType Write FMatchType;
    // Database comment of the constraint
    Property Comment : String Read FComment Write FComment;
  end;

  { TDDForeignKeyDefs }

  TDDForeignKeyDefs = Class(TDDTableCollection)
  private
    function GetKey(AIndex : Integer): TDDForeignKeyDef;
    procedure SetKey(AIndex : Integer; const AValue: TDDForeignKeyDef);
  Protected
    procedure SetTableName(const AValue: String); override;
  Public
    Constructor Create(ATableDef : TDDTableDef);
    Constructor Create(const ATableName : String);
    Function AddForeignKeyDef(const AName : String) : TDDForeignKeyDef;
    // Add a foreign key; raises EDataDict if the name exists
    Function AddForeignKey(const AName : String) : TDDForeignKeyDef;
    // Index of the foreign key with the given name, -1 if not found
    Function IndexOfForeignKey(const AName : String) : Integer;
    // Foreign key with the given name, Nil if not found
    Function FindForeignKey(const AName : String) : TDDForeignKeyDef;
    // Foreign key with the given name, raises EDataDict if not found
    Function ForeignKeyByName(const AName : String) : TDDForeignKeyDef;
    Property Indexes[AIndex : Integer] : TDDForeignKeyDef Read GetKey Write SetKey; default;
  end;

  { TDDCheckConstraintDef }

  TDDCheckConstraintDef = Class(TDDObjectDef)
  private
    FComment: String;
    FConstraintName: String;
    FExpression: String;
  protected
    function GetObjectName: String; override;
    procedure SetObjectName(const AValue: String); override;
  Public
    Class Function DDObjectType : TObjectType; override;
  Published
    // Name of the constraint
    Property ConstraintName : String Read FConstraintName Write FConstraintName;
    // Check expression, without CHECK keyword
    Property Expression : String Read FExpression Write FExpression;
    // Database comment of the constraint
    Property Comment : String Read FComment Write FComment;
  end;

  { TDDCheckConstraintDefs }

  TDDCheckConstraintDefs = Class(TDDTableCollection)
  private
    function GetCheck(AIndex : Integer): TDDCheckConstraintDef;
    procedure SetCheck(AIndex : Integer; const AValue: TDDCheckConstraintDef);
  Protected
    procedure SetTableName(const AValue: String); override;
  Public
    Constructor Create(ATableDef : TDDTableDef);
    // Add a check constraint; generates a name if AName is empty, raises EDataDict on duplicates
    Function AddCheckConstraint(const AName : String) : TDDCheckConstraintDef;
    // Index of the check constraint with the given name, -1 if not found
    Function IndexOfCheckConstraint(const AName : String) : Integer;
    // Check constraint with the given name, Nil if not found
    Function FindCheckConstraint(const AName : String) : TDDCheckConstraintDef;
    // Check constraint with the given name, raises EDataDict if not found
    Function CheckConstraintByName(const AName : String) : TDDCheckConstraintDef;
    // Indexed access to the check constraints
    Property CheckConstraints[AIndex : Integer] : TDDCheckConstraintDef Read GetCheck Write SetCheck; default;
  end;

  { TDDUniqueConstraintDef }

  TDDUniqueConstraintDef = Class(TDDObjectDef)
  private
    FComment: String;
    FConstraintName: String;
    FFields: String;
  protected
    function GetObjectName: String; override;
    procedure SetObjectName(const AValue: String); override;
  Public
    Class Function DDObjectType : TObjectType; override;
  Published
    // Name of the constraint
    Property ConstraintName : String Read FConstraintName Write FConstraintName;
    // Semicolon-separated field names
    Property Fields : String Read FFields Write FFields;
    // Database comment of the constraint
    Property Comment : String Read FComment Write FComment;
  end;

  { TDDUniqueConstraintDefs }

  TDDUniqueConstraintDefs = Class(TDDTableCollection)
  private
    function GetUnique(AIndex : Integer): TDDUniqueConstraintDef;
    procedure SetUnique(AIndex : Integer; const AValue: TDDUniqueConstraintDef);
  Protected
    procedure SetTableName(const AValue: String); override;
  Public
    Constructor Create(ATableDef : TDDTableDef);
    // Add a unique constraint; generates a name if AName is empty, raises EDataDict on duplicates
    Function AddUniqueConstraint(const AName : String) : TDDUniqueConstraintDef;
    // Index of the unique constraint with the given name, -1 if not found
    Function IndexOfUniqueConstraint(const AName : String) : Integer;
    // Unique constraint with the given name, Nil if not found
    Function FindUniqueConstraint(const AName : String) : TDDUniqueConstraintDef;
    // Unique constraint with the given name, raises EDataDict if not found
    Function UniqueConstraintByName(const AName : String) : TDDUniqueConstraintDef;
    // Indexed access to the unique constraints
    Property UniqueConstraints[AIndex : Integer] : TDDUniqueConstraintDef Read GetUnique Write SetUnique; default;
  end;

  { TFPDDTriggerList }

  TFPDDTriggerList = Class(TObjectList)
  private
    function GetTriggerDef(AIndex : Integer): TDDTriggerDef;
  Public
    Constructor Create;
    // Indexed access to the triggers; the list does not own them
    Property TriggerDefs[AIndex : Integer] : TDDTriggerDef Read GetTriggerDef; default;
  end;

  { TDDTableDef }

  TDDTableDef = Class(TIniCollectionItem)
  private
    FCheckConstraints: TDDCheckConstraintDefs;
    FComment: String;
    FFieldDefs: TDDFieldDefs;
    FIndexDefs: TDDIndexDefs;
    FKeyDefs: TDDForeignKeyDefs;
    FPrimaryKeyName: String;
    FSchemaName: String;
    FTableName: String;
    FTemporary: TDDTemporaryKind;
    FTriggers: TFPDDTriggerList;
    FUniqueConstraints: TDDUniqueConstraintDefs;
    function GetOnProgress: TDDProgressEvent;
    function GetPrimaryKeyName: String;
    function GetPrimaryIndexDef : TDDIndexDef;
    function GetTriggers: TFPDDTriggerList;
    procedure SetTableName(const AValue: String);
  protected
    function GetSectionName: String; override;
    procedure SetSectionName(const Value: String); override;
  Public
    Constructor Create(ACollection : TCollection); override;
    Destructor Destroy; override;
    // Copy properties and all table-level collections from another table definition
    Procedure Assign(Source : TPersistent); override;
    Function DataDictionary : TFPDataDictionary;
    Function TableDefs : TDDTableDefs;
    Function ImportFromDataset(Dataset : TDataSet; DoClear : Boolean = False; UpdateExisting : Boolean = True) : Integer;
    Procedure ApplyToDataset(Dataset : TDataset);
    Function AddField(const AFieldName : String = '') : TDDFieldDef;
    Procedure SaveToIni(Ini: TCustomInifile; ASection : String); override;
    Procedure LoadFromIni(Ini: TCustomInifile; ASection : String); override;
    procedure PrimaryIndexToFields;
    procedure FieldsToPrimaryIndex;
    Property Fields : TDDFieldDefs Read FFieldDefs;
    Property Indexes : TDDIndexDefs Read FIndexDefs;
    Property ForeignKeys : TDDForeignKeyDefs Read FKeyDefs;
    // Check constraints of the table
    Property CheckConstraints : TDDCheckConstraintDefs Read FCheckConstraints;
    // Unique constraints of the table
    Property UniqueConstraints : TDDUniqueConstraintDefs Read FUniqueConstraints;
    // Triggers of this table, taken from the dictionary's trigger collection
    Property Triggers : TFPDDTriggerList Read GetTriggers;
    Property OnProgress : TDDProgressEvent Read GetOnProgress;
    Property PrimaryIndexDef : TDDIndexDef read GetPrimaryIndexDef;
  Published
    Property TableName : String Read FTableName Write SetTableName;
    Property PrimaryKeyConstraintName : String Read GetPrimaryKeyName Write FPrimaryKeyName;
    // Schema the table belongs to
    Property SchemaName : String Read FSchemaName Write FSchemaName;
    // Database comment of the table
    Property Comment : String Read FComment Write FComment;
    // Temporary table kind
    Property Temporary : TDDTemporaryKind Read FTemporary Write FTemporary default tmpNone;
  end;

  { TDDTableDefs }

  TDDTableDefs = Class(TIniCollection)
  private
    FDataDictionary: TFPDataDictionary;
    FOnProgress: TDDProgressEvent;
    function GetTable(Index : Integer): TDDTableDef;
    procedure SetTable(Index : Integer; const AValue: TDDTableDef);
  Public
    Property DataDictionary: TFPDataDictionary Read FDataDictionary;
    Function AddTable(aTableName : String = '') : TDDTableDef;
    Function IndexOfTable(const ATableName : String) : Integer;
    Function FindTable(const ATableName : String) : TDDTableDef;
    Function TableByName(const ATableName : String) : TDDTableDef;
    Property Tables[Index : Integer] : TDDTableDef Read GetTable Write SetTable; default;
    Property OnProgress : TDDProgressEvent Read FOnProgress Write FOnProgress;
  end;

  { TDDSequenceDef }

  TDDSequenceDef = Class(TIniCollectionItem)
  private
    FCacheSize: Int64;
    FComment: String;
    FCurrentValue: Int64;
    FCycle: Boolean;
    FDataType: TFieldType;
    FIncrement: Int64;
    FMaxValue: Int64;
    FMinValue: Int64;
    FOwnedByField: String;
    FOwnedByTable: String;
    FSchemaName: String;
    FSequenceName: String;
    FStartValue: Int64;
    procedure SetSequenceName(const AValue: String);
  protected
    function GetSectionName: String; override;
    procedure SetSectionName(const Value: String); override;
    procedure Assign(ASource : TPersistent); override;
  Public
    Procedure SaveToIni(Ini: TCustomInifile; ASection : String); override;
    Procedure LoadFromIni(Ini: TCustomInifile; ASection : String); override;
  Published
    Property SequenceName : String Read FSequenceName Write SetSequenceName;
    Property StartValue : Int64 Read FStartValue Write FStartValue;
    Property Increment : Int64 Read FIncrement Write FIncrement;
    // Current value of the sequence at import, the value last handed out
    Property CurrentValue : Int64 Read FCurrentValue Write FCurrentValue;
    // Minimum value, 0 for the database default
    Property MinValue : Int64 Read FMinValue Write FMinValue;
    // Maximum value, 0 for the database default
    Property MaxValue : Int64 Read FMaxValue Write FMaxValue;
    // True if the sequence wraps around
    Property Cycle : Boolean Read FCycle Write FCycle;
    // Number of cached values, 0 for the database default
    Property CacheSize : Int64 Read FCacheSize Write FCacheSize;
    // Table owning the sequence (serial/identity columns)
    Property OwnedByTable : String Read FOwnedByTable Write FOwnedByTable;
    // Field owning the sequence (serial/identity columns)
    Property OwnedByField : String Read FOwnedByField Write FOwnedByField;
    // Schema the sequence belongs to
    Property SchemaName : String Read FSchemaName Write FSchemaName;
    // Database comment of the sequence
    Property Comment : String Read FComment Write FComment;
    // Portable integer type of the sequence values; ftUnknown for the database default (bigint)
    Property DataType : TFieldType Read FDataType Write FDataType default ftUnknown;
  end;

  { TDDSequenceDefs }

  TDDSequenceDefs = Class(TIniCollection)
  private
    FDataDictionary: TFPDataDictionary;
    FOnProgress: TDDProgressEvent;
    function GetSequence(Index : Integer): TDDSequenceDef;
    procedure SetSequence(Index : Integer; const AValue: TDDSequenceDef);
  Public
    Constructor Create;
    Function AddSequence(const ASequenceName : String = '') : TDDSequenceDef;
    Function IndexOfSequence(const ASequenceName : String) : Integer;
    Function FindSequence(const ASequenceName : String) : TDDSequenceDef;
    Function SequenceByName(const ASequenceName : String) : TDDSequenceDef;
    Property DataDictionary : TFPDataDictionary Read FDataDictionary;
    Property Sequences[Index : Integer] : TDDSequenceDef Read GetSequence Write SetSequence; default;
    Property OnProgress : TDDProgressEvent Read FOnProgress Write FOnProgress;
  end;

  { TDDDomainDef }

  TDDDomainDef = Class(TIniCollectionItem)
    procedure SetDomainName(const AValue: String);
  private
    FCharacterSet: String;
    FCheckConstraint: String;
    FCollation: String;
    FComment: String;
    FDBTypeName: String;
    FDefaultExpression: String;
    FDomainName: String;
    FFieldType: TFieldType;
    FPrecision: Integer;
    FRequired: Boolean;
    FSchemaName: String;
    FSize: Integer;
  protected
    function GetSectionName: String; override;
    procedure SetSectionName(const Value: String); override;
    procedure Assign(ASource : TPersistent); override;
  Public
    Procedure SaveToIni(Ini: TCustomInifile; ASection : String); override;
    Procedure LoadFromIni(Ini: TCustomInifile; ASection : String); override;
  Published
    Property DomainName : String Read FDomainName Write SetDomainName;
    Property FieldType : TFieldType Read FFieldType Write FFieldType;
    property Size : Integer Read FSize Write FSize;
    property Precision : Integer Read FPrecision Write FPrecision;
    Property Required : Boolean Read FRequired Write FRequired;
    Property CheckConstraint : String Read FCheckConstraint Write FCheckConstraint;
    // Default value expression, without DEFAULT keyword
    Property DefaultExpression : String Read FDefaultExpression Write FDefaultExpression;
    // Collation of the domain
    Property Collation : String Read FCollation Write FCollation;
    // Character set of the domain
    Property CharacterSet : String Read FCharacterSet Write FCharacterSet;
    // Native type declaration as extracted from the database
    Property DBTypeName : String Read FDBTypeName Write FDBTypeName;
    // Schema the domain belongs to
    Property SchemaName : String Read FSchemaName Write FSchemaName;
    // Database comment of the domain
    Property Comment : String Read FComment Write FComment;
  end;

  { TDDDomainDefs }

  TDDDomainDefs = Class(TIniCollection)
  private
    FDataDictionary: TFPDataDictionary;
    FOnProgress: TDDProgressEvent;
    function GetDomain(Index : Integer): TDDDomainDef;
    procedure SetDomain(Index : Integer; const AValue: TDDDomainDef);
  Public
    Constructor Create;
    Property DataDictionary : TFPDataDictionary Read FDataDictionary;
    Function AddDomain(const ADomainName : String = '') : TDDDomainDef;
    Function IndexOfDomain(const ADomainName : String) : Integer;
    Function FindDomain(const ADomainName : String) : TDDDomainDef;
    Function DomainByName(const ADomainName : String) : TDDDomainDef;
    Property Domains[Index : Integer] : TDDDomainDef Read GetDomain Write SetDomain; default;
    Property OnProgress : TDDProgressEvent Read FOnProgress Write FOnProgress;
  end;

  { TDDSchemaDef }

  TDDSchemaDef = Class(TDDObjectDef)
  private
    FComment: String;
    FSchemaName: String;
  protected
    function GetObjectName: String; override;
    procedure SetObjectName(const AValue: String); override;
  Public
    Class Function DDObjectType : TObjectType; override;
  Published
    // Name of the schema
    Property SchemaName : String Read FSchemaName Write FSchemaName;
    // Database comment of the schema
    Property Comment : String Read FComment Write FComment;
  end;

  { TDDSchemaDefs }

  TDDSchemaDefs = Class(TDDObjectDefs)
  private
    function GetSchema(AIndex : Integer): TDDSchemaDef;
    procedure SetSchema(AIndex : Integer; const AValue: TDDSchemaDef);
  Public
    Constructor Create;
    // Add a schema; generates a name if AName is empty, raises EDataDict on duplicates
    Function AddSchema(const AName : String) : TDDSchemaDef;
    // Index of the schema with the given name, -1 if not found
    Function IndexOfSchema(const AName : String) : Integer;
    // Schema with the given name, Nil if not found
    Function FindSchema(const AName : String) : TDDSchemaDef;
    // Schema with the given name, raises EDataDict if not found
    Function SchemaByName(const AName : String) : TDDSchemaDef;
    // Indexed access to the schemas
    Property Schemas[AIndex : Integer] : TDDSchemaDef Read GetSchema Write SetSchema; default;
  end;

  { TDDViewDef }

  TDDViewDef = Class(TDDObjectDef)
  private
    FCheckOption: TDDViewCheckOption;
    FColumnNames: String;
    FComment: String;
    FFields: TDDFieldDefs;
    FMaterialized: Boolean;
    FSchemaName: String;
    FSource: String;
    FSourceDialect: String;
    FViewName: String;
    procedure SetViewName(const AValue: String);
  protected
    function GetObjectName: String; override;
    procedure SetObjectName(const AValue: String); override;
  Public
    Constructor Create(ACollection : TCollection); override;
    Destructor Destroy; override;
    Class Function DDObjectType : TObjectType; override;
    // Copy properties and fields from another view definition
    Procedure Assign(Source : TPersistent); override;
    // Write properties and fields to the ini file
    Procedure SaveToIni(Ini: TCustomInifile; ASection : String); override;
    // Read properties and fields from the ini file
    Procedure LoadFromIni(Ini: TCustomInifile; ASection : String); override;
    // Result columns of the view, filled on import
    Property Fields : TDDFieldDefs Read FFields;
  Published
    // Name of the view
    Property ViewName : String Read FViewName Write SetViewName;
    // Schema the view belongs to
    Property SchemaName : String Read FSchemaName Write FSchemaName;
    // The SELECT statement of the view
    Property Source : String Read FSource Write FSource;
    // Semicolon-separated column names given in the view declaration
    Property ColumnNames : String Read FColumnNames Write FColumnNames;
    // WITH CHECK OPTION setting
    Property CheckOption : TDDViewCheckOption Read FCheckOption Write FCheckOption default vcNone;
    // True for a materialized view
    Property Materialized : Boolean Read FMaterialized Write FMaterialized;
    // Dialect the source is written in
    Property SourceDialect : String Read FSourceDialect Write FSourceDialect;
    // Database comment of the view
    Property Comment : String Read FComment Write FComment;
  end;

  { TDDViewDefs }

  TDDViewDefs = Class(TDDObjectDefs)
  private
    function GetView(AIndex : Integer): TDDViewDef;
    procedure SetView(AIndex : Integer; const AValue: TDDViewDef);
  Public
    Constructor Create;
    // Add a view; generates a name if AName is empty, raises EDataDict on duplicates
    Function AddView(const AName : String) : TDDViewDef;
    // Index of the view with the given name, -1 if not found
    Function IndexOfView(const AName : String) : Integer;
    // View with the given name, Nil if not found
    Function FindView(const AName : String) : TDDViewDef;
    // View with the given name, raises EDataDict if not found
    Function ViewByName(const AName : String) : TDDViewDef;
    // Indexed access to the views
    Property Views[AIndex : Integer] : TDDViewDef Read GetView Write SetView; default;
  end;

  { TDDProcedureParamDef }

  TDDProcedureParamDef = Class(TDDObjectDef)
  private
    FDBTypeName: String;
    FDefaultValue: String;
    FDirection: TDDParamDirection;
    FFieldType: TFieldType;
    FParamName: String;
    FPrecision: Integer;
    FSize: Integer;
  protected
    function GetObjectName: String; override;
    procedure SetObjectName(const AValue: String); override;
  Public
    Class Function DDObjectType : TObjectType; override;
  Published
    // Name of the parameter
    Property ParamName : String Read FParamName Write FParamName;
    // Direction of the parameter
    Property Direction : TDDParamDirection Read FDirection Write FDirection default pdIn;
    // Portable type of the parameter
    Property FieldType : TFieldType Read FFieldType Write FFieldType default ftUnknown;
    // Native type declaration of the parameter
    Property DBTypeName : String Read FDBTypeName Write FDBTypeName;
    // Size of the parameter type
    Property Size : Integer Read FSize Write FSize;
    // Precision of the parameter type
    Property Precision : Integer Read FPrecision Write FPrecision;
    // Default value expression
    Property DefaultValue : String Read FDefaultValue Write FDefaultValue;
  end;

  { TDDProcedureParamDefs }

  TDDProcedureParamDefs = Class(TDDObjectDefs)
  private
    FProcedureDef: TDDProcedureDef;
    function GetParam(AIndex : Integer): TDDProcedureParamDef;
    procedure SetParam(AIndex : Integer; const AValue: TDDProcedureParamDef);
  Public
    Constructor Create(AProcedureDef : TDDProcedureDef);
    // Add a parameter; generates a name if AName is empty, raises EDataDict on duplicates
    Function AddParam(const AName : String) : TDDProcedureParamDef;
    // Index of the parameter with the given name, -1 if not found
    Function IndexOfParam(const AName : String) : Integer;
    // Parameter with the given name, Nil if not found
    Function FindParam(const AName : String) : TDDProcedureParamDef;
    // Parameter with the given name, raises EDataDict if not found
    Function ParamByName(const AName : String) : TDDProcedureParamDef;
    // Procedure owning the parameters
    Property ProcedureDef : TDDProcedureDef Read FProcedureDef;
    // Indexed access to the parameters
    Property Params[AIndex : Integer] : TDDProcedureParamDef Read GetParam Write SetParam; default;
  end;

  { TDDProcedureDef }

  TDDProcedureDef = Class(TDDObjectDef)
  private
    FBody: String;
    FComment: String;
    FDataAccess: TDDDataAccess;
    FDeterministic: Boolean;
    FKind: TDDProcedureKind;
    FLanguage: String;
    FParams: TDDProcedureParamDefs;
    FProcedureName: String;
    FReturnFieldType: TFieldType;
    FReturnType: String;
    FSchemaName: String;
    FSourceDialect: String;
    FSQLSecurity: TDDSQLSecurity;
    FVolatility: TDDVolatility;
  protected
    function GetObjectName: String; override;
    procedure SetObjectName(const AValue: String); override;
  Public
    Constructor Create(ACollection : TCollection); override;
    Destructor Destroy; override;
    Class Function DDObjectType : TObjectType; override;
    // Copy properties and parameters from another procedure definition
    Procedure Assign(Source : TPersistent); override;
    // Write properties and parameters to the ini file
    Procedure SaveToIni(Ini: TCustomInifile; ASection : String); override;
    // Read properties and parameters from the ini file
    Procedure LoadFromIni(Ini: TCustomInifile; ASection : String); override;
    // Parameters of the procedure, in declaration order
    Property Params : TDDProcedureParamDefs Read FParams;
  Published
    // Name of the procedure or function
    Property ProcedureName : String Read FProcedureName Write FProcedureName;
    // Schema the procedure belongs to
    Property SchemaName : String Read FSchemaName Write FSchemaName;
    // Procedure or function
    Property Kind : TDDProcedureKind Read FKind Write FKind default pkProcedure;
    // Native declaration of the result type of a function
    Property ReturnType : String Read FReturnType Write FReturnType;
    // Portable result type of a function
    Property ReturnFieldType : TFieldType Read FReturnFieldType Write FReturnFieldType default ftUnknown;
    // Language of the body, e.g. plpgsql, sql, psql
    Property Language : String Read FLanguage Write FLanguage;
    // True if the function is deterministic (immutable)
    Property Deterministic : Boolean Read FDeterministic Write FDeterministic;
    // Rights the routine runs with
    Property SQLSecurity : TDDSQLSecurity Read FSQLSecurity Write FSQLSecurity default sqsDefault;
    // SQL data access of the routine
    Property DataAccess : TDDDataAccess Read FDataAccess Write FDataAccess default dacDefault;
    // Volatility of the function
    Property Volatility : TDDVolatility Read FVolatility Write FVolatility default volDefault;
    // Body text of the procedure
    Property Body : String Read FBody Write FBody;
    // Dialect the body is written in
    Property SourceDialect : String Read FSourceDialect Write FSourceDialect;
    // Database comment of the procedure
    Property Comment : String Read FComment Write FComment;
  end;

  { TDDProcedureDefs }

  TDDProcedureDefs = Class(TDDObjectDefs)
  private
    function GetProcedure(AIndex : Integer): TDDProcedureDef;
    procedure SetProcedure(AIndex : Integer; const AValue: TDDProcedureDef);
  Public
    Constructor Create;
    // Add a procedure; generates a name if AName is empty. AllowOverload permits an existing name.
    Function AddProcedure(const AName : String; AllowOverload : Boolean = False) : TDDProcedureDef;
    // Index of the first procedure with the given name, -1 if not found
    Function IndexOfProcedure(const AName : String) : Integer;
    // First procedure with the given name, Nil if not found
    Function FindProcedure(const AName : String) : TDDProcedureDef;
    // First procedure with the given name, raises EDataDict if not found
    Function ProcedureByName(const AName : String) : TDDProcedureDef;
    // Indexed access to the procedures
    Property Procedures[AIndex : Integer] : TDDProcedureDef Read GetProcedure Write SetProcedure; default;
  end;

  { TDDTriggerDef }

  TDDTriggerDef = Class(TDDObjectDef)
  private
    FActive: Boolean;
    FBody: String;
    FComment: String;
    FEvents: TDDTriggerEvents;
    FForEachRow: Boolean;
    FPosition: Integer;
    FSourceDialect: String;
    FTableName: String;
    FTiming: TDDTriggerTiming;
    FTriggerName: String;
    FUpdateFields: String;
    FWhenClause: String;
  protected
    function GetObjectName: String; override;
    procedure SetObjectName(const AValue: String); override;
  Public
    Constructor Create(ACollection : TCollection); override;
    Class Function DDObjectType : TObjectType; override;
  Published
    // Name of the trigger
    Property TriggerName : String Read FTriggerName Write FTriggerName;
    // Table of the trigger, empty for database triggers
    Property TableName : String Read FTableName Write FTableName;
    // Moment the trigger fires
    Property Timing : TDDTriggerTiming Read FTiming Write FTiming default trBefore;
    // Events the trigger fires on
    Property Events : TDDTriggerEvents Read FEvents Write FEvents;
    // Semicolon-separated fields of an UPDATE OF trigger
    Property UpdateFields : String Read FUpdateFields Write FUpdateFields;
    // Firing position among triggers of the same event
    Property Position : Integer Read FPosition Write FPosition;
    // True if the trigger is enabled
    Property Active : Boolean Read FActive Write FActive default True;
    // True for a row-level trigger, False for statement-level
    Property ForEachRow : Boolean Read FForEachRow Write FForEachRow default True;
    // WHEN condition
    Property WhenClause : String Read FWhenClause Write FWhenClause;
    // Body text of the trigger
    Property Body : String Read FBody Write FBody;
    // Dialect the body is written in
    Property SourceDialect : String Read FSourceDialect Write FSourceDialect;
    // Database comment of the trigger
    Property Comment : String Read FComment Write FComment;
  end;

  { TDDTriggerDefs }

  TDDTriggerDefs = Class(TDDObjectDefs)
  private
    function GetTrigger(AIndex : Integer): TDDTriggerDef;
    procedure SetTrigger(AIndex : Integer; const AValue: TDDTriggerDef);
  Public
    Constructor Create;
    // Add a trigger; raises EDataDict if a trigger with this name exists on the same table
    Function AddTrigger(const AName : String; const ATableName : String = '') : TDDTriggerDef;
    // Index of the trigger with the given name, on ATableName if that is not empty; -1 if not found
    Function IndexOfTrigger(const AName : String; const ATableName : String = '') : Integer;
    // Trigger with the given name, on ATableName if that is not empty; Nil if not found
    Function FindTrigger(const AName : String; const ATableName : String = '') : TDDTriggerDef;
    // Trigger with the given name, raises EDataDict if not found
    Function TriggerByName(const AName : String) : TDDTriggerDef;
    // Add all triggers of table ATableName to AList, returns the number added
    Function FillTableTriggerList(const ATableName : String; AList : TFPDDTriggerList) : Integer;
    // Indexed access to the triggers
    Property Triggers[AIndex : Integer] : TDDTriggerDef Read GetTrigger Write SetTrigger; default;
  end;

  { TDDExceptionDef }

  TDDExceptionDef = Class(TDDObjectDef)
  private
    FComment: String;
    FExceptionName: String;
    FMessage: String;
  protected
    function GetObjectName: String; override;
    procedure SetObjectName(const AValue: String); override;
  Public
    Class Function DDObjectType : TObjectType; override;
  Published
    // Name of the exception
    Property ExceptionName : String Read FExceptionName Write FExceptionName;
    // Message text of the exception
    Property Message : String Read FMessage Write FMessage;
    // Database comment of the exception
    Property Comment : String Read FComment Write FComment;
  end;

  { TDDExceptionDefs }

  TDDExceptionDefs = Class(TDDObjectDefs)
  private
    function GetException(AIndex : Integer): TDDExceptionDef;
    procedure SetException(AIndex : Integer; const AValue: TDDExceptionDef);
  Public
    Constructor Create;
    // Add an exception; generates a name if AName is empty, raises EDataDict on duplicates
    Function AddException(const AName : String) : TDDExceptionDef;
    // Index of the exception with the given name, -1 if not found
    Function IndexOfException(const AName : String) : Integer;
    // Exception with the given name, Nil if not found
    Function FindException(const AName : String) : TDDExceptionDef;
    // Exception with the given name, raises EDataDict if not found
    Function ExceptionByName(const AName : String) : TDDExceptionDef;
    // Indexed access to the exceptions
    Property Exceptions[AIndex : Integer] : TDDExceptionDef Read GetException Write SetException; default;
  end;

  { TDDRoleDef }

  TDDRoleDef = Class(TDDObjectDef)
  private
    FComment: String;
    FRoleName: String;
  protected
    function GetObjectName: String; override;
    procedure SetObjectName(const AValue: String); override;
  Public
    Class Function DDObjectType : TObjectType; override;
  Published
    // Name of the role
    Property RoleName : String Read FRoleName Write FRoleName;
    // Database comment of the role
    Property Comment : String Read FComment Write FComment;
  end;

  { TDDRoleDefs }

  TDDRoleDefs = Class(TDDObjectDefs)
  private
    function GetRole(AIndex : Integer): TDDRoleDef;
    procedure SetRole(AIndex : Integer; const AValue: TDDRoleDef);
  Public
    Constructor Create;
    // Add a role; generates a name if AName is empty, raises EDataDict on duplicates
    Function AddRole(const AName : String) : TDDRoleDef;
    // Index of the role with the given name, -1 if not found
    Function IndexOfRole(const AName : String) : Integer;
    // Role with the given name, Nil if not found
    Function FindRole(const AName : String) : TDDRoleDef;
    // Role with the given name, raises EDataDict if not found
    Function RoleByName(const AName : String) : TDDRoleDef;
    // Indexed access to the roles
    Property Roles[AIndex : Integer] : TDDRoleDef Read GetRole Write SetRole; default;
  end;

  { TDDGrantDef }

  TDDGrantDef = Class(TDDObjectDef)
  private
    FFieldNames: String;
    FGrantee: String;
    FObjectName: String;
    FObjectType: TObjectType;
    FPrivileges: TDDGrantPrivileges;
    FWithGrantOption: Boolean;
  protected
    function GetObjectName: String; override;
    procedure SetObjectName(const AValue: String); override;
    function GetSectionName: String; override;
  Public
    Class Function DDObjectType : TObjectType; override;
  Published
    // Granted privileges; empty for the grant of a role (ObjectType otRoleDef)
    Property Privileges : TDDGrantPrivileges Read FPrivileges Write FPrivileges;
    // Semicolon-separated fields of a column-level grant
    Property FieldNames : String Read FFieldNames Write FFieldNames;
    // Kind of the object the privileges apply to, e.g. otTable, otViewDef, otProcedureDef
    Property ObjectType : TObjectType Read FObjectType Write FObjectType default otUnknown;
    // Name of the object the privileges apply to
    Property ObjectName : String Read FObjectName Write FObjectName;
    // User or role receiving the privileges
    Property Grantee : String Read FGrantee Write FGrantee;
    // True if the grantee may grant the privileges further
    Property WithGrantOption : Boolean Read FWithGrantOption Write FWithGrantOption;
  end;

  { TDDGrantDefs }

  TDDGrantDefs = Class(TDDObjectDefs)
  private
    function GetGrant(AIndex : Integer): TDDGrantDef;
    procedure SetGrant(AIndex : Integer; const AValue: TDDGrantDef);
  Public
    Constructor Create;
    // Add a grant on an object to a grantee
    Function AddGrant(AObjectType : TObjectType; const AObjectName, AGrantee : String) : TDDGrantDef;
    // Index of the grant on an object to a grantee, -1 if not found
    Function IndexOfGrant(AObjectType : TObjectType; const AObjectName, AGrantee : String) : Integer;
    // Grant on an object to a grantee, Nil if not found
    Function FindGrant(AObjectType : TObjectType; const AObjectName, AGrantee : String) : TDDGrantDef;
    // Indexed access to the grants
    Property Grants[AIndex : Integer] : TDDGrantDef Read GetGrant Write SetGrant; default;
  end;

  { TDDUserTypeDef }

  TDDUserTypeDef = Class(TDDObjectDef)
  private
    FComment: String;
    FDBTypeName: String;
    FFields: TDDFieldDefs;
    FFieldType: TFieldType;
    FKind: TDDUserTypeKind;
    FPrecision: Integer;
    FSchemaName: String;
    FSize: Integer;
    FTypeName: String;
    FValues: TStrings;
    procedure SetTypeName(const AValue: String);
    procedure SetValues(const AValue: TStrings);
  protected
    function GetObjectName: String; override;
    procedure SetObjectName(const AValue: String); override;
  Public
    Constructor Create(ACollection : TCollection); override;
    Destructor Destroy; override;
    Class Function DDObjectType : TObjectType; override;
    // Copy properties, values and fields from another user type definition
    Procedure Assign(Source : TPersistent); override;
    // Write properties and fields to the ini file
    Procedure SaveToIni(Ini: TCustomInifile; ASection : String); override;
    // Read properties and fields from the ini file
    Procedure LoadFromIni(Ini: TCustomInifile; ASection : String); override;
    // Fields of a composite type
    Property Fields : TDDFieldDefs Read FFields;
  Published
    // Name of the type
    Property TypeName : String Read FTypeName Write SetTypeName;
    // Schema the type belongs to
    Property SchemaName : String Read FSchemaName Write FSchemaName;
    // Enum, composite or alias type
    Property Kind : TDDUserTypeKind Read FKind Write FKind default utEnum;
    // Values of an enum type, one per line
    Property Values : TStrings Read FValues Write SetValues;
    // Portable base type of an alias type
    Property FieldType : TFieldType Read FFieldType Write FFieldType default ftUnknown;
    // Native base type declaration of an alias type
    Property DBTypeName : String Read FDBTypeName Write FDBTypeName;
    // Size of the base type of an alias type
    Property Size : Integer Read FSize Write FSize;
    // Precision of the base type of an alias type
    Property Precision : Integer Read FPrecision Write FPrecision;
    // Database comment of the type
    Property Comment : String Read FComment Write FComment;
  end;

  { TDDUserTypeDefs }

  TDDUserTypeDefs = Class(TDDObjectDefs)
  private
    function GetUserType(AIndex : Integer): TDDUserTypeDef;
    procedure SetUserType(AIndex : Integer; const AValue: TDDUserTypeDef);
  Public
    Constructor Create;
    // Add a user type; generates a name if AName is empty, raises EDataDict on duplicates
    Function AddUserType(const AName : String) : TDDUserTypeDef;
    // Index of the user type with the given name, -1 if not found
    Function IndexOfUserType(const AName : String) : Integer;
    // User type with the given name, Nil if not found
    Function FindUserType(const AName : String) : TDDUserTypeDef;
    // User type with the given name, raises EDataDict if not found
    Function UserTypeByName(const AName : String) : TDDUserTypeDef;
    // Indexed access to the user types
    Property UserTypes[AIndex : Integer] : TDDUserTypeDef Read GetUserType Write SetUserType; default;
  end;

  { TFPDataDictionary }
  TOnApplyDataDictEvent = Procedure (Sender : TObject; Source : TDDFieldDef; Dest : TField; Var Allow : Boolean) of object;

  TFPDataDictionary = Class(TPersistent)
  private
    FDDName: String;
    FDomains: TDDDomainDefs;
    FExceptions: TDDExceptionDefs;
    FFileName: String;
    FFormatVersion: Integer;
    FGrants: TDDGrantDefs;
    FOnApplyDataDictEvent: TOnApplyDataDictEvent;
    FOnProgress: TDDProgressEvent;
    FProcedures: TDDProcedureDefs;
    FRoles: TDDRoleDefs;
    FSchemas: TDDSchemaDefs;
    FSequences: TDDSequenceDefs;
    FSourceDialect: String;
    FSourceVersion: String;
    FTables: TDDTableDefs;
    FTriggers: TDDTriggerDefs;
    FUserTypes: TDDUserTypeDefs;
    FViews: TDDViewDefs;
    // Last table that returned a match for findfieldDef
    FLastMatchTableDef : TDDTableDef;
    procedure SetOnProgress(const AValue: TDDProgressEvent);
  Public
    Constructor Create;
    Destructor Destroy; override;
    // Copy all properties and objects from another dictionary
    Procedure Assign(Source : TPersistent); override;
    // Remove all objects from the dictionary
    Procedure Clear;
    Procedure SaveToFile(const AFileName : String; KeepBackup: Boolean = True);
    Procedure SaveToIni(Ini : TCustomIniFile; ASection : String); virtual;
    Procedure LoadFromFile(const AFileName : String);
    Procedure LoadFromIni(Ini : TCustomIniFile; ASection : String); virtual;
    Procedure ApplyToDataset(ADataset : TDataset);
    Procedure ApplyToDataset(ADataset : TDataset; OnApply : TOnApplyDataDictEvent);
    Function FindFieldDef(const FieldName : String; out TableName : String) : TDDFieldDef;
    Function FindFieldDef(const FieldName : String) : TDDFieldDef;
    function CanonicalizeFieldName(const InFN: String; Out TN, FN: String): Boolean;
    function CanonicalizeFieldName(const InFN: String; Out TableDef : TDDTableDef; Out FN: String): Boolean;
    Property Tables : TDDTableDefs Read FTables;
    Property Sequences : TDDSequenceDefs Read FSequences;
    Property Domains : TDDDomainDefs Read FDomains;
    // Schemas of the database
    Property Schemas : TDDSchemaDefs Read FSchemas;
    // Views of the database
    Property Views : TDDViewDefs Read FViews;
    // Stored procedures and functions of the database
    Property Procedures : TDDProcedureDefs Read FProcedures;
    // Table and database triggers
    Property Triggers : TDDTriggerDefs Read FTriggers;
    // Exceptions of the database (Firebird)
    Property Exceptions : TDDExceptionDefs Read FExceptions;
    // Roles of the database
    Property Roles : TDDRoleDefs Read FRoles;
    // Privileges granted on objects and roles
    Property Grants : TDDGrantDefs Read FGrants;
    // User-defined types
    Property UserTypes : TDDUserTypeDefs Read FUserTypes;
    Property FileName : String Read FFileName;
    // Ini format version of the last loaded file, DDFormatVersion for a new dictionary
    Property FormatVersion : Integer Read FFormatVersion;
    Property Name : String Read FDDName Write FDDName;
    Property OnProgress : TDDProgressEvent Read FOnProgress Write SetOnProgress;
  Published
    // Using name confuses the object inspector grid.
    Property DataDictionaryName : String Read FDDName Write FDDName;
    Property OnApplyDataDictEvent : TOnApplyDataDictEvent Read FOnApplyDataDictEvent Write FOnApplyDataDictEvent;
    // Dialect the model was extracted from or written for
    Property SourceDialect : String Read FSourceDialect Write FSourceDialect;
    // Server version the model was extracted from
    Property SourceVersion : String Read FSourceVersion Write FSourceVersion;
  end;


  { TFPDDFieldList }

  TFPDDFieldList = Class(TObjectList)
  private
    function GetFieldDef(Index : Integer): TDDFieldDef;
    procedure SetFieldDef(Index : Integer; const AValue: TDDFieldDef);
  Public
    Constructor CreateFromTableDef(TD : TDDTableDef);
    Constructor CreateFromFieldDefs(FD : TDDFieldDefs);
    Property FieldDefs[Index : Integer] : TDDFieldDef Read GetFieldDef Write SetFieldDef; default;
  end;

  { TFPDDIndexList }

  TFPDDIndexList = Class(TObjectList)
  private
    function GetIndexDef(AIndex : Integer): TDDIndexDef;
    procedure SetIndexDef(AIndex : Integer; const AValue: TDDIndexDef);
  Public
    Constructor CreateFromIndexDefs(FD : TDDIndexDefs);
    Property IndexDefs[AIndex : Integer] : TDDIndexDef Read GetIndexDef Write SetIndexDef; default;
  end;


  { TFPDDSequenceList }

  TFPDDSequenceList = Class(TObjectList)
  private
    function GetSequenceDef(AIndex : Integer): TDDSequenceDef;
    procedure SetSequenceDef(AIndex : Integer; const AValue: TDDSequenceDef);
  Public
    Constructor CreateFromSequenceDefs(SD : TDDSequenceDefs);
    Property SequenceDefs[AIndex : Integer] : TDDSequenceDef Read GetSequenceDef Write SetSequenceDef; default;
  end;

  { TFPDDDomainList }

  TFPDDDomainList = Class(TObjectList)
  private
    function GetDomainDef(AIndex : Integer): TDDDomainDef;
    procedure SetDomainDef(AIndex : Integer; const AValue: TDDDomainDef);
  Public
    Constructor CreateFromDomainDefs(DD : TDDDomainDefs);
    Property DomainDefs[AIndex : Integer] : TDDDomainDef Read GetDomainDef Write SetDomainDef; default;
  end;

  { TFPDDSQLEngine }
  TSQLEngineOption = (eoLineFeedAfterField,eoUseOldInWhereParams,eoAndTermsInBrackets,
                      eoQuoteFieldNames,eoLineFeedAfterAndTerm,eoAddTerminator,
                      eoSkipForeignkeys);
  TSQLEngineOptions = Set of TSQLEngineOption;


  TFPDDSQLEngine = Class(TPersistent)
  private
    FFieldQuoteChar: Char;
    FIndent: Integer;
    FMaxLineLength: Integer;
    FLastLength: integer;
    FOptions: TSQLEngineOptions;
    FReservedWords: TStringList;
    FTableDef: TDDTableDef;
    FNoIndent : Boolean;
    FTargetVersion: String;
    FTerminatorChar : Char;
    function GetReservedWords: TStrings;
  Protected
    // Fill AList with the reserved words of the dialect
    Procedure FillReservedWords(AList : TStrings); virtual;
    Function GetCanAlterFieldType : Boolean; virtual;
    Function GetCanAlterNullability : Boolean; virtual;
    Function GetSupportsTransactionalDDL : Boolean; virtual;
    Function GetSupportsIdentity : Boolean; virtual;
    Function GetSupportsSchemas : Boolean; virtual;
    Function GetStatementTerminator : String; virtual;
    Function GetNeedsSetTerm : Boolean; virtual;
    Function GetMaxIdentifierLength : Integer; virtual;
    Function GetSupportsDomains : Boolean; virtual;
    Function GetSupportsEnumTypes : Boolean; virtual;
    Function GetSupportsComments : Boolean; virtual;
    Function GetSupportsExpressionIndexes : Boolean; virtual;
    Function GetSupportsIfNotExists : Boolean; virtual;
    // Identifier for AName in schema ASchemaName; the schema is left out when empty or not supported
    Function QualifiedName(const ASchemaName, AName : String) : String; virtual;
    // Identifier for a name that may have the form Schema.Name
    Function QualifiedNameString(const AName : String) : String;
    // Qualified name of a table, looked up in ADictionary when the name has no schema
    Function TableReference(const ATableName : String; ADictionary : TFPDataDictionary) : String;
    // Qualified name of the table a field, index, constraint or key belongs to
    Function ObjectTableReference(AItem : TCollectionItem) : String;
    // True if native type declarations of ADictionary can be used: its source dialect is this dialect
    Function UseNativeTypes(ADictionary : TFPDataDictionary) : Boolean; virtual;
    // User type named by the native type of a field, Nil if there is none
    Function FieldUserType(FD : TDDFieldDef) : TDDUserTypeDef;
    // Name of the table a field, index, constraint or key belongs to; TableDef as fallback
    Function ObjectTableName(AItem : TCollectionItem) : String;
    // SQL keyword for an object type, as used in COMMENT ON, GRANT and DROP
    Function ObjectTypeSQL(AObjectType : TObjectType) : String; virtual;
    // SQL string literal for S
    Function QuoteString(const S : String) : String; virtual;
    // Declaration of a type: ADBTypeName if not empty, else the mapped portable type
    Function DataTypeString(AFieldType : TFieldType; ASize, APrecision : Integer; const ADBTypeName : String) : String; virtual;
    // Comma-separated, identifier-quoted list from a semicolon-separated name list
    Function NameListString(const ANames : String) : String;
    procedure CheckTableDef;
    Procedure NoIndent;
    Procedure ResetLine;
    Procedure AddToStringLN(Var Res : String; const S : String);
    Procedure AddToString(Var Res : String; S : String);
    Procedure FixUpStatement(var Res : String; ForceTerminator : Boolean = False);
    Procedure FixUpStatement(SQL : TStrings; ForceTerminator : Boolean = False);
    Procedure AddWhereClause(Var Res : String; FieldList: TFPDDFieldList; UseOldParam:Boolean);
    Function CreateAndTerm(FD : TDDFieldDef; UseOldParam : Boolean): string;
    // Primitives. Override for engine-specifics
    Procedure AddFieldString(Var Res: String;const S : String);
    Function FieldNameString(FD : TDDFieldDef) : string; virtual;
    Function TableNameString(TD : TDDTableDef) : string; virtual;
    Function FieldParamString(FD : TDDFieldDef; UseOldParam : Boolean) : string; virtual;
    Function FieldDefaultString(FD : TDDFieldDef) : String; virtual;
    Function FieldCheckString(FD : TDDFieldDef) : String; virtual;
    Function FieldDeclarationString(FD : TDDFieldDef) : String; virtual;
    Property FieldQuoteChar : Char Read FFieldQuoteChar Write FFieldQuoteChar;
    Property TerminatorChar : Char Read FTerminatorChar Write FTerminatorChar;
  Public
    Constructor Create; virtual;
    Destructor Destroy; override;
    // Name under which this dialect is registered by default
    Class Function DialectName : String; virtual;
    // Always quote an identifier, doubling embedded quote characters
    Function QuoteIdentifier(const AIdentifier : String) : String; virtual;
    // True if the identifier cannot be used without quotes
    Function NeedsQuoting(const AIdentifier : String) : Boolean; virtual;
    // Identifier, quoted when needed or when eoQuoteFieldNames is set
    Function IdentifierString(const AIdentifier : String) : String; virtual;
    // True if AWord is a reserved word of the dialect, case insensitive
    Function IsReservedWord(const AWord : String) : Boolean; virtual;
    // True if TargetVersion is empty or at least AMajor.AMinor
    Function TargetVersionAtLeast(AMajor : Integer; AMinor : Integer = 0) : Boolean;
    // Map a native type declaration to a portable type; ASize is the length or scale, APrecision the precision
    Function NativeTypeToFieldType(const ADBTypeName : String; out ASize, APrecision : Integer) : TFieldType; virtual;
    // Declaration of portable type ft in the dialect
    Function FieldTypeString(ft : TFieldType; ASize,APrecision : Integer) : String; virtual;
    // Declaration of the portable type of a field, or of the user type it names
    Function FieldTypeString(FD : TDDFieldDef) : String;
    function  CreateWhereSQL(Var Res : String; FieldList: TFPDDFieldList; UseOldParam:Boolean): String;
    // Methods that fill a stringlist
    Procedure CreateSelectSQLStrings(FieldList,KeyFields : TFPDDFieldList; SQL : TStrings);
    Procedure CreateInsertSQLStrings(FieldList : TFPDDFieldList; SQL : TStrings);
    Procedure CreateUpdateSQLStrings(FieldList,KeyFields : TFPDDFieldList; SQL : TStrings);
    Procedure CreateDeleteSQLStrings(KeyFields : TFPDDFieldList; SQL : TStrings);
    Procedure CreateCreateSQLStrings(Fields,KeyFields : TFPDDFieldList; SQL : TStrings);
    Procedure CreateCreateSQLStrings(KeyFields : TFPDDFieldList; SQL : TStrings);
    Procedure CreateIndexesSQLStrings(Indexes : TFPDDIndexList; SQL : TStrings);
    Procedure CreateForeignKeysSQLStrings(ForeignKeys: TDDForeignKeyDefs; SQL : TStrings);
    Procedure CreateSequencesSQLStrings(Sequences : TFPDDSequenceList; SQL : TStrings);
    Procedure CreateDomainsSQLStrings(Domains : TFPDDDomainList; SQL : TStrings);
    // Insert/Update/Delete statements.
    Function  CreateSelectSQL(FieldList,KeyFields : TFPDDFieldList) : String; virtual;
    Function  CreateInsertSQL(FieldList : TFPDDFieldList) : String; virtual;
    Function  CreateUpdateSQL(FieldList,KeyFields : TFPDDFieldList) : String; virtual;
    Function  CreateDeleteSQL(KeyFields : TFPDDFieldList) : String; virtual;
    // CREATE TABLE statement
    Function  CreateCreateSQL(Fields,KeyFields : TFPDDFieldList) : String; virtual;
    Function  CreateCreateSQL(KeyFields : TFPDDFieldList) : String; virtual;
    // CREATE INDEX
    Function  CreateIndexSQL(Index : TDDIndexDef) : String; virtual;
    Function  CreateIndexesSQL(Indexes : TFPDDIndexList) : String;
    Function  CreateIndexesSQL(Indexes : TDDIndexDefs) : String;
    // CONSTRAINT: Foreign keys
    Function  CreateForeignKeySQL(ForeignKey: TDDForeignKeyDef) : String;virtual;
    Function  CreateForeignKeysSQL(ForeignKeys: TDDForeignKeyDefs) : String;
    // CREATE SEQUENCE
    Function  CreateSequenceSQL(Sequence : TDDSequenceDef) : String; virtual;
    Function  CreateSequencesSQL(Sequences : TFPDDSequenceList) : String;
    Function  CreateSequencesSQL(Sequences : TDDSequenceDefs) : String;
    // CREATE DOMAIN
    Function  CreateDomainSQL(Domain : TDDDomainDef) : String; virtual;
    Function  CreateDomainsSQL(Domains : TFPDDDomainList) : String;
    Function  CreateDomainsSQL(Domains : TDDDomainDefs) : String;
    // Convenience calls
    Function  CreateTableSQL : String;
    Procedure CreateTableSQLStrings(SQL : TStrings);
    // ALTER TABLE ... ADD CONSTRAINT ... CHECK
    Function  CreateCheckConstraintSQL(ACheck : TDDCheckConstraintDef) : String; virtual;
    // ALTER TABLE ... ADD CONSTRAINT ... UNIQUE
    Function  CreateUniqueConstraintSQL(AUnique : TDDUniqueConstraintDef) : String; virtual;
    // CREATE VIEW
    Function  CreateViewSQL(AView : TDDViewDef) : String; virtual;
    // CREATE TRIGGER
    Function  CreateTriggerSQL(ATrigger : TDDTriggerDef) : String; virtual;
    // CREATE PROCEDURE or CREATE FUNCTION
    Function  CreateProcedureSQL(AProc : TDDProcedureDef) : String; virtual;
    // CREATE EXCEPTION; empty if the dialect has no exceptions
    Function  CreateExceptionSQL(AException : TDDExceptionDef) : String; virtual;
    // CREATE SCHEMA
    Function  CreateSchemaSQL(ASchema : TDDSchemaDef) : String; virtual;
    // CREATE ROLE
    Function  CreateRoleSQL(ARole : TDDRoleDef) : String; virtual;
    // CREATE TYPE, or a domain where the dialect has no such type
    Function  CreateUserTypeSQL(AUserType : TDDUserTypeDef) : String; virtual;
    // COMMENT ON; fields and constraints are named Table.Name
    Function  CreateCommentSQL(AObjectType : TObjectType; const AObjectName, AComment : String) : String; virtual;
    // GRANT
    Function  CreateGrantSQL(AGrant : TDDGrantDef) : String; virtual;
    // REVOKE
    Function  RevokeGrantSQL(AGrant : TDDGrantDef) : String; virtual;
    // DROP TABLE
    Function  DropTableSQL(ATable : TDDTableDef) : String; virtual;
    // DROP INDEX
    Function  DropIndexSQL(AIndex : TDDIndexDef) : String; virtual;
    // Drop a foreign key constraint
    Function  DropForeignKeySQL(AForeignKey : TDDForeignKeyDef) : String; virtual;
    // Drop a named table constraint
    Function  DropConstraintSQL(const ATableName, AConstraintName : String) : String; virtual;
    // DROP VIEW
    Function  DropViewSQL(AView : TDDViewDef) : String; virtual;
    // DROP TRIGGER
    Function  DropTriggerSQL(ATrigger : TDDTriggerDef) : String; virtual;
    // DROP PROCEDURE or DROP FUNCTION
    Function  DropProcedureSQL(AProc : TDDProcedureDef) : String; virtual;
    // DROP SEQUENCE
    Function  DropSequenceSQL(ASequence : TDDSequenceDef) : String; virtual;
    // DROP DOMAIN
    Function  DropDomainSQL(ADomain : TDDDomainDef) : String; virtual;
    // DROP EXCEPTION; empty if the dialect has no exceptions
    Function  DropExceptionSQL(AException : TDDExceptionDef) : String; virtual;
    // DROP SCHEMA
    Function  DropSchemaSQL(ASchema : TDDSchemaDef) : String; virtual;
    // DROP ROLE
    Function  DropRoleSQL(ARole : TDDRoleDef) : String; virtual;
    // DROP TYPE, or the domain created by CreateUserTypeSQL
    Function  DropUserTypeSQL(AUserType : TDDUserTypeDef) : String; virtual;
    // ALTER TABLE ... ADD a field
    Function  AddFieldSQL(AField : TDDFieldDef) : String; virtual;
    // ALTER TABLE ... DROP a field
    Function  DropFieldSQL(AField : TDDFieldDef) : String; virtual;
    // Change the type of a field to the type in AField
    Function  AlterFieldTypeSQL(AField : TDDFieldDef) : String; virtual;
    // Change the nullability of a field to AField.Required
    Function  AlterFieldNullSQL(AField : TDDFieldDef) : String; virtual;
    // Change the default of a field to AField.DBDefault, dropping it when empty
    Function  AlterFieldDefaultSQL(AField : TDDFieldDef) : String; virtual;
    // Rename a field
    Function  RenameFieldSQL(AField : TDDFieldDef; const ANewName : String) : String; virtual;
    // Rename a table
    Function  RenameTableSQL(ATable : TDDTableDef; const ANewName : String) : String; virtual;
    // Set the current value of a sequence
    Function  SetSequenceValueSQL(ASequence : TDDSequenceDef; AValue : Int64) : String; virtual;
    // Statements that belong after CREATE TABLE of ATable: plain DDL in ADDL, procedural statements in AProcedural
    Procedure CreateTableExtraSQLStrings(ATable : TDDTableDef; ADDL, AProcedural : TStrings); virtual;
    Property TableDef : TDDTableDef Read FTableDef Write FTableDef;
    // Reserved words of the dialect, sorted
    Property ReservedWords : TStrings Read GetReservedWords;
    // True if ALTER can change the type of a field
    Property CanAlterFieldType : Boolean Read GetCanAlterFieldType;
    // True if ALTER can change the nullability of a field
    Property CanAlterNullability : Boolean Read GetCanAlterNullability;
    // True if DDL statements can be rolled back
    Property SupportsTransactionalDDL : Boolean Read GetSupportsTransactionalDDL;
    // True if the dialect has identity columns
    Property SupportsIdentity : Boolean Read GetSupportsIdentity;
    // True if the dialect has schemas
    Property SupportsSchemas : Boolean Read GetSupportsSchemas;
    // Terminator between statements in a script
    Property StatementTerminator : String Read GetStatementTerminator;
    // True if procedural statements in a script need SET TERM
    Property NeedsSetTerm : Boolean Read GetNeedsSetTerm;
    // Maximum length of an identifier
    Property MaxIdentifierLength : Integer Read GetMaxIdentifierLength;
    // True if the dialect has CREATE DOMAIN
    Property SupportsDomains : Boolean Read GetSupportsDomains;
    // True if the dialect has native enum types
    Property SupportsEnumTypes : Boolean Read GetSupportsEnumTypes;
    // True if the dialect can store comments on tables and fields
    Property SupportsComments : Boolean Read GetSupportsComments;
    // True if indexes can be created on an expression
    Property SupportsExpressionIndexes : Boolean Read GetSupportsExpressionIndexes;
    // True if CREATE TABLE accepts IF NOT EXISTS
    Property SupportsIfNotExists : Boolean Read GetSupportsIfNotExists;
  Published
    Property MaxLineLength : Integer Read FMaxLineLength Write FMaxLineLength default 72;
    Property Indent : Integer Read FIndent Write FIndent default 2;
    Property Options : TSQLEngineOptions Read FOptions Write FOptions;
    // Server version to generate for, e.g. 2.5, 3.0, 16; empty for the latest
    Property TargetVersion : String Read FTargetVersion Write FTargetVersion;
  end;
  TFPDDSQLEngineClass = Class of TFPDDSQLEngine;

  // Implemented by SQL engines that can rebuild a table to change what ALTER TABLE cannot
  IDDTableRebuilder = interface ['{6F3C2A1E-8B47-4D2C-9E51-0A7B3C4D5E61}']
    // Add the statements that turn aCurrent into aDesired, keeping the data; False if this is not possible
    function RebuildTableSQL(aCurrent, aDesired : TDDTableDef; aSQL : TStrings) : Boolean;
  end;


  { TFPDDEngine }
  TFPDDEngineCapability =(ecImport,ecCreateTable,ecViewTable, ecTableIndexes,
                          ecRunQuery, ecRowsAffected, ecSequences, ecDomains,
                          ecParams, ecForeignKeys, ecChecks, ecUniques, ecViews,
                          ecTriggers, ecProcedures, ecExceptions, ecRoles, ecGrants,
                          ecComments, ecSchemas, ecIdentity, ecComputed, ecUserTypes);
  TFPDDEngineCapabilities = set of TFPDDEngineCapability;

  // Kinds of objects ImportDatadict imports
  TDDImportOption = (ioTables, ioFields, ioIndexes, ioForeignKeys, ioChecks, ioUniques,
                     ioSequences, ioDomains, ioViews, ioTriggers, ioProcedures,
                     ioExceptions, ioRoles, ioGrants, ioComments, ioSchemas, ioUserTypes,
                     ioSystemObjects);
  TDDImportOptions = Set of TDDImportOption;
  {
    to avoid dependencies on GUI elements in the data dictionary engines,
    connection string dialogs must be registered separately.

    TGetConnectionEvent is the callback prototype for such a dialog
  }
  TGetConnectionEvent = Procedure(Sender: TObject; Var Connection : String) of object;

  TFPDDEngine = Class(TComponent)
  private
    FImportOptions: TDDImportOptions;
    FOnProgress: TDDProgressEvent;
  Protected
    FConnected: Boolean;
    FConnectString: String;
    Procedure DoProgress(Const Msg : String);
    // Version of the attached server; empty in the base class
    Function GetServerVersion : String; virtual;
    // Utility routine which can be used by descendents.
    procedure IndexDefsToDDIndexDefs(IDS : TIndexDefs; DDIDS : TDDindexDefs);
  Public
    Constructor Create(AOwner : TComponent); override;
    Destructor Destroy; override;
    Function GetConnectString : String; virtual;
    // Mandatory for all data dictionary engines.
    Class function Description : string; virtual; abstract;
    Class function DBType : String; virtual; abstract;
    Class function EngineCapabilities : TFPDDEngineCapabilities; virtual;
    // Name of the registered SQL dialect used by CreateSQLEngine
    Class function SQLDialect : String; virtual;
    Function Connect(const ConnectString : String) : Boolean; virtual; abstract;
    Procedure Disconnect ; virtual; abstract;
    procedure ImportDatadict (Adatadict: TFPDataDictionary; UpdateExisting : Boolean); overload;
    // Import the object kinds in AOptions that the engine is capable of
    procedure ImportDatadict (ADatadict: TFPDataDictionary; AOptions : TDDImportOptions; AUpdateExisting : Boolean); overload;
    Function GetTableList(List : TStrings) : Integer; virtual; abstract;
    Function GetObjectList(ASchemaType: TSchemaType; AList : TSqlObjectIdentifierList): Integer; virtual; abstract;
    Function ImportTables(Tables : TDDTableDefs; List : TStrings; UpdateExisting : Boolean) : Integer;
    Function ImportFields(Table : TDDTableDef) : Integer; virtual; abstract;
    Function ImportIndexes(Table : TDDTableDef) : Integer; virtual; abstract;
    // Import the foreign keys of a table, returns the number imported
    Function ImportForeignKeys(ATable : TDDTableDef) : Integer; virtual;
    // Import the check constraints of a table, returns the number imported
    Function ImportCheckConstraints(ATable : TDDTableDef) : Integer; virtual;
    // Import the unique constraints of a table, returns the number imported
    Function ImportUniqueConstraints(ATable : TDDTableDef) : Integer; virtual;
    function GetDomainList(List: TSTrings) : integer; virtual;
    Function ImportDomains(Domains : TDDDomainDefs; List : TStrings; UpdateExisting : boolean) : Integer; virtual;
    function GetSequenceList (List:TStrings): integer; virtual;
    Function ImportSequences(Sequences : TDDSequenceDefs; List : TStrings; UpdateExisting : boolean) : Integer; virtual;
    // Fill AList with the names of the views, returns the count
    Function GetViewList(AList : TStrings) : Integer; virtual;
    // Import the views named in AList, returns the number imported
    Function ImportViews(AViews : TDDViewDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; virtual;
    // Fill AList with the names of the triggers, returns the count
    Function GetTriggerList(AList : TStrings) : Integer; virtual;
    // Import the triggers named in AList, returns the number imported
    Function ImportTriggers(ATriggers : TDDTriggerDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; virtual;
    // Fill AList with the names of the procedures and functions, returns the count
    Function GetProcedureList(AList : TStrings) : Integer; virtual;
    // Import the procedures named in AList, returns the number imported
    Function ImportProcedures(AProcedures : TDDProcedureDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; virtual;
    // Fill AList with the names of the exceptions, returns the count
    Function GetExceptionList(AList : TStrings) : Integer; virtual;
    // Import the exceptions named in AList, returns the number imported
    Function ImportExceptions(AExceptions : TDDExceptionDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; virtual;
    // Fill AList with the names of the roles, returns the count
    Function GetRoleList(AList : TStrings) : Integer; virtual;
    // Import the roles named in AList, returns the number imported
    Function ImportRoles(ARoles : TDDRoleDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; virtual;
    // Import the grants on the objects named in AList, all grants if AList is Nil or empty
    Function ImportGrants(AGrants : TDDGrantDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; virtual;
    // Fill AList with the names of the schemas, returns the count
    Function GetSchemaList(AList : TStrings) : Integer; virtual;
    // Import the schemas named in AList, returns the number imported
    Function ImportSchemas(ASchemas : TDDSchemaDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; virtual;
    // Fill AList with the names of the user types, returns the count
    Function GetUserTypeList(AList : TStrings) : Integer; virtual;
    // Import the user types named in AList, returns the number imported
    Function ImportUserTypes(AUserTypes : TDDUserTypeDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; virtual;

    // Override depending on capabilities
    Procedure CreateTable(Table : TDDTableDef); virtual;
    // Should not open the dataset.
    Function ViewTable(Const TableName: String; DatasetOwner : TComponent) : TDataset; virtual;
    // Run a non-select query. If possible, returns the number of modified records.
    Function RunQuery(SQL : String) : Integer; Virtual; overload;
    // Run a non-select query. If possible, apply parameters and returns the number of modified records.
    Function RunQuery(SQL : String; Params : TParams) : Integer; virtual; overload;
    // Apply parameters to a dataset, if possible
    Procedure ApplyParams(DS : TDataset; Params : TParams); virtual;
    // Create a select query TDataset. Do not open the resulting dataset.
    Function CreateQuery(SQL : String; DatasetOwner : TComponent) : TDataset; Virtual;
    // Assign a select query and open the resulting dataset.
    Procedure SetQueryStatement(SQL : String; AQuery : TDataset); Virtual;
    // Get table index defs. Return number of defs (if ecTableIndexes in capabilities)
    Function GetTableIndexDefs(ATableName : String; Defs : TDDIndexDefs) : integer ;virtual;
    // Override if a better implementation exists.
    Function CreateSQLEngine : TFPDDSQLEngine; virtual;
    Property OnProgress : TDDProgressEvent Read FOnProgress Write FOnProgress;
    Property ConnectString : String Read FConnectString;
    Property Connected : Boolean Read FConnected Write FConnected;
    // Object kinds being imported; set by ImportDatadict, used by the Import methods
    Property ImportOptions : TDDImportOptions Read FImportOptions Write FImportOptions;
    // Version of the server the engine is connected or attached to; empty when not connected
    Property ServerVersion : String Read GetServerVersion;
  end;
  TFPDDEngineClass = Class of TFPDDEngine;


  EDataDict = Class(Exception);

Const
  // Ini format version written by SaveToIni
  DDFormatVersion = 2;
  AllImportOptions = [Low(TDDImportOption)..High(TDDImportOption)];
  DefaultImportOptions = AllImportOptions - [ioSystemObjects];
  AllEngineCapabilities = [Low(TFPDDEngineCapability)..High(TFPDDEngineCapability)];

// Register an SQL engine class under a dialect name, replacing an existing registration
Procedure RegisterSQLDialect(const AName : String; AClass : TFPDDSQLEngineClass);
// Remove the registration of a dialect name
Procedure UnRegisterSQLDialect(const AName : String);
// SQL engine class registered for a dialect name, Nil if unknown
Function FindSQLDialect(const AName : String) : TFPDDSQLEngineClass;
// Create an SQL engine for a dialect name, raises EDataDict if unknown
Function CreateSQLDialectEngine(const AName : String) : TFPDDSQLEngine;
// Fill AList with the sorted registered dialect names, returns the count
Function GetSQLDialectList(AList : TStrings) : Integer;
// Escape backslash, CR and LF in text stored in an ini value
Function EscapeDDText(const S : String) : String;
// Reverse of EscapeDDText
Function UnescapeDDText(const S : String) : String;

Procedure RegisterDictionaryEngine(AEngine :TFPDDEngineClass);
Function IsDictionaryEngineRegistered(AEngine :TFPDDEngineClass) : boolean;
Procedure RegisterConnectionStringCallback(Const AName: String; CallBack : TGetConnectionEvent);
Procedure UnRegisterDictionaryEngine(AEngine :TFPDDEngineClass);
Function  GetDictionaryEngineList(List : TStrings) : Integer;
Function  GetDictionaryEngineInfo(Const AName : String; out ADescription,ADBType: String; out ACapabilities : TFPDDEngineCapabilities) : boolean;
Function  CreateDictionaryEngine(const AName : String; AOWner : TComponent) : TFPDDEngine;
Function IndexOptionsToString (Options : TIndexOptions) : String;

Var
  DefaultDDExt : String = '.fpd';

  // Default values for SQL Engine properties.

  DefaultSQLEngineOptions : TSQLEngineOptions
                          = [eoLineFeedAfterField,eoUseOldInWhereParams,
                             eoAndTermsInBrackets,eoLineFeedAfterAndTerm];

  DefaultSQLEngineIndent     : Integer = 2;
  DefaultSQLEngineLineLength : Integer = 72;
  DefaultSQLTerminatorChar   : Char = ';';
  DefaultSQLFieldQuoteChar   : Char = '"';

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses System.TypInfo;
{$ELSE FPC_DOTTEDUNITS}
uses typinfo;
{$ENDIF FPC_DOTTEDUNITS}

{ ---------------------------------------------------------------------
  Constants, not to be localized
  ---------------------------------------------------------------------}

Const
  // Datadict saving
  SDataDict                 = 'FPDataDict';
  KeyDataDictName           = 'DataDictName';
  KeyFormatVersion          = 'FormatVersion';
  KeySourceDialect          = 'SourceDialect';
  KeySourceVersion          = 'SourceVersion';
  SDataDictSchemas          = SDataDict+'_Schemas';
  SDataDictViews            = SDataDict+'_Views';
  SDataDictProcedures       = SDataDict+'_Procedures';
  SDataDictTriggers         = SDataDict+'_Triggers';
  SDataDictExceptions       = SDataDict+'_Exceptions';
  SDataDictRoles            = SDataDict+'_Roles';
  SDataDictGrants           = SDataDict+'_Grants';
  SDataDictUserTypes        = SDataDict+'_UserTypes';

  // Tables Saving
  SDataDictTables           = SDataDict+'_Tables';
  KeyTableName              = 'TableName';
  KeyPrimaryKeyConstraint   = 'PrimaryKeyConstraint';
  KeySchemaName             = 'SchemaName';
  KeyComment                = 'Comment';
  KeyTemporary              = 'Temporary';
  SCheckSuffix              = '_CheckConstraints';
  SCheckPrefix              = '_Check';
  SUniqueSuffix             = '_UniqueConstraints';
  SUniquePrefix             = '_Unique';
  SParamSuffix              = '_Params';
  SParamPrefix              = '_Param';

  // Fields Saving
  SFieldSuffix              = '_Fields';
  KeyAlignMent              = 'AlignMent';
  KeyCustomConstraint       = 'CustomConstraint';
  KeyConstraintErrorMessage = 'ConstraintErrorMessage';
  KeyDBDefault              = 'DBDefault';
  KeyDefaultExpression      = 'DefaultExpression';
  KeyDisplayLabel           = 'DisplayLabel';
  KeyDisplayWidth           = 'DisplayWidth';
  KeyFieldName              = 'FieldName';
  KeyDomainName             = 'DomainName';
  KeyConstraint             = 'Constraint';
  KeyReadOnly               = 'ReadOnly';
  KeyRequired               = 'Required';
  KeyVisible                = 'Visible';
  KeySize                   = 'Size';
  KeyPrecision              = 'Precision';
  KeyFieldType              = 'FieldType';
  KeyHint                   = 'Hint';
  KeyProviderFlags          = 'Providerflags';
  KeyDBTypeName             = 'DBTypeName';
  KeyIdentityKind           = 'IdentityKind';
  KeyIdentityStart          = 'IdentityStart';
  KeyIdentityIncrement      = 'IdentityIncrement';
  KeySequenceName           = 'SequenceName';
  KeyComputedExpression     = 'ComputedExpression';
  KeyComputedStored         = 'ComputedStored';
  KeyCollation              = 'Collation';
  KeyCharacterSet           = 'CharacterSet';

  // Index saving (new keys)
  KeyWhereClause            = 'WhereClause';
  KeyIndexMethod            = 'IndexMethod';
  KeyConstraintName         = 'ConstraintName';
  KeyIncludedFields         = 'IncludedFields';

  // Foreign key saving (new keys)
  KeyOnDelete               = 'OnDelete';
  KeyOnUpdate               = 'OnUpdate';
  KeyDeferrable             = 'Deferrable';
  KeyMatchType              = 'MatchType';

  // Sequence saving (new keys)
  KeyMinValue               = 'MinValue';
  KeyMaxValue               = 'MaxValue';
  KeyCycle                  = 'Cycle';
  KeyCacheSize              = 'CacheSize';
  KeyOwnedByTable           = 'OwnedByTable';
  KeyOwnedByField           = 'OwnedByField';
  KeyDataType               = 'DataType';

  // Index saving
  SIndexSuffix              = '_Indices';
  KeyExpression             = 'Expression';
  KeyFields                 = 'Fields';
  KeyCaseInsFields          = 'CaseInsFields';
  KeyDescFields             = 'DescFields';
  KeySource                 = 'Source';
  KeyOptions                = 'Options';

  // Foreign key Saving
  SKeySuffix                = '_FOREIGNKEYS';
  KeyKeyFields              = 'KeyFields';
  KeyKeyName                = 'KeyName';
  KeyReferencesTable        = 'ReferencesTable';
  KeyReferencedFields       = 'ReferencedFields';

  // Sequence saving
  SDatadictSequences        = SDataDict+'_Sequences';
  KeyStartValue             = 'StartValue';
  KeyIncrement              = 'Increment';
  KeyCurrentValue           = 'CurrentValue';

  // Domain saving
  SDataDictDomains          = SDataDict+'_Domains';
  KeyCheckConstraint        = 'Constraint';

  // SQL Keywords
  SSelect      = 'SELECT';
  SFrom        = 'FROM';
  SWhere       = 'WHERE';
  SInsertInto  = 'INSERT INTO';
  SUpdate      = 'UPDATE';
  SSet         = 'SET';
  SDeleteFrom  = 'DELETE FROM';
  SAnd         = 'AND';
  SOLD         = 'OLD';
  SValues      = 'VALUES';
  SCreateTable = 'CREATE TABLE';
  SNotNull     = 'NOT NULL';
  SDefault     = 'DEFAULT';
  SCheck       = 'CHECK';  // Check constraint
  SPrimaryKey  = 'PRIMARY KEY';
  SConstraint  = 'CONSTRAINT';

  SQLFieldTypes : Array[TFieldType] of string = (
    '', 'VARCHAR', 'SMALLINT', 'INT', 'INT',
    'BOOLEAN', 'FLOAT', 'DECIMAL(18,4)','DECIMAL','DATE', 'TIME', 'TIMESTAMP',
    'BINARY', 'VARBINARY', 'INT', 'BLOB', 'CLOB', 'BLOB', 'CLOB',
    '', '', '', '', 'CHAR',
    'VARCHAR', 'BIGINT', '', '', '',
    '', '', '', '', '',
    '', 'CHAR(38)', 'TIMESTAMP', 'DECIMAL','CHAR','CLOB',
    '', '', 'BIGINT', 'SMALLINT', 'SMALLINT', 'FLOAT','REAL','');

{ ---------------------------------------------------------------------
  Constants which can be localized
  ---------------------------------------------------------------------}

Resourcestring
  SErrFieldNotFound           = '"%s": Field "%s" not found.';
  SErrIndexNotFound           = '"%s": Index "%s" not found.';
  SErrTableNotFound           = 'Table "%s" not found.';
  SErrDuplicateTableName      = 'Duplicate table name: "%s"';
  SErrDuplicateFieldName      = '"%s": Duplicate field name: "%s"';
  SNewTable                   = 'NewTable';
  SNewField                   = 'NewField';
  SErrNoFileName              = 'No filename given for save';
  SErrNotRegistering          = 'Not registering data dictionary engine "%s": %s';
  SErrNoEngineCapabilities    = 'It reports no capabilities.';
  SErrNoEngineDBType          = 'It reports no database type';
  SErrNoEngineDescription     = 'It reports no description';
  SErrUnknownEngine           = 'Unknown datadictionary: "%s"';
  SErrMissingTableDef         = 'Cannot perform this operation without tabledef.';
  SErrFieldTypeNotSupported   = 'Field type "%s" is not supported in this SQL dialect';
  SErrNoConnectionDialog      = 'No connection dialog registered for data dictionary engine "%s".';
  SDDImportingTable           = 'Importing table definition for table "%s"';
  SErrCreateTableNotSupported = 'Creating tables is not supported by the "%s" engine.';
  SErrViewTableNotSupported   = 'Viewing tables is not supported by the "%s" engine.';
  SErrRunQueryNotSupported    = 'Running queries is not supported by the "%s" engine.';
  SErrOpenQueryNotSupported   = 'Running and opening SELECT queries is not supported by the "%s" engine.';
  SErrApplyParamsNotSupported = 'Cannot apply parameters to a dataset in engine "%s".';
  SErrSetQueryStatementNotSupported = 'Setting the SQL statement is not supported by the "%s" engine.';
  SErrGetTableIndexDefsNotSupported = 'Getting index definitions of a table is not supported by the "%s" engine.';
  SSavingFieldsFrom           = 'Saving fields from %s';
  SLoadingFieldsFrom          = 'Loading fields from %s';
  SWarnFieldNotFound          = 'Could not find field "%s".';
  SLogFieldFoundIn            = 'Field "%s" found in table "%s".';
  SErrSequenceNotFound        = 'Sequence "%s" not found.';
  SErrDuplicateSequence       = 'Duplicate sequence name: "%s"';
  SErrDuplicateDomain         = 'Duplicate domain name: "%s"';
  SErrDomainNotFound          = 'Domain "%s" not found.';
  SErrNoDataDict              = '%s : No data dictionary available';
  SErrResolveDomain           = 'Cannot resolve domain';
  SErrObjectNotFound          = '%s "%s" not found.';
  SErrDuplicateObject         = 'Duplicate %s name: "%s"';
  SErrForeignKeyNotFound      = '"%s": Foreign key "%s" not found.';
  SErrDuplicateForeignKey     = '"%s": Duplicate foreign key name: "%s"';
  SErrUnknownSQLDialect       = 'Unknown SQL dialect: "%s"';
  SErrAmbiguousName           = '%s name "%s" is ambiguous: it exists in more than one schema.';
  SKindTable                  = 'Table';
  SKindSequence               = 'Sequence';
  SKindDomain                 = 'Domain';

Const
  SNewSequence                = 'NewSequence';
  SNewDomain                  = 'NewDomain';
  SKindCheck                  = 'Check';
  SKindUnique                 = 'Unique';
  SKindSchema                 = 'Schema';
  SKindView                   = 'View';
  SKindParam                  = 'Param';
  SKindProcedure              = 'Procedure';
  SKindTrigger                = 'Trigger';
  SKindException              = 'Exception';
  SKindRole                   = 'Role';
  SKindGrant                  = 'Grant';
  SKindUserType               = 'UserType';

Const
  SIndexOptionPrimary         = 'Primary key';
  SIndexOptionUnique          = 'Unique';
  SIndexOptionDescending      = 'Descending';
  SIndexOptionCaseInsensitive = 'Case insensitive';
  SIndexOptionExpression      = 'Expression';
  SIndexOptionNonMaintained   = 'Not maintained';

Const
  IndexOptionNames : Array [TIndexOption] of String
                   = (SIndexOptionPrimary, SIndexOptionUnique,
                      SIndexOptionDescending, SIndexOptionCaseInsensitive,
                      SIndexOptionExpression, SIndexOptionNonMaintained);

{ ---------------------------------------------------------------------
  Dictionary Engine registration
  ---------------------------------------------------------------------}

Var
  DDEngines : TStringList = nil;

Type

  { TEngineRegistration }

  TEngineRegistration = Class(TObject)
  Private
    FEngine : TFPDDEngineClass;
    FCallBack : TGetConnectionEvent;
  Public
    Constructor Create(AEngine : TFPDDEngineClass);
  end;

{ TEngineRegistration }

constructor TEngineRegistration.Create(AEngine: TFPDDEngineClass);
begin
  FEngine:=AEngine;
end;

procedure RegisterDictionaryEngine(AEngine: TFPDDEngineClass);
begin
  If (AEngine.EngineCapabilities=[]) then
     Raise EDataDict.CreateFmt(SErrNotRegistering,[AEngine.ClassName,SErrNoEngineCapabilities]);
  If (AEngine.DBType='') then
     Raise EDataDict.CreateFmt(SErrNotRegistering,[AEngine.ClassName,SErrNoEngineDBType]);
  If (AEngine.Description='') then
     Raise EDataDict.CreateFmt(SErrNotRegistering,[AEngine.ClassName,SErrNoEngineDescription]);
  If not assigned(DDEngines) then
    begin
    DDEngines:=TStringList.Create;
    DDEngines.Sorted:=true;
    DDEngines.Duplicates:=dupError;
    end;
  DDEngines.AddObject(Aengine.ClassName,TEngineRegistration.Create(AEngine));
end;


procedure UnRegisterDictionaryEngine(AEngine: TFPDDEngineClass);

Var
  I : Integer;

begin
  If Assigned(DDEngines) then
    begin
    I:=DDEngines.IndexOf(Aengine.ClassName);
    If (i<>-1) then
      begin
      DDEngines.Objects[i].Free;
      DDEngines.Delete(i);
      end;
    if (DDEngines.Count=0) then
      FreeAndNil(DDEngines);
    end;
end;

function GetDictionaryEngineList(List: TStrings): Integer;
begin
  If Not Assigned(DDEngines) then
    Result:=0
  else
    begin
    If Assigned(List) then
      List.Text:=DDEngines.Text;
    Result:=DDEngines.Count;
    end;
end;

Function IndexOfDDEngine(Const AName: String) : Integer;

begin
  If Assigned(DDEngines) then
    Result:=DDEngines.IndexOf(AName)
  else
    Result:=-1;
end;

Function FindEngineRegistration(Const AName : String) : TEngineRegistration;

Var
   I : integer;

begin
  I:=IndexOfDDEngine(AName);
  if (I<>-1) then
    Result:=TEngineRegistration(DDEngines.Objects[i])
  else
    Result:=Nil;
end;

Function GetEngineRegistration(Const AName : String) : TEngineRegistration;

begin
  Result:=FindEngineRegistration(AName);
  If (Result=Nil) then
    Raise EDataDict.CreateFmt(SErrUnknownEngine,[AName]);
end;

Function FindDictionaryClass(Const AName : String) : TFPDDEngineClass;

Var
   R : TEngineRegistration;

begin
  R:=FindEngineRegistration(AName);
  If (R=Nil) then
    Result:=Nil
  else
    Result:=R.FEngine;
end;

Function GetDictionaryClass(Const AName : String) : TFPDDEngineClass;

begin
  Result:=GetEngineRegistration(AName).FEngine;
end;

function IsDictionaryEngineRegistered(AEngine: TFPDDEngineClass): boolean;

Var
  I : Integer;

begin
  Result:=Assigned(DDEngines);
  If Result then
    begin
    Result:=False;
    I:=0;
    While (Not Result) and (I<DDEngines.Count) do
      begin
      Result:=(TEngineRegistration(DDEngines.Objects[i]).FEngine=AEngine);
      inc(I);
      end;
    end;
end;

procedure RegisterConnectionStringCallback(Const AName : String;
  CallBack: TGetConnectionEvent);
begin
  GetEngineRegistration(AName).FCallBack:=CallBack;
end;

function GetEngineConnectionStringCallBack(Const AName : String) : TGetConnectionEvent;

begin
  Result:=GetEngineRegistration(AName).FCallBack;
end;

Function  GetDictionaryEngineInfo(Const AName : String; out ADescription,ADBType: String;out ACapabilities : TFPDDEngineCapabilities) : boolean;

Var
  DDEC : TFPDDEngineClass;

begin
  DDEC:=FindDictionaryClass(AName);
  Result:=DDEC<>Nil;
  If Result then
    begin
    ADescription:=DDEC.Description;
    ADBType:=DDEC.DBType;
    ACapabilities:=DDEC.EngineCapabilities;
    end;
end;

function CreateDictionaryEngine(const AName: String; AOWner : TComponent): TFPDDEngine;

begin
  Result:=GetDictionaryClass(AName).Create(AOwner);
end;

function IndexOptionsToString(Options: TIndexOptions): String;

Var
  IO : TIndexOption;

begin
  Result:='';
  For IO:=Low(TIndexOption) to High(TIndexOption) do
    If IO in Options then
      begin
      If (Result<>'') then
        Result:=Result+',';
      Result:=Result+IndexOptionNames[IO];
      end;
end;

{ ---------------------------------------------------------------------
  SQL dialect registration
  ---------------------------------------------------------------------}

Var
  DDSQLDialects : TStringList = nil;

procedure RegisterSQLDialect(const AName: String; AClass: TFPDDSQLEngineClass);

Var
  lIdx : Integer;

begin
  If not Assigned(DDSQLDialects) then
    begin
    DDSQLDialects:=TStringList.Create;
    DDSQLDialects.Sorted:=True;
    DDSQLDialects.CaseSensitive:=False;
    end;
  lIdx:=DDSQLDialects.IndexOf(AName);
  if lIdx=-1 then
    DDSQLDialects.AddObject(AName,TObject(AClass))
  else
    DDSQLDialects.Objects[lIdx]:=TObject(AClass);
end;


procedure UnRegisterSQLDialect(const AName: String);

Var
  lIdx : Integer;

begin
  If not Assigned(DDSQLDialects) then
    Exit;
  lIdx:=DDSQLDialects.IndexOf(AName);
  if lIdx<>-1 then
    DDSQLDialects.Delete(lIdx);
end;


function FindSQLDialect(const AName: String): TFPDDSQLEngineClass;

Var
  lIdx : Integer;

begin
  Result:=Nil;
  If not Assigned(DDSQLDialects) then
    Exit;
  lIdx:=DDSQLDialects.IndexOf(AName);
  if lIdx<>-1 then
    Result:=TFPDDSQLEngineClass(DDSQLDialects.Objects[lIdx]);
end;


function CreateSQLDialectEngine(const AName: String): TFPDDSQLEngine;

Var
  lClass : TFPDDSQLEngineClass;

begin
  lClass:=FindSQLDialect(AName);
  if lClass=Nil then
    Raise EDataDict.CreateFmt(SErrUnknownSQLDialect,[AName]);
  Result:=lClass.Create;
end;


function GetSQLDialectList(AList: TStrings): Integer;

Var
  I : Integer;

begin
  Result:=0;
  if Assigned(AList) then
    AList.Clear;
  If not Assigned(DDSQLDialects) then
    Exit;
  if Assigned(AList) then
    For I:=0 to DDSQLDialects.Count-1 do
      AList.Add(DDSQLDialects[I]);
  Result:=DDSQLDialects.Count;
end;


{ ---------------------------------------------------------------------
  Ini text escaping
  ---------------------------------------------------------------------}

threadvar
  // Format version of the file being loaded; 0 when not loading a dictionary file
  GLoadFormatVersion : Integer;

function EscapeDDText(const S: String): String;

Var
  I : Integer;

begin
  Result:='';
  For I:=1 to Length(S) do
    case S[I] of
      '\' : Result:=Result+'\\';
      #10 : Result:=Result+'\n';
      #13 : Result:=Result+'\r';
    else
      Result:=Result+S[I];
    end;
end;


function UnescapeDDText(const S: String): String;

Var
  I,L : Integer;

begin
  Result:='';
  L:=Length(S);
  I:=1;
  While I<=L do
    begin
    if (S[I]='\') and (I<L) and (S[I+1] in ['\','n','r']) then
      begin
      case S[I+1] of
        '\' : Result:=Result+'\';
        'n' : Result:=Result+#10;
        'r' : Result:=Result+#13;
      end;
      Inc(I,2);
      end
    else
      begin
      Result:=Result+S[I];
      Inc(I);
      end;
    end;
end;


// Write a string value, escaped.
procedure WriteText(Ini : TCustomIniFile; const ASection, AKey, AValue : String);

begin
  Ini.WriteString(ASection,AKey,EscapeDDText(AValue));
end;


// Read a string value, unescaped unless a version 1 file is being loaded.
function ReadText(Ini : TCustomIniFile; const ASection, AKey, ADefault : String) : String;

begin
  if not Ini.ValueExists(ASection,AKey) then
    Exit(ADefault);
  Result:=Ini.ReadString(ASection,AKey,ADefault);
  if (GLoadFormatVersion=0) or (GLoadFormatVersion>=2) then
    Result:=UnescapeDDText(Result);
end;


// Write an enumerated value by name.
procedure WriteEnum(Ini : TCustomIniFile; const ASection, AKey : String; ATypeInfo : PTypeInfo; AValue : Integer);

begin
  Ini.WriteString(ASection,AKey,GetEnumName(ATypeInfo,AValue));
end;


// Read an enumerated value by name, ADefault if absent or unknown.
function ReadEnum(Ini : TCustomIniFile; const ASection, AKey : String; ATypeInfo : PTypeInfo; ADefault : Integer) : Integer;

begin
  Result:=GetEnumValue(ATypeInfo,Ini.ReadString(ASection,AKey,''));
  if Result<0 then
    Result:=ADefault;
end;


// Write the published simple properties of AObject.
procedure SavePublishedToIni(AObject : TObject; Ini : TCustomIniFile; const ASection : String);

Var
  lList : PPropList;
  lCount,I : Integer;
  lInfo : PPropInfo;
  lObj : TObject;

begin
  lCount:=GetPropList(AObject,lList);
  try
    For I:=0 to lCount-1 do
      begin
      lInfo:=lList^[I];
      case lInfo^.PropType^.Kind of
        tkAString,tkSString,tkLString,tkUString :
          WriteText(Ini,ASection,lInfo^.Name,GetStrProp(AObject,lInfo));
        tkInteger :
          Ini.WriteInteger(ASection,lInfo^.Name,GetOrdProp(AObject,lInfo));
        tkInt64 :
          Ini.WriteInt64(ASection,lInfo^.Name,GetInt64Prop(AObject,lInfo));
        tkBool :
          Ini.WriteBool(ASection,lInfo^.Name,GetOrdProp(AObject,lInfo)<>0);
        tkEnumeration :
          Ini.WriteString(ASection,lInfo^.Name,GetEnumProp(AObject,lInfo));
        tkSet :
          Ini.WriteString(ASection,lInfo^.Name,GetSetProp(AObject,lInfo,False));
        tkClass :
          begin
          lObj:=GetObjectProp(AObject,lInfo);
          if lObj is TStrings then
            WriteText(Ini,ASection,lInfo^.Name,TStrings(lObj).Text);
          end;
      else
        ;
      end;
      end;
  finally
    FreeMem(lList);
  end;
end;


// Read the published simple properties of AObject; absent keys keep the current value.
procedure LoadPublishedFromIni(AObject : TObject; Ini : TCustomIniFile; const ASection : String);

Var
  lList : PPropList;
  lCount,I,lOrd : Integer;
  lInfo : PPropInfo;
  lObj : TObject;
  lName : String;

begin
  lCount:=GetPropList(AObject,lList);
  try
    For I:=0 to lCount-1 do
      begin
      lInfo:=lList^[I];
      lName:=lInfo^.Name;
      if not Ini.ValueExists(ASection,lName) then
        Continue;
      case lInfo^.PropType^.Kind of
        tkAString,tkSString,tkLString,tkUString :
          SetStrProp(AObject,lInfo,ReadText(Ini,ASection,lName,''));
        tkInteger :
          SetOrdProp(AObject,lInfo,Ini.ReadInteger(ASection,lName,GetOrdProp(AObject,lInfo)));
        tkInt64 :
          SetInt64Prop(AObject,lInfo,Ini.ReadInt64(ASection,lName,GetInt64Prop(AObject,lInfo)));
        tkBool :
          SetOrdProp(AObject,lInfo,Ord(Ini.ReadBool(ASection,lName,GetOrdProp(AObject,lInfo)<>0)));
        tkEnumeration :
          begin
          lOrd:=GetEnumValue(lInfo^.PropType,Ini.ReadString(ASection,lName,''));
          if lOrd>=0 then
            SetOrdProp(AObject,lInfo,lOrd);
          end;
        tkSet :
          SetSetProp(AObject,lInfo,Ini.ReadString(ASection,lName,''));
        tkClass :
          begin
          lObj:=GetObjectProp(AObject,lInfo);
          if lObj is TStrings then
            TStrings(lObj).Text:=ReadText(Ini,ASection,lName,'');
          end;
      else
        ;
      end;
      end;
  finally
    FreeMem(lList);
  end;
end;


// Copy the published simple properties of ASource to ADest, which have the same class.
procedure AssignPublished(ASource, ADest : TObject);

Var
  lList : PPropList;
  lCount,I : Integer;
  lInfo : PPropInfo;
  lSrc,lDest : TObject;

begin
  lCount:=GetPropList(ASource,lList);
  try
    For I:=0 to lCount-1 do
      begin
      lInfo:=lList^[I];
      if lInfo^.PropType^.Kind=tkClass then
        begin
        lSrc:=GetObjectProp(ASource,lInfo);
        lDest:=GetObjectProp(ADest,lInfo);
        if (lSrc is TStrings) and (lDest is TStrings) then
          TStrings(lDest).Assign(TStrings(lSrc));
        Continue;
        end;
      if lInfo^.SetProc=Nil then
        Continue;
      case lInfo^.PropType^.Kind of
        tkAString,tkSString,tkLString,tkUString :
          SetStrProp(ADest,lInfo,GetStrProp(ASource,lInfo));
        tkInteger,tkBool,tkEnumeration,tkSet,tkChar,tkWChar :
          SetOrdProp(ADest,lInfo,GetOrdProp(ASource,lInfo));
        tkInt64,tkQWord :
          SetInt64Prop(ADest,lInfo,GetInt64Prop(ASource,lInfo));
        tkFloat :
          SetFloatProp(ADest,lInfo,GetFloatProp(ASource,lInfo));
      else
        ;
      end;
      end;
  finally
    FreeMem(lList);
  end;
end;


{ ---------------------------------------------------------------------
  Schema-qualified names
  ---------------------------------------------------------------------}

// Split AName at the first dot into schema and object name; False if there is no dot.
function DDSplitQualifiedName(const AName : String; out ASchema, AObject : String) : Boolean;

Var
  P : Integer;

begin
  P:=Pos('.',AName);
  Result:=(P>1) and (P<Length(AName));
  if Result then
    begin
    ASchema:=Copy(AName,1,P-1);
    AObject:=Copy(AName,P+1,Length(AName)-P);
    end
  else
    begin
    ASchema:='';
    AObject:=AName;
    end;
end;


// True if items of AClass belong to a schema.
function DDClassHasSchema(AClass : TCollectionItemClass) : Boolean;

begin
  Result:=AClass.InheritsFrom(TDDTableDef) or AClass.InheritsFrom(TDDSequenceDef)
          or AClass.InheritsFrom(TDDDomainDef) or AClass.InheritsFrom(TDDViewDef)
          or AClass.InheritsFrom(TDDProcedureDef) or AClass.InheritsFrom(TDDUserTypeDef);
end;


// Name and schema of a dictionary item; the schema is empty for items without one.
procedure DDItemNameAndSchema(AItem : TCollectionItem; out AName, ASchema : String);

begin
  ASchema:='';
  if AItem is TDDTableDef then
    begin
    AName:=TDDTableDef(AItem).TableName;
    ASchema:=TDDTableDef(AItem).SchemaName;
    end
  else if AItem is TDDSequenceDef then
    begin
    AName:=TDDSequenceDef(AItem).SequenceName;
    ASchema:=TDDSequenceDef(AItem).SchemaName;
    end
  else if AItem is TDDDomainDef then
    begin
    AName:=TDDDomainDef(AItem).DomainName;
    ASchema:=TDDDomainDef(AItem).SchemaName;
    end
  else if AItem is TDDViewDef then
    begin
    AName:=TDDViewDef(AItem).ViewName;
    ASchema:=TDDViewDef(AItem).SchemaName;
    end
  else if AItem is TDDProcedureDef then
    begin
    AName:=TDDProcedureDef(AItem).ProcedureName;
    ASchema:=TDDProcedureDef(AItem).SchemaName;
    end
  else if AItem is TDDUserTypeDef then
    begin
    AName:=TDDUserTypeDef(AItem).TypeName;
    ASchema:=TDDUserTypeDef(AItem).SchemaName;
    end
  else if AItem is TDDObjectDef then
    AName:=TDDObjectDef(AItem).ObjectName
  else
    AName:='';
end;


// Set the schema of a dictionary item that has one.
procedure DDSetItemSchema(AItem : TCollectionItem; const ASchema : String);

begin
  if AItem is TDDTableDef then
    TDDTableDef(AItem).SchemaName:=ASchema
  else if AItem is TDDSequenceDef then
    TDDSequenceDef(AItem).SchemaName:=ASchema
  else if AItem is TDDDomainDef then
    TDDDomainDef(AItem).SchemaName:=ASchema
  else if AItem is TDDViewDef then
    TDDViewDef(AItem).SchemaName:=ASchema
  else if AItem is TDDProcedureDef then
    TDDProcedureDef(AItem).SchemaName:=ASchema
  else if AItem is TDDUserTypeDef then
    TDDUserTypeDef(AItem).SchemaName:=ASchema;
end;


// Schema.Name of a dictionary item, or Name when it has no schema.
function DDQualifiedItemName(AItem : TCollectionItem) : String;

Var
  lSchema : String;

begin
  DDItemNameAndSchema(AItem,Result,lSchema);
  if lSchema<>'' then
    Result:=lSchema+'.'+Result;
end;


// Ini section name of a dictionary item: escaped schema, a dot and the name, or the name alone.
function DDItemSectionName(AItem : TCollectionItem) : String;

Var
  lSchema : String;

begin
  DDItemNameAndSchema(AItem,Result,lSchema);
  if lSchema<>'' then
    Result:=EscapeDDText(lSchema)+'.'+Result;
end;


// Name part of a section name written by DDItemSectionName for an item in schema ASchema.
function DDSectionObjectName(const ASection, ASchema : String) : String;

Var
  lPrefix : String;

begin
  Result:=ASection;
  if ASchema='' then
    Exit;
  lPrefix:=EscapeDDText(ASchema)+'.';
  if Copy(Result,1,Length(lPrefix))=lPrefix then
    Delete(Result,1,Length(lPrefix));
end;


// Index of the item with exactly schema ASchema and name AName, skipping AExclude; -1 if not found.
function DDIndexOfExactItem(ACollection : TCollection; const ASchema, AName : String; AExclude : TCollectionItem) : Integer;

Var
  lName,lSchema : String;

begin
  Result:=0;
  While (Result<ACollection.Count) do
    begin
    if ACollection.Items[Result]<>AExclude then
      begin
      DDItemNameAndSchema(ACollection.Items[Result],lName,lSchema);
      if (CompareText(lName,AName)=0) and (CompareText(lSchema,ASchema)=0) then
        Exit;
      end;
    Inc(Result);
    end;
  Result:=-1;
end;


// Index of the item named AName (Schema.Name or a bare name unique across schemas).
// AAmbiguous is set when a bare name exists in more than one schema; the result is then -1.
function DDIndexOfSchemaItem(ACollection : TCollection; const AName : String; out AAmbiguous : Boolean) : Integer;

Var
  lSchema,lObject,lName,lItemSchema,lFirstSchema : String;
  I : Integer;

begin
  AAmbiguous:=False;
  if DDSplitQualifiedName(AName,lSchema,lObject) then
    begin
    Result:=DDIndexOfExactItem(ACollection,lSchema,lObject,Nil);
    if Result<>-1 then
      Exit;
    end;
  Result:=-1;
  lFirstSchema:='';
  For I:=0 to ACollection.Count-1 do
    begin
    DDItemNameAndSchema(ACollection.Items[I],lName,lItemSchema);
    if CompareText(lName,AName)=0 then
      if Result=-1 then
        begin
        Result:=I;
        lFirstSchema:=lItemSchema;
        end
      else if CompareText(lFirstSchema,lItemSchema)<>0 then
        begin
        AAmbiguous:=True;
        Exit(-1);
        end;
    end;
end;


// Index of an item by schema-aware name in ACollection, -1 if not found or ambiguous.
function DDIndexOfSchemaItem(ACollection : TCollection; const AName : String) : Integer;

Var
  lAmbiguous : Boolean;

begin
  Result:=DDIndexOfSchemaItem(ACollection,AName,lAmbiguous);
end;


// Item by schema-aware name; raises EDataDict with AKind in the message when not found or ambiguous.
function DDSchemaItemByName(ACollection : TCollection; const AName, AKind, ANotFoundFmt : String) : TCollectionItem;

Var
  I : Integer;
  lAmbiguous : Boolean;

begin
  I:=DDIndexOfSchemaItem(ACollection,AName,lAmbiguous);
  if lAmbiguous then
    Raise EDataDict.CreateFmt(SErrAmbiguousName,[AKind,AName]);
  if I=-1 then
    Raise EDataDict.CreateFmt(ANotFoundFmt,[AName]);
  Result:=ACollection.Items[I];
end;


{ ---------------------------------------------------------------------
  Named object helpers
  ---------------------------------------------------------------------}

// Index of the TDDObjectDef with name AName in ACollection, -1 if not found.
function DDIndexOfObject(ACollection : TCollection; const AName : String) : Integer;

begin
  if DDClassHasSchema(ACollection.ItemClass) then
    Exit(DDIndexOfSchemaItem(ACollection,AName));
  Result:=ACollection.Count-1;
  While (Result>=0) and (CompareText(TDDObjectDef(ACollection.Items[Result]).ObjectName,AName)<>0) do
    Dec(Result);
end;


// Add a TDDObjectDef to ACollection; an empty name becomes 'New'+AKindName+N.
function DDAddObject(ACollection : TCollection; const AName, AKindName : String; AllowDuplicate : Boolean) : TDDObjectDef;

Var
  lName,lSchema : String;
  I : Integer;
  lHasSchema,lExists : Boolean;

begin
  lName:=AName;
  lSchema:='';
  lHasSchema:=DDClassHasSchema(ACollection.ItemClass);
  if (lName='') then
    begin
    I:=0;
    Repeat
      Inc(I);
      lName:='New'+AKindName+IntToStr(I);
    Until DDIndexOfObject(ACollection,lName)=-1;
    end
  else if not AllowDuplicate then
    begin
    if lHasSchema then
      begin
      DDSplitQualifiedName(AName,lSchema,lName);
      lExists:=DDIndexOfExactItem(ACollection,lSchema,lName,Nil)<>-1;
      end
    else
      lExists:=DDIndexOfObject(ACollection,lName)<>-1;
    if lExists then
      Raise EDataDict.CreateFmt(SErrDuplicateObject,[AKindName,AName]);
    end
  else if lHasSchema then
    DDSplitQualifiedName(AName,lSchema,lName);
  Result:=ACollection.Add as TDDObjectDef;
  Result.ObjectName:=lName;
  if lSchema<>'' then
    DDSetItemSchema(Result,lSchema);
end;


// Remove the TDDObjectDef items of ACollection whose name is not in AList.
procedure DDRemoveMissingObjects(ACollection : TCollection; AList : TStrings);

Var
  I : Integer;

begin
  For I:=ACollection.Count-1 downto 0 do
    if AList.IndexOf(TDDObjectDef(ACollection.Items[I]).ObjectName)<0 then
      ACollection.Items[I].Free;
end;


{ ---------------------------------------------------------------------
  TDDObjectDef
  ---------------------------------------------------------------------}

function TDDObjectDef.GetSectionName: String;

Var
  I : Integer;

begin
  Result:=DDItemSectionName(Self);
  if Assigned(Collection) then
    For I:=0 to Index-1 do
      if CompareText(DDItemSectionName(Collection.Items[I]),Result)=0 then
        Exit(Result+'#'+IntToStr(Index+1));
end;


procedure TDDObjectDef.SetSectionName(const Value: String);

begin
  ObjectName:=Value;
end;


function TDDObjectDef.GetDisplayName: string;

begin
  Result:=ObjectName;
  if Result='' then
    Result:=inherited GetDisplayName;
end;


class function TDDObjectDef.DDObjectType: TObjectType;

begin
  Result:=otUnknown;
end;


procedure TDDObjectDef.Assign(Source: TPersistent);

begin
  if (Source is TDDObjectDef) and (Source.ClassType=ClassType) then
    AssignPublished(Source,Self)
  else
    inherited Assign(Source);
end;


procedure TDDObjectDef.SaveToIni(Ini: TCustomInifile; ASection: String);

begin
  SavePublishedToIni(Self,Ini,ASection);
end;


procedure TDDObjectDef.LoadFromIni(Ini: TCustomInifile; ASection: String);

begin
  LoadPublishedFromIni(Self,Ini,ASection);
end;


{ ---------------------------------------------------------------------
  TDDObjectDefs
  ---------------------------------------------------------------------}

constructor TDDObjectDefs.Create(AItemClass: TDDObjectDefClass; const AKindName: String);

begin
  Inherited Create(AItemClass);
  FKindName:=AKindName;
  FPrefix:=AKindName;
  FSectionPrefix:=AKindName;
  GlobalSection:=AKindName+'s';
end;


procedure TDDObjectDefs.SetSectionPrefix(const APrefix: String);

begin
  FSectionPrefix:=APrefix;
end;


function TDDObjectDefs.AddObject(const AName: String; AllowDuplicate: Boolean): TDDObjectDef;

begin
  Result:=DDAddObject(Self,AName,FKindName,AllowDuplicate);
end;


function TDDObjectDefs.IndexOfObject(const AName: String): Integer;

begin
  Result:=DDIndexOfObject(Self,AName);
end;


function TDDObjectDefs.FindObject(const AName: String): TDDObjectDef;

Var
  I : Integer;

begin
  I:=IndexOfObject(AName);
  if I=-1 then
    Result:=Nil
  else
    Result:=TDDObjectDef(Items[I]);
end;


function TDDObjectDefs.ObjectByName(const AName: String): TDDObjectDef;

Var
  lAmbiguous : Boolean;
  I : Integer;

begin
  if DDClassHasSchema(ItemClass) then
    begin
    I:=DDIndexOfSchemaItem(Self,AName,lAmbiguous);
    if lAmbiguous then
      Raise EDataDict.CreateFmt(SErrAmbiguousName,[FKindName,AName]);
    if I=-1 then
      Result:=Nil
    else
      Result:=TDDObjectDef(Items[I]);
    end
  else
    Result:=FindObject(AName);
  if Result=Nil then
    Raise EDataDict.CreateFmt(SErrObjectNotFound,[FKindName,AName]);
end;


{ ---------------------------------------------------------------------
  TDDFieldDef
  ---------------------------------------------------------------------}

function TDDFieldDef.IsSizeStored: Boolean;
begin
  Result:=FieldType in [ftUnknown, ftString, ftBCD,
    ftBytes, ftVarBytes, ftBlob, ftMemo, ftGraphic, ftFmtMemo,
    ftParadoxOle, ftDBaseOle, ftTypedBinary, ftFixedChar,
    ftWideString,ftArray, ftOraBlob, ftOraClob, ftFMTBcd];
end;

function TDDFieldDef.GetDomainName: string;
begin
  If Assigned(FDomain) then
    Result:=FDomain.DomainName
  else // Not resolved yet
    Result:=FDomainName;
end;

function TDDFieldDef.IsPrecisionStored: Boolean;
begin
  Result:=FieldType in [ftFloat,ftBCD,ftFMTBCD];
end;

procedure TDDFieldDef.SetDomain(const AValue: TDDDomainDef);
begin
  if FDomain=AValue then exit;
  FDomain:=AValue;
  If Assigned(FDomain) then
    FDomainName:=FDomain.DomainName;
end;

procedure TDDFieldDef.SetDomainName(const AValue: string);
begin
  FDomainName:=AValue;
  If (AValue<>'') then
    ResolveDomain(False)
  else
    FDomain:=Nil;
end;

function TDDFieldDef.GetSectionName: String;
begin
  Result:=FFieldName;
end;

procedure TDDFieldDef.SetSectionName(const Value: String);
begin
  FFieldName:=Value;
end;

function TDDFieldDef.GetDisplayName: string;
begin
  If (FieldName<>'') then
    Result:=FieldName
  else
    Result:=inherited GetDisplayName;
end;

constructor TDDFieldDef.Create(ACollection: TCollection);
begin
  Inherited;
  FVisible:=True;
  FAlignMent:=taLeftJustify;
end;

function TDDFieldDef.FieldDefs: TDDFieldDefs;
begin
  Result:=(Collection as TDDFieldDefs)
end;

function TDDFieldDef.DataDictionary: TFPDataDictionary;
begin
  If Assigned(FieldDefs) then
    Result:=FieldDefs.DataDictionary
  else
    Result:=Nil;
end;

function TDDFieldDef.FieldIsRequired: Boolean;
begin
  Result:=Required;
  If (Not Result) and (DomainName<>'') then
    begin
    ResolveDomain(True);
    Result:=Domain.Required;
    end;
end;

procedure TDDFieldDef.ResolveDomain(ErrorOnFail : Boolean);

Var
  DD : TFPDataDictionary;

begin
  If (FDomainName='') then
    Exit;
  DD:=DataDictionary;
  If Not Assigned(DD) then
    begin
    If ErrorOnFail then
      Raise EDataDict.CreateFmt(SErrNoDataDict,[SErrResolveDomain]);
    end
  else if (Not Assigned(FDomain)) or (CompareText(FDomain.DomainName,FDomainName)<>0) then
    begin
    If ErrorOnFail then
      FDomain:=DD.Domains.DomainByName(FDomainName)
    else
      FDomain:=DD.Domains.FindDomain(FDomainName);
    end;
end;

procedure TDDFieldDef.ImportFromField(F: TField; Existing : Boolean = True);
begin
  FieldName:=F.FieldName;
  FieldType:=F.DataType;
  If IsSizeStored then
    Size:=F.Size;
  If IsPrecisionStored then
    begin
    If F is TBCDFIeld then
      Precision:=TBCDField(F).Precision
    else if F is TFloatField then
      Precision:=TFloatField(F).Precision;
    end;
  if not Existing then
  begin
    AlignMent:=F.AlignMent;
    DisplayWidth:=F.DisplayWidth;
    CustomConstraint:=F.CustomConstraint;
    ConstraintErrorMessage:=F.ConstraintErrorMessage;
    DefaultExpression:=F.DefaultExpression;
    DisplayLabel:=F.DisplayLabel;
    ReadOnly:=F.ReadOnly;
    Required:=F.Required;
    Visible:=F.Visible;
    ProviderFlags:=F.ProviderFlags;
  end;
end;

procedure TDDFieldDef.ApplyToField(F: TField);
begin
{ // Normally, these should never be assigned...
  F.FieldName              := FieldName;
  F.DataType               := FieldType;
  If IsSizeStored then
    F.Size:=Size;
}
  F.AlignMent              := AlignMent;
  F.DisplayWidth           := DisplayWidth;
  F.CustomConstraint       := CustomConstraint;
  F.ConstraintErrorMessage := ConstraintErrorMessage;
  F.DefaultExpression      := DefaultExpression;
  F.DisplayLabel           := DisplayLabel;
  F.ReadOnly               := ReadOnly;
  F.Required               := Required;
  F.Visible                := Visible;
  F.ProviderFlags          := ProviderFlags;
end;

procedure TDDFieldDef.Assign(Source: TPersistent);

Var
  DF : TDDFieldDef;

begin
  if Source is TField then
    ImportFromField(TField(Source))
  else If Source is TDDFieldDef then
    begin
    DF:=TDDFieldDef(Source);
    FieldType:=DF.FieldType;
    Size:=DF.Size;
    Precision:=DF.Precision;
    AlignMent:=DF.AlignMent;
    DisplayWidth:=DF.DisplayWidth;
    CustomConstraint:=DF.CustomConstraint;
    ConstraintErrorMessage:=DF.ConstraintErrorMessage;
    DefaultExpression:=DF.DefaultExpression;
    DBDefault:=DF.DBDefault;
    DisplayLabel:=DF.DisplayLabel;
    FieldName:=DF.FieldName;
    DomainName:=DF.DomainName;
    Constraint:=DF.Constraint;
    Hint:=DF.Hint;
    ReadOnly:=DF.ReadOnly;
    Required:=DF.Required;
    Visible:=DF.Visible;
    ProviderFlags:=DF.ProviderFlags;
    DBTypeName:=DF.DBTypeName;
    IdentityKind:=DF.IdentityKind;
    IdentityStart:=DF.IdentityStart;
    IdentityIncrement:=DF.IdentityIncrement;
    SequenceName:=DF.SequenceName;
    ComputedExpression:=DF.ComputedExpression;
    ComputedStored:=DF.ComputedStored;
    Collation:=DF.Collation;
    CharacterSet:=DF.CharacterSet;
    Comment:=DF.Comment;
    end
  else
    Inherited;
end;

procedure TDDFieldDef.SaveToIni(Ini: TCustomInifile; ASection: String);

Var
  T : PTypeInfo;
  O : Integer;

begin
  With Ini do
    begin
    WriteInteger(ASection,KeyFieldType,Ord(Fieldtype));
    WriteInteger(ASection,KeySize,Size);
    WriteInteger(ASection,KeyPrecision,Precision);
    WriteInteger(ASection,KeyAlignMent,Ord(AlignMent));
    WriteInteger(ASection,KeyDisplayWidth,DisplayWidth);
    WriteText(Ini,ASection,KeyCustomConstraint,CustomConstraint);
    WriteText(Ini,ASection,KeyConstraintErrorMessage,ConstraintErrorMessage);
    WriteText(Ini,ASection,KeyDefaultExpression,DefaultExpression);
    WriteText(Ini,ASection,KeyDBDefault,DBDefault);
    WriteText(Ini,ASection,KeyDisplayLabel,DisplayLabel);
    WriteText(Ini,ASection,KeyFieldName,FieldName);
    WriteText(Ini,ASection,KeyDomainName,DomainName);
    WriteText(Ini,ASection,KeyConstraint,Constraint);
    WriteText(Ini,ASection,KeyHint,Hint);
    O:=Integer(ProviderFlags);
    T:=TypeInfo(TProviderFlags);
    WriteString(ASection,KeyProviderFlags,SetToString(T,O,False));
    WriteBool(ASection,KeyReadOnly,ReadOnly);
    WriteBool(ASection,KeyRequired,Required);
    WriteBool(ASection,KeyVisible,Visible);
    WriteText(Ini,ASection,KeyDBTypeName,DBTypeName);
    WriteEnum(Ini,ASection,KeyIdentityKind,TypeInfo(TDDIdentityKind),Ord(IdentityKind));
    WriteInt64(ASection,KeyIdentityStart,IdentityStart);
    WriteInt64(ASection,KeyIdentityIncrement,IdentityIncrement);
    WriteText(Ini,ASection,KeySequenceName,SequenceName);
    WriteText(Ini,ASection,KeyComputedExpression,ComputedExpression);
    WriteBool(ASection,KeyComputedStored,ComputedStored);
    WriteText(Ini,ASection,KeyCollation,Collation);
    WriteText(Ini,ASection,KeyCharacterSet,CharacterSet);
    WriteText(Ini,ASection,KeyComment,Comment);
    end;
end;

procedure TDDFieldDef.LoadFromIni(Ini: TCustomInifile; ASection: String);

Var
  T : PTypeInfo;
  O : Integer;
  PF : TProviderFlags;
  S : String;

begin
  With Ini do
    begin
    FieldType:=TFieldType(ReadInteger(ASection,KeyFieldType,Ord(Fieldtype)));
    Size:=ReadInteger(ASection,KeySize,Size);
    Precision:=ReadInteger(ASection,KeyPrecision,Precision);
    Alignment:=TAlignment(ReadInteger(ASection,KeyAlignMent,Ord(AlignMent)));
    DisplayWidth:=ReadInteger(ASection,KeyDisplayWidth,DisplayWidth);
    CustomConstraint:=ReadText(Ini,ASection,KeyCustomConstraint,CustomConstraint);
    ConstraintErrorMessage:=ReadText(Ini,ASection,KeyConstraintErrorMessage,ConstraintErrorMessage);
    DefaultExpression:=ReadText(Ini,ASection,KeyDefaultExpression,DefaultExpression);
    DBDefault:=ReadText(Ini,ASection,KeyDBDefault,DBDefault);
    DisplayLabel:=ReadText(Ini,ASection,KeyDisplayLabel,DisplayLabel);
    FieldName:=ReadText(Ini,ASection,KeyFieldName,FieldName);
    DomainName:=ReadText(Ini,ASection,KeyDomainName,DomainName);
    Constraint:=ReadText(Ini,ASection,KeyConstraint,Constraint);
    Hint:=ReadText(Ini,ASection,KeyHint,Hint);
    S:=ReadString(ASection,KeyProviderFlags,'');
    T:=TypeInfo(TProviderFlags);
    O:=StringToSet(T,S);
    Integer(PF):=O;
    ProviderFlags:=PF;
    ReadOnly:=ReadBool(ASection,KeyReadOnly,ReadOnly);
    Required:=ReadBool(ASection,KeyRequired,Required);
    Visible:=ReadBool(ASection,KeyVisible,Visible);
    DBTypeName:=ReadText(Ini,ASection,KeyDBTypeName,DBTypeName);
    IdentityKind:=TDDIdentityKind(ReadEnum(Ini,ASection,KeyIdentityKind,TypeInfo(TDDIdentityKind),Ord(IdentityKind)));
    IdentityStart:=ReadInt64(ASection,KeyIdentityStart,IdentityStart);
    IdentityIncrement:=ReadInt64(ASection,KeyIdentityIncrement,IdentityIncrement);
    SequenceName:=ReadText(Ini,ASection,KeySequenceName,SequenceName);
    ComputedExpression:=ReadText(Ini,ASection,KeyComputedExpression,ComputedExpression);
    ComputedStored:=ReadBool(ASection,KeyComputedStored,ComputedStored);
    Collation:=ReadText(Ini,ASection,KeyCollation,Collation);
    CharacterSet:=ReadText(Ini,ASection,KeyCharacterSet,CharacterSet);
    Comment:=ReadText(Ini,ASection,KeyComment,Comment);
    end;
end;

{ ---------------------------------------------------------------------
  TDDFieldDefs
  ---------------------------------------------------------------------}

procedure TDDFieldDefs.SetTableName(const AValue: String);
begin
  Inherited;
  FSectionPrefix:=AValue;
  GlobalSection:=AValue+SFieldSuffix;
end;

constructor TDDFieldDefs.Create(ATableDef: TDDTableDef);
begin
  Inherited Create(FieldDefClass);
  FPrefix:='Field';
  SetTableDef(ATableDef);
end;

constructor TDDFieldDefs.Create(const ATableName: String);
begin
  Inherited Create(FieldDefClass);
  FPrefix:='Field';
  TableName:=ATableName;
end;

class function TDDFieldDefs.FieldDefClass: TDDFieldDefClass;
begin
  Result:=TDDFieldDef
end;

function TDDFieldDefs.GetField(Index : Integer): TDDFieldDef;
begin
  Result:=TDDFieldDef(Items[Index]);
end;



procedure TDDFieldDefs.SetField(Index : Integer; const AValue: TDDFieldDef);
begin
  Items[Index]:=AValue;
end;


function TDDFieldDefs.AddField(AFieldName: String): TDDFieldDef;

Var
  I : Integer;

begin
  If (AFieldName<>'') and (IndexOfField(AFieldName)<>-1) then
    Raise EDataDict.CreateFmt(SErrDuplicateFieldName,[TableName,AFieldName]);
  If (AFieldName='') then
    begin
    I:=0;
    Repeat
      Inc(I);
      AFieldName:=SNewField+IntToStr(i);
    Until (IndexOfField(AFieldName)=-1);
    end;
  Result:=Add as TDDFieldDef;
  Result.FieldName:=AFieldName;
end;

function TDDFieldDefs.IndexOfField(const AFieldName: String): Integer;
begin
  Result:=Count-1;
  While (Result>=0) and (CompareText(GetField(Result).FieldName,AFieldName)<>0) do
    Dec(Result)
end;

function TDDFieldDefs.FindField(const AFieldName: String): TDDFieldDef;

Var
  I : integer;

begin
  I:=IndexOfField(AFieldName);
  If (I=-1) then
    Result:=Nil
  else
    Result:=GetField(I);
end;

function TDDFieldDefs.FieldByName(const AFieldName: String): TDDFieldDef;
begin
  Result:=FindField(AFieldName);
  If Result=Nil then
    Raise EDatadict.CreateFmt(SErrFieldNotFound,[TableName,AFieldName]);
end;

procedure TDDFieldDefs.FillFieldList(const AFieldNames: String;
  List: TFPDDFieldList);

Var
  I : Integer;
  S,T : String;
  F : TDDFieldDef;

begin
  T:=Trim(AFieldNames);
  Repeat
    I:=Pos(';',T);
    If I=0 Then
      I:=Length(T)+1;
    S:=Trim(Copy(T,1,I-1));
    System.Delete(T,1,I);
    List.Add(FieldByName(S));
  Until (T='');
end;

{ ---------------------------------------------------------------------
  TDDTableDef
  ---------------------------------------------------------------------}


procedure TDDTableDef.SetTableName(const AValue: String);
begin
  FTableName:=AValue;
  FFieldDefs.TableName:=AValue;
  FIndexDefs.TableName:=AValue;
  FKeyDefs.TableName:=AValue;
  FCheckConstraints.TableName:=AValue;
  FUniqueConstraints.TableName:=AValue;
end;


function TDDTableDef.GetTriggers: TFPDDTriggerList;

Var
  DD : TFPDataDictionary;

begin
  FTriggers.Clear;
  DD:=DataDictionary;
  if Assigned(DD) then
    DD.Triggers.FillTableTriggerList(TableName,FTriggers);
  Result:=FTriggers;
end;


function TDDTableDef.GetPrimaryKeyName: String;
var i : TDDIndexDef;
begin
  if FPrimaryKeyName <> '' then
    Result := FPrimaryKeyName
  else
    begin
    I := GetPrimaryIndexDef;
    if assigned (I) then
      Result := I.IndexName
    else
      Result:=Tablename+'_PK';
    end;
end;

function TDDTableDef.GetPrimaryIndexDef: TDDIndexDef;
var r : integer;
begin
  r := Indexes.count;
  repeat
    dec (r);
  until (r < 0) or (ixPrimary in Indexes[r].Options);
  if r < 0 then
    result := nil
  else
    result := Indexes[r];
end;

function TDDTableDef.GetOnProgress: TDDProgressEvent;
begin
  Result:=Nil;
  If (Collection Is TDDTableDefs) then
    Result:=(Collection As TDDTableDefs).OnProgress;
end;

function TDDTableDef.GetSectionName: String;
begin
  Result:=DDItemSectionName(Self);
end;

procedure TDDTableDef.SetSectionName(const Value: String);
begin
  TableName:=Value;
end;

// Set the ini section prefixes of the table collections to ASection.
procedure SetTableSectionPrefixes(ATable : TDDTableDef; const ASection : String);

begin
  ATable.Fields.TableName:=ASection;
  ATable.Indexes.TableName:=ASection;
  ATable.ForeignKeys.TableName:=ASection;
  ATable.CheckConstraints.TableName:=ASection;
  ATable.UniqueConstraints.TableName:=ASection;
end;

constructor TDDTableDef.Create(ACollection: TCollection);
begin
  inherited Create(ACollection);
  FFieldDefs:=TDDFieldDefs.Create(Self);
  FIndexDefs:=TDDIndexDefs.Create(Self);
  FKeyDefs:=TDDForeignkeyDefs.Create(Self);
  FCheckConstraints:=TDDCheckConstraintDefs.Create(Self);
  FUniqueConstraints:=TDDUniqueConstraintDefs.Create(Self);
  FTriggers:=TFPDDTriggerList.Create;
end;

destructor TDDTableDef.Destroy;

begin
  FreeAndNil(FTriggers);
  FreeAndNil(FUniqueConstraints);
  FreeAndNil(FCheckConstraints);
  FreeAndNil(FKeyDefs);
  FreeAndNil(FFieldDefs);
  FreeAndNil(FIndexDefs);
  inherited Destroy;
end;


procedure TDDTableDef.Assign(Source: TPersistent);

Var
  TD : TDDTableDef;

begin
  if Source is TDDTableDef then
    begin
    TD:=TDDTableDef(Source);
    TableName:=TD.TableName;
    FPrimaryKeyName:=TD.FPrimaryKeyName;
    SchemaName:=TD.SchemaName;
    Comment:=TD.Comment;
    Temporary:=TD.Temporary;
    Fields.Assign(TD.Fields);
    Indexes.Assign(TD.Indexes);
    ForeignKeys.Assign(TD.ForeignKeys);
    CheckConstraints.Assign(TD.CheckConstraints);
    UniqueConstraints.Assign(TD.UniqueConstraints);
    end
  else
    inherited Assign(Source);
end;


function TDDTableDef.DataDictionary: TFPDataDictionary;
begin
  If Assigned(TableDefs) then
    Result:=TableDefs.DataDictionary
  else
    Result:=Nil;
end;

function TDDTableDef.TableDefs: TDDTableDefs;
begin
  Result:=TDDTableDefs(Collection);
end;

Function TDDTableDef.ImportFromDataset(Dataset: TDataSet; DoClear : Boolean = False; UpdateExisting : Boolean = True) : Integer;

Var
  I : Integer;
  FD : TDDFieldDef;
  F : TField;
  FieldExists : Boolean;

begin
  if DoClear then
    FFieldDefs.Clear;
  Result:=0;
  For I:=0 to Dataset.Fields.Count-1 do
  begin
    F:=Dataset.Fields[i];
    FD:=FFieldDefs.FindField(F.FieldName);
    If (FD=Nil) then
    begin
      FD:=FFieldDefs.AddField(F.FieldName);
      FieldExists := False;
    end
    else
    begin
      if not UpdateExisting then FD:=Nil;
      FieldExists := True;
    end;
    if (FD<>Nil) then
    begin
      Inc(Result);
      FD.ImportFromField(F,FieldExists);
    end;
  end;
end;

procedure TDDTableDef.ApplyToDataset(Dataset: TDataset);

var
  I  : integer;
  FD : TDDFieldDef;
  F  : TField;

begin
  For I:=0 to Dataset.FieldCount-1 do
    begin
    F:=Dataset.Fields[i];
    FD:=FFieldDefs.FieldByName(F.FieldName);
    If (FD<>Nil) then
      FD.ApplyToField(F);
    end;
end;

function TDDTableDef.AddField(const AFieldName: String): TDDFieldDef;
begin
  Result:=Fields.AddField(AFieldName);
end;

procedure TDDTableDef.SaveToIni(Ini: TCustomInifile; ASection: String);
begin
  WriteText(Ini,ASection,KeyTableName,TableName);
  WriteText(Ini,ASection,KeyPrimaryKeyConstraint,FPRimaryKeyName);
  WriteText(Ini,ASection,KeySchemaName,SchemaName);
  WriteText(Ini,ASection,KeyComment,Comment);
  WriteEnum(Ini,ASection,KeyTemporary,TypeInfo(TDDTemporaryKind),Ord(Temporary));
  If Assigned(OnProgress) then
    OnProgress(Self,Format(SSavingFieldsFrom,[TableName]));
  SetTableSectionPrefixes(Self,GetSectionName);
  try
    FFieldDefs.SaveToIni(Ini,ASection+SFieldSuffix);
    FIndexDefs.SaveToIni(Ini,ASection+SIndexSuffix);
    FKeyDefs.SaveToIni(Ini,ASection+SKeySuffix);
    FCheckConstraints.SaveToIni(Ini,ASection+SCheckSuffix);
    FUniqueConstraints.SaveToIni(Ini,ASection+SUniqueSuffix);
  finally
    SetTableSectionPrefixes(Self,TableName);
  end;
end;

procedure TDDTableDef.LoadFromIni(Ini: TCustomInifile; ASection: String);
begin
  TableName:=ReadText(Ini,ASection,KeyTableName,TableName);
  FPrimaryKeyName:=ReadText(Ini,ASection,KeyPrimaryKeyConstraint,'');
  SchemaName:=ReadText(Ini,ASection,KeySchemaName,'');
  Comment:=ReadText(Ini,ASection,KeyComment,'');
  Temporary:=TDDTemporaryKind(ReadEnum(Ini,ASection,KeyTemporary,TypeInfo(TDDTemporaryKind),Ord(tmpNone)));
  If Assigned(OnProgress) then
    OnProgress(Self,Format(SLoadingFieldsFrom,[TableName]));
  SetTableSectionPrefixes(Self,GetSectionName);
  try
    FFieldDefs.LoadFromIni(Ini,ASection+SFieldSuffix);
    FIndexDefs.LoadFromIni(Ini,ASection+SIndexSuffix);
    FKeyDefs.LoadFromIni(Ini,ASection+SKeySuffix);
    FCheckConstraints.LoadFromIni(Ini,ASection+SCheckSuffix);
    FUniqueConstraints.LoadFromIni(Ini,ASection+SUniqueSuffix);
  finally
    SetTableSectionPrefixes(Self,TableName);
  end;
end;

procedure TDDTableDef.PrimaryIndexToFields;
var I : TDDIndexDef;
    r : integer;
    l : TFPDDFieldList;
begin
  I := GetPrimaryIndexDef;
  if assigned (I) then
    begin
    for r := 0 to Fields.count-1 do
      Fields[r].ProviderFlags := Fields[r].ProviderFlags - [pfInKey];
    l := TFPDDFieldList.create;
    try
      Fields.FillFieldList (I.Fields, l);
      for r := 0 to l.count-1 do
        l[r].ProviderFlags := l[r].ProviderFlags + [pfInKey];
    finally
      l.Free;
    end;
    end;
end;

procedure TDDTableDef.FieldsToPrimaryIndex;
var I : TDDIndexDef;
    r : integer;
    s : string;
begin
  I := GetPrimaryIndexDef;
  s := '';
  for r := 0 to fields.count-1 do
    if pfInKey in fields[r].ProviderFlags then
      s := s + ';' + fields[r].FieldName;
  if s = '' then
    begin
    if assigned (I) then
      I.Free;
    end
  else
    begin
    s := copy(s, 2, maxint);
    if assigned (I) then
      I.Fields := s
    else
      begin
      I := Indexes.AddIndex(GetPrimaryKeyName);
      I.Fields := s;
      I.Options := I.Options + [ixPrimary];
      end;
    end;
end;

{ ---------------------------------------------------------------------
  TDDTableDefs
  ---------------------------------------------------------------------}

function TDDTableDefs.GetTable(Index : Integer): TDDTableDef;
begin
  Result:=TDDTableDef(Items[Index]);
end;

procedure TDDTableDefs.SetTable(Index : Integer; const AValue: TDDTableDef);
begin
  Items[Index]:=AValue;
end;


function TDDTableDefs.AddTable(ATableName: String): TDDTableDef;

Var
  I : Integer;
  lSchema,lName : String;

begin
  lSchema:='';
  lName:=ATableName;
  If (ATableName<>'') then
    begin
    DDSplitQualifiedName(ATableName,lSchema,lName);
    if DDIndexOfExactItem(Self,lSchema,lName,Nil)<>-1 then
      Raise EDataDict.CreateFmt(SErrDuplicateTableName,[ATableName]);
    end
  else
    begin
    I:=0;
    Repeat
      Inc(I);
      lName:=SNewTable+IntToStr(i);
    Until (IndexOfTable(lName)=-1);
    end;
  Result:=Add as TDDTableDef;
  Result.TableName:=lName;
  Result.SchemaName:=lSchema;
end;

function TDDTableDefs.IndexOfTable(const ATableName: String): Integer;
begin
  Result:=DDIndexOfSchemaItem(Self,ATableName);
end;

function TDDTableDefs.FindTable(const ATableName: String): TDDTableDef;

Var
  I : integer;

begin
  I:=IndexOfTable(ATableName);
  If (I=-1) then
    Result:=Nil
  else
    Result:=GetTable(I);
end;

function TDDTableDefs.TableByName(const ATableName: String): TDDTableDef;
begin
  Result:=TDDTableDef(DDSchemaItemByName(Self,ATableName,SKindTable,SErrTableNotFound));
end;

{ ---------------------------------------------------------------------
  TDatadictionary
  ---------------------------------------------------------------------}

procedure TFPDataDictionary.SetOnProgress(const AValue: TDDProgressEvent);
begin
  FOnProgress:=AValue;
  FTables.OnProgress:=FOnProgress;
end;

constructor TFPDataDictionary.Create;
begin
  FTables:=TDDTableDefs.Create(TDDTableDef);
  FTables.FDataDictionary:=Self;
  FSequences:=TDDSequenceDefs.Create;
  FSequences.FDataDictionary:=Self;
  FDomains:=TDDDomainDefs.Create;
  FDomains.FDataDictionary:=Self;
  FSchemas:=TDDSchemaDefs.Create;
  FSchemas.FDataDictionary:=Self;
  FViews:=TDDViewDefs.Create;
  FViews.FDataDictionary:=Self;
  FProcedures:=TDDProcedureDefs.Create;
  FProcedures.FDataDictionary:=Self;
  FTriggers:=TDDTriggerDefs.Create;
  FTriggers.FDataDictionary:=Self;
  FExceptions:=TDDExceptionDefs.Create;
  FExceptions.FDataDictionary:=Self;
  FRoles:=TDDRoleDefs.Create;
  FRoles.FDataDictionary:=Self;
  FGrants:=TDDGrantDefs.Create;
  FGrants.FDataDictionary:=Self;
  FUserTypes:=TDDUserTypeDefs.Create;
  FUserTypes.FDataDictionary:=Self;
  FFormatVersion:=DDFormatVersion;
end;

destructor TFPDataDictionary.Destroy;
begin
  FreeAndNil(FUserTypes);
  FreeAndNil(FGrants);
  FreeAndNil(FRoles);
  FreeAndNil(FExceptions);
  FreeAndNil(FTriggers);
  FreeAndNil(FProcedures);
  FreeAndNil(FViews);
  FreeAndNil(FSchemas);
  FreeAndNil(FTables);
  FreeAndNil(FDomains);
  FreeAndNil(FSequences);
  inherited Destroy;
end;


procedure TFPDataDictionary.Clear;

begin
  FLastMatchTableDef:=Nil;
  FGrants.Clear;
  FRoles.Clear;
  FTriggers.Clear;
  FProcedures.Clear;
  FViews.Clear;
  FTables.Clear;
  FExceptions.Clear;
  FSequences.Clear;
  FUserTypes.Clear;
  FDomains.Clear;
  FSchemas.Clear;
end;


procedure TFPDataDictionary.Assign(Source: TPersistent);

Var
  DD : TFPDataDictionary;

begin
  if Source is TFPDataDictionary then
    begin
    DD:=TFPDataDictionary(Source);
    Clear;
    FDDName:=DD.FDDName;
    FSourceDialect:=DD.SourceDialect;
    FSourceVersion:=DD.SourceVersion;
    FSchemas.Assign(DD.Schemas);
    FDomains.Assign(DD.Domains);
    FUserTypes.Assign(DD.UserTypes);
    FSequences.Assign(DD.Sequences);
    FExceptions.Assign(DD.Exceptions);
    FTables.Assign(DD.Tables);
    FViews.Assign(DD.Views);
    FProcedures.Assign(DD.Procedures);
    FTriggers.Assign(DD.Triggers);
    FRoles.Assign(DD.Roles);
    FGrants.Assign(DD.Grants);
    end
  else
    inherited Assign(Source);
end;


procedure TFPDataDictionary.SaveToFile(const AFileName: String; KeepBackup: Boolean = True);

Var
  Ini : TMemIniFile;
  FN : String;
begin
  FN:=aFileName;
  If (FN='') then
    FN:=FFileName;
  if (FN='') and (Name<>'') then
    FN:=Name+DefaultDDExt;
  if (FN='') then
    Raise EDataDict.Create(SErrNoFileName);
  If FileExists(FN) then
    If KeepBackup then
      RenameFile(FN,FN+'.bak')
    else
      DeleteFile(FN);
  Ini:=TMemIniFile.Create(FN);
  try
    SaveToIni(Ini,SDataDict);
    Ini.UpdateFile;
    FFileName:=FN;
  finally
    FreeAndNil(Ini);
  end;
end;

procedure TFPDataDictionary.SaveToIni(Ini: TCustomIniFile; ASection: String);
begin
  Ini.WriteString(ASection,KeyDataDictName,Name);
  Ini.WriteInteger(ASection,KeyFormatVersion,DDFormatVersion);
  WriteText(Ini,ASection,KeySourceDialect,SourceDialect);
  WriteText(Ini,ASection,KeySourceVersion,SourceVersion);
  FSchemas.SaveToIni(Ini,SDataDictSchemas);
  FDomains.SaveToIni(Ini,SDatadictDomains);
  FUserTypes.SaveToIni(Ini,SDataDictUserTypes);
  FSequences.SaveToIni(Ini,SDatadictSequences);
  FExceptions.SaveToIni(Ini,SDataDictExceptions);
  FTables.SaveToIni(Ini,SDatadictTables);
  FViews.SaveToIni(Ini,SDataDictViews);
  FProcedures.SaveToIni(Ini,SDataDictProcedures);
  FTriggers.SaveToIni(Ini,SDataDictTriggers);
  FRoles.SaveToIni(Ini,SDataDictRoles);
  FGrants.SaveToIni(Ini,SDataDictGrants);
end;

procedure TFPDataDictionary.LoadFromFile(const AFileName: String);

Var
  Ini : TMemInifile;

begin
  if (AFileName='') then
    Raise EDataDict.Create(SErrNoFileName);
  Ini:=TMemIniFile.Create(AFileName);
  try
    LoadFromIni(Ini,SDataDict);
    FFileName:=AFileName;
    If (Name='') then
      Name:=ChangeFileExt(ExtractFileName(AFileName),'');
  finally
    FreeAndNil(Ini);
  end;

end;

procedure TFPDataDictionary.LoadFromIni(Ini: TCustomIniFile; ASection: String);

Var
  lOldVersion : Integer;

begin
  lOldVersion:=GLoadFormatVersion;
  try
    FFormatVersion:=Ini.ReadInteger(ASection,KeyFormatVersion,1);
    GLoadFormatVersion:=FFormatVersion;
    Clear;
    FDDName:=Ini.ReadString(ASection,KeyDataDictName,'');
    FSourceDialect:=ReadText(Ini,ASection,KeySourceDialect,'');
    FSourceVersion:=ReadText(Ini,ASection,KeySourceVersion,'');
    FSchemas.LoadFromIni(Ini,SDataDictSchemas);
    FDomains.LoadFromIni(Ini,SDataDictDomains);
    FUserTypes.LoadFromIni(Ini,SDataDictUserTypes);
    FSequences.LoadFromIni(Ini,SDataDictSequences);
    FExceptions.LoadFromIni(Ini,SDataDictExceptions);
    FTables.LoadFromIni(Ini,SDataDictTables);
    FViews.LoadFromIni(Ini,SDataDictViews);
    FProcedures.LoadFromIni(Ini,SDataDictProcedures);
    FTriggers.LoadFromIni(Ini,SDataDictTriggers);
    FRoles.LoadFromIni(Ini,SDataDictRoles);
    FGrants.LoadFromIni(Ini,SDataDictGrants);
  finally
    GLoadFormatVersion:=lOldVersion;
  end;
end;

procedure TFPDataDictionary.ApplyToDataset(ADataset: TDataset);
begin
  ApplytoDataset(ADataset,FOnApplyDatadictEvent);
end;

procedure TFPDataDictionary.ApplyToDataset(ADataset: TDataset;
  OnApply: TOnApplyDataDictEvent);

Var
  I : Integer;
  F : TField;
  FD : TDDFieldDef;
  FN,TN : String;
  Allow : Boolean;

begin
  For I:=0 to ADataset.Fields.Count-1 do
    begin
    F:=ADataset.Fields[i];
    FN:=F.Origin;
    If (FN='') then
      FN:=F.FieldName;
    FD:=FindFieldDef(FN,TN);
    Allow:=(FD<>Nil);
    If Assigned(OnApply) then
      OnApply(Self,FD,F,Allow);
    If (FD<>Nil) and Allow then
      FD.ApplyToField(F);
    end;
end;

function TFPDataDictionary.CanonicalizeFieldName(const InFN: String; Out TableDef : TDDTableDef; Out FN: String): Boolean;

Var
  TN : String;
  P : integer;
begin
  Result:=False;
  FN:=InFN;
  TableDef:=Nil;
  // Improve to check for quotes
  P:=Pos('.',FN);
  If (P<>0) then
    begin
    TN:=Copy(FN,1,P-1);
    Delete(FN,1,P);
    TableDef:=Tables.FindTable(TN);
    end;
  Result:=TableDef<>Nil;
end;

Function TFPDataDictionary.CanonicalizeFieldName(Const InFN : String; Out TN,FN : String) : Boolean;

Var
  TD : TDDTableDef;

begin
  Result:=CanonicalizeFieldName(InFN,TD,FN);
  If Result then
    TN:=TD.TableName
  else
    TN:='';
end;

// To be good, we should make a hashlist with all tables.fields and search that...
// For now, we cache the last matching table. This should work well for most common cases.
function TFPDataDictionary.FindFieldDef(const FieldName: String; out TableName: String
  ): TDDFieldDef;

Var
  TD : TDDTableDef;
  FN,TN : String;
  I : Integer;

begin
  Result:=Nil;
  If CanonicalizeFieldName(FieldName,TD,FN) then
    begin
    Result:=TD.Fields.FieldByName(FN);
    If (Result<>Nil) then
      FLastMatchTableDef:=TD;
    end
  else
    begin
    If (FLastMatchTableDef<>Nil) then
      TD:=FLastMatchTableDef;
    If (TD<>Nil) then
      Result:=TD.Fields.FindField(FN);
    If Result=Nil then
      begin
      // Hard scan of all tables...
      I:=0;
      While (Result=Nil) and (I<Tables.Count) do
        begin
        TD:=Tables[i];
        Result:=TD.Fields.FindField(FN);
        If (Result<>Nil) then
          FLastMatchTableDef:=TD;
        Inc(I);
        end;
      end;
    end;
  If (Result<>Nil) then
    TableName:=FLastMatchTableDef.TableName;
end;

function TFPDataDictionary.FindFieldDef(const FieldName: String): TDDFieldDef;

Var
  Dummy : String;

begin
  Result:=FindFieldDef(FieldName,Dummy);
end;

{ ---------------------------------------------------------------------
  TFPDDEngine
  ---------------------------------------------------------------------}

procedure TFPDDEngine.DoProgress(const Msg: String);
begin
  If Assigned(FOnProgress) then
    FOnProgress(Self,Msg);
end;


function TFPDDEngine.GetServerVersion: String;

begin
  Result:='';
end;


procedure TFPDDEngine.IndexDefsToDDIndexDefs(IDS: TIndexDefs; DDIDS: TDDindexDefs
  );

Var
  D : TIndexDef;
  DD : TDDindexDef;
  I : Integer;

begin
  DDIDS.Clear;
  For I:=0 to IDS.Count-1 do
    begin
    D:=IDS[I];
    DD:=DDIDS.AddDDIndexDef(D.Name);
    DD.Assign(D);
    end;
end;

constructor TFPDDEngine.Create(AOwner: TComponent);

begin
  inherited Create(AOwner);
  FImportOptions:=DefaultImportOptions;
end;


destructor TFPDDEngine.Destroy;
begin
  Disconnect;
  inherited Destroy;
end;

function TFPDDEngine.GetConnectString: String;

Var
  CB : TGetConnectionEvent;

begin
  CB:=GetEngineConnectionStringCallBack(Self.ClassName);
  if (CB=Nil) then
    Raise EDataDict.CreateFmt(SerrNoConnectionDialog,[Self.ClassName]);
  Result:='';
  CB(Self,Result);
end;

function TFPDDEngine.ImportTables(Tables: TDDTableDefs; List: TStrings; UpdateExisting : Boolean): Integer;

Var
  I,J : Integer;
  TD : TDDTableDef;

begin
  Result:=0;
  For I:=0 to List.Count-1 do
    begin
    TD:=Nil;
    j:=Tables.IndexOfTable(List[i]);
    If (J=-1) then
      TD:=Tables.AddTable(List[i])
    else if UpdateExisting then
      TD:=Tables[J];
    If (TD<>nil) then
      begin
      DoProgress(Format(SDDImportingTable,[TD.TableName]));
      if ioFields in FImportOptions then
        ImportFields(TD);
      if (ecTableIndexes in EngineCapabilities) and (ioIndexes in FImportOptions) then
        ImportIndexes(TD);
      if (ecForeignKeys in EngineCapabilities) and (ioForeignKeys in FImportOptions) then
        ImportForeignKeys(TD);
      if (ecChecks in EngineCapabilities) and (ioChecks in FImportOptions) then
        ImportCheckConstraints(TD);
      if (ecUniques in EngineCapabilities) and (ioUniques in FImportOptions) then
        ImportUniqueConstraints(TD);
      Inc(Result);
      end
    end;
end;


function TFPDDEngine.ImportForeignKeys(ATable: TDDTableDef): Integer;

begin
  Result:=0;
end;


function TFPDDEngine.ImportCheckConstraints(ATable: TDDTableDef): Integer;

begin
  Result:=0;
end;


function TFPDDEngine.ImportUniqueConstraints(ATable: TDDTableDef): Integer;

begin
  Result:=0;
end;


function TFPDDEngine.GetViewList(AList: TStrings): Integer;

begin
  AList.Clear;
  Result:=0;
end;


function TFPDDEngine.ImportViews(AViews: TDDViewDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

begin
  Result:=0;
end;


function TFPDDEngine.GetTriggerList(AList: TStrings): Integer;

begin
  AList.Clear;
  Result:=0;
end;


function TFPDDEngine.ImportTriggers(ATriggers: TDDTriggerDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

begin
  Result:=0;
end;


function TFPDDEngine.GetProcedureList(AList: TStrings): Integer;

begin
  AList.Clear;
  Result:=0;
end;


function TFPDDEngine.ImportProcedures(AProcedures: TDDProcedureDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

begin
  Result:=0;
end;


function TFPDDEngine.GetExceptionList(AList: TStrings): Integer;

begin
  AList.Clear;
  Result:=0;
end;


function TFPDDEngine.ImportExceptions(AExceptions: TDDExceptionDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

begin
  Result:=0;
end;


function TFPDDEngine.GetRoleList(AList: TStrings): Integer;

begin
  AList.Clear;
  Result:=0;
end;


function TFPDDEngine.ImportRoles(ARoles: TDDRoleDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

begin
  Result:=0;
end;


function TFPDDEngine.ImportGrants(AGrants: TDDGrantDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

begin
  Result:=0;
end;


function TFPDDEngine.GetSchemaList(AList: TStrings): Integer;

begin
  AList.Clear;
  Result:=0;
end;


function TFPDDEngine.ImportSchemas(ASchemas: TDDSchemaDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

begin
  Result:=0;
end;


function TFPDDEngine.GetUserTypeList(AList: TStrings): Integer;

begin
  AList.Clear;
  Result:=0;
end;


function TFPDDEngine.ImportUserTypes(AUserTypes: TDDUserTypeDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

begin
  Result:=0;
end;


function TFPDDEngine.GetDomainList(List: TSTrings): integer;
begin
  List.Clear;
  result := 0;
end;

function TFPDDEngine.CreateSQLEngine: TFPDDSQLEngine;

Var
  lClass : TFPDDSQLEngineClass;

begin
  lClass:=FindSQLDialect(SQLDialect);
  if lClass=Nil then
    lClass:=TFPDDSQLEngine;
  Result:=lClass.Create;
end;

class function TFPDDEngine.EngineCapabilities: TFPDDEngineCapabilities;
begin
  Result:=[];
end;


class function TFPDDEngine.SQLDialect: String;

begin
  Result:='ANSI';
end;


procedure TFPDDEngine.ImportDatadict(Adatadict: TFPDatadictionary;
  UpdateExisting: Boolean);
begin
  ImportDatadict(ADatadict,ImportOptions,UpdateExisting);
end;


procedure TFPDDEngine.ImportDatadict(ADatadict: TFPDataDictionary; AOptions: TDDImportOptions; AUpdateExisting: Boolean);

var
  L : TStringList;
  r : integer;
  lCaps : TFPDDEngineCapabilities;
  lOldOptions : TDDImportOptions;

  Function DoKind(ACap : TFPDDEngineCapability; AOption : TDDImportOption) : Boolean;
  begin
    Result:=(ACap in lCaps) and (AOption in AOptions);
    L.Clear;
  end;

begin
  lCaps:=EngineCapabilities;
  lOldOptions:=FImportOptions;
  FImportOptions:=AOptions;
  L:=TStringList.Create;
  try
    if DoKind(ecSchemas,ioSchemas) then
      begin
      GetSchemaList(L);
      if AUpdateExisting then
        DDRemoveMissingObjects(ADatadict.Schemas,L);
      ImportSchemas(ADatadict.Schemas,L,AUpdateExisting);
      end;
    if DoKind(ecDomains,ioDomains) then
      begin
      GetDomainList (L);
      if AUpdateExisting then
        for r := ADatadict.Domains.count-1 downto 0 do
          if L.indexOf(ADatadict.Domains[r].DomainName) < 0 then
            ADatadict.Domains[r].Free;
      ImportDomains (ADatadict.Domains, L, AUpdateExisting);
      end;
    if DoKind(ecUserTypes,ioUserTypes) then
      begin
      GetUserTypeList(L);
      if AUpdateExisting then
        DDRemoveMissingObjects(ADatadict.UserTypes,L);
      ImportUserTypes(ADatadict.UserTypes,L,AUpdateExisting);
      end;
    if DoKind(ecSequences,ioSequences) then
      begin
      GetSequenceList (L);
      if AUpdateExisting then
        for r := ADatadict.Sequences.count-1 downto 0 do
          if L.indexOf(ADatadict.Sequences[r].SequenceName) < 0 then
            ADatadict.Sequences[r].Free;
      ImportSequences (ADatadict.Sequences, L, AUpdateExisting);
      end;
    if DoKind(ecExceptions,ioExceptions) then
      begin
      GetExceptionList(L);
      if AUpdateExisting then
        DDRemoveMissingObjects(ADatadict.Exceptions,L);
      ImportExceptions(ADatadict.Exceptions,L,AUpdateExisting);
      end;
    if ioTables in AOptions then
      begin
      L.Clear;
      GetTableList (L);
      if AUpdateExisting then
        for r := ADatadict.Tables.count-1 downto 0 do
          if L.indexOf(ADatadict.Tables[r].TableName) < 0 then
            ADatadict.Tables[r].Free;
      ImportTables (ADatadict.Tables, L, AUpdateExisting);
      end;
    if DoKind(ecViews,ioViews) then
      begin
      GetViewList(L);
      if AUpdateExisting then
        DDRemoveMissingObjects(ADatadict.Views,L);
      ImportViews(ADatadict.Views,L,AUpdateExisting);
      end;
    if DoKind(ecProcedures,ioProcedures) then
      begin
      GetProcedureList(L);
      if AUpdateExisting then
        DDRemoveMissingObjects(ADatadict.Procedures,L);
      ImportProcedures(ADatadict.Procedures,L,AUpdateExisting);
      end;
    if DoKind(ecTriggers,ioTriggers) then
      begin
      GetTriggerList(L);
      if AUpdateExisting then
        DDRemoveMissingObjects(ADatadict.Triggers,L);
      ImportTriggers(ADatadict.Triggers,L,AUpdateExisting);
      end;
    if DoKind(ecRoles,ioRoles) then
      begin
      GetRoleList(L);
      if AUpdateExisting then
        DDRemoveMissingObjects(ADatadict.Roles,L);
      ImportRoles(ADatadict.Roles,L,AUpdateExisting);
      end;
    if DoKind(ecGrants,ioGrants) then
      begin
      if AUpdateExisting then
        ADatadict.Grants.Clear;
      ImportGrants(ADatadict.Grants,Nil,AUpdateExisting);
      end;
  finally
    L.Free;
    FImportOptions:=lOldOptions;
  end;
end;


function TFPDDEngine.ImportDomains(Domains: TDDDomainDefs; List : TStrings; UpdateExisting : boolean) : Integer;
begin
  result := 0;
end;

function TFPDDEngine.GetSequenceList(List: TStrings): integer;
begin
  List.Clear;
  result := 0;
end;

function TFPDDEngine.ImportSequences(Sequences: TDDSequenceDefs; List : TStrings; UpdateExisting : boolean) : Integer;
begin
  result := 0;
end;

procedure TFPDDEngine.CreateTable(Table: TDDTableDef);
begin
  Raise EDataDict.CreateFmt(SErrCreateTableNotSupported,[DBType]);
end;

function TFPDDEngine.ViewTable(Const TableName: String; DatasetOwner: TComponent
  ): TDataset;
begin
  Raise EDataDict.CreateFmt(SErrViewTableNotSupported,[DBType]);
end;

function TFPDDEngine.RunQuery(SQL: String): Integer;

begin
  Raise EDataDict.CreateFmt(SErrRunQueryNotSupported,[DBType]);
end;

function TFPDDEngine.RunQuery(SQL: String; Params: TParams): Integer;
begin
  if Assigned(Params) then
    Raise EDataDict.CreateFmt(SErrApplyParamsNotSupported,[DBType]);
  Result:=RunQuery(SQL);
end;

procedure TFPDDEngine.ApplyParams(DS: TDataset; Params: TParams);
begin
  Raise EDataDict.CreateFmt(SErrApplyParamsNotSupported,[DBType]);
end;

function TFPDDEngine.CreateQuery(SQL: String; DatasetOwner : TComponent): TDataset;
begin
  Raise EDataDict.CreateFmt(SErrOpenQueryNotSupported,[DBType]);
end;

procedure TFPDDEngine.SetQueryStatement(SQL: String; AQuery: TDataset);
begin
  Raise EDataDict.CreateFmt(SErrSetQueryStatementNotSupported,[DBType]);
end;

function TFPDDEngine.GetTableIndexDefs(ATableName: String; Defs: TDDIndexDefs
  ): integer;
begin
  Raise EDataDict.CreateFmt(SErrGetTableIndexDefsNotSupported,[DBType]);
end;

{ ---------------------------------------------------------------------
  TFPDDSQLEngine
  ---------------------------------------------------------------------}

{ Utility functions }

constructor TFPDDSQLEngine.Create;
begin
  FTerminatorChar:=DefaultSQLTerminatorChar;
  FFieldQuoteChar:=DefaultSQLFieldQuoteChar;
  FOptions:=DefaultSQLEngineOptions;
  FMaxLineLength:=DefaultSQLEngineLineLength;
  FIndent:=DefaultSQLEngineIndent;
end;


destructor TFPDDSQLEngine.Destroy;

begin
  FreeAndNil(FReservedWords);
  inherited Destroy;
end;


class function TFPDDSQLEngine.DialectName: String;

begin
  Result:='ANSI';
end;


function TFPDDSQLEngine.GetReservedWords: TStrings;

begin
  if FReservedWords=Nil then
    begin
    FReservedWords:=TStringList.Create;
    FReservedWords.CaseSensitive:=False;
    FillReservedWords(FReservedWords);
    FReservedWords.Sorted:=True;
    FReservedWords.Duplicates:=dupIgnore;
    end;
  Result:=FReservedWords;
end;


procedure TFPDDSQLEngine.FillReservedWords(AList: TStrings);

Const
  ANSIReservedWords : Array[0..199] of String = (
    'ABS','ALL','ALLOCATE','ALTER','AND','ANY','ARE','ARRAY','AS','ASENSITIVE',
    'ASYMMETRIC','AT','ATOMIC','AUTHORIZATION','AVG','BEGIN','BETWEEN','BIGINT','BINARY','BLOB',
    'BOOLEAN','BOTH','BY','CALL','CALLED','CASCADED','CASE','CAST','CEIL','CHAR',
    'CHARACTER','CHECK','CLOB','CLOSE','COLLATE','COLUMN','COMMIT','CONDITION','CONNECT','CONSTRAINT',
    'CONVERT','CORRESPONDING','COUNT','CREATE','CROSS','CUBE','CURRENT','CURRENT_DATE','CURRENT_ROLE','CURRENT_TIME',
    'CURRENT_TIMESTAMP','CURRENT_USER','CURSOR','CYCLE','DATE','DAY','DEALLOCATE','DEC','DECIMAL','DECLARE',
    'DEFAULT','DELETE','DEREF','DESCRIBE','DETERMINISTIC','DISCONNECT','DISTINCT','DOUBLE','DROP','DYNAMIC',
    'EACH','ELEMENT','ELSE','END','ESCAPE','EXCEPT','EXEC','EXECUTE','EXISTS','EXTERNAL',
    'EXTRACT','FALSE','FETCH','FILTER','FLOAT','FOR','FOREIGN','FREE','FROM','FULL',
    'FUNCTION','GET','GLOBAL','GRANT','GROUP','GROUPING','HAVING','HOLD','HOUR','IDENTITY',
    'IN','INDICATOR','INNER','INOUT','INSENSITIVE','INSERT','INT','INTEGER','INTERSECT','INTERVAL',
    'INTO','IS','JOIN','LANGUAGE','LARGE','LATERAL','LEADING','LEFT','LIKE','LOCAL',
    'LOCALTIME','LOCALTIMESTAMP','LOWER','MATCH','MAX','MEMBER','MERGE','METHOD','MIN','MINUTE',
    'MOD','MODIFIES','MODULE','MONTH','MULTISET','NATIONAL','NATURAL','NCHAR','NCLOB','NEW',
    'NO','NONE','NOT','NULL','NUMERIC','OF','OLD','ON','ONLY','OPEN',
    'OR','ORDER','OUT','OUTER','OVER','OVERLAPS','PARAMETER','PARTITION','PRECISION','PREPARE',
    'PRIMARY','PROCEDURE','RANGE','READS','REAL','RECURSIVE','REF','REFERENCES','REFERENCING','RELEASE',
    'RETURN','RETURNS','REVOKE','RIGHT','ROLLBACK','ROLLUP','ROW','ROWS','SAVEPOINT','SCROLL',
    'SEARCH','SECOND','SELECT','SENSITIVE','SESSION_USER','SET','SIMILAR','SMALLINT','SOME','SPECIFIC',
    'SQL','START','STATIC','SUM','SYMMETRIC','SYSTEM','SYSTEM_USER','TABLE','THEN','TIME');
  ANSIReservedWords2 : Array[0..29] of String = (
    'TIMESTAMP','TO','TRAILING','TRANSLATION','TREAT','TRIGGER','TRUE','UNION','UNIQUE','UNKNOWN',
    'UPDATE','UPPER','USER','USING','VALUE','VALUES','VARCHAR','VARYING','WHEN','WHENEVER',
    'WHERE','WINDOW','WITH','WITHIN','WITHOUT','YEAR','KEY','INDEX','VIEW','SCHEMA');

Var
  S : String;

begin
  For S in ANSIReservedWords do
    AList.Add(S);
  For S in ANSIReservedWords2 do
    AList.Add(S);
end;


function TFPDDSQLEngine.GetCanAlterFieldType: Boolean;

begin
  Result:=True;
end;


function TFPDDSQLEngine.GetCanAlterNullability: Boolean;

begin
  Result:=True;
end;


function TFPDDSQLEngine.GetSupportsTransactionalDDL: Boolean;

begin
  Result:=False;
end;


function TFPDDSQLEngine.GetSupportsIdentity: Boolean;

begin
  Result:=True;
end;


function TFPDDSQLEngine.GetSupportsComments: Boolean;

begin
  Result:=True;
end;


function TFPDDSQLEngine.GetSupportsExpressionIndexes: Boolean;

begin
  Result:=True;
end;


function TFPDDSQLEngine.GetSupportsIfNotExists: Boolean;

begin
  Result:=False;
end;


function TFPDDSQLEngine.GetSupportsSchemas: Boolean;

begin
  Result:=True;
end;


function TFPDDSQLEngine.GetStatementTerminator: String;

begin
  Result:=FTerminatorChar;
end;


function TFPDDSQLEngine.GetNeedsSetTerm: Boolean;

begin
  Result:=False;
end;


function TFPDDSQLEngine.GetMaxIdentifierLength: Integer;

begin
  Result:=128;
end;


function TFPDDSQLEngine.GetSupportsDomains: Boolean;

begin
  Result:=True;
end;


function TFPDDSQLEngine.GetSupportsEnumTypes: Boolean;

begin
  Result:=False;
end;


// Dictionary an item, collection or definition belongs to, Nil if unknown.
function DDOwnerDictionary(AObject : TPersistent) : TFPDataDictionary;

Var
  lColl : TCollection;

begin
  Result:=Nil;
  if AObject is TFPDataDictionary then
    Exit(TFPDataDictionary(AObject));
  if AObject is TDDTableDef then
    Exit(TDDTableDef(AObject).DataDictionary);
  if AObject is TDDFieldDef then
    Exit(TDDFieldDef(AObject).DataDictionary);
  if AObject is TDDProcedureParamDef then
    begin
    lColl:=TDDProcedureParamDef(AObject).Collection;
    if (lColl is TDDProcedureParamDefs) and Assigned(TDDProcedureParamDefs(lColl).ProcedureDef) then
      Exit(DDOwnerDictionary(TDDProcedureParamDefs(lColl).ProcedureDef));
    Exit;
    end;
  if AObject is TCollectionItem then
    begin
    lColl:=TCollectionItem(AObject).Collection;
    if lColl is TDDTableCollection then
      Result:=TDDTableCollection(lColl).DataDictionary
    else if lColl is TDDObjectDefs then
      Result:=TDDObjectDefs(lColl).DataDictionary
    else if lColl is TDDTableDefs then
      Result:=TDDTableDefs(lColl).DataDictionary
    else if lColl is TDDSequenceDefs then
      Result:=TDDSequenceDefs(lColl).DataDictionary
    else if lColl is TDDDomainDefs then
      Result:=TDDDomainDefs(lColl).DataDictionary;
    end;
end;


// AExpression in parentheses, unless it is already enclosed in one matching pair.
function DDBracketExpression(const AExpression : String) : String;

Var
  I,lDepth : Integer;
  lEnclosed : Boolean;
  lQuote : Char;

begin
  Result:=Trim(AExpression);
  lEnclosed:=(Length(Result)>1) and (Result[1]='(') and (Result[Length(Result)]=')');
  if lEnclosed then
    begin
    lDepth:=0;
    lQuote:=#0;
    I:=1;
    While lEnclosed and (I<Length(Result)) do
      begin
      if lQuote<>#0 then
        begin
        if Result[I]=lQuote then
          lQuote:=#0;
        end
      else if Result[I] in ['''','"'] then
        lQuote:=Result[I]
      else if Result[I]='(' then
        Inc(lDepth)
      else if Result[I]=')' then
        begin
        Dec(lDepth);
        lEnclosed:=lDepth>0;
        end;
      Inc(I);
      end;
    end;
  if not lEnclosed then
    Result:='('+Result+')';
end;


// Split a semicolon-separated name list into trimmed, non-empty names.
procedure DDSplitNameList(const ANames : String; AList : TStrings);

Var
  lList : TStringList;
  I : Integer;

begin
  AList.Clear;
  lList:=TStringList.Create;
  try
    lList.StrictDelimiter:=True;
    lList.Delimiter:=';';
    lList.DelimitedText:=ANames;
    For I:=0 to lList.Count-1 do
      if Trim(lList[I])<>'' then
        AList.Add(Trim(lList[I]));
  finally
    lList.Free;
  end;
end;


// Length of the longest value of an enum type, at least 1.
function DDEnumLength(AUserType : TDDUserTypeDef) : Integer;

Var
  I : Integer;

begin
  Result:=1;
  For I:=0 to AUserType.Values.Count-1 do
    if Length(AUserType.Values[I])>Result then
      Result:=Length(AUserType.Values[I]);
end;


// Comma-separated string literals of the values of an enum type.
function DDEnumValueList(AEngine : TFPDDSQLEngine; AUserType : TDDUserTypeDef) : String;

Var
  I : Integer;

begin
  Result:='';
  For I:=0 to AUserType.Values.Count-1 do
    begin
    if Result<>'' then
      Result:=Result+', ';
    Result:=Result+AEngine.QuoteString(AUserType.Values[I]);
    end;
end;


// Native type to pass to DataTypeString: ADBTypeName when it may be used for ADictionary or when there is no portable type.
function DDNativeType(AEngine : TFPDDSQLEngine; ADictionary : TFPDataDictionary; AFieldType : TFieldType;
  const ADBTypeName : String) : String;

begin
  if (ADBTypeName<>'') and ((AFieldType=ftUnknown) or AEngine.UseNativeTypes(ADictionary)) then
    Result:=ADBTypeName
  else
    Result:='';
end;


// True if AIndex is created by the primary key, a unique constraint or a foreign key of its table.
function DDIsConstraintIndex(AIndex : TDDIndexDef) : Boolean;

Var
  TD : TDDTableDef;
  lName : String;

begin
  Result:=ixPrimary in AIndex.Options;
  lName:=AIndex.ConstraintName;
  if Result or (lName='') or not (AIndex.Collection is TDDIndexDefs) then
    Exit;
  TD:=TDDIndexDefs(AIndex.Collection).TableDef;
  if TD=Nil then
    Exit;
  Result:=(CompareText(TD.PrimaryKeyConstraintName,lName)=0)
          or (TD.UniqueConstraints.IndexOfUniqueConstraint(lName)<>-1)
          or (TD.ForeignKeys.IndexOfForeignKey(lName)<>-1);
end;


function TFPDDSQLEngine.QualifiedName(const ASchemaName, AName: String): String;

begin
  Result:=IdentifierString(AName);
  if (ASchemaName<>'') and SupportsSchemas then
    Result:=IdentifierString(ASchemaName)+'.'+Result;
end;


function TFPDDSQLEngine.QualifiedNameString(const AName: String): String;

Var
  lSchema,lName : String;

begin
  DDSplitQualifiedName(AName,lSchema,lName);
  Result:=QualifiedName(lSchema,lName);
end;


function TFPDDSQLEngine.TableReference(const ATableName: String; ADictionary: TFPDataDictionary): String;

Var
  lSchema,lName : String;
  TD : TDDTableDef;

begin
  if DDSplitQualifiedName(ATableName,lSchema,lName) then
    Exit(QualifiedName(lSchema,lName));
  TD:=Nil;
  if Assigned(ADictionary) then
    TD:=ADictionary.Tables.FindTable(ATableName);
  if Assigned(TD) then
    Result:=QualifiedName(TD.SchemaName,TD.TableName)
  else
    Result:=IdentifierString(ATableName);
end;


function TFPDDSQLEngine.ObjectTableReference(AItem: TCollectionItem): String;

Var
  TD : TDDTableDef;
  lName : String;

begin
  TD:=Nil;
  if Assigned(AItem) and (AItem.Collection is TDDTableCollection) then
    TD:=TDDTableCollection(AItem.Collection).TableDef;
  if Assigned(TD) then
    Exit(QualifiedName(TD.SchemaName,TD.TableName));
  lName:=ObjectTableName(AItem);
  if Assigned(FTableDef) and (CompareText(lName,FTableDef.TableName)=0) then
    Result:=QualifiedName(FTableDef.SchemaName,FTableDef.TableName)
  else
    Result:=QualifiedNameString(lName);
end;


function TFPDDSQLEngine.UseNativeTypes(ADictionary: TFPDataDictionary): Boolean;

begin
  Result:=Assigned(ADictionary) and (ADictionary.SourceDialect<>'')
          and SameText(ADictionary.SourceDialect,DialectName);
end;


function TFPDDSQLEngine.FieldUserType(FD: TDDFieldDef): TDDUserTypeDef;

Var
  DD : TFPDataDictionary;

begin
  Result:=Nil;
  if Trim(FD.DBTypeName)='' then
    Exit;
  DD:=FD.DataDictionary;
  if Assigned(DD) then
    Result:=DD.UserTypes.FindUserType(Trim(FD.DBTypeName));
end;


function TFPDDSQLEngine.ObjectTableName(AItem: TCollectionItem): String;

begin
  Result:='';
  if Assigned(AItem) and (AItem.Collection is TDDTableCollection) then
    Result:=TDDTableCollection(AItem.Collection).TableName;
  if (Result='') and Assigned(FTableDef) then
    Result:=FTableDef.TableName;
end;


function TFPDDSQLEngine.ObjectTypeSQL(AObjectType: TObjectType): String;

begin
  case AObjectType of
    otTables,otTable : Result:='TABLE';
    otFields,otField : Result:='COLUMN';
    otIndexDefs,otIndexDef : Result:='INDEX';
    otSequenceDefs,otSequenceDef : Result:='SEQUENCE';
    otDomainDefs,otDomainDef : Result:='DOMAIN';
    otForeignKeyDefs,otForeignKeyDef,
    otCheckConstraintDefs,otCheckConstraintDef,
    otUniqueConstraintDefs,otUniqueConstraintDef : Result:='CONSTRAINT';
    otSchemaDefs,otSchemaDef : Result:='SCHEMA';
    otViewDefs,otViewDef : Result:='VIEW';
    otProcedureDefs,otProcedureDef : Result:='PROCEDURE';
    otProcedureParamDefs,otProcedureParamDef : Result:='PARAMETER';
    otTriggerDefs,otTriggerDef : Result:='TRIGGER';
    otExceptionDefs,otExceptionDef : Result:='EXCEPTION';
    otRoleDefs,otRoleDef : Result:='ROLE';
    otUserTypeDefs,otUserTypeDef : Result:='TYPE';
  else
    Result:='';
  end;
end;


function TFPDDSQLEngine.QuoteString(const S: String): String;

begin
  Result:=''''+StringReplace(S,'''','''''',[rfReplaceAll])+'''';
end;


function TFPDDSQLEngine.DataTypeString(AFieldType: TFieldType; ASize, APrecision: Integer; const ADBTypeName: String): String;

begin
  if ADBTypeName<>'' then
    Result:=ADBTypeName
  else
    Result:=FieldTypeString(AFieldType,ASize,APrecision);
end;


function TFPDDSQLEngine.NameListString(const ANames: String): String;

Var
  lList : TStringList;
  I : Integer;

begin
  Result:='';
  lList:=TStringList.Create;
  try
    lList.StrictDelimiter:=True;
    lList.Delimiter:=';';
    lList.DelimitedText:=ANames;
    For I:=0 to lList.Count-1 do
      if Trim(lList[I])<>'' then
        begin
        if Result<>'' then
          Result:=Result+', ';
        Result:=Result+IdentifierString(Trim(lList[I]));
        end;
  finally
    lList.Free;
  end;
end;


function TFPDDSQLEngine.QuoteIdentifier(const AIdentifier: String): String;

begin
  Result:=FFieldQuoteChar+StringReplace(AIdentifier,FFieldQuoteChar,FFieldQuoteChar+FFieldQuoteChar,[rfReplaceAll])+FFieldQuoteChar;
end;


function TFPDDSQLEngine.NeedsQuoting(const AIdentifier: String): Boolean;

Var
  I : Integer;

begin
  Result:=False;
  if AIdentifier='' then
    Exit;
  Result:=not (AIdentifier[1] in ['A'..'Z','a'..'z','_']);
  I:=2;
  While (not Result) and (I<=Length(AIdentifier)) do
    begin
    Result:=not (AIdentifier[I] in ['A'..'Z','a'..'z','0'..'9','_']);
    Inc(I);
    end;
  if not Result then
    Result:=IsReservedWord(AIdentifier);
end;


function TFPDDSQLEngine.IdentifierString(const AIdentifier: String): String;

begin
  if (eoQuoteFieldNames in Options) or NeedsQuoting(AIdentifier) then
    Result:=QuoteIdentifier(AIdentifier)
  else
    Result:=AIdentifier;
end;


function TFPDDSQLEngine.IsReservedWord(const AWord: String): Boolean;

begin
  Result:=ReservedWords.IndexOf(AWord)<>-1;
end;


function TFPDDSQLEngine.TargetVersionAtLeast(AMajor: Integer; AMinor: Integer): Boolean;

Var
  lMajor,lMinor,P : Integer;
  S : String;

begin
  S:=Trim(FTargetVersion);
  if S='' then
    Exit(True);
  P:=Pos('.',S);
  if P=0 then
    begin
    lMajor:=StrToIntDef(S,0);
    lMinor:=0;
    end
  else
    begin
    lMajor:=StrToIntDef(Copy(S,1,P-1),0);
    S:=Copy(S,P+1,Length(S)-P);
    P:=Pos('.',S);
    if P>0 then
      S:=Copy(S,1,P-1);
    lMinor:=StrToIntDef(S,0);
    end;
  Result:=(lMajor>AMajor) or ((lMajor=AMajor) and (lMinor>=AMinor));
end;


function TFPDDSQLEngine.NativeTypeToFieldType(const ADBTypeName: String; out ASize, APrecision: Integer): TFieldType;

Var
  lName,lArgs : String;
  P,Q,lArg1,lArg2 : Integer;

begin
  ASize:=0;
  APrecision:=0;
  lName:=UpperCase(Trim(ADBTypeName));
  lArg1:=0;
  lArg2:=0;
  P:=Pos('(',lName);
  if P>0 then
    begin
    Q:=Pos(')',lName);
    if Q<P then
      Q:=Length(lName)+1;
    lArgs:=Copy(lName,P+1,Q-P-1);
    lName:=Trim(Copy(lName,1,P-1));
    Q:=Pos(',',lArgs);
    if Q>0 then
      begin
      lArg1:=StrToIntDef(Trim(Copy(lArgs,1,Q-1)),0);
      lArg2:=StrToIntDef(Trim(Copy(lArgs,Q+1,Length(lArgs)-Q)),0);
      end
    else
      lArg1:=StrToIntDef(Trim(lArgs),0);
    end;
  case lName of
    'VARCHAR','CHARACTER VARYING','CHAR VARYING','NVARCHAR','NATIONAL CHARACTER VARYING' :
      begin
      Result:=ftString;
      ASize:=lArg1;
      end;
    'CHAR','CHARACTER','NCHAR','NATIONAL CHARACTER' :
      begin
      Result:=ftFixedChar;
      ASize:=lArg1;
      if ASize=0 then
        ASize:=1;
      end;
    'SMALLINT' : Result:=ftSmallint;
    'INT','INTEGER' : Result:=ftInteger;
    'BIGINT' : Result:=ftLargeint;
    'REAL','FLOAT','DOUBLE','DOUBLE PRECISION' : Result:=ftFloat;
    'DECIMAL','NUMERIC','DEC' :
      begin
      if lArg1>18 then
        Result:=ftFMTBcd
      else
        Result:=ftBCD;
      APrecision:=lArg1;
      ASize:=lArg2;
      end;
    'DATE' : Result:=ftDate;
    'TIME' : Result:=ftTime;
    'TIMESTAMP' : Result:=ftDateTime;
    'BOOLEAN','BOOL' : Result:=ftBoolean;
    'BINARY' :
      begin
      Result:=ftBytes;
      ASize:=lArg1;
      end;
    'VARBINARY','BINARY VARYING' :
      begin
      Result:=ftVarBytes;
      ASize:=lArg1;
      end;
    'BLOB','BINARY LARGE OBJECT' : Result:=ftBlob;
    'CLOB','CHARACTER LARGE OBJECT','NCLOB','TEXT' : Result:=ftMemo;
  else
    if (Copy(lName,1,5)='TIME ') then
      Result:=ftTime
    else if (Copy(lName,1,10)='TIMESTAMP ') then
      Result:=ftDateTime
    else
      Result:=ftUnknown;
  end;
end;


function TFPDDSQLEngine.CreateCheckConstraintSQL(ACheck: TDDCheckConstraintDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(ACheck)
          +' ADD CONSTRAINT '+IdentifierString(ACheck.ConstraintName)+' CHECK '+DDBracketExpression(ACheck.Expression);
end;


function TFPDDSQLEngine.CreateUniqueConstraintSQL(AUnique: TDDUniqueConstraintDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AUnique)
          +' ADD CONSTRAINT '+IdentifierString(AUnique.ConstraintName)
          +' UNIQUE ('+NameListString(AUnique.Fields)+')';
end;


function TFPDDSQLEngine.CreateViewSQL(AView: TDDViewDef): String;

begin
  Result:='CREATE ';
  if AView.Materialized then
    Result:=Result+'MATERIALIZED ';
  Result:=Result+'VIEW '+QualifiedName(AView.SchemaName,AView.ViewName);
  if AView.ColumnNames<>'' then
    Result:=Result+' ('+NameListString(AView.ColumnNames)+')';
  Result:=Result+' AS'+LineEnding+AView.Source;
  case AView.CheckOption of
    vcLocal : Result:=Result+LineEnding+'WITH LOCAL CHECK OPTION';
    vcCascaded : Result:=Result+LineEnding+'WITH CASCADED CHECK OPTION';
  else
    ;
  end;
end;


function TFPDDSQLEngine.CreateTriggerSQL(ATrigger: TDDTriggerDef): String;

Const
  TimingNames : Array[TDDTriggerTiming] of String = ('BEFORE','AFTER','INSTEAD OF');
  EventNames : Array[TDDTriggerEvent] of String = ('INSERT','UPDATE','DELETE','TRUNCATE',
    'CONNECT','DISCONNECT','TRANSACTION START','TRANSACTION COMMIT','TRANSACTION ROLLBACK',
    'ANY DDL STATEMENT');

Var
  E : TDDTriggerEvent;
  lEvents : String;

begin
  lEvents:='';
  For E in ATrigger.Events do
    begin
    if lEvents<>'' then
      lEvents:=lEvents+' OR ';
    lEvents:=lEvents+EventNames[E];
    if (E=teUpdate) and (ATrigger.UpdateFields<>'') then
      lEvents:=lEvents+' OF '+NameListString(ATrigger.UpdateFields);
    end;
  Result:='CREATE TRIGGER '+IdentifierString(ATrigger.TriggerName);
  if ATrigger.TableName='' then
    Result:=Result+' ON '+lEvents
  else
    begin
    Result:=Result+' '+TimingNames[ATrigger.Timing]+' '+lEvents
            +' ON '+TableReference(ATrigger.TableName,DDOwnerDictionary(ATrigger));
    if ATrigger.ForEachRow then
      Result:=Result+' FOR EACH ROW'
    else
      Result:=Result+' FOR EACH STATEMENT';
    if ATrigger.WhenClause<>'' then
      Result:=Result+' WHEN '+DDBracketExpression(ATrigger.WhenClause);
    end;
  Result:=Result+LineEnding+ATrigger.Body;
end;


function TFPDDSQLEngine.CreateProcedureSQL(AProc: TDDProcedureDef): String;

Const
  DirectionNames : Array[TDDParamDirection] of String = ('IN ','OUT ','INOUT ','');

Var
  I : Integer;
  P : TDDProcedureParamDef;
  lParams : String;
  DD : TFPDataDictionary;

begin
  DD:=DDOwnerDictionary(AProc);
  lParams:='';
  For I:=0 to AProc.Params.Count-1 do
    begin
    P:=AProc.Params[I];
    if P.Direction=pdResult then
      Continue;
    if lParams<>'' then
      lParams:=lParams+', ';
    lParams:=lParams+DirectionNames[P.Direction]+IdentifierString(P.ParamName)+' '
             +DataTypeString(P.FieldType,P.Size,P.Precision,DDNativeType(Self,DD,P.FieldType,P.DBTypeName));
    if P.DefaultValue<>'' then
      lParams:=lParams+' DEFAULT '+P.DefaultValue;
    end;
  if AProc.Kind=pkFunction then
    Result:='CREATE FUNCTION '
  else
    Result:='CREATE PROCEDURE ';
  Result:=Result+QualifiedName(AProc.SchemaName,AProc.ProcedureName)+' ('+lParams+')';
  if (AProc.Kind=pkFunction) and ((AProc.ReturnType<>'') or (AProc.ReturnFieldType<>ftUnknown)) then
    Result:=Result+' RETURNS '+DataTypeString(AProc.ReturnFieldType,0,0,
                                              DDNativeType(Self,DD,AProc.ReturnFieldType,AProc.ReturnType));
  if AProc.Language<>'' then
    Result:=Result+' LANGUAGE '+AProc.Language;
  if AProc.Deterministic then
    Result:=Result+' DETERMINISTIC';
  case AProc.DataAccess of
    dacContainsSQL : Result:=Result+' CONTAINS SQL';
    dacNoSQL : Result:=Result+' NO SQL';
    dacReadsSQLData : Result:=Result+' READS SQL DATA';
    dacModifiesSQLData : Result:=Result+' MODIFIES SQL DATA';
  end;
  case AProc.SQLSecurity of
    sqsDefiner : Result:=Result+' SQL SECURITY DEFINER';
    sqsInvoker : Result:=Result+' SQL SECURITY INVOKER';
  end;
  Result:=Result+LineEnding+AProc.Body;
end;


function TFPDDSQLEngine.CreateExceptionSQL(AException: TDDExceptionDef): String;

begin
  Result:='';
end;


function TFPDDSQLEngine.CreateSchemaSQL(ASchema: TDDSchemaDef): String;

begin
  if SupportsSchemas then
    Result:='CREATE SCHEMA '+IdentifierString(ASchema.SchemaName)
  else
    Result:='';
end;


function TFPDDSQLEngine.CreateRoleSQL(ARole: TDDRoleDef): String;

begin
  Result:='CREATE ROLE '+IdentifierString(ARole.RoleName);
end;


function TFPDDSQLEngine.CreateUserTypeSQL(AUserType: TDDUserTypeDef): String;

Var
  I : Integer;
  F : TDDFieldDef;
  DD : TFPDataDictionary;
  lName : String;

begin
  Result:='';
  DD:=DDOwnerDictionary(AUserType);
  lName:=QualifiedName(AUserType.SchemaName,AUserType.TypeName);
  case AUserType.Kind of
    utEnum :
      if SupportsEnumTypes then
        Result:='CREATE TYPE '+lName+' AS ENUM ('+DDEnumValueList(Self,AUserType)+')'
      else if SupportsDomains then
        begin
        Result:='CREATE DOMAIN '+lName+' AS '+FieldTypeString(ftString,DDEnumLength(AUserType),0);
        if AUserType.Values.Count>0 then
          Result:=Result+' CHECK (VALUE IN ('+DDEnumValueList(Self,AUserType)+'))';
        end;
    utComposite :
      begin
      Result:='CREATE TYPE '+lName+' AS (';
      For I:=0 to AUserType.Fields.Count-1 do
        begin
        F:=AUserType.Fields[I];
        if I>0 then
          Result:=Result+', ';
        Result:=Result+IdentifierString(F.FieldName)+' '
                +DataTypeString(F.FieldType,F.Size,F.Precision,DDNativeType(Self,DD,F.FieldType,F.DBTypeName));
        end;
      Result:=Result+')';
      end;
    utAlias :
      if SupportsDomains then
        Result:='CREATE DOMAIN '+lName+' AS '
                +DataTypeString(AUserType.FieldType,AUserType.Size,AUserType.Precision,
                                DDNativeType(Self,DD,AUserType.FieldType,AUserType.DBTypeName));
  end;
end;


function TFPDDSQLEngine.CreateCommentSQL(AObjectType: TObjectType; const AObjectName, AComment: String): String;

Var
  lParts : TStringList;
  lKind,lName,lTable : String;

begin
  lKind:=ObjectTypeSQL(AObjectType);
  lParts:=TStringList.Create;
  try
    lParts.StrictDelimiter:=True;
    lParts.Delimiter:='.';
    lParts.DelimitedText:=AObjectName;
    if ((lKind='COLUMN') or (lKind='CONSTRAINT')) and (lParts.Count>1) then
      begin
      lName:=IdentifierString(lParts[lParts.Count-1]);
      if lParts.Count>2 then
        lTable:=QualifiedName(lParts[lParts.Count-3],lParts[lParts.Count-2])
      else
        lTable:=IdentifierString(lParts[0]);
      if lKind='COLUMN' then
        Result:='COMMENT ON COLUMN '+lTable+'.'+lName
      else
        Result:='COMMENT ON CONSTRAINT '+lName+' ON '+lTable;
      end
    else if lParts.Count=2 then
      Result:='COMMENT ON '+lKind+' '+QualifiedName(lParts[0],lParts[1])
    else
      Result:='COMMENT ON '+lKind+' '+IdentifierString(AObjectName);
  finally
    lParts.Free;
  end;
  Result:=Result+' IS '+QuoteString(AComment);
end;


// Comma-separated SQL names of a set of privileges; ALL PRIVILEGES for the empty set.
function GrantPrivilegesSQL(APrivileges : TDDGrantPrivileges) : String;

Const
  PrivilegeNames : Array[TDDGrantPrivilege] of String = ('SELECT','INSERT','UPDATE','DELETE',
    'REFERENCES','EXECUTE','USAGE','TRIGGER','TRUNCATE','CREATE','ALTER','DROP');

Var
  P : TDDGrantPrivilege;

begin
  Result:='';
  For P in APrivileges do
    begin
    if Result<>'' then
      Result:=Result+', ';
    Result:=Result+PrivilegeNames[P];
    end;
  if Result='' then
    Result:='ALL PRIVILEGES';
end;


// Object type keyword and qualified name of the object of a grant, as used after ON.
function GrantObjectSQL(AEngine : TFPDDSQLEngine; AGrant : TDDGrantDef) : String;

Var
  DD : TFPDataDictionary;
  lItem : TCollectionItem;
  lKind,lName,lSchema : String;

begin
  lKind:=AEngine.ObjectTypeSQL(AGrant.ObjectType);
  if (lKind='TABLE') or (lKind='VIEW') then
    lKind:='';
  DD:=DDOwnerDictionary(AGrant);
  lItem:=Nil;
  if Assigned(DD) and (Pos('.',AGrant.ObjectName)=0) then
    case AGrant.ObjectType of
      otTables,otTable : lItem:=DD.Tables.FindTable(AGrant.ObjectName);
      otViewDefs,otViewDef : lItem:=DD.Views.FindView(AGrant.ObjectName);
      otProcedureDefs,otProcedureDef : lItem:=DD.Procedures.FindProcedure(AGrant.ObjectName);
      otSequenceDefs,otSequenceDef : lItem:=DD.Sequences.FindSequence(AGrant.ObjectName);
      otDomainDefs,otDomainDef : lItem:=DD.Domains.FindDomain(AGrant.ObjectName);
      otUserTypeDefs,otUserTypeDef : lItem:=DD.UserTypes.FindUserType(AGrant.ObjectName);
    else
      ;
    end;
  if Assigned(lItem) then
    begin
    DDItemNameAndSchema(lItem,lName,lSchema);
    Result:=AEngine.QualifiedName(lSchema,lName);
    end
  else if AGrant.ObjectType in [otSchemaDefs,otSchemaDef] then
    Result:=AEngine.IdentifierString(AGrant.ObjectName)
  else
    Result:=AEngine.QualifiedNameString(AGrant.ObjectName);
  if lKind<>'' then
    Result:=lKind+' '+Result;
end;


function TFPDDSQLEngine.CreateGrantSQL(AGrant: TDDGrantDef): String;

begin
  if AGrant.ObjectType=otRoleDef then
    Result:='GRANT '+IdentifierString(AGrant.ObjectName)+' TO '+IdentifierString(AGrant.Grantee)
  else
    begin
    Result:='GRANT '+GrantPrivilegesSQL(AGrant.Privileges);
    if AGrant.FieldNames<>'' then
      Result:=Result+' ('+NameListString(AGrant.FieldNames)+')';
    Result:=Result+' ON '+GrantObjectSQL(Self,AGrant)+' TO '+IdentifierString(AGrant.Grantee);
    end;
  if AGrant.WithGrantOption then
    if AGrant.ObjectType=otRoleDef then
      Result:=Result+' WITH ADMIN OPTION'
    else
      Result:=Result+' WITH GRANT OPTION';
end;


function TFPDDSQLEngine.RevokeGrantSQL(AGrant: TDDGrantDef): String;

begin
  if AGrant.ObjectType=otRoleDef then
    Result:='REVOKE '+IdentifierString(AGrant.ObjectName)+' FROM '+IdentifierString(AGrant.Grantee)
  else
    begin
    Result:='REVOKE '+GrantPrivilegesSQL(AGrant.Privileges);
    if AGrant.FieldNames<>'' then
      Result:=Result+' ('+NameListString(AGrant.FieldNames)+')';
    Result:=Result+' ON '+GrantObjectSQL(Self,AGrant)+' FROM '+IdentifierString(AGrant.Grantee);
    end;
end;


function TFPDDSQLEngine.DropTableSQL(ATable: TDDTableDef): String;

begin
  Result:='DROP TABLE '+TableNameString(ATable);
end;


function TFPDDSQLEngine.DropIndexSQL(AIndex: TDDIndexDef): String;

Var
  TD : TDDTableDef;

begin
  TD:=Nil;
  if AIndex.Collection is TDDIndexDefs then
    TD:=TDDIndexDefs(AIndex.Collection).TableDef;
  if Assigned(TD) then
    Result:='DROP INDEX '+QualifiedName(TD.SchemaName,AIndex.IndexName)
  else
    Result:='DROP INDEX '+IdentifierString(AIndex.IndexName);
end;


function TFPDDSQLEngine.DropForeignKeySQL(AForeignKey: TDDForeignKeyDef): String;

Var
  TD : TDDTableDef;

begin
  TD:=Nil;
  if AForeignKey.Collection is TDDForeignKeyDefs then
    TD:=TDDForeignKeyDefs(AForeignKey.Collection).TableDef;
  if Assigned(TD) then
    Result:=DropConstraintSQL(DDQualifiedItemName(TD),AForeignKey.KeyName)
  else
    Result:=DropConstraintSQL(ObjectTableName(AForeignKey),AForeignKey.KeyName);
end;


function TFPDDSQLEngine.DropConstraintSQL(const ATableName, AConstraintName: String): String;

begin
  Result:='ALTER TABLE '+QualifiedNameString(ATableName)+' DROP CONSTRAINT '+IdentifierString(AConstraintName);
end;


function TFPDDSQLEngine.DropViewSQL(AView: TDDViewDef): String;

begin
  if AView.Materialized then
    Result:='DROP MATERIALIZED VIEW '
  else
    Result:='DROP VIEW ';
  Result:=Result+QualifiedName(AView.SchemaName,AView.ViewName);
end;


function TFPDDSQLEngine.DropTriggerSQL(ATrigger: TDDTriggerDef): String;

begin
  Result:='DROP TRIGGER '+IdentifierString(ATrigger.TriggerName);
end;


function TFPDDSQLEngine.DropProcedureSQL(AProc: TDDProcedureDef): String;

begin
  if AProc.Kind=pkFunction then
    Result:='DROP FUNCTION '
  else
    Result:='DROP PROCEDURE ';
  Result:=Result+QualifiedName(AProc.SchemaName,AProc.ProcedureName);
end;


function TFPDDSQLEngine.DropSequenceSQL(ASequence: TDDSequenceDef): String;

begin
  Result:='DROP SEQUENCE '+QualifiedName(ASequence.SchemaName,ASequence.SequenceName);
end;


function TFPDDSQLEngine.DropDomainSQL(ADomain: TDDDomainDef): String;

begin
  Result:='DROP DOMAIN '+QualifiedName(ADomain.SchemaName,ADomain.DomainName);
end;


function TFPDDSQLEngine.DropExceptionSQL(AException: TDDExceptionDef): String;

begin
  Result:='';
end;


function TFPDDSQLEngine.DropSchemaSQL(ASchema: TDDSchemaDef): String;

begin
  if SupportsSchemas then
    Result:='DROP SCHEMA '+IdentifierString(ASchema.SchemaName)
  else
    Result:='';
end;


function TFPDDSQLEngine.DropRoleSQL(ARole: TDDRoleDef): String;

begin
  Result:='DROP ROLE '+IdentifierString(ARole.RoleName);
end;


function TFPDDSQLEngine.DropUserTypeSQL(AUserType: TDDUserTypeDef): String;

Var
  lName : String;

begin
  Result:='';
  lName:=QualifiedName(AUserType.SchemaName,AUserType.TypeName);
  case AUserType.Kind of
    utEnum :
      if SupportsEnumTypes then
        Result:='DROP TYPE '+lName
      else if SupportsDomains then
        Result:='DROP DOMAIN '+lName;
    utComposite :
      Result:='DROP TYPE '+lName;
    utAlias :
      if SupportsDomains then
        Result:='DROP DOMAIN '+lName;
  end;
end;


function TFPDDSQLEngine.AddFieldSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' ADD '+FieldDeclarationString(AField);
end;


function TFPDDSQLEngine.DropFieldSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' DROP '+FieldNameString(AField);
end;


function TFPDDSQLEngine.AlterFieldTypeSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' ALTER COLUMN '+FieldNameString(AField)
          +' SET DATA TYPE '+FieldTypeString(AField);
end;


function TFPDDSQLEngine.AlterFieldNullSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' ALTER COLUMN '+FieldNameString(AField);
  if AField.Required then
    Result:=Result+' SET NOT NULL'
  else
    Result:=Result+' DROP NOT NULL';
end;


function TFPDDSQLEngine.AlterFieldDefaultSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' ALTER COLUMN '+FieldNameString(AField);
  if AField.DBDefault<>'' then
    Result:=Result+' SET DEFAULT '+AField.DBDefault
  else
    Result:=Result+' DROP DEFAULT';
end;


function TFPDDSQLEngine.RenameFieldSQL(AField: TDDFieldDef; const ANewName: String): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' RENAME COLUMN '+FieldNameString(AField)
          +' TO '+IdentifierString(ANewName);
end;


function TFPDDSQLEngine.RenameTableSQL(ATable: TDDTableDef; const ANewName: String): String;

begin
  Result:='ALTER TABLE '+TableNameString(ATable)+' RENAME TO '+IdentifierString(ANewName);
end;


function TFPDDSQLEngine.SetSequenceValueSQL(ASequence: TDDSequenceDef; AValue: Int64): String;

begin
  Result:='ALTER SEQUENCE '+QualifiedName(ASequence.SchemaName,ASequence.SequenceName)
          +' RESTART WITH '+IntToStr(AValue);
end;


procedure TFPDDSQLEngine.CreateTableExtraSQLStrings(ATable: TDDTableDef; ADDL, AProcedural: TStrings);

begin
end;


procedure TFPDDSQLEngine.CheckTableDef;
begin
  If (FTableDef=Nil) then
    Raise EDataDict.Create(SErrMissingTableDef);
end;

procedure TFPDDSQLEngine.NoIndent;
begin
  FNoIndent:=True;
end;

procedure TFPDDSQLEngine.ResetLine;
begin
  FLastLength:=0;
  NoIndent;
end;

procedure TFPDDSQLEngine.FixUpStatement(var Res: String; ForceTerminator : Boolean = False);

Var
  L : Integer;

begin
  Res:=Trim(Res);
  if (eoAddTerminator in Options) or ForceTerminator then
    begin
    L:=Length(Res);
    If (L=0) or (Res[L]<>FTerminatorChar) then
      Res:=Res+FTerminatorChar;
    end;
end;

procedure TFPDDSQLEngine.FixUpStatement(SQL: TStrings; ForceTerminator: Boolean = False);

Var
  S : String;

begin
  If (SQL.Count>0) then
    begin
    S:=SQL[SQL.Count-1];
    FixupStatement(S,ForceTerminator);
    SQL[SQL.Count-1]:=S;
    end;
end;

Procedure TFPDDSQLEngine.AddToStringLN(Var Res : String;const S : String);

begin
  AddToString(Res,S);
  Res:=Res+LineEnding;
  FLastLength:=0;
end;

procedure TFPDDSQLEngine.AddToString(Var Res: String; S: String);
begin
  If (FMaxLineLength>0) and (FLastLength>0) and (FLastLength+Length(S)+1>FMaxLineLength) then
    begin
    FLastLength:=0;
    Res:=Res+LineEnding;
    end
  else If (FLastLength<>0) and (S<>'') then
    S:=' '+S;
  If (FLastlength=0) then
    begin
    If not FNoIndent then
      begin
      Res:=Res+StringOfChar(' ',Indent);
      FLastlength:=FlastLength+Indent;
      end;
    end;
  FLastLength:=FLastLength+Length(S);
  FNoIndent:=False;
  Res:=Res+S;
end;

procedure TFPDDSQLEngine.AddFieldString(var Res: String; const S: String);
begin
  If eoLineFeedAfterField in FOptions then
    AddToStringLn(Res,S)
  else
    AddToString(Res,S)
end;

function TFPDDSQLEngine.CreateAndTerm(FD: TDDFieldDef; UseOldParam: Boolean
  ): string;
begin
  Result:=FieldNameString(FD)+' = '+FieldParamString(FD,UseOldParam);
  if (eoAndTermsInBrackets in FOptions) then
    Result:='('+Result+')';
end;

function TFPDDSQLEngine.CreateWhereSQL(var Res : String;FieldList: TFPDDFieldList; UseOldParam:Boolean): String;

Var
  i : Integer;
  FD : TDDFieldDef;
  S : String;

begin
  Result:='';
  If Assigned(FieldList) and (FieldList.Count>0) then
    begin
    For i:=0 to FieldList.Count-1 do
      begin
      FD:=FieldList[i];
      S:=CreateAndTerm(FD,UseOldParam);
      If (I>0) then
        S:=SAnd+' '+S;
      If eoLineFeedAfterAndTerm in Options then
        AddToStringLN(Res,S)
      else
        AddToString(Res,S);
      end;
    end;
end;

procedure TFPDDSQLEngine.AddWhereClause(var Res: String;
  FieldList: TFPDDFieldList; UseOldParam: Boolean);
begin
  If Assigned(FieldList) and (FieldList.Count>0) then
    begin
    NoIndent;
    AddToStringLn(Res,SWhere);
    CreateWhereSQL(Res,FieldList,UseOldParam);
    end;
end;

{ Functions with engine-specific strings in it. Can be overridden }

function TFPDDSQLEngine.FieldNameString(FD: TDDFieldDef): string;
begin
  Result:=IdentifierString(FD.FieldName);
end;

function TFPDDSQLEngine.TableNameString(TD: TDDTableDef): string;
begin
  Result:=QualifiedName(TD.SchemaName,TD.TableName);
end;

function TFPDDSQLEngine.FieldParamString(FD: TDDFieldDef; UseOldParam: Boolean
  ): string;
begin
  Result:=FD.FieldName;
  If UseOldParam then
    Result:=SOLD+Result;
  Result:=':'+Result;
end;

function TFPDDSQLEngine.FieldTypeString(FD : TDDFieldDef) : String;

Var
  UT : TDDUserTypeDef;
  D : TDDDomainDef;
  DD : TFPDataDictionary;

begin
  DD:=FD.DataDictionary;
  UT:=FieldUserType(FD);
  if Assigned(UT) then
    begin
    if (UT.Kind=utComposite) or ((UT.Kind=utEnum) and (SupportsEnumTypes or SupportsDomains))
       or ((UT.Kind=utAlias) and SupportsDomains) then
      Result:=QualifiedName(UT.SchemaName,UT.TypeName)
    else if UT.Kind=utEnum then
      Result:=FieldTypeString(ftString,DDEnumLength(UT),0)
    else
      Result:=DataTypeString(UT.FieldType,UT.Size,UT.Precision,DDNativeType(Self,DD,UT.FieldType,UT.DBTypeName));
    end
  else if FD.DomainName<>'' then
    begin
    D:=FD.Domain;
    if (D=Nil) and Assigned(DD) then
      D:=DD.Domains.FindDomain(FD.DomainName);
    if Assigned(D) then
      Result:=QualifiedName(D.SchemaName,D.DomainName)
    else
      Result:=QualifiedNameString(FD.DomainName);
    end
  else if (FD.DBTypeName<>'') and ((FD.FieldType=ftUnknown) or UseNativeTypes(DD)) then
    Result:=FD.DBTypeName
  else
    Result:=FieldTypeString(FD.FieldType,FD.Size,FD.Precision);
end;


Function TFPDDSQLEngine.FieldTypeString(FT : TFieldType; ASize,APrecision : Integer) : String;
{
ftUnknown, ftString, ftSmallint, ftInteger, ftWord,
    ftBoolean, ftFloat, ftCurrency, ftBCD, ftDate,  ftTime, ftDateTime,
    ftBytes, ftVarBytes, ftAutoInc, ftBlob, ftMemo, ftGraphic, ftFmtMemo,
    ftParadoxOle, ftDBaseOle, ftTypedBinary, ftCursor, ftFixedChar,
    ftWideString, ftLargeint, ftADT, ftArray, ftReference,
    ftDataSet, ftOraBlob, ftOraClob, ftVariant, ftInterface,
    ftIDispatch, ftGuid, ftTimeStamp, ftFMTBcd}
begin
  Result:=SQLFieldTypes[FT];
  If (Result='') then
    Raise EDataDict.CreateFmt(SErrFieldTypeNotSupported,[GetEnumName(TypeInfo(TFieldType),Ord(FT))]);
  case FT of
    ftString,
    ftFixedChar,
    ftWideString,
    ftFixedWideChar,
    ftBytes,
    ftVarBytes :
      Result:=Result+Format('(%d)',[ASize]);
    ftBCD,
    ftFMTBCD :
      Result:=Result+Format('(%d,%d)',[APrecision,ASize]);
  end;
end;

function TFPDDSQLEngine.FieldDefaultString(FD : TDDFieldDef) : String;

begin
  Result:=SDefault+' '+FD.DBDefault;
end;

function TFPDDSQLEngine.FieldCheckString(FD : TDDFieldDef) : String;

Var
  UT : TDDUserTypeDef;

begin
  Result:=Trim(FD.Constraint);
  If (Result<>'') then
    Result:=SCheck+' '+DDBracketExpression(Result);
  UT:=FieldUserType(FD);
  if Assigned(UT) and (UT.Kind=utEnum) and (UT.Values.Count>0)
     and not (SupportsEnumTypes or SupportsDomains) then
    begin
    if Result<>'' then
      Result:=Result+' ';
    Result:=Result+SCheck+' ('+FieldNameString(FD)+' IN ('+DDEnumValueList(Self,UT)+'))';
    end;
end;

function TFPDDSQLEngine.FieldDeclarationString(FD : TDDFieldDef) : String;

var
  S : String;

begin
  Result:=FieldNameString(FD)+' '+FieldTypeString(FD);
  If (FD.CharacterSet<>'') and (FD.DomainName='') and (FieldUserType(FD)=Nil)
     and (DDNativeType(Self,FD.DataDictionary,FD.FieldType,FD.DBTypeName)='') then
    Result:=Result+' CHARACTER SET '+IdentifierString(FD.CharacterSet);
  if FD.ComputedExpression<>'' then
    begin
    Result:=Result+' GENERATED ALWAYS AS '+DDBracketExpression(FD.ComputedExpression);
    if FD.ComputedStored then
      Result:=Result+' STORED';
    end
  else if (FD.IdentityKind in [ikByDefault,ikAlways]) and SupportsIdentity then
    begin
    if FD.IdentityKind=ikAlways then
      Result:=Result+' GENERATED ALWAYS AS IDENTITY'
    else
      Result:=Result+' GENERATED BY DEFAULT AS IDENTITY';
    S:='';
    if FD.IdentityStart<>0 then
      S:='START WITH '+IntToStr(FD.IdentityStart);
    if FD.IdentityIncrement<>0 then
      begin
      if S<>'' then
        S:=S+' ';
      S:=S+'INCREMENT BY '+IntToStr(FD.IdentityIncrement);
      end;
    if S<>'' then
      Result:=Result+' ('+S+')';
    end
  else If (FD.DBDefault<>'') then
    Result:=Result+' '+FieldDefaultString(FD);
  If FD.Required then
    Result:=Result+' '+SNotNull;
  S:=FieldCheckString(FD);
  If (S<>'') then
    Result:=Result+' '+S;
  if FD.Collation<>'' then
    Result:=Result+' COLLATE '+IdentifierString(FD.Collation);
end;

{ SQL Creation functions. Can be overridden if needed. }

function TFPDDSQLEngine.CreateSelectSQL(FieldList, KeyFields: TFPDDFieldList
  ): String;

Var
  i : Integer;
  FD : TDDFieldDef;
  S : String;

begin
  CheckTableDef;
  Result:='';
  ResetLine;
  AddToStringLn(Result,SSelect);
  For i:=0 to FieldList.Count-1 do
    begin
    FD:=FieldList[i];
    S:=FieldNameString(FD);
    If (I<FieldList.Count-1) then
      S:=S+',';
    AddFieldString(Result,S);
    end;
  If Not (eoLineFeedAfterField in FOptions) then
    AddToStringLn(Result,'');
  NoIndent;
  AddToStringLn(Result,SFrom);
  AddToStringLn(Result,TableNameString(TableDef));
  AddWhereClause(Result,KeyFields,False);
  FixUpStatement(Result);
end;


function TFPDDSQLEngine.CreateInsertSQL(FieldList: TFPDDFieldList): String;

Var
  i : Integer;
  FD : TDDFieldDef;
  S : String;

begin
  CheckTableDef;
  Result:='';
  ResetLine;
  AddToString(Result,SInsertInto);
  AddToStringLn(Result,TableNameString(TableDef));
  For i:=0 to FieldList.Count-1 do
    begin
    FD:=FieldList[i];
    S:=FieldNameString(FD);
    If (I=0) then
      S:='('+S;
    If (I<FieldList.Count-1) then
      S:=S+','
    else
      S:=S+')';
    AddFieldString(Result,S);
    end;
  If Not (eoLineFeedAfterField in FOptions) then
    AddToStringLn(Result,'');
  NoIndent;
  AddToStringLn(Result,SValues);
  For i:=0 to FieldList.Count-1 do
    begin
    FD:=FieldList[i];
    S:=FieldParamString(FD,False);
    If (I=0) then
      S:='('+S;
    If (I<FieldList.Count-1) then
      S:=S+','
    else
      S:=S+')';
    AddFieldString(Result,S);
    end;
  FixUpStatement(Result);
end;

function TFPDDSQLEngine.CreateUpdateSQL(FieldList, KeyFields: TFPDDFieldList
  ): String;

Var
  i : Integer;
  FD : TDDFieldDef;
  S : String;

begin
  CheckTableDef;
  ResetLine;
  Result:='';
  AddToString(Result,SUPDATE);
  AddToStringLN(Result,TableNameString(TableDef));
  NoIndent;
  AddToStringLN(Result,SSET);
  If Assigned(FieldList) and (FieldList.Count>0) then
    begin
    For i:=0 to FieldList.Count-1 do
      begin
      FD:=FieldList[i];
      S:=FieldNameString(FD)+' = '+FieldParamString(FD,False);
      If (I<FieldList.Count-1) then
        S:=S+',';
      AddFieldString(Result,S);
      end;
    end;
  AddWhereClause(Result,KeyFields,eoUseOldInWhereParams in Options);
  FixUpStatement(Result);
end;

function TFPDDSQLEngine.CreateDeleteSQL(KeyFields: TFPDDFieldList): String;
begin
  CheckTableDef;
  ResetLine;
  Result:='';
  AddToStringLN(Result,SDeleteFrom);
  AddToStringLN(Result,TableNameString(TableDef));
  AddWhereClause(Result,KeyFields,eoUseOldInWhereParams in Options);
  FixUpStatement(Result);
end;


function TFPDDSQLEngine.CreateCreateSQL(Fields, KeyFields: TFPDDFieldList
  ): String;

Var
  S : String;
  I : integer;

begin
  CheckTableDef;
  Result:='';
  ResetLine;
  case TableDef.Temporary of
    tmpGlobalDeleteRows,tmpGlobalPreserveRows : S:='CREATE GLOBAL TEMPORARY TABLE';
    tmpLocalDeleteRows,tmpLocalPreserveRows : S:='CREATE LOCAL TEMPORARY TABLE';
  else
    S:=SCreateTable;
  end;
  AddToStringLn(Result,S+' '+TableNameString(TableDef)+' (');
  For I:=0 to Fields.Count-1 do
    begin
    S:=FieldDeclarationString(Fields[i]);
    If (I<Fields.Count-1) or (Assigned(KeyFields) and (KeyFields.Count<>0)) then
      S:=S+',';
    AddToStringLn(Result,S);
    end;
  If (Assigned(KeyFields) and (KeyFields.Count<>0)) then
    begin
    S:=SCONSTRAINT+' '+IdentifierString(TableDef.PrimaryKeyConstraintName)+' '+SPrimaryKey+' (';
    For I:=0 to KeyFields.Count-1 do
      begin
      S:=S+FieldNameString(KeyFields[i]);
      If I<KeyFields.Count-1 then
        S:=S+', '
      else
        S:=S+')'
      end;
    AddToStringLn(Result,S);
    end;
  NoIndent;
  case TableDef.Temporary of
    tmpGlobalDeleteRows,tmpLocalDeleteRows : AddToStringLn(Result,') ON COMMIT DELETE ROWS');
    tmpGlobalPreserveRows,tmpLocalPreserveRows : AddToStringLn(Result,') ON COMMIT PRESERVE ROWS');
  else
    AddToStringLn(Result,')');
  end;
  FixUpStatement(Result);
end;

function TFPDDSQLEngine.CreateCreateSQL(KeyFields: TFPDDFieldList): String;

Var
  Fl : TFPDDFieldList;

begin
  CheckTableDef;
  FL:=TFPDDfieldList.CreateFromTableDef(TableDef);
  try
    FL.OwnsObjects:=False;
    Result:=CreateCreateSQL(FL,KeyFields);
  finally
    FL.Free;
  end;
end;

function TFPDDSQLEngine.CreateIndexSQL(Index: TDDIndexDef): String;

Var
  lFields,lDesc : TStringList;
  I : Integer;
  lAllDesc : Boolean;

begin
  Result:='CREATE ';
  If ixUnique in Index.Options then
    Result:=Result+'UNIQUE ';
  Result:=Result+'INDEX '+IdentifierString(Index.IndexName)+' ON '+ObjectTableReference(Index)+' (';
  if (ixExpression in Index.Options) or ((Index.Expression<>'') and (Trim(Index.Fields)='')) then
    Result:=Result+DDBracketExpression(Index.Expression)
  else
    begin
    lFields:=TStringList.Create;
    lDesc:=TStringList.Create;
    try
      DDSplitNameList(Index.Fields,lFields);
      DDSplitNameList(Index.DescFields,lDesc);
      lDesc.CaseSensitive:=False;
      lAllDesc:=(ixDescending in Index.Options) and (lDesc.Count=0);
      For I:=0 to lFields.Count-1 do
        begin
        If (I>0) then
          Result:=Result+', ';
        Result:=Result+IdentifierString(lFields[I]);
        if lAllDesc or (lDesc.IndexOf(lFields[I])<>-1) then
          Result:=Result+' DESC';
        end;
    finally
      lDesc.Free;
      lFields.Free;
    end;
    end;
  Result:=Result+')';
  if Trim(Index.WhereClause)<>'' then
    Result:=Result+' WHERE '+Trim(Index.WhereClause);
end;

function TFPDDSQLEngine.CreateIndexesSQL(Indexes: TFPDDIndexList): String;

Var
  SQL : TStringList;

begin
  SQL:=TStringList.Create;
  try
    CreateIndexesSQLStrings(Indexes,SQL);
    Result:=SQL.Text;
  finally
    SQL.free;
  end;
end;

function TFPDDSQLEngine.CreateIndexesSQL(Indexes: TDDIndexDefs): String;

Var
  IL : TFPDDIndexList;

begin
  IL:=TFPDDIndexList.CreateFromIndexDefs(Indexes);
  try
    IL.OwnsObjects:=False;
    Result:=CreateIndexesSQL(IL);
  finally
    IL.Free;
  end;
end;

function TFPDDSQLEngine.CreateForeignKeySQL(ForeignKey: TDDForeignKeyDef
  ): String;

Const
  ActionNames : Array[TDDForeignKeyAction] of String
              = ('','NO ACTION','RESTRICT','CASCADE','SET NULL','SET DEFAULT');

begin
  Result:='ALTER TABLE '+ObjectTableReference(ForeignKey)+' ADD CONSTRAINT '+IdentifierString(ForeignKey.KeyName);
  Result:=Result+' FOREIGN KEY ('+NameListString(ForeignKey.KeyFields)+')';
  Result:=Result+' REFERENCES '+TableReference(ForeignKey.ReferencesTable,DDOwnerDictionary(ForeignKey));
  if Trim(ForeignKey.ReferencedFields)<>'' then
    Result:=Result+' ('+NameListString(ForeignKey.ReferencedFields)+')';
  if ForeignKey.MatchType<>'' then
    Result:=Result+' MATCH '+UpperCase(ForeignKey.MatchType);
  if ForeignKey.OnDelete<>faNone then
    Result:=Result+' ON DELETE '+ActionNames[ForeignKey.OnDelete];
  if ForeignKey.OnUpdate<>faNone then
    Result:=Result+' ON UPDATE '+ActionNames[ForeignKey.OnUpdate];
  case ForeignKey.Deferrable of
    dfInitiallyImmediate : Result:=Result+' DEFERRABLE INITIALLY IMMEDIATE';
    dfInitiallyDeferred : Result:=Result+' DEFERRABLE INITIALLY DEFERRED';
  else
    ;
  end;
end;

function TFPDDSQLEngine.CreateForeignKeysSQL(ForeignKeys: TDDForeignKeyDefs
  ): String;

Var
  SQL : TStrings;

begin
  SQL:=TStringList.Create;
  try
    CreateForeignKeysSQLStrings(ForeignKeys,SQL);
    Result:=SQL.Text;
  finally
    SQL.Free;
  end;
end;

function TFPDDSQLEngine.CreateSequenceSQL(Sequence: TDDSequenceDef): String;
begin
  Result:='CREATE SEQUENCE '+QualifiedName(Sequence.SchemaName,Sequence.SequenceName);
  if Sequence.DataType<>ftUnknown then
    Result:=Result+' AS '+FieldTypeString(Sequence.DataType,0,0);
  If (Sequence.StartValue<>0) then
    Result:=Result+' START WITH '+IntToStr(Sequence.StartValue);
  If (Sequence.Increment<>0) then
    Result:=Result+' INCREMENT BY '+IntToStr(Sequence.Increment);
  If (Sequence.MinValue<>0) then
    Result:=Result+' MINVALUE '+IntToStr(Sequence.MinValue);
  If (Sequence.MaxValue<>0) then
    Result:=Result+' MAXVALUE '+IntToStr(Sequence.MaxValue);
  If Sequence.Cycle then
    Result:=Result+' CYCLE';
  If (Sequence.CacheSize<>0) then
    Result:=Result+' CACHE '+IntToStr(Sequence.CacheSize);
end;

function TFPDDSQLEngine.CreateSequencesSQL(Sequences: TFPDDSequenceList): String;

Var
  SQL : TStrings;

begin
  SQL:=TStringList.Create;
  Try
    CreateSequencesSQLStrings(Sequences,SQL);
    Result:=SQL.Text;
  Finally
    SQL.Free;
  end;
end;

function TFPDDSQLEngine.CreateSequencesSQL(Sequences: TDDSequenceDefs): String;

Var
  L : TFPDDSequenceList;

begin
  L:=TFPDDSequenceList.CreateFromSequenceDefs(Sequences);
  try
    L.OwnsObjects:=False;
    Result:=CreateSequencesSQl(L);
  finally
    L.Free;
  end;
end;

function TFPDDSQLEngine.CreateDomainSQL(Domain: TDDDomainDef): String;

Var
  lNative : Boolean;

begin
  lNative:=DDNativeType(Self,DDOwnerDictionary(Domain),Domain.FieldType,Domain.DBTypeName)<>'';
  Result:='CREATE DOMAIN '+QualifiedName(Domain.SchemaName,Domain.DomainName)+' AS ';
  if lNative then
    Result:=Result+Domain.DBTypeName
  else
    begin
    Result:=Result+FieldTypeString(Domain.FieldType,Domain.Size,Domain.Precision);
    if Domain.CharacterSet<>'' then
      Result:=Result+' CHARACTER SET '+IdentifierString(Domain.CharacterSet);
    end;
  If (Domain.DefaultExpression<>'') then
    Result:=Result+' DEFAULT '+Domain.DefaultExpression;
  If Domain.Required then
    Result:=Result+' NOT NULL';
  If (Trim(Domain.CheckConstraint)<>'') then
    Result:=Result+' CHECK '+DDBracketExpression(Domain.CheckConstraint);
  if Domain.Collation<>'' then
    Result:=Result+' COLLATE '+IdentifierString(Domain.Collation);
end;

function TFPDDSQLEngine.CreateDomainsSQL(Domains: TFPDDDomainList): String;

Var
  SQL : TStrings;

begin
  SQL:=TStringList.Create;
  Try
    CreateDomainsSQLStrings(Domains,SQL);
    Result:=SQL.Text;
  Finally
    SQL.Free;
  end;
end;

function TFPDDSQLEngine.CreateDomainsSQL(Domains: TDDDomainDefs): String;
Var
  L : TFPDDDomainList;

begin
  L:=TFPDDDomainList.CreateFromDomainDefs(Domains);
  try
    L.OwnsObjects:=False;
    Result:=CreateDomainsSQl(L);
  finally
    L.Free;
  end;
end;

function TFPDDSQLEngine.CreateTableSQL: String;

Var
  SQL : TStrings;

begin
  SQL:=TStringList.Create;
  try
    CreateTableSQLStrings(SQL);
    Result:=SQL.Text;
  finally
    SQL.Free;
  end;
end;

// Add AStatement with ATerminator to ASQL, unless AStatement is empty.
procedure DDAddStatementLine(ASQL : TStrings; const AStatement : String; ATerminator : Char);

begin
  if Trim(AStatement)<>'' then
    ASQL.Add(AStatement+ATerminator);
end;


procedure TFPDDSQLEngine.CreateTableSQLStrings(SQL: TStrings);

Var
  L : TStrings;
  I : Integer;
  KF : TFPDDFieldlist;
  ID : TDDIndexDef;
  FD : TDDFieldDef;
  S : String;

begin
  CheckTableDef;
  L:=TStringList.Create;
  try
    KF:=TFPDDFieldlist.Create(False);
    try
      KF.OwnsObjects:=False;
      if assigned (TableDef.PrimaryIndexDef) then
        TableDef.fields.FillFieldList(TableDef.PrimaryIndexDef.Fields, KF)
      else
        For I:=0 to TableDef.Fields.Count-1 do
          begin
          FD:=TableDef.Fields[I];
          If pfInKey in FD.ProviderFlags then
            KF.Add(FD);
          end;
      CreateCreateSQLStrings(KF,SQL);
      FixupStatement(SQL,True);
      For I:=0 to TableDef.CheckConstraints.Count-1 do
        DDAddStatementLine(SQL,CreateCheckConstraintSQL(TableDef.CheckConstraints[I]),TerminatorChar);
      For I:=0 to TableDef.UniqueConstraints.Count-1 do
        DDAddStatementLine(SQL,CreateUniqueConstraintSQL(TableDef.UniqueConstraints[I]),TerminatorChar);
      L.Text:=CreateIndexesSQL(TableDef.Indexes);
      If (L.Count>0) then
        begin
        SQL.AddStrings(L);
        FixupStatement(SQL,True);
        end;
      L.Clear;
      If Not (eoSkipForeignKeys in Options) then
        L.Text:=CreateForeignKeysSQL(TableDef.ForeignKeys);
      SQL.AddStrings(L);
    finally
      KF.Free;
    end;
  finally
    L.Free;
  end;
end;

{ TStrings versions of SQL creation statements. }

procedure TFPDDSQLEngine.CreateSelectSQLStrings(FieldList,KeyFields: TFPDDFieldList; SQL: TStrings);

begin
  SQL.Text:=CreateSelectSQL(FieldList,KeyFields);
end;

procedure TFPDDSQLEngine.CreateInsertSQLStrings(FieldList: TFPDDFieldList; SQL: TStrings);
begin
  SQL.Text:=CreateInsertSQL(FieldList);
end;

procedure TFPDDSQLEngine.CreateUpdateSQLStrings(FieldList, KeyFields: TFPDDFieldList;
  SQL: TStrings);
begin
  SQL.Text:=CreateUpdateSQL(FieldList,KeyFields);
end;

procedure TFPDDSQLEngine.CreateDeleteSQLStrings(KeyFields: TFPDDFieldList;
  SQL: TStrings);
begin
  SQL.Text:=CreateDeleteSQL(KeyFields);
end;

procedure TFPDDSQLEngine.CreateCreateSQLStrings(Fields,
  KeyFields: TFPDDFieldList; SQL: TStrings);
begin
  SQL.Text:=CreateCreateSQL(Fields,KeyFields);
end;

procedure TFPDDSQLEngine.CreateCreateSQLStrings(KeyFields: TFPDDFieldList;
  SQL: TStrings);
begin
  SQL.Text:=CreateCreateSQL(KeyFields);
end;

procedure TFPDDSQLEngine.CreateIndexesSQLStrings(Indexes: TFPDDIndexList; SQL: TStrings);

Var
  I : integer;

begin
  For I:=0 to Indexes.Count-1 do
    if not DDIsConstraintIndex(Indexes[i]) then
      DDAddStatementLine(SQL,CreateIndexSQL(Indexes[i]),TerminatorChar);
end;

procedure TFPDDSQLEngine.CreateForeignKeysSQLStrings(
  ForeignKeys: TDDForeignKeyDefs; SQL: TStrings);

Var
  I : integer;

begin
  For I:=0 to ForeignKeys.Count-1 do
    DDAddStatementLine(SQL,CreateForeignKeySQL(ForeignKeys[i]),TerminatorChar);
end;

procedure TFPDDSQLEngine.CreateSequencesSQLStrings(Sequences: TFPDDSequenceList;
  SQL: TStrings);

Var
  I : integer;

begin
  For I:=0 to Sequences.Count-1 do
    DDAddStatementLine(SQL,CreateSequenceSQL(Sequences[i]),TerminatorChar);
end;

procedure TFPDDSQLEngine.CreateDomainsSQLStrings(Domains: TFPDDDomainList;
  SQL: TStrings);

Var
  I : integer;

begin
  For I:=0 to Domains.Count-1 do
    DDAddStatementLine(SQL,CreateDomainSQL(Domains[i]),TerminatorChar);
end;

{ ---------------------------------------------------------------------
  TDDFieldList
  ---------------------------------------------------------------------}

function TFPDDFieldList.GetFieldDef(Index : Integer): TDDFieldDef;
begin
  Result:=TDDFieldDef(Items[Index]);
end;

procedure TFPDDFieldList.SetFieldDef(Index : Integer; const AValue: TDDFieldDef);
begin
  Items[Index]:=AValue;
end;

constructor TFPDDFieldList.CreateFromTableDef(TD: TDDTableDef);

begin
  CreateFromFieldDefs(TD.Fields);
end;

constructor TFPDDFieldList.CreateFromFieldDefs(FD: TDDFieldDefs);

Var
  I : Integer;

begin
  Inherited Create;
  Capacity:=FD.Count;
  For I:=0 to FD.Count-1 do
    Add(FD[i]);
end;

function TFPDDIndexList.GetIndexDef(AIndex: Integer): TDDIndexDef;
begin
  Result:=TDDIndexDef(Items[AIndex]);
end;

procedure TFPDDIndexList.SetIndexDef(AIndex: Integer; const AValue: TDDIndexDef
  );
begin
  Items[AIndex]:=AValue
end;

constructor TFPDDIndexList.CreateFromIndexDefs(FD: TDDIndexDefs);

var
  I : Integer;

begin
  Inherited Create;
  For I:=0 to FD.Count-1 do
    Add(FD[I]);
end;

{ TDDIndexDef }

function TDDIndexDef.GetSectionName: String;
begin
  Result:=IndexName;
end;

procedure TDDIndexDef.SetSectionName(const Value: String);
begin
  IndexName:=Value;
end;

procedure TDDIndexDef.Assign(ASource: TPersistent);

Var
  DD : TDDIndexDef;
  D : TIndexDef;

begin
  If ASource is TDDIndexDef then
    begin
    DD:=ASource as TDDIndexDef;
    IndexName:=DD.IndexName;
    Expression:=DD.Expression;
    Fields:=DD.Fields;
    CaseInsFields:=DD.CaseInsFields;
    DescFields:=DD.DescFields;
    Options:=DD.Options;
    Source:=DD.Source;
    WhereClause:=DD.WhereClause;
    IndexMethod:=DD.IndexMethod;
    ConstraintName:=DD.ConstraintName;
    Comment:=DD.Comment;
    IncludedFields:=DD.IncludedFields;
    end
  else if ASource is TIndexDef then
    begin
    D:=ASource as TIndexDef;
    IndexName:=D.Name;
    Expression:=D.Expression;
    Fields:=D.Fields;
    CaseInsFields:=D.CaseInsFields;
    DescFields:=D.DescFields;
    Options:=D.Options;
    Source:=D.Source;
    end
  else
    inherited Assign(ASource);
end;

procedure TDDIndexDef.SaveToIni(Ini: TCustomInifile; ASection: String);

Var
  O : Integer;
  T : PTypeInfo;

begin
  WriteText(Ini,ASection,KeyExpression,Expression);
  WriteText(Ini,ASection,KeyFields,Fields);
  WriteText(Ini,ASection,KeyCaseInsFields,CaseInsFields);
  WriteText(Ini,ASection,KeyDescFields,DescFields);
  WriteText(Ini,ASection,KeySource,Source);
  O:=Integer(self.Options);
  T:=TypeInfo(TIndexOptions);
  Ini.WriteString(ASection,KeyOptions,SetToString(T,O,False));
  WriteText(Ini,ASection,KeyWhereClause,WhereClause);
  WriteText(Ini,ASection,KeyIndexMethod,IndexMethod);
  WriteText(Ini,ASection,KeyConstraintName,ConstraintName);
  WriteText(Ini,ASection,KeyComment,Comment);
  if IncludedFields<>'' then
    WriteText(Ini,ASection,KeyIncludedFields,IncludedFields);
end;

procedure TDDIndexDef.LoadFromIni(Ini: TCustomInifile; ASection: String);

Var
  O : Integer;
  OP : TIndexOptions;
  T : PTypeInfo;
  S : String;

begin
  Expression:=ReadText(Ini,ASection,KeyExpression,'');
  Fields:=ReadText(Ini,ASection,KeyFields,'');
  CaseInsFields:=ReadText(Ini,ASection,KeyCaseInsFields,'');
  DescFields:=ReadText(Ini,ASection,KeyDescFields,'');
  Source:=ReadText(Ini,ASection,KeySource,'');
  S:=Ini.ReadString(ASection,KeyOptions,'');
  T:=TypeInfo(TIndexOptions);
  O:=StringToSet(T,S);
  OP:=TIndexOptions(O);
  Self.Options:=OP;
  WhereClause:=ReadText(Ini,ASection,KeyWhereClause,'');
  IndexMethod:=ReadText(Ini,ASection,KeyIndexMethod,'');
  ConstraintName:=ReadText(Ini,ASection,KeyConstraintName,'');
  Comment:=ReadText(Ini,ASection,KeyComment,'');
  IncludedFields:=ReadText(Ini,ASection,KeyIncludedFields,'');
end;

{ TDDIndexDefs }

function TDDIndexDefs.GetIndex(Index : Integer): TDDIndexDef;
begin
  Result:=Items[Index] as TDDIndexDef;
end;

procedure TDDIndexDefs.SetIndex(Index : Integer; const AValue: TDDIndexDef);
begin
  Items[Index]:=AValue;
end;

procedure TDDIndexDefs.SetTableName(const AValue: String);
begin
  Inherited;
  FSectionPrefix:=AValue;
  GlobalSection:=AValue+SIndexSuffix;
end;

constructor TDDIndexDefs.Create(ATableDef: TDDTableDef);
begin
  FTableDef:=ATableDef;
  If Assigned(FTableDef) then
    Create(FTableDef.TableName)
  else
    Create('')
end;

constructor TDDIndexDefs.Create(const ATableName: String);
begin
  FPrefix:='Index';
  TableName:=ATableName;
  Inherited Create(TDDIndexDef);
end;

function TDDIndexDefs.AddDDIndexDef(AName: String): TDDIndexDef;
begin
  result := AddIndex (AName);
end;

function TDDIndexDefs.AddIndex(const AName: String): TDDIndexDef;
begin
  Result:=Add as TDDIndexDef;
  Result.IndexName:=AName;
end;

{ TDDForeignKeyDef }

procedure TDDForeignKeyDef.SetKeyName(const AValue: String);
begin
  if FKeyName=AValue then exit;

  FKeyName:=AValue;
end;

function TDDForeignKeyDef.GetSectionName: String;
begin
  Result:=FKeyName;
end;

procedure TDDForeignKeyDef.SetSectionName(const Value: String);
begin
  FkeyName:=Value;
end;

procedure TDDForeignKeyDef.Assign(ASource: TPersistent);

Var
  K : TDDForeignKeyDef;

begin
  if ASource is TDDForeignKeyDef then
    begin
    K:=ASource as TDDForeignKeyDef;
    FKeyFields:=K.KeyFields;
    FKeyName:=K.KeyName;
    FReferencedFields:=K.ReferencedFields;
    FTableName:=K.FTableName;
    FOnDelete:=K.OnDelete;
    FOnUpdate:=K.OnUpdate;
    FDeferrable:=K.Deferrable;
    FMatchType:=K.MatchType;
    FComment:=K.Comment;
    end
  else
    inherited Assign(ASource);
end;

procedure TDDForeignKeyDef.SaveToIni(Ini: TCustomInifile; ASection: String);
begin
  WriteText(Ini,ASection,KeyKeyFields,KeyFields);
  WriteText(Ini,ASection,KeyKeyName,KeyName);
  WriteText(Ini,ASection,KeyReferencesTable,ReferencesTable);
  WriteText(Ini,ASection,KeyReferencedFields,ReferencedFields);
  WriteEnum(Ini,ASection,KeyOnDelete,TypeInfo(TDDForeignKeyAction),Ord(OnDelete));
  WriteEnum(Ini,ASection,KeyOnUpdate,TypeInfo(TDDForeignKeyAction),Ord(OnUpdate));
  WriteEnum(Ini,ASection,KeyDeferrable,TypeInfo(TDDDeferrable),Ord(Deferrable));
  WriteText(Ini,ASection,KeyMatchType,MatchType);
  WriteText(Ini,ASection,KeyComment,Comment);
end;

procedure TDDForeignKeyDef.LoadFromIni(Ini: TCustomInifile; ASection: String);
begin
  KeyFields:=ReadText(Ini,ASection,KeyKeyFields,'');
  KeyName:=ReadText(Ini,ASection,KeyKeyName,'');
  ReferencesTable:=ReadText(Ini,ASection,KeyReferencesTable,'');
  ReferencedFields:=ReadText(Ini,ASection,KeyReferencedFields,'');
  OnDelete:=TDDForeignKeyAction(ReadEnum(Ini,ASection,KeyOnDelete,TypeInfo(TDDForeignKeyAction),Ord(faNone)));
  OnUpdate:=TDDForeignKeyAction(ReadEnum(Ini,ASection,KeyOnUpdate,TypeInfo(TDDForeignKeyAction),Ord(faNone)));
  Deferrable:=TDDDeferrable(ReadEnum(Ini,ASection,KeyDeferrable,TypeInfo(TDDDeferrable),Ord(dfNotDeferrable)));
  MatchType:=ReadText(Ini,ASection,KeyMatchType,'');
  Comment:=ReadText(Ini,ASection,KeyComment,'');
end;

{ TDDForeignKeyDefs }

function TDDForeignKeyDefs.GetKey(AIndex : Integer): TDDForeignKeyDef;
begin
  Result:=TDDForeignKeyDef(Items[AIndex]);
end;

procedure TDDForeignKeyDefs.SetKey(AIndex : Integer; const AValue: TDDForeignKeyDef
  );
begin
  Items[AIndex]:=AValue
end;

procedure TDDForeignKeyDefs.SetTableName(const AValue: String);
begin
  Inherited;
  FSectionPrefix:=AValue;
  GlobalSection:=AValue+SKeySuffix;
end;

constructor TDDForeignKeyDefs.Create(ATableDef: TDDTableDef);

begin
  Inherited Create(TDDForeignKeyDef);
  FPrefix:='Key';
  SetTableDef(ATableDef);
end;


constructor TDDForeignKeyDefs.Create(const ATableName: String);
begin
  Inherited Create(TDDForeignKeyDef);
  FPrefix:='Key';
  TableName:=ATableName;
end;

function TDDForeignKeyDefs.AddForeignKeyDef(const AName: String): TDDForeignKeyDef;
begin
  Result:=Add as TDDForeignKeyDef;
  Result.KeyName:=AName;
end;


function TDDForeignKeyDefs.AddForeignKey(const AName: String): TDDForeignKeyDef;

Var
  lName : String;
  I : Integer;

begin
  lName:=AName;
  if lName='' then
    begin
    I:=0;
    Repeat
      Inc(I);
      lName:='NewForeignKey'+IntToStr(I);
    Until IndexOfForeignKey(lName)=-1;
    end
  else if IndexOfForeignKey(lName)<>-1 then
    Raise EDataDict.CreateFmt(SErrDuplicateForeignKey,[TableName,lName]);
  Result:=AddForeignKeyDef(lName);
end;


function TDDForeignKeyDefs.IndexOfForeignKey(const AName: String): Integer;

begin
  Result:=Count-1;
  While (Result>=0) and (CompareText(GetKey(Result).KeyName,AName)<>0) do
    Dec(Result);
end;


function TDDForeignKeyDefs.FindForeignKey(const AName: String): TDDForeignKeyDef;

Var
  I : Integer;

begin
  I:=IndexOfForeignKey(AName);
  if I=-1 then
    Result:=Nil
  else
    Result:=GetKey(I);
end;


function TDDForeignKeyDefs.ForeignKeyByName(const AName: String): TDDForeignKeyDef;

begin
  Result:=FindForeignKey(AName);
  if Result=Nil then
    Raise EDataDict.CreateFmt(SErrForeignKeyNotFound,[TableName,AName]);
end;


function TDDIndexDefs.IndexOfIndex(const AIndexName: String): Integer;
begin
  Result:=Count-1;
  While (Result>=0) and (CompareText(GetIndex(Result).IndexName,AIndexName)<>0) do
    Dec(Result)
end;

function TDDIndexDefs.FindIndex(const AIndexName: String): TDDIndexDef;
Var
  I : integer;
begin
  I:=IndexOfIndex(AIndexName);
  If (I=-1) then
    Result:=Nil
  else
    Result:=GetIndex(I);
end;

function TDDIndexDefs.IndexByName(const AIndexName: String): TDDIndexDef;
begin
  Result:=FindIndex(AIndexName);
  If Result=Nil then
    Raise EDatadict.CreateFmt(SErrIndexNotFound,[TableName,AIndexName]);
end;

{ TDDDomainDefs }

function TDDDomainDefs.GetDomain(Index: Integer): TDDDomainDef;
begin
  Result:=TDDDomainDef(Items[Index]);
end;

procedure TDDDomainDefs.SetDomain(Index: Integer;
  const AValue: TDDDomainDef);
begin
  Items[Index]:=AValue;
end;

constructor TDDDomainDefs.Create;
begin
  FPrefix:='Domain';
  FSectionPrefix:='Domain';
  GlobalSection:='Domains';
  inherited Create(TDDDomainDef);
end;


function TDDDomainDefs.AddDomain(const ADomainName: String): TDDDomainDef;

Var
  lName,lSchema : String;
  I : Integer;

begin
  lSchema:='';
  DDSplitQualifiedName(ADomainName,lSchema,lName);
  if lName='' then
    begin
    I:=0;
    Repeat
      Inc(I);
      lName:=SNewDomain+IntToStr(I);
    Until IndexOfDomain(lName)=-1;
    end;
  Result:=Add as TDDDomainDef;
  try
    Result.FSchemaName:=lSchema;
    Result.DomainName:=lName;
  except
    Result.Free;
    Raise;
  end;
end;

function TDDDomainDefs.IndexOfDomain(const ADomainName: String): Integer;

begin
  Result:=DDIndexOfSchemaItem(Self,ADomainName);
end;

function TDDDomainDefs.FindDomain(const ADomainName: String): TDDDomainDef;

Var
  I : Integer;

begin
  I:=IndexOfDomain(ADomainName);
  If (I=-1) then
    Result:=Nil
  else
    Result:=GetDomain(I);
end;

function TDDDomainDefs.DomainByName(const ADomainName: String): TDDDomainDef;
begin
  Result:=TDDDomainDef(DDSchemaItemByName(Self,ADomainName,SKindDomain,SErrDomainNotFound));
end;

{ TDDDomainDef }

procedure TDDDomainDef.SetDomainName(const AValue: String);

begin
  if FDomainName=AValue then exit;
  If Assigned(Collection) and (AValue<>'') then
    if DDIndexOfExactItem(Collection,FSchemaName,AValue,Self)<>-1 then
      Raise EDataDict.CreateFmt(SErrDuplicateDomain,[AValue]);
  FDomainName:=AValue;
end;

function TDDDomainDef.GetSectionName: String;
begin
  Result:=DDItemSectionName(Self);
end;

procedure TDDDomainDef.SetSectionName(const Value: String);
begin
  FDomainName:=Value;
end;

procedure TDDDomainDef.Assign(ASource: TPersistent);

Var
  D : TDDDomainDef;

begin
  if (ASource is TDDDomainDef) then
    begin
    D:=(ASource as TDDDomainDef);
    FDomainName:=D.DomainName;
    FFieldType:=D.FieldType;
    FCheckconstraint:=D.Checkconstraint;
    FSize:=D.Size;
    FPrecision:=D.Precision;
    FRequired:=D.Required;
    FDefaultExpression:=D.DefaultExpression;
    FCollation:=D.Collation;
    FCharacterSet:=D.CharacterSet;
    FDBTypeName:=D.DBTypeName;
    FSchemaName:=D.SchemaName;
    FComment:=D.Comment;
    end
  else
    inherited Assign(ASource);
end;

procedure TDDDomainDef.SaveToIni(Ini: TCustomInifile; ASection: String);
begin
  Ini.WriteInteger(ASection,KeyFieldType,Ord(Fieldtype));
  Ini.WriteBool(ASection,KeyRequired,Required);
  WriteText(Ini,ASection,KeyCheckConstraint,CheckConstraint);
  Ini.WriteInteger(ASection,KeySize,Size);
  Ini.WriteInteger(ASection,KeyPrecision,Precision);
  WriteText(Ini,ASection,KeyDefaultExpression,DefaultExpression);
  WriteText(Ini,ASection,KeyCollation,Collation);
  WriteText(Ini,ASection,KeyCharacterSet,CharacterSet);
  WriteText(Ini,ASection,KeyDBTypeName,DBTypeName);
  WriteText(Ini,ASection,KeySchemaName,SchemaName);
  WriteText(Ini,ASection,KeyComment,Comment);
end;

procedure TDDDomainDef.LoadFromIni(Ini: TCustomInifile; ASection: String);
begin
  FieldType:=TFieldType(Ini.ReadInteger(ASection,KeyFieldType,Ord(Fieldtype)));
  Required:=Ini.ReadBool(ASection,KeyRequired,Required);
  CheckConstraint:=ReadText(Ini,ASection,KeyCheckConstraint,CheckConstraint);
  Size:=Ini.ReadInteger(ASection,KeySize,Size);
  Precision:=Ini.ReadInteger(ASection,KeyPrecision,Precision);
  DefaultExpression:=ReadText(Ini,ASection,KeyDefaultExpression,DefaultExpression);
  Collation:=ReadText(Ini,ASection,KeyCollation,Collation);
  CharacterSet:=ReadText(Ini,ASection,KeyCharacterSet,CharacterSet);
  DBTypeName:=ReadText(Ini,ASection,KeyDBTypeName,DBTypeName);
  SchemaName:=ReadText(Ini,ASection,KeySchemaName,SchemaName);
  Comment:=ReadText(Ini,ASection,KeyComment,Comment);
  FDomainName:=DDSectionObjectName(FDomainName,SchemaName);
end;

{ TFPDDDomainList }

function TFPDDDomainList.GetDomainDef(AIndex: Integer): TDDDomainDef;
begin
  Result:=TDDDomainDef(Items[AIndex]);
end;

procedure TFPDDDomainList.SetDomainDef(AIndex: Integer;
  const AValue: TDDDomainDef);
begin
  Items[AIndex]:=AValue;
end;

constructor TFPDDDomainList.CreateFromDomainDefs(DD: TDDDomainDefs);

Var
  I : Integer;

begin
  Inherited Create;
  For I:=0 to DD.Count-1 do
    Add(DD[I]);
end;

{ TDDSequenceDef }

procedure TDDSequenceDef.SetSequenceName(const AValue: String);

begin
  if FSequenceName=AValue then exit;
  If Assigned(Collection) and (AValue<>'') then
    if DDIndexOfExactItem(Collection,FSchemaName,AValue,Self)<>-1 then
      Raise EDataDict.CreateFmt(SErrDuplicateSequence,[AValue]);
  FSequenceName:=AValue;
end;

function TDDSequenceDef.GetSectionName: String;
begin
  Result:=DDItemSectionName(Self);
end;

procedure TDDSequenceDef.SetSectionName(const Value: String);
begin
  FSequenceName:=Value;
end;

procedure TDDSequenceDef.Assign(ASource: TPersistent);

Var
  S : TDDSequenceDef;

begin
  If ASource is TDDSequenceDef then
    begin
    S:=ASource as TDDSequenceDef;
    FSequenceName:=S.SequenceName;
    FStartvalue:=S.Startvalue;
    FIncrement:=S.Increment;
    FCurrentValue:=S.CurrentValue;
    FMinValue:=S.MinValue;
    FMaxValue:=S.MaxValue;
    FCycle:=S.Cycle;
    FCacheSize:=S.CacheSize;
    FOwnedByTable:=S.OwnedByTable;
    FOwnedByField:=S.OwnedByField;
    FSchemaName:=S.SchemaName;
    FComment:=S.Comment;
    FDataType:=S.DataType;
    end
  else
    inherited Assign(ASource);
end;

procedure TDDSequenceDef.SaveToIni(Ini: TCustomInifile; ASection: String);
begin
  Ini.WriteInt64(ASection,KeyStartValue,StartValue);
  Ini.WriteInt64(ASection,KeyIncrement,Increment);
  Ini.WriteInt64(ASection,KeyCurrentValue,CurrentValue);
  Ini.WriteInt64(ASection,KeyMinValue,MinValue);
  Ini.WriteInt64(ASection,KeyMaxValue,MaxValue);
  Ini.WriteBool(ASection,KeyCycle,Cycle);
  Ini.WriteInt64(ASection,KeyCacheSize,CacheSize);
  WriteText(Ini,ASection,KeyOwnedByTable,OwnedByTable);
  WriteText(Ini,ASection,KeyOwnedByField,OwnedByField);
  WriteText(Ini,ASection,KeySchemaName,SchemaName);
  WriteText(Ini,ASection,KeyComment,Comment);
  if DataType<>ftUnknown then
    WriteEnum(Ini,ASection,KeyDataType,TypeInfo(TFieldType),Ord(DataType));
end;

procedure TDDSequenceDef.LoadFromIni(Ini: TCustomInifile; ASection: String);
begin
  StartValue:=Ini.ReadInt64(ASection,KeyStartValue,0);
  Increment:=Ini.ReadInt64(ASection,KeyIncrement,0);
  CurrentValue:=Ini.ReadInt64(ASection,KeyCurrentValue,0);
  MinValue:=Ini.ReadInt64(ASection,KeyMinValue,0);
  MaxValue:=Ini.ReadInt64(ASection,KeyMaxValue,0);
  Cycle:=Ini.ReadBool(ASection,KeyCycle,False);
  CacheSize:=Ini.ReadInt64(ASection,KeyCacheSize,0);
  OwnedByTable:=ReadText(Ini,ASection,KeyOwnedByTable,'');
  OwnedByField:=ReadText(Ini,ASection,KeyOwnedByField,'');
  SchemaName:=ReadText(Ini,ASection,KeySchemaName,'');
  Comment:=ReadText(Ini,ASection,KeyComment,'');
  DataType:=TFieldType(ReadEnum(Ini,ASection,KeyDataType,TypeInfo(TFieldType),Ord(ftUnknown)));
  FSequenceName:=DDSectionObjectName(FSequenceName,SchemaName);
end;

{ TDDSequenceDefs }

function TDDSequenceDefs.GetSequence(Index: Integer): TDDSequenceDef;
begin
  Result:=TDDSequenceDef(Items[Index]);
end;

procedure TDDSequenceDefs.SetSequence(Index: Integer; const AValue: TDDSequenceDef);
begin
  Items[Index]:=AValue;
end;

constructor TDDSequenceDefs.Create;
begin
  FPrefix:='Sequence';
  FSectionPrefix:='Sequence';
  GlobalSection:='Sequences';
  Inherited Create(TDDSequenceDef);
end;

function TDDSequenceDefs.AddSequence(const ASequenceName: String): TDDSequenceDef;

Var
  lName,lSchema : String;
  I : Integer;

begin
  DDSplitQualifiedName(ASequenceName,lSchema,lName);
  if lName='' then
    begin
    I:=0;
    Repeat
      Inc(I);
      lName:=SNewSequence+IntToStr(I);
    Until IndexOfSequence(lName)=-1;
    end;
  Result:=Add as TDDSequenceDef;
  try
    Result.FSchemaName:=lSchema;
    Result.SequenceName:=lName;
  except
    Result.Free;
    Raise;
  end;
end;

function TDDSequenceDefs.IndexOfSequence(const ASequenceName: String): Integer;
begin
  Result:=DDIndexOfSchemaItem(Self,ASequenceName);
end;

function TDDSequenceDefs.FindSequence(const ASequenceName: String): TDDSequenceDef;

Var
  I : Integer;

begin
  I:=IndexOfSequence(ASequenceName);
  If (I=-1) then
    Result:=Nil
  else
    Result:=GetSequence(I);
end;

function TDDSequenceDefs.SequenceByName(const ASequenceName: String): TDDSequenceDef;
begin
  Result:=TDDSequenceDef(DDSchemaItemByName(Self,ASequenceName,SKindSequence,SErrSequenceNotFound));
end;


{ TFPDDSequenceList }

function TFPDDSequenceList.GetSequenceDef(AIndex: Integer): TDDSequenceDef;
begin
  Result:=TDDSequenceDef(Items[AIndex]);
end;

procedure TFPDDSequenceList.SetSequenceDef(AIndex: Integer;
  const AValue: TDDSequenceDef);
begin
  Items[AIndex]:=AValue;
end;

constructor TFPDDSequenceList.CreateFromSequenceDefs(SD: TDDSequenceDefs);

Var
  I : Integer;

begin
  Inherited Create;
  For I:=0 to SD.Count-1 do
    Add(SD[I]);
end;


{ TDDTableCollection }

function TDDTableCollection.GetTableName: String;
begin
  If Assigned(FTableDef) then
    Result:=FTableDef.TableName
  else
    Result:=FTableName;
end;

procedure TDDTableCollection.SetTableDef(ATableDef: TDDTableDef);
begin
  FTableDef:=ATableDef;
  If Assigned(FTableDef) then
    TableName:=FTableDef.TableName;
end;

procedure TDDTableCollection.SetTableName(const AValue: String);
begin
  FTableName:=AValue;
end;


function TDDTableCollection.DataDictionary: TFPDataDictionary;
begin
  If Assigned(FTableDef) then
    Result:=FTableDef.DataDictionary
  else
    Result:=Nil;
end;


{ ---------------------------------------------------------------------
  TDDCheckConstraintDef, TDDCheckConstraintDefs
  ---------------------------------------------------------------------}

function TDDCheckConstraintDef.GetObjectName: String;

begin
  Result:=FConstraintName;
end;


procedure TDDCheckConstraintDef.SetObjectName(const AValue: String);

begin
  FConstraintName:=AValue;
end;


class function TDDCheckConstraintDef.DDObjectType: TObjectType;

begin
  Result:=otCheckConstraintDef;
end;


function TDDCheckConstraintDefs.GetCheck(AIndex: Integer): TDDCheckConstraintDef;

begin
  Result:=TDDCheckConstraintDef(Items[AIndex]);
end;


procedure TDDCheckConstraintDefs.SetCheck(AIndex: Integer; const AValue: TDDCheckConstraintDef);

begin
  Items[AIndex]:=AValue;
end;


procedure TDDCheckConstraintDefs.SetTableName(const AValue: String);

begin
  inherited SetTableName(AValue);
  FSectionPrefix:=AValue+SCheckPrefix;
  GlobalSection:=AValue+SCheckSuffix;
end;


constructor TDDCheckConstraintDefs.Create(ATableDef: TDDTableDef);

begin
  Inherited Create(TDDCheckConstraintDef);
  FPrefix:=SKindCheck;
  SetTableDef(ATableDef);
  if ATableDef=Nil then
    TableName:='';
end;


function TDDCheckConstraintDefs.AddCheckConstraint(const AName: String): TDDCheckConstraintDef;

begin
  Result:=DDAddObject(Self,AName,SKindCheck,False) as TDDCheckConstraintDef;
end;


function TDDCheckConstraintDefs.IndexOfCheckConstraint(const AName: String): Integer;

begin
  Result:=DDIndexOfObject(Self,AName);
end;


function TDDCheckConstraintDefs.FindCheckConstraint(const AName: String): TDDCheckConstraintDef;

Var
  I : Integer;

begin
  I:=IndexOfCheckConstraint(AName);
  if I=-1 then
    Result:=Nil
  else
    Result:=GetCheck(I);
end;


function TDDCheckConstraintDefs.CheckConstraintByName(const AName: String): TDDCheckConstraintDef;

begin
  Result:=FindCheckConstraint(AName);
  if Result=Nil then
    Raise EDataDict.CreateFmt(SErrObjectNotFound,[SKindCheck,AName]);
end;


{ ---------------------------------------------------------------------
  TDDUniqueConstraintDef, TDDUniqueConstraintDefs
  ---------------------------------------------------------------------}

function TDDUniqueConstraintDef.GetObjectName: String;

begin
  Result:=FConstraintName;
end;


procedure TDDUniqueConstraintDef.SetObjectName(const AValue: String);

begin
  FConstraintName:=AValue;
end;


class function TDDUniqueConstraintDef.DDObjectType: TObjectType;

begin
  Result:=otUniqueConstraintDef;
end;


function TDDUniqueConstraintDefs.GetUnique(AIndex: Integer): TDDUniqueConstraintDef;

begin
  Result:=TDDUniqueConstraintDef(Items[AIndex]);
end;


procedure TDDUniqueConstraintDefs.SetUnique(AIndex: Integer; const AValue: TDDUniqueConstraintDef);

begin
  Items[AIndex]:=AValue;
end;


procedure TDDUniqueConstraintDefs.SetTableName(const AValue: String);

begin
  inherited SetTableName(AValue);
  FSectionPrefix:=AValue+SUniquePrefix;
  GlobalSection:=AValue+SUniqueSuffix;
end;


constructor TDDUniqueConstraintDefs.Create(ATableDef: TDDTableDef);

begin
  Inherited Create(TDDUniqueConstraintDef);
  FPrefix:=SKindUnique;
  SetTableDef(ATableDef);
  if ATableDef=Nil then
    TableName:='';
end;


function TDDUniqueConstraintDefs.AddUniqueConstraint(const AName: String): TDDUniqueConstraintDef;

begin
  Result:=DDAddObject(Self,AName,SKindUnique,False) as TDDUniqueConstraintDef;
end;


function TDDUniqueConstraintDefs.IndexOfUniqueConstraint(const AName: String): Integer;

begin
  Result:=DDIndexOfObject(Self,AName);
end;


function TDDUniqueConstraintDefs.FindUniqueConstraint(const AName: String): TDDUniqueConstraintDef;

Var
  I : Integer;

begin
  I:=IndexOfUniqueConstraint(AName);
  if I=-1 then
    Result:=Nil
  else
    Result:=GetUnique(I);
end;


function TDDUniqueConstraintDefs.UniqueConstraintByName(const AName: String): TDDUniqueConstraintDef;

begin
  Result:=FindUniqueConstraint(AName);
  if Result=Nil then
    Raise EDataDict.CreateFmt(SErrObjectNotFound,[SKindUnique,AName]);
end;


{ ---------------------------------------------------------------------
  TFPDDTriggerList
  ---------------------------------------------------------------------}

constructor TFPDDTriggerList.Create;

begin
  Inherited Create(False);
end;


function TFPDDTriggerList.GetTriggerDef(AIndex: Integer): TDDTriggerDef;

begin
  Result:=TDDTriggerDef(Items[AIndex]);
end;


{ ---------------------------------------------------------------------
  TDDSchemaDef, TDDSchemaDefs
  ---------------------------------------------------------------------}

function TDDSchemaDef.GetObjectName: String;

begin
  Result:=FSchemaName;
end;


procedure TDDSchemaDef.SetObjectName(const AValue: String);

begin
  FSchemaName:=AValue;
end;


class function TDDSchemaDef.DDObjectType: TObjectType;

begin
  Result:=otSchemaDef;
end;


constructor TDDSchemaDefs.Create;

begin
  Inherited Create(TDDSchemaDef,SKindSchema);
end;


function TDDSchemaDefs.GetSchema(AIndex: Integer): TDDSchemaDef;

begin
  Result:=TDDSchemaDef(Items[AIndex]);
end;


procedure TDDSchemaDefs.SetSchema(AIndex: Integer; const AValue: TDDSchemaDef);

begin
  Items[AIndex]:=AValue;
end;


function TDDSchemaDefs.AddSchema(const AName: String): TDDSchemaDef;

begin
  Result:=AddObject(AName) as TDDSchemaDef;
end;


function TDDSchemaDefs.IndexOfSchema(const AName: String): Integer;

begin
  Result:=IndexOfObject(AName);
end;


function TDDSchemaDefs.FindSchema(const AName: String): TDDSchemaDef;

begin
  Result:=TDDSchemaDef(FindObject(AName));
end;


function TDDSchemaDefs.SchemaByName(const AName: String): TDDSchemaDef;

begin
  Result:=TDDSchemaDef(ObjectByName(AName));
end;


{ ---------------------------------------------------------------------
  TDDViewDef, TDDViewDefs
  ---------------------------------------------------------------------}

constructor TDDViewDef.Create(ACollection: TCollection);

begin
  inherited Create(ACollection);
  FFields:=TDDFieldDefs.Create('');
end;


destructor TDDViewDef.Destroy;

begin
  FreeAndNil(FFields);
  inherited Destroy;
end;


procedure TDDViewDef.SetViewName(const AValue: String);

begin
  FViewName:=AValue;
  FFields.TableName:=AValue;
end;


function TDDViewDef.GetObjectName: String;

begin
  Result:=FViewName;
end;


procedure TDDViewDef.SetObjectName(const AValue: String);

begin
  ViewName:=AValue;
end;


class function TDDViewDef.DDObjectType: TObjectType;

begin
  Result:=otViewDef;
end;


procedure TDDViewDef.Assign(Source: TPersistent);

begin
  inherited Assign(Source);
  if Source is TDDViewDef then
    FFields.Assign(TDDViewDef(Source).Fields);
end;


procedure TDDViewDef.SaveToIni(Ini: TCustomInifile; ASection: String);

begin
  inherited SaveToIni(Ini,ASection);
  FFields.TableName:=ASection;
  try
    FFields.SaveToIni(Ini,ASection+SFieldSuffix);
  finally
    FFields.TableName:=ViewName;
  end;
end;


procedure TDDViewDef.LoadFromIni(Ini: TCustomInifile; ASection: String);

begin
  inherited LoadFromIni(Ini,ASection);
  FFields.TableName:=ASection;
  try
    FFields.LoadFromIni(Ini,ASection+SFieldSuffix);
  finally
    FFields.TableName:=ViewName;
  end;
end;


constructor TDDViewDefs.Create;

begin
  Inherited Create(TDDViewDef,SKindView);
end;


function TDDViewDefs.GetView(AIndex: Integer): TDDViewDef;

begin
  Result:=TDDViewDef(Items[AIndex]);
end;


procedure TDDViewDefs.SetView(AIndex: Integer; const AValue: TDDViewDef);

begin
  Items[AIndex]:=AValue;
end;


function TDDViewDefs.AddView(const AName: String): TDDViewDef;

begin
  Result:=AddObject(AName) as TDDViewDef;
end;


function TDDViewDefs.IndexOfView(const AName: String): Integer;

begin
  Result:=IndexOfObject(AName);
end;


function TDDViewDefs.FindView(const AName: String): TDDViewDef;

begin
  Result:=TDDViewDef(FindObject(AName));
end;


function TDDViewDefs.ViewByName(const AName: String): TDDViewDef;

begin
  Result:=TDDViewDef(ObjectByName(AName));
end;


{ ---------------------------------------------------------------------
  TDDProcedureParamDef, TDDProcedureParamDefs
  ---------------------------------------------------------------------}

function TDDProcedureParamDef.GetObjectName: String;

begin
  Result:=FParamName;
end;


procedure TDDProcedureParamDef.SetObjectName(const AValue: String);

begin
  FParamName:=AValue;
end;


class function TDDProcedureParamDef.DDObjectType: TObjectType;

begin
  Result:=otProcedureParamDef;
end;


constructor TDDProcedureParamDefs.Create(AProcedureDef: TDDProcedureDef);

begin
  Inherited Create(TDDProcedureParamDef,SKindParam);
  FProcedureDef:=AProcedureDef;
end;


function TDDProcedureParamDefs.GetParam(AIndex: Integer): TDDProcedureParamDef;

begin
  Result:=TDDProcedureParamDef(Items[AIndex]);
end;


procedure TDDProcedureParamDefs.SetParam(AIndex: Integer; const AValue: TDDProcedureParamDef);

begin
  Items[AIndex]:=AValue;
end;


function TDDProcedureParamDefs.AddParam(const AName: String): TDDProcedureParamDef;

begin
  Result:=AddObject(AName) as TDDProcedureParamDef;
end;


function TDDProcedureParamDefs.IndexOfParam(const AName: String): Integer;

begin
  Result:=IndexOfObject(AName);
end;


function TDDProcedureParamDefs.FindParam(const AName: String): TDDProcedureParamDef;

begin
  Result:=TDDProcedureParamDef(FindObject(AName));
end;


function TDDProcedureParamDefs.ParamByName(const AName: String): TDDProcedureParamDef;

begin
  Result:=TDDProcedureParamDef(ObjectByName(AName));
end;


{ ---------------------------------------------------------------------
  TDDProcedureDef, TDDProcedureDefs
  ---------------------------------------------------------------------}

constructor TDDProcedureDef.Create(ACollection: TCollection);

begin
  inherited Create(ACollection);
  FParams:=TDDProcedureParamDefs.Create(Self);
end;


destructor TDDProcedureDef.Destroy;

begin
  FreeAndNil(FParams);
  inherited Destroy;
end;


function TDDProcedureDef.GetObjectName: String;

begin
  Result:=FProcedureName;
end;


procedure TDDProcedureDef.SetObjectName(const AValue: String);

begin
  FProcedureName:=AValue;
end;


class function TDDProcedureDef.DDObjectType: TObjectType;

begin
  Result:=otProcedureDef;
end;


procedure TDDProcedureDef.Assign(Source: TPersistent);

begin
  inherited Assign(Source);
  if Source is TDDProcedureDef then
    FParams.Assign(TDDProcedureDef(Source).Params);
end;


procedure TDDProcedureDef.SaveToIni(Ini: TCustomInifile; ASection: String);

begin
  inherited SaveToIni(Ini,ASection);
  FParams.SetSectionPrefix(ASection+SParamPrefix);
  FParams.SaveToIni(Ini,ASection+SParamSuffix);
end;


procedure TDDProcedureDef.LoadFromIni(Ini: TCustomInifile; ASection: String);

begin
  inherited LoadFromIni(Ini,ASection);
  FParams.SetSectionPrefix(ASection+SParamPrefix);
  FParams.LoadFromIni(Ini,ASection+SParamSuffix);
end;


constructor TDDProcedureDefs.Create;

begin
  Inherited Create(TDDProcedureDef,SKindProcedure);
end;


function TDDProcedureDefs.GetProcedure(AIndex: Integer): TDDProcedureDef;

begin
  Result:=TDDProcedureDef(Items[AIndex]);
end;


procedure TDDProcedureDefs.SetProcedure(AIndex: Integer; const AValue: TDDProcedureDef);

begin
  Items[AIndex]:=AValue;
end;


function TDDProcedureDefs.AddProcedure(const AName: String; AllowOverload: Boolean): TDDProcedureDef;

begin
  Result:=AddObject(AName,AllowOverload) as TDDProcedureDef;
end;


function TDDProcedureDefs.IndexOfProcedure(const AName: String): Integer;

begin
  Result:=DDIndexOfSchemaItem(Self,AName);
end;


function TDDProcedureDefs.FindProcedure(const AName: String): TDDProcedureDef;

Var
  I : Integer;

begin
  I:=IndexOfProcedure(AName);
  if I=-1 then
    Result:=Nil
  else
    Result:=GetProcedure(I);
end;


function TDDProcedureDefs.ProcedureByName(const AName: String): TDDProcedureDef;

begin
  Result:=TDDProcedureDef(ObjectByName(AName));
end;


{ ---------------------------------------------------------------------
  TDDTriggerDef, TDDTriggerDefs
  ---------------------------------------------------------------------}

constructor TDDTriggerDef.Create(ACollection: TCollection);

begin
  inherited Create(ACollection);
  FActive:=True;
  FForEachRow:=True;
end;


function TDDTriggerDef.GetObjectName: String;

begin
  Result:=FTriggerName;
end;


procedure TDDTriggerDef.SetObjectName(const AValue: String);

begin
  FTriggerName:=AValue;
end;


class function TDDTriggerDef.DDObjectType: TObjectType;

begin
  Result:=otTriggerDef;
end;


constructor TDDTriggerDefs.Create;

begin
  Inherited Create(TDDTriggerDef,SKindTrigger);
end;


function TDDTriggerDefs.GetTrigger(AIndex: Integer): TDDTriggerDef;

begin
  Result:=TDDTriggerDef(Items[AIndex]);
end;


procedure TDDTriggerDefs.SetTrigger(AIndex: Integer; const AValue: TDDTriggerDef);

begin
  Items[AIndex]:=AValue;
end;


function TDDTriggerDefs.AddTrigger(const AName: String; const ATableName: String): TDDTriggerDef;

Var
  I : Integer;

begin
  if AName<>'' then
    For I:=0 to Count-1 do
      if (CompareText(GetTrigger(I).TriggerName,AName)=0)
         and (CompareText(GetTrigger(I).TableName,ATableName)=0) then
        Raise EDataDict.CreateFmt(SErrDuplicateObject,[SKindTrigger,AName]);
  Result:=AddObject(AName,True) as TDDTriggerDef;
  Result.TableName:=ATableName;
end;


function TDDTriggerDefs.IndexOfTrigger(const AName: String; const ATableName: String): Integer;

Var
  I : Integer;

begin
  Result:=-1;
  I:=0;
  While (Result=-1) and (I<Count) do
    begin
    if (CompareText(GetTrigger(I).TriggerName,AName)=0)
       and ((ATableName='') or (CompareText(GetTrigger(I).TableName,ATableName)=0)) then
      Result:=I;
    Inc(I);
    end;
end;


function TDDTriggerDefs.FindTrigger(const AName: String; const ATableName: String): TDDTriggerDef;

Var
  I : Integer;

begin
  I:=IndexOfTrigger(AName,ATableName);
  if I=-1 then
    Result:=Nil
  else
    Result:=GetTrigger(I);
end;


function TDDTriggerDefs.TriggerByName(const AName: String): TDDTriggerDef;

begin
  Result:=FindTrigger(AName);
  if Result=Nil then
    Raise EDataDict.CreateFmt(SErrObjectNotFound,[SKindTrigger,AName]);
end;


function TDDTriggerDefs.FillTableTriggerList(const ATableName: String; AList: TFPDDTriggerList): Integer;

Var
  I : Integer;

begin
  Result:=0;
  For I:=0 to Count-1 do
    if (GetTrigger(I).TableName<>'') and (CompareText(GetTrigger(I).TableName,ATableName)=0) then
      begin
      AList.Add(GetTrigger(I));
      Inc(Result);
      end;
end;


{ ---------------------------------------------------------------------
  TDDExceptionDef, TDDExceptionDefs
  ---------------------------------------------------------------------}

function TDDExceptionDef.GetObjectName: String;

begin
  Result:=FExceptionName;
end;


procedure TDDExceptionDef.SetObjectName(const AValue: String);

begin
  FExceptionName:=AValue;
end;


class function TDDExceptionDef.DDObjectType: TObjectType;

begin
  Result:=otExceptionDef;
end;


constructor TDDExceptionDefs.Create;

begin
  Inherited Create(TDDExceptionDef,SKindException);
end;


function TDDExceptionDefs.GetException(AIndex: Integer): TDDExceptionDef;

begin
  Result:=TDDExceptionDef(Items[AIndex]);
end;


procedure TDDExceptionDefs.SetException(AIndex: Integer; const AValue: TDDExceptionDef);

begin
  Items[AIndex]:=AValue;
end;


function TDDExceptionDefs.AddException(const AName: String): TDDExceptionDef;

begin
  Result:=AddObject(AName) as TDDExceptionDef;
end;


function TDDExceptionDefs.IndexOfException(const AName: String): Integer;

begin
  Result:=IndexOfObject(AName);
end;


function TDDExceptionDefs.FindException(const AName: String): TDDExceptionDef;

begin
  Result:=TDDExceptionDef(FindObject(AName));
end;


function TDDExceptionDefs.ExceptionByName(const AName: String): TDDExceptionDef;

begin
  Result:=TDDExceptionDef(ObjectByName(AName));
end;


{ ---------------------------------------------------------------------
  TDDRoleDef, TDDRoleDefs
  ---------------------------------------------------------------------}

function TDDRoleDef.GetObjectName: String;

begin
  Result:=FRoleName;
end;


procedure TDDRoleDef.SetObjectName(const AValue: String);

begin
  FRoleName:=AValue;
end;


class function TDDRoleDef.DDObjectType: TObjectType;

begin
  Result:=otRoleDef;
end;


constructor TDDRoleDefs.Create;

begin
  Inherited Create(TDDRoleDef,SKindRole);
end;


function TDDRoleDefs.GetRole(AIndex: Integer): TDDRoleDef;

begin
  Result:=TDDRoleDef(Items[AIndex]);
end;


procedure TDDRoleDefs.SetRole(AIndex: Integer; const AValue: TDDRoleDef);

begin
  Items[AIndex]:=AValue;
end;


function TDDRoleDefs.AddRole(const AName: String): TDDRoleDef;

begin
  Result:=AddObject(AName) as TDDRoleDef;
end;


function TDDRoleDefs.IndexOfRole(const AName: String): Integer;

begin
  Result:=IndexOfObject(AName);
end;


function TDDRoleDefs.FindRole(const AName: String): TDDRoleDef;

begin
  Result:=TDDRoleDef(FindObject(AName));
end;


function TDDRoleDefs.RoleByName(const AName: String): TDDRoleDef;

begin
  Result:=TDDRoleDef(ObjectByName(AName));
end;


{ ---------------------------------------------------------------------
  TDDGrantDef, TDDGrantDefs
  ---------------------------------------------------------------------}

function TDDGrantDef.GetObjectName: String;

begin
  Result:=FObjectName;
end;


procedure TDDGrantDef.SetObjectName(const AValue: String);

begin
  FObjectName:=AValue;
end;


function TDDGrantDef.GetSectionName: String;

begin
  Result:=IntToStr(Index+1);
end;


class function TDDGrantDef.DDObjectType: TObjectType;

begin
  Result:=otGrantDef;
end;


constructor TDDGrantDefs.Create;

begin
  Inherited Create(TDDGrantDef,SKindGrant);
end;


function TDDGrantDefs.GetGrant(AIndex: Integer): TDDGrantDef;

begin
  Result:=TDDGrantDef(Items[AIndex]);
end;


procedure TDDGrantDefs.SetGrant(AIndex: Integer; const AValue: TDDGrantDef);

begin
  Items[AIndex]:=AValue;
end;


function TDDGrantDefs.AddGrant(AObjectType: TObjectType; const AObjectName, AGrantee: String): TDDGrantDef;

begin
  Result:=Add as TDDGrantDef;
  Result.ObjectType:=AObjectType;
  Result.ObjectName:=AObjectName;
  Result.Grantee:=AGrantee;
end;


function TDDGrantDefs.IndexOfGrant(AObjectType: TObjectType; const AObjectName, AGrantee: String): Integer;

Var
  G : TDDGrantDef;

begin
  Result:=Count-1;
  While (Result>=0) do
    begin
    G:=GetGrant(Result);
    if (G.ObjectType=AObjectType) and (CompareText(G.ObjectName,AObjectName)=0)
       and (CompareText(G.Grantee,AGrantee)=0) then
      Exit;
    Dec(Result);
    end;
end;


function TDDGrantDefs.FindGrant(AObjectType: TObjectType; const AObjectName, AGrantee: String): TDDGrantDef;

Var
  I : Integer;

begin
  I:=IndexOfGrant(AObjectType,AObjectName,AGrantee);
  if I=-1 then
    Result:=Nil
  else
    Result:=GetGrant(I);
end;


{ ---------------------------------------------------------------------
  TDDUserTypeDef, TDDUserTypeDefs
  ---------------------------------------------------------------------}

constructor TDDUserTypeDef.Create(ACollection: TCollection);

begin
  inherited Create(ACollection);
  FValues:=TStringList.Create;
  FFields:=TDDFieldDefs.Create('');
end;


destructor TDDUserTypeDef.Destroy;

begin
  FreeAndNil(FFields);
  FreeAndNil(FValues);
  inherited Destroy;
end;


procedure TDDUserTypeDef.SetTypeName(const AValue: String);

begin
  FTypeName:=AValue;
  FFields.TableName:=AValue;
end;


procedure TDDUserTypeDef.SetValues(const AValue: TStrings);

begin
  FValues.Assign(AValue);
end;


function TDDUserTypeDef.GetObjectName: String;

begin
  Result:=FTypeName;
end;


procedure TDDUserTypeDef.SetObjectName(const AValue: String);

begin
  TypeName:=AValue;
end;


class function TDDUserTypeDef.DDObjectType: TObjectType;

begin
  Result:=otUserTypeDef;
end;


procedure TDDUserTypeDef.Assign(Source: TPersistent);

begin
  inherited Assign(Source);
  if Source is TDDUserTypeDef then
    FFields.Assign(TDDUserTypeDef(Source).Fields);
end;


procedure TDDUserTypeDef.SaveToIni(Ini: TCustomInifile; ASection: String);

begin
  inherited SaveToIni(Ini,ASection);
  FFields.TableName:=ASection;
  try
    FFields.SaveToIni(Ini,ASection+SFieldSuffix);
  finally
    FFields.TableName:=TypeName;
  end;
end;


procedure TDDUserTypeDef.LoadFromIni(Ini: TCustomInifile; ASection: String);

begin
  inherited LoadFromIni(Ini,ASection);
  FFields.TableName:=ASection;
  try
    FFields.LoadFromIni(Ini,ASection+SFieldSuffix);
  finally
    FFields.TableName:=TypeName;
  end;
end;


constructor TDDUserTypeDefs.Create;

begin
  Inherited Create(TDDUserTypeDef,SKindUserType);
end;


function TDDUserTypeDefs.GetUserType(AIndex: Integer): TDDUserTypeDef;

begin
  Result:=TDDUserTypeDef(Items[AIndex]);
end;


procedure TDDUserTypeDefs.SetUserType(AIndex: Integer; const AValue: TDDUserTypeDef);

begin
  Items[AIndex]:=AValue;
end;


function TDDUserTypeDefs.AddUserType(const AName: String): TDDUserTypeDef;

begin
  Result:=AddObject(AName) as TDDUserTypeDef;
end;


function TDDUserTypeDefs.IndexOfUserType(const AName: String): Integer;

begin
  Result:=IndexOfObject(AName);
end;


function TDDUserTypeDefs.FindUserType(const AName: String): TDDUserTypeDef;

begin
  Result:=TDDUserTypeDef(FindObject(AName));
end;


function TDDUserTypeDefs.UserTypeByName(const AName: String): TDDUserTypeDef;

begin
  Result:=TDDUserTypeDef(ObjectByName(AName));
end;


initialization
  RegisterSQLDialect('ANSI',TFPDDSQLEngine);

finalization
  if assigned(DDEngines) then FreeAndNil(DDEngines);
  FreeAndNil(DDSQLDialects);
end.

