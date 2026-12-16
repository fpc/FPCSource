{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2026 by Michael Van Canneyt
    member of the Free Pascal development team

    SQL generation for DDL operations

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit Opf.DDL;

{$mode objfpc}{$H+}

interface

uses
{$IFDEF FPC_DOTTEDUNITS}
  System.Classes, System.SysUtils, System.TypInfo, Data.Db, Data.Sqldb, Data.Dict.Base,
{$ELSE}
  Classes, SysUtils, typinfo, db, sqldb, fpdatadict,
{$ENDIF}
  Opf.Types, Opf.Driver, Opf.Sql, Opf.Registry, Opf.Fields, Opf.Relations, Opf.M2M, Opf.Schema;

Type

  TOPDDLBuilder = Class;
  TOPDDLBuilderClass = Class of TOPDDLBuilder;

  TSQLCreateOption = (coForceQuotes,coForceNewLine,coIfNotExists);
  TSQLCreateOptions = set of TSQLCreateOption;

  TSchemaCreateOption = (scoForeignKeys, scoIndexes, scoJunctionTables);
  TSchemaCreateOptions = set of TSchemaCreateOption;

  // Called inside the DDL transaction, after the statements and before the commit
  TOPDDLTransactionEvent = procedure(aConnection: TSQLConnection; aTransaction: TSQLTransaction) of object;

  { TOPDDLBuilder }

  TOPDDLBuilder = Class(TOPBaseComponent)
  Private
    Class var
       _InstanceClass : TOPDDLBuilderClass;
       _Instance : TOPDDLBuilder;
  private
    FDefaultStringFieldLength: Integer;
    FDriver: TSQLDriver;
    FDriverOwned: Boolean;
    FFKPrefix: String;
    FMaxStringFieldLength: Integer;
    FOptions: TSQLBuildOptions;
    FPKSuffix: String;
    FQuoteChar: String;
    FRegistry: TOPRegistry;
    FSQLDialect: TSQLDialect;
    FUQPrefix: String;
    function GetDriver: TSQLDriver;
    function GetQuoteChar: String;
    function GetRegistry: TOPRegistry;
    function IsQuoteCharStored: Boolean;
    procedure SetDriver(AValue: TSQLDriver);
    procedure SetRegistry(AValue: TOPRegistry);
    procedure SetSQLDialect(AValue: TSQLDialect);
  Protected
    // PostgreSQL: run aStatement only if aTable has no constraint aConstraint (both as written in SQL)
    function PGIfNoConstraint(const aTable, aConstraint, aStatement: UTF8String): UTF8String;
    // Run statements and aInTransaction in one transaction of our own
    procedure RunDDL(aConnection: TSQLConnection; const aStatements: array of UTF8String;
      aInTransaction: TOPDDLTransactionEvent; aNumbered: Boolean);
    // Add separator character/string to S.
    function AddSep(var S : UTF8string; aType : TSeparatorType) : Boolean; virtual;
    // Format keyword
    Function KeyWord(aKeyWord : TSQLKeyword) : UTF8String; virtual;
    // Format a type name obtained from the driver like a keyword
    Function TypeSQL(const aType : UTF8String) : UTF8String;
    // Dialect keyword resolution - delegates to Driver
    function GetBooleanKeyword: TSQLKeyWord; virtual;
    // Column type for a 32-bit whole number: the driver type or the INT keyword
    function IntTypeSQL: UTF8String;
    // Column type for a 16-bit whole number: the driver type or the SMALLINT keyword
    function SmallIntTypeSQL: UTF8String;
    function GetBlobKeyword: TSQLKeyWord; virtual;
    function GetMemoKeyword: TSQLKeyWord; virtual;
    function GetMemoSuffix: UTF8String; virtual;
    function NeedsFloatOverDecimal: Boolean; virtual;
    function SupportsIfNotExists: Boolean; virtual;
    // The following are used when creating a CREATE sql statement
    Function BlobField : String; virtual;
    Function MemoField : String; virtual;
    function GetClassField(aField: TOPFieldMap; const aTable: UTF8string): UTF8string; virtual;
    function GetFloatField(aField: TOPFieldMap; const aTable: UTF8string): UTF8string; virtual;
    function GetStringField(aField: TOPFieldMap; const aTable: UTF8string): UTF8String; virtual;
    function GetIntegerField(aField: TOPFieldMap; const aTable: String): UTF8String; virtual;
    function GetBooleanField(aField: TOPFieldMap; const aTable: UTF8string): UTF8string; virtual;
    // ' DEFAULT <value>' for a field with a default value, empty otherwise
    function GetDefaultClauseSQL(aField: TOPFieldMap): UTF8String; virtual;
    // Generated constraint name, shortened to the dialect's identifier length.
    // For a foreign key aObjectName is the parent table.
    Function GetConstraintName(Const aTableName,aObjectName : String; aType : TSQLConstraintType) : UTF8String; virtual;
    // A user supplied name: quoted as needed, raises if too long for the dialect
    Function CheckedName(Const aName : UTF8String) : UTF8String;
    // A name as written in SQL without its quotes
    Function StoredName(Const aSQLName : UTF8String) : UTF8String;
    // Identifier formatter of the SQL engines of CreateSQLEngine
    Function EngineIdentifier(const aName : String; aForce : Boolean) : String;
    // An empty data dictionary of the dialect
    Function NewDictionary : TFPDataDictionary;
    // CREATE TABLE of aTable written by aEngine
    Function TableCreateSQL(aEngine : TFPDDSQLEngine; aTable : TDDTableDef) : UTF8String;
    // Field aColumn of a new table aTable of aDD: the column of aField, or one with only a name
    Function ColumnDef(aDD : TFPDataDictionary; aEngine : TFPDDSQLEngine; const aTable, aColumn : UTF8String;
      aField : TOPFieldMap) : TDDFieldDef;
    // Patterns that are not allowed in SQL identifiers. Override to adapt per dialect.
    Function GetUnsafeIdentifierPatterns : TUTF8StringArray; virtual;
  Public
    // Frees the shared builder instance when the program ends
    Class Destructor cleanup;
    // Sets the class used to create the shared builder instance
    Class Procedure SetInstanceClass(aClass: TOPDDLBuilderClass);
    // Returns the shared builder instance, creating it when needed
    Class Function Instance : TOPDDLBuilder;
    // Frees the shared builder instance
    Class Procedure ClearInstance;
  Public
    // Creates a table builder with default settings
    Constructor Create(aOwner : TComponent); override;
    // Frees the builder and the driver it created
    Destructor Destroy; override;
    // The exception class raised for builder errors
    class function GetExceptionClass: EOPFClass; override;

    // Identifier for use in DDL: validated, quoted (aForce or sboQuoteIdentifiers)
    // or transformed according to the driver's reserved word strategy.
    Function MaybeQuoteIdentifier(Const S : UTF8string; aType : TIdentifierType = itField; aForce : Boolean = False) : UTF8String; virtual;
    // Column definition of the field: type, NOT NULL, UNIQUE and DEFAULT
    function GetPropertyDefSQL(Const aTable: UTF8string; aField: TOPFieldMap): UTF8String; virtual;
    // Column type of the field
    function GetColumnTypeSQL(Const aTable: UTF8string; aField: TOPFieldMap): UTF8String; virtual;
    // Column type of an auto-increment primary key field
    function GetAutoIncTypeSQL(aField: TOPFieldMap): UTF8String; virtual;
    { Data dictionary SQL engine of the dialect that writes the statements of
      this builder: identifiers as MaybeQuoteIdentifier writes them (always
      quoted with coForceQuotes), IF NOT EXISTS with coIfNotExists. The
      caller frees it. }
    Function CreateSQLEngine(aCreateOptions : TSQLCreateOptions = []) : TFPDDSQLEngine; virtual; overload;
    // CreateSQLEngine for another dialect than SQLDialect
    Function CreateSQLEngine(aCreateOptions : TSQLCreateOptions; aDialect : TSQLDialect) : TFPDDSQLEngine; virtual; overload;
    // Statement that creates the table
    Function GetCreateSQL(Const aTable : UTF8string; aMap : TOPFieldMapArray; aCreateOptions : TSQLCreateOptions = []) : UTF8string; virtual;
    // Create table SQL with the given name for the primary key constraint
    Function GetCreateSQL(Const aTable : UTF8string; aMap : TOPFieldMapArray; const aPKConstraintName: UTF8String; aCreateOptions : TSQLCreateOptions = []) : UTF8string; virtual;
    // Runs one statement that changes the database structure, in a transaction of its own.
    // When the connection's transaction is active, it is left alone: on PostgreSQL and
    // Firebird the statement runs beside it, other databases raise EOPFDDL.
    Procedure ExecDDL(aConnection: TSQLConnection; const aSQL: UTF8String); virtual;
    // Execute DDL statements. When the dialect supports transactional DDL, all
    // statements and aInTransaction run in one transaction: a failure leaves
    // nothing applied. Otherwise each statement is committed on its own and
    // aInTransaction runs in a transaction of its own after the last one.
    Procedure ExecDDLList(aConnection: TSQLConnection; const aStatements: TUTF8StringArray;
      aInTransaction: TOPDDLTransactionEvent = Nil); virtual;
    // Generate and execute CREATE TABLE with automatic transaction management
    Procedure CreateTable(aConnection: TSQLConnection; const aTable: UTF8String; aMap: TOPFieldMapArray; aCreateOptions: TSQLCreateOptions = []); virtual;
    // Generate ALTER TABLE ADD CONSTRAINT FOREIGN KEY SQL
    Function GetAddForeignKeySQL(const aChildTable, aFKFieldName, aParentTable, aPKFieldName: UTF8String;
      aDBCascade: Boolean; const aConstraintName: UTF8String = ''; aCreateOptions: TSQLCreateOptions = []): UTF8String; virtual;
    // ALTER TABLE ADD CONSTRAINT for a relation, metadata resolved from the registry
    Function GetForeignKeySQL(aRelation: TOPRelationDef; aRegistry: TOPRegistry;
      aCreateOptions: TSQLCreateOptions = []): UTF8String; virtual;
    // Adds the foreign key of a relation to the database
    Procedure CreateForeignKey(aConnection: TSQLConnection; aRelation: TOPRelationDef; aRegistry: TOPRegistry;
      aCreateOptions: TSQLCreateOptions = []); virtual;
    // Statement that creates the link table of a many-to-many relation
    Function GetCreateJunctionTableSQL(aDef: TOPManyToManyDef; aRegistry: TOPRegistry;
      aCreateOptions: TSQLCreateOptions = []): UTF8String; virtual;
    // Creates the link table of a many-to-many relation in the database
    Procedure CreateJunctionTable(aConnection: TSQLConnection; aDef: TOPManyToManyDef;
      aRegistry: TOPRegistry; aCreateOptions: TSQLCreateOptions = []); virtual;
    // Generate CREATE INDEX SQL
    Function GetCreateIndexSQL(const aTable: UTF8String; aIndex: TOPIndexDef; aCreateOptions: TSQLCreateOptions = []): UTF8String; virtual;
    // Execute CREATE INDEX for each index definition
    Procedure CreateIndexes(aConnection: TSQLConnection; const aTable: UTF8String; aIndexes: TOPIndexDefArray;
      aCreateOptions: TSQLCreateOptions = []); virtual;
    // The registered classes in the order their tables can be created: parents before children
    Function GetCreationOrder(aRegistry: TOPRegistry; aRelationRegistry: TOPRelationRegistry): TClassArray; virtual; overload;
    // aAllowCycles: classes in a relation cycle are added in registration order
    // instead of raising. Only valid when foreign keys are added after all tables.
    Function GetCreationOrder(aRegistry: TOPRegistry; aRelationRegistry: TOPRelationRegistry; aAllowCycles: Boolean): TClassArray; virtual; overload;
    // The statements of CreateSchema, in execution order, written by the data dictionary
    // script builder. On SQLite the foreign keys are part of CREATE TABLE.
    Function GetCreateSchemaSQL(aRegistry: TOPRegistry; aRelationRegistry: TOPRelationRegistry;
      aM2MRegistry: TOPManyToManyRegistry; aCreateOptions: TSQLCreateOptions;
      aSchemaOptions: TSchemaCreateOptions): TUTF8StringArray; virtual;
    // Create complete schema: tables, indexes, foreign keys, junction tables.
    // On PostgreSQL and SQLite a failure leaves nothing created.
    Procedure CreateSchema(aConnection: TSQLConnection; aRegistry: TOPRegistry;
      aRelationRegistry: TOPRelationRegistry; aM2MRegistry: TOPManyToManyRegistry;
      aCreateOptions: TSQLCreateOptions = []; aSchemaOptions: TSchemaCreateOptions = [scoForeignKeys, scoIndexes, scoJunctionTables]); virtual;
    // Statement that adds a column to a table
    Function GetAddColumnSQL(const aTable: UTF8String; aField: TOPFieldMap): UTF8String; virtual;
    // Statement to run after GetAddColumnSQL for a unique field, empty for another field:
    // the unique constraint; on SQLite a unique index of that name
    Function GetAddUniqueIndexSQL(const aTable: UTF8String; aField: TOPFieldMap): UTF8String; virtual;
    // Statement that removes a column from a table
    Function GetDropColumnSQL(const aTable, aColumn: UTF8String): UTF8String; virtual;
    // Statement that changes the type of a column to match the field
    Function GetAlterColumnTypeSQL(const aTable, aColumn: UTF8String; aField: TOPFieldMap): UTF8String; virtual;
    // Statement to run after GetAlterColumnTypeSQL for an auto-increment key,
    // empty if none. PostgreSQL: a SERIAL sequence keeps its type when the
    // column becomes BIGINT, so it is changed too (PostgreSQL 10 and later).
    Function GetAlterAutoIncTypeSQL(const aTable, aColumn: UTF8String; aField: TOPFieldMap): UTF8String; virtual;
    // The name as the database stores it (apart from case): the reserved word
    // strategy applied, without quotes. Used to compare names with the database.
    Function PhysicalIdentifier(const aName: UTF8String; aType: TIdentifierType = itField): UTF8String; virtual;
    // aField is needed for MySQL and SQL Server, which redefine the whole column
    Function GetAlterColumnNullableSQL(const aTable, aColumn: UTF8String; aNullable: Boolean;
      aField: TOPFieldMap = Nil): UTF8String; virtual;
    // Statement that removes a table
    Function GetDropTableSQL(const aTable: UTF8String): UTF8String; virtual;
    // aTable is needed for MySQL and SQL Server
    Function GetDropIndexSQL(const aIndexName: UTF8String; const aTable: UTF8String = ''): UTF8String; virtual;
    // Statement that removes a foreign key constraint from a table
    Function GetDropForeignKeySQL(const aTable, aConstraintName: UTF8String): UTF8String; virtual;
    // Migration statements for the differences, ordered and written by the data dictionary
    // migration generator. Changes the database cannot make are left out.
    Function GenerateMigrationSQL(const aDiffs: TOPSchemaDiffArray;
      aRegistry: TOPRegistry; aRelationRegistry: TOPRelationRegistry;
      aM2MRegistry: TOPManyToManyRegistry): TUTF8StringArray; virtual;
    // Schema introspection - reads actual database schema into an in-memory model
    Function IntrospectSchema(aConnection: TSQLConnection): TOPSchemaInfo; virtual;
    // The SQL driver for dialect-specific behavior. Auto-created from SQLDialect when not explicitly set.
    Property Driver : TSQLDriver Read GetDriver Write SetDriver;
  Published
    // Registry to look up classes
    Property Registry : TOPRegistry Read GetRegistry Write SetRegistry;
    // Options that control how statements are written
    Property Options : TSQLBuildOptions Read FOptions Write FOptions;
    // Quote character when quoting identifiers. Empty: use the driver's quoting.
    Property QuoteChar : String Read GetQuoteChar Write FQuoteChar stored IsQuoteCharStored;
    // Suffix for primary key definition
    Property PKSuffix : String Read FPKSuffix Write FPKSuffix;
    // Prefix for foreign key constraint names
    Property FKPrefix : String Read FFKPrefix Write FFKPrefix;
    // Prefix for unique constraint names
    Property UQPrefix : String Read FUQPrefix Write FUQPrefix;
    // If no size was given for a string field, take this size
    Property DefaultStringFieldLength : Integer Read FDefaultStringFieldLength Write FDefaultStringFieldLength default 255;
    // If a string size is larger than this, a memo field is used instead of a string field.
    Property MaxStringFieldLength : Integer Read FMaxStringFieldLength Write FMaxStringFieldLength default MaxStringLen;
    // The kind of database the statements are written for
    Property SQLDialect : TSQLDialect Read FSQLDialect Write SetSQLDialect;
  end;

Function OPDDLBuilder : TOPDDLBuilder;

implementation

uses
{$IFDEF FPC_DOTTEDUNITS}
  System.Variants, Data.Dict.Diff, Data.Dict.Script, Data.Dict.Migrate, Data.Dict.Sqlite3,
{$ELSE}
  Variants, fpdddiff, fpddscript, fpddmigrate, fpddsqlite3,
{$ENDIF}
  Opf.Consts, Opf.Logging, Opf.Transaction, Opf.FieldValue, Opf.DataDict;

var
  SQLFormatSettings: TFormatSettings;

function OPDDLBuilder: TOPDDLBuilder;
begin
  Result:=TOPDDLBuilder.Instance;
end;

{ TOPDDLBuilder }

function TOPDDLBuilder.GetDriver: TSQLDriver;
begin
  if FDriver=Nil then
  begin
    FDriver:=TSQLDriver.CreateDriver(FSQLDialect);
    FDriverOwned:=True;
  end;
  Result:=FDriver;
end;

procedure TOPDDLBuilder.SetDriver(AValue: TSQLDriver);
begin
  if FDriver=AValue then Exit;
  if FDriverOwned then
    FreeAndNil(FDriver);
  FDriver:=AValue;
  FDriverOwned:=False;
  if Assigned(FDriver) then
    FSQLDialect:=FDriver.Dialect;
end;

procedure TOPDDLBuilder.SetSQLDialect(AValue: TSQLDialect);
begin
  if FSQLDialect=AValue then Exit;
  FSQLDialect:=AValue;
  if FDriverOwned then
    FreeAndNil(FDriver);
end;

function TOPDDLBuilder.KeyWord(aKeyWord: TSQLKeyword): UTF8String;

begin
  Result:=aKeyWord.ToString;
  if (sboKeywordsLowerCase in Options) then
    Result:=LowerCase(Result);
end;


function TOPDDLBuilder.GetUnsafeIdentifierPatterns: TUTF8StringArray;
begin
  Result:=TUTF8StringArray.Create(';','''','--','/*',#10,#13);
end;

function TOPDDLBuilder.MaybeQuoteIdentifier(const S: UTF8string; aType : TIdentifierType = itField; aForce : Boolean = False): UTF8String;
var
  P: UTF8String;
  lDot: Integer;
begin
  lDot:=Pos('.',S);
  // A table name may be qualified (schema.table): each part is formatted on its own
  if (aType=itTable) and (lDot>0) then
    Exit(MaybeQuoteIdentifier(Copy(S,1,lDot-1),itField,aForce)+'.'+
         MaybeQuoteIdentifier(Copy(S,lDot+1,Length(S)-lDot),itTable,aForce));
  for P in GetUnsafeIdentifierPatterns do
    if Pos(P,S)>0 then
      RaiseError('MaybeQuoteIdentifier', SErrUnsafeIdentifier, [S]);
  aForce:=aForce or (sboQuoteIdentifiers in Options);
  if aForce and (FQuoteChar<>'') then
    Result:=FQuoteChar+StringReplace(S,FQuoteChar,FQuoteChar+FQuoteChar,[rfReplaceAll])+FQuoteChar
  else
    Result:=Driver.FormatIdentifier(S,aForce);
end;

function TOPDDLBuilder.GetQuoteChar: String;
begin
  Result:=FQuoteChar;
  if Result='' then
    Result:=Driver.QuoteChar;
end;

function TOPDDLBuilder.IsQuoteCharStored: Boolean;
begin
  Result:=FQuoteChar<>'';
end;

function TOPDDLBuilder.AddSep(var S: UTF8string; aType: TSeparatorType): Boolean;

Const
  Seps : Array[TSeparatorType] of UTF8String = (', ','=','');
  KWSeps = [stAnd];
  KW : Array[TSeparatorType] of TSQLKeyWord = (kwNone,kwNone,kwAnd);

begin
  Result:=S<>'';
  if (Not Result) then
    Exit;
  if aType in KWSeps then
    S:=S+' '+Keyword(KW[aType])+' '
  else
    begin
    if (sboSpaceAfterSeparator in Options) and (aType = stEqual) then
      S:=S+' ';
    S:=S+Seps[aType];
    if sboSpaceAfterSeparator in Options then
      S:=S+' ';
    end;
end;

constructor TOPDDLBuilder.Create(aOwner: TComponent);
begin
  inherited Create(aOwner);
  FQuoteChar:=''; // Use the driver's quoting
  FPKSuffix:='_PK';
  FFKPrefix:='fk_';
  FUQPrefix:='uq_';
  FDefaultStringFieldLength:=255;
  FMaxStringFieldLength:=MaxStringLen;
end;

destructor TOPDDLBuilder.Destroy;
begin
  if FDriverOwned then
    FDriver.Free;
  inherited Destroy;
end;

function TOPDDLBuilder.GetRegistry: TOPRegistry;
begin
  Result := FRegistry;
  if Result = nil then
    Result := TOPRegistry.Instance;
end;

procedure TOPDDLBuilder.SetRegistry(AValue: TOPRegistry);

begin
  if FRegistry=AValue then Exit;
  if Assigned(FRegistry) then
    FRegistry.RemoveFreeNotification(Self);
  FRegistry:=AValue;
  if Assigned(FRegistry) then
    FRegistry.FreeNotification(Self);
end;

class destructor TOPDDLBuilder.cleanup;
begin
  ClearInstance;
end;

class function TOPDDLBuilder.GetExceptionClass: EOPFClass;
begin
  Result := EOPFDDL;
end;

class procedure TOPDDLBuilder.SetInstanceClass(aClass: TOPDDLBuilderClass);
begin
  if Assigned(_Instance) then
     _Instance.RaiseError('SetInstanceClass', SErrSQLBuilderCreated);
  _InstanceClass:=aClass;
end;

class function TOPDDLBuilder.Instance: TOPDDLBuilder;
begin
  if _Instance=Nil then
  begin
    EnterCriticalSection(OPFSingletonLock);
    try
      if _Instance=Nil then
         begin
         if _InstanceClass=Nil then
            _InstanceClass:=TOPDDLBuilder;
         _Instance:=_InstanceClass.Create(Nil);
         end;
    finally
      LeaveCriticalSection(OPFSingletonLock);
    end;
  end;
  Result:=_Instance;
end;

class procedure TOPDDLBuilder.ClearInstance;
begin
  FreeAndNil(_Instance);
end;

function TOPDDLBuilder.IntTypeSQL: UTF8String;
begin
  Result:=TypeSQL(Driver.GetIntTypeSQL);
  if Result='' then
    Result:=KeyWord(kwINT);
end;

function TOPDDLBuilder.SmallIntTypeSQL: UTF8String;
begin
  Result:=TypeSQL(Driver.GetSmallIntTypeSQL);
  if Result='' then
    Result:=KeyWord(kwSmallInt);
end;

function TOPDDLBuilder.GetBooleanKeyword: TSQLKeyWord;
begin
  Result:=Driver.GetBooleanKeyword;
end;

function TOPDDLBuilder.GetBlobKeyword: TSQLKeyWord;
begin
  Result:=Driver.GetBlobKeyword;
end;

function TOPDDLBuilder.GetMemoKeyword: TSQLKeyWord;
begin
  Result:=Driver.GetMemoKeyword;
end;

function TOPDDLBuilder.GetMemoSuffix: UTF8String;
begin
  Result:=Driver.GetMemoSuffix;
end;

function TOPDDLBuilder.NeedsFloatOverDecimal: Boolean;
begin
  Result:=Driver.NeedsFloatOverDecimal;
end;

function TOPDDLBuilder.SupportsIfNotExists: Boolean;
begin
  Result:=Driver.SupportsIfNotExists;
end;

function TOPDDLBuilder.GetIntegerField(aField: TOPFieldMap; const aTable: String): UTF8String;

begin
  if aField.MaxSize<0 then
    RaiseError('GetIntegerField', SErrUnsupportedIntegerBound, [aTable,aField.FieldName,aField.MaxSize]);
  // Unsigned 32-bit values above High(Integer) need a 64-bit column, unless
  // the size (an Integer) limits the values
  if OPFIsUnsigned32(aField) and (aField.MaxSize=0) then
    Result:=TypeSQL(Driver.GetBigIntTypeSQL)
  else if (aField.MaxSize>maxSmallint) or (aField.MaxSize=0) then
    Result:=IntTypeSQL
  else
    Result:=SmallIntTypeSQL
end;

function TOPDDLBuilder.GetStringField(aField : TOPFieldMap;const aTable: UTF8string) : UTF8String;

Var
  L,N : Integer;

begin
  Result:='';
  L:=aField.MaxSize;
  N:=aField.MinSize;
  if L=0 then
    begin
    if aField.PropertyKind=tkSString then
      L:=255
    else if aField.PropertyKind in [tkChar,tkUChar,tkWChar] then
      begin
      L:=1;
      N:=1;
      end
    else
      L:=DefaultStringFieldLength;
    end;
  if L<=0 then
    RaiseError('GetStringField', SErrUnableToGetStringLength, [aTable,aField.FieldName]);
  if L>MaxStringFieldLength then
    Result:=MemoField
  else
    begin
    // The driver's own type (SQL Server: NVARCHAR with UnicodeStrings)
    Result:=TypeSQL(Driver.GetStringTypeSQL((N>0) and (N=L), L));
    if Result<>'' then
      Exit;
    if (N>0) and (N=L) then
      Result:=KeyWord(kwCHAR)
    else
      Result:=KeyWord(kwVarCHAR);
    Result:=Result+'('+IntToStr(L)+')';
    end;
end;


function TOPDDLBuilder.GetFloatField(aField: TOPFieldMap;const aTable: UTF8string): UTF8string;

var
  Kind: TOPFloatKind;

begin
  if aField.MaxSize<0 then
    RaiseError('GetFloatField', SErrUnsupportedFloatBound, [aTable, aField.FieldName, aField.MaxSize]);
  Kind:=OPFFloatKind(aField);
  // Date/time: a native column type unless numeric storage is requested
  if OPFIsNativeDateTime(aField) then
    Exit(TypeSQL(Driver.GetDateTimeTypeSQL(Kind)));
  // An explicit precision wins
  if (aField.MaxSize>0) and not NeedsFloatOverDecimal then
    begin
    Result:=KeyWord(kwDecimal);
    Result:=Result+Format('(%d,%d)',[aField.MaxSize,aField.minSize]);
    Exit;
    end;
  case Kind of
    fkCurrency:
      Result:=TypeSQL(Driver.GetCurrencyTypeSQL);
    fkSingle:
      Result:=TypeSQL(Driver.GetSingleTypeSQL);
    fkComp:
      Result:=TypeSQL(Driver.GetBigIntTypeSQL);
    fkDouble, fkExtended, fkDateTime, fkDate, fkTime:
      Result:=TypeSQL(Driver.GetDoubleTypeSQL);
  else
    // No type information: generic float
    Result:=KeyWord(kwFloat);
  end;
end;


function TOPDDLBuilder.GetBooleanField(aField: TOPFieldMap;const aTable: UTF8string): UTF8string;

begin
  // The type of the driver, unless a descendant chose another keyword
  if GetBooleanKeyword=Driver.GetBooleanKeyword then
    Result:=TypeSQL(Driver.GetBooleanTypeSQL)
  else
    Result:='';
  if Result<>'' then
    Exit;
  if GetBooleanKeyword=kwSmallInt then
    Result:=SmallIntTypeSQL
  else
    Result:=KeyWord(GetBooleanKeyword);
end;

function TOPDDLBuilder.GetClassField(aField: TOPFieldMap; const aTable: UTF8string): UTF8string;


Var
  CT : TClass;
  MP : TOPFieldMapList;
  PD : TPersisterDef;
  aMap : TOPFieldMap;

begin
  CT:=GetTypeData(AField.PropertyTypeInfo)^.ClassType;
  if CT.InheritsFrom(TStrings) then
    Result:=MemoField
  else if CT.InheritsFrom(TStream) then
    Result:=BlobField
  else
    begin
    PD:=Registry.FindPersister(CT);
    if (PD=Nil) then
      RaiseError('GetClassField', SErrNoFieldsForClassRefPersister, [aField.PropertyName,CT.ClassName,aTable]);
    aMap:=PD.FieldMap.FindByPropertyName(aField.ReferencedPropertyName);
    if AMap=Nil then
      RaiseError('GetClassField', SErrNoFieldsForClassRefField, [aField.PropertyName,CT.ClassName,aTable,aField.ReferencedPropertyName]);
    Result:=GetColumnTypeSQL(PD.TableName,aMap);
    end;
end;

function TOPDDLBuilder.GetConstraintName(const aTableName, aObjectName: String; aType: TSQLConstraintType): UTF8String;
var
  N, lTable, lObject: UTF8String;
begin
  // Constraint names use table names without their schema
  lTable:=Copy(aTableName,LastDelimiter('.',aTableName)+1,Length(aTableName));
  lObject:=Copy(aObjectName,LastDelimiter('.',aObjectName)+1,Length(aObjectName));
  case aType of
    ctPrimaryKey : N:=lTable+PKSuffix;
    ctForeignKey : N:=FKPrefix+lTable+'_'+lObject;
    ctUnique     : N:=UQPrefix+lTable+'_'+lObject;
  else
    RaiseError('GetConstraintName', SErrUnsupportedConstraintType, [Ord(aType)]);
  end;
  // Generated names are shortened to what the database accepts
  Result:=MaybeQuoteIdentifier(OPFShortenIdentifier(N, Driver.MaxIdentifierLength));
end;

function TOPDDLBuilder.CheckedName(const aName: UTF8String): UTF8String;
begin
  if (Driver.MaxIdentifierLength>0) and (Length(aName)>Driver.MaxIdentifierLength) then
    RaiseError('CheckedName', SErrIdentifierTooLong, [aName, Driver.MaxIdentifierLength, SQLDialect.ToString]);
  Result:=MaybeQuoteIdentifier(aName);
end;

function TOPDDLBuilder.BlobField: String;

begin
  Result:=TypeSQL(Driver.GetBlobTypeSQL);
  if Result='' then
    Result:=Keyword(GetBlobKeyword);
end;


function TOPDDLBuilder.TypeSQL(const aType: UTF8String): UTF8String;

begin
  Result:=aType;
  if (sboKeywordsLowerCase in Options) then
    Result:=LowerCase(Result);
end;


function TOPDDLBuilder.MemoField: String;

begin
  Result:=TypeSQL(Driver.GetMemoTypeSQL);
  if Result<>'' then
    Exit;
  Result:=Keyword(GetMemoKeyword);
  Result:=Result+GetMemoSuffix;
end;


function TOPDDLBuilder.GetPropertyDefSQL(const aTable: UTF8string; aField: TOPFieldMap): UTF8String;

begin
  Result:=GetColumnTypeSQL(aTable,aField);
  if (foRequired in aField.Options) then
    Result:=Result+' '+keyword(kwNot)+' '+keyword(kwNull);
  if (foUnique in aField.Options) then
    Result:=Result+' '+keyword(kwUnique);
  Result:=Result+GetDefaultClauseSQL(aField);
end;

function TOPDDLBuilder.GetColumnTypeSQL(const aTable: UTF8string; aField: TOPFieldMap): UTF8String;

begin
  SetLength(Result,0);
  Case aField.PropertyKind of
    tkInteger : Result:=GetIntegerField(aField,aTable);
    tkInt64,
    tkQWord : Result:=TypeSQL(Driver.GetBigIntTypeSQL);
    tkBool : Result:=GetBooleanField(aField,aTable);
    tkSString,
    tkChar,
    tkLString,
    tkAString,
    tkUChar,
    tkUString,
    tkWChar,
    tkWString: Result:=GetStringField(aField,aTable);
    tkFloat : Result:=GetFloatField(aField,aTable);
    tkSet:
      if foAsString in aField.Options then
        Result:=GetStringField(aField,aTable)
      else
        Result:=IntTypeSQL;
    tkEnumeration:
      if foAsString in aField.Options then
        Result:=GetStringField(aField,aTable)
      else
        Result:=SmallIntTypeSQL;
    tkVariant:
      Result:=MemoField;
    tkClass : Result:=GetClassField(aField,aTable);
  else
    RaiseError('GetPropertyDefSQL', SErrUnsupportedPropertyType, [GetEnumName(TypeInfo(TTypeKind),Ord(aField.PropertyKind))]);
  end;
end;

function TOPDDLBuilder.GetAutoIncTypeSQL(aField: TOPFieldMap): UTF8String;

begin
  Result:=TypeSQL(Driver.GetAutoIncTypeSQL(OPFIsWideOrdinal(aField)));
end;

function TOPDDLBuilder.EngineIdentifier(const aName: String; aForce: Boolean): String;

begin
  Result:=MaybeQuoteIdentifier(aName,itField,aForce);
end;

function TOPDDLBuilder.CreateSQLEngine(aCreateOptions: TSQLCreateOptions): TFPDDSQLEngine;

begin
  Result:=CreateSQLEngine(aCreateOptions, SQLDialect);
end;

function TOPDDLBuilder.CreateSQLEngine(aCreateOptions: TSQLCreateOptions; aDialect: TSQLDialect): TFPDDSQLEngine;

var
  Settings: TOPSQLEngineSettings;

begin
  Result:=CreateDatadictSQLEngine(aDialect);
  Settings:=DatadictEngineSettings(Result);
  if Assigned(Settings) then
  begin
    Settings.Formatter:=@EngineIdentifier;
    Settings.ForceQuotes:=coForceQuotes in aCreateOptions;
    Settings.IfNotExists:=coIfNotExists in aCreateOptions;
    Settings.LowerCaseKeywords:=sboKeywordsLowerCase in Options;
  end;
end;

function TOPDDLBuilder.NewDictionary: TFPDataDictionary;

begin
  Result:=TFPDataDictionary.Create;
  Result.SourceDialect:=DatadictDialectName(SQLDialect);
end;

function TOPDDLBuilder.TableCreateSQL(aEngine: TFPDDSQLEngine; aTable: TDDTableDef): UTF8String;

var
  Keys: TFPDDFieldList;

begin
  Keys:=TFPDDFieldList.Create(False);
  try
    if Assigned(aTable.PrimaryIndexDef) then
      aTable.Fields.FillFieldList(aTable.PrimaryIndexDef.Fields,Keys);
    aEngine.TableDef:=aTable;
    Result:=aEngine.CreateCreateSQL(Keys);
  finally
    Keys.Free;
  end;
end;

function TOPDDLBuilder.ColumnDef(aDD: TFPDataDictionary; aEngine: TFPDDSQLEngine; const aTable, aColumn: UTF8String;
  aField: TOPFieldMap): TDDFieldDef;

var
  T: TDDTableDef;

begin
  if Assigned(aField) then
  begin
    T:=FieldMapToDatadict(aDD, Self, aEngine, aTable, [aField], '');
    Result:=T.Fields[0];
    Result.FieldName:=PhysicalIdentifier(aColumn);
    // Key columns are NOT NULL
    Result.Required:=([foRequired, foInKey, foAutoInc]*aField.Options)<>[];
  end
  else
  begin
    T:=aDD.Tables.AddTable(PhysicalIdentifier(aTable,itTable));
    Result:=T.Fields.AddField(PhysicalIdentifier(aColumn));
  end;
end;

function TOPDDLBuilder.GetDefaultClauseSQL(aField: TOPFieldMap): UTF8String;
begin
  Result:='';
  if not VarIsNull(aField.DefaultValue) and not VarIsEmpty(aField.DefaultValue) then
  begin
    Result:=' '+keyword(kwDefault)+' ';
    // Date fields stored natively get a date literal, also for a float default
    if (aField.PropertyKind=tkFloat) and OPFIsNativeDateTime(aField)
       and ((VarType(aField.DefaultValue) and varTypeMask) in [varDate, varSingle, varDouble, varCurrency]) then
      Result:=Result+Driver.GetDateTimeLiteral(OPFFloatKind(aField), VarToDateTime(aField.DefaultValue))
    else
    case VarType(aField.DefaultValue) and varTypeMask of
      varString, varOleStr, varUString:
        Result:=Result+Driver.QuoteStringLiteral(VarToStr(aField.DefaultValue));
      varDate:
        Result:=Result+Driver.GetDateTimeLiteral(fkDateTime, VarToDateTime(aField.DefaultValue));
      varBoolean:
        if GetBooleanKeyword = kwBoolean then
        begin
          if aField.DefaultValue then Result:=Result+KeyWord(kwTrue)
          else Result:=Result+KeyWord(kwFalse);
        end
        else
        begin
          if aField.DefaultValue then Result:=Result+'1'
          else Result:=Result+'0';
        end;
      varSingle, varDouble, varCurrency:
        Result:=Result+FloatToStr(Double(aField.DefaultValue), SQLFormatSettings);
    else
      Result:=Result+VarToStr(aField.DefaultValue);
    end;
  end;
end;

function TOPDDLBuilder.GetCreateSQL(const aTable: UTF8string; aMap: TOPFieldMapArray; aCreateOptions: TSQLCreateOptions
  ): UTF8string;
begin
  Result:=GetCreateSQL(aTable, aMap, '', aCreateOptions);
end;

function TOPDDLBuilder.GetCreateSQL(const aTable: UTF8string; aMap: TOPFieldMapArray;
  const aPKConstraintName: UTF8String; aCreateOptions: TSQLCreateOptions): UTF8string;

Var
  F : TOPFieldMap;
  KeyCount : Integer;
  HasAutoIncKey : Boolean;
  DD : TFPDataDictionary;
  Engine : TFPDDSQLEngine;

begin
  if aTable='' then
    RaiseError('GetCreateSQL', SErrEmptyTableName);
  if Length(aMap)=0 then
    RaiseError('GetCreateSQL', SErrDDLEmptyFieldMap);
  if (coIfNotExists in aCreateOptions) and not SupportsIfNotExists then
    RaiseError('GetCreateSQL', SErrIfNotExistsNotSupported, [SQLDialect.ToString]);
  // An auto-increment key cannot be combined with other key fields
  KeyCount:=0;
  HasAutoIncKey:=False;
  for F in aMap do
    if foInKey in F.Options then
      begin
      Inc(KeyCount);
      if foAutoInc in F.Options then
        HasAutoIncKey:=True;
      end;
  if HasAutoIncKey and (KeyCount>1) then
    RaiseError('GetCreateSQL', SErrAutoIncCompositeKey, [aTable]);
  if HasAutoIncKey and (SQLDialect in [dFirebird]) then
    RaiseError('GetCreateSQL', SErrAutoIncNeedsFirebird3, [MaybeQuoteIdentifier(aTable,itTable)]);
  DD:=NewDictionary;
  Engine:=CreateSQLEngine(aCreateOptions);
  try
    DatadictEngineSettings(Engine).InlineUniques:=True;
    Result:=TableCreateSQL(Engine,FieldMapToDatadict(DD,Self,Engine,aTable,aMap,aPKConstraintName));
  finally
    Engine.Free;
    DD.Free;
  end;
end;

procedure TOPDDLBuilder.ExecDDL(aConnection: TSQLConnection; const aSQL: UTF8String);
begin
  RunDDL(aConnection, [aSQL], Nil, False);
end;

procedure TOPDDLBuilder.ExecDDLList(aConnection: TSQLConnection;
  const aStatements: TUTF8StringArray; aInTransaction: TOPDDLTransactionEvent);
var
  I: Integer;
begin
  if Driver.SupportsTransactionalDDL then
    RunDDL(aConnection, aStatements, aInTransaction, True)
  else
  begin
    for I:=0 to High(aStatements) do
      RunDDL(aConnection, [aStatements[I]], Nil, False);
    if Assigned(aInTransaction) then
      RunDDL(aConnection, [], aInTransaction, False);
  end;
end;

{ Run aStatements and aInTransaction in one transaction of our own, swapped
  onto the connection and always given back. aNumbered: name the failing
  statement in the error. }

procedure TOPDDLBuilder.RunDDL(aConnection: TSQLConnection; const aStatements: array of UTF8String;
  aInTransaction: TOPDDLTransactionEvent; aNumbered: Boolean);
var
  Query: TSQLQuery;
  Trans: TOPFTransaction;
  SavedTrans: TSQLTransaction;
  Msg: String;
  I, Current: Integer;
begin
  if aConnection = nil then
    RaiseError('ExecDDL', 'Connection is nil');
  if not aConnection.Connected then
    aConnection.Open;
  SavedTrans:=aConnection.Transaction;
  // sqldb cannot replace an active transaction of the connection. Then ours
  // runs beside it, where the database allows several transactions per
  // connection; elsewhere (SQLite, MySQL, ...) a new transaction would fail or
  // commit the caller's work.
  if Assigned(SavedTrans) and SavedTrans.Active
     and not (FSQLDialect in [dPostGres, dFirebird, dFirebird3]) then
    RaiseError('ExecDDL', 'The transaction of connection %s is active: %s cannot run DDL beside it. Commit or roll it back first.',
      [aConnection.Name, SQLDialect.ToString]);
  Trans:=TOPFTransaction.Create(nil);
  try
    Trans.Database:=aConnection;
    if not (Assigned(SavedTrans) and SavedTrans.Active) then
      aConnection.Transaction:=Trans;
    Current:=-1;
    try
      try
        Trans.StartTransaction;
        Query:=TSQLQuery.Create(nil);
        try
          Query.Database:=aConnection;
          Query.Transaction:=Trans;
          for I:=0 to High(aStatements) do
          begin
            Current:=I;
            Query.SQL.Text:=aStatements[I];
            Query.ExecSQL;
          end;
          Current:=-1;
        finally
          Query.Free;
        end;
        if Assigned(aInTransaction) then
          aInTransaction(aConnection, Trans);
        // Firebird reports many DDL errors only here
        Trans.Commit;
      except
        on E: Exception do
        begin
          Msg:=E.Message;
          if aNumbered and (Current>=0) then
            Msg:=Format(SErrDDLStatementFailed, [Current+1, Length(aStatements), aStatements[Current], Msg]);
          if Trans.Active then
            try
              Trans.Rollback;
            except
              // Keep the DDL error, report the rollback failure with it
              on RE: Exception do
              begin
                TOPLogger(GetLogger).LogWarning(Self, 'ExecDDL: '+SErrRollbackFailed, [RE.Message]);
                Msg:=Msg+LineEnding+Format(SErrRollbackFailed, [RE.Message]);
              end;
            end;
          // A failed rollback leaves it active: it could not be detached or freed
          if Trans.Active then
            Trans.ForceInactive;
          if E is EDatabaseError then
            RaiseError('ExecDDL', Msg)
          else
            raise;
        end;
      end;
    finally
      // Always give the connection its own transaction back
      if aConnection.Transaction=Trans then
        aConnection.Transaction:=SavedTrans;
    end;
  finally
    Trans.Free;
  end;
end;

procedure TOPDDLBuilder.CreateTable(aConnection: TSQLConnection; const aTable: UTF8String;
  aMap: TOPFieldMapArray; aCreateOptions: TSQLCreateOptions);
begin
  ExecDDL(aConnection, GetCreateSQL(aTable, aMap, aCreateOptions));
end;

function TOPDDLBuilder.GetAddForeignKeySQL(const aChildTable, aFKFieldName,
  aParentTable, aPKFieldName: UTF8String; aDBCascade: Boolean;
  const aConstraintName: UTF8String; aCreateOptions: TSQLCreateOptions): UTF8String;
var
  CN: UTF8String;
  DD: TFPDataDictionary;
  Engine: TFPDDSQLEngine;
  Key: TDDForeignKeyDef;
begin
  if aConstraintName<>'' then
    CN:=CheckedName(aConstraintName)
  else
    CN:=GetConstraintName(aChildTable, aParentTable, ctForeignKey);
  DD:=NewDictionary;
  // SQLite: the statement of the generic engine
  if FSQLDialect=dSQLite then
    Engine:=CreateSQLEngine(aCreateOptions-[coIfNotExists], dVanilla)
  else
    Engine:=CreateSQLEngine(aCreateOptions-[coIfNotExists]);
  try
    Engine.TableDef:=DD.Tables.AddTable(PhysicalIdentifier(aChildTable, itTable));
    Key:=Engine.TableDef.ForeignKeys.AddForeignKey(StoredName(CN));
    Key.KeyFields:=PhysicalIdentifier(aFKFieldName);
    Key.ReferencesTable:=PhysicalIdentifier(aParentTable, itTable);
    Key.ReferencedFields:=PhysicalIdentifier(aPKFieldName);
    if aDBCascade then
      Key.OnDelete:=faCascade;
    Result:=Engine.CreateForeignKeySQL(Key);
  finally
    Engine.Free;
    DD.Free;
  end;
  // PostgreSQL has no ADD CONSTRAINT IF NOT EXISTS: check the catalog first
  if (coIfNotExists in aCreateOptions) and (FSQLDialect=dPostGres) then
    Result:=PGIfNoConstraint(MaybeQuoteIdentifier(aChildTable, itTable, coForceQuotes in aCreateOptions), CN, Result);
end;

{ Wrap aStatement so it only runs when table aTable (as written in SQL) has no
  constraint aConstraint (as written in SQL). PostgreSQL only.
  No colon in the statement: sqldb would take it for a parameter. }

function TOPDDLBuilder.PGIfNoConstraint(const aTable, aConstraint, aStatement: UTF8String): UTF8String;
var
  CName: UTF8String;
begin
  // The catalog stores unquoted names in lower case, quoted ones as written
  if (Length(aConstraint)>1) and (aConstraint[1]='"') then
    CName:=StringReplace(Copy(aConstraint, 2, Length(aConstraint)-2), '""', '"', [rfReplaceAll])
  else
    CName:=LowerCase(aConstraint);
  Result:='DO $opf$BEGIN IF NOT EXISTS (SELECT 1 FROM pg_constraint WHERE conname = '+
    Driver.QuoteStringLiteral(CName)+' AND conrelid = to_regclass('+Driver.QuoteStringLiteral(aTable)+')) THEN '+
    aStatement+'; END IF; END$opf$';
end;

function TOPDDLBuilder.GetForeignKeySQL(aRelation: TOPRelationDef; aRegistry: TOPRegistry;
  aCreateOptions: TSQLCreateOptions): UTF8String;
var
  ChildDef, ParentDef: TPersisterDef;
  PKField: TOPFieldMap;
begin
  ChildDef:=aRegistry.FindPersister(aRelation.ChildClass);
  if ChildDef=nil then
    RaiseError('CreateForeignKey', SErrFKChildNotRegistered, [aRelation.ChildClass.ClassName]);
  ParentDef:=aRegistry.FindPersister(aRelation.ParentClass);
  if ParentDef=nil then
    RaiseError('CreateForeignKey', SErrFKParentNotRegistered, [aRelation.ParentClass.ClassName]);
  PKField:=ParentDef.FieldMap.FindPrimaryKeyField;
  if PKField=nil then
    RaiseError('CreateForeignKey', SErrFKParentNoPrimaryKey, [aRelation.ParentClass.ClassName]);
  Result:=GetAddForeignKeySQL(
    ChildDef.TableName,
    aRelation.ForeignKeyFieldName,
    ParentDef.TableName,
    PKField.FieldName,
    aRelation.DBCascade,
    aRelation.ConstraintName,
    aCreateOptions);
end;

procedure TOPDDLBuilder.CreateForeignKey(aConnection: TSQLConnection;
  aRelation: TOPRelationDef; aRegistry: TOPRegistry; aCreateOptions: TSQLCreateOptions);
begin
  ExecDDL(aConnection, GetForeignKeySQL(aRelation, aRegistry, aCreateOptions));
end;

function TOPDDLBuilder.GetCreateJunctionTableSQL(aDef: TOPManyToManyDef;
  aRegistry: TOPRegistry; aCreateOptions: TSQLCreateOptions): UTF8String;
var
  DD: TFPDataDictionary;
  Engine: TFPDDSQLEngine;
  Table: TDDTableDef;
begin
  DD:=NewDictionary;
  Engine:=CreateSQLEngine(aCreateOptions);
  try
    Table:=JunctionToDatadict(DD, Self, Engine, aRegistry, aDef);
    if (coIfNotExists in aCreateOptions) and not SupportsIfNotExists then
      RaiseError('GetCreateJunctionTableSQL', SErrIfNotExistsNotSupported, [SQLDialect.ToString]);
    DatadictEngineSettings(Engine).InlineUniques:=True;
    DatadictEngineSettings(Engine).InlineForeignKeys:=True;
    Result:=TableCreateSQL(Engine, Table);
  finally
    Engine.Free;
    DD.Free;
  end;
end;

procedure TOPDDLBuilder.CreateJunctionTable(aConnection: TSQLConnection;
  aDef: TOPManyToManyDef; aRegistry: TOPRegistry; aCreateOptions: TSQLCreateOptions);
begin
  ExecDDL(aConnection, GetCreateJunctionTableSQL(aDef, aRegistry, aCreateOptions));
end;

function TOPDDLBuilder.GetCreateIndexSQL(const aTable: UTF8String; aIndex: TOPIndexDef; aCreateOptions: TSQLCreateOptions): UTF8String;
var
  Fields, FN: UTF8String;
  Parts: specialize TArray<String>;
  I: Integer;
  DD: TFPDataDictionary;
  Engine: TFPDDSQLEngine;
  Index: TDDIndexDef;
begin
  Parts:=String(aIndex.FieldNames).Split([',']);
  Fields:='';
  for I:=0 to High(Parts) do
  begin
    FN:=Trim(Parts[I]);
    if FN='' then Continue;
    if Fields<>'' then
      Fields:=Fields+';';
    Fields:=Fields+PhysicalIdentifier(FN);
  end;
  DD:=NewDictionary;
  Engine:=CreateSQLEngine(aCreateOptions);
  try
    Engine.TableDef:=DD.Tables.AddTable(PhysicalIdentifier(aTable, itTable));
    Index:=Engine.TableDef.Indexes.AddIndex(StoredName(CheckedName(aIndex.IndexName)));
    Index.Fields:=Fields;
    Result:=Engine.CreateIndexSQL(Index);
  finally
    Engine.Free;
    DD.Free;
  end;
end;

procedure TOPDDLBuilder.CreateIndexes(aConnection: TSQLConnection; const aTable: UTF8String;
  aIndexes: TOPIndexDefArray; aCreateOptions: TSQLCreateOptions);
var
  I: Integer;
begin
  for I:=0 to High(aIndexes) do
    ExecDDL(aConnection, GetCreateIndexSQL(aTable, aIndexes[I], aCreateOptions));
end;

function TOPDDLBuilder.GetCreationOrder(aRegistry: TOPRegistry;
  aRelationRegistry: TOPRelationRegistry): TClassArray;
begin
  Result:=GetCreationOrder(aRegistry, aRelationRegistry, False);
end;

function TOPDDLBuilder.GetCreationOrder(aRegistry: TOPRegistry;
  aRelationRegistry: TOPRelationRegistry; aAllowCycles: Boolean): TClassArray;
var
  I, J, Cnt, QHead, QTail: Integer;
  Done: Array of Boolean;
  InDegree: Array of Integer;
  AdjList: Array of Array of Integer;
  Queue: Array of Integer;
  Rel: TOPRelationDef;
  ParentIdx, ChildIdx: Integer;

  function IndexOfClass(aClass: TClass): Integer;
  var K: Integer;
  begin
    for K:=0 to aRegistry.PersisterCount-1 do
      if aRegistry.Persisters[K].InstanceClass=aClass then
        Exit(K);
    Result:=-1;
  end;

begin
  Cnt:=aRegistry.PersisterCount;
  SetLength(Result, Cnt);
  if Cnt=0 then Exit;

  SetLength(InDegree, Cnt);
  SetLength(AdjList, Cnt);
  SetLength(Queue, Cnt);
  SetLength(Done, Cnt);
  for I:=0 to Cnt-1 do
  begin
    InDegree[I]:=0;
    Done[I]:=False;
    SetLength(AdjList[I], 0);
  end;

  // Build adjacency list from relations (skip self-referencing)
  for I:=0 to aRelationRegistry.RelationCount-1 do
  begin
    Rel:=aRelationRegistry.Relations[I];
    if Rel.ParentClass=Rel.ChildClass then Continue;
    ParentIdx:=IndexOfClass(Rel.ParentClass);
    ChildIdx:=IndexOfClass(Rel.ChildClass);
    if (ParentIdx<0) or (ChildIdx<0) then Continue;
    // Add edge: parent → child (child depends on parent)
    J:=Length(AdjList[ParentIdx]);
    SetLength(AdjList[ParentIdx], J+1);
    AdjList[ParentIdx][J]:=ChildIdx;
    InDegree[ChildIdx]:=InDegree[ChildIdx]+1;
  end;

  // Seed queue with zero in-degree classes (in registration order)
  QHead:=0;
  QTail:=0;
  for I:=0 to Cnt-1 do
    if InDegree[I]=0 then
    begin
      Queue[QTail]:=I;
      Inc(QTail);
    end;

  // Process queue (Kahn's algorithm)
  J:=0;
  while QHead<QTail do
  begin
    I:=Queue[QHead];
    Inc(QHead);
    Result[J]:=aRegistry.Persisters[I].InstanceClass;
    Done[I]:=True;
    Inc(J);
    for ParentIdx:=0 to High(AdjList[I]) do
    begin
      ChildIdx:=AdjList[I][ParentIdx];
      Dec(InDegree[ChildIdx]);
      if InDegree[ChildIdx]=0 then
      begin
        Queue[QTail]:=ChildIdx;
        Inc(QTail);
      end;
    end;
  end;

  if (J<Cnt) and aAllowCycles then
    for I:=0 to Cnt-1 do
      if not Done[I] then
      begin
        Result[J]:=aRegistry.Persisters[I].InstanceClass;
        Inc(J);
      end;
  if J<Cnt then
  begin
    SetLength(Result, 0);
    RaiseError('GetCreationOrder', SErrCircularDependency, []);
  end;

  SetLength(Result, J);
end;

procedure TOPDDLBuilder.CreateSchema(aConnection: TSQLConnection;
  aRegistry: TOPRegistry; aRelationRegistry: TOPRelationRegistry;
  aM2MRegistry: TOPManyToManyRegistry; aCreateOptions: TSQLCreateOptions;
  aSchemaOptions: TSchemaCreateOptions);
begin
  ExecDDLList(aConnection, GetCreateSchemaSQL(aRegistry, aRelationRegistry, aM2MRegistry,
    aCreateOptions, aSchemaOptions));
end;

function TOPDDLBuilder.GetCreateSchemaSQL(aRegistry: TOPRegistry;
  aRelationRegistry: TOPRelationRegistry; aM2MRegistry: TOPManyToManyRegistry;
  aCreateOptions: TSQLCreateOptions; aSchemaOptions: TSchemaCreateOptions): TUTF8StringArray;
var
  DD: TFPDataDictionary;
  Engine: TFPDDSQLEngine;
  Script: TDDScriptBuilder;
  List: TStringList;
  Table: TDDTableDef;
  Relations: TOPRelationRegistry;
  I, J: Integer;
  SQL: UTF8String;
begin
  Result:=Nil;
  // Without foreign keys, the tables are created without the relations
  Relations:=aRelationRegistry;
  if not (scoForeignKeys in aSchemaOptions) then
    Relations:=Nil;
  DD:=NewDictionary;
  Engine:=CreateSQLEngine(aCreateOptions);
  Script:=TDDScriptBuilder.Create(Nil);
  List:=TStringList.Create;
  try
    RegistryToDatadict(DD, aRegistry, Relations, Nil, Self);
    if not (scoIndexes in aSchemaOptions) then
      for I:=0 to DD.Tables.Count-1 do
      begin
        Table:=DD.Tables[I];
        for J:=Table.Indexes.Count-1 downto 0 do
          if not (ixPrimary in Table.Indexes[J].Options) then
            Table.Indexes[J].Free;
      end;
    DatadictEngineSettings(Engine).InlineUniques:=True;
    Script.Dictionary:=DD;
    Script.Engine:=Engine;
    Script.Options:=[soTables, soConstraints, soIndexes, soForeignKeys];
    Script.CreateStatements(List);
    for I:=0 to List.Count-1 do
    begin
      SQL:=List[I];
      // PostgreSQL: ADD CONSTRAINT inside a catalog check
      if (coIfNotExists in aCreateOptions) and (FSQLDialect=dPostGres) and (List.Objects[I] is TDDForeignKeyDef) then
        SQL:=PGIfNoConstraint(Engine.IdentifierString(TDDTableCollection(TDDForeignKeyDef(List.Objects[I]).Collection).TableName),
          Engine.IdentifierString(TDDForeignKeyDef(List.Objects[I]).KeyName), SQL);
      Result:=Concat(Result, [SQL]);
    end;
  finally
    List.Free;
    Script.Free;
    Engine.Free;
    DD.Free;
  end;
  if (scoJunctionTables in aSchemaOptions) and Assigned(aM2MRegistry) then
    for I:=0 to aM2MRegistry.DefCount-1 do
      Result:=Concat(Result, [GetCreateJunctionTableSQL(aM2MRegistry.Defs[I], aRegistry, aCreateOptions)]);
end;

function TOPDDLBuilder.GetAddColumnSQL(const aTable: UTF8String; aField: TOPFieldMap): UTF8String;
var
  DD: TFPDataDictionary;
  Engine: TFPDDSQLEngine;
begin
  DD:=NewDictionary;
  Engine:=CreateSQLEngine;
  try
    Result:=Engine.AddFieldSQL(ColumnDef(DD, Engine, aTable, aField.FieldName, aField));
  finally
    Engine.Free;
    DD.Free;
  end;
end;

function TOPDDLBuilder.GetAddUniqueIndexSQL(const aTable: UTF8String; aField: TOPFieldMap): UTF8String;
var
  DD: TFPDataDictionary;
  Engine: TFPDDSQLEngine;
  Table: TDDTableDef;
  Index: TDDIndexDef;
begin
  Result:='';
  if not (foUnique in aField.Options) then
    Exit;
  DD:=NewDictionary;
  Engine:=CreateSQLEngine;
  try
    Table:=TDDFieldDefs(ColumnDef(DD, Engine, aTable, aField.FieldName, aField).Collection).TableDef;
    Engine.TableDef:=Table;
    if FSQLDialect=dSQLite then
    begin
      Index:=Table.Indexes.AddIndex(Table.UniqueConstraints[0].ConstraintName);
      Index.Fields:=Table.UniqueConstraints[0].Fields;
      Index.Options:=[ixUnique];
      Result:=Engine.CreateIndexSQL(Index);
    end
    else
      Result:=Engine.CreateUniqueConstraintSQL(Table.UniqueConstraints[0]);
  finally
    Engine.Free;
    DD.Free;
  end;
end;

function TOPDDLBuilder.GetDropColumnSQL(const aTable, aColumn: UTF8String): UTF8String;
var
  DD: TFPDataDictionary;
  Engine: TFPDDSQLEngine;
begin
  DD:=NewDictionary;
  Engine:=CreateSQLEngine;
  try
    Result:=Engine.DropFieldSQL(ColumnDef(DD, Engine, aTable, aColumn, Nil));
  finally
    Engine.Free;
    DD.Free;
  end;
  if Result='' then
    RaiseError('GetDropColumnSQL', SErrAlterColumnNotSupported, [FSQLDialect.ToString]);
end;

function TOPDDLBuilder.GetAlterColumnTypeSQL(const aTable, aColumn: UTF8String; aField: TOPFieldMap): UTF8String;
var
  DD: TFPDataDictionary;
  Engine: TFPDDSQLEngine;
begin
  Result:='';
  DD:=NewDictionary;
  Engine:=CreateSQLEngine;
  try
    if Engine.CanAlterFieldType then
      Result:=Engine.AlterFieldTypeSQL(ColumnDef(DD, Engine, aTable, aColumn, aField));
  finally
    Engine.Free;
    DD.Free;
  end;
  if Result='' then
    RaiseError('GetAlterColumnTypeSQL', SErrAlterColumnNotSupported, [FSQLDialect.ToString]);
end;

function TOPDDLBuilder.GetAlterAutoIncTypeSQL(const aTable, aColumn: UTF8String; aField: TOPFieldMap): UTF8String;
var
  Col, ColName: UTF8String;
begin
  Result:='';
  if (FSQLDialect<>dPostGres) or (([foAutoInc, foInKey]*aField.Options)<>[foAutoInc, foInKey])
     or not OPFIsWideOrdinal(aField) then
    Exit;
  // pg_get_serial_sequence parses the table name like SQL does, but takes
  // the column name as stored: lower case unless it was quoted
  Col:=MaybeQuoteIdentifier(aColumn);
  ColName:=PhysicalIdentifier(aColumn);
  if Col=ColName then
    ColName:=LowerCase(ColName);
  // Sequences have a type since PostgreSQL 10; before, they were all 64-bit.
  // No colon in the statement: sqldb would take it for a parameter.
  Result:='DO $opf$DECLARE s text; BEGIN SELECT pg_get_serial_sequence('+
    Driver.QuoteStringLiteral(MaybeQuoteIdentifier(aTable, itTable))+', '+
    Driver.QuoteStringLiteral(ColName)+') INTO s; '+
    'IF s IS NOT NULL AND CAST(current_setting(''server_version_num'') AS integer)>=100000 THEN '+
    'EXECUTE ''ALTER SEQUENCE ''||s||'' AS BIGINT''; END IF; END$opf$';
end;

function TOPDDLBuilder.PhysicalIdentifier(const aName: UTF8String; aType: TIdentifierType): UTF8String;
var
  lDot: Integer;
begin
  if aName='' then
    Exit('');
  lDot:=Pos('.',aName);
  if (aType=itTable) and (lDot>0) then
    Exit(PhysicalIdentifier(Copy(aName,1,lDot-1),itField)+'.'+
         PhysicalIdentifier(Copy(aName,lDot+1,Length(aName)-lDot),itTable));
  Result:=StoredName(MaybeQuoteIdentifier(aName, aType));
end;

function TOPDDLBuilder.StoredName(const aSQLName: UTF8String): UTF8String;
var
  QE: Char;
begin
  Result:=aSQLName;
  if Length(Result)<2 then
    Exit;
  case Result[1] of
    '[': QE:=']';
    '"', '`': QE:=Result[1];
  else
    Exit;
  end;
  if Result[Length(Result)]<>QE then
    Exit;
  Result:=StringReplace(Copy(Result, 2, Length(Result)-2), QE+QE, QE, [rfReplaceAll]);
end;

function TOPDDLBuilder.GetAlterColumnNullableSQL(const aTable, aColumn: UTF8String; aNullable: Boolean;
  aField: TOPFieldMap): UTF8String;
var
  DD: TFPDataDictionary;
  Engine: TFPDDSQLEngine;
  Field: TDDFieldDef;
begin
  // MySQL and SQL Server need the column type to change the null constraint
  if (FSQLDialect in [dMySQL, dSQLServer]) and (aField=Nil) then
    RaiseError('GetAlterColumnNullableSQL', SErrAlterColumnNotSupported, [FSQLDialect.ToString]);
  Result:='';
  DD:=NewDictionary;
  Engine:=CreateSQLEngine;
  try
    if Engine.CanAlterNullability then
    begin
      Field:=ColumnDef(DD, Engine, aTable, aColumn, aField);
      Field.Required:=not aNullable;
      Result:=Engine.AlterFieldNullSQL(Field);
    end;
  finally
    Engine.Free;
    DD.Free;
  end;
  if Result='' then
    RaiseError('GetAlterColumnNullableSQL', SErrAlterColumnNotSupported, [FSQLDialect.ToString]);
end;

function TOPDDLBuilder.GetDropTableSQL(const aTable: UTF8String): UTF8String;
var
  DD: TFPDataDictionary;
  Engine: TFPDDSQLEngine;
begin
  DD:=NewDictionary;
  Engine:=CreateSQLEngine;
  try
    Result:=Engine.DropTableSQL(DD.Tables.AddTable(PhysicalIdentifier(aTable, itTable)));
  finally
    Engine.Free;
    DD.Free;
  end;
end;

function TOPDDLBuilder.GetDropIndexSQL(const aIndexName: UTF8String; const aTable: UTF8String): UTF8String;
var
  DD: TFPDataDictionary;
  Engine: TFPDDSQLEngine;
begin
  // Index names are per table in MySQL and SQL Server
  if (FSQLDialect in [dMySQL, dSQLServer]) and (aTable='') then
    RaiseError('GetDropIndexSQL', SErrDropIndexNeedsTable, [aIndexName, FSQLDialect.ToString]);
  DD:=NewDictionary;
  Engine:=CreateSQLEngine;
  try
    Engine.TableDef:=DD.Tables.AddTable(PhysicalIdentifier(aTable, itTable));
    Result:=Engine.DropIndexSQL(Engine.TableDef.Indexes.AddIndex(PhysicalIdentifier(aIndexName)));
  finally
    Engine.Free;
    DD.Free;
  end;
end;

function TOPDDLBuilder.GetDropForeignKeySQL(const aTable, aConstraintName: UTF8String): UTF8String;
var
  DD: TFPDataDictionary;
  Engine: TFPDDSQLEngine;
begin
  DD:=NewDictionary;
  Engine:=CreateSQLEngine;
  try
    Engine.TableDef:=DD.Tables.AddTable(PhysicalIdentifier(aTable, itTable));
    Result:=Engine.DropForeignKeySQL(Engine.TableDef.ForeignKeys.AddForeignKey(PhysicalIdentifier(aConstraintName)));
  finally
    Engine.Free;
    DD.Free;
  end;
end;

type

  { TOPMigrationGenerator }

  // The migration generator of fcl-opf: no table rebuilds
  TOPMigrationGenerator = class(TDDMigrationGenerator)
  protected
    // False: a change that needs a table rebuild is skipped
    function CanRebuild: Boolean; override;
    // Not recorded for a new SQLite table: its constraints and foreign keys are part of CREATE TABLE
    procedure Skip(aDiff: TDDDifference; aReason: TDDSkipReason; const aMessage: String); override;
  end;

function TOPMigrationGenerator.CanRebuild: Boolean;
begin
  Result:=False;
end;

procedure TOPMigrationGenerator.Skip(aDiff: TDDDifference; aReason: TDDSkipReason; const aMessage: String);
begin
  if (Engine is TFPDDSQLiteSQLEngine) and (aDiff.ObjectType=otTable) and (aDiff.DifferenceType=dtMissing) then
    Exit;
  inherited Skip(aDiff, aReason, aMessage);
end;

function TOPDDLBuilder.GenerateMigrationSQL(const aDiffs: TOPSchemaDiffArray;
  aRegistry: TOPRegistry; aRelationRegistry: TOPRelationRegistry;
  aM2MRegistry: TOPManyToManyRegistry): TUTF8StringArray;

var
  Desired, Current: TFPDataDictionary;
  Engine: TFPDDSQLEngine;
  Gen: TOPMigrationGenerator;
  Diffs: TDDDifferenceList;
  SQL, Added, After, Extra, Messages: TStringList;

  function FindPersisterByTable(const aTableName: UTF8String): TPersisterDef;
  var
    K: Integer;
  begin
    for K:=0 to aRegistry.PersisterCount-1 do
      if SameText(aRegistry.Persisters[K].TableName, aTableName) then
        Exit(aRegistry.Persisters[K]);
    Result:=nil;
  end;

  function NeedPersister(const aTableName: UTF8String): TPersisterDef;
  begin
    Result:=FindPersisterByTable(aTableName);
    if Result=nil then
      RaiseError('GenerateMigrationSQL', SErrMigrationPersisterNotFound, [aTableName]);
  end;

  function NeedField(aPD: TPersisterDef; const aColumn: UTF8String): TOPFieldMap;
  begin
    Result:=aPD.FieldMap.FindByFieldName(aColumn);
    if Result=nil then
      RaiseError('GenerateMigrationSQL', SErrMigrationFieldNotFound, [aColumn, aPD.TableName]);
  end;

  // The table of the model for a table name of the model
  function DesiredTable(const aTableName: UTF8String): TDDTableDef;
  begin
    Result:=Desired.Tables.TableByName(PhysicalIdentifier(aTableName, itTable));
  end;

  function DesiredField(aPD: TPersisterDef; aField: TOPFieldMap): TDDFieldDef;
  begin
    Result:=DesiredTable(aPD.TableName).Fields.FindField(PhysicalIdentifier(aField.FieldName));
  end;

  // The table of the database, created with only a name
  function CurrentTable(const aTableName: UTF8String): TDDTableDef;
  begin
    Result:=Current.Tables.FindTable(PhysicalIdentifier(aTableName, itTable));
    if Result=nil then
      Result:=Current.Tables.AddTable(PhysicalIdentifier(aTableName, itTable));
  end;

  function CurrentField(const aTableName, aColumn: UTF8String): TDDFieldDef;
  var
    T: TDDTableDef;
  begin
    T:=CurrentTable(aTableName);
    Result:=T.Fields.FindField(PhysicalIdentifier(aColumn));
    if Result=nil then
      Result:=T.Fields.AddField(PhysicalIdentifier(aColumn));
  end;

  function TableOf(aItem: TCollectionItem): TDDTableDef;
  begin
    Result:=TDDTableCollection(aItem.Collection).TableDef;
  end;

  procedure AddDiff(aType: TDifferenceType; aObjectType: TObjectType; aSource, aTarget: TPersistent;
    const aChanged: String = '');
  var
    Changed: TStringList;
    SourceTable, TargetTable: TDDTableDef;
  begin
    SourceTable:=nil;
    TargetTable:=nil;
    if aSource is TDDTableDef then
      SourceTable:=TDDTableDef(aSource)
    else if aSource is TCollectionItem then
      SourceTable:=TableOf(TCollectionItem(aSource));
    if aTarget is TDDTableDef then
      TargetTable:=TDDTableDef(aTarget)
    else if aTarget is TCollectionItem then
      TargetTable:=TableOf(TCollectionItem(aTarget));
    Changed:=nil;
    try
      if aChanged<>'' then
      begin
        Changed:=TStringList.Create;
        Changed.Add(aChanged);
      end;
      Diffs.Add(TDDDifference.Create(aType, aObjectType, aSource, aTarget, SourceTable, TargetTable, Changed));
    finally
      Changed.Free;
    end;
  end;

  // Add the unique constraint of new field aField; on SQLite a unique index of that name
  procedure AddUnique(aField: TDDFieldDef);
  var
    T: TDDTableDef;
    U: TDDUniqueConstraintDef;
    Index: TDDIndexDef;
    K: Integer;
  begin
    T:=TableOf(aField);
    for K:=0 to T.UniqueConstraints.Count-1 do
    begin
      U:=T.UniqueConstraints[K];
      if not SameText(U.Fields, aField.FieldName) then
        Continue;
      if FSQLDialect=dSQLite then
      begin
        Index:=T.Indexes.AddIndex(U.ConstraintName);
        Index.Fields:=U.Fields;
        Index.Options:=[ixUnique];
        AddDiff(dtMissing, otIndexDef, Index, nil);
      end
      else
        AddDiff(dtMissing, otUniqueConstraintDef, U, nil);
    end;
  end;

  function FindRelationByFK(const aChildTable, aFKColumn: UTF8String): TOPRelationDef;
  var
    K: Integer;
    ChildPD: TPersisterDef;
  begin
    for K:=0 to aRelationRegistry.RelationCount-1 do
    begin
      ChildPD:=aRegistry.FindPersister(aRelationRegistry.Relations[K].ChildClass);
      if (ChildPD<>nil) and SameText(ChildPD.TableName, aChildTable) and
         SameText(aRelationRegistry.Relations[K].ForeignKeyFieldName, aFKColumn) then
        Exit(aRelationRegistry.Relations[K]);
    end;
    Result:=nil;
  end;

  function FindM2MByJunction(const aJunctionTable: UTF8String): TOPManyToManyDef;
  var
    K: Integer;
  begin
    for K:=0 to aM2MRegistry.DefCount-1 do
      if SameText(aM2MRegistry.Defs[K].JunctionTable, aJunctionTable) then
        Exit(aM2MRegistry.Defs[K]);
    Result:=nil;
  end;

  procedure AddForeignKey(const aItem: TOPSchemaDiffItem);
  var
    RelDef: TOPRelationDef;
    PD, ParentPD: TPersisterDef;
    T: TDDTableDef;
    K: Integer;
  begin
    RelDef:=FindRelationByFK(aItem.TableName, aItem.ColumnName);
    if RelDef=nil then
      RaiseError('GenerateMigrationSQL', SErrMigrationRelationNotFound, [aItem.ColumnName, aItem.TableName]);
    ParentPD:=aRegistry.FindPersister(RelDef.ParentClass);
    if ParentPD=nil then
      RaiseError('GenerateMigrationSQL', SErrFKParentNotRegistered, [RelDef.ParentClass.ClassName]);
    PD:=aRegistry.FindPersister(RelDef.ChildClass);
    if PD=nil then
      RaiseError('GenerateMigrationSQL', SErrFKChildNotRegistered, [RelDef.ChildClass.ClassName]);
    if ParentPD.FieldMap.FindPrimaryKeyField=nil then
      RaiseError('GenerateMigrationSQL', SErrFKParentNoPrimaryKey, [RelDef.ParentClass.ClassName]);
    if Added.IndexOf(UpperCase(PD.TableName))>=0 then
      Exit;
    T:=DesiredTable(PD.TableName);
    for K:=0 to T.ForeignKeys.Count-1 do
      if SameText(T.ForeignKeys[K].KeyFields, PhysicalIdentifier(RelDef.ForeignKeyFieldName)) then
        AddDiff(dtMissing, otForeignKeyDef, T.ForeignKeys[K], nil);
  end;

var
  I, K, P: Integer;
  PD: TPersisterDef;
  FM: TOPFieldMap;
  M2MDef: TOPManyToManyDef;
  Field: TDDFieldDef;
  Key: TDDForeignKeyDef;
begin
  Desired:=NewDictionary;
  Current:=NewDictionary;
  Engine:=CreateSQLEngine;
  Gen:=TOPMigrationGenerator.Create(Engine);
  Diffs:=TDDDifferenceList.Create(True);
  SQL:=TStringList.Create;
  Added:=TStringList.Create;
  After:=TStringList.Create;
  Extra:=TStringList.Create;
  try
    RegistryToDatadict(Desired, aRegistry, aRelationRegistry, aM2MRegistry, Self);
    // New tables: their indexes and foreign keys are part of the table
    for I:=0 to High(aDiffs) do
      if aDiffs[I].Kind in [sdkAddTable, sdkAddJunctionTable] then
        Added.Add(UpperCase(aDiffs[I].TableName));
    for I:=0 to High(aDiffs) do
      case aDiffs[I].Kind of
        sdkAddTable:
          AddDiff(dtMissing, otTable, DesiredTable(NeedPersister(aDiffs[I].TableName).TableName), nil);
        sdkAddJunctionTable:
          begin
          M2MDef:=FindM2MByJunction(aDiffs[I].TableName);
          if M2MDef=nil then
            RaiseError('GenerateMigrationSQL', SErrMigrationM2MNotFound, [aDiffs[I].TableName]);
          // Raises when a class is not registered or has no primary key
          if DesiredTable(M2MDef.JunctionTable).Fields.Count=0 then
            GetCreateJunctionTableSQL(M2MDef, aRegistry);
          AddDiff(dtMissing, otTable, DesiredTable(M2MDef.JunctionTable), nil);
          end;
        sdkDropTable:
          AddDiff(dtSurplus, otTable, nil, CurrentTable(aDiffs[I].TableName));
        sdkAddColumn:
          begin
          PD:=NeedPersister(aDiffs[I].TableName);
          Field:=DesiredField(PD, NeedField(PD, aDiffs[I].ColumnName));
          AddDiff(dtMissing, otField, Field, nil);
          AddUnique(Field);
          end;
        sdkDropColumn:
          AddDiff(dtSurplus, otField, nil, CurrentField(aDiffs[I].TableName, aDiffs[I].ColumnName));
        sdkAlterColumnType:
          begin
          PD:=NeedPersister(aDiffs[I].TableName);
          FM:=NeedField(PD, aDiffs[I].ColumnName);
          Field:=DesiredField(PD, FM);
          AddDiff(dtDifferent, otField, Field, CurrentField(aDiffs[I].TableName, aDiffs[I].ColumnName), 'FieldType');
          // PostgreSQL: the sequence of a widened auto-increment key
          if GetAlterAutoIncTypeSQL(PD.TableName, aDiffs[I].ColumnName, FM)<>'' then
          begin
            After.Add(Engine.AlterFieldTypeSQL(Field));
            Extra.Add(GetAlterAutoIncTypeSQL(PD.TableName, aDiffs[I].ColumnName, FM));
          end;
          end;
        sdkAlterColumnNullable:
          begin
          FM:=Nil;
          PD:=FindPersisterByTable(aDiffs[I].TableName);
          if PD<>nil then
            FM:=PD.FieldMap.FindByFieldName(aDiffs[I].ColumnName);
          if FM<>nil then
            Field:=DesiredField(PD, FM)
          else if FSQLDialect in [dMySQL, dSQLServer] then
            RaiseError('GenerateMigrationSQL', SErrAlterColumnNotSupported, [FSQLDialect.ToString])
          else
            Field:=Desired.Tables.AddTable(PhysicalIdentifier(aDiffs[I].TableName, itTable)).Fields.AddField(
              PhysicalIdentifier(aDiffs[I].ColumnName));
          Field.Required:=aDiffs[I].Detail<>'NULL';
          AddDiff(dtDifferent, otField, Field, CurrentField(aDiffs[I].TableName, aDiffs[I].ColumnName), 'Required');
          end;
        sdkAddIndex:
          begin
          PD:=NeedPersister(aDiffs[I].TableName);
          P:=-1;
          for K:=0 to High(PD.Indexes) do
            if SameText(PD.Indexes[K].IndexName, aDiffs[I].Detail) then
              P:=K;
          if P<0 then
            RaiseError('GenerateMigrationSQL', SErrMigrationIndexNotFound, [aDiffs[I].Detail, aDiffs[I].TableName]);
          if Added.IndexOf(UpperCase(PD.TableName))<0 then
            AddDiff(dtMissing, otIndexDef,
              DesiredTable(PD.TableName).Indexes.IndexByName(StoredName(CheckedName(PD.Indexes[P].IndexName))), nil);
          end;
        sdkDropIndex:
          AddDiff(dtSurplus, otIndexDef, nil,
            CurrentTable(aDiffs[I].TableName).Indexes.AddIndex(PhysicalIdentifier(aDiffs[I].Detail)));
        sdkAddForeignKey:
          AddForeignKey(aDiffs[I]);
        sdkDropForeignKey:
          begin
          Key:=CurrentTable(aDiffs[I].TableName).ForeignKeys.AddForeignKey(PhysicalIdentifier(aDiffs[I].Detail));
          if aDiffs[I].ColumnName<>'' then
            Key.KeyFields:=PhysicalIdentifier(aDiffs[I].ColumnName);
          AddDiff(dtSurplus, otForeignKeyDef, nil, Key);
          end;
      else
        RaiseError('GenerateMigrationSQL', 'Unsupported schema diff kind: %d', [Ord(aDiffs[I].Kind)]);
      end;
    Gen.Options:=[dmoAllowDropColumn, dmoAllowDropTable, dmoAllowNarrowing];
    Gen.SourceDD:=Desired;
    Gen.TargetDD:=Current;
    Gen.Generate(Diffs, SQL);
    if Gen.Skipped.Count>0 then
    begin
      Messages:=TStringList.Create;
      try
        Gen.Skipped.ToStrings(Messages);
        for I:=0 to Messages.Count-1 do
          TOPLogger(GetLogger).LogWarning(Self, 'GenerateMigrationSQL: %s', [Messages[I]]);
      finally
        Messages.Free;
      end;
    end;
    // The extra statements follow the statement they belong to
    for I:=0 to After.Count-1 do
    begin
      P:=SQL.IndexOf(After[I]);
      if P>=0 then
        SQL.Insert(P+1, Extra[I]);
    end;
    SetLength(Result, SQL.Count);
    for I:=0 to SQL.Count-1 do
      Result[I]:=SQL[I];
  finally
    Extra.Free;
    After.Free;
    Added.Free;
    SQL.Free;
    Diffs.Free;
    Gen.Free;
    Engine.Free;
    Current.Free;
    Desired.Free;
  end;
end;

function TOPDDLBuilder.IntrospectSchema(aConnection: TSQLConnection): TOPSchemaInfo;
begin
  Result:=Driver.IntrospectSchema(aConnection);
end;

initialization
  SQLFormatSettings:=DefaultFormatSettings;
  SQLFormatSettings.DecimalSeparator:='.';

end.
