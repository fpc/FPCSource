{
    This file is part of the Free Pascal component library.
    Copyright (c) 2026 by Michael Van Canneyt
    member of the Free Pascal development team

    Schema information and registered model as a data dictionary

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit Opf.DataDict;

{$mode objfpc}{$H+}
{$INTERFACES CORBA}

interface

uses
{$IFDEF FPC_DOTTEDUNITS}
  System.Classes, System.SysUtils, Data.Sqldb, Data.Dict.Base, Data.Dict.Sqldb, Data.Dict.Diff,
{$ELSE}
  Classes, SysUtils, sqldb, fpdatadict, fpddsqldb, fpdddiff,
{$ENDIF}
  Opf.Schema, Opf.Driver, Opf.Fields, Opf.Registry, Opf.Relations, Opf.M2M, Opf.DDL;

Type
  // Writes an identifier the way fcl-opf does; aForce: always quoted
  TOPIdentifierFormatter = function(const aName: String; aForce: Boolean): String of object;

  { TOPSQLEngineSettings }

  // How an SQL engine of CreateDatadictSQLEngine writes statements
  TOPSQLEngineSettings = class
  private
    FDialect: TSQLDialect;
    FForceQuotes: Boolean;
    FFormatter: TOPIdentifierFormatter;
    FIfNotExists: Boolean;
    FInlineForeignKeys: Boolean;
    FInlineUniques: Boolean;
    FLowerCaseKeywords: Boolean;
  public
    // Dialect of the engine
    property Dialect: TSQLDialect read FDialect write FDialect;
    // Identifier formatter; when not set, the engine quotes identifiers itself
    property Formatter: TOPIdentifierFormatter read FFormatter write FFormatter;
    // Passed to Formatter: quote every identifier except the names of keys, indexes and constraints of TableDef
    property ForceQuotes: Boolean read FForceQuotes write FForceQuotes;
    // CREATE TABLE holds the unique constraints of the table, CreateUniqueConstraintSQL is empty
    property InlineUniques: Boolean read FInlineUniques write FInlineUniques;
    // CREATE TABLE holds the foreign keys of the table, CreateForeignKeySQL is empty
    property InlineForeignKeys: Boolean read FInlineForeignKeys write FInlineForeignKeys;
    // CREATE TABLE IF NOT EXISTS; CREATE INDEX IF NOT EXISTS on SQLite and PostgreSQL
    property IfNotExists: Boolean read FIfNotExists write FIfNotExists;
    // Statements in lower case, apart from identifiers and string literals
    property LowerCaseKeywords: Boolean read FLowerCaseKeywords write FLowerCaseKeywords;
  end;

  { TOPSchemaDiffer }

  { Compares a dictionary of the model (source) with one of the database
    (target): tables, the name, type family, length or precision and
    nullability of fields, index names and the fields of foreign keys.
    Unique constraints and other properties are not compared. }
  TOPSchemaDiffer = class(TDDDiffer)
  protected
    // Type and nullability rules of fcl-opf, names of foreign key fields case insensitive
    function ValuesEqual(aSource, aTarget: TObject; const aPropName, aSourceValue, aTargetValue: String): Boolean; override;
  public
    // Creates a differ that ignores the properties fcl-opf does not compare
    constructor Create;
  end;

// Name of the data dictionary SQL dialect of aDialect: ANSI for dVanilla
function DatadictDialectName(aDialect: TSQLDialect): String;
// Dialect for a data dictionary dialect name and server version; dVanilla for an unknown name
function DialectFromDatadictName(const aDialectName, aVersion: String): TSQLDialect;
{ Data dictionary SQL engine for aDialect, with the target version fcl-opf
  writes for (Firebird 2.5 or 3.0, Oracle 12.1). The engine owns its
  settings (DatadictEngineSettings). The caller frees it. Raises EDataDict
  when the engine unit of the dialect is not linked (fpddmssql for
  dSQLServer, on the platforms that have it). }
function CreateDatadictSQLEngine(aDialect: TSQLDialect): TFPDDSQLEngine;
// The settings of an engine of CreateDatadictSQLEngine, Nil for another engine
function DatadictEngineSettings(aEngine: TFPDDSQLEngine): TOPSQLEngineSettings;
// True if the data dictionary can import the schema of a database of aDialect
function DatadictCanImport(aDialect: TSQLDialect): Boolean;
// Data dictionary import engine for aDialect attached to aConnection, which it does not own; Nil if there is none
function CreateDatadictImportEngine(aDialect: TSQLDialect; aConnection: TSQLConnection): TSQLDBDDEngine;
{ Import the tables of the current schema of aConnection into aDD: fields,
  indexes and foreign keys; on SQLite also unique constraints.
  Raises EOPF if aDialect has no import engine. }
procedure ImportDatadictFromConnection(aDD: TFPDataDictionary; aConnection: TSQLConnection; aDialect: TSQLDialect);
{ Schema information of the tables of aDD, as IntrospectSchema reports it.
  Tables whose name starts with _opf_ are left out. Indexes of primary keys
  and constraints and expression indexes are left out; on SQLite the unique
  constraints are reported as sqlite_autoindex_ indexes. A foreign key is
  reported with its first column. }
function DatadictToSchemaInfo(aDD: TFPDataDictionary; aDialect: TSQLDialect): TOPSchemaInfo;
// Add the tables of aSchema to aDD, field types mapped by the SQL engine of aDialect
procedure SchemaInfoToDatadict(aSchema: TOPSchemaInfo; aDD: TFPDataDictionary; aDialect: TSQLDialect);
{ Add a table for the fields aMap to aDD, as aDDL creates it: physical names,
  column types of aDDL, primary key named aPKConstraintName (generated when
  empty), a unique constraint per unique field. A user supplied name that is
  too long for the dialect raises EOPFDDL. }
function FieldMapToDatadict(aDD: TFPDataDictionary; aDDL: TOPDDLBuilder; aEngine: TFPDDSQLEngine;
  const aTableName: String; const aMap: TOPFieldMapArray; const aPKConstraintName: String): TDDTableDef;
{ Add the link table of a many-to-many relation to aDD, with its foreign keys
  when the relation has DBCascade. Raises EOPFDDL if a class is not
  registered or has no primary key. }
function JunctionToDatadict(aDD: TFPDataDictionary; aDDL: TOPDDLBuilder; aEngine: TFPDDSQLEngine;
  aRegistry: TOPRegistry; aDef: TOPManyToManyDef): TDDTableDef;
{ Add the tables of the registered model to aDD in creation order: one table
  per persister and per many-to-many link table, with primary key, unique
  constraints, indexes and the foreign keys of the relations. Names and
  column types are the ones aDDL creates, as the database stores them. A
  link table of a class that is not registered or has no primary key has no
  fields; a foreign key to a class without primary key no referenced field. }
procedure RegistryToDatadict(aDD: TFPDataDictionary; aRegistry: TOPRegistry; aRelationRegistry: TOPRelationRegistry;
  aM2MRegistry: TOPManyToManyRegistry; aDDL: TOPDDLBuilder);
// The schema of aConnection: ImportDatadictFromConnection, converted by DatadictToSchemaInfo
function DatadictIntrospectSchema(aConnection: TSQLConnection; aDialect: TSQLDialect): TOPSchemaInfo;
{ The differences between aDesired (RegistryToDatadict) and aActual, an
  imported database, in the order they can be applied. aActual is changed
  first: internal tables, tables of aIgnoreTables and indexes that back a
  primary key or a constraint are removed, foreign keys found by their field
  and referenced table get the name of the model. Table and column names of
  the result are the ones of the model, names that only the database has are
  the stored ones. Link tables are compared as tables, their columns and
  foreign keys are not. }
function DatadictSchemaDiff(aDesired, aActual: TFPDataDictionary; aRegistry: TOPRegistry;
  aM2MRegistry: TOPManyToManyRegistry; aDDL: TOPDDLBuilder; const aIgnoreTables: array of UTF8String): TOPSchemaDiffArray;

implementation

uses
{$IFDEF FPC_DOTTEDUNITS}
  System.TypInfo, Data.Db, Data.Dict.Sqlite3, Data.Dict.Pq, Data.Dict.Fb, Data.Dict.Oracle, Data.Dict.MysqlBase,
  Data.Dict.Migrate,
  {$IF DEFINED(LINUX) OR DEFINED(FREEBSD) OR DEFINED(NETBSD) OR DEFINED(OPENBSD) OR DEFINED(SOLARIS)
       OR DEFINED(WINDOWS) OR DEFINED(BEOS) OR DEFINED(HAIKU) OR DEFINED(DRAGONFLY)}
  {$DEFINE OPF_DD_MSSQL}
  Data.Dict.Mssql,
  {$ENDIF}
{$ELSE}
  typinfo, db, fpddsqlite3, fpddpq, fpddfb, fpddoracle, fpddmysqlbase, fpddmigrate,
  {$IF DEFINED(LINUX) OR DEFINED(FREEBSD) OR DEFINED(NETBSD) OR DEFINED(OPENBSD) OR DEFINED(SOLARIS)
       OR DEFINED(WINDOWS) OR DEFINED(BEOS) OR DEFINED(HAIKU) OR DEFINED(DRAGONFLY)}
  {$DEFINE OPF_DD_MSSQL}
  fpddmssql,
  {$ENDIF}
{$ENDIF}
  Opf.Types, Opf.Consts, Opf.Sql;

Type

  { IOPSQLEngine }

  // Access to the settings of an fcl-opf SQL engine
  IOPSQLEngine = interface ['{opf.sqlengine}']
    function GetSettings: TOPSQLEngineSettings;
  end;

  { TOPDDSQLEngine }

  // A dialect engine that writes identifiers and constraints as fcl-opf does
  generic TOPDDSQLEngine<T: TFPDDSQLEngine> = class(T, IOPSQLEngine)
  private
    FSettings: TOPSQLEngineSettings;
    FDepth: Integer;
    function AddClauses(const aSQL: String; const aClauses: array of String): String;
    function Done(const aSQL: String): String;
  public
    // Creates the engine and its settings
    constructor Create; override;
    // Frees the settings
    destructor Destroy; override;
    // The settings of the engine
    function GetSettings: TOPSQLEngineSettings;
    // The identifier as Settings.Formatter writes it
    function IdentifierString(const AIdentifier: String): String; override;
    // CREATE TABLE, with IF NOT EXISTS and the inline constraints of the settings
    function CreateCreateSQL(Fields, KeyFields: TFPDDFieldList): String; override; overload;
    // CREATE INDEX, with IF NOT EXISTS where the settings ask for it
    function CreateIndexSQL(Index: TDDIndexDef): String; override;
    // Empty when the unique constraints are part of CREATE TABLE
    function CreateUniqueConstraintSQL(AUnique: TDDUniqueConstraintDef): String; override;
    // Empty when the foreign keys are part of CREATE TABLE
    function CreateForeignKeySQL(ForeignKey: TDDForeignKeyDef): String; override;
    // ALTER TABLE ... ADD a field
    function AddFieldSQL(AField: TDDFieldDef): String; override;
    // ALTER TABLE ... DROP a field
    function DropFieldSQL(AField: TDDFieldDef): String; override;
    // Change the type of a field
    function AlterFieldTypeSQL(AField: TDDFieldDef): String; override;
    // Change the nullability of a field
    function AlterFieldNullSQL(AField: TDDFieldDef): String; override;
    // DROP TABLE
    function DropTableSQL(ATable: TDDTableDef): String; override;
    // DROP INDEX
    function DropIndexSQL(AIndex: TDDIndexDef): String; override;
    // Drop a foreign key constraint
    function DropForeignKeySQL(AForeignKey: TDDForeignKeyDef): String; override;
  end;

  TOPFBSQLEngine = specialize TOPDDSQLEngine<TFPDDFBSQLEngine>;
  TOPPQSQLEngine = specialize TOPDDSQLEngine<TFPDDPQSQLEngine>;
  TOPSQLiteSQLEngine = specialize TOPDDSQLEngine<TFPDDSQLiteSQLEngine>;
  TOPMySQLSQLEngine = specialize TOPDDSQLEngine<TFPDDMySQLSQLEngine>;
  TOPOracleSQLEngine = specialize TOPDDSQLEngine<TFPDDOracleSQLEngine>;
  TOPANSISQLEngine = specialize TOPDDSQLEngine<TFPDDSQLEngine>;
{$IFDEF OPF_DD_MSSQL}
  TOPMSSQLSQLEngine = specialize TOPDDSQLEngine<TFPDDMSSQLEngine>;
{$ENDIF}

  { TOPMySQLDDEngine }

  TOPMySQLDDEngine = Class(TSQLDBMySQLDDEngine)
  Protected
    Function CreateConnection(aConnectString: String): TSQLConnection; override;
  Public
    Class function Description: string; override;
    Class function DBType: String; override;
  end;

  { TOPDDLBuilderAccess }

  TOPDDLBuilderAccess = Class(TOPDDLBuilder);

Resourcestring
  SErrIntrospectNotSupported = 'IntrospectSchema is not supported by %s dialect';
  SErrMySQLEngineNeedsConnection = 'The fcl-opf MySQL engine only works with an attached connection';

Const
  ImportOptions = [ioTables, ioFields, ioIndexes, ioForeignKeys];
  InternalTablePrefix = '_opf_';
  SQLiteAutoIndexPrefix = 'sqlite_autoindex_';

{ TOPDDSQLEngine }

constructor TOPDDSQLEngine.Create;

begin
  inherited Create;
  FSettings:=TOPSQLEngineSettings.Create;
end;


destructor TOPDDSQLEngine.Destroy;

begin
  FreeAndNil(FSettings);
  inherited Destroy;
end;


function TOPDDSQLEngine.GetSettings: TOPSQLEngineSettings;

begin
  Result:=FSettings;
end;


// True if aName is the name of the primary key, an index or a constraint of aTable
function IsConstraintName(aTable: TDDTableDef; const aName: String): Boolean;

var
  I: Integer;

begin
  Result:=False;
  if aTable=nil then
    Exit;
  if SameText(aTable.PrimaryKeyConstraintName, aName) then
    Exit(True);
  for I:=0 to aTable.Indexes.Count-1 do
    if SameText(aTable.Indexes[I].IndexName, aName) then
      Exit(True);
  for I:=0 to aTable.UniqueConstraints.Count-1 do
    if SameText(aTable.UniqueConstraints[I].ConstraintName, aName) then
      Exit(True);
  for I:=0 to aTable.ForeignKeys.Count-1 do
    if SameText(aTable.ForeignKeys[I].KeyName, aName) then
      Exit(True);
end;


const
  IdentifierStart = #1;
  IdentifierEnd = #2;

function TOPDDSQLEngine.IdentifierString(const AIdentifier: String): String;

begin
  if Assigned(FSettings.Formatter) then
    Result:=FSettings.Formatter(AIdentifier, FSettings.ForceQuotes and not IsConstraintName(TableDef, AIdentifier))
  else
    Result:=inherited IdentifierString(AIdentifier);
  if FSettings.LowerCaseKeywords then
    Result:=IdentifierStart+Result+IdentifierEnd;
end;


// aSQL in lower case, apart from string literals and the identifiers between IdentifierStart and IdentifierEnd
function LowerCaseKeywords(const aSQL: String): String;

var
  I: Integer;
  lIdentifier, lString: Boolean;
  C: Char;

begin
  Result:='';
  lIdentifier:=False;
  lString:=False;
  for I:=1 to Length(aSQL) do
  begin
    C:=aSQL[I];
    if lIdentifier then
    begin
      if C=IdentifierEnd then
        lIdentifier:=False
      else
        Result:=Result+C;
    end
    else if C=IdentifierStart then
      lIdentifier:=True
    else
    begin
      if C='''' then
        lString:=not lString;
      if lString or (C='''') then
        Result:=Result+C
      else
        Result:=Result+LowerCase(C);
    end;
  end;
end;


function TOPDDSQLEngine.Done(const aSQL: String): String;

begin
  if (FDepth=0) and FSettings.LowerCaseKeywords then
    Result:=LowerCaseKeywords(aSQL)
  else
    Result:=aSQL;
end;


// The constraint of an ALTER TABLE ... ADD statement, without the ALTER TABLE part
function ConstraintClause(const aAlterSQL: String): String;

var
  lPos: Integer;

begin
  lPos:=Pos(' ADD ', UpperCase(aAlterSQL));
  if lPos=0 then
    Result:=''
  else
    Result:=Trim(Copy(aAlterSQL, lPos+5, Length(aAlterSQL)));
end;


function TOPDDSQLEngine.AddClauses(const aSQL: String; const aClauses: array of String): String;

var
  lClose, lBreak: Integer;
  lText, lClause: String;

begin
  Result:=aSQL;
  lText:='';
  for lClause in aClauses do
    if lClause<>'' then
      lText:=lText+','+LineEnding+StringOfChar(' ', Indent)+lClause;
  if lText='' then
    Exit;
  lClose:=Length(Result);
  while (lClose>0) and (Result[lClose]<>')') do
    Dec(lClose);
  if lClose=0 then
    Exit;
  lBreak:=lClose;
  if Copy(Result, lClose-Length(LineEnding), Length(LineEnding))=LineEnding then
    lBreak:=lClose-Length(LineEnding);
  Insert(lText, Result, lBreak);
end;


function TOPDDSQLEngine.CreateCreateSQL(Fields, KeyFields: TFPDDFieldList): String;

var
  lClauses: array of String;
  lPos, I: Integer;

begin
  Inc(FDepth);
  try
    Result:=inherited CreateCreateSQL(Fields, KeyFields);
  finally
    Dec(FDepth);
  end;
  if FSettings.IfNotExists then
  begin
    lPos:=Pos('TABLE ', Result);
    if lPos>0 then
      Insert('IF NOT EXISTS ', Result, lPos+6);
  end;
  if FSettings.Dialect=dSQLite then
    Exit(Done(Result));
  lClauses:=nil;
  if FSettings.InlineUniques then
    for I:=0 to TableDef.UniqueConstraints.Count-1 do
      lClauses:=Concat(lClauses, [ConstraintClause(inherited CreateUniqueConstraintSQL(TableDef.UniqueConstraints[I]))]);
  if FSettings.InlineForeignKeys then
    for I:=0 to TableDef.ForeignKeys.Count-1 do
      lClauses:=Concat(lClauses, [ConstraintClause(inherited CreateForeignKeySQL(TableDef.ForeignKeys[I]))]);
  Result:=Done(AddClauses(Result, lClauses));
end;


function TOPDDSQLEngine.CreateIndexSQL(Index: TDDIndexDef): String;

var
  lPos: Integer;

begin
  Inc(FDepth);
  try
    Result:=inherited CreateIndexSQL(Index);
  finally
    Dec(FDepth);
  end;
  if FSettings.IfNotExists and (FSettings.Dialect in [dSQLite, dPostGres]) then
  begin
    lPos:=Pos('INDEX ', Result);
    if lPos>0 then
      Insert('IF NOT EXISTS ', Result, lPos+6);
  end;
  Result:=Done(Result);
end;


function TOPDDSQLEngine.CreateUniqueConstraintSQL(AUnique: TDDUniqueConstraintDef): String;

begin
  if FSettings.InlineUniques then
    Exit('');
  Inc(FDepth);
  try
    Result:=inherited CreateUniqueConstraintSQL(AUnique);
  finally
    Dec(FDepth);
  end;
  Result:=Done(Result);
end;


function TOPDDSQLEngine.CreateForeignKeySQL(ForeignKey: TDDForeignKeyDef): String;

begin
  if FSettings.InlineForeignKeys then
    Exit('');
  Inc(FDepth);
  try
    Result:=inherited CreateForeignKeySQL(ForeignKey);
  finally
    Dec(FDepth);
  end;
  Result:=Done(Result);
end;


function TOPDDSQLEngine.AddFieldSQL(AField: TDDFieldDef): String;

begin
  Inc(FDepth);
  try
    Result:=inherited AddFieldSQL(AField);
  finally
    Dec(FDepth);
  end;
  Result:=Done(Result);
end;


function TOPDDSQLEngine.DropFieldSQL(AField: TDDFieldDef): String;

begin
  Inc(FDepth);
  try
    Result:=inherited DropFieldSQL(AField);
  finally
    Dec(FDepth);
  end;
  Result:=Done(Result);
end;


function TOPDDSQLEngine.AlterFieldTypeSQL(AField: TDDFieldDef): String;

begin
  Inc(FDepth);
  try
    Result:=inherited AlterFieldTypeSQL(AField);
  finally
    Dec(FDepth);
  end;
  Result:=Done(Result);
end;


function TOPDDSQLEngine.AlterFieldNullSQL(AField: TDDFieldDef): String;

begin
  Inc(FDepth);
  try
    Result:=inherited AlterFieldNullSQL(AField);
  finally
    Dec(FDepth);
  end;
  Result:=Done(Result);
end;


function TOPDDSQLEngine.DropTableSQL(ATable: TDDTableDef): String;

begin
  Inc(FDepth);
  try
    Result:=inherited DropTableSQL(ATable);
  finally
    Dec(FDepth);
  end;
  Result:=Done(Result);
end;


function TOPDDSQLEngine.DropIndexSQL(AIndex: TDDIndexDef): String;

begin
  Inc(FDepth);
  try
    Result:=inherited DropIndexSQL(AIndex);
  finally
    Dec(FDepth);
  end;
  Result:=Done(Result);
end;


function TOPDDSQLEngine.DropForeignKeySQL(AForeignKey: TDDForeignKeyDef): String;

begin
  Inc(FDepth);
  try
    Result:=inherited DropForeignKeySQL(AForeignKey);
  finally
    Dec(FDepth);
  end;
  Result:=Done(Result);
end;


{ TOPMySQLDDEngine }

function TOPMySQLDDEngine.CreateConnection(aConnectString: String): TSQLConnection;

begin
  Result:=Nil;
  raise EDataDict.Create(SErrMySQLEngineNeedsConnection);
end;


class function TOPMySQLDDEngine.Description: string;

begin
  Result:='MySQL (attached connection)';
end;


class function TOPMySQLDDEngine.DBType: String;

begin
  Result:='MySQL';
end;


{ Dialect mapping }

function DatadictDialectName(aDialect: TSQLDialect): String;

begin
  case aDialect of
    dFirebird,
    dFirebird3 : Result:='Firebird';
    dPostGres  : Result:='PostgreSQL';
    dSQLServer : Result:='MSSQL';
    dMySQL     : Result:='MySQL';
    dOracle    : Result:='Oracle';
    dSQLite    : Result:='SQLite';
  else
    Result:='ANSI';
  end;
end;


function DialectFromDatadictName(const aDialectName, aVersion: String): TSQLDialect;

var
  lDialect: TSQLDialect;

begin
  if SameText(aDialectName, 'Firebird') then
    Exit(DialectFromFirebirdVersion(aVersion));
  for lDialect in TSQLDialect do
    if (lDialect<>dFirebird3) and SameText(DatadictDialectName(lDialect), aDialectName) then
      Exit(lDialect);
  Result:=dVanilla;
end;


function CreateDatadictSQLEngine(aDialect: TSQLDialect): TFPDDSQLEngine;

begin
  case aDialect of
    dFirebird,
    dFirebird3 : Result:=TOPFBSQLEngine.Create;
    dPostGres  : Result:=TOPPQSQLEngine.Create;
    dMySQL     : Result:=TOPMySQLSQLEngine.Create;
    dOracle    : Result:=TOPOracleSQLEngine.Create;
    dSQLite    : Result:=TOPSQLiteSQLEngine.Create;
{$IFDEF OPF_DD_MSSQL}
    dSQLServer : Result:=TOPMSSQLSQLEngine.Create;
{$ELSE}
    dSQLServer : Result:=CreateSQLDialectEngine(DatadictDialectName(aDialect));
{$ENDIF}
  else
    Result:=TOPANSISQLEngine.Create;
  end;
  case aDialect of
    dFirebird  : Result.TargetVersion:='2.5';
    dFirebird3 : Result.TargetVersion:='3.0';
    dOracle    : Result.TargetVersion:='12.1';
  end;
  if Assigned(DatadictEngineSettings(Result)) then
    DatadictEngineSettings(Result).Dialect:=aDialect;
end;


function DatadictEngineSettings(aEngine: TFPDDSQLEngine): TOPSQLEngineSettings;

var
  lEngine: IOPSQLEngine;

begin
  Result:=nil;
  if Assigned(aEngine) and aEngine.GetInterface('{opf.sqlengine}', lEngine) then
    Result:=lEngine.GetSettings;
end;


function DatadictCanImport(aDialect: TSQLDialect): Boolean;

begin
  Result:=aDialect in [dFirebird, dFirebird3, dPostGres, dMySQL, dOracle, dSQLite];
{$IFDEF OPF_DD_MSSQL}
  Result:=Result or (aDialect=dSQLServer);
{$ENDIF}
end;


function CreateDatadictImportEngine(aDialect: TSQLDialect; aConnection: TSQLConnection): TSQLDBDDEngine;

begin
  case aDialect of
    dFirebird,
    dFirebird3 : Result:=TSQLDBFBDDEngine.Create(Nil);
    dPostGres  :
      begin
      Result:=TSQLDBPostGreSQLDDEngine.Create(Nil);
      TSQLDBPostGreSQLDDEngine(Result).DefaultSchemaOnly:=True;
      end;
    dMySQL     :
      begin
      Result:=TOPMySQLDDEngine.Create(Nil);
      TOPMySQLDDEngine(Result).DefaultSchemaOnly:=True;
      end;
    dOracle    : Result:=TSQLDBOracleDDEngine.Create(Nil);
    dSQLite    : Result:=TSQLDBSQLite3DDEngine.Create(Nil);
{$IFDEF OPF_DD_MSSQL}
    dSQLServer : Result:=TSQLDBMSSQLDDEngine.Create(Nil);
{$ENDIF}
  else
    Exit(Nil);
  end;
  Result.AttachConnection(aConnection, Nil);
end;


procedure ImportDatadictFromConnection(aDD: TFPDataDictionary; aConnection: TSQLConnection; aDialect: TSQLDialect);

var
  lEngine: TSQLDBDDEngine;
  lOptions: TDDImportOptions;

begin
  lEngine:=CreateDatadictImportEngine(aDialect, aConnection);
  if lEngine=Nil then
    raise EOPF.CreateFmt(SErrIntrospectNotSupported, [aDialect.ToString]);
  try
    lOptions:=ImportOptions;
    if aDialect=dSQLite then
      Include(lOptions, ioUniques);
    lEngine.ImportDatadict(aDD, lOptions, False);
  finally
    lEngine.Free;
  end;
end;


{ Conversion helpers }

// True if aName starts with the prefix of the internal fcl-opf tables
function IsInternalTableName(const aName: String): Boolean;

begin
  Result:=SameText(Copy(aName, 1, Length(InternalTablePrefix)), InternalTablePrefix);
end;


// The non-empty semicolon-separated names of aList
function SplitNames(const aList: String): TStringArray;

var
  lParts: TStringArray;
  lName: String;
  lCount: Integer;

begin
  Result:=nil;
  lParts:=aList.Split([';']);
  SetLength(Result, Length(lParts));
  lCount:=0;
  for lName in lParts do
    if Trim(lName)<>'' then
    begin
      Result[lCount]:=Trim(lName);
      Inc(lCount);
    end;
  SetLength(Result, lCount);
end;


// The first of the semicolon-separated names of aList
function FirstName(const aList: String): String;

var
  lNames: TStringArray;

begin
  lNames:=SplitNames(aList);
  if Length(lNames)=0 then
    Result:=''
  else
    Result:=lNames[0];
end;


// True if aName is one of the semicolon-separated names of aList
function InNameList(const aName, aList: String): Boolean;

var
  lName: String;

begin
  for lName in SplitNames(aList) do
    if SameText(lName, aName) then
      Exit(True);
  Result:=False;
end;


// The leading number of a type argument: 100 for '100 CHAR', aStar for '*', 0 if there is none
function ArgumentValue(const aArg: String; aStar: Integer): Integer;

var
  lArg: String;
  lLen: Integer;

begin
  lArg:=Trim(aArg);
  if lArg='*' then
    Exit(aStar);
  lLen:=0;
  while (lLen<Length(lArg)) and (lArg[lLen+1] in ['0'..'9']) do
    Inc(lLen);
  Result:=StrToIntDef(Copy(lArg, 1, lLen), 0);
end;


{ The type name of a native declaration without its argument list:
  NUMERIC(18,4) gives NUMERIC with arguments 18 and 4, TIMESTAMP(3) WITH TIME
  ZONE gives TIMESTAMP WITH TIME ZONE. Missing arguments are empty. }

function SplitTypeArguments(const aType: String; out aArg1, aArg2: String): String;

var
  lOpen, lClose, lComma: Integer;
  lArgs: String;

begin
  aArg1:='';
  aArg2:='';
  lOpen:=Pos('(', aType);
  if lOpen=0 then
    Exit(Trim(aType));
  lClose:=Pos(')', aType, lOpen);
  if lClose=0 then
    lClose:=Length(aType)+1;
  lArgs:=Copy(aType, lOpen+1, lClose-lOpen-1);
  lComma:=Pos(',', lArgs);
  if lComma=0 then
    aArg1:=Trim(lArgs)
  else
  begin
    aArg1:=Trim(Copy(lArgs, 1, lComma-1));
    aArg2:=Trim(Copy(lArgs, lComma+1, Length(lArgs)));
  end;
  Result:=Trim(Trim(Copy(aType, 1, lOpen-1))+' '+Trim(Copy(aType, lClose+1, Length(aType))));
end;


// The native type of a field: its DBTypeName, or the type aEngine declares for its portable type
function FieldNativeType(aField: TDDFieldDef; aEngine: TFPDDSQLEngine): String;

begin
  Result:=aField.DBTypeName;
  if (Result='') and Assigned(aEngine) then
    Result:=aEngine.FieldTypeString(aField.FieldType, aField.Size, aField.Precision);
end;


// Column information of a field for aDialect: the length and precision from the arguments of its type
function FieldToColumnInfo(aField: TDDFieldDef; aDialect: TSQLDialect; aEngine: TFPDDSQLEngine): TOPColumnInfo;

var
  lNative, lBase, lArg1, lArg2: String;
  lSize, lPrecision: Integer;

begin
  Result:=Default(TOPColumnInfo);
  Result.ColumnName:=aField.FieldName;
  Result.IsNullable:=not aField.Required;
  Result.DefaultValue:=aField.DBDefault;
  lNative:=FieldNativeType(aField, aEngine);
  if aDialect=dSQLite then
  begin
    Result.DataType:=lNative;
    Exit;
  end;
  lBase:=SplitTypeArguments(lNative, lArg1, lArg2);
  Result.DataType:=lBase;
  case aEngine.NativeTypeToFieldType(lBase, lSize, lPrecision) of
    ftString, ftFixedChar, ftWideString, ftFixedWideChar:
      Result.MaxLength:=ArgumentValue(lArg1, 0);
    ftBCD, ftFMTBcd:
      begin
      Result.NumericPrecision:=ArgumentValue(lArg1, 38);
      Result.NumericScale:=ArgumentValue(lArg2, 0);
      end;
  end;
end;


// SQL text of a referential action, empty for faNone
function ForeignKeyActionText(aAction: TDDForeignKeyAction): String;

begin
  case aAction of
    faNoAction   : Result:='NO ACTION';
    faRestrict   : Result:='RESTRICT';
    faCascade    : Result:='CASCADE';
    faSetNull    : Result:='SET NULL';
    faSetDefault : Result:='SET DEFAULT';
  else
    Result:='';
  end;
end;


// Referential action of an SQL text, faNone for an empty or unknown text
function ForeignKeyActionFromText(const aText: String): TDDForeignKeyAction;

var
  lAction: TDDForeignKeyAction;

begin
  for lAction in TDDForeignKeyAction do
    if (lAction<>faNone) and SameText(ForeignKeyActionText(lAction), Trim(aText)) then
      Exit(lAction);
  Result:=faNone;
end;


// The primary key columns of a table: its primary index, on SQLite else its identity field
function PrimaryKeyColumns(aTable: TDDTableDef; aDialect: TSQLDialect): String;

var
  I: Integer;

begin
  Result:='';
  for I:=0 to aTable.Indexes.Count-1 do
    if ixPrimary in aTable.Indexes[I].Options then
      Exit(aTable.Indexes[I].Fields);
  if aDialect<>dSQLite then
    Exit;
  for I:=0 to aTable.Fields.Count-1 do
    if aTable.Fields[I].IdentityKind<>ikNone then
    begin
      if Result<>'' then
        Result:=Result+';';
      Result:=Result+aTable.Fields[I].FieldName;
    end;
end;


// Add an index to an index information array
procedure AddIndexInfo(var aIndexes: TOPIndexInfoArray; const aName, aFields: String; aUnique: Boolean);

var
  lNames: TStringArray;
  I, lCount: Integer;

begin
  lCount:=Length(aIndexes);
  SetLength(aIndexes, lCount+1);
  aIndexes[lCount].IndexName:=aName;
  aIndexes[lCount].IsUnique:=aUnique;
  lNames:=SplitNames(aFields);
  SetLength(aIndexes[lCount].Columns, Length(lNames));
  for I:=0 to High(lNames) do
    aIndexes[lCount].Columns[I]:=lNames[I];
end;


// Table information of a table for aDialect
function TableToTableInfo(aTable: TDDTableDef; aDialect: TSQLDialect; aEngine: TFPDDSQLEngine): TOPTableInfo;

var
  I, lAutoIndex: Integer;
  lIndex: TDDIndexDef;
  lKey: TDDForeignKeyDef;
  lPK: TStringArray;
  lPKField: TDDFieldDef;

begin
  Result:=Default(TOPTableInfo);
  Result.TableName:=aTable.TableName;
  SetLength(Result.Columns, aTable.Fields.Count);
  for I:=0 to aTable.Fields.Count-1 do
    Result.Columns[I]:=FieldToColumnInfo(aTable.Fields[I], aDialect, aEngine);
  lPK:=SplitNames(PrimaryKeyColumns(aTable, aDialect));
  SetLength(Result.PrimaryKey, Length(lPK));
  for I:=0 to High(lPK) do
    Result.PrimaryKey[I]:=lPK[I];
  for I:=0 to aTable.Indexes.Count-1 do
  begin
    lIndex:=aTable.Indexes[I];
    if (ixPrimary in lIndex.Options) or (ixExpression in lIndex.Options) or (lIndex.ConstraintName<>'') then
      Continue;
    AddIndexInfo(Result.Indexes, lIndex.IndexName, lIndex.Fields, ixUnique in lIndex.Options);
  end;
  if aDialect=dSQLite then
  begin
    // SQLite numbers the indexes of a non-rowid primary key and of the unique constraints
    lAutoIndex:=1;
    if Length(lPK)>1 then
      lAutoIndex:=2
    else if Length(lPK)=1 then
    begin
      lPKField:=aTable.Fields.FindField(lPK[0]);
      if Assigned(lPKField) and not SameText(Trim(lPKField.DBTypeName), 'INTEGER') then
        lAutoIndex:=2;
    end;
    for I:=0 to aTable.UniqueConstraints.Count-1 do
    begin
      AddIndexInfo(Result.Indexes, SQLiteAutoIndexPrefix+aTable.TableName+'_'+IntToStr(lAutoIndex),
        aTable.UniqueConstraints[I].Fields, True);
      Inc(lAutoIndex);
    end;
  end;
  SetLength(Result.ForeignKeys, aTable.ForeignKeys.Count);
  for I:=0 to aTable.ForeignKeys.Count-1 do
  begin
    lKey:=aTable.ForeignKeys[I];
    Result.ForeignKeys[I].ConstraintName:=lKey.KeyName;
    Result.ForeignKeys[I].ColumnName:=FirstName(lKey.KeyFields);
    Result.ForeignKeys[I].ReferencedTable:=lKey.ReferencesTable;
    Result.ForeignKeys[I].ReferencedColumn:=FirstName(lKey.ReferencedFields);
    Result.ForeignKeys[I].OnDelete:=ForeignKeyActionText(lKey.OnDelete);
  end;
end;


function DatadictToSchemaInfo(aDD: TFPDataDictionary; aDialect: TSQLDialect): TOPSchemaInfo;

var
  lEngine: TFPDDSQLEngine;
  I, lCount: Integer;

begin
  lEngine:=CreateDatadictSQLEngine(aDialect);
  try
    Result:=TOPSchemaInfo.Create;
    try
      lCount:=0;
      SetLength(Result.Tables, aDD.Tables.Count);
      for I:=0 to aDD.Tables.Count-1 do
        if not IsInternalTableName(aDD.Tables[I].TableName) then
        begin
          Result.Tables[lCount]:=TableToTableInfo(aDD.Tables[I], aDialect, lEngine);
          Inc(lCount);
        end;
      SetLength(Result.Tables, lCount);
    except
      Result.Free;
      raise;
    end;
  finally
    lEngine.Free;
  end;
end;


// The native declaration of a column: its type with the length or precision when these are separate
function ColumnNativeType(const aColumn: TOPColumnInfo; aEngine: TFPDDSQLEngine): String;

var
  lSize, lPrecision: Integer;

begin
  Result:=aColumn.DataType;
  if Pos('(', Result)>0 then
    Exit;
  case aEngine.NativeTypeToFieldType(Result, lSize, lPrecision) of
    ftString, ftFixedChar, ftWideString, ftFixedWideChar:
      if aColumn.MaxLength>0 then
        Result:=Result+'('+IntToStr(aColumn.MaxLength)+')';
    ftBCD, ftFMTBcd:
      if aColumn.NumericPrecision>0 then
        Result:=Result+'('+IntToStr(aColumn.NumericPrecision)+','+IntToStr(aColumn.NumericScale)+')';
  end;
end;


// aNames joined with semicolons
function JoinNames(const aNames: array of UTF8String): String;

var
  lName: UTF8String;

begin
  Result:='';
  for lName in aNames do
  begin
    if Result<>'' then
      Result:=Result+';';
    Result:=Result+lName;
  end;
end;


// aName, or aName with a number when aIndexes has an index of that name
function UniqueIndexName(aIndexes: TDDIndexDefs; const aName: String): String;

var
  lNumber: Integer;

begin
  Result:=aName;
  lNumber:=1;
  while aIndexes.FindIndex(Result)<>Nil do
  begin
    Inc(lNumber);
    Result:=aName+IntToStr(lNumber);
  end;
end;


// Add aInfo to aDD as a table, field types mapped by aEngine
procedure AddTableInfo(aDD: TFPDataDictionary; const aInfo: TOPTableInfo; aEngine: TFPDDSQLEngine);

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;
  lIndex: TDDIndexDef;
  lKey: TDDForeignKeyDef;
  lName: String;
  I, lSize, lPrecision: Integer;

begin
  lTable:=aDD.Tables.AddTable(aInfo.TableName);
  for I:=0 to High(aInfo.Columns) do
  begin
    lField:=lTable.Fields.AddField(aInfo.Columns[I].ColumnName);
    lField.DBTypeName:=ColumnNativeType(aInfo.Columns[I], aEngine);
    lField.FieldType:=aEngine.NativeTypeToFieldType(lField.DBTypeName, lSize, lPrecision);
    lField.Size:=lSize;
    lField.Precision:=lPrecision;
    lField.Required:=not aInfo.Columns[I].IsNullable;
    lField.DBDefault:=aInfo.Columns[I].DefaultValue;
  end;
  for I:=0 to High(aInfo.Indexes) do
  begin
    lIndex:=lTable.Indexes.AddIndex(UniqueIndexName(lTable.Indexes, aInfo.Indexes[I].IndexName));
    lIndex.Fields:=JoinNames(aInfo.Indexes[I].Columns);
    if aInfo.Indexes[I].IsUnique then
      lIndex.Options:=[ixUnique];
  end;
  if Length(aInfo.PrimaryKey)>0 then
  begin
    lIndex:=lTable.Indexes.AddIndex(UniqueIndexName(lTable.Indexes, lTable.TableName+'_PK'));
    lIndex.Fields:=JoinNames(aInfo.PrimaryKey);
    lIndex.Options:=[ixPrimary, ixUnique];
  end;
  for I:=0 to High(aInfo.ForeignKeys) do
  begin
    lName:=aInfo.ForeignKeys[I].ConstraintName;
    if (lName='') or (lTable.ForeignKeys.FindForeignKey(lName)<>Nil) then
      lName:='FK_'+lTable.TableName+'_'+IntToStr(I+1);
    lKey:=lTable.ForeignKeys.AddForeignKey(lName);
    lKey.KeyFields:=aInfo.ForeignKeys[I].ColumnName;
    lKey.ReferencesTable:=aInfo.ForeignKeys[I].ReferencedTable;
    lKey.ReferencedFields:=aInfo.ForeignKeys[I].ReferencedColumn;
    lKey.OnDelete:=ForeignKeyActionFromText(aInfo.ForeignKeys[I].OnDelete);
  end;
end;


procedure SchemaInfoToDatadict(aSchema: TOPSchemaInfo; aDD: TFPDataDictionary; aDialect: TSQLDialect);

var
  lEngine: TFPDDSQLEngine;
  I: Integer;

begin
  lEngine:=CreateDatadictSQLEngine(aDialect);
  try
    aDD.SourceDialect:=DatadictDialectName(aDialect);
    for I:=0 to High(aSchema.Tables) do
      AddTableInfo(aDD, aSchema.Tables[I], lEngine);
  finally
    lEngine.Free;
  end;
end;


{ Registered model }

// A generated constraint name as aDDL creates it, as stored
function GeneratedName(aDDL: TOPDDLBuilder; const aTable, aObject: String; aType: TSQLConstraintType): String;

begin
  Result:=TOPDDLBuilderAccess(aDDL).StoredName(TOPDDLBuilderAccess(aDDL).GetConstraintName(aTable, aObject, aType));
end;


// A user supplied constraint name as stored; raises if it is too long for the dialect
function UserName(aDDL: TOPDDLBuilder; const aName: String): String;

begin
  Result:=TOPDDLBuilderAccess(aDDL).StoredName(TOPDDLBuilderAccess(aDDL).CheckedName(aName));
end;


// The default value aDDL writes for a field, empty if there is none
function FieldDefault(aDDL: TOPDDLBuilder; aField: TOPFieldMap): String;

var
  lClause: String;

begin
  lClause:=TrimLeft(TOPDDLBuilderAccess(aDDL).GetDefaultClauseSQL(aField));
  if SameText(Copy(lClause, 1, 8), 'DEFAULT ') then
    Result:=Trim(Copy(lClause, 9, Length(lClause)))
  else
    Result:=Trim(lClause);
end;


// Set the native type of a field and the portable type aEngine maps it to
procedure SetFieldType(aField: TDDFieldDef; aEngine: TFPDDSQLEngine; const aNative: String);

var
  lSize, lPrecision: Integer;

begin
  aField.DBTypeName:=aNative;
  aField.FieldType:=aEngine.NativeTypeToFieldType(aNative, lSize, lPrecision);
  aField.Size:=lSize;
  aField.Precision:=lPrecision;
end;


// Add a primary key on aFields named aName
procedure AddPrimaryKey(aTable: TDDTableDef; const aName, aFields: String);

var
  lIndex: TDDIndexDef;

begin
  lIndex:=aTable.Indexes.AddIndex(aName);
  lIndex.Fields:=aFields;
  lIndex.Options:=[ixPrimary, ixUnique];
  lIndex.ConstraintName:=aName;
  aTable.PrimaryKeyConstraintName:=aName;
end;


function FieldMapToDatadict(aDD: TFPDataDictionary; aDDL: TOPDDLBuilder; aEngine: TFPDDSQLEngine;
  const aTableName: String; const aMap: TOPFieldMapArray; const aPKConstraintName: String): TDDTableDef;

var
  lField: TDDFieldDef;
  lUnique: TDDUniqueConstraintDef;
  lMap: TOPFieldMap;
  lKeys, lName: String;
  lAutoInc: Boolean;

begin
  Result:=aDD.Tables.AddTable(aDDL.PhysicalIdentifier(aTableName, itTable));
  lKeys:='';
  for lMap in aMap do
  begin
    lField:=Result.Fields.AddField(aDDL.PhysicalIdentifier(lMap.FieldName));
    lAutoInc:=([foAutoInc, foInKey]*lMap.Options)=[foAutoInc, foInKey];
    if lAutoInc then
    begin
      SetFieldType(lField, aEngine, aDDL.GetAutoIncTypeSQL(lMap));
      // SQLite: the INTEGER primary key is the rowid
      if aDDL.SQLDialect<>dSQLite then
        lField.IdentityKind:=ikByDefault;
    end
    else
    begin
      SetFieldType(lField, aEngine, aDDL.GetColumnTypeSQL(aTableName, lMap));
      lField.DBDefault:=FieldDefault(aDDL, lMap);
    end;
    lField.Required:=(foRequired in lMap.Options)
                     or ((foInKey in lMap.Options) and (aDDL.SQLDialect in [dFirebird, dFirebird3]));
    if foInKey in lMap.Options then
    begin
      if lKeys<>'' then
        lKeys:=lKeys+';';
      lKeys:=lKeys+lField.FieldName;
    end;
    if foUnique in lMap.Options then
    begin
      lUnique:=Result.UniqueConstraints.AddUniqueConstraint(
        GeneratedName(aDDL, aTableName, lMap.FieldName, ctUnique));
      lUnique.Fields:=lField.FieldName;
    end;
  end;
  if lKeys<>'' then
  begin
    if aPKConstraintName<>'' then
      lName:=UserName(aDDL, aPKConstraintName)
    else
      lName:=GeneratedName(aDDL, aTableName, '', ctPrimaryKey);
    AddPrimaryKey(Result, lName, lKeys);
  end;
end;


// Add the table of a persister: fields, primary key, unique constraints and indexes
procedure AddPersisterTable(aDD: TFPDataDictionary; aDef: TPersisterDef; aDDL: TOPDDLBuilder; aEngine: TFPDDSQLEngine);

var
  lTable: TDDTableDef;
  lIndex: TDDIndexDef;
  lFields: String;
  lParts: TStringArray;
  I, J: Integer;

begin
  lTable:=FieldMapToDatadict(aDD, aDDL, aEngine, aDef.TableName, aDef.FieldMap.AsArray, aDef.PKConstraintName);
  for I:=0 to High(aDef.Indexes) do
  begin
    lFields:='';
    lParts:=String(aDef.Indexes[I].FieldNames).Split([',']);
    for J:=0 to High(lParts) do
      if Trim(lParts[J])<>'' then
      begin
        if lFields<>'' then
          lFields:=lFields+';';
        lFields:=lFields+aDDL.PhysicalIdentifier(Trim(lParts[J]));
      end;
    lIndex:=lTable.Indexes.AddIndex(UserName(aDDL, aDef.Indexes[I].IndexName));
    lIndex.Fields:=lFields;
  end;
end;


// Add the foreign key of a relation to the table of its child
procedure AddRelationKey(aDD: TFPDataDictionary; aRegistry: TOPRegistry; aRelation: TOPRelationDef; aDDL: TOPDDLBuilder);

var
  lChild, lParent: TPersisterDef;
  lPKField: TOPFieldMap;
  lTable: TDDTableDef;
  lKey: TDDForeignKeyDef;
  lName: String;

begin
  lChild:=aRegistry.FindPersister(aRelation.ChildClass);
  lParent:=aRegistry.FindPersister(aRelation.ParentClass);
  if (lChild=Nil) or (lParent=Nil) then
    Exit;
  lPKField:=lParent.FieldMap.FindPrimaryKeyField;
  lTable:=aDD.Tables.FindTable(aDDL.PhysicalIdentifier(lChild.TableName, itTable));
  if lTable=Nil then
    Exit;
  if aRelation.ConstraintName<>'' then
    lName:=UserName(aDDL, aRelation.ConstraintName)
  else
    lName:=GeneratedName(aDDL, lChild.TableName, lParent.TableName, ctForeignKey);
  if lTable.ForeignKeys.FindForeignKey(lName)<>Nil then
    Exit;
  lKey:=lTable.ForeignKeys.AddForeignKey(lName);
  lKey.KeyFields:=aDDL.PhysicalIdentifier(aRelation.ForeignKeyFieldName);
  lKey.ReferencesTable:=aDDL.PhysicalIdentifier(lParent.TableName, itTable);
  if Assigned(lPKField) then
    lKey.ReferencedFields:=aDDL.PhysicalIdentifier(lPKField.FieldName);
  if aRelation.DBCascade then
    lKey.OnDelete:=faCascade;
end;


function JunctionToDatadict(aDD: TFPDataDictionary; aDDL: TOPDDLBuilder; aEngine: TFPDDSQLEngine;
  aRegistry: TOPRegistry; aDef: TOPManyToManyDef): TDDTableDef;

var
  lDefA, lDefB: TPersisterDef;
  lPKA, lPKB: TOPFieldMap;
  lTable: TDDTableDef;

  // Add link column aColumn with the type of the key aPKField
  procedure AddColumn(const aColumn: String; aPKField: TOPFieldMap);

  var
    lField: TDDFieldDef;

  begin
    lField:=lTable.Fields.AddField(aDDL.PhysicalIdentifier(aColumn));
    SetFieldType(lField, aEngine, aDDL.GetColumnTypeSQL(aDef.JunctionTable, aPKField));
    lField.Required:=True;
  end;

  // Add the foreign key of link column aColumn, referencing the key aPKField of aParent
  procedure AddKey(const aColumn: String; aParent: TPersisterDef; aPKField: TOPFieldMap);

  var
    lKey: TDDForeignKeyDef;

  begin
    lKey:=lTable.ForeignKeys.AddForeignKey(GeneratedName(aDDL, aDef.JunctionTable, aColumn, ctForeignKey));
    lKey.KeyFields:=aDDL.PhysicalIdentifier(aColumn);
    lKey.ReferencesTable:=aDDL.PhysicalIdentifier(aParent.TableName, itTable);
    lKey.ReferencedFields:=aDDL.PhysicalIdentifier(aPKField.FieldName);
    lKey.OnDelete:=faCascade;
  end;

begin
  lDefA:=aRegistry.FindPersister(aDef.ClassA);
  if lDefA=nil then
    aDDL.RaiseError('JunctionToDatadict', SErrJunctionClassANotRegistered, [aDef.ClassA.ClassName]);
  lDefB:=aRegistry.FindPersister(aDef.ClassB);
  if lDefB=nil then
    aDDL.RaiseError('JunctionToDatadict', SErrJunctionClassBNotRegistered, [aDef.ClassB.ClassName]);
  lPKA:=lDefA.FieldMap.FindPrimaryKeyField;
  if lPKA=nil then
    aDDL.RaiseError('JunctionToDatadict', SErrJunctionClassANoPrimaryKey, [aDef.ClassA.ClassName]);
  lPKB:=lDefB.FieldMap.FindPrimaryKeyField;
  if lPKB=nil then
    aDDL.RaiseError('JunctionToDatadict', SErrJunctionClassBNoPrimaryKey, [aDef.ClassB.ClassName]);
  lTable:=aDD.Tables.AddTable(aDDL.PhysicalIdentifier(aDef.JunctionTable, itTable));
  AddColumn(aDef.ForeignKeyA, lPKA);
  AddColumn(aDef.ForeignKeyB, lPKB);
  AddPrimaryKey(lTable, GeneratedName(aDDL, aDef.JunctionTable, '', ctPrimaryKey),
    lTable.Fields[0].FieldName+';'+lTable.Fields[1].FieldName);
  if aDef.DBCascade then
  begin
    AddKey(aDef.ForeignKeyA, lDefA, lPKA);
    AddKey(aDef.ForeignKeyB, lDefB, lPKB);
  end;
  Result:=lTable;
end;


// True if both classes of a many-to-many relation are registered with a primary key
function IsCompleteJunction(aRegistry: TOPRegistry; aDef: TOPManyToManyDef): Boolean;

var
  lDefA, lDefB: TPersisterDef;

begin
  lDefA:=aRegistry.FindPersister(aDef.ClassA);
  lDefB:=aRegistry.FindPersister(aDef.ClassB);
  Result:=Assigned(lDefA) and Assigned(lDefB) and Assigned(lDefA.FieldMap.FindPrimaryKeyField)
          and Assigned(lDefB.FieldMap.FindPrimaryKeyField);
end;


procedure RegistryToDatadict(aDD: TFPDataDictionary; aRegistry: TOPRegistry; aRelationRegistry: TOPRelationRegistry;
  aM2MRegistry: TOPManyToManyRegistry; aDDL: TOPDDLBuilder);

var
  lEngine: TFPDDSQLEngine;
  lRelations: TOPRelationRegistry;
  lOrder: TClassArray;
  I: Integer;

begin
  lEngine:=CreateDatadictSQLEngine(aDDL.SQLDialect);
  lRelations:=nil;
  try
    aDD.SourceDialect:=DatadictDialectName(aDDL.SQLDialect);
    lRelations:=aRelationRegistry;
    if lRelations=nil then
      lRelations:=TOPRelationRegistry.Create(nil);
    lOrder:=aDDL.GetCreationOrder(aRegistry, lRelations, True);
    for I:=0 to High(lOrder) do
      AddPersisterTable(aDD, aRegistry.FindPersister(lOrder[I]), aDDL, lEngine);
    for I:=0 to lRelations.RelationCount-1 do
      AddRelationKey(aDD, aRegistry, lRelations.Relations[I], aDDL);
    if Assigned(aM2MRegistry) then
      for I:=0 to aM2MRegistry.DefCount-1 do
        if aDD.Tables.FindTable(aDDL.PhysicalIdentifier(aM2MRegistry.Defs[I].JunctionTable, itTable))=Nil then
          if IsCompleteJunction(aRegistry, aM2MRegistry.Defs[I]) then
            JunctionToDatadict(aDD, aDDL, lEngine, aRegistry, aM2MRegistry.Defs[I])
          else
            aDD.Tables.AddTable(aDDL.PhysicalIdentifier(aM2MRegistry.Defs[I].JunctionTable, itTable));
  finally
    if lRelations<>aRelationRegistry then
      lRelations.Free;
    lEngine.Free;
  end;
end;


function DatadictIntrospectSchema(aConnection: TSQLConnection; aDialect: TSQLDialect): TOPSchemaInfo;

var
  lDD: TFPDataDictionary;

begin
  lDD:=TFPDataDictionary.Create;
  try
    ImportDatadictFromConnection(lDD, aConnection, aDialect);
    Result:=DatadictToSchemaInfo(lDD, aDialect);
  finally
    lDD.Free;
  end;
end;


{ TOPSchemaDiffer }

// Ignore the published properties of aClass except the ones of aCompared
procedure IgnoreAllBut(aList: TStrings; aClass: TClass; const aCompared: array of String);

var
  lProps: PPropList;
  lCount, I: Integer;
  lName, lKeep: String;
  lFound: Boolean;

begin
  lCount:=GetPropList(aClass.ClassInfo, lProps);
  try
    for I:=0 to lCount-1 do
    begin
      lName:=lProps^[I]^.Name;
      lFound:=False;
      for lKeep in aCompared do
        if SameText(lKeep, lName) then
          lFound:=True;
      if not lFound then
        aList.Add(aClass.ClassName+'.'+lName);
    end;
  finally
    if lCount>0 then
      FreeMem(lProps);
  end;
end;


constructor TOPSchemaDiffer.Create;

begin
  inherited Create;
  IgnoreAllBut(IgnoreProperties, TFPDataDictionary, []);
  IgnoreAllBut(IgnoreProperties, TDDTableDef, []);
  IgnoreAllBut(IgnoreProperties, TDDFieldDef, ['FieldName', 'FieldType', 'Required']);
  IgnoreAllBut(IgnoreProperties, TDDIndexDef, ['IndexName']);
  IgnoreAllBut(IgnoreProperties, TDDForeignKeyDef, ['KeyName', 'KeyFields']);
  IgnoreProperties.Add(TDDUniqueConstraintDef.ClassName);
  IgnoreProperties.Add(TDDCheckConstraintDef.ClassName);
end;


// Family of a portable type for the comparison of fcl-opf; booleans stored as small integers compare equal
function TypeClass(aType: TFieldType): String;

begin
  case aType of
    ftShortint, ftByte, ftSmallint, ftWord, ftBoolean : Result:='SMALLINT';
    ftInteger, ftAutoInc, ftLongWord : Result:='INT';
    ftLargeint : Result:='BIGINT';
    ftString, ftWideString, ftGuid : Result:='VARCHAR';
    ftFixedChar, ftFixedWideChar : Result:='CHAR';
    ftMemo, ftWideMemo, ftFmtMemo, ftOraClob : Result:='TEXT';
    ftFloat, ftSingle, ftExtended : Result:='FLOAT';
    ftBCD, ftFMTBcd : Result:='DECIMAL';
    ftDate : Result:='DATE';
    ftTime : Result:='TIME';
    ftDateTime, ftTimeStamp, ftOraTimeStamp : Result:='TIMESTAMP';
    ftBlob, ftGraphic, ftTypedBinary, ftOraBlob, ftVarBytes, ftBytes : Result:='BLOB';
  else
    Result:=FieldTypeNames[aType];
  end;
end;


// True if the column type of aActual is the one of aDesired: family, and the length or precision when both have it
function FieldTypesMatch(aDesired, aActual: TDDFieldDef): Boolean;

var
  lClass: String;

begin
  if (aDesired.FieldType=ftUnknown) or (aActual.FieldType=ftUnknown) then
    Exit(SameText(Trim(aDesired.DBTypeName), Trim(aActual.DBTypeName)));
  lClass:=TypeClass(aDesired.FieldType);
  Result:=lClass=TypeClass(aActual.FieldType);
  if not Result then
    Exit;
  if (lClass='VARCHAR') or (lClass='CHAR') then
    Result:=(aDesired.Size<=0) or (aActual.Size<=0) or (aDesired.Size=aActual.Size)
  else if lClass='DECIMAL' then
    Result:=(aDesired.Precision<=0) or (aActual.Precision<=0)
            or ((aDesired.Precision=aActual.Precision) and (aDesired.Size=aActual.Size));
end;


// True if aField is a column of the primary key of its table
function IsKeyField(aField: TDDFieldDef): Boolean;

var
  lTable: TDDTableDef;

begin
  lTable:=nil;
  if aField.Collection is TDDFieldDefs then
    lTable:=TDDFieldDefs(aField.Collection).TableDef;
  Result:=Assigned(lTable) and Assigned(lTable.PrimaryIndexDef)
          and InNameList(aField.FieldName, lTable.PrimaryIndexDef.Fields);
end;


function TOPSchemaDiffer.ValuesEqual(aSource, aTarget: TObject; const aPropName, aSourceValue,
  aTargetValue: String): Boolean;

begin
  if aSource is TDDFieldDef then
    if SameText(aPropName, 'FieldType') then
      Exit(FieldTypesMatch(TDDFieldDef(aSource), TDDFieldDef(aTarget)))
    else if SameText(aPropName, 'Required') then
      Exit((aSourceValue=aTargetValue) or IsKeyField(TDDFieldDef(aSource)) or IsKeyField(TDDFieldDef(aTarget)));
  if (aSource is TDDForeignKeyDef) and SameText(aPropName, 'KeyFields') then
    Exit(SameText(aSourceValue, aTargetValue));
  Result:=inherited ValuesEqual(aSource, aTarget, aPropName, aSourceValue, aTargetValue);
end;


{ Schema differences }

Type

  { TOPDiffNames }

  // Model names of the tables and fields of the physical names of a dictionary of the model
  TOPDiffNames = class
  private
    FTables: TStringList;
    FFields: TStringList;
    FJunctions: TStringList;
    FIndexes: TStringList;
  public
    constructor Create(aRegistry: TOPRegistry; aM2MRegistry: TOPManyToManyRegistry; aDDL: TOPDDLBuilder);
    destructor Destroy; override;
    // Model name of physical table aTable, aTable itself if the model has none
    function TableName(const aTable: String): String;
    // Model name of physical field aField of physical table aTable, aField itself if the model has none
    function FieldName(const aTable, aField: String): String;
    // Model name of physical index aIndex, aIndex itself if the model has none
    function IndexName(const aIndex: String): String;
    // True if physical table aTable is the link table of a many-to-many relation
    function IsJunction(const aTable: String): Boolean;
  end;


constructor TOPDiffNames.Create(aRegistry: TOPRegistry; aM2MRegistry: TOPManyToManyRegistry; aDDL: TOPDDLBuilder);

var
  lDef: TPersisterDef;
  lTable: String;
  I, J: Integer;

begin
  FTables:=TStringList.Create;
  FFields:=TStringList.Create;
  FJunctions:=TStringList.Create;
  FIndexes:=TStringList.Create;
  for I:=0 to aRegistry.PersisterCount-1 do
  begin
    lDef:=aRegistry.Persisters[I];
    lTable:=aDDL.PhysicalIdentifier(lDef.TableName, itTable);
    FTables.Values[UpperCase(lTable)]:=lDef.TableName;
    for J:=0 to lDef.FieldMap.Count-1 do
      FFields.Values[UpperCase(lTable+'.'+aDDL.PhysicalIdentifier(lDef.FieldMap[J].FieldName))]:=lDef.FieldMap[J].FieldName;
    for J:=0 to High(lDef.Indexes) do
      FIndexes.Values[UpperCase(aDDL.PhysicalIdentifier(lDef.Indexes[J].IndexName))]:=lDef.Indexes[J].IndexName;
  end;
  if Assigned(aM2MRegistry) then
    for I:=0 to aM2MRegistry.DefCount-1 do
    begin
      lTable:=aDDL.PhysicalIdentifier(aM2MRegistry.Defs[I].JunctionTable, itTable);
      FTables.Values[UpperCase(lTable)]:=aM2MRegistry.Defs[I].JunctionTable;
      FJunctions.Add(UpperCase(lTable));
    end;
end;


destructor TOPDiffNames.Destroy;

begin
  FIndexes.Free;
  FJunctions.Free;
  FFields.Free;
  FTables.Free;
  inherited Destroy;
end;


function TOPDiffNames.TableName(const aTable: String): String;

begin
  Result:=FTables.Values[UpperCase(aTable)];
  if Result='' then
    Result:=aTable;
end;


function TOPDiffNames.FieldName(const aTable, aField: String): String;

begin
  Result:=FFields.Values[UpperCase(aTable+'.'+aField)];
  if Result='' then
    Result:=aField;
end;


function TOPDiffNames.IndexName(const aIndex: String): String;

begin
  Result:=FIndexes.Values[UpperCase(aIndex)];
  if Result='' then
    Result:=aIndex;
end;


function TOPDiffNames.IsJunction(const aTable: String): Boolean;

begin
  Result:=FJunctions.IndexOf(UpperCase(aTable))>=0;
end;


// True if aIndex of actual table aActual backs its primary key, a constraint or a unique field of desired table aDesired
function IsManagedElsewhere(aIndex: TDDIndexDef; aActual, aDesired: TDDTableDef; aDDL: TOPDDLBuilder): Boolean;

var
  lColumns, lKey: TStringArray;
  lName: String;
  I: Integer;

begin
  if (ixPrimary in aIndex.Options) or (ixExpression in aIndex.Options) or (aIndex.ConstraintName<>'') then
    Exit(True);
  lName:=UpperCase(aIndex.IndexName);
  if (Pos(UpperCase(SQLiteAutoIndexPrefix), lName)=1) or (Pos('RDB$PRIMARY', lName)=1)
     or (lName=UpperCase(aActual.TableName)+'_PKEY') then
    Exit(True);
  if Assigned(aDesired) and (aDesired.PrimaryKeyConstraintName<>'')
     and SameText(aIndex.IndexName, aDesired.PrimaryKeyConstraintName) then
    Exit(True);
  if SameText(aIndex.IndexName, GeneratedName(aDDL, aActual.TableName, '', ctPrimaryKey)) then
    Exit(True);
  lColumns:=SplitNames(aIndex.Fields);
  if Assigned(aActual.PrimaryIndexDef) then
  begin
    lKey:=SplitNames(aActual.PrimaryIndexDef.Fields);
    if (Length(lColumns)>0) and (Length(lColumns)=Length(lKey)) then
    begin
      Result:=True;
      for I:=0 to High(lColumns) do
        if not InNameList(lColumns[I], aActual.PrimaryIndexDef.Fields) then
          Result:=False;
      if Result then
        Exit;
    end;
  end;
  Result:=False;
  if Assigned(aDesired) and (ixUnique in aIndex.Options) and (Length(lColumns)=1) then
    for I:=0 to aDesired.UniqueConstraints.Count-1 do
      if SameText(aDesired.UniqueConstraints[I].Fields, lColumns[0]) then
        Exit(True);
end;


// True if aName is an internal table or one of aIgnoreTables, as written or as aDDL stores it
function IsIgnoredTable(const aName: String; const aIgnoreTables: array of UTF8String; aDDL: TOPDDLBuilder): Boolean;

var
  lName: UTF8String;

begin
  if IsInternalTableName(aName) then
    Exit(True);
  for lName in aIgnoreTables do
    if SameText(lName, aName) or SameText(aDDL.PhysicalIdentifier(lName, itTable), aName) then
      Exit(True);
  Result:=False;
end;


// Give a foreign key of aActual the name of the one of aDesired on the same field and referenced table
procedure MatchForeignKeys(aActual, aDesired: TDDTableDef);

var
  lKey, lWanted: TDDForeignKeyDef;
  I, J: Integer;

begin
  for I:=0 to aActual.ForeignKeys.Count-1 do
  begin
    lKey:=aActual.ForeignKeys[I];
    lWanted:=aDesired.ForeignKeys.FindForeignKey(lKey.KeyName);
    if Assigned(lWanted) and SameText(FirstName(lWanted.KeyFields), FirstName(lKey.KeyFields)) then
      Continue;
    for J:=0 to aDesired.ForeignKeys.Count-1 do
    begin
      lWanted:=aDesired.ForeignKeys[J];
      if SameText(FirstName(lWanted.KeyFields), FirstName(lKey.KeyFields))
         and SameText(lWanted.ReferencesTable, lKey.ReferencesTable)
         and (aActual.ForeignKeys.FindForeignKey(lWanted.KeyName)=Nil) then
      begin
        lKey.KeyName:=lWanted.KeyName;
        Break;
      end;
    end;
  end;
end;


// Remove what fcl-opf does not compare from aActual and match its foreign keys with aDesired
procedure PrepareActual(aDesired, aActual: TFPDataDictionary; const aIgnoreTables: array of UTF8String;
  aDDL: TOPDDLBuilder);

var
  lTable, lWanted: TDDTableDef;
  I, J: Integer;

begin
  for I:=aActual.Tables.Count-1 downto 0 do
  begin
    lTable:=aActual.Tables[I];
    if IsIgnoredTable(lTable.TableName, aIgnoreTables, aDDL) then
    begin
      lTable.Free;
      Continue;
    end;
    lWanted:=aDesired.Tables.FindTable(lTable.TableName);
    for J:=lTable.Indexes.Count-1 downto 0 do
      if not (ixPrimary in lTable.Indexes[J].Options) and IsManagedElsewhere(lTable.Indexes[J], lTable, lWanted, aDDL) then
        lTable.Indexes[J].Free;
    if Assigned(lWanted) then
      MatchForeignKeys(lTable, lWanted);
  end;
end;


// Add a difference item
procedure AddItem(var aItems: TOPSchemaDiffArray; aKind: TSchemaDiffKind; const aTable, aColumn, aDetail: String;
  aNarrowing: Boolean = False);

var
  lCount: Integer;

begin
  lCount:=Length(aItems);
  SetLength(aItems, lCount+1);
  aItems[lCount].Kind:=aKind;
  aItems[lCount].TableName:=aTable;
  aItems[lCount].ColumnName:=aColumn;
  aItems[lCount].Detail:=aDetail;
  aItems[lCount].Narrowing:=aNarrowing;
end;


// The tables of aDrops, a table before the tables it references among them
function DropOrder(aDrops: TFPList): TFPList;

var
  lDone: array of Boolean;
  lTable, lOther: TDDTableDef;
  I, J, K: Integer;
  lReferenced, lProgress: Boolean;

begin
  Result:=TFPList.Create;
  lDone:=nil;
  SetLength(lDone, aDrops.Count);
  repeat
    lProgress:=False;
    for I:=0 to aDrops.Count-1 do
      if not lDone[I] then
      begin
        lTable:=TDDTableDef(aDrops[I]);
        lReferenced:=False;
        for J:=0 to aDrops.Count-1 do
          if (J<>I) and not lDone[J] then
          begin
            lOther:=TDDTableDef(aDrops[J]);
            for K:=0 to lOther.ForeignKeys.Count-1 do
              if SameText(lOther.ForeignKeys[K].ReferencesTable, lTable.TableName) then
                lReferenced:=True;
          end;
        if not lReferenced then
        begin
          Result.Add(lTable);
          lDone[I]:=True;
          lProgress:=True;
        end;
      end;
  until not lProgress;
  for I:=0 to aDrops.Count-1 do
    if not lDone[I] then
      Result.Add(aDrops[I]);
end;


function DatadictSchemaDiff(aDesired, aActual: TFPDataDictionary; aRegistry: TOPRegistry;
  aM2MRegistry: TOPManyToManyRegistry; aDDL: TOPDDLBuilder; const aIgnoreTables: array of UTF8String): TOPSchemaDiffArray;

var
  lDiffer: TOPSchemaDiffer;
  lEngine: TFPDDSQLEngine;
  lNames: TOPDiffNames;
  lItems: array[TSchemaDiffKind] of TOPSchemaDiffArray;
  lDrops, lOrdered: TFPList;
  lDiff: TDDDifference;
  lTable: TDDTableDef;
  lDesiredField, lActualField: TDDFieldDef;
  lKey: TDDForeignKeyDef;
  lKind: TSchemaDiffKind;
  lTableName: String;
  I, J: Integer;

  // Add the difference of foreign key aKey of the model on physical table aPhysical
  procedure AddKey(aKey: TDDForeignKeyDef; const aPhysical: String);

  begin
    AddItem(lItems[sdkAddForeignKey], sdkAddForeignKey, lNames.TableName(aPhysical),
      lNames.FieldName(aPhysical, FirstName(aKey.KeyFields)), 'parent='+lNames.TableName(aKey.ReferencesTable));
  end;

begin
  Result:=nil;
  for lKind in TSchemaDiffKind do
    lItems[lKind]:=nil;
  PrepareActual(aDesired, aActual, aIgnoreTables, aDDL);
  lDrops:=TFPList.Create;
  lNames:=TOPDiffNames.Create(aRegistry, aM2MRegistry, aDDL);
  lEngine:=CreateDatadictSQLEngine(aDDL.SQLDialect);
  lDiffer:=TOPSchemaDiffer.Create;
  try
    lDiffer.CompareDictionaries(aDesired, aActual);
    for I:=0 to lDiffer.Differences.Count-1 do
    begin
      lDiff:=lDiffer.Differences[I];
      lTableName:=lNames.TableName(lDiff.TableName);
      case lDiff.ObjectType of
        otTable:
          case lDiff.DifferenceType of
            dtMissing:
              begin
              lTable:=TDDTableDef(lDiff.SourceObject);
              if lNames.IsJunction(lTable.TableName) then
                AddItem(lItems[sdkAddJunctionTable], sdkAddJunctionTable, lTableName, '', '')
              else
              begin
                AddItem(lItems[sdkAddTable], sdkAddTable, lTableName, '', '');
                for J:=0 to lTable.Indexes.Count-1 do
                  if not (ixPrimary in lTable.Indexes[J].Options) then
                    AddItem(lItems[sdkAddIndex], sdkAddIndex, lTableName, '', lNames.IndexName(lTable.Indexes[J].IndexName));
                for J:=0 to lTable.ForeignKeys.Count-1 do
                  AddKey(lTable.ForeignKeys[J], lTable.TableName);
              end;
              end;
            dtSurplus:
              lDrops.Add(lDiff.TargetObject);
          end;
        otField:
          if not lNames.IsJunction(lDiff.TableName) then
          begin
            lDesiredField:=TDDFieldDef(lDiff.SourceObject);
            lActualField:=TDDFieldDef(lDiff.TargetObject);
            case lDiff.DifferenceType of
              dtMissing:
                AddItem(lItems[sdkAddColumn], sdkAddColumn, lTableName,
                  lNames.FieldName(lDiff.TableName, lDesiredField.FieldName), '');
              dtSurplus:
                AddItem(lItems[sdkDropColumn], sdkDropColumn, lTableName, lActualField.FieldName, '');
              dtDifferent:
                begin
                if lDiff.IsChanged('FieldType') then
                  AddItem(lItems[sdkAlterColumnType], sdkAlterColumnType, lTableName,
                    lNames.FieldName(lDiff.TableName, lDesiredField.FieldName),
                    'expected='+lDesiredField.DBTypeName+' actual='+lActualField.DBTypeName,
                    IsNarrowingFieldChange(lActualField, lDesiredField, lEngine));
                if lDiff.IsChanged('Required') then
                  if lDesiredField.Required then
                    AddItem(lItems[sdkAlterColumnNullable], sdkAlterColumnNullable, lTableName,
                      lNames.FieldName(lDiff.TableName, lDesiredField.FieldName), 'NOT NULL')
                  else
                    AddItem(lItems[sdkAlterColumnNullable], sdkAlterColumnNullable, lTableName,
                      lNames.FieldName(lDiff.TableName, lDesiredField.FieldName), 'NULL');
                end;
            end;
          end;
        otIndexDef:
          if not lNames.IsJunction(lDiff.TableName) and not (ixPrimary in TDDIndexDef(lDiff.DDObject).Options) then
            case lDiff.DifferenceType of
              dtMissing:
                AddItem(lItems[sdkAddIndex], sdkAddIndex, lTableName, '',
                  lNames.IndexName(TDDIndexDef(lDiff.SourceObject).IndexName));
              dtSurplus:
                AddItem(lItems[sdkDropIndex], sdkDropIndex, lTableName, '', TDDIndexDef(lDiff.TargetObject).IndexName);
            end;
        otForeignKeyDef:
          if not lNames.IsJunction(lDiff.TableName) then
          begin
            if lDiff.DifferenceType in [dtSurplus, dtDifferent] then
            begin
              lKey:=TDDForeignKeyDef(lDiff.TargetObject);
              AddItem(lItems[sdkDropForeignKey], sdkDropForeignKey, lTableName, FirstName(lKey.KeyFields), lKey.KeyName);
            end;
            if lDiff.DifferenceType in [dtMissing, dtDifferent] then
              AddKey(TDDForeignKeyDef(lDiff.SourceObject), lDiff.TableName);
          end;
      end;
    end;
    lOrdered:=DropOrder(lDrops);
    try
      for I:=0 to lOrdered.Count-1 do
        AddItem(lItems[sdkDropTable], sdkDropTable, TDDTableDef(lOrdered[I]).TableName, '', '');
    finally
      lOrdered.Free;
    end;
    for lKind in [sdkAddTable, sdkAddJunctionTable, sdkDropForeignKey, sdkAddColumn, sdkAlterColumnType,
                  sdkAlterColumnNullable, sdkAddIndex, sdkAddForeignKey, sdkDropIndex, sdkDropColumn, sdkDropTable] do
      Result:=Concat(Result, lItems[lKind]);
  finally
    lDiffer.Free;
    lEngine.Free;
    lNames.Free;
    lDrops.Free;
  end;
end;


end.
