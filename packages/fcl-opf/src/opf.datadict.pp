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

interface

uses
{$IFDEF FPC_DOTTEDUNITS}
  System.Classes, System.SysUtils, Data.Sqldb, Data.Dict.Base, Data.Dict.Sqldb,
{$ELSE}
  Classes, SysUtils, sqldb, fpdatadict, fpddsqldb,
{$ENDIF}
  Opf.Schema, Opf.Driver, Opf.Registry, Opf.Relations, Opf.M2M, Opf.DDL;

// Name of the data dictionary SQL dialect of aDialect: ANSI for dVanilla
function DatadictDialectName(aDialect: TSQLDialect): String;
// Dialect for a data dictionary dialect name and server version; dVanilla for an unknown name
function DialectFromDatadictName(const aDialectName, aVersion: String): TSQLDialect;
{ Data dictionary SQL engine for aDialect, with the target version of
  dFirebird/dFirebird3. The caller frees it. Raises EDataDict when the engine
  unit of the dialect is not linked (fpddmssql for dSQLServer). }
function CreateDatadictSQLEngine(aDialect: TSQLDialect): TFPDDSQLEngine;
// True if the data dictionary can import the schema of a database of aDialect
function DatadictCanImport(aDialect: TSQLDialect): Boolean;
// Data dictionary import engine for aDialect attached to aConnection, which it does not own; Nil if there is none
function CreateDatadictImportEngine(aDialect: TSQLDialect; aConnection: TSQLConnection): TSQLDBDDEngine;
{ Import the tables of the current schema of aConnection into aDD: fields,
  indexes and foreign keys; on SQLite also unique constraints.
  Raises EOPF if aDialect has no import engine. }
procedure ImportDatadictFromConnection(aDD: TFPDataDictionary; aConnection: TSQLConnection; aDialect: TSQLDialect);
{ Schema information of the tables of aDD, as IntrospectSchema reports it for
  aDialect. Tables whose name starts with _opf_ are left out. Indexes of
  primary keys and constraints and expression indexes are left out; on SQLite
  the unique constraints are reported as sqlite_autoindex_ indexes. A foreign
  key is reported with its first column. }
function DatadictToSchemaInfo(aDD: TFPDataDictionary; aDialect: TSQLDialect): TOPSchemaInfo;
// Add the tables of aSchema to aDD, field types mapped by the SQL engine of aDialect
procedure SchemaInfoToDatadict(aSchema: TOPSchemaInfo; aDD: TFPDataDictionary; aDialect: TSQLDialect);
{ Add the tables of the registered model to aDD: one table per persister and
  per many-to-many link table, with primary key, unique constraints, indexes
  and the foreign keys of the relations. Names and column types are the ones
  aDDL creates, as the database stores them. }
procedure RegistryToDatadict(aDD: TFPDataDictionary; aRegistry: TOPRegistry; aRelationRegistry: TOPRelationRegistry;
  aM2MRegistry: TOPManyToManyRegistry; aDDL: TOPDDLBuilder);
// The schema of aConnection: ImportDatadictFromConnection, converted by DatadictToSchemaInfo
function DatadictIntrospectSchema(aConnection: TSQLConnection; aDialect: TSQLDialect): TOPSchemaInfo;

implementation

uses
{$IFDEF FPC_DOTTEDUNITS}
  Data.Db, Data.Dict.Sqlite3, Data.Dict.Pq, Data.Dict.Fb, Data.Dict.Oracle, Data.Dict.MysqlBase,
{$ELSE}
  db, fpddsqlite3, fpddpq, fpddfb, fpddoracle, fpddmysqlbase,
{$ENDIF}
  Opf.Types, Opf.Fields, Opf.Sql;

Type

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
  Result:=CreateSQLDialectEngine(DatadictDialectName(aDialect));
  case aDialect of
    dFirebird  : Result.TargetVersion:='2.5';
    dFirebird3 : Result.TargetVersion:='3.0';
  end;
end;


function DatadictCanImport(aDialect: TSQLDialect): Boolean;

begin
  Result:=aDialect in [dFirebird, dFirebird3, dPostGres, dMySQL, dOracle, dSQLite];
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


// aType without a trailing MySQL attribute (unsigned, signed, zerofill)
function StripMySQLAttributes(const aType: String): String;

const
  Attributes: array[0..2] of String = (' unsigned', ' signed', ' zerofill');

var
  lAttr: String;
  lFound: Boolean;

begin
  Result:=Trim(aType);
  repeat
    lFound:=False;
    for lAttr in Attributes do
      if SameText(Copy(Result, Length(Result)-Length(lAttr)+1, Length(lAttr)), lAttr) then
      begin
        Result:=Trim(Copy(Result, 1, Length(Result)-Length(lAttr)));
        lFound:=True;
      end;
  until not lFound;
end;


// The native type of a field: its DBTypeName, or the type aEngine declares for its portable type
function FieldNativeType(aField: TDDFieldDef; aEngine: TFPDDSQLEngine): String;

begin
  Result:=aField.DBTypeName;
  if (Result='') and Assigned(aEngine) then
    Result:=aEngine.FieldTypeString(aField.FieldType, aField.Size, aField.Precision);
end;


// Column information of a field for aDialect
function FieldToColumnInfo(aField: TDDFieldDef; aDialect: TSQLDialect; aEngine: TFPDDSQLEngine): TOPColumnInfo;

var
  lNative, lBase, lArg1, lArg2, lFamily: String;

begin
  Result:=Default(TOPColumnInfo);
  Result.ColumnName:=aField.FieldName;
  Result.IsNullable:=not aField.Required;
  Result.DefaultValue:=aField.DBDefault;
  lNative:=FieldNativeType(aField, aEngine);
  lBase:=SplitTypeArguments(lNative, lArg1, lArg2);
  if aDialect=dMySQL then
    lBase:=StripMySQLAttributes(lBase);
  if aDialect in [dFirebird, dFirebird3] then
    // Firebird blob types as BLOB SUB_TYPE 1 and BLOB
    if SameText(lBase, 'BLOB SUB_TYPE TEXT') then
      lBase:='BLOB SUB_TYPE 1'
    else if SameText(lBase, 'BLOB SUB_TYPE BINARY') then
      lBase:='BLOB';
  if aDialect=dSQLite then
  begin
    Result.DataType:=lNative;
    Exit;
  end;
  Result.DataType:=lBase;
  lFamily:=CanonicalTypeName(UpperCase(lBase));
  if (lFamily='VARCHAR') or (lFamily='CHAR') then
    Result.MaxLength:=ArgumentValue(lArg1, 0)
  else if lFamily='DECIMAL' then
  begin
    Result.NumericPrecision:=ArgumentValue(lArg1, 38);
    Result.NumericScale:=ArgumentValue(lArg2, 0);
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
function ColumnNativeType(const aColumn: TOPColumnInfo): String;

var
  lFamily: String;

begin
  Result:=aColumn.DataType;
  if Pos('(', Result)>0 then
    Exit;
  lFamily:=CanonicalTypeName(UpperCase(Trim(Result)));
  if ((lFamily='VARCHAR') or (lFamily='CHAR')) and (aColumn.MaxLength>0) then
    Result:=Result+'('+IntToStr(aColumn.MaxLength)+')'
  else if (lFamily='DECIMAL') and (aColumn.NumericPrecision>0) then
    Result:=Result+'('+IntToStr(aColumn.NumericPrecision)+','+IntToStr(aColumn.NumericScale)+')';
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
    lField.DBTypeName:=ColumnNativeType(aInfo.Columns[I]);
    lField.FieldType:=aEngine.NativeTypeToFieldType(lField.DBTypeName, lSize, lPrecision);
    lField.Size:=lSize;
    lField.Precision:=lPrecision;
    lField.Required:=not aInfo.Columns[I].IsNullable;
    lField.DBDefault:=aInfo.Columns[I].DefaultValue;
  end;
  if Length(aInfo.PrimaryKey)>0 then
  begin
    lIndex:=lTable.Indexes.AddIndex(UniqueIndexName(lTable.Indexes, lTable.TableName+'_PK'));
    lIndex.Fields:=JoinNames(aInfo.PrimaryKey);
    lIndex.Options:=[ixPrimary, ixUnique];
  end;
  for I:=0 to High(aInfo.Indexes) do
  begin
    lIndex:=lTable.Indexes.AddIndex(UniqueIndexName(lTable.Indexes, aInfo.Indexes[I].IndexName));
    lIndex.Fields:=JoinNames(aInfo.Indexes[I].Columns);
    if aInfo.Indexes[I].IsUnique then
      lIndex.Options:=[ixUnique];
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
    for I:=0 to High(aSchema.Tables) do
      AddTableInfo(aDD, aSchema.Tables[I], lEngine);
  finally
    lEngine.Free;
  end;
end;


{ Registered model }

// A generated constraint name as aDDL creates it: shortened to the identifier length, as stored
function GeneratedName(aDDL: TOPDDLBuilder; const aName: String): String;

begin
  Result:=aDDL.PhysicalIdentifier(OPFShortenIdentifier(aName, aDDL.Driver.MaxIdentifierLength));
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


// Add a field with the native type aDDL creates for aField in aTableName
function AddRegistryField(aTable: TDDTableDef; aDDL: TOPDDLBuilder; aEngine: TFPDDSQLEngine;
  const aTableName, aFieldName: String; aField: TOPFieldMap): TDDFieldDef;

var
  lSize, lPrecision: Integer;

begin
  Result:=aTable.Fields.AddField(aDDL.PhysicalIdentifier(aFieldName));
  Result.DBTypeName:=ExtractBaseType(aDDL.GetPropertyDefSQL(aTableName, aField));
  Result.FieldType:=aEngine.NativeTypeToFieldType(Result.DBTypeName, lSize, lPrecision);
  Result.Size:=lSize;
  Result.Precision:=lPrecision;
end;


// Add the table of a persister: fields, primary key, unique constraints and indexes
procedure AddPersisterTable(aDD: TFPDataDictionary; aDef: TPersisterDef; aDDL: TOPDDLBuilder; aEngine: TFPDDSQLEngine);

var
  lTable: TDDTableDef;
  lField: TDDFieldDef;
  lIndex: TDDIndexDef;
  lUnique: TDDUniqueConstraintDef;
  lMap: TOPFieldMap;
  lKeys, lFields, lName: String;
  lParts: TStringArray;
  I, J: Integer;

begin
  lTable:=aDD.Tables.AddTable(aDDL.PhysicalIdentifier(aDef.TableName, itTable));
  lKeys:='';
  for I:=0 to aDef.FieldMap.Count-1 do
  begin
    lMap:=aDef.FieldMap[I];
    lField:=AddRegistryField(lTable, aDDL, aEngine, aDef.TableName, lMap.FieldName, lMap);
    lField.Required:=([foRequired, foInKey, foAutoInc]*lMap.Options)<>[];
    lField.DBDefault:=FieldDefault(aDDL, lMap);
    if ([foAutoInc, foInKey]*lMap.Options)=[foAutoInc, foInKey] then
      lField.IdentityKind:=ikByDefault;
    lField.SequenceName:=lMap.SequenceName;
    if foInKey in lMap.Options then
    begin
      if lKeys<>'' then
        lKeys:=lKeys+';';
      lKeys:=lKeys+lField.FieldName;
    end;
    if foUnique in lMap.Options then
    begin
      lUnique:=lTable.UniqueConstraints.AddUniqueConstraint(
        GeneratedName(aDDL, aDDL.UQPrefix+aDef.TableName+'_'+lMap.FieldName));
      lUnique.Fields:=lField.FieldName;
    end;
  end;
  if lKeys<>'' then
  begin
    if aDef.PKConstraintName<>'' then
      lName:=aDDL.PhysicalIdentifier(aDef.PKConstraintName)
    else
      lName:=GeneratedName(aDDL, aDef.TableName+aDDL.PKSuffix);
    lIndex:=lTable.Indexes.AddIndex(lName);
    lIndex.Fields:=lKeys;
    lIndex.Options:=[ixPrimary, ixUnique];
    lIndex.ConstraintName:=lName;
    lTable.PrimaryKeyConstraintName:=lName;
  end;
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
    lIndex:=lTable.Indexes.AddIndex(aDDL.PhysicalIdentifier(aDef.Indexes[I].IndexName));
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
  if (lPKField=Nil) or (lTable=Nil) then
    Exit;
  if aRelation.ConstraintName<>'' then
    lName:=aDDL.PhysicalIdentifier(aRelation.ConstraintName)
  else
    lName:=GeneratedName(aDDL, aDDL.FKPrefix+lChild.TableName+'_'+lParent.TableName);
  if lTable.ForeignKeys.FindForeignKey(lName)<>Nil then
    Exit;
  lKey:=lTable.ForeignKeys.AddForeignKey(lName);
  lKey.KeyFields:=aDDL.PhysicalIdentifier(aRelation.ForeignKeyFieldName);
  lKey.ReferencesTable:=aDDL.PhysicalIdentifier(lParent.TableName, itTable);
  lKey.ReferencedFields:=aDDL.PhysicalIdentifier(lPKField.FieldName);
  if aRelation.DBCascade then
    lKey.OnDelete:=faCascade;
end;


// Add the link table of a many-to-many relation
procedure AddJunctionTable(aDD: TFPDataDictionary; aRegistry: TOPRegistry; aDef: TOPManyToManyDef;
  aDDL: TOPDDLBuilder; aEngine: TFPDDSQLEngine);

var
  lDefA, lDefB: TPersisterDef;
  lPKA, lPKB: TOPFieldMap;
  lTable: TDDTableDef;
  lIndex: TDDIndexDef;
  lName: String;

  // Add the foreign key of link column aColumn, referencing the key aPKField of aParent
  procedure AddKey(const aColumn: String; aParent: TPersisterDef; aPKField: TOPFieldMap);

  var
    lKey: TDDForeignKeyDef;

  begin
    lKey:=lTable.ForeignKeys.AddForeignKey(GeneratedName(aDDL, aDDL.FKPrefix+aDef.JunctionTable+'_'+aColumn));
    lKey.KeyFields:=aDDL.PhysicalIdentifier(aColumn);
    lKey.ReferencesTable:=aDDL.PhysicalIdentifier(aParent.TableName, itTable);
    lKey.ReferencedFields:=aDDL.PhysicalIdentifier(aPKField.FieldName);
    lKey.OnDelete:=faCascade;
  end;

begin
  lDefA:=aRegistry.FindPersister(aDef.ClassA);
  lDefB:=aRegistry.FindPersister(aDef.ClassB);
  if (lDefA=Nil) or (lDefB=Nil) then
    Exit;
  lPKA:=lDefA.FieldMap.FindPrimaryKeyField;
  lPKB:=lDefB.FieldMap.FindPrimaryKeyField;
  if (lPKA=Nil) or (lPKB=Nil) then
    Exit;
  lName:=aDDL.PhysicalIdentifier(aDef.JunctionTable, itTable);
  if aDD.Tables.FindTable(lName)<>Nil then
    Exit;
  lTable:=aDD.Tables.AddTable(lName);
  AddRegistryField(lTable, aDDL, aEngine, aDef.JunctionTable, aDef.ForeignKeyA, lPKA).Required:=True;
  AddRegistryField(lTable, aDDL, aEngine, aDef.JunctionTable, aDef.ForeignKeyB, lPKB).Required:=True;
  lName:=GeneratedName(aDDL, aDef.JunctionTable+aDDL.PKSuffix);
  lIndex:=lTable.Indexes.AddIndex(lName);
  lIndex.Fields:=lTable.Fields[0].FieldName+';'+lTable.Fields[1].FieldName;
  lIndex.Options:=[ixPrimary, ixUnique];
  lIndex.ConstraintName:=lName;
  lTable.PrimaryKeyConstraintName:=lName;
  if aDef.DBCascade then
  begin
    AddKey(aDef.ForeignKeyA, lDefA, lPKA);
    AddKey(aDef.ForeignKeyB, lDefB, lPKB);
  end;
end;


procedure RegistryToDatadict(aDD: TFPDataDictionary; aRegistry: TOPRegistry; aRelationRegistry: TOPRelationRegistry;
  aM2MRegistry: TOPManyToManyRegistry; aDDL: TOPDDLBuilder);

var
  lEngine: TFPDDSQLEngine;
  I: Integer;

begin
  lEngine:=CreateDatadictSQLEngine(aDDL.SQLDialect);
  try
    aDD.SourceDialect:=DatadictDialectName(aDDL.SQLDialect);
    for I:=0 to aRegistry.PersisterCount-1 do
      AddPersisterTable(aDD, aRegistry.Persisters[I], aDDL, lEngine);
    if Assigned(aRelationRegistry) then
      for I:=0 to aRelationRegistry.RelationCount-1 do
        AddRelationKey(aDD, aRegistry, aRelationRegistry.Relations[I], aDDL);
    if Assigned(aM2MRegistry) then
      for I:=0 to aM2MRegistry.DefCount-1 do
        AddJunctionTable(aDD, aRegistry, aM2MRegistry.Defs[I], aDDL, lEngine);
  finally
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


end.
