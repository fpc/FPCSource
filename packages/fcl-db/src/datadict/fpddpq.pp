{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2007 by Michael Van Canneyt, member of the
    Free Pascal development team

    Postgresql Data Dictionary Engine Implementation.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit FPDDPQ;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, Data.Db, Data.Sqldb, Data.Dict.Base, Data.Dict.Sqldb;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, db, sqldb, fpdatadict, fpddsqldb;
{$ENDIF FPC_DOTTEDUNITS}

Type

  { TFPDDPQSQLEngine }

  // SQL generation for PostgreSQL 10 and later; TargetVersion selects older syntax.
  TFPDDPQSQLEngine = Class(TFPDDSQLEngine)
  Private
    function ItemTableDef(AItem : TCollectionItem) : TDDTableDef;
    function UseNativeType(ADictionary : TFPDataDictionary; const ATypeName : String) : Boolean;
    function TypeDeclaration(AFieldType : TFieldType; ASize, APrecision : Integer; const ADBTypeName : String;
      ADictionary : TFPDataDictionary) : String;
    function IdentityString(FD : TDDFieldDef) : String;
    function ParamTypeString(AParam : TDDProcedureParamDef) : String;
    function PrivilegesString(AGrant : TDDGrantDef) : String;
    function GrantObjectString(AGrant : TDDGrantDef) : String;
    function GranteeString(const AGrantee : String) : String;
    function TriggerActionString(const ABody : String) : String;
  Protected
    // True: tables and fields can have comments
    Function GetSupportsComments : Boolean; override;
    // True if indexes can be created on an expression
    Function GetSupportsExpressionIndexes : Boolean; override;
    Function GetSupportsIfNotExists : Boolean; override;
    Procedure FillReservedWords(AList : TStrings); override;
    Function GetSupportsTransactionalDDL : Boolean; override;
    Function GetSupportsIdentity : Boolean; override;
    Function GetMaxIdentifierLength : Integer; override;
    Function GetSupportsDomains : Boolean; override;
    Function GetSupportsEnumTypes : Boolean; override;
    Function ObjectTypeSQL(AObjectType : TObjectType) : String; override;
    Function FieldDeclarationString(FD : TDDFieldDef) : String; override;
    // Type of a field: serial before 10 for identity fields, else the type chosen by FieldTypeString
    Function FieldDataTypeString(FD : TDDFieldDef) : String; virtual;
  Public
    // Declaration of portable type ft in the dialect
    Function FieldTypeString(ft : TFieldType; ASize,APrecision : Integer) : String; override;
    // Registered dialect name: PostgreSQL
    Class Function DialectName : String; override;
    // True for names that need quotes, including mixed-case names
    Function NeedsQuoting(const AIdentifier : String) : Boolean; override;
    // Map a PostgreSQL type declaration as returned by format_type to a portable type
    Function NativeTypeToFieldType(const ADBTypeName : String; out ASize, APrecision : Integer) : TFieldType; override;
    // CREATE [UNIQUE] INDEX with method, expression, descending fields, INCLUDE (11+) and WHERE clause
    Function CreateIndexSQL(Index : TDDIndexDef) : String; override;
    // ALTER TABLE ... ADD CONSTRAINT ... FOREIGN KEY with match type, actions and deferrability
    Function CreateForeignKeySQL(ForeignKey : TDDForeignKeyDef) : String; override;
    // CREATE SEQUENCE [AS type] (10+) with all options
    Function CreateSequenceSQL(Sequence : TDDSequenceDef) : String; override;
    // CREATE DOMAIN with collation, default, NOT NULL and check
    Function CreateDomainSQL(Domain : TDDDomainDef) : String; override;
    // ALTER TABLE ... ADD CONSTRAINT ... CHECK
    Function CreateCheckConstraintSQL(ACheck : TDDCheckConstraintDef) : String; override;
    // ALTER TABLE ... ADD CONSTRAINT ... UNIQUE
    Function CreateUniqueConstraintSQL(AUnique : TDDUniqueConstraintDef) : String; override;
    // CREATE OR REPLACE VIEW or CREATE MATERIALIZED VIEW
    Function CreateViewSQL(AView : TDDViewDef) : String; override;
    // CREATE TRIGGER ... EXECUTE FUNCTION
    Function CreateTriggerSQL(ATrigger : TDDTriggerDef) : String; override;
    // CREATE OR REPLACE FUNCTION or PROCEDURE with volatility, SECURITY and a dollar-quoted body
    Function CreateProcedureSQL(AProc : TDDProcedureDef) : String; override;
    // CREATE TYPE ... AS ENUM, CREATE TYPE ... AS (...) or CREATE DOMAIN for an alias
    Function CreateUserTypeSQL(AUserType : TDDUserTypeDef) : String; override;
    // COMMENT ON; columns, constraints and triggers are named Table.Name
    Function CreateCommentSQL(AObjectType : TObjectType; const AObjectName, AComment : String) : String; override;
    // GRANT, with the column list repeated per privilege
    Function CreateGrantSQL(AGrant : TDDGrantDef) : String; override;
    // REVOKE
    Function RevokeGrantSQL(AGrant : TDDGrantDef) : String; override;
    // DROP TABLE
    Function DropTableSQL(ATable : TDDTableDef) : String; override;
    // DROP INDEX in the schema of its table
    Function DropIndexSQL(AIndex : TDDIndexDef) : String; override;
    // ALTER TABLE ... DROP CONSTRAINT for a foreign key
    Function DropForeignKeySQL(AForeignKey : TDDForeignKeyDef) : String; override;
    // ALTER TABLE ... DROP CONSTRAINT
    Function DropConstraintSQL(const ATableName, AConstraintName : String) : String; override;
    // DROP VIEW or DROP MATERIALIZED VIEW
    Function DropViewSQL(AView : TDDViewDef) : String; override;
    // DROP TRIGGER ... ON table
    Function DropTriggerSQL(ATrigger : TDDTriggerDef) : String; override;
    // DROP FUNCTION or DROP PROCEDURE with the argument types
    Function DropProcedureSQL(AProc : TDDProcedureDef) : String; override;
    // DROP SEQUENCE
    Function DropSequenceSQL(ASequence : TDDSequenceDef) : String; override;
    // DROP DOMAIN
    Function DropDomainSQL(ADomain : TDDDomainDef) : String; override;
    // DROP TYPE, or DROP DOMAIN for an alias
    Function DropUserTypeSQL(AUserType : TDDUserTypeDef) : String; override;
    // ALTER TABLE ... ADD COLUMN
    Function AddFieldSQL(AField : TDDFieldDef) : String; override;
    // ALTER TABLE ... DROP COLUMN
    Function DropFieldSQL(AField : TDDFieldDef) : String; override;
    // ALTER TABLE ... ALTER COLUMN ... TYPE
    Function AlterFieldTypeSQL(AField : TDDFieldDef) : String; override;
    // ALTER TABLE ... ALTER COLUMN ... SET/DROP NOT NULL
    Function AlterFieldNullSQL(AField : TDDFieldDef) : String; override;
    // ALTER TABLE ... ALTER COLUMN ... SET/DROP DEFAULT
    Function AlterFieldDefaultSQL(AField : TDDFieldDef) : String; override;
    // ALTER TABLE ... RENAME COLUMN
    Function RenameFieldSQL(AField : TDDFieldDef; const ANewName : String) : String; override;
    // ALTER TABLE ... RENAME TO
    Function RenameTableSQL(ATable : TDDTableDef; const ANewName : String) : String; override;
    // ALTER SEQUENCE ... RESTART WITH
    Function SetSequenceValueSQL(ASequence : TDDSequenceDef; AValue : Int64) : String; override;
  end;

  { TSQLDBPostGreSQLDDEngine }

  // Import from pg_catalog of PostgreSQL 10 and later.
  TSQLDBPostGreSQLDDEngine = Class(TSQLDBDDEngine)
  Private
    FInfoConnection : TSQLConnection;
    FServerVersion : String;
    FServerVersionNum : Integer;
    FDefaultSchema : String;
    FDefaultSchemaOnly : Boolean;
    procedure CheckServerInfo;
    function OpenQuery(const ASQL : String; const AParams : Array of const) : TSQLQuery;
    function GetNameList(const ASQL : String; AList : TStrings) : Integer;
    function WithComments : Boolean;
    function SchemaCondition(const AColumn : String) : String;
    function ExtensionCondition(const ACatalog, AOidColumn : String) : String;
    function ProKindColumn : String;
    function QualifiedName(const ASchema, AName : String) : String;
    procedure StampDictionary(ADictionary : TFPDataDictionary);
    function FindRelation(const ASchema, AName, AKinds : String; out AOid : Int64; out AFoundSchema : String) : Boolean;
    function TableOid(ATable : TDDTableDef) : Int64;
    function ImportRelationFields(AOid : Int64; AFields : TDDFieldDefs) : Integer;
    procedure ImportParams(AOid : Int64; AProc : TDDProcedureDef; const ADefaults : String);
    procedure CollectGrants(AGrants : TDDGrantDefs);
  Protected
    // Version of the attached server, read once per connection; empty without a connection
    function GetServerVersion : String; override;
    Function CreateConnection(AConnectString  : String) : TSQLConnection; override;
  Public
    Class function Description : string; override;
    Class function DBType : String; override;
    Class function EngineCapabilities : TFPDDEngineCapabilities; override;
    Class function SQLDialect : String; override;
    // Forget the cached server information
    Procedure Disconnect; override;
    // Names of the tables, without system tables unless ioSystemObjects is in ImportOptions
    Function GetTableList(List : TStrings) : Integer; override;
    // Import schema, comment, primary key name and fields of a table
    Function ImportFields(Table : TDDTableDef) : Integer; override;
    // Import the indexes of a table, including the ones backing constraints
    Function ImportIndexes(Table : TDDTableDef) : Integer; override;
    // Import the foreign keys of a table
    Function ImportForeignKeys(ATable : TDDTableDef) : Integer; override;
    // Import the check constraints of a table
    Function ImportCheckConstraints(ATable : TDDTableDef) : Integer; override;
    // Import the unique constraints of a table
    Function ImportUniqueConstraints(ATable : TDDTableDef) : Integer; override;
    // Names of the domains
    Function GetDomainList(List : TStrings) : Integer; override;
    // Import the domains named in List
    Function ImportDomains(Domains : TDDDomainDefs; List : TStrings; UpdateExisting : Boolean) : Integer; override;
    // Names of the sequences, without the ones of identity columns
    Function GetSequenceList(List : TStrings) : Integer; override;
    // Import the sequences named in List
    Function ImportSequences(Sequences : TDDSequenceDefs; List : TStrings; UpdateExisting : Boolean) : Integer; override;
    // Names of the views and materialized views
    Function GetViewList(AList : TStrings) : Integer; override;
    // Import the views named in AList
    Function ImportViews(AViews : TDDViewDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Names of the triggers that are not internal
    Function GetTriggerList(AList : TStrings) : Integer; override;
    // Import the triggers named in AList
    Function ImportTriggers(ATriggers : TDDTriggerDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Names of the functions and procedures
    Function GetProcedureList(AList : TStrings) : Integer; override;
    // Import all overloads of the functions and procedures named in AList
    Function ImportProcedures(AProcedures : TDDProcedureDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Names of the roles that receive grants
    Function GetRoleList(AList : TStrings) : Integer; override;
    // Import the roles named in AList
    Function ImportRoles(ARoles : TDDRoleDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Import the grants on tables, views, sequences, columns, routines and schemas
    Function ImportGrants(AGrants : TDDGrantDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Names of the schemas, without public unless ioSystemObjects is in ImportOptions
    Function GetSchemaList(AList : TStrings) : Integer; override;
    // Import the schemas named in AList
    Function ImportSchemas(ASchemas : TDDSchemaDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Names of the enum and composite types
    Function GetUserTypeList(AList : TStrings) : Integer; override;
    // Import the enum and composite types named in AList
    Function ImportUserTypes(AUserTypes : TDDUserTypeDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Only list the objects of the current schema (the first one of the search path)
    Property DefaultSchemaOnly : Boolean Read FDefaultSchemaOnly Write FDefaultSchemaOnly;
  end;

// Map a PostgreSQL type declaration to a portable type; ASize is the length or scale, APrecision the precision
Function PQNativeTypeToFieldType(const ADBTypeName : String; out ASize, APrecision : Integer) : TFieldType;

Procedure RegisterPostgreSQLDDengine;
Procedure UnRegisterPostgreSQLDDengine;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses Data.SqlDb.Pq, System.StrUtils;
{$ELSE FPC_DOTTEDUNITS}
uses pqconnection, strutils;
{$ENDIF FPC_DOTTEDUNITS}

Resourcestring
  SErrPQRelationNotFound = 'PostgreSQL table "%s" not found';

Const
  PQDialectName = 'PostgreSQL';
  ListSeparator = #1;
  RelKindTables = '''r'',''p'',''f''';
  RelKindGrants = '''r'',''p'',''f'',''v'',''m'',''S''';

procedure RegisterPostgreSQLDDengine;
begin
  RegisterDictionaryEngine(TSQLDBPostGreSQLDDEngine);
end;

procedure UnRegisterPostgreSQLDDengine;
begin
  UnRegisterDictionaryEngine(TSQLDBPostGreSQLDDEngine);
end;

{ ---------------------------------------------------------------------
  Text helpers
  ---------------------------------------------------------------------}

// Position of the parenthesis closing the one at AStart, skipping quoted text; 0 if unbalanced.
function MatchingParen(const S : String; AStart : Integer) : Integer;

Var
  I,lDepth : Integer;
  lQuote : Char;

begin
  Result:=0;
  lDepth:=0;
  lQuote:=#0;
  I:=AStart;
  While (Result=0) and (I<=Length(S)) do
    begin
    if lQuote<>#0 then
      begin
      if S[I]=lQuote then
        lQuote:=#0;
      end
    else
      case S[I] of
        '''','"' : lQuote:=S[I];
        '(' : Inc(lDepth);
        ')' :
          begin
          Dec(lDepth);
          if lDepth=0 then
            Result:=I;
          end;
      end;
    Inc(I);
    end;
end;


// Remove parentheses enclosing the whole expression.
function StripOuterParens(const S : String) : String;

begin
  Result:=Trim(S);
  While (Length(Result)>1) and (Result[1]='(') and (MatchingParen(Result,1)=Length(Result)) do
    Result:=Trim(Copy(Result,2,Length(Result)-2));
end;


// Expression of a CHECK constraint definition as returned by pg_get_constraintdef.
function ExtractCheckExpression(const ADefinition : String) : String;

Var
  P,Q : Integer;

begin
  Result:=Trim(ADefinition);
  if not AnsiStartsText('CHECK',Result) then
    Exit;
  P:=Pos('(',Result);
  if P=0 then
    Exit;
  Q:=MatchingParen(Result,P);
  if Q=0 then
    Q:=Length(Result)+1;
  Result:=StripOuterParens(Copy(Result,P,Q-P+1));
end;


// Split S at the commas that are not inside parentheses, brackets or quotes.
procedure SplitTopLevel(const S : String; AList : TStrings);

Var
  I,lDepth,lStart : Integer;
  lQuote : Char;

begin
  AList.Clear;
  if Trim(S)='' then
    Exit;
  lDepth:=0;
  lQuote:=#0;
  lStart:=1;
  For I:=1 to Length(S) do
    if lQuote<>#0 then
      begin
      if S[I]=lQuote then
        lQuote:=#0;
      end
    else
      case S[I] of
        '''','"' : lQuote:=S[I];
        '(','[' : Inc(lDepth);
        ')',']' : Dec(lDepth);
        ',' :
          if lDepth=0 then
            begin
            AList.Add(Trim(Copy(S,lStart,I-lStart)));
            lStart:=I+1;
            end;
      end;
  AList.Add(Trim(Copy(S,lStart,Length(S)-lStart+1)));
end;


// Split S at ASeparator into AList.
procedure SplitList(const S : String; ASeparator : Char; AList : TStrings);

Var
  P,lStart : Integer;

begin
  AList.Clear;
  if S='' then
    Exit;
  lStart:=1;
  For P:=1 to Length(S) do
    if S[P]=ASeparator then
      begin
      AList.Add(Copy(S,lStart,P-lStart));
      lStart:=P+1;
      end;
  AList.Add(Copy(S,lStart,Length(S)-lStart+1));
end;


// Remove the cast of a string literal to the column type, as in 'new'::dd_t_status.
function StripLiteralCast(const AExpression, ATypeName : String) : String;

Var
  I : Integer;
  lCast : String;

begin
  Result:=AExpression;
  if (AExpression='') or (AExpression[1]<>'''') then
    Exit;
  I:=2;
  While I<=Length(AExpression) do
    if AExpression[I]='''' then
      begin
      if (I<Length(AExpression)) and (AExpression[I+1]='''') then
        Inc(I,2)
      else
        Break;
      end
    else
      Inc(I);
  if I>=Length(AExpression) then
    Exit;
  if Copy(AExpression,I+1,2)<>'::' then
    Exit;
  lCast:=LowerCase(Trim(Copy(AExpression,I+3,Length(AExpression)-I-2)));
  if (lCast<>'') and (Pos(lCast,LowerCase(ATypeName))=1) then
    Result:=Copy(AExpression,1,I);
end;


// Body between dollar quotes whose tag does not occur in the body.
function DollarQuote(const ABody : String) : String;

Var
  lTag : String;
  I : Integer;

begin
  lTag:='$$';
  I:=0;
  While Pos(lTag,ABody)>0 do
    begin
    if I=0 then
      lTag:='$body$'
    else
      lTag:='$body'+IntToStr(I)+'$';
    Inc(I);
    end;
  Result:=lTag+ABody+lTag;
end;


function PQNativeTypeToFieldType(const ADBTypeName: String; out ASize, APrecision: Integer): TFieldType;

Var
  lName,lArgs : String;
  P,Q,lArg1,lArg2 : Integer;

begin
  ASize:=0;
  APrecision:=0;
  lArg1:=0;
  lArg2:=0;
  lName:=LowerCase(Trim(ADBTypeName));
  if (lName<>'') and (lName[Length(lName)]=']') then
    Exit(ftUnknown);
  P:=Pos('(',lName);
  if P>0 then
    begin
    Q:=Pos(')',lName);
    if Q<P then
      Q:=Length(lName)+1;
    lArgs:=Copy(lName,P+1,Q-P-1);
    lName:=Trim(Trim(Copy(lName,1,P-1))+' '+Trim(Copy(lName,Q+1,Length(lName)-Q)));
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
    'smallint','int2','smallserial','serial2' : Result:=ftSmallint;
    'integer','int','int4','serial','serial4' : Result:=ftInteger;
    'bigint','int8','bigserial','serial8','oid' : Result:=ftLargeint;
    'real','float4' : Result:=ftSingle;
    'double precision','float8','float' : Result:=ftFloat;
    'money' : Result:=ftCurrency;
    'numeric','decimal' :
      begin
      if lArg1>18 then
        Result:=ftFMTBcd
      else
        Result:=ftBCD;
      APrecision:=lArg1;
      ASize:=lArg2;
      end;
    'character varying','varchar' :
      begin
      Result:=ftString;
      ASize:=lArg1;
      end;
    'character','char','bpchar' :
      begin
      Result:=ftFixedChar;
      ASize:=lArg1;
      end;
    'name' :
      begin
      Result:=ftString;
      ASize:=63;
      end;
    'text','json','jsonb','xml' : Result:=ftMemo;
    'bytea' : Result:=ftBlob;
    'boolean','bool' : Result:=ftBoolean;
    'date' : Result:=ftDate;
    'time','time without time zone','time with time zone','timetz' : Result:=ftTime;
    'timestamp','timestamp without time zone','timestamp with time zone','timestamptz' : Result:=ftDateTime;
    'uuid' :
      begin
      Result:=ftGuid;
      ASize:=38;
      end;
  else
    Result:=ftUnknown;
  end;
end;


{ ---------------------------------------------------------------------
  TFPDDPQSQLEngine
  ---------------------------------------------------------------------}

class function TFPDDPQSQLEngine.DialectName: String;

begin
  Result:=PQDialectName;
end;


procedure TFPDDPQSQLEngine.FillReservedWords(AList: TStrings);

Const
  PQReservedWords : Array[0..100] of String = (
    'ALL','ANALYSE','ANALYZE','AND','ANY','ARRAY','AS','ASC','ASYMMETRIC','AUTHORIZATION',
    'BINARY','BOTH','CASE','CAST','CHECK','COLLATE','COLLATION','COLUMN','CONCURRENTLY','CONSTRAINT',
    'CREATE','CROSS','CURRENT_CATALOG','CURRENT_DATE','CURRENT_ROLE','CURRENT_SCHEMA','CURRENT_TIME',
    'CURRENT_TIMESTAMP','CURRENT_USER','DEFAULT','DEFERRABLE','DESC','DISTINCT','DO','ELSE','END',
    'EXCEPT','FALSE','FETCH','FOR','FOREIGN','FREEZE','FROM','FULL','GRANT','GROUP','HAVING','ILIKE',
    'IN','INITIALLY','INNER','INTERSECT','INTO','IS','ISNULL','JOIN','LATERAL','LEADING','LEFT','LIKE',
    'LIMIT','LOCALTIME','LOCALTIMESTAMP','NATURAL','NOT','NOTNULL','NULL','OFFSET','ON','ONLY','OR',
    'ORDER','OUTER','OVERLAPS','PLACING','PRIMARY','REFERENCES','RETURNING','RIGHT','SELECT',
    'SESSION_USER','SIMILAR','SOME','SYMMETRIC','SYSTEM_USER','TABLE','TABLESAMPLE','THEN','TO',
    'TRAILING','TRUE','UNION','UNIQUE','USER','USING','VARIADIC','VERBOSE','WHEN',
    'WHERE','WINDOW','WITH');

Var
  S : String;

begin
  For S in PQReservedWords do
    AList.Add(S);
end;


function TFPDDPQSQLEngine.GetSupportsTransactionalDDL: Boolean;

begin
  Result:=True;
end;


function TFPDDPQSQLEngine.GetSupportsIdentity: Boolean;

begin
  Result:=TargetVersionAtLeast(10);
end;


function TFPDDPQSQLEngine.GetMaxIdentifierLength: Integer;

begin
  Result:=63;
end;


function TFPDDPQSQLEngine.ObjectTypeSQL(AObjectType: TObjectType): String;

begin
  case AObjectType of
    otProcedureDefs,otProcedureDef :
      if TargetVersionAtLeast(11) then
        Result:='ROUTINE'
      else
        Result:='FUNCTION';
  else
    Result:=inherited ObjectTypeSQL(AObjectType);
  end;
end;


function TFPDDPQSQLEngine.NeedsQuoting(const AIdentifier: String): Boolean;

Var
  lUpper,lLower : Boolean;
  C : Char;

begin
  Result:=inherited NeedsQuoting(AIdentifier);
  if Result then
    Exit;
  lUpper:=False;
  lLower:=False;
  For C in AIdentifier do
    if C in ['A'..'Z'] then
      lUpper:=True
    else if C in ['a'..'z'] then
      lLower:=True;
  Result:=lUpper and lLower;
end;


function TFPDDPQSQLEngine.GetSupportsDomains: Boolean;

begin
  Result:=True;
end;


function TFPDDPQSQLEngine.GetSupportsEnumTypes: Boolean;

begin
  Result:=True;
end;


function TFPDDPQSQLEngine.ItemTableDef(AItem: TCollectionItem): TDDTableDef;

begin
  Result:=Nil;
  if Assigned(AItem) and (AItem.Collection is TDDTableCollection) then
    Result:=TDDTableCollection(AItem.Collection).TableDef;
  if Result=Nil then
    Result:=TableDef;
end;


function TFPDDPQSQLEngine.UseNativeType(ADictionary: TFPDataDictionary; const ATypeName: String): Boolean;

begin
  Result:=UseNativeTypes(ADictionary)
          or (Assigned(ADictionary) and (ADictionary.UserTypes.FindUserType(ATypeName)<>Nil));
end;


// True if a native type declaration maps to another portable type, size or precision than the model has.
function NativeTypeChanged(const ADBTypeName : String; AFieldType : TFieldType; ASize, APrecision : Integer) : Boolean;

Var
  lType : TFieldType;
  lSize,lPrecision : Integer;

begin
  lType:=PQNativeTypeToFieldType(ADBTypeName,lSize,lPrecision);
  Result:=(lType<>ftUnknown) and ((lType<>AFieldType) or (lSize<>ASize) or (lPrecision<>APrecision));
end;


function TFPDDPQSQLEngine.TypeDeclaration(AFieldType: TFieldType; ASize, APrecision: Integer;
  const ADBTypeName: String; ADictionary: TFPDataDictionary): String;

begin
  if (ADBTypeName<>'') and UseNativeType(ADictionary,ADBTypeName)
     and not NativeTypeChanged(ADBTypeName,AFieldType,ASize,APrecision) then
    Result:=ADBTypeName
  else
    Result:=FieldTypeString(AFieldType,ASize,APrecision);
end;


function TFPDDPQSQLEngine.GetSupportsComments: Boolean;

begin
  Result:=True;
end;


function TFPDDPQSQLEngine.GetSupportsExpressionIndexes: Boolean;

begin
  Result:=True;
end;


function TFPDDPQSQLEngine.GetSupportsIfNotExists: Boolean;

begin
  Result:=True;
end;


function TFPDDPQSQLEngine.FieldTypeString(ft: TFieldType; ASize, APrecision: Integer): String;

begin
  case ft of
    ftString,ftWideString :
      if ASize>0 then
        Result:=Format('VARCHAR(%d)',[ASize])
      else
        Result:='VARCHAR';
    ftFixedChar,ftFixedWideChar :
      if ASize>0 then
        Result:=Format('CHAR(%d)',[ASize])
      else
        Result:='CHAR';
    ftSmallint,ftShortint,ftByte : Result:='SMALLINT';
    ftInteger,ftWord,ftAutoInc : Result:='INTEGER';
    ftLargeint,ftLongWord : Result:='BIGINT';
    ftBoolean : Result:='BOOLEAN';
    ftFloat,ftExtended : Result:='DOUBLE PRECISION';
    ftSingle : Result:='REAL';
    ftCurrency : Result:='NUMERIC(19,4)';
    ftBCD,ftFMTBcd :
      if APrecision>0 then
        Result:=Format('NUMERIC(%d,%d)',[APrecision,ASize])
      else
        Result:='NUMERIC';
    ftDate : Result:='DATE';
    ftTime : Result:='TIME';
    ftDateTime,ftTimeStamp,ftOraTimeStamp : Result:='TIMESTAMP';
    ftOraInterval : Result:='INTERVAL';
    ftBytes,ftVarBytes,ftBlob,ftGraphic,ftTypedBinary,ftOraBlob,ftParadoxOle,ftDBaseOle : Result:='BYTEA';
    ftMemo,ftWideMemo,ftFmtMemo,ftOraClob : Result:='TEXT';
    ftGuid : Result:='UUID';
  else
    Result:=inherited FieldTypeString(ft,ASize,APrecision);
  end;
end;


// True if the field gets an identity: an identity kind, or an auto-increment type without kind.
function IsIdentityField(FD : TDDFieldDef) : Boolean;

begin
  Result:=(FD.IdentityKind in [ikByDefault,ikAlways]) or ((FD.FieldType=ftAutoInc) and (FD.IdentityKind=ikNone));
end;


function TFPDDPQSQLEngine.FieldDataTypeString(FD: TDDFieldDef): String;

begin
  if IsIdentityField(FD) and not SupportsIdentity and (FD.DomainName='') and (FieldUserType(FD)=Nil) then
    case FD.FieldType of
      ftLargeint,ftLongWord : Result:='BIGSERIAL';
      ftSmallint,ftShortint,ftByte : Result:='SMALLSERIAL';
    else
      Result:='SERIAL';
    end
  else if (FD.DBTypeName<>'') and (FD.DomainName='') and (FieldUserType(FD)=Nil)
          and NativeTypeChanged(FD.DBTypeName,FD.FieldType,FD.Size,FD.Precision) then
    Result:=FieldTypeString(FD.FieldType,FD.Size,FD.Precision)
  else
    Result:=inherited FieldTypeString(FD);
end;


function TFPDDPQSQLEngine.IdentityString(FD: TDDFieldDef): String;

Var
  lStart,lIncrement : Int64;

begin
  if FD.IdentityKind=ikAlways then
    Result:=' GENERATED ALWAYS AS IDENTITY'
  else
    Result:=' GENERATED BY DEFAULT AS IDENTITY';
  lStart:=FD.IdentityStart;
  lIncrement:=FD.IdentityIncrement;
  if (lStart in [0,1]) and (lIncrement in [0,1]) then
    Exit;
  if lStart=0 then
    lStart:=1;
  if lIncrement=0 then
    lIncrement:=1;
  Result:=Result+Format(' (START WITH %d INCREMENT BY %d)',[lStart,lIncrement]);
end;


function TFPDDPQSQLEngine.FieldDeclarationString(FD: TDDFieldDef): String;

Var
  S : String;

begin
  Result:=FieldNameString(FD)+' '+FieldDataTypeString(FD);
  if FD.Collation<>'' then
    Result:=Result+' COLLATE '+QuoteIdentifier(FD.Collation);
  if FD.ComputedExpression<>'' then
    Result:=Result+' GENERATED ALWAYS AS ('+StripOuterParens(FD.ComputedExpression)+') STORED'
  else if IsIdentityField(FD) then
    begin
    if SupportsIdentity then
      Result:=Result+IdentityString(FD);
    end
  else if FD.IdentityKind=ikSequenceTrigger then
    begin
    if FD.DBDefault<>'' then
      Result:=Result+' '+FieldDefaultString(FD)
    else if FD.SequenceName<>'' then
      Result:=Result+' DEFAULT nextval('+QuoteString(FD.SequenceName)+')';
    end
  else if FD.DBDefault<>'' then
    Result:=Result+' '+FieldDefaultString(FD);
  if FD.Required then
    Result:=Result+' NOT NULL';
  S:=FieldCheckString(FD);
  if S<>'' then
    Result:=Result+' '+S;
end;


function TFPDDPQSQLEngine.NativeTypeToFieldType(const ADBTypeName: String; out ASize, APrecision: Integer): TFieldType;

begin
  Result:=PQNativeTypeToFieldType(ADBTypeName,ASize,APrecision);
  if (Result=ftUnknown) and (Pos('[',ADBTypeName)=0) then
    Result:=inherited NativeTypeToFieldType(ADBTypeName,ASize,APrecision);
end;


function TFPDDPQSQLEngine.CreateIndexSQL(Index: TDDIndexDef): String;

Var
  lTable : TDDTableDef;
  lFields,lDesc : TStringList;
  lColumns : String;
  I : Integer;

begin
  lTable:=ItemTableDef(Index);
  Result:='CREATE ';
  if ixUnique in Index.Options then
    Result:=Result+'UNIQUE ';
  Result:=Result+'INDEX '+IdentifierString(Index.IndexName)+' ON ';
  if Assigned(lTable) then
    Result:=Result+TableNameString(lTable)
  else
    Result:=Result+QualifiedNameString(ObjectTableName(Index));
  if Index.IndexMethod<>'' then
    Result:=Result+' USING '+Index.IndexMethod;
  if (ixExpression in Index.Options) and (Index.Expression<>'') then
    lColumns:=Index.Expression
  else
    begin
    lColumns:='';
    lFields:=TStringList.Create;
    lDesc:=TStringList.Create;
    try
      SplitList(Index.Fields,';',lFields);
      SplitList(Index.DescFields,';',lDesc);
      For I:=0 to lFields.Count-1 do
        begin
        if lColumns<>'' then
          lColumns:=lColumns+', ';
        lColumns:=lColumns+IdentifierString(Trim(lFields[I]));
        if (ixDescending in Index.Options) or (lDesc.IndexOf(Trim(lFields[I]))>=0) then
          lColumns:=lColumns+' DESC';
        end;
    finally
      lDesc.Free;
      lFields.Free;
    end;
    end;
  Result:=Result+' ('+lColumns+')';
  if (Index.IncludedFields<>'') and TargetVersionAtLeast(11) then
    Result:=Result+' INCLUDE ('+NameListString(Index.IncludedFields)+')';
  if Index.WhereClause<>'' then
    Result:=Result+' WHERE '+Index.WhereClause;
end;


// SQL text of a referential action, empty for no clause.
function ForeignKeyActionString(AAction : TDDForeignKeyAction) : String;

begin
  case AAction of
    faRestrict : Result:='RESTRICT';
    faCascade : Result:='CASCADE';
    faSetNull : Result:='SET NULL';
    faSetDefault : Result:='SET DEFAULT';
  else
    Result:='';
  end;
end;


function TFPDDPQSQLEngine.CreateForeignKeySQL(ForeignKey: TDDForeignKeyDef): String;

Var
  lDictionary : TFPDataDictionary;
  S : String;

begin
  lDictionary:=Nil;
  if ForeignKey.Collection is TDDTableCollection then
    lDictionary:=TDDTableCollection(ForeignKey.Collection).DataDictionary;
  Result:='ALTER TABLE '+ObjectTableReference(ForeignKey)+' ADD CONSTRAINT '+IdentifierString(ForeignKey.KeyName)
          +' FOREIGN KEY ('+NameListString(ForeignKey.KeyFields)+') REFERENCES '
          +TableReference(ForeignKey.ReferencesTable,lDictionary);
  if ForeignKey.ReferencedFields<>'' then
    Result:=Result+' ('+NameListString(ForeignKey.ReferencedFields)+')';
  if (ForeignKey.MatchType<>'') and not SameText(ForeignKey.MatchType,'SIMPLE') then
    Result:=Result+' MATCH '+UpperCase(ForeignKey.MatchType);
  S:=ForeignKeyActionString(ForeignKey.OnDelete);
  if S<>'' then
    Result:=Result+' ON DELETE '+S;
  S:=ForeignKeyActionString(ForeignKey.OnUpdate);
  if S<>'' then
    Result:=Result+' ON UPDATE '+S;
  case ForeignKey.Deferrable of
    dfInitiallyImmediate : Result:=Result+' DEFERRABLE';
    dfInitiallyDeferred : Result:=Result+' DEFERRABLE INITIALLY DEFERRED';
  else
    ;
  end;
end;


function TFPDDPQSQLEngine.CreateSequenceSQL(Sequence: TDDSequenceDef): String;

begin
  Result:='CREATE SEQUENCE '+QualifiedName(Sequence.SchemaName,Sequence.SequenceName);
  if (Sequence.DataType in [ftSmallint,ftShortint,ftByte,ftInteger,ftWord,ftLargeint]) and TargetVersionAtLeast(10) then
    Result:=Result+' AS '+FieldTypeString(Sequence.DataType,0,0);
  if Sequence.Increment<>0 then
    Result:=Result+' INCREMENT BY '+IntToStr(Sequence.Increment);
  if Sequence.MinValue<>0 then
    Result:=Result+' MINVALUE '+IntToStr(Sequence.MinValue)
  else if (Sequence.StartValue<0) and (Sequence.Increment>=0) then
    Result:=Result+' MINVALUE '+IntToStr(Sequence.StartValue);
  if Sequence.MaxValue<>0 then
    Result:=Result+' MAXVALUE '+IntToStr(Sequence.MaxValue)
  else if (Sequence.StartValue>0) and (Sequence.Increment<0) then
    Result:=Result+' MAXVALUE '+IntToStr(Sequence.StartValue);
  if Sequence.StartValue<>0 then
    Result:=Result+' START WITH '+IntToStr(Sequence.StartValue);
  if Sequence.CacheSize>1 then
    Result:=Result+' CACHE '+IntToStr(Sequence.CacheSize);
  if Sequence.Cycle then
    Result:=Result+' CYCLE';
end;


function TFPDDPQSQLEngine.CreateDomainSQL(Domain: TDDDomainDef): String;

Var
  lDictionary : TFPDataDictionary;

begin
  lDictionary:=Nil;
  if Domain.Collection is TDDDomainDefs then
    lDictionary:=TDDDomainDefs(Domain.Collection).DataDictionary;
  Result:='CREATE DOMAIN '+QualifiedName(Domain.SchemaName,Domain.DomainName)+' AS '
          +TypeDeclaration(Domain.FieldType,Domain.Size,Domain.Precision,Domain.DBTypeName,lDictionary);
  if Domain.Collation<>'' then
    Result:=Result+' COLLATE '+QuoteIdentifier(Domain.Collation);
  if Domain.DefaultExpression<>'' then
    Result:=Result+' DEFAULT '+Domain.DefaultExpression;
  if Domain.Required then
    Result:=Result+' NOT NULL';
  if Domain.CheckConstraint<>'' then
    Result:=Result+' CHECK ('+StripOuterParens(Domain.CheckConstraint)+')';
end;


function TFPDDPQSQLEngine.CreateCheckConstraintSQL(ACheck: TDDCheckConstraintDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(ACheck)+' ADD CONSTRAINT '+IdentifierString(ACheck.ConstraintName)
          +' CHECK ('+StripOuterParens(ACheck.Expression)+')';
end;


function TFPDDPQSQLEngine.CreateUniqueConstraintSQL(AUnique: TDDUniqueConstraintDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AUnique)+' ADD CONSTRAINT '+IdentifierString(AUnique.ConstraintName)
          +' UNIQUE ('+NameListString(AUnique.Fields)+')';
end;


function TFPDDPQSQLEngine.CreateViewSQL(AView: TDDViewDef): String;

begin
  if AView.Materialized then
    Result:='CREATE MATERIALIZED VIEW '
  else
    Result:='CREATE OR REPLACE VIEW ';
  Result:=Result+QualifiedName(AView.SchemaName,AView.ViewName);
  if AView.ColumnNames<>'' then
    Result:=Result+' ('+NameListString(AView.ColumnNames)+')';
  Result:=Result+' AS'+LineEnding+AView.Source;
  if not AView.Materialized then
    case AView.CheckOption of
      vcLocal : Result:=Result+LineEnding+'WITH LOCAL CHECK OPTION';
      vcCascaded : Result:=Result+LineEnding+'WITH CASCADED CHECK OPTION';
    else
      ;
    end;
end;


function TFPDDPQSQLEngine.TriggerActionString(const ABody: String): String;

Var
  lBody,lKeyword : String;

begin
  if TargetVersionAtLeast(11) then
    lKeyword:='FUNCTION'
  else
    lKeyword:='PROCEDURE';
  lBody:=Trim(ABody);
  if AnsiStartsText('EXECUTE ',lBody) then
    begin
    Result:=lBody;
    if lKeyword='PROCEDURE' then
      Result:=StringReplace(Result,'EXECUTE FUNCTION','EXECUTE PROCEDURE',[rfIgnoreCase]);
    end
  else if (lBody<>'') and (Pos(' ',lBody)=0) and (Pos(';',lBody)=0) and (Pos(#10,lBody)=0) then
    begin
    if Pos('(',lBody)=0 then
      lBody:=lBody+'()';
    Result:='EXECUTE '+lKeyword+' '+lBody;
    end
  else
    Result:=lBody;
end;


function TFPDDPQSQLEngine.CreateTriggerSQL(ATrigger: TDDTriggerDef): String;

Const
  TimingNames : Array[TDDTriggerTiming] of String = ('BEFORE','AFTER','INSTEAD OF');
  EventNames : Array[teInsert..teTruncate] of String = ('INSERT','UPDATE','DELETE','TRUNCATE');

Var
  E : TDDTriggerEvent;
  lEvents : String;
  lDictionary : TFPDataDictionary;

begin
  lEvents:='';
  For E in ATrigger.Events do
    if E<=teTruncate then
      begin
      if lEvents<>'' then
        lEvents:=lEvents+' OR ';
      lEvents:=lEvents+EventNames[E];
      if (E=teUpdate) and (ATrigger.UpdateFields<>'') then
        lEvents:=lEvents+' OF '+NameListString(ATrigger.UpdateFields);
      end;
  lDictionary:=Nil;
  if ATrigger.Collection is TDDObjectDefs then
    lDictionary:=TDDObjectDefs(ATrigger.Collection).DataDictionary;
  Result:='CREATE TRIGGER '+IdentifierString(ATrigger.TriggerName)+' '+TimingNames[ATrigger.Timing]+' '+lEvents
          +' ON '+TableReference(ATrigger.TableName,lDictionary);
  if ATrigger.ForEachRow then
    Result:=Result+' FOR EACH ROW'
  else
    Result:=Result+' FOR EACH STATEMENT';
  if ATrigger.WhenClause<>'' then
    Result:=Result+' WHEN ('+StripOuterParens(ATrigger.WhenClause)+')';
  Result:=Result+' '+TriggerActionString(ATrigger.Body);
end;


function TFPDDPQSQLEngine.ParamTypeString(AParam: TDDProcedureParamDef): String;

begin
  Result:=DataTypeString(AParam.FieldType,AParam.Size,AParam.Precision,AParam.DBTypeName);
end;


function TFPDDPQSQLEngine.CreateProcedureSQL(AProc: TDDProcedureDef): String;

Const
  DirectionNames : Array[TDDParamDirection] of String = ('','OUT ','INOUT ','');

Var
  I : Integer;
  P : TDDProcedureParamDef;
  lParams,lReturn,lLanguage,lBody : String;
  lHasOut : Boolean;

begin
  lParams:='';
  lHasOut:=False;
  For I:=0 to AProc.Params.Count-1 do
    begin
    P:=AProc.Params[I];
    if P.Direction=pdResult then
      Continue;
    lHasOut:=lHasOut or (P.Direction in [pdOut,pdInOut]);
    if lParams<>'' then
      lParams:=lParams+', ';
    lParams:=lParams+DirectionNames[P.Direction];
    if P.ParamName<>'' then
      lParams:=lParams+IdentifierString(P.ParamName)+' ';
    lParams:=lParams+ParamTypeString(P);
    if P.DefaultValue<>'' then
      lParams:=lParams+' DEFAULT '+P.DefaultValue;
    end;
  if AProc.Kind=pkFunction then
    Result:='CREATE OR REPLACE FUNCTION '
  else
    Result:='CREATE OR REPLACE PROCEDURE ';
  Result:=Result+QualifiedName(AProc.SchemaName,AProc.ProcedureName)+'('+lParams+')';
  if AProc.Kind=pkFunction then
    begin
    if AProc.ReturnType<>'' then
      lReturn:=AProc.ReturnType
    else if AProc.ReturnFieldType<>ftUnknown then
      lReturn:=FieldTypeString(AProc.ReturnFieldType,0,0)
    else if lHasOut then
      lReturn:=''
    else
      lReturn:='void';
    if lReturn<>'' then
      Result:=Result+LineEnding+'RETURNS '+lReturn;
    end;
  lLanguage:=AProc.Language;
  if lLanguage='' then
    lLanguage:='plpgsql';
  Result:=Result+LineEnding+'LANGUAGE '+lLanguage;
  if AProc.Kind=pkFunction then
    if AProc.Deterministic or (AProc.Volatility=volImmutable) then
      Result:=Result+LineEnding+'IMMUTABLE'
    else if AProc.Volatility=volStable then
      Result:=Result+LineEnding+'STABLE'
    else if AProc.Volatility=volVolatile then
      Result:=Result+LineEnding+'VOLATILE';
  case AProc.SQLSecurity of
    sqsDefiner : Result:=Result+LineEnding+'SECURITY DEFINER';
    sqsInvoker : Result:=Result+LineEnding+'SECURITY INVOKER';
  end;
  lBody:=LowerCase(TrimLeft(AProc.Body));
  if SameText(lLanguage,'sql') and (AnsiStartsStr('begin atomic',lBody) or AnsiStartsStr('return ',lBody)) then
    Result:=Result+LineEnding+AProc.Body
  else
    Result:=Result+LineEnding+'AS '+DollarQuote(AProc.Body);
end;


function TFPDDPQSQLEngine.CreateUserTypeSQL(AUserType: TDDUserTypeDef): String;

Var
  I : Integer;
  F : TDDFieldDef;
  lDictionary : TFPDataDictionary;

begin
  lDictionary:=Nil;
  if AUserType.Collection is TDDObjectDefs then
    lDictionary:=TDDObjectDefs(AUserType.Collection).DataDictionary;
  Result:=QualifiedName(AUserType.SchemaName,AUserType.TypeName);
  case AUserType.Kind of
    utEnum :
      begin
      Result:='CREATE TYPE '+Result+' AS ENUM (';
      For I:=0 to AUserType.Values.Count-1 do
        begin
        if I>0 then
          Result:=Result+', ';
        Result:=Result+QuoteString(AUserType.Values[I]);
        end;
      Result:=Result+')';
      end;
    utComposite :
      begin
      Result:='CREATE TYPE '+Result+' AS (';
      For I:=0 to AUserType.Fields.Count-1 do
        begin
        F:=AUserType.Fields[I];
        if I>0 then
          Result:=Result+', ';
        Result:=Result+FieldNameString(F)+' '+TypeDeclaration(F.FieldType,F.Size,F.Precision,F.DBTypeName,lDictionary);
        end;
      Result:=Result+')';
      end;
    utAlias :
      Result:='CREATE DOMAIN '+Result+' AS '
              +TypeDeclaration(AUserType.FieldType,AUserType.Size,AUserType.Precision,AUserType.DBTypeName,lDictionary);
  end;
end;


function TFPDDPQSQLEngine.CreateCommentSQL(AObjectType: TObjectType; const AObjectName, AComment: String): String;

Var
  P : Integer;
  lKind,lTable,lMember : String;

begin
  lKind:=ObjectTypeSQL(AObjectType);
  P:=RPos('.',AObjectName);
  if (P>0) and ((lKind='COLUMN') or (lKind='CONSTRAINT') or (lKind='TRIGGER')) then
    begin
    lTable:=QualifiedNameString(Copy(AObjectName,1,P-1));
    lMember:=IdentifierString(Copy(AObjectName,P+1,Length(AObjectName)-P));
    if lKind='COLUMN' then
      Result:='COMMENT ON COLUMN '+lTable+'.'+lMember
    else
      Result:='COMMENT ON '+lKind+' '+lMember+' ON '+lTable;
    end
  else
    Result:='COMMENT ON '+lKind+' '+QualifiedNameString(AObjectName);
  if AComment='' then
    Result:=Result+' IS NULL'
  else
    Result:=Result+' IS '+QuoteString(AComment);
end;


function TFPDDPQSQLEngine.PrivilegesString(AGrant: TDDGrantDef): String;

Const
  PrivilegeNames : Array[TDDGrantPrivilege] of String = ('SELECT','INSERT','UPDATE','DELETE',
    'REFERENCES','EXECUTE','USAGE','TRIGGER','TRUNCATE','CREATE','ALTER','DROP');

Var
  P : TDDGrantPrivilege;
  lColumns : String;

begin
  Result:='';
  lColumns:='';
  if AGrant.FieldNames<>'' then
    lColumns:=' ('+NameListString(AGrant.FieldNames)+')';
  For P in AGrant.Privileges do
    begin
    if Result<>'' then
      Result:=Result+', ';
    Result:=Result+PrivilegeNames[P]+lColumns;
    end;
  if Result='' then
    Result:='ALL PRIVILEGES'+lColumns;
end;


function TFPDDPQSQLEngine.GrantObjectString(AGrant: TDDGrantDef): String;

Var
  lKind : String;

begin
  Result:='';
  lKind:=ObjectTypeSQL(AGrant.ObjectType);
  if (lKind<>'') and (lKind<>'TABLE') and (lKind<>'VIEW') then
    Result:=lKind+' ';
  if AGrant.ObjectType in [otSchemaDef,otRoleDef] then
    Result:=Result+IdentifierString(AGrant.ObjectName)
  else
    Result:=Result+QualifiedNameString(AGrant.ObjectName);
end;


function TFPDDPQSQLEngine.GranteeString(const AGrantee: String): String;

begin
  if SameText(AGrantee,'PUBLIC') then
    Result:='PUBLIC'
  else
    Result:=IdentifierString(AGrantee);
end;


function TFPDDPQSQLEngine.CreateGrantSQL(AGrant: TDDGrantDef): String;

begin
  if AGrant.ObjectType=otRoleDef then
    begin
    Result:='GRANT '+IdentifierString(AGrant.ObjectName)+' TO '+GranteeString(AGrant.Grantee);
    if AGrant.WithGrantOption then
      Result:=Result+' WITH ADMIN OPTION';
    end
  else
    begin
    Result:='GRANT '+PrivilegesString(AGrant)+' ON '+GrantObjectString(AGrant)+' TO '+GranteeString(AGrant.Grantee);
    if AGrant.WithGrantOption then
      Result:=Result+' WITH GRANT OPTION';
    end;
end;


function TFPDDPQSQLEngine.RevokeGrantSQL(AGrant: TDDGrantDef): String;

begin
  if AGrant.ObjectType=otRoleDef then
    Result:='REVOKE '+IdentifierString(AGrant.ObjectName)+' FROM '+GranteeString(AGrant.Grantee)
  else
    Result:='REVOKE '+PrivilegesString(AGrant)+' ON '+GrantObjectString(AGrant)+' FROM '+GranteeString(AGrant.Grantee);
end;


function TFPDDPQSQLEngine.DropTableSQL(ATable: TDDTableDef): String;

begin
  Result:='DROP TABLE '+TableNameString(ATable);
end;


function TFPDDPQSQLEngine.DropIndexSQL(AIndex: TDDIndexDef): String;

Var
  lTable : TDDTableDef;

begin
  lTable:=ItemTableDef(AIndex);
  if Assigned(lTable) then
    Result:='DROP INDEX '+QualifiedName(lTable.SchemaName,AIndex.IndexName)
  else
    Result:='DROP INDEX '+IdentifierString(AIndex.IndexName);
end;


function TFPDDPQSQLEngine.DropForeignKeySQL(AForeignKey: TDDForeignKeyDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AForeignKey)+' DROP CONSTRAINT '+IdentifierString(AForeignKey.KeyName);
end;


function TFPDDPQSQLEngine.DropConstraintSQL(const ATableName, AConstraintName: String): String;

begin
  Result:='ALTER TABLE '+QualifiedNameString(ATableName)+' DROP CONSTRAINT '+IdentifierString(AConstraintName);
end;


function TFPDDPQSQLEngine.DropViewSQL(AView: TDDViewDef): String;

begin
  if AView.Materialized then
    Result:='DROP MATERIALIZED VIEW '
  else
    Result:='DROP VIEW ';
  Result:=Result+QualifiedName(AView.SchemaName,AView.ViewName);
end;


function TFPDDPQSQLEngine.DropTriggerSQL(ATrigger: TDDTriggerDef): String;

Var
  lDictionary : TFPDataDictionary;

begin
  lDictionary:=Nil;
  if ATrigger.Collection is TDDObjectDefs then
    lDictionary:=TDDObjectDefs(ATrigger.Collection).DataDictionary;
  Result:='DROP TRIGGER '+IdentifierString(ATrigger.TriggerName)+' ON '
          +TableReference(ATrigger.TableName,lDictionary);
end;


function TFPDDPQSQLEngine.DropProcedureSQL(AProc: TDDProcedureDef): String;

Var
  I : Integer;
  lTypes : String;

begin
  lTypes:='';
  For I:=0 to AProc.Params.Count-1 do
    if AProc.Params[I].Direction in [pdIn,pdInOut] then
      begin
      if lTypes<>'' then
        lTypes:=lTypes+', ';
      lTypes:=lTypes+ParamTypeString(AProc.Params[I]);
      end;
  if AProc.Kind=pkFunction then
    Result:='DROP FUNCTION '
  else
    Result:='DROP PROCEDURE ';
  Result:=Result+QualifiedName(AProc.SchemaName,AProc.ProcedureName)+'('+lTypes+')';
end;


function TFPDDPQSQLEngine.DropSequenceSQL(ASequence: TDDSequenceDef): String;

begin
  Result:='DROP SEQUENCE '+QualifiedName(ASequence.SchemaName,ASequence.SequenceName);
end;


function TFPDDPQSQLEngine.DropDomainSQL(ADomain: TDDDomainDef): String;

begin
  Result:='DROP DOMAIN '+QualifiedName(ADomain.SchemaName,ADomain.DomainName);
end;


function TFPDDPQSQLEngine.DropUserTypeSQL(AUserType: TDDUserTypeDef): String;

begin
  if AUserType.Kind=utAlias then
    Result:='DROP DOMAIN '
  else
    Result:='DROP TYPE ';
  Result:=Result+QualifiedName(AUserType.SchemaName,AUserType.TypeName);
end;


function TFPDDPQSQLEngine.AddFieldSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' ADD COLUMN '+FieldDeclarationString(AField);
end;


function TFPDDPQSQLEngine.DropFieldSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' DROP COLUMN '+FieldNameString(AField);
end;


function TFPDDPQSQLEngine.AlterFieldTypeSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' ALTER COLUMN '+FieldNameString(AField)
          +' TYPE '+FieldDataTypeString(AField);
end;


function TFPDDPQSQLEngine.AlterFieldNullSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' ALTER COLUMN '+FieldNameString(AField);
  if AField.Required then
    Result:=Result+' SET NOT NULL'
  else
    Result:=Result+' DROP NOT NULL';
end;


function TFPDDPQSQLEngine.AlterFieldDefaultSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' ALTER COLUMN '+FieldNameString(AField);
  if AField.DBDefault<>'' then
    Result:=Result+' SET DEFAULT '+AField.DBDefault
  else
    Result:=Result+' DROP DEFAULT';
end;


function TFPDDPQSQLEngine.RenameFieldSQL(AField: TDDFieldDef; const ANewName: String): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' RENAME COLUMN '+FieldNameString(AField)
          +' TO '+IdentifierString(ANewName);
end;


function TFPDDPQSQLEngine.RenameTableSQL(ATable: TDDTableDef; const ANewName: String): String;

begin
  Result:='ALTER TABLE '+TableNameString(ATable)+' RENAME TO '+IdentifierString(ANewName);
end;


function TFPDDPQSQLEngine.SetSequenceValueSQL(ASequence: TDDSequenceDef; AValue: Int64): String;

begin
  Result:='ALTER SEQUENCE '+QualifiedName(ASequence.SchemaName,ASequence.SequenceName)
          +' RESTART WITH '+IntToStr(AValue);
end;


{ ---------------------------------------------------------------------
  TSQLDBPostGreSQLDDEngine
  ---------------------------------------------------------------------}

function TSQLDBPostGreSQLDDEngine.CreateConnection(AConnectString: String
  ): TSQLConnection;
begin
  Result:=TPQConnection.Create(Self);
end;

class function TSQLDBPostGreSQLDDEngine.Description: string;
begin
  Result:='PostGreSQL using SQLDB';
end;

class function TSQLDBPostGreSQLDDEngine.DBType: String;
begin
  Result:='PostGreSQL';
end;


class function TSQLDBPostGreSQLDDEngine.EngineCapabilities: TFPDDEngineCapabilities;

begin
  Result:=(inherited EngineCapabilities)
          +[ecSequences,ecDomains,ecForeignKeys,ecChecks,ecUniques,ecViews,ecTriggers,ecProcedures,
            ecRoles,ecGrants,ecComments,ecSchemas,ecIdentity,ecComputed,ecUserTypes];
end;


class function TSQLDBPostGreSQLDDEngine.SQLDialect: String;

begin
  Result:=PQDialectName;
end;


procedure TSQLDBPostGreSQLDDEngine.Disconnect;

begin
  FInfoConnection:=Nil;
  FServerVersion:='';
  FServerVersionNum:=0;
  FDefaultSchema:='';
  inherited Disconnect;
end;


function TSQLDBPostGreSQLDDEngine.GetServerVersion: String;

begin
  if Assigned(Connection) then
    CheckServerInfo;
  Result:=FServerVersion;
end;


procedure TSQLDBPostGreSQLDDEngine.CheckServerInfo;

Var
  Q : TSQLQuery;
  S : String;
  P : Integer;

begin
  if (FInfoConnection=Connection) and (FServerVersion<>'') then
    Exit;
  Q:=OpenQuery('SELECT current_setting(''server_version'') AS version, '
               +'current_setting(''server_version_num'') AS versionnum, current_schema() AS defaultschema',[]);
  try
    S:=Trim(Q.FieldByName('version').AsString);
    P:=Pos(' ',S);
    if P>0 then
      S:=Copy(S,1,P-1);
    FServerVersion:=S;
    FServerVersionNum:=StrToIntDef(Q.FieldByName('versionnum').AsString,0);
    FDefaultSchema:=Q.FieldByName('defaultschema').AsString;
  finally
    Q.Free;
  end;
  FInfoConnection:=Connection;
end;


function TSQLDBPostGreSQLDDEngine.OpenQuery(const ASQL: String; const AParams: array of const): TSQLQuery;

Var
  I : Integer;

begin
  Result:=CreateSQLQuery(Nil);
  try
    Result.ReadOnly:=True;
    Result.SQL.Text:=ASQL;
    For I:=0 to High(AParams) do
      With Result.Params[I] do
        case AParams[I].VType of
          vtInteger : AsInteger:=AParams[I].VInteger;
          vtInt64 : AsLargeInt:=AParams[I].VInt64^;
          vtAnsiString : AsString:=AnsiString(AParams[I].VAnsiString);
          vtUnicodeString : AsString:=String(UnicodeString(AParams[I].VUnicodeString));
          vtString : AsString:=AParams[I].VString^;
          vtChar : AsString:=AParams[I].VChar;
        end;
    Result.Open;
  except
    Result.Free;
    Raise;
  end;
end;


function TSQLDBPostGreSQLDDEngine.GetNameList(const ASQL: String; AList: TStrings): Integer;

Var
  Q : TSQLQuery;

begin
  CheckServerInfo;
  AList.Clear;
  Q:=OpenQuery(ASQL,[]);
  try
    While not Q.EOF do
      begin
      AList.Add(Q.Fields[0].AsString);
      Q.Next;
      end;
  finally
    Q.Free;
  end;
  Result:=AList.Count;
end;


function TSQLDBPostGreSQLDDEngine.WithComments: Boolean;

begin
  Result:=ioComments in ImportOptions;
end;


function TSQLDBPostGreSQLDDEngine.SchemaCondition(const AColumn: String): String;

begin
  if ioSystemObjects in ImportOptions then
    Result:=''
  else
    Result:=' AND '+AColumn+' NOT IN (''pg_catalog'',''information_schema'',''pg_toast'')'
            +' AND '+AColumn+' NOT LIKE ''pg\_temp\_%'' AND '+AColumn+' NOT LIKE ''pg\_toast\_temp\_%''';
  if FDefaultSchemaOnly then
    Result:=Result+' AND '+AColumn+' = current_schema()';
end;


function TSQLDBPostGreSQLDDEngine.ExtensionCondition(const ACatalog, AOidColumn: String): String;

begin
  if ioSystemObjects in ImportOptions then
    Result:=''
  else
    Result:=' AND NOT EXISTS (SELECT 1 FROM pg_depend xd WHERE xd.classid = CAST('''+ACatalog+''' AS regclass)'
            +' AND xd.objid = '+AOidColumn+' AND xd.deptype = ''e'')';
end;


function TSQLDBPostGreSQLDDEngine.ProKindColumn: String;

begin
  if FServerVersionNum>=110000 then
    Result:='p.prokind'
  else
    Result:='CASE WHEN p.proisagg THEN ''a'' WHEN p.proiswindow THEN ''w'' ELSE ''f'' END';
end;


function TSQLDBPostGreSQLDDEngine.QualifiedName(const ASchema, AName: String): String;

begin
  if (ASchema='') or SameText(ASchema,FDefaultSchema) then
    Result:=AName
  else
    Result:=ASchema+'.'+AName;
end;


procedure TSQLDBPostGreSQLDDEngine.StampDictionary(ADictionary: TFPDataDictionary);

begin
  CheckServerInfo;
  if ADictionary=Nil then
    Exit;
  ADictionary.SourceDialect:=PQDialectName;
  ADictionary.SourceVersion:=FServerVersion;
end;


function TSQLDBPostGreSQLDDEngine.FindRelation(const ASchema, AName, AKinds: String; out AOid: Int64;
  out AFoundSchema: String): Boolean;

Var
  Q : TSQLQuery;
  lSchema,lName : String;
  P : Integer;

begin
  lSchema:=ASchema;
  lName:=AName;
  P:=Pos('.',lName);
  if (lSchema='') and (P>0) then
    begin
    lSchema:=Copy(lName,1,P-1);
    lName:=Copy(lName,P+1,Length(lName)-P);
    end;
  Q:=OpenQuery('SELECT CAST(c.oid AS int8) AS reloid, n.nspname FROM pg_class c'
               +' JOIN pg_namespace n ON n.oid = c.relnamespace'
               +' WHERE c.relname = :name AND c.relkind IN ('+AKinds+') AND (:schema = '''' OR n.nspname = :schema)'
               +' ORDER BY array_position(current_schemas(true), n.nspname), n.nspname LIMIT 1',[lName,lSchema]);
  try
    Result:=not Q.EOF;
    if Result then
      begin
      AOid:=Q.FieldByName('reloid').AsLargeInt;
      AFoundSchema:=Q.FieldByName('nspname').AsString;
      end
    else
      begin
      AOid:=0;
      AFoundSchema:='';
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBPostGreSQLDDEngine.TableOid(ATable: TDDTableDef): Int64;

Var
  lSchema : String;

begin
  CheckServerInfo;
  if not FindRelation(ATable.SchemaName,ATable.TableName,RelKindTables,Result,lSchema) then
    Raise EDataDict.CreateFmt(SErrPQRelationNotFound,[ATable.TableName]);
  ATable.SchemaName:=lSchema;
end;


function TSQLDBPostGreSQLDDEngine.GetTableList(List: TStrings): Integer;

begin
  Result:=GetNameList('SELECT c.relname FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace'
                      +' WHERE c.relkind IN ('+RelKindTables+')'+SchemaCondition('n.nspname')
                      +ExtensionCondition('pg_class','c.oid')
                      +' ORDER BY n.nspname, c.relname',List);
end;


function TSQLDBPostGreSQLDDEngine.ImportRelationFields(AOid: Int64; AFields: TDDFieldDefs): Integer;

Var
  Q : TSQLQuery;
  F : TDDFieldDef;
  lGenerated,lIdentity,lDefault,lName : String;
  lType : TFieldType;
  lSize,lPrecision : Integer;

begin
  Result:=0;
  if FServerVersionNum>=120000 then
    lGenerated:='CAST(a.attgenerated AS varchar(1))'
  else
    lGenerated:='CAST('''' AS varchar(1))';
  Q:=OpenQuery('SELECT a.attname, a.attnotnull, format_type(a.atttypid, a.atttypmod) AS dbtype,'
    +' CAST(t.typtype AS varchar(1)) AS typtype, t.typname,'
    +' CASE WHEN t.typtype = ''d'' THEN format_type(t.typbasetype, t.typtypmod)'
    +' ELSE format_type(a.atttypid, a.atttypmod) END AS basetype,'
    +' CAST(a.attidentity AS varchar(1)) AS attidentity, '+lGenerated+' AS attgenerated,'
    +' pg_get_expr(d.adbin, d.adrelid) AS defexpr,'
    +' CASE WHEN a.attcollation <> 0 AND a.attcollation <> t.typcollation THEN co.collname END AS collname,'
    +' col_description(a.attrelid, a.attnum) AS comment,'
    +' sq.seqname, sq.seqschema, sq.deptype, sq.seqstart, sq.seqincrement'
    +' FROM pg_attribute a'
    +' JOIN pg_type t ON t.oid = a.atttypid'
    +' LEFT JOIN pg_attrdef d ON d.adrelid = a.attrelid AND d.adnum = a.attnum'
    +' LEFT JOIN pg_collation co ON co.oid = a.attcollation'
    +' LEFT JOIN LATERAL (SELECT sc.relname AS seqname, sn.nspname AS seqschema,'
    +' CAST(dep.deptype AS varchar(1)) AS deptype, s.seqstart, s.seqincrement'
    +' FROM pg_depend dep JOIN pg_class sc ON sc.oid = dep.objid AND sc.relkind = ''S'''
    +' JOIN pg_namespace sn ON sn.oid = sc.relnamespace JOIN pg_sequence s ON s.seqrelid = sc.oid'
    +' WHERE dep.classid = CAST(''pg_class'' AS regclass) AND dep.refclassid = CAST(''pg_class'' AS regclass)'
    +' AND dep.refobjid = a.attrelid AND dep.refobjsubid = a.attnum AND dep.deptype IN (''a'',''i'') LIMIT 1) sq ON TRUE'
    +' WHERE a.attrelid = CAST(:reloid AS oid) AND a.attnum > 0 AND NOT a.attisdropped'
    +' ORDER BY a.attnum',[AOid]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('attname').AsString;
      F:=AFields.FindField(lName);
      if F=Nil then
        F:=AFields.AddField(lName);
      if Q.FieldByName('typtype').AsString='e' then
        begin
        lType:=ftString;
        lSize:=0;
        lPrecision:=0;
        end
      else
        lType:=PQNativeTypeToFieldType(Q.FieldByName('basetype').AsString,lSize,lPrecision);
      F.FieldType:=lType;
      F.Size:=lSize;
      F.Precision:=lPrecision;
      F.DBTypeName:=Q.FieldByName('dbtype').AsString;
      F.Required:=Q.FieldByName('attnotnull').AsBoolean;
      if Q.FieldByName('typtype').AsString='d' then
        F.DomainName:=Q.FieldByName('typname').AsString
      else
        F.DomainName:='';
      F.Collation:=Q.FieldByName('collname').AsString;
      if WithComments then
        F.Comment:=Q.FieldByName('comment').AsString;
      F.DBDefault:='';
      F.IdentityKind:=ikNone;
      F.IdentityStart:=0;
      F.IdentityIncrement:=0;
      F.SequenceName:='';
      F.ComputedExpression:='';
      F.ComputedStored:=False;
      lIdentity:=Q.FieldByName('attidentity').AsString;
      lGenerated:=Q.FieldByName('attgenerated').AsString;
      lDefault:=Q.FieldByName('defexpr').AsString;
      if (lIdentity='a') or (lIdentity='d') then
        begin
        if lIdentity='a' then
          F.IdentityKind:=ikAlways
        else
          F.IdentityKind:=ikByDefault;
        F.IdentityStart:=Q.FieldByName('seqstart').AsLargeInt;
        F.IdentityIncrement:=Q.FieldByName('seqincrement').AsLargeInt;
        end
      else if (lGenerated='s') or (lGenerated='v') then
        begin
        F.ComputedExpression:=StripOuterParens(lDefault);
        F.ComputedStored:=(lGenerated='s');
        end
      else if lDefault<>'' then
        begin
        F.DBDefault:=StripLiteralCast(lDefault,F.DBTypeName);
        if (Q.FieldByName('deptype').AsString='a') and AnsiStartsText('nextval(',lDefault) then
          begin
          F.IdentityKind:=ikSequenceTrigger;
          F.SequenceName:=QualifiedName(Q.FieldByName('seqschema').AsString,Q.FieldByName('seqname').AsString);
          end;
        end;
      Inc(Result);
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBPostGreSQLDDEngine.ImportFields(Table: TDDTableDef): Integer;

Var
  Q : TSQLQuery;
  lOid : Int64;

begin
  lOid:=TableOid(Table);
  StampDictionary(Table.DataDictionary);
  Q:=OpenQuery('SELECT obj_description(CAST(:reloid AS oid), ''pg_class'') AS comment,'
               +' (SELECT con.conname FROM pg_constraint con WHERE con.conrelid = CAST(:reloid AS oid)'
               +' AND con.contype = ''p'') AS pkname',[lOid]);
  try
    if WithComments then
      Table.Comment:=Q.FieldByName('comment').AsString;
    Table.PrimaryKeyConstraintName:=Q.FieldByName('pkname').AsString;
  finally
    Q.Free;
  end;
  Result:=ImportRelationFields(lOid,Table.Fields);
end;


function TSQLDBPostGreSQLDDEngine.ImportIndexes(Table: TDDTableDef): Integer;

Var
  Q : TSQLQuery;
  lOid : Int64;
  lKeyCount,lName,lItem,lExpression,lFields,lDesc : String;
  lItems : TStringList;
  lIndex : TDDIndexDef;
  lOptions : TIndexOptions;
  I : Integer;
  lHasExpression,lAllDesc : Boolean;

begin
  Result:=0;
  lOid:=TableOid(Table);
  if FServerVersionNum>=110000 then
    lKeyCount:='i.indnkeyatts'
  else
    lKeyCount:='i.indnatts';
  lItems:=TStringList.Create;
  try
    Q:=OpenQuery('SELECT ic.relname AS indexname, i.indisprimary, i.indisunique, am.amname,'
      +' pg_get_expr(i.indpred, i.indrelid) AS pred, con.conname, pg_get_indexdef(i.indexrelid) AS src,'
      +' obj_description(ic.oid, ''pg_class'') AS comment,'
      +' array_to_string(ARRAY(SELECT CASE WHEN (CAST(i.indoption[CAST(k.n AS int) - 1] AS int) & 1) = 1'
      +' THEN ''D'' ELSE ''A'' END || CASE WHEN k.attnum = 0'
      +' THEN ''E'' || pg_get_indexdef(i.indexrelid, CAST(k.n AS int), true) ELSE ''C'' || a.attname END'
      +' FROM unnest(CAST(i.indkey AS int2[])) WITH ORDINALITY AS k(attnum, n)'
      +' LEFT JOIN pg_attribute a ON a.attrelid = i.indrelid AND a.attnum = k.attnum'
      +' WHERE k.n <= '+lKeyCount+' ORDER BY k.n), chr(1)) AS cols,'
      +' array_to_string(ARRAY(SELECT a.attname FROM unnest(CAST(i.indkey AS int2[])) WITH ORDINALITY AS k(attnum, n)'
      +' JOIN pg_attribute a ON a.attrelid = i.indrelid AND a.attnum = k.attnum'
      +' WHERE k.n > '+lKeyCount+' ORDER BY k.n), '';'') AS incl'
      +' FROM pg_index i JOIN pg_class ic ON ic.oid = i.indexrelid JOIN pg_am am ON am.oid = ic.relam'
      +' LEFT JOIN pg_constraint con ON con.conindid = i.indexrelid AND con.conrelid = i.indrelid'
      +' AND con.contype IN (''p'',''u'',''x'')'
      +' WHERE i.indrelid = CAST(:reloid AS oid) ORDER BY ic.relname',[lOid]);
    try
      While not Q.EOF do
        begin
        lName:=Q.FieldByName('indexname').AsString;
        lOptions:=[];
        if Q.FieldByName('indisprimary').AsBoolean then
          begin
          lOptions:=[ixPrimary,ixUnique];
          if Q.FieldByName('conname').AsString<>'' then
            lName:=Q.FieldByName('conname').AsString;
          end
        else if Q.FieldByName('indisunique').AsBoolean then
          lOptions:=[ixUnique];
        SplitList(Q.FieldByName('cols').AsString,ListSeparator,lItems);
        lHasExpression:=False;
        lAllDesc:=lItems.Count>0;
        For I:=0 to lItems.Count-1 do
          begin
          lHasExpression:=lHasExpression or (Copy(lItems[I],2,1)='E');
          lAllDesc:=lAllDesc and (Copy(lItems[I],1,1)='D');
          end;
        lExpression:='';
        lFields:='';
        lDesc:='';
        For I:=0 to lItems.Count-1 do
          begin
          lItem:=Copy(lItems[I],3,Length(lItems[I])-2);
          if lHasExpression then
            begin
            if lExpression<>'' then
              lExpression:=lExpression+', ';
            lExpression:=lExpression+lItem;
            if Copy(lItems[I],1,1)='D' then
              lExpression:=lExpression+' DESC';
            end
          else
            begin
            if lFields<>'' then
              lFields:=lFields+';';
            lFields:=lFields+lItem;
            if Copy(lItems[I],1,1)='D' then
              begin
              if lDesc<>'' then
                lDesc:=lDesc+';';
              lDesc:=lDesc+lItem;
              end;
            end;
          end;
        if lHasExpression then
          Include(lOptions,ixExpression)
        else if lAllDesc then
          Include(lOptions,ixDescending);
        lIndex:=Table.Indexes.FindIndex(lName);
        if lIndex=Nil then
          lIndex:=Table.Indexes.AddIndex(lName);
        lIndex.Options:=lOptions;
        lIndex.Fields:=lFields;
        lIndex.DescFields:=lDesc;
        lIndex.Expression:=lExpression;
        lIndex.WhereClause:=StripOuterParens(Q.FieldByName('pred').AsString);
        if SameText(Q.FieldByName('amname').AsString,'btree') then
          lIndex.IndexMethod:=''
        else
          lIndex.IndexMethod:=Q.FieldByName('amname').AsString;
        lIndex.ConstraintName:=Q.FieldByName('conname').AsString;
        lIndex.IncludedFields:=Q.FieldByName('incl').AsString;
        lIndex.Source:=Q.FieldByName('src').AsString;
        if WithComments then
          lIndex.Comment:=Q.FieldByName('comment').AsString;
        Inc(Result);
        Q.Next;
        end;
    finally
      Q.Free;
    end;
  finally
    lItems.Free;
  end;
end;


// SQL expression with the semicolon-separated names of the columns numbered in AKeyColumn of relation ARelColumn.
function ConstraintColumns(const AKeyColumn, ARelColumn : String) : String;

begin
  Result:='array_to_string(ARRAY(SELECT a.attname FROM unnest('+AKeyColumn+') WITH ORDINALITY AS k(attnum, n)'
          +' JOIN pg_attribute a ON a.attrelid = '+ARelColumn+' AND a.attnum = k.attnum ORDER BY k.n), '';'')';
end;


// Referential action for a confupdtype/confdeltype code.
function PQForeignKeyAction(const ACode : String) : TDDForeignKeyAction;

begin
  case ACode of
    'r' : Result:=faRestrict;
    'c' : Result:=faCascade;
    'n' : Result:=faSetNull;
    'd' : Result:=faSetDefault;
  else
    Result:=faNoAction;
  end;
end;


function TSQLDBPostGreSQLDDEngine.ImportForeignKeys(ATable: TDDTableDef): Integer;

Var
  Q : TSQLQuery;
  lOid : Int64;
  lKey : TDDForeignKeyDef;
  lName,lParent : String;

begin
  Result:=0;
  lOid:=TableOid(ATable);
  if FServerVersionNum>=110000 then
    lParent:=' AND con.conparentid = 0'
  else
    lParent:='';
  Q:=OpenQuery('SELECT con.conname, '+ConstraintColumns('con.conkey','con.conrelid')+' AS keyfields,'
    +' rn.nspname AS refschema, rc.relname AS reftable, '+ConstraintColumns('con.confkey','con.confrelid')+' AS reffields,'
    +' CAST(con.confupdtype AS varchar(1)) AS updtype, CAST(con.confdeltype AS varchar(1)) AS deltype,'
    +' CAST(con.confmatchtype AS varchar(1)) AS matchtype, con.condeferrable, con.condeferred,'
    +' obj_description(con.oid, ''pg_constraint'') AS comment'
    +' FROM pg_constraint con JOIN pg_class rc ON rc.oid = con.confrelid'
    +' JOIN pg_namespace rn ON rn.oid = rc.relnamespace'
    +' WHERE con.conrelid = CAST(:reloid AS oid) AND con.contype = ''f'''+lParent
    +' ORDER BY con.conname',[lOid]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('conname').AsString;
      lKey:=ATable.ForeignKeys.FindForeignKey(lName);
      if lKey=Nil then
        lKey:=ATable.ForeignKeys.AddForeignKey(lName);
      lKey.KeyFields:=Q.FieldByName('keyfields').AsString;
      lKey.ReferencesTable:=QualifiedName(Q.FieldByName('refschema').AsString,Q.FieldByName('reftable').AsString);
      lKey.ReferencedFields:=Q.FieldByName('reffields').AsString;
      lKey.OnUpdate:=PQForeignKeyAction(Q.FieldByName('updtype').AsString);
      lKey.OnDelete:=PQForeignKeyAction(Q.FieldByName('deltype').AsString);
      case Q.FieldByName('matchtype').AsString of
        'f' : lKey.MatchType:='FULL';
        'p' : lKey.MatchType:='PARTIAL';
      else
        lKey.MatchType:='';
      end;
      if not Q.FieldByName('condeferrable').AsBoolean then
        lKey.Deferrable:=dfNotDeferrable
      else if Q.FieldByName('condeferred').AsBoolean then
        lKey.Deferrable:=dfInitiallyDeferred
      else
        lKey.Deferrable:=dfInitiallyImmediate;
      if WithComments then
        lKey.Comment:=Q.FieldByName('comment').AsString;
      Inc(Result);
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBPostGreSQLDDEngine.ImportCheckConstraints(ATable: TDDTableDef): Integer;

Var
  Q : TSQLQuery;
  lCheck : TDDCheckConstraintDef;
  lName : String;

begin
  Result:=0;
  Q:=OpenQuery('SELECT con.conname, pg_get_constraintdef(con.oid) AS def,'
    +' obj_description(con.oid, ''pg_constraint'') AS comment FROM pg_constraint con'
    +' WHERE con.conrelid = CAST(:reloid AS oid) AND con.contype = ''c'' AND con.conislocal'
    +' ORDER BY con.conname',[TableOid(ATable)]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('conname').AsString;
      lCheck:=ATable.CheckConstraints.FindCheckConstraint(lName);
      if lCheck=Nil then
        lCheck:=ATable.CheckConstraints.AddCheckConstraint(lName);
      lCheck.Expression:=ExtractCheckExpression(Q.FieldByName('def').AsString);
      if WithComments then
        lCheck.Comment:=Q.FieldByName('comment').AsString;
      Inc(Result);
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBPostGreSQLDDEngine.ImportUniqueConstraints(ATable: TDDTableDef): Integer;

Var
  Q : TSQLQuery;
  lUnique : TDDUniqueConstraintDef;
  lName : String;

begin
  Result:=0;
  Q:=OpenQuery('SELECT con.conname, '+ConstraintColumns('con.conkey','con.conrelid')+' AS fields,'
    +' obj_description(con.oid, ''pg_constraint'') AS comment FROM pg_constraint con'
    +' WHERE con.conrelid = CAST(:reloid AS oid) AND con.contype = ''u'''
    +' ORDER BY con.conname',[TableOid(ATable)]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('conname').AsString;
      lUnique:=ATable.UniqueConstraints.FindUniqueConstraint(lName);
      if lUnique=Nil then
        lUnique:=ATable.UniqueConstraints.AddUniqueConstraint(lName);
      lUnique.Fields:=Q.FieldByName('fields').AsString;
      if WithComments then
        lUnique.Comment:=Q.FieldByName('comment').AsString;
      Inc(Result);
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBPostGreSQLDDEngine.GetDomainList(List: TStrings): Integer;

begin
  Result:=GetNameList('SELECT t.typname FROM pg_type t JOIN pg_namespace n ON n.oid = t.typnamespace'
                      +' WHERE t.typtype = ''d'''+SchemaCondition('n.nspname')+ExtensionCondition('pg_type','t.oid')
                      +' ORDER BY n.nspname, t.typname',List);
end;


function TSQLDBPostGreSQLDDEngine.ImportDomains(Domains: TDDDomainDefs; List: TStrings; UpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lDomain : TDDDomainDef;
  lName,lCheck : String;
  lChecks : TStringList;
  lSize,lPrecision,I : Integer;

begin
  Result:=0;
  StampDictionary(Domains.DataDictionary);
  lChecks:=TStringList.Create;
  try
    Q:=OpenQuery('SELECT t.typname, n.nspname, format_type(t.typbasetype, t.typtypmod) AS basetype, t.typnotnull,'
      +' t.typdefault, CASE WHEN t.typcollation <> 0 AND t.typcollation <> bt.typcollation THEN co.collname END AS collname,'
      +' obj_description(t.oid, ''pg_type'') AS comment,'
      +' array_to_string(ARRAY(SELECT pg_get_constraintdef(c.oid) FROM pg_constraint c'
      +' WHERE c.contypid = t.oid AND c.contype = ''c'' ORDER BY c.conname), chr(1)) AS checks'
      +' FROM pg_type t JOIN pg_namespace n ON n.oid = t.typnamespace JOIN pg_type bt ON bt.oid = t.typbasetype'
      +' LEFT JOIN pg_collation co ON co.oid = t.typcollation'
      +' WHERE t.typtype = ''d'''+SchemaCondition('n.nspname')+' ORDER BY n.nspname, t.typname',[]);
    try
      While not Q.EOF do
        begin
        lName:=Q.FieldByName('typname').AsString;
        lDomain:=Nil;
        if List.IndexOf(lName)>=0 then
          begin
          lDomain:=Domains.FindDomain(lName);
          if lDomain=Nil then
            lDomain:=Domains.AddDomain(lName)
          else if not UpdateExisting then
            lDomain:=Nil;
          end;
        if Assigned(lDomain) then
          begin
          lDomain.SchemaName:=Q.FieldByName('nspname').AsString;
          lDomain.DBTypeName:=Q.FieldByName('basetype').AsString;
          lDomain.FieldType:=PQNativeTypeToFieldType(lDomain.DBTypeName,lSize,lPrecision);
          lDomain.Size:=lSize;
          lDomain.Precision:=lPrecision;
          lDomain.Required:=Q.FieldByName('typnotnull').AsBoolean;
          lDomain.DefaultExpression:=StripLiteralCast(Q.FieldByName('typdefault').AsString,lDomain.DBTypeName);
          lDomain.Collation:=Q.FieldByName('collname').AsString;
          SplitList(Q.FieldByName('checks').AsString,ListSeparator,lChecks);
          lCheck:='';
          For I:=0 to lChecks.Count-1 do
            begin
            if lCheck<>'' then
              lCheck:=lCheck+' AND ';
            if lChecks.Count>1 then
              lCheck:=lCheck+'('+ExtractCheckExpression(lChecks[I])+')'
            else
              lCheck:=ExtractCheckExpression(lChecks[I]);
            end;
          lDomain.CheckConstraint:=lCheck;
          if WithComments then
            lDomain.Comment:=Q.FieldByName('comment').AsString;
          Inc(Result);
          end;
        Q.Next;
        end;
    finally
      Q.Free;
    end;
  finally
    lChecks.Free;
  end;
end;


function TSQLDBPostGreSQLDDEngine.GetSequenceList(List: TStrings): Integer;

begin
  Result:=GetNameList('SELECT c.relname FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace'
                      +' WHERE c.relkind = ''S'''+SchemaCondition('n.nspname')+ExtensionCondition('pg_class','c.oid')
                      +' AND NOT EXISTS (SELECT 1 FROM pg_depend d WHERE d.classid = CAST(''pg_class'' AS regclass)'
                      +' AND d.objid = c.oid AND d.deptype = ''i'')'
                      +' ORDER BY n.nspname, c.relname',List);
end;


function TSQLDBPostGreSQLDDEngine.ImportSequences(Sequences: TDDSequenceDefs; List: TStrings;
  UpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lSeq : TDDSequenceDef;
  lName : String;
  lMin,lMax,lTypeMin,lTypeMax,lIncrement,lCache : Int64;

begin
  Result:=0;
  StampDictionary(Sequences.DataDictionary);
  Q:=OpenQuery('SELECT c.relname, n.nspname, s.seqstart, s.seqincrement, s.seqmin, s.seqmax, s.seqcache, s.seqcycle,'
    +' format_type(s.seqtypid, NULL) AS seqtype, obj_description(c.oid, ''pg_class'') AS comment,'
    +' ot.relname AS ownertable, otn.nspname AS ownerschema, oa.attname AS ownerfield, ps.last_value'
    +' FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace JOIN pg_sequence s ON s.seqrelid = c.oid'
    +' LEFT JOIN pg_depend d ON d.classid = CAST(''pg_class'' AS regclass) AND d.objid = c.oid'
    +' AND d.refclassid = CAST(''pg_class'' AS regclass) AND d.refobjsubid > 0 AND d.deptype = ''a'''
    +' LEFT JOIN pg_class ot ON ot.oid = d.refobjid LEFT JOIN pg_namespace otn ON otn.oid = ot.relnamespace'
    +' LEFT JOIN pg_attribute oa ON oa.attrelid = d.refobjid AND oa.attnum = d.refobjsubid'
    +' LEFT JOIN pg_sequences ps ON ps.schemaname = n.nspname AND ps.sequencename = c.relname'
    +' WHERE c.relkind = ''S'''+SchemaCondition('n.nspname')+' ORDER BY n.nspname, c.relname',[]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('relname').AsString;
      lSeq:=Nil;
      if List.IndexOf(lName)>=0 then
        begin
        lSeq:=Sequences.FindSequence(lName);
        if lSeq=Nil then
          lSeq:=Sequences.AddSequence(lName)
        else if not UpdateExisting then
          lSeq:=Nil;
        end;
      if Assigned(lSeq) then
        begin
        lSeq.DataType:=ftUnknown;
        case Q.FieldByName('seqtype').AsString of
          'smallint' :
            begin
            lTypeMin:=-32768;
            lTypeMax:=32767;
            lSeq.DataType:=ftSmallint;
            end;
          'integer' :
            begin
            lTypeMin:=-2147483648;
            lTypeMax:=2147483647;
            lSeq.DataType:=ftInteger;
            end;
        else
          lTypeMin:=Low(Int64);
          lTypeMax:=High(Int64);
        end;
        lIncrement:=Q.FieldByName('seqincrement').AsLargeInt;
        lMin:=Q.FieldByName('seqmin').AsLargeInt;
        lMax:=Q.FieldByName('seqmax').AsLargeInt;
        lCache:=Q.FieldByName('seqcache').AsLargeInt;
        if ((lIncrement>0) and (lMin=1)) or ((lIncrement<0) and (lMin=lTypeMin)) then
          lMin:=0;
        if ((lIncrement>0) and (lMax=lTypeMax)) or ((lIncrement<0) and (lMax=-1)) then
          lMax:=0;
        if lCache=1 then
          lCache:=0;
        lSeq.SchemaName:=Q.FieldByName('nspname').AsString;
        lSeq.StartValue:=Q.FieldByName('seqstart').AsLargeInt;
        lSeq.Increment:=lIncrement;
        lSeq.MinValue:=lMin;
        lSeq.MaxValue:=lMax;
        lSeq.CacheSize:=lCache;
        lSeq.Cycle:=Q.FieldByName('seqcycle').AsBoolean;
        lSeq.CurrentValue:=Q.FieldByName('last_value').AsLargeInt;
        if Q.FieldByName('ownertable').AsString<>'' then
          lSeq.OwnedByTable:=QualifiedName(Q.FieldByName('ownerschema').AsString,Q.FieldByName('ownertable').AsString)
        else
          lSeq.OwnedByTable:='';
        lSeq.OwnedByField:=Q.FieldByName('ownerfield').AsString;
        if WithComments then
          lSeq.Comment:=Q.FieldByName('comment').AsString;
        Inc(Result);
        end;
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBPostGreSQLDDEngine.GetViewList(AList: TStrings): Integer;

begin
  Result:=GetNameList('SELECT c.relname FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace'
                      +' WHERE c.relkind IN (''v'',''m'')'+SchemaCondition('n.nspname')
                      +ExtensionCondition('pg_class','c.oid')+' ORDER BY n.nspname, c.relname',AList);
end;


function TSQLDBPostGreSQLDDEngine.ImportViews(AViews: TDDViewDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lView : TDDViewDef;
  lName,lSource : String;

begin
  Result:=0;
  StampDictionary(AViews.DataDictionary);
  Q:=OpenQuery('SELECT CAST(c.oid AS int8) AS reloid, c.relname, n.nspname, CAST(c.relkind AS varchar(1)) AS relkind,'
    +' pg_get_viewdef(c.oid, true) AS src,'
    +' array_to_string(ARRAY(SELECT a.attname FROM pg_attribute a WHERE a.attrelid = c.oid AND a.attnum > 0'
    +' AND NOT a.attisdropped ORDER BY a.attnum), '';'') AS cols,'
    +' (SELECT o.option_value FROM pg_options_to_table(c.reloptions) o WHERE o.option_name = ''check_option'') AS checkoption,'
    +' obj_description(c.oid, ''pg_class'') AS comment'
    +' FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace'
    +' WHERE c.relkind IN (''v'',''m'')'+SchemaCondition('n.nspname')+' ORDER BY n.nspname, c.relname',[]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('relname').AsString;
      lView:=Nil;
      if AList.IndexOf(lName)>=0 then
        begin
        lView:=AViews.FindView(lName);
        if lView=Nil then
          lView:=AViews.AddView(lName)
        else if not AUpdateExisting then
          lView:=Nil;
        end;
      if Assigned(lView) then
        begin
        lView.SchemaName:=Q.FieldByName('nspname').AsString;
        lSource:=Trim(Q.FieldByName('src').AsString);
        While (lSource<>'') and (lSource[Length(lSource)]=';') do
          lSource:=TrimRight(Copy(lSource,1,Length(lSource)-1));
        lView.Source:=lSource;
        lView.ColumnNames:=Q.FieldByName('cols').AsString;
        lView.Materialized:=Q.FieldByName('relkind').AsString='m';
        case LowerCase(Q.FieldByName('checkoption').AsString) of
          'local' : lView.CheckOption:=vcLocal;
          'cascaded' : lView.CheckOption:=vcCascaded;
        else
          lView.CheckOption:=vcNone;
        end;
        lView.SourceDialect:=PQDialectName;
        if WithComments then
          lView.Comment:=Q.FieldByName('comment').AsString;
        lView.Fields.Clear;
        ImportRelationFields(Q.FieldByName('reloid').AsLargeInt,lView.Fields);
        Inc(Result);
        end;
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBPostGreSQLDDEngine.GetTriggerList(AList: TStrings): Integer;

begin
  Result:=GetNameList('SELECT DISTINCT t.tgname FROM pg_trigger t JOIN pg_class c ON c.oid = t.tgrelid'
                      +' JOIN pg_namespace n ON n.oid = c.relnamespace WHERE NOT t.tgisinternal'
                      +SchemaCondition('n.nspname')+ExtensionCondition('pg_class','c.oid')+' ORDER BY 1',AList);
end;


// Split the output of pg_get_triggerdef into the WHEN condition and the EXECUTE clause.
procedure ParseTriggerDefinition(const ADefinition : String; out AWhen, AAction : String);

Var
  lUpper : String;
  lStart,lWhen,lExecute,lClose : Integer;

begin
  AWhen:='';
  AAction:='';
  lUpper:=UpperCase(ADefinition);
  lStart:=Pos(' FOR EACH ',lUpper);
  if lStart=0 then
    lStart:=1;
  lWhen:=PosEx(' WHEN (',lUpper,lStart);
  lExecute:=PosEx(' EXECUTE ',lUpper,lStart);
  if (lWhen>0) and ((lExecute=0) or (lWhen<lExecute)) then
    begin
    lClose:=MatchingParen(ADefinition,lWhen+6);
    if lClose>0 then
      begin
      AWhen:=StripOuterParens(Copy(ADefinition,lWhen+6,lClose-lWhen-5));
      lExecute:=PosEx(' EXECUTE ',lUpper,lClose);
      end;
    end;
  if lExecute>0 then
    AAction:=Trim(Copy(ADefinition,lExecute+1,Length(ADefinition)-lExecute));
end;


function TSQLDBPostGreSQLDDEngine.ImportTriggers(ATriggers: TDDTriggerDefs; AList: TStrings;
  AUpdateExisting: Boolean): Integer;

Const
  TriggerTypeRow = 1;
  TriggerTypeBefore = 2;
  TriggerTypeInsert = 4;
  TriggerTypeDelete = 8;
  TriggerTypeUpdate = 16;
  TriggerTypeTruncate = 32;
  TriggerTypeInstead = 64;

Var
  Q : TSQLQuery;
  lTrigger : TDDTriggerDef;
  lName,lTable,lWhen,lAction : String;
  lType : Integer;
  lEvents : TDDTriggerEvents;

begin
  Result:=0;
  StampDictionary(ATriggers.DataDictionary);
  Q:=OpenQuery('SELECT t.tgname, c.relname, CAST(t.tgtype AS int) AS tgtype, CAST(t.tgenabled AS varchar(1)) AS tgenabled,'
    +' pg_get_triggerdef(t.oid, true) AS def,'
    +' array_to_string(ARRAY(SELECT a.attname FROM unnest(CAST(t.tgattr AS int2[])) WITH ORDINALITY AS k(attnum, n)'
    +' JOIN pg_attribute a ON a.attrelid = t.tgrelid AND a.attnum = k.attnum ORDER BY k.n), '';'') AS updatefields,'
    +' obj_description(t.oid, ''pg_trigger'') AS comment'
    +' FROM pg_trigger t JOIN pg_class c ON c.oid = t.tgrelid JOIN pg_namespace n ON n.oid = c.relnamespace'
    +' WHERE NOT t.tgisinternal'+SchemaCondition('n.nspname')
    +' ORDER BY n.nspname, c.relname, t.tgname',[]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('tgname').AsString;
      lTable:=Q.FieldByName('relname').AsString;
      lTrigger:=Nil;
      if AList.IndexOf(lName)>=0 then
        begin
        lTrigger:=ATriggers.FindTrigger(lName,lTable);
        if lTrigger=Nil then
          lTrigger:=ATriggers.AddTrigger(lName,lTable)
        else if not AUpdateExisting then
          lTrigger:=Nil;
        end;
      if Assigned(lTrigger) then
        begin
        lType:=Q.FieldByName('tgtype').AsInteger;
        if (lType and TriggerTypeInstead)<>0 then
          lTrigger.Timing:=trInsteadOf
        else if (lType and TriggerTypeBefore)<>0 then
          lTrigger.Timing:=trBefore
        else
          lTrigger.Timing:=trAfter;
        lEvents:=[];
        if (lType and TriggerTypeInsert)<>0 then
          Include(lEvents,teInsert);
        if (lType and TriggerTypeUpdate)<>0 then
          Include(lEvents,teUpdate);
        if (lType and TriggerTypeDelete)<>0 then
          Include(lEvents,teDelete);
        if (lType and TriggerTypeTruncate)<>0 then
          Include(lEvents,teTruncate);
        lTrigger.Events:=lEvents;
        lTrigger.ForEachRow:=(lType and TriggerTypeRow)<>0;
        lTrigger.Active:=Q.FieldByName('tgenabled').AsString<>'D';
        lTrigger.UpdateFields:=Q.FieldByName('updatefields').AsString;
        ParseTriggerDefinition(Q.FieldByName('def').AsString,lWhen,lAction);
        lTrigger.WhenClause:=lWhen;
        lTrigger.Body:=lAction;
        lTrigger.Position:=0;
        lTrigger.SourceDialect:=PQDialectName;
        if WithComments then
          lTrigger.Comment:=Q.FieldByName('comment').AsString;
        Inc(Result);
        end;
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBPostGreSQLDDEngine.GetProcedureList(AList: TStrings): Integer;

begin
  CheckServerInfo;
  Result:=GetNameList('SELECT DISTINCT p.proname FROM pg_proc p JOIN pg_namespace n ON n.oid = p.pronamespace'
                      +' WHERE '+ProKindColumn+' IN (''f'',''p'')'+SchemaCondition('n.nspname')
                      +ExtensionCondition('pg_proc','p.oid')+' ORDER BY 1',AList);
end;


procedure TSQLDBPostGreSQLDDEngine.ImportParams(AOid: Int64; AProc: TDDProcedureDef; const ADefaults: String);

Var
  Q : TSQLQuery;
  lParam : TDDProcedureParamDef;
  lDefaults : TStringList;
  lInputs : TFPList;
  lMode : String;
  lSize,lPrecision,I,lFirst : Integer;

begin
  AProc.Params.Clear;
  lDefaults:=TStringList.Create;
  lInputs:=TFPList.Create;
  try
    Q:=OpenQuery('SELECT COALESCE(p.proargnames[CAST(k.n AS int)], '''') AS argname,'
      +' CAST(COALESCE(p.proargmodes[CAST(k.n AS int)], ''i'') AS varchar(1)) AS argmode,'
      +' format_type(k.typ, NULL) AS argtype'
      +' FROM pg_proc p, unnest(COALESCE(p.proallargtypes, CAST(p.proargtypes AS oid[]))) WITH ORDINALITY AS k(typ, n)'
      +' WHERE p.oid = CAST(:procoid AS oid) ORDER BY k.n',[AOid]);
    try
      While not Q.EOF do
        begin
        lMode:=Q.FieldByName('argmode').AsString;
        if lMode<>'t' then
          begin
          lParam:=AProc.Params.AddParam(Q.FieldByName('argname').AsString);
          case lMode of
            'o' : lParam.Direction:=pdOut;
            'b' : lParam.Direction:=pdInOut;
          else
            lParam.Direction:=pdIn;
          end;
          lParam.DBTypeName:=Q.FieldByName('argtype').AsString;
          lParam.FieldType:=PQNativeTypeToFieldType(lParam.DBTypeName,lSize,lPrecision);
          lParam.Size:=lSize;
          lParam.Precision:=lPrecision;
          if lMode<>'o' then
            lInputs.Add(lParam);
          end;
        Q.Next;
        end;
    finally
      Q.Free;
    end;
    SplitTopLevel(ADefaults,lDefaults);
    lFirst:=lInputs.Count-lDefaults.Count;
    For I:=0 to lDefaults.Count-1 do
      if lFirst+I>=0 then
        TDDProcedureParamDef(lInputs[lFirst+I]).DefaultValue:=lDefaults[I];
  finally
    lInputs.Free;
    lDefaults.Free;
  end;
end;


function TSQLDBPostGreSQLDDEngine.ImportProcedures(AProcedures: TDDProcedureDefs; AList: TStrings;
  AUpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lProc : TDDProcedureDef;
  lDone,lSkipped : TStringList;
  lName,lSchema,lKey,lBody : String;
  lSize,lPrecision,I : Integer;
  lFound : Boolean;

begin
  Result:=0;
  StampDictionary(AProcedures.DataDictionary);
  if FServerVersionNum>=140000 then
    lBody:='CASE WHEN p.prosqlbody IS NULL THEN NULL ELSE pg_get_function_sqlbody(p.oid) END'
  else
    lBody:='CAST(NULL AS text)';
  lDone:=TStringList.Create;
  lSkipped:=TStringList.Create;
  try
    Q:=OpenQuery('SELECT CAST(p.oid AS int8) AS procoid, p.proname, n.nspname,'
      +' CAST('+ProKindColumn+' AS varchar(1)) AS kind, l.lanname, CAST(p.provolatile AS varchar(1)) AS volatile,'
      +' p.prosecdef, p.prosrc, '+lBody+' AS sqlbody, pg_get_function_result(p.oid) AS result,'
      +' pg_get_expr(p.proargdefaults, 0) AS defaults, obj_description(p.oid, ''pg_proc'') AS comment'
      +' FROM pg_proc p JOIN pg_namespace n ON n.oid = p.pronamespace JOIN pg_language l ON l.oid = p.prolang'
      +' WHERE '+ProKindColumn+' IN (''f'',''p'')'+SchemaCondition('n.nspname')+ExtensionCondition('pg_proc','p.oid')
      +' ORDER BY n.nspname, p.proname, p.oid',[]);
    try
      While not Q.EOF do
        begin
        lName:=Q.FieldByName('proname').AsString;
        lSchema:=Q.FieldByName('nspname').AsString;
        lKey:=lSchema+'.'+lName;
        if (AList.IndexOf(lName)>=0) and (lDone.IndexOf(lKey)<0) then
          begin
          lDone.Add(lKey);
          lFound:=False;
          For I:=AProcedures.Count-1 downto 0 do
            if SameText(AProcedures[I].ProcedureName,lName)
               and ((AProcedures[I].SchemaName='') or SameText(AProcedures[I].SchemaName,lSchema)) then
              begin
              lFound:=True;
              if AUpdateExisting then
                AProcedures[I].Free;
              end;
          if lFound and not AUpdateExisting then
            lSkipped.Add(lKey);
          end;
        if (AList.IndexOf(lName)>=0) and (lSkipped.IndexOf(lKey)<0) then
          begin
          lProc:=AProcedures.AddProcedure(lName,True);
          lProc.SchemaName:=lSchema;
          if Q.FieldByName('kind').AsString='p' then
            lProc.Kind:=pkProcedure
          else
            lProc.Kind:=pkFunction;
          lProc.Language:=Q.FieldByName('lanname').AsString;
          lProc.Deterministic:=Q.FieldByName('volatile').AsString='i';
          case Q.FieldByName('volatile').AsString of
            'i' : lProc.Volatility:=volImmutable;
            's' : lProc.Volatility:=volStable;
          else
            lProc.Volatility:=volDefault;
          end;
          if Q.FieldByName('prosecdef').AsBoolean then
            lProc.SQLSecurity:=sqsDefiner
          else
            lProc.SQLSecurity:=sqsDefault;
          if Q.FieldByName('sqlbody').IsNull then
            lProc.Body:=Q.FieldByName('prosrc').AsString
          else
            lProc.Body:=Q.FieldByName('sqlbody').AsString;
          lProc.ReturnType:=Q.FieldByName('result').AsString;
          if lProc.Kind=pkFunction then
            lProc.ReturnFieldType:=PQNativeTypeToFieldType(lProc.ReturnType,lSize,lPrecision)
          else
            lProc.ReturnFieldType:=ftUnknown;
          lProc.SourceDialect:=PQDialectName;
          if WithComments then
            lProc.Comment:=Q.FieldByName('comment').AsString;
          ImportParams(Q.FieldByName('procoid').AsLargeInt,lProc,Q.FieldByName('defaults').AsString);
          Inc(Result);
          end;
        Q.Next;
        end;
    finally
      Q.Free;
    end;
  finally
    lSkipped.Free;
    lDone.Free;
  end;
end;


// Privilege for an aclexplode privilege name; False for privileges outside the model.
function PQGrantPrivilege(const AName : String; out APrivilege : TDDGrantPrivilege) : Boolean;

begin
  Result:=True;
  case AName of
    'SELECT' : APrivilege:=gpSelect;
    'INSERT' : APrivilege:=gpInsert;
    'UPDATE' : APrivilege:=gpUpdate;
    'DELETE' : APrivilege:=gpDelete;
    'TRUNCATE' : APrivilege:=gpTruncate;
    'REFERENCES' : APrivilege:=gpReferences;
    'TRIGGER' : APrivilege:=gpTrigger;
    'EXECUTE' : APrivilege:=gpExecute;
    'USAGE' : APrivilege:=gpUsage;
    'CREATE' : APrivilege:=gpCreate;
  else
    Result:=False;
  end;
end;


// Text form of a privilege set, used as part of a lookup key.
function PrivilegesKey(APrivileges : TDDGrantPrivileges) : String;

Var
  P : TDDGrantPrivilege;

begin
  Result:='';
  For P in APrivileges do
    Result:=Result+IntToStr(Ord(P))+',';
end;


procedure TSQLDBPostGreSQLDDEngine.CollectGrants(AGrants: TDDGrantDefs);

Var
  Q : TSQLQuery;
  lKey,lLastKey,lKind,lGrantee,lPrivilege,lPublicSchema : String;
  lPrivileges : TDDGrantPrivileges;
  lMapped : TDDGrantPrivilege;
  lColumnGrants : TStringList;
  lKind0,lObjKind,lSchema,lObjName,lColName,lGrantee0 : String;
  lGrantable : Boolean;

  procedure Flush;

  Var
    lGrant : TDDGrantDef;
    lType : TObjectType;
    lColumnKey : String;
    I : Integer;

  begin
    if (lLastKey='') or (lPrivileges=[]) then
      Exit;
    case lKind0 of
      'p' : lType:=otProcedureDef;
      'n' : lType:=otSchemaDef;
    else
      case lObjKind of
        'v','m' : lType:=otViewDef;
        'S' : lType:=otSequenceDef;
      else
        lType:=otTable;
      end;
    end;
    lColumnKey:='';
    if lKind0='c' then
      begin
      lColumnKey:=lSchema+#1+lObjName+#1+lGrantee0+#1+BoolToStr(lGrantable,True)+#1+PrivilegesKey(lPrivileges);
      I:=lColumnGrants.IndexOf(lColumnKey);
      if I>=0 then
        begin
        lGrant:=TDDGrantDef(lColumnGrants.Objects[I]);
        lGrant.FieldNames:=lGrant.FieldNames+';'+lColName;
        Exit;
        end;
      end;
    if lType=otSchemaDef then
      lGrant:=AGrants.AddGrant(lType,lObjName,lGrantee0)
    else
      lGrant:=AGrants.AddGrant(lType,QualifiedName(lSchema,lObjName),lGrantee0);
    lGrant.Privileges:=lPrivileges;
    lGrant.WithGrantOption:=lGrantable;
    if lKind0='c' then
      begin
      lGrant.FieldNames:=lColName;
      lColumnGrants.AddObject(lColumnKey,lGrant);
      end;
  end;

begin
  CheckServerInfo;
  if ioSystemObjects in ImportOptions then
    lPublicSchema:=''
  else
    lPublicSchema:=' AND n.nspname <> ''public''';
  lColumnGrants:=TStringList.Create;
  try
    lColumnGrants.CaseSensitive:=True;
    Q:=OpenQuery('SELECT g.kind, g.objkind, g.nspname, g.objname, g.colname,'
      +' CAST(CASE WHEN g.granteeoid = 0 THEN ''PUBLIC'' ELSE pg_get_userbyid(g.granteeoid) END AS text) AS grantee,'
      +' g.privilege_type, g.is_grantable FROM ('
      +'SELECT CAST(''r'' AS text) AS kind, CAST(c.relkind AS text) AS objkind, CAST(n.nspname AS text) AS nspname,'
      +' CAST(c.relname AS text) AS objname, CAST('''' AS text) AS colname, a.grantee AS granteeoid,'
      +' CAST(a.privilege_type AS text) AS privilege_type, a.is_grantable, c.relowner AS ownerid, 0 AS colnum'
      +' FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace CROSS JOIN LATERAL aclexplode(c.relacl) a'
      +' WHERE c.relkind IN ('+RelKindGrants+')'+SchemaCondition('n.nspname')+ExtensionCondition('pg_class','c.oid')
      +' UNION ALL '
      +'SELECT ''c'', CAST(c.relkind AS text), CAST(n.nspname AS text), CAST(c.relname AS text),'
      +' CAST(att.attname AS text), a.grantee, CAST(a.privilege_type AS text), a.is_grantable, c.relowner, att.attnum'
      +' FROM pg_attribute att JOIN pg_class c ON c.oid = att.attrelid JOIN pg_namespace n ON n.oid = c.relnamespace'
      +' CROSS JOIN LATERAL aclexplode(att.attacl) a'
      +' WHERE att.attnum > 0 AND NOT att.attisdropped AND c.relkind IN ('+RelKindGrants+')'
      +SchemaCondition('n.nspname')+ExtensionCondition('pg_class','c.oid')
      +' UNION ALL '
      +'SELECT ''p'', CAST('+ProKindColumn+' AS text), CAST(n.nspname AS text), CAST(p.proname AS text),'
      +' CAST('''' AS text), a.grantee, CAST(a.privilege_type AS text), a.is_grantable, p.proowner, 0'
      +' FROM pg_proc p JOIN pg_namespace n ON n.oid = p.pronamespace CROSS JOIN LATERAL aclexplode(p.proacl) a'
      +' WHERE '+ProKindColumn+' IN (''f'',''p'')'+SchemaCondition('n.nspname')+ExtensionCondition('pg_proc','p.oid')
      +' UNION ALL '
      +'SELECT ''n'', ''n'', CAST(n.nspname AS text), CAST(n.nspname AS text), CAST('''' AS text),'
      +' a.grantee, CAST(a.privilege_type AS text), a.is_grantable, n.nspowner, 0'
      +' FROM pg_namespace n CROSS JOIN LATERAL aclexplode(n.nspacl) a'
      +' WHERE TRUE'+SchemaCondition('n.nspname')+lPublicSchema+ExtensionCondition('pg_namespace','n.oid')
      +') g WHERE g.granteeoid <> g.ownerid'
      +' ORDER BY 1, 3, 4, g.colnum, 5, 6, 8, 7',[]);
    try
      lLastKey:='';
      lPrivileges:=[];
      While not Q.EOF do
        begin
        lKind:=Q.FieldByName('kind').AsString;
        lGrantee:=Q.FieldByName('grantee').AsString;
        lPrivilege:=Q.FieldByName('privilege_type').AsString;
        if not (((not (ioSystemObjects in ImportOptions)) and AnsiStartsText('pg_',lGrantee))
                or ((lGrantee='PUBLIC') and (lKind='p') and (lPrivilege='EXECUTE'))) then
          begin
          lKey:=lKind+#1+Q.FieldByName('nspname').AsString+#1+Q.FieldByName('objname').AsString+#1
                +Q.FieldByName('colname').AsString+#1+lGrantee+#1+Q.FieldByName('is_grantable').AsString;
          if lKey<>lLastKey then
            begin
            Flush;
            lLastKey:=lKey;
            lPrivileges:=[];
            lKind0:=lKind;
            lObjKind:=Q.FieldByName('objkind').AsString;
            lSchema:=Q.FieldByName('nspname').AsString;
            lObjName:=Q.FieldByName('objname').AsString;
            lColName:=Q.FieldByName('colname').AsString;
            lGrantee0:=lGrantee;
            lGrantable:=Q.FieldByName('is_grantable').AsBoolean;
            end;
          if PQGrantPrivilege(lPrivilege,lMapped) then
            Include(lPrivileges,lMapped);
          end;
        Q.Next;
        end;
      Flush;
    finally
      Q.Free;
    end;
  finally
    lColumnGrants.Free;
  end;
end;


function TSQLDBPostGreSQLDDEngine.GetRoleList(AList: TStrings): Integer;

Var
  lGrants : TDDGrantDefs;
  I : Integer;

begin
  AList.Clear;
  lGrants:=TDDGrantDefs.Create;
  try
    CollectGrants(lGrants);
    For I:=0 to lGrants.Count-1 do
      if (lGrants[I].Grantee<>'PUBLIC') and (AList.IndexOf(lGrants[I].Grantee)<0) then
        AList.Add(lGrants[I].Grantee);
  finally
    lGrants.Free;
  end;
  Result:=AList.Count;
end;


function TSQLDBPostGreSQLDDEngine.ImportRoles(ARoles: TDDRoleDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lRole : TDDRoleDef;
  lName : String;

begin
  Result:=0;
  StampDictionary(ARoles.DataDictionary);
  Q:=OpenQuery('SELECT r.rolname, shobj_description(r.oid, ''pg_authid'') AS comment FROM pg_roles r ORDER BY 1',[]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('rolname').AsString;
      lRole:=Nil;
      if AList.IndexOf(lName)>=0 then
        begin
        lRole:=ARoles.FindRole(lName);
        if lRole=Nil then
          lRole:=ARoles.AddRole(lName)
        else if not AUpdateExisting then
          lRole:=Nil;
        end;
      if Assigned(lRole) then
        begin
        if WithComments then
          lRole.Comment:=Q.FieldByName('comment').AsString;
        Inc(Result);
        end;
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBPostGreSQLDDEngine.ImportGrants(AGrants: TDDGrantDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

Var
  lGrants : TDDGrantDefs;
  lSource,lTarget : TDDGrantDef;
  I,J : Integer;

begin
  Result:=0;
  StampDictionary(AGrants.DataDictionary);
  lGrants:=TDDGrantDefs.Create;
  try
    CollectGrants(lGrants);
    For I:=0 to lGrants.Count-1 do
      begin
      lSource:=lGrants[I];
      if Assigned(AList) and (AList.Count>0) and (AList.IndexOf(lSource.ObjectName)<0) then
        Continue;
      lTarget:=Nil;
      J:=0;
      While (lTarget=Nil) and (J<AGrants.Count) do
        begin
        if (AGrants[J].ObjectType=lSource.ObjectType) and SameText(AGrants[J].ObjectName,lSource.ObjectName)
           and SameText(AGrants[J].Grantee,lSource.Grantee) and SameText(AGrants[J].FieldNames,lSource.FieldNames)
           and (AGrants[J].WithGrantOption=lSource.WithGrantOption) then
          lTarget:=AGrants[J];
        Inc(J);
        end;
      if lTarget=Nil then
        lTarget:=AGrants.AddGrant(lSource.ObjectType,lSource.ObjectName,lSource.Grantee)
      else if not AUpdateExisting then
        Continue;
      lTarget.Assign(lSource);
      Inc(Result);
      end;
  finally
    lGrants.Free;
  end;
end;


function TSQLDBPostGreSQLDDEngine.GetSchemaList(AList: TStrings): Integer;

Var
  lPublic : String;

begin
  if ioSystemObjects in ImportOptions then
    lPublic:=''
  else
    lPublic:=' AND n.nspname <> ''public''';
  Result:=GetNameList('SELECT n.nspname FROM pg_namespace n WHERE TRUE'+SchemaCondition('n.nspname')+lPublic
                      +ExtensionCondition('pg_namespace','n.oid')+' ORDER BY 1',AList);
end;


function TSQLDBPostGreSQLDDEngine.ImportSchemas(ASchemas: TDDSchemaDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lSchema : TDDSchemaDef;
  lName : String;

begin
  Result:=0;
  StampDictionary(ASchemas.DataDictionary);
  Q:=OpenQuery('SELECT n.nspname, obj_description(n.oid, ''pg_namespace'') AS comment FROM pg_namespace n ORDER BY 1',[]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('nspname').AsString;
      lSchema:=Nil;
      if AList.IndexOf(lName)>=0 then
        begin
        lSchema:=ASchemas.FindSchema(lName);
        if lSchema=Nil then
          lSchema:=ASchemas.AddSchema(lName)
        else if not AUpdateExisting then
          lSchema:=Nil;
        end;
      if Assigned(lSchema) then
        begin
        if WithComments then
          lSchema.Comment:=Q.FieldByName('comment').AsString;
        Inc(Result);
        end;
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBPostGreSQLDDEngine.GetUserTypeList(AList: TStrings): Integer;

begin
  Result:=GetNameList('SELECT t.typname FROM pg_type t JOIN pg_namespace n ON n.oid = t.typnamespace'
                      +' WHERE (t.typtype = ''e'' OR (t.typtype = ''c'' AND EXISTS (SELECT 1 FROM pg_class rc'
                      +' WHERE rc.oid = t.typrelid AND rc.relkind = ''c'')))'
                      +SchemaCondition('n.nspname')+ExtensionCondition('pg_type','t.oid')
                      +' ORDER BY n.nspname, t.typname',AList);
end;


function TSQLDBPostGreSQLDDEngine.ImportUserTypes(AUserTypes: TDDUserTypeDefs; AList: TStrings;
  AUpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lType : TDDUserTypeDef;
  lName : String;
  lValues : TStringList;

begin
  Result:=0;
  StampDictionary(AUserTypes.DataDictionary);
  lValues:=TStringList.Create;
  try
    Q:=OpenQuery('SELECT t.typname, n.nspname, CAST(t.typtype AS varchar(1)) AS typtype,'
      +' CAST(t.typrelid AS int8) AS relid, obj_description(t.oid, ''pg_type'') AS comment,'
      +' array_to_string(ARRAY(SELECT e.enumlabel FROM pg_enum e WHERE e.enumtypid = t.oid'
      +' ORDER BY e.enumsortorder), chr(1)) AS enumvalues'
      +' FROM pg_type t JOIN pg_namespace n ON n.oid = t.typnamespace'
      +' WHERE (t.typtype = ''e'' OR (t.typtype = ''c'' AND EXISTS (SELECT 1 FROM pg_class rc'
      +' WHERE rc.oid = t.typrelid AND rc.relkind = ''c'')))'+SchemaCondition('n.nspname')
      +' ORDER BY n.nspname, t.typname',[]);
    try
      While not Q.EOF do
        begin
        lName:=Q.FieldByName('typname').AsString;
        lType:=Nil;
        if AList.IndexOf(lName)>=0 then
          begin
          lType:=AUserTypes.FindUserType(lName);
          if lType=Nil then
            lType:=AUserTypes.AddUserType(lName)
          else if not AUpdateExisting then
            lType:=Nil;
          end;
        if Assigned(lType) then
          begin
          lType.SchemaName:=Q.FieldByName('nspname').AsString;
          lType.Values.Clear;
          lType.Fields.Clear;
          if Q.FieldByName('typtype').AsString='e' then
            begin
            lType.Kind:=utEnum;
            SplitList(Q.FieldByName('enumvalues').AsString,ListSeparator,lValues);
            lType.Values.Assign(lValues);
            end
          else
            begin
            lType.Kind:=utComposite;
            ImportRelationFields(Q.FieldByName('relid').AsLargeInt,lType.Fields);
            end;
          if WithComments then
            lType.Comment:=Q.FieldByName('comment').AsString;
          Inc(Result);
          end;
        Q.Next;
        end;
    finally
      Q.Free;
    end;
  finally
    lValues.Free;
  end;
end;


initialization
  RegisterSQLDialect(PQDialectName,TFPDDPQSQLEngine);

finalization
  UnRegisterSQLDialect(PQDialectName);
end.
