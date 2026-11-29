{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2007 by Michael Van Canneyt, member of the
    Free Pascal development team

    MS-SQL Server Data Dictionary Engine Implementation.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit FPDDMSSQL;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, Data.Sqldb, Data.Dict.Base, Data.Dict.Sqldb, Data.Db;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, sqldb, fpdatadict, fpddsqldb, db;
{$ENDIF FPC_DOTTEDUNITS}

Type

  { TFPDDMSSQLEngine }

  // SQL generation for Microsoft SQL Server 2016 and later.
  TFPDDMSSQLEngine = Class(TFPDDSQLEngine)
  Private
    function TypeDeclaration(AFieldType : TFieldType; ASize, APrecision : Integer; const ADBTypeName : String;
      ADictionary : TFPDataDictionary) : String;
    function FieldDomain(FD : TDDFieldDef) : TDDDomainDef;
    function ParamTypeString(AParam : TDDProcedureParamDef) : String;
    function TableSchema(const ATableName : String; ADictionary : TFPDataDictionary) : String;
    function GrantObjectString(AGrant : TDDGrantDef) : String;
    function DropDefaultSQL(AField : TDDFieldDef) : String;
  Protected
    // True: tables and fields can have comments
    Function GetSupportsComments : Boolean; override;
    // False: SQL Server indexes computed columns, not expressions
    Function GetSupportsExpressionIndexes : Boolean; override;
    Procedure FillReservedWords(AList : TStrings); override;
    Function GetSupportsTransactionalDDL : Boolean; override;
    Function GetStatementTerminator : String; override;
    Function ObjectTypeSQL(AObjectType : TObjectType) : String; override;
    Function FieldDeclarationString(FD : TDDFieldDef) : String; override;
    // Type of a field: domain, user type, native type of an MSSQL dictionary or the mapped portable type
    Function FieldDataTypeString(FD : TDDFieldDef) : String; virtual;
  Public
    // Declaration of portable type ft in the dialect
    Function FieldTypeString(ft : TFieldType; ASize,APrecision : Integer) : String; override;
    // Registered dialect name: MSSQL
    Class Function DialectName : String; override;
    // Identifier in square brackets, doubling embedded closing brackets
    Function QuoteIdentifier(const AIdentifier : String) : String; override;
    // Map an SQL Server type declaration such as nvarchar(100) or numeric(12,4) to a portable type
    Function NativeTypeToFieldType(const ADBTypeName : String; out ASize, APrecision : Integer) : TFieldType; override;
    // CREATE TABLE; a primary key index with IndexMethod NONCLUSTERED gives a nonclustered key
    Function CreateCreateSQL(Fields,KeyFields : TFPDDFieldList) : String; override;
    // CREATE [UNIQUE] [CLUSTERED|NONCLUSTERED] INDEX with INCLUDE and WHERE; raises EDataDict for expression indexes
    Function CreateIndexSQL(Index : TDDIndexDef) : String; override;
    // ALTER TABLE ... ADD CONSTRAINT ... FOREIGN KEY with ON DELETE and ON UPDATE
    Function CreateForeignKeySQL(ForeignKey : TDDForeignKeyDef) : String; override;
    // CREATE SEQUENCE [AS type] with all options
    Function CreateSequenceSQL(Sequence : TDDSequenceDef) : String; override;
    // CREATE TYPE ... FROM: alias type for a domain
    Function CreateDomainSQL(Domain : TDDDomainDef) : String; override;
    // CREATE VIEW with WITH CHECK OPTION
    Function CreateViewSQL(AView : TDDViewDef) : String; override;
    // CREATE TRIGGER ... ON table AFTER|INSTEAD OF events AS body
    Function CreateTriggerSQL(ATrigger : TDDTriggerDef) : String; override;
    // CREATE PROCEDURE or CREATE FUNCTION with @ parameters
    Function CreateProcedureSQL(AProc : TDDProcedureDef) : String; override;
    // CREATE TYPE ... FROM for alias and enum types, CREATE TYPE ... AS TABLE for composite types
    Function CreateUserTypeSQL(AUserType : TDDUserTypeDef) : String; override;
    // Add, update or drop the MS_Description extended property; columns and constraints are named Table.Name
    Function CreateCommentSQL(AObjectType : TObjectType; const AObjectName, AComment : String) : String; override;
    // GRANT; ALTER ROLE ... ADD MEMBER for a role grant
    Function CreateGrantSQL(AGrant : TDDGrantDef) : String; override;
    // REVOKE; ALTER ROLE ... DROP MEMBER for a role grant
    Function RevokeGrantSQL(AGrant : TDDGrantDef) : String; override;
    // DROP INDEX ... ON table
    Function DropIndexSQL(AIndex : TDDIndexDef) : String; override;
    // DROP VIEW
    Function DropViewSQL(AView : TDDViewDef) : String; override;
    // DROP TRIGGER in the schema of its table
    Function DropTriggerSQL(ATrigger : TDDTriggerDef) : String; override;
    // DROP TYPE
    Function DropDomainSQL(ADomain : TDDDomainDef) : String; override;
    // DROP TYPE
    Function DropUserTypeSQL(AUserType : TDDUserTypeDef) : String; override;
    // ALTER TABLE ... DROP COLUMN, dropping the default constraint first
    Function DropFieldSQL(AField : TDDFieldDef) : String; override;
    // ALTER TABLE ... ALTER COLUMN with type and nullability
    Function AlterFieldTypeSQL(AField : TDDFieldDef) : String; override;
    // ALTER TABLE ... ALTER COLUMN with type and nullability
    Function AlterFieldNullSQL(AField : TDDFieldDef) : String; override;
    // Drop the default constraint of a field and add the new default
    Function AlterFieldDefaultSQL(AField : TDDFieldDef) : String; override;
    // EXEC sp_rename for a column
    Function RenameFieldSQL(AField : TDDFieldDef; const ANewName : String) : String; override;
    // EXEC sp_rename for a table
    Function RenameTableSQL(ATable : TDDTableDef; const ANewName : String) : String; override;
  end;

  { TSQLDBMSSQLDDEngine }

  // Import from the sys catalog views of SQL Server 2005 and later; Sybase connections get the generic import.
  TSQLDBMSSQLDDEngine = Class(TSQLDBDDEngine)
  Private
    FInfoConnection : TSQLConnection;
    FServerVersion : String;
    FServerMajor : Integer;
    FDefaultSchema : String;
    FDatabaseCollation : String;
    procedure CheckServerInfo;
    function OpenQuery(const ASQL : String; const AParams : Array of const) : TSQLQuery;
    function GetNameList(const ASQL : String; AList : TStrings) : Integer;
    function WithComments : Boolean;
    function ShippedCondition(const AColumn : String) : String;
    function QualifiedName(const ASchema, AName : String) : String;
    procedure StampDictionary(ADictionary : TFPDataDictionary);
    function FindObject(const ASchema, AName, ATypes : String; out AObjectID : Integer; out AFoundSchema : String) : Boolean;
    function TableObjectID(ATable : TDDTableDef) : Integer;
    function ImportColumns(AObjectID : Integer; AFields : TDDFieldDefs) : Integer;
    procedure ImportParams(AObjectID : Integer; AProc : TDDProcedureDef);
    procedure CollectGrants(AGrants : TDDGrantDefs);
  Protected
    // Version of the attached server, read once per connection; empty without a connection
    function GetServerVersion : String; override;
    Function CreateConnection(AConnectString  : String) : TSQLConnection; override;
  Public
    // Description shown in engine lists
    Class function Description : string; override;
    // Database type: Microsoft SQL Server
    Class function DBType : String; override;
    // Import capabilities, including constraints, views, routines, triggers, grants and comments
    Class function EngineCapabilities : TFPDDEngineCapabilities; override;
    // Name of the registered SQL dialect: MSSQL
    Class function SQLDialect : String; override;
    // True for a Sybase connection; the Import methods then use the generic sqldb import or import nothing
    Function IsSybase : Boolean;
    // Connect and execute MSSQLSessionOptions
    Function Connect(const AConnectString : String) : Boolean; override;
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
    // Names of the alias types
    Function GetDomainList(List : TStrings) : Integer; override;
    // Import the alias types named in List as domains
    Function ImportDomains(Domains : TDDDomainDefs; List : TStrings; UpdateExisting : Boolean) : Integer; override;
    // Names of the sequences
    Function GetSequenceList(List : TStrings) : Integer; override;
    // Import the sequences named in List
    Function ImportSequences(Sequences : TDDSequenceDefs; List : TStrings; UpdateExisting : Boolean) : Integer; override;
    // Names of the views
    Function GetViewList(AList : TStrings) : Integer; override;
    // Import the views named in AList
    Function ImportViews(AViews : TDDViewDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Names of the table and view triggers
    Function GetTriggerList(AList : TStrings) : Integer; override;
    // Import the triggers named in AList
    Function ImportTriggers(ATriggers : TDDTriggerDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Names of the procedures and SQL functions
    Function GetProcedureList(AList : TStrings) : Integer; override;
    // Import the procedures and functions named in AList
    Function ImportProcedures(AProcedures : TDDProcedureDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Names of the database roles that are not fixed roles
    Function GetRoleList(AList : TStrings) : Integer; override;
    // Import the roles named in AList
    Function ImportRoles(ARoles : TDDRoleDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Import the grants on tables, views, columns, routines, sequences, schemas and types
    Function ImportGrants(AGrants : TDDGrantDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Names of the user schemas
    Function GetSchemaList(AList : TStrings) : Integer; override;
    // Import the schemas named in AList
    Function ImportSchemas(ASchemas : TDDSchemaDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Names of the user-defined table types
    Function GetUserTypeList(AList : TStrings) : Integer; override;
    // Import the table types named in AList as composite user types
    Function ImportUserTypes(AUserTypes : TDDUserTypeDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Create the SQL Server dialect engine
    Function CreateSQLEngine : TFPDDSQLEngine; override;
  end;

Const
  // SET statement for the ANSI session options of filtered indexes, indexed views and computed column indexes
  MSSQLSessionOptions = 'SET ANSI_NULLS, ANSI_PADDING, ANSI_WARNINGS, ARITHABORT, CONCAT_NULL_YIELDS_NULL, QUOTED_IDENTIFIER ON';

// Map an SQL Server type declaration to a portable type; ASize is the length or scale, APrecision the precision
Function MSSQLNativeTypeToFieldType(const ADBTypeName : String; out ASize, APrecision : Integer) : TFieldType;
// Type declaration such as nvarchar(100) for a catalog type name with max_length, precision and scale
Function MSSQLTypeDeclaration(const ATypeName : String; AMaxLength, APrecision, AScale : Integer) : String;
// Split a module definition at the AS that starts its body; False if there is no such AS
Function MSSQLSplitModule(const ADefinition : String; out AHeader, ABody : String) : Boolean;

Procedure RegisterMSSQLDDEngine;
Procedure UnRegisterMSSQLDDEngine;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses Data.SqlDb.MsSql, System.StrUtils;
{$ELSE FPC_DOTTEDUNITS}
uses mssqlconn, strutils;
{$ENDIF FPC_DOTTEDUNITS}

Resourcestring
  SErrMSSQLTableNotFound = 'SQL Server table "%s" not found';
  SErrMSSQLExpressionIndex = 'SQL Server has no expression indexes: index "%s" cannot be created';

Const
  MSSQLDialectName = 'MSSQL';
  IdentChars = ['A'..'Z','a'..'z','0'..'9','_','@','#','$'];

Procedure RegisterMSSQLDDEngine;

begin
  RegisterDictionaryEngine(TSQLDBMSSQLDDEngine);
end;


Procedure UnRegisterMSSQLDDEngine;

begin
  UnRegisterDictionaryEngine(TSQLDBMSSQLDDEngine);
end;


{ ---------------------------------------------------------------------
  Text helpers
  ---------------------------------------------------------------------}

// Position after the quoted text or bracketed identifier starting at AStart.
function SkipQuoted(const S : String; AStart : Integer) : Integer;

Var
  lClose : Char;

begin
  if S[AStart]='[' then
    lClose:=']'
  else
    lClose:=S[AStart];
  Result:=AStart+1;
  While Result<=Length(S) do
    begin
    if S[Result]=lClose then
      begin
      if (Result<Length(S)) and (S[Result+1]=lClose) then
        Inc(Result)
      else
        Exit(Result+1);
      end;
    Inc(Result);
    end;
end;


// Position of the parenthesis closing the one at AStart, skipping quoted text; 0 if unbalanced.
function MatchingParen(const S : String; AStart : Integer) : Integer;

Var
  I,lDepth : Integer;

begin
  Result:=0;
  lDepth:=0;
  I:=AStart;
  While (Result=0) and (I<=Length(S)) do
    case S[I] of
      '''','"','[' :
        I:=SkipQuoted(S,I);
      '(' :
        begin
        Inc(lDepth);
        Inc(I);
        end;
      ')' :
        begin
        Dec(lDepth);
        if lDepth=0 then
          Result:=I;
        Inc(I);
        end;
    else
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


// Expression in parentheses, unless one pair already encloses all of it.
function BracketExpression(const S : String) : String;

begin
  Result:=Trim(S);
  if not ((Length(Result)>1) and (Result[1]='(') and (MatchingParen(Result,1)=Length(Result))) then
    Result:='('+Result+')';
end;


// Identifier without enclosing square brackets or double quotes.
function UnquoteName(const S : String) : String;

begin
  Result:=Trim(S);
  if (Length(Result)>1) and (Result[1]='[') and (Result[Length(Result)]=']') then
    Result:=StringReplace(Copy(Result,2,Length(Result)-2),']]',']',[rfReplaceAll])
  else if (Length(Result)>1) and (Result[1]='"') and (Result[Length(Result)]='"') then
    Result:=StringReplace(Copy(Result,2,Length(Result)-2),'""','"',[rfReplaceAll]);
end;


// Split a qualified name at its last dot outside brackets; False if there is no schema part.
function SplitSchemaName(const AName : String; out ASchema, AObject : String) : Boolean;

Var
  I,P : Integer;

begin
  P:=0;
  I:=1;
  While I<=Length(AName) do
    case AName[I] of
      '[','"' :
        I:=SkipQuoted(AName,I);
      '.' :
        begin
        P:=I;
        Inc(I);
        end;
    else
      Inc(I);
    end;
  Result:=P>0;
  if Result then
    begin
    ASchema:=UnquoteName(Copy(AName,1,P-1));
    AObject:=UnquoteName(Copy(AName,P+1,Length(AName)-P));
    end
  else
    begin
    ASchema:='';
    AObject:=UnquoteName(AName);
    end;
end;


// Split S at the commas that are not inside parentheses, brackets or quotes.
procedure SplitTopLevel(const S : String; AList : TStrings);

Var
  I,lDepth,lStart : Integer;

begin
  AList.Clear;
  if Trim(S)='' then
    Exit;
  lDepth:=0;
  lStart:=1;
  I:=1;
  While I<=Length(S) do
    case S[I] of
      '''','"','[' :
        I:=SkipQuoted(S,I);
      '(' :
        begin
        Inc(lDepth);
        Inc(I);
        end;
      ')' :
        begin
        Dec(lDepth);
        Inc(I);
        end;
      ',' :
        begin
        if lDepth=0 then
          begin
          AList.Add(Trim(Copy(S,lStart,I-lStart)));
          lStart:=I+1;
          end;
        Inc(I);
        end;
    else
      Inc(I);
    end;
  AList.Add(Trim(Copy(S,lStart,Length(S)-lStart+1)));
end;


// Replace the whole word AWord outside quoted text by AReplacement, ignoring case.
function ReplaceWord(const S, AWord, AReplacement : String) : String;

Var
  I,lStart : Integer;

begin
  Result:='';
  I:=1;
  While I<=Length(S) do
    case S[I] of
      '''','"','[' :
        begin
        lStart:=I;
        I:=SkipQuoted(S,I);
        Result:=Result+Copy(S,lStart,I-lStart);
        end;
      'A'..'Z','a'..'z','_' :
        begin
        lStart:=I;
        While (I<=Length(S)) and (S[I] in IdentChars) do
          Inc(I);
        if SameText(Copy(S,lStart,I-lStart),AWord) then
          Result:=Result+AReplacement
        else
          Result:=Result+Copy(S,lStart,I-lStart);
        end;
    else
      Result:=Result+S[I];
      Inc(I);
    end;
end;


// SQL Server unicode string literal.
function NString(const S : String) : String;

begin
  Result:='N'''+StringReplace(S,'''','''''',[rfReplaceAll])+'''';
end;


// Semicolon-separated names of an INCLUDE clause in an index definition; empty if there is none.
function IncludedColumns(const ASource : String) : String;

Var
  P,Q,I : Integer;
  lList : TStringList;

begin
  Result:='';
  P:=Pos(' INCLUDE (',UpperCase(ASource));
  if P=0 then
    Exit;
  P:=P+Length(' INCLUDE ');
  Q:=MatchingParen(ASource,P);
  if Q=0 then
    Exit;
  lList:=TStringList.Create;
  try
    SplitTopLevel(Copy(ASource,P+1,Q-P-1),lList);
    For I:=0 to lList.Count-1 do
      begin
      if Result<>'' then
        Result:=Result+';';
      Result:=Result+UnquoteName(lList[I]);
      end;
  finally
    lList.Free;
  end;
end;


function MSSQLSplitModule(const ADefinition : String; out AHeader, ABody : String) : Boolean;

Var
  I,L,lDepth,lStart : Integer;
  lWord,lPrevious : String;

begin
  Result:=False;
  AHeader:='';
  ABody:=Trim(ADefinition);
  L:=Length(ADefinition);
  I:=1;
  lDepth:=0;
  lPrevious:='';
  While I<=L do
    case ADefinition[I] of
      '''','"','[' :
        begin
        I:=SkipQuoted(ADefinition,I);
        lPrevious:='''';
        end;
      '-' :
        if (I<L) and (ADefinition[I+1]='-') then
          begin
          While (I<=L) and not (ADefinition[I] in [#10,#13]) do
            Inc(I);
          end
        else
          Inc(I);
      '/' :
        if (I<L) and (ADefinition[I+1]='*') then
          begin
          lStart:=PosEx('*/',ADefinition,I+2);
          if lStart=0 then
            I:=L+1
          else
            I:=lStart+2;
          end
        else
          Inc(I);
      '(' :
        begin
        Inc(lDepth);
        lPrevious:='(';
        Inc(I);
        end;
      ')' :
        begin
        Dec(lDepth);
        lPrevious:=')';
        Inc(I);
        end;
      'A'..'Z','a'..'z','_','@','#' :
        begin
        lStart:=I;
        While (I<=L) and (ADefinition[I] in IdentChars) do
          Inc(I);
        lWord:=Copy(ADefinition,lStart,I-lStart);
        if (lDepth=0) and SameText(lWord,'AS') and not ((lPrevious<>'') and (lPrevious[1]='@'))
           and not SameText(lPrevious,'EXECUTE') and not SameText(lPrevious,'EXEC') then
          begin
          AHeader:=Trim(Copy(ADefinition,1,lStart-1));
          ABody:=Trim(Copy(ADefinition,I,L-I+1));
          Exit(True);
          end;
        lPrevious:=lWord;
        end;
    else
      Inc(I);
    end;
end;


function MSSQLTypeDeclaration(const ATypeName: String; AMaxLength, APrecision, AScale: Integer): String;

begin
  Result:=LowerCase(ATypeName);
  case Result of
    'varchar','char','varbinary','binary' :
      if AMaxLength=-1 then
        Result:=Result+'(max)'
      else
        Result:=Result+'('+IntToStr(AMaxLength)+')';
    'nvarchar','nchar' :
      if AMaxLength=-1 then
        Result:=Result+'(max)'
      else
        Result:=Result+'('+IntToStr(AMaxLength div 2)+')';
    'numeric','decimal' :
      Result:=Result+'('+IntToStr(APrecision)+','+IntToStr(AScale)+')';
    'datetime2','time','datetimeoffset' :
      if AScale<>7 then
        Result:=Result+'('+IntToStr(AScale)+')';
    'float' :
      if APrecision<>53 then
        Result:=Result+'('+IntToStr(APrecision)+')';
  end;
end;


function MSSQLNativeTypeToFieldType(const ADBTypeName: String; out ASize, APrecision: Integer): TFieldType;

Var
  lName,lArgs : String;
  P,Q,lArg1,lArg2 : Integer;
  lMax : Boolean;

begin
  ASize:=0;
  APrecision:=0;
  lArg1:=0;
  lArg2:=0;
  lMax:=False;
  lName:=LowerCase(Trim(ADBTypeName));
  if Copy(lName,1,4)='sys.' then
    Delete(lName,1,4);
  P:=Pos('(',lName);
  if P>0 then
    begin
    Q:=Pos(')',lName);
    if Q<P then
      Q:=Length(lName)+1;
    lArgs:=Trim(Copy(lName,P+1,Q-P-1));
    lName:=Trim(Copy(lName,1,P-1));
    lMax:=(lArgs='max');
    Q:=Pos(',',lArgs);
    if Q>0 then
      begin
      lArg1:=StrToIntDef(Trim(Copy(lArgs,1,Q-1)),0);
      lArg2:=StrToIntDef(Trim(Copy(lArgs,Q+1,Length(lArgs)-Q)),0);
      end
    else
      lArg1:=StrToIntDef(lArgs,0);
    end;
  case lName of
    'bit' : Result:=ftBoolean;
    'tinyint' : Result:=ftByte;
    'smallint' : Result:=ftSmallint;
    'int','integer' : Result:=ftInteger;
    'bigint' : Result:=ftLargeint;
    'real' : Result:=ftSingle;
    'float' :
      if (lArg1>0) and (lArg1<=24) then
        Result:=ftSingle
      else
        Result:=ftFloat;
    'money','smallmoney' : Result:=ftCurrency;
    'numeric','decimal' :
      begin
      if P=0 then
        lArg1:=18;
      if lArg1>18 then
        Result:=ftFMTBcd
      else
        Result:=ftBCD;
      APrecision:=lArg1;
      ASize:=lArg2;
      end;
    'char','character' :
      begin
      Result:=ftFixedChar;
      ASize:=lArg1;
      end;
    'varchar','character varying' :
      if lMax then
        Result:=ftMemo
      else
        begin
        Result:=ftString;
        ASize:=lArg1;
        end;
    'nchar' :
      begin
      Result:=ftFixedWideChar;
      ASize:=lArg1;
      end;
    'nvarchar' :
      if lMax then
        Result:=ftWideMemo
      else
        begin
        Result:=ftWideString;
        ASize:=lArg1;
        end;
    'sysname' :
      begin
      Result:=ftWideString;
      ASize:=128;
      end;
    'text' : Result:=ftMemo;
    'ntext','xml' : Result:=ftWideMemo;
    'binary' :
      begin
      Result:=ftBytes;
      ASize:=lArg1;
      end;
    'varbinary' :
      if lMax then
        Result:=ftBlob
      else
        begin
        Result:=ftVarBytes;
        ASize:=lArg1;
        end;
    'image' : Result:=ftBlob;
    'timestamp','rowversion' :
      begin
      Result:=ftBytes;
      ASize:=8;
      end;
    'date' : Result:=ftDate;
    'time' : Result:=ftTime;
    'datetime','datetime2','smalldatetime','datetimeoffset' : Result:=ftDateTime;
    'uniqueidentifier' :
      begin
      Result:=ftGuid;
      ASize:=38;
      end;
    'sql_variant' : Result:=ftVariant;
  else
    Result:=ftUnknown;
  end;
end;


// True if a native type declaration maps to another portable type, size or precision than the model has.
function NativeTypeChanged(const ADBTypeName : String; AFieldType : TFieldType; ASize, APrecision : Integer) : Boolean;

Var
  lType : TFieldType;
  lSize,lPrecision : Integer;

begin
  lType:=MSSQLNativeTypeToFieldType(ADBTypeName,lSize,lPrecision);
  Result:=(lType<>ftUnknown) and ((lType<>AFieldType) or (lSize<>ASize) or (lPrecision<>APrecision));
end;


// Dictionary an item belongs to, Nil if unknown.
function ItemDictionary(AItem : TCollectionItem) : TFPDataDictionary;

Var
  lColl : TCollection;

begin
  Result:=Nil;
  if AItem=Nil then
    Exit;
  lColl:=AItem.Collection;
  if lColl is TDDTableCollection then
    Result:=TDDTableCollection(lColl).DataDictionary
  else if lColl is TDDProcedureParamDefs then
    begin
    if Assigned(TDDProcedureParamDefs(lColl).ProcedureDef) then
      Result:=ItemDictionary(TDDProcedureParamDefs(lColl).ProcedureDef);
    end
  else if lColl is TDDObjectDefs then
    Result:=TDDObjectDefs(lColl).DataDictionary
  else if lColl is TDDTableDefs then
    Result:=TDDTableDefs(lColl).DataDictionary
  else if lColl is TDDSequenceDefs then
    Result:=TDDSequenceDefs(lColl).DataDictionary
  else if lColl is TDDDomainDefs then
    Result:=TDDDomainDefs(lColl).DataDictionary;
end;


// True if the field gets an identity: an identity kind, or an auto-increment type without kind.
function IsIdentityField(FD : TDDFieldDef) : Boolean;

begin
  Result:=(FD.IdentityKind in [ikByDefault,ikAlways]) or ((FD.FieldType=ftAutoInc) and (FD.IdentityKind=ikNone));
end;


// Length of the longest value of an enum type, at least 1.
function EnumLength(AUserType : TDDUserTypeDef) : Integer;

Var
  I : Integer;

begin
  Result:=1;
  For I:=0 to AUserType.Values.Count-1 do
    if Length(AUserType.Values[I])>Result then
      Result:=Length(AUserType.Values[I]);
end;


{ ---------------------------------------------------------------------
  TFPDDMSSQLEngine
  ---------------------------------------------------------------------}

class function TFPDDMSSQLEngine.DialectName: String;

begin
  Result:=MSSQLDialectName;
end;


procedure TFPDDMSSQLEngine.FillReservedWords(AList: TStrings);

Const
  MSReservedWords : Array[0..184] of String = (
    'ADD','ALL','ALTER','AND','ANY','AS','ASC','AUTHORIZATION','BACKUP','BEGIN','BETWEEN','BREAK','BROWSE',
    'BULK','BY','CASCADE','CASE','CHECK','CHECKPOINT','CLOSE','CLUSTERED','COALESCE','COLLATE','COLUMN',
    'COMMIT','COMPUTE','CONSTRAINT','CONTAINS','CONTAINSTABLE','CONTINUE','CONVERT','CREATE','CROSS',
    'CURRENT','CURRENT_DATE','CURRENT_TIME','CURRENT_TIMESTAMP','CURRENT_USER','CURSOR','DATABASE','DBCC',
    'DEALLOCATE','DECLARE','DEFAULT','DELETE','DENY','DESC','DISK','DISTINCT','DISTRIBUTED','DOUBLE','DROP',
    'DUMP','ELSE','END','ERRLVL','ESCAPE','EXCEPT','EXEC','EXECUTE','EXISTS','EXIT','EXTERNAL','FETCH',
    'FILE','FILLFACTOR','FOR','FOREIGN','FREETEXT','FREETEXTTABLE','FROM','FULL','FUNCTION','GOTO','GRANT',
    'GROUP','HAVING','HOLDLOCK','IDENTITY','IDENTITY_INSERT','IDENTITYCOL','IF','IN','INDEX','INNER',
    'INSERT','INTERSECT','INTO','IS','JOIN','KEY','KILL','LEFT','LIKE','LINENO','LOAD','MERGE','NATIONAL',
    'NOCHECK','NONCLUSTERED','NOT','NULL','NULLIF','OF','OFF','OFFSETS','ON','OPEN','OPENDATASOURCE',
    'OPENQUERY','OPENROWSET','OPENXML','OPTION','OR','ORDER','OUTER','OVER','PERCENT','PIVOT','PLAN',
    'PRECISION','PRIMARY','PRINT','PROC','PROCEDURE','PUBLIC','RAISERROR','READ','READTEXT','RECONFIGURE',
    'REFERENCES','REPLICATION','RESTORE','RESTRICT','RETURN','REVERT','REVOKE','RIGHT','ROLLBACK',
    'ROWCOUNT','ROWGUIDCOL','RULE','SAVE','SCHEMA','SECURITYAUDIT','SELECT','SEMANTICKEYPHRASETABLE',
    'SEMANTICSIMILARITYDETAILSTABLE','SEMANTICSIMILARITYTABLE','SESSION_USER','SET','SETUSER','SHUTDOWN',
    'SOME','STATISTICS','SYSTEM_USER','TABLE','TABLESAMPLE','TEXTSIZE','THEN','TO','TOP','TRAN',
    'TRANSACTION','TRIGGER','TRUNCATE','TRY_CONVERT','TSEQUAL','UNION','UNIQUE','UNPIVOT','UPDATE',
    'UPDATETEXT','USE','USER','VALUES','VARYING','VIEW','WAITFOR','WHEN','WHERE','WHILE','WITH',
    'WITHIN','WRITETEXT');

Var
  S : String;

begin
  For S in MSReservedWords do
    AList.Add(S);
end;


function TFPDDMSSQLEngine.GetSupportsTransactionalDDL: Boolean;

begin
  Result:=True;
end;


function TFPDDMSSQLEngine.GetStatementTerminator: String;

begin
  Result:=LineEnding+'GO';
end;


function TFPDDMSSQLEngine.ObjectTypeSQL(AObjectType: TObjectType): String;

begin
  case AObjectType of
    otDomainDefs,otDomainDef : Result:='TYPE';
  else
    Result:=inherited ObjectTypeSQL(AObjectType);
  end;
end;


function TFPDDMSSQLEngine.QuoteIdentifier(const AIdentifier: String): String;

begin
  Result:='['+StringReplace(AIdentifier,']',']]',[rfReplaceAll])+']';
end;


function TFPDDMSSQLEngine.NativeTypeToFieldType(const ADBTypeName: String; out ASize, APrecision: Integer): TFieldType;

begin
  Result:=MSSQLNativeTypeToFieldType(ADBTypeName,ASize,APrecision);
end;


function TFPDDMSSQLEngine.GetSupportsComments: Boolean;

begin
  Result:=True;
end;


function TFPDDMSSQLEngine.GetSupportsExpressionIndexes: Boolean;

begin
  Result:=False;
end;


function TFPDDMSSQLEngine.FieldTypeString(ft: TFieldType; ASize, APrecision: Integer): String;

begin
  case ft of
    ftString :
      if (ASize>0) and (ASize<=8000) then
        Result:=Format('VARCHAR(%d)',[ASize])
      else
        Result:='VARCHAR(MAX)';
    ftWideString :
      if (ASize>0) and (ASize<=4000) then
        Result:=Format('NVARCHAR(%d)',[ASize])
      else
        Result:='NVARCHAR(MAX)';
    ftFixedChar :
      if ASize>0 then
        Result:=Format('CHAR(%d)',[ASize])
      else
        Result:='CHAR';
    ftFixedWideChar :
      if ASize>0 then
        Result:=Format('NCHAR(%d)',[ASize])
      else
        Result:='NCHAR';
    ftSmallint,ftShortint : Result:='SMALLINT';
    ftByte : Result:='TINYINT';
    ftWord,ftInteger,ftAutoInc : Result:='INT';
    ftLargeint,ftLongWord : Result:='BIGINT';
    ftBoolean : Result:='BIT';
    ftFloat,ftExtended : Result:='FLOAT';
    ftSingle : Result:='REAL';
    ftCurrency : Result:='MONEY';
    ftBCD,ftFMTBcd :
      if APrecision>0 then
        Result:=Format('NUMERIC(%d,%d)',[APrecision,ASize])
      else
        Result:='NUMERIC';
    ftDate : Result:='DATE';
    ftTime : Result:='TIME';
    ftDateTime,ftTimeStamp,ftOraTimeStamp : Result:='DATETIME2';
    ftBytes :
      if ASize>0 then
        Result:=Format('BINARY(%d)',[ASize])
      else
        Result:='BINARY';
    ftVarBytes :
      if (ASize>0) and (ASize<=8000) then
        Result:=Format('VARBINARY(%d)',[ASize])
      else
        Result:='VARBINARY(MAX)';
    ftBlob,ftGraphic,ftTypedBinary,ftOraBlob,ftParadoxOle,ftDBaseOle : Result:='VARBINARY(MAX)';
    ftMemo,ftFmtMemo,ftOraClob : Result:='VARCHAR(MAX)';
    ftWideMemo : Result:='NVARCHAR(MAX)';
    ftGuid : Result:='UNIQUEIDENTIFIER';
    ftVariant : Result:='SQL_VARIANT';
  else
    Result:=inherited FieldTypeString(ft,ASize,APrecision);
  end;
end;


function TFPDDMSSQLEngine.TypeDeclaration(AFieldType: TFieldType; ASize, APrecision: Integer;
  const ADBTypeName: String; ADictionary: TFPDataDictionary): String;

begin
  if (ADBTypeName<>'') and ((AFieldType=ftUnknown)
     or (UseNativeTypes(ADictionary) and not NativeTypeChanged(ADBTypeName,AFieldType,ASize,APrecision))) then
    Result:=ADBTypeName
  else
    Result:=FieldTypeString(AFieldType,ASize,APrecision);
end;


function TFPDDMSSQLEngine.FieldDomain(FD: TDDFieldDef): TDDDomainDef;

Var
  DD : TFPDataDictionary;

begin
  Result:=Nil;
  if FD.DomainName='' then
    Exit;
  Result:=FD.Domain;
  DD:=FD.DataDictionary;
  if (Result=Nil) and Assigned(DD) then
    Result:=DD.Domains.FindDomain(FD.DomainName);
end;


function TFPDDMSSQLEngine.FieldDataTypeString(FD: TDDFieldDef): String;

Var
  D : TDDDomainDef;
  UT : TDDUserTypeDef;

begin
  if FD.DomainName<>'' then
    begin
    D:=FieldDomain(FD);
    if Assigned(D) then
      Result:=QualifiedName(D.SchemaName,D.DomainName)
    else
      Result:=QualifiedNameString(FD.DomainName);
    Exit;
    end;
  UT:=FieldUserType(FD);
  if Assigned(UT) and (UT.Kind in [utEnum,utAlias]) then
    Result:=QualifiedName(UT.SchemaName,UT.TypeName)
  else
    Result:=TypeDeclaration(FD.FieldType,FD.Size,FD.Precision,FD.DBTypeName,FD.DataDictionary);
end;


function TFPDDMSSQLEngine.FieldDeclarationString(FD: TDDFieldDef): String;

Var
  D : TDDDomainDef;
  UT : TDDUserTypeDef;
  lChecks : String;
  lStart,lIncrement : Int64;
  I : Integer;

begin
  Result:=FieldNameString(FD);
  if FD.ComputedExpression<>'' then
    begin
    Result:=Result+' AS '+BracketExpression(FD.ComputedExpression);
    if FD.ComputedStored then
      begin
      Result:=Result+' PERSISTED';
      if FD.Required then
        Result:=Result+' NOT NULL';
      end;
    Exit;
    end;
  D:=FieldDomain(FD);
  UT:=FieldUserType(FD);
  Result:=Result+' '+FieldDataTypeString(FD);
  if FD.Collation<>'' then
    Result:=Result+' COLLATE '+FD.Collation;
  if IsIdentityField(FD) then
    begin
    lStart:=FD.IdentityStart;
    lIncrement:=FD.IdentityIncrement;
    if lStart=0 then
      lStart:=1;
    if lIncrement=0 then
      lIncrement:=1;
    Result:=Result+Format(' IDENTITY(%d,%d)',[lStart,lIncrement]);
    end
  else if FD.DBDefault<>'' then
    Result:=Result+' DEFAULT '+FD.DBDefault
  else if (FD.IdentityKind=ikSequenceTrigger) and (FD.SequenceName<>'') then
    Result:=Result+' DEFAULT NEXT VALUE FOR '+QualifiedNameString(FD.SequenceName)
  else if Assigned(D) and (D.DefaultExpression<>'') then
    Result:=Result+' DEFAULT '+D.DefaultExpression;
  if FD.Required then
    Result:=Result+' NOT NULL'
  else if not ((Assigned(D) and D.Required) or IsIdentityField(FD)) then
    Result:=Result+' NULL';
  lChecks:='';
  if Trim(FD.Constraint)<>'' then
    lChecks:=lChecks+' CHECK '+BracketExpression(FD.Constraint);
  if Assigned(D) and (Trim(D.CheckConstraint)<>'') then
    lChecks:=lChecks+' CHECK '+BracketExpression(ReplaceWord(D.CheckConstraint,'VALUE',FieldNameString(FD)));
  if Assigned(UT) and (UT.Kind=utEnum) and (UT.Values.Count>0) then
    begin
    lChecks:=lChecks+' CHECK ('+FieldNameString(FD)+' IN (';
    For I:=0 to UT.Values.Count-1 do
      begin
      if I>0 then
        lChecks:=lChecks+', ';
      lChecks:=lChecks+QuoteString(UT.Values[I]);
      end;
    lChecks:=lChecks+'))';
    end;
  Result:=Result+lChecks;
end;


function TFPDDMSSQLEngine.CreateCreateSQL(Fields, KeyFields: TFPDDFieldList): String;

Var
  lIndex : TDDIndexDef;
  P : Integer;

begin
  Result:=inherited CreateCreateSQL(Fields,KeyFields);
  if not (Assigned(KeyFields) and (KeyFields.Count>0)) then
    Exit;
  lIndex:=TableDef.PrimaryIndexDef;
  if Assigned(lIndex) and SameText(lIndex.IndexMethod,'NONCLUSTERED') then
    begin
    P:=Pos(' PRIMARY KEY (',Result);
    if P>0 then
      Insert(' NONCLUSTERED',Result,P+Length(' PRIMARY KEY'));
    end;
end;


function TFPDDMSSQLEngine.CreateIndexSQL(Index: TDDIndexDef): String;

Var
  lFields,lDesc : TStringList;
  lColumns,lInclude : String;
  I : Integer;
  lAllDesc : Boolean;

begin
  if (ixExpression in Index.Options) or ((Index.Expression<>'') and (Trim(Index.Fields)='')) then
    Raise EDataDict.CreateFmt(SErrMSSQLExpressionIndex,[Index.IndexName]);
  lColumns:='';
  lFields:=TStringList.Create;
  lDesc:=TStringList.Create;
  try
    lFields.StrictDelimiter:=True;
    lFields.Delimiter:=';';
    lFields.DelimitedText:=Index.Fields;
    lDesc.StrictDelimiter:=True;
    lDesc.Delimiter:=';';
    lDesc.DelimitedText:=Index.DescFields;
    lDesc.CaseSensitive:=False;
    lAllDesc:=(ixDescending in Index.Options) and (Trim(Index.DescFields)='');
    For I:=0 to lFields.Count-1 do
      if Trim(lFields[I])<>'' then
        begin
        if lColumns<>'' then
          lColumns:=lColumns+', ';
        lColumns:=lColumns+IdentifierString(Trim(lFields[I]));
        if lAllDesc or (lDesc.IndexOf(Trim(lFields[I]))<>-1) then
          lColumns:=lColumns+' DESC';
        end;
  finally
    lDesc.Free;
    lFields.Free;
  end;
  Result:='CREATE ';
  if ixUnique in Index.Options then
    Result:=Result+'UNIQUE ';
  if Index.IndexMethod<>'' then
    Result:=Result+UpperCase(Index.IndexMethod)+' ';
  Result:=Result+'INDEX '+IdentifierString(Index.IndexName)+' ON '+ObjectTableReference(Index)+' ('+lColumns+')';
  lInclude:=Index.IncludedFields;
  if lInclude='' then
    lInclude:=IncludedColumns(Index.Source);
  if lInclude<>'' then
    Result:=Result+' INCLUDE ('+NameListString(lInclude)+')';
  if Trim(Index.WhereClause)<>'' then
    Result:=Result+' WHERE '+Trim(Index.WhereClause);
end;


// SQL text of a referential action, empty for no clause.
function ForeignKeyActionString(AAction : TDDForeignKeyAction) : String;

begin
  case AAction of
    faNoAction,faRestrict : Result:='NO ACTION';
    faCascade : Result:='CASCADE';
    faSetNull : Result:='SET NULL';
    faSetDefault : Result:='SET DEFAULT';
  else
    Result:='';
  end;
end;


function TFPDDMSSQLEngine.CreateForeignKeySQL(ForeignKey: TDDForeignKeyDef): String;

Var
  S : String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(ForeignKey)+' ADD CONSTRAINT '+IdentifierString(ForeignKey.KeyName)
          +' FOREIGN KEY ('+NameListString(ForeignKey.KeyFields)+') REFERENCES '
          +TableReference(ForeignKey.ReferencesTable,ItemDictionary(ForeignKey));
  if Trim(ForeignKey.ReferencedFields)<>'' then
    Result:=Result+' ('+NameListString(ForeignKey.ReferencedFields)+')';
  S:=ForeignKeyActionString(ForeignKey.OnDelete);
  if S<>'' then
    Result:=Result+' ON DELETE '+S;
  S:=ForeignKeyActionString(ForeignKey.OnUpdate);
  if S<>'' then
    Result:=Result+' ON UPDATE '+S;
end;


function TFPDDMSSQLEngine.CreateSequenceSQL(Sequence: TDDSequenceDef): String;

begin
  Result:='CREATE SEQUENCE '+QualifiedName(Sequence.SchemaName,Sequence.SequenceName);
  case Sequence.DataType of
    ftUnknown : ;
    ftBCD,ftFMTBcd : Result:=Result+' AS DECIMAL(38,0)';
  else
    Result:=Result+' AS '+FieldTypeString(Sequence.DataType,0,0);
  end;
  if Sequence.StartValue<>0 then
    Result:=Result+' START WITH '+IntToStr(Sequence.StartValue)
  else if (Sequence.MinValue=0) and (Sequence.Increment>=0) then
    Result:=Result+' START WITH 1';
  if Sequence.Increment<>0 then
    Result:=Result+' INCREMENT BY '+IntToStr(Sequence.Increment);
  if Sequence.MinValue<>0 then
    Result:=Result+' MINVALUE '+IntToStr(Sequence.MinValue);
  if Sequence.MaxValue<>0 then
    Result:=Result+' MAXVALUE '+IntToStr(Sequence.MaxValue);
  if Sequence.Cycle then
    Result:=Result+' CYCLE';
  if Sequence.CacheSize=1 then
    Result:=Result+' NO CACHE'
  else if Sequence.CacheSize>1 then
    Result:=Result+' CACHE '+IntToStr(Sequence.CacheSize);
end;


function TFPDDMSSQLEngine.CreateDomainSQL(Domain: TDDDomainDef): String;

begin
  Result:='CREATE TYPE '+QualifiedName(Domain.SchemaName,Domain.DomainName)+' FROM '
          +TypeDeclaration(Domain.FieldType,Domain.Size,Domain.Precision,Domain.DBTypeName,ItemDictionary(Domain));
  if Domain.Required then
    Result:=Result+' NOT NULL';
end;


function TFPDDMSSQLEngine.CreateViewSQL(AView: TDDViewDef): String;

begin
  Result:='CREATE VIEW '+QualifiedName(AView.SchemaName,AView.ViewName);
  if AView.ColumnNames<>'' then
    Result:=Result+' ('+NameListString(AView.ColumnNames)+')';
  Result:=Result+' AS'+LineEnding+AView.Source;
  if AView.CheckOption<>vcNone then
    Result:=Result+LineEnding+'WITH CHECK OPTION';
end;


function TFPDDMSSQLEngine.TableSchema(const ATableName: String; ADictionary: TFPDataDictionary): String;

Var
  lName : String;
  TD : TDDTableDef;

begin
  if SplitSchemaName(ATableName,Result,lName) then
    Exit;
  TD:=Nil;
  if Assigned(ADictionary) then
    TD:=ADictionary.Tables.FindTable(ATableName);
  if Assigned(TD) then
    Result:=TD.SchemaName
  else
    Result:='';
end;


function TFPDDMSSQLEngine.CreateTriggerSQL(ATrigger: TDDTriggerDef): String;

Const
  EventNames : Array[teInsert..teDelete] of String = ('INSERT','UPDATE','DELETE');

Var
  E : TDDTriggerEvent;
  lEvents : String;
  lDictionary : TFPDataDictionary;

begin
  lEvents:='';
  For E in ATrigger.Events do
    if E<=teDelete then
      begin
      if lEvents<>'' then
        lEvents:=lEvents+', ';
      lEvents:=lEvents+EventNames[E];
      end;
  lDictionary:=ItemDictionary(ATrigger);
  Result:='CREATE TRIGGER '+QualifiedName(TableSchema(ATrigger.TableName,lDictionary),ATrigger.TriggerName)
          +' ON '+TableReference(ATrigger.TableName,lDictionary);
  if ATrigger.Timing=trInsteadOf then
    Result:=Result+' INSTEAD OF '
  else
    Result:=Result+' AFTER ';
  Result:=Result+lEvents+LineEnding+'AS'+LineEnding+ATrigger.Body;
end;


function TFPDDMSSQLEngine.ParamTypeString(AParam: TDDProcedureParamDef): String;

begin
  Result:=TypeDeclaration(AParam.FieldType,AParam.Size,AParam.Precision,AParam.DBTypeName,ItemDictionary(AParam));
end;


function TFPDDMSSQLEngine.CreateProcedureSQL(AProc: TDDProcedureDef): String;

Var
  I : Integer;
  P : TDDProcedureParamDef;
  lParams,lName,lReturn : String;

begin
  lParams:='';
  For I:=0 to AProc.Params.Count-1 do
    begin
    P:=AProc.Params[I];
    if P.Direction=pdResult then
      Continue;
    if lParams<>'' then
      lParams:=lParams+', ';
    lName:=P.ParamName;
    if (lName='') or (lName[1]<>'@') then
      lName:='@'+lName;
    lParams:=lParams+lName+' '+ParamTypeString(P);
    if P.DefaultValue<>'' then
      lParams:=lParams+' = '+P.DefaultValue;
    if P.Direction in [pdOut,pdInOut] then
      lParams:=lParams+' OUTPUT';
    end;
  if AProc.Kind=pkFunction then
    begin
    if (AProc.ReturnType<>'')
       and ((AProc.ReturnFieldType=ftUnknown) or UseNativeTypes(ItemDictionary(AProc))) then
      lReturn:=AProc.ReturnType
    else
      lReturn:=FieldTypeString(AProc.ReturnFieldType,0,0);
    Result:='CREATE FUNCTION '+QualifiedName(AProc.SchemaName,AProc.ProcedureName)+' ('+lParams+')'
            +LineEnding+'RETURNS '+lReturn;
    end
  else
    begin
    Result:='CREATE PROCEDURE '+QualifiedName(AProc.SchemaName,AProc.ProcedureName);
    if lParams<>'' then
      Result:=Result+' '+lParams;
    end;
  Result:=Result+LineEnding+'AS'+LineEnding+AProc.Body;
end;


function TFPDDMSSQLEngine.CreateUserTypeSQL(AUserType: TDDUserTypeDef): String;

Var
  I : Integer;
  F : TDDFieldDef;
  lName : String;

begin
  lName:=QualifiedName(AUserType.SchemaName,AUserType.TypeName);
  case AUserType.Kind of
    utEnum :
      Result:='CREATE TYPE '+lName+' FROM '+FieldTypeString(ftString,EnumLength(AUserType),0);
    utAlias :
      Result:='CREATE TYPE '+lName+' FROM '+TypeDeclaration(AUserType.FieldType,AUserType.Size,AUserType.Precision,
                                                            AUserType.DBTypeName,ItemDictionary(AUserType));
    utComposite :
      begin
      Result:='CREATE TYPE '+lName+' AS TABLE (';
      For I:=0 to AUserType.Fields.Count-1 do
        begin
        F:=AUserType.Fields[I];
        if I>0 then
          Result:=Result+', ';
        Result:=Result+FieldNameString(F)+' '
                +TypeDeclaration(F.FieldType,F.Size,F.Precision,F.DBTypeName,ItemDictionary(AUserType));
        if F.Required then
          Result:=Result+' NOT NULL'
        else
          Result:=Result+' NULL';
        end;
      Result:=Result+')';
      end;
  end;
end;


function TFPDDMSSQLEngine.CreateCommentSQL(AObjectType: TObjectType; const AObjectName, AComment: String): String;

Var
  lParts : TStringList;
  lSchema,lLevel1Type,lLevel1,lLevel2Type,lLevel2,lPrefix,lArgs,lList : String;
  lMember : Boolean;
  I,P : Integer;

begin
  Result:='';
  lParts:=TStringList.Create;
  try
    I:=1;
    P:=1;
    While I<=Length(AObjectName) do
      case AObjectName[I] of
        '[','"' :
          I:=SkipQuoted(AObjectName,I);
        '.' :
          begin
          lParts.Add(UnquoteName(Copy(AObjectName,P,I-P)));
          Inc(I);
          P:=I;
          end;
      else
        Inc(I);
      end;
    lParts.Add(UnquoteName(Copy(AObjectName,P,Length(AObjectName)-P+1)));
    lMember:=AObjectType in [otField,otCheckConstraintDef,otUniqueConstraintDef,otForeignKeyDef];
    lLevel1Type:='';
    lLevel2Type:='';
    lLevel2:='';
    lPrefix:='';
    if AObjectType=otSchemaDef then
      lSchema:=lParts[lParts.Count-1]
    else
      begin
      if lMember then
        begin
        if lParts.Count<2 then
          Exit;
        lLevel2:=lParts[lParts.Count-1];
        lParts.Delete(lParts.Count-1);
        if AObjectType=otField then
          lLevel2Type:='N''COLUMN'''
        else
          lLevel2Type:='N''CONSTRAINT''';
        end;
      lLevel1:=lParts[lParts.Count-1];
      if lParts.Count>1 then
        lSchema:=lParts[lParts.Count-2]
      else
        lSchema:='dbo';
      case AObjectType of
        otTable,otField,otCheckConstraintDef,otUniqueConstraintDef,otForeignKeyDef : lLevel1Type:='N''TABLE''';
        otViewDef : lLevel1Type:='N''VIEW''';
        otSequenceDef : lLevel1Type:='N''SEQUENCE''';
        otDomainDef,otUserTypeDef : lLevel1Type:='N''TYPE''';
        otProcedureDef :
          begin
          lLevel1Type:='@dd_type';
          lPrefix:='DECLARE @dd_type varchar(128) = CASE WHEN OBJECTPROPERTY(OBJECT_ID('
                   +NString(QuoteIdentifier(lSchema)+'.'+QuoteIdentifier(lLevel1))
                   +'), ''IsProcedure'') = 1 THEN ''PROCEDURE'' ELSE ''FUNCTION'' END;'+LineEnding;
          end;
      else
        Exit;
      end;
      end;
    lArgs:='@level0type = N''SCHEMA'', @level0name = '+NString(lSchema);
    lList:='N''SCHEMA'', '+NString(lSchema);
    if lLevel1Type<>'' then
      begin
      lArgs:=lArgs+', @level1type = '+lLevel1Type+', @level1name = '+NString(lLevel1);
      lList:=lList+', '+lLevel1Type+', '+NString(lLevel1);
      end
    else
      lList:=lList+', NULL, NULL';
    if lLevel2Type<>'' then
      begin
      lArgs:=lArgs+', @level2type = '+lLevel2Type+', @level2name = '+NString(lLevel2);
      lList:=lList+', '+lLevel2Type+', '+NString(lLevel2);
      end
    else
      lList:=lList+', NULL, NULL';
    Result:=lPrefix+'IF EXISTS (SELECT 1 FROM sys.fn_listextendedproperty(N''MS_Description'', '+lList+'))'
            +LineEnding+'  EXEC sys.';
    if AComment='' then
      Result:=Result+'sp_dropextendedproperty @name = N''MS_Description'', '+lArgs
    else
      begin
      lArgs:='@name = N''MS_Description'', @value = '+NString(AComment)+', '+lArgs;
      Result:=Result+'sp_updateextendedproperty '+lArgs+LineEnding+'ELSE'+LineEnding
              +'  EXEC sys.sp_addextendedproperty '+lArgs;
      end;
  finally
    lParts.Free;
  end;
end;


// Comma-separated SQL Server names of the privileges of a grant; CONTROL for the empty set.
function PrivilegesString(AGrant : TDDGrantDef) : String;

Const
  PrivilegeNames : Array[TDDGrantPrivilege] of String = ('SELECT','INSERT','UPDATE','DELETE',
    'REFERENCES','EXECUTE','','','','','ALTER','');

Var
  P : TDDGrantPrivilege;

begin
  Result:='';
  For P in AGrant.Privileges do
    if PrivilegeNames[P]<>'' then
      begin
      if Result<>'' then
        Result:=Result+', ';
      Result:=Result+PrivilegeNames[P];
      end;
  if AGrant.Privileges=[] then
    Result:='CONTROL';
end;


function TFPDDMSSQLEngine.GrantObjectString(AGrant: TDDGrantDef): String;

Var
  DD : TFPDataDictionary;
  lSchema,lName : String;

begin
  DD:=ItemDictionary(AGrant);
  if AGrant.ObjectType in [otSchemaDefs,otSchemaDef] then
    Exit('SCHEMA::'+IdentifierString(AGrant.ObjectName));
  if not SplitSchemaName(AGrant.ObjectName,lSchema,lName) and Assigned(DD) then
    case AGrant.ObjectType of
      otTables,otTable :
        if Assigned(DD.Tables.FindTable(lName)) then
          lSchema:=DD.Tables.FindTable(lName).SchemaName;
      otViewDefs,otViewDef :
        if Assigned(DD.Views.FindView(lName)) then
          lSchema:=DD.Views.FindView(lName).SchemaName;
      otProcedureDefs,otProcedureDef :
        if Assigned(DD.Procedures.FindProcedure(lName)) then
          lSchema:=DD.Procedures.FindProcedure(lName).SchemaName;
      otSequenceDefs,otSequenceDef :
        if Assigned(DD.Sequences.FindSequence(lName)) then
          lSchema:=DD.Sequences.FindSequence(lName).SchemaName;
      otDomainDefs,otDomainDef :
        if Assigned(DD.Domains.FindDomain(lName)) then
          lSchema:=DD.Domains.FindDomain(lName).SchemaName;
      otUserTypeDefs,otUserTypeDef :
        if Assigned(DD.UserTypes.FindUserType(lName)) then
          lSchema:=DD.UserTypes.FindUserType(lName).SchemaName;
    else
      ;
    end;
  Result:=QualifiedName(lSchema,lName);
  if AGrant.ObjectType in [otDomainDefs,otDomainDef,otUserTypeDefs,otUserTypeDef] then
    Result:='TYPE::'+Result;
end;


function TFPDDMSSQLEngine.CreateGrantSQL(AGrant: TDDGrantDef): String;

Var
  lPrivileges : String;

begin
  if AGrant.ObjectType=otRoleDef then
    Exit('ALTER ROLE '+IdentifierString(AGrant.ObjectName)+' ADD MEMBER '+IdentifierString(AGrant.Grantee));
  lPrivileges:=PrivilegesString(AGrant);
  if lPrivileges='' then
    Exit('');
  Result:='GRANT '+lPrivileges+' ON '+GrantObjectString(AGrant);
  if AGrant.FieldNames<>'' then
    Result:=Result+' ('+NameListString(AGrant.FieldNames)+')';
  Result:=Result+' TO '+IdentifierString(AGrant.Grantee);
  if AGrant.WithGrantOption then
    Result:=Result+' WITH GRANT OPTION';
end;


function TFPDDMSSQLEngine.RevokeGrantSQL(AGrant: TDDGrantDef): String;

Var
  lPrivileges : String;

begin
  if AGrant.ObjectType=otRoleDef then
    Exit('ALTER ROLE '+IdentifierString(AGrant.ObjectName)+' DROP MEMBER '+IdentifierString(AGrant.Grantee));
  lPrivileges:=PrivilegesString(AGrant);
  if lPrivileges='' then
    Exit('');
  Result:='REVOKE '+lPrivileges+' ON '+GrantObjectString(AGrant);
  if AGrant.FieldNames<>'' then
    Result:=Result+' ('+NameListString(AGrant.FieldNames)+')';
  Result:=Result+' FROM '+IdentifierString(AGrant.Grantee);
  if AGrant.WithGrantOption then
    Result:=Result+' CASCADE';
end;


function TFPDDMSSQLEngine.DropIndexSQL(AIndex: TDDIndexDef): String;

begin
  Result:='DROP INDEX '+IdentifierString(AIndex.IndexName)+' ON '+ObjectTableReference(AIndex);
end;


function TFPDDMSSQLEngine.DropViewSQL(AView: TDDViewDef): String;

begin
  Result:='DROP VIEW '+QualifiedName(AView.SchemaName,AView.ViewName);
end;


function TFPDDMSSQLEngine.DropTriggerSQL(ATrigger: TDDTriggerDef): String;

begin
  Result:='DROP TRIGGER '+QualifiedName(TableSchema(ATrigger.TableName,ItemDictionary(ATrigger)),ATrigger.TriggerName);
end;


function TFPDDMSSQLEngine.DropDomainSQL(ADomain: TDDDomainDef): String;

begin
  Result:='DROP TYPE '+QualifiedName(ADomain.SchemaName,ADomain.DomainName);
end;


function TFPDDMSSQLEngine.DropUserTypeSQL(AUserType: TDDUserTypeDef): String;

begin
  Result:='DROP TYPE '+QualifiedName(AUserType.SchemaName,AUserType.TypeName);
end;


function TFPDDMSSQLEngine.DropDefaultSQL(AField: TDDFieldDef): String;

Var
  lTable : String;

begin
  lTable:=ObjectTableReference(AField);
  Result:='DECLARE @dd_default sysname;'+LineEnding
          +'SELECT @dd_default = dc.name FROM sys.default_constraints dc JOIN sys.columns c'
          +' ON c.object_id = dc.parent_object_id AND c.column_id = dc.parent_column_id'
          +' WHERE dc.parent_object_id = OBJECT_ID('+NString(lTable)+') AND c.name = '+NString(AField.FieldName)+';'
          +LineEnding+'IF @dd_default IS NOT NULL EXEC (N''ALTER TABLE '+StringReplace(lTable,'''','''''',[rfReplaceAll])
          +' DROP CONSTRAINT ['' + @dd_default + N'']'');'+LineEnding;
end;


function TFPDDMSSQLEngine.DropFieldSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' DROP COLUMN '+FieldNameString(AField);
  if AField.DBDefault<>'' then
    Result:=DropDefaultSQL(AField)+Result;
end;


function TFPDDMSSQLEngine.AlterFieldTypeSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' ALTER COLUMN '+FieldNameString(AField)+' '
          +FieldDataTypeString(AField);
  if AField.Collation<>'' then
    Result:=Result+' COLLATE '+AField.Collation;
  if AField.Required then
    Result:=Result+' NOT NULL'
  else
    Result:=Result+' NULL';
end;


function TFPDDMSSQLEngine.AlterFieldNullSQL(AField: TDDFieldDef): String;

begin
  Result:=AlterFieldTypeSQL(AField);
end;


function TFPDDMSSQLEngine.AlterFieldDefaultSQL(AField: TDDFieldDef): String;

begin
  Result:=DropDefaultSQL(AField);
  if AField.DBDefault<>'' then
    Result:=Result+'ALTER TABLE '+ObjectTableReference(AField)+' ADD DEFAULT '+AField.DBDefault
            +' FOR '+FieldNameString(AField)
  else
    Result:=TrimRight(Result);
end;


function TFPDDMSSQLEngine.RenameFieldSQL(AField: TDDFieldDef; const ANewName: String): String;

begin
  Result:='EXEC sp_rename '+NString(ObjectTableReference(AField)+'.'+FieldNameString(AField))+', '
          +NString(ANewName)+', N''COLUMN''';
end;


function TFPDDMSSQLEngine.RenameTableSQL(ATable: TDDTableDef; const ANewName: String): String;

begin
  Result:='EXEC sp_rename '+NString(TableNameString(ATable))+', '+NString(ANewName);
end;


{ ---------------------------------------------------------------------
  TSQLDBMSSQLDDEngine
  ---------------------------------------------------------------------}

// SQL expression with the MS_Description extended property of a catalog item.
function CommentColumn(AClass : Integer; const AMajor, AMinor : String) : String;

begin
  Result:='CAST((SELECT TOP 1 ep.value FROM sys.extended_properties ep WHERE ep.class = '+IntToStr(AClass)
          +' AND ep.major_id = '+AMajor+' AND ep.minor_id = '+AMinor+' AND ep.name = ''MS_Description'')'
          +' AS nvarchar(4000))';
end;


// SQL expression with the base type name of a type joined as t, with its base type joined as bt.
function BaseTypeColumn : String;

begin
  Result:='CASE WHEN t.is_user_defined = 1 OR t.name = ''sysname'' THEN bt.name ELSE t.name END';
end;


function TSQLDBMSSQLDDEngine.CreateConnection(AConnectString: String): TSQLConnection;

begin
  Result:=TMSSQLConnection.Create(Self);
end;


class function TSQLDBMSSQLDDEngine.EngineCapabilities: TFPDDEngineCapabilities;

begin
  Result:=(inherited EngineCapabilities)
          +[ecCreateTable,ecSequences,ecDomains,ecForeignKeys,ecChecks,ecUniques,ecViews,ecTriggers,ecProcedures,
            ecRoles,ecGrants,ecComments,ecSchemas,ecIdentity,ecComputed,ecUserTypes];
end;


class function TSQLDBMSSQLDDEngine.Description: string;

begin
  Result:='Microsoft SQL Server connection using SQLDB';
end;


class function TSQLDBMSSQLDDEngine.DBType: String;

begin
  Result:='Microsoft SQL Server';
end;


class function TSQLDBMSSQLDDEngine.SQLDialect: String;

begin
  Result:=MSSQLDialectName;
end;


function TSQLDBMSSQLDDEngine.IsSybase: Boolean;

begin
  Result:=Connection is TSybaseConnection;
end;


function TSQLDBMSSQLDDEngine.Connect(const AConnectString: String): Boolean;

begin
  Result:=inherited Connect(AConnectString);
  if Result and not IsSybase then
    begin
    if not Transaction.Active then
      Transaction.StartTransaction;
    Connection.ExecuteDirect(MSSQLSessionOptions,Transaction);
    Transaction.Commit;
    end;
end;


procedure TSQLDBMSSQLDDEngine.Disconnect;

begin
  FInfoConnection:=Nil;
  FServerVersion:='';
  FServerMajor:=0;
  FDefaultSchema:='';
  FDatabaseCollation:='';
  inherited Disconnect;
end;


function TSQLDBMSSQLDDEngine.OpenQuery(const ASQL: String; const AParams: array of const): TSQLQuery;

Var
  I : Integer;

begin
  Result:=CreateSQLQuery(Nil);
  try
    Result.ReadOnly:=True;
    Result.PacketRecords:=-1;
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


procedure TSQLDBMSSQLDDEngine.CheckServerInfo;

Var
  Q : TSQLQuery;
  S : String;

begin
  if (FInfoConnection=Connection) and (FServerVersion<>'') then
    Exit;
  Q:=OpenQuery('SELECT CAST(SERVERPROPERTY(''ProductVersion'') AS varchar(30)) AS version,'
               +' CAST(SCHEMA_NAME() AS varchar(128)) AS defaultschema,'
               +' CAST(DATABASEPROPERTYEX(DB_NAME(), ''Collation'') AS varchar(128)) AS dbcollation',[]);
  try
    FServerVersion:=Trim(Q.FieldByName('version').AsString);
    FDefaultSchema:=Q.FieldByName('defaultschema').AsString;
    FDatabaseCollation:=Q.FieldByName('dbcollation').AsString;
  finally
    Q.Free;
  end;
  S:=FServerVersion;
  if Pos('.',S)>0 then
    S:=Copy(S,1,Pos('.',S)-1);
  FServerMajor:=StrToIntDef(S,0);
  FInfoConnection:=Connection;
end;


function TSQLDBMSSQLDDEngine.GetServerVersion: String;

begin
  if Assigned(Connection) and not IsSybase then
    CheckServerInfo;
  Result:=FServerVersion;
end;


function TSQLDBMSSQLDDEngine.GetNameList(const ASQL: String; AList: TStrings): Integer;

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


function TSQLDBMSSQLDDEngine.WithComments: Boolean;

begin
  Result:=ioComments in ImportOptions;
end;


function TSQLDBMSSQLDDEngine.ShippedCondition(const AColumn: String): String;

begin
  if ioSystemObjects in ImportOptions then
    Result:=''
  else
    Result:=' AND '+AColumn+' = 0';
end;


function TSQLDBMSSQLDDEngine.QualifiedName(const ASchema, AName: String): String;

begin
  if (ASchema='') or SameText(ASchema,FDefaultSchema) then
    Result:=AName
  else
    Result:=ASchema+'.'+AName;
end;


procedure TSQLDBMSSQLDDEngine.StampDictionary(ADictionary: TFPDataDictionary);

begin
  CheckServerInfo;
  if ADictionary=Nil then
    Exit;
  ADictionary.SourceDialect:=MSSQLDialectName;
  ADictionary.SourceVersion:=FServerVersion;
end;


function TSQLDBMSSQLDDEngine.FindObject(const ASchema, AName, ATypes: String; out AObjectID: Integer;
  out AFoundSchema: String): Boolean;

Var
  Q : TSQLQuery;
  lSchema,lName : String;

begin
  lSchema:=ASchema;
  lName:=AName;
  if lSchema='' then
    SplitSchemaName(AName,lSchema,lName);
  Q:=OpenQuery('SELECT o.object_id, s.name AS schemaname FROM sys.objects o'
               +' JOIN sys.schemas s ON s.schema_id = o.schema_id'
               +' WHERE o.name = :name AND o.type IN ('+ATypes+') AND (:schema = '''' OR s.name = :schema)'
               +' ORDER BY CASE WHEN s.name = SCHEMA_NAME() THEN 0 ELSE 1 END, s.name',[lName,lSchema]);
  try
    Result:=not Q.EOF;
    if Result then
      begin
      AObjectID:=Q.FieldByName('object_id').AsInteger;
      AFoundSchema:=Q.FieldByName('schemaname').AsString;
      end
    else
      begin
      AObjectID:=0;
      AFoundSchema:='';
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBMSSQLDDEngine.TableObjectID(ATable: TDDTableDef): Integer;

Var
  lSchema : String;

begin
  CheckServerInfo;
  if not FindObject(ATable.SchemaName,ATable.TableName,'''U''',Result,lSchema) then
    Raise EDataDict.CreateFmt(SErrMSSQLTableNotFound,[ATable.TableName]);
  ATable.SchemaName:=lSchema;
end;


function TSQLDBMSSQLDDEngine.GetTableList(List: TStrings): Integer;

begin
  if IsSybase then
    Exit(inherited GetTableList(List));
  Result:=GetNameList('SELECT t.name FROM sys.tables t JOIN sys.schemas s ON s.schema_id = t.schema_id'
                      +' WHERE 1 = 1'+ShippedCondition('t.is_ms_shipped')+' ORDER BY s.name, t.name',List);
end;


function TSQLDBMSSQLDDEngine.ImportColumns(AObjectID: Integer; AFields: TDDFieldDefs): Integer;

Var
  Q : TSQLQuery;
  F : TDDFieldDef;
  lName,lBase,lCollation : String;
  lSize,lPrecision : Integer;
  lUserDefined : Boolean;

begin
  Result:=0;
  Q:=OpenQuery('SELECT c.name, t.name AS typname, SCHEMA_NAME(t.schema_id) AS typschema,'
    +' CAST(t.is_user_defined AS int) AS userdefined, CAST(t.is_nullable AS int) AS typnullable,'
    +' '+BaseTypeColumn+' AS basetype, CAST(c.max_length AS int) AS maxlength,'
    +' CAST(c.precision AS int) AS prec, CAST(c.scale AS int) AS scale,'
    +' CAST(c.is_nullable AS int) AS nullable, c.collation_name, CAST(c.is_identity AS int) AS isidentity,'
    +' CAST(ic.seed_value AS bigint) AS seed, CAST(ic.increment_value AS bigint) AS increment,'
    +' cc.definition AS computed, CAST(cc.is_persisted AS int) AS persisted, dc.definition AS defexpr,'
    +' '+CommentColumn(1,'c.object_id','c.column_id')+' AS comment'
    +' FROM sys.columns c JOIN sys.types t ON t.user_type_id = c.user_type_id'
    +' LEFT JOIN sys.types bt ON bt.user_type_id = t.system_type_id'
    +' LEFT JOIN sys.identity_columns ic ON ic.object_id = c.object_id AND ic.column_id = c.column_id'
    +' LEFT JOIN sys.computed_columns cc ON cc.object_id = c.object_id AND cc.column_id = c.column_id'
    +' LEFT JOIN sys.default_constraints dc ON dc.object_id = c.default_object_id'
    +' WHERE c.object_id = :objid ORDER BY c.column_id',[AObjectID]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('name').AsString;
      F:=AFields.FindField(lName);
      if F=Nil then
        F:=AFields.AddField(lName);
      lBase:=MSSQLTypeDeclaration(Q.FieldByName('basetype').AsString,Q.FieldByName('maxlength').AsInteger,
                                  Q.FieldByName('prec').AsInteger,Q.FieldByName('scale').AsInteger);
      F.FieldType:=MSSQLNativeTypeToFieldType(lBase,lSize,lPrecision);
      F.Size:=lSize;
      F.Precision:=lPrecision;
      lUserDefined:=Q.FieldByName('userdefined').AsInteger<>0;
      if lUserDefined then
        begin
        F.DomainName:=QualifiedName(Q.FieldByName('typschema').AsString,Q.FieldByName('typname').AsString);
        F.DBTypeName:=F.DomainName;
        end
      else
        begin
        F.DomainName:='';
        F.DBTypeName:=lBase;
        end;
      F.Required:=(Q.FieldByName('nullable').AsInteger=0)
                  and not (lUserDefined and (Q.FieldByName('typnullable').AsInteger=0));
      lCollation:=Q.FieldByName('collation_name').AsString;
      if SameText(lCollation,FDatabaseCollation) then
        lCollation:='';
      F.Collation:=lCollation;
      F.DBDefault:='';
      F.IdentityKind:=ikNone;
      F.IdentityStart:=0;
      F.IdentityIncrement:=0;
      F.SequenceName:='';
      F.ComputedExpression:='';
      F.ComputedStored:=False;
      if Q.FieldByName('isidentity').AsInteger<>0 then
        begin
        F.IdentityKind:=ikAlways;
        F.IdentityStart:=Q.FieldByName('seed').AsLargeInt;
        F.IdentityIncrement:=Q.FieldByName('increment').AsLargeInt;
        end
      else if not Q.FieldByName('computed').IsNull then
        begin
        F.ComputedExpression:=StripOuterParens(Q.FieldByName('computed').AsString);
        F.ComputedStored:=Q.FieldByName('persisted').AsInteger<>0;
        end;
      if not Q.FieldByName('defexpr').IsNull then
        F.DBDefault:=StripOuterParens(Q.FieldByName('defexpr').AsString);
      if WithComments then
        F.Comment:=Q.FieldByName('comment').AsString;
      Inc(Result);
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBMSSQLDDEngine.ImportFields(Table: TDDTableDef): Integer;

Var
  Q : TSQLQuery;
  lID : Integer;

begin
  if IsSybase then
    Exit(inherited ImportFields(Table));
  lID:=TableObjectID(Table);
  StampDictionary(Table.DataDictionary);
  Q:=OpenQuery('SELECT '+CommentColumn(1,':objid','0')+' AS comment,'
               +' (SELECT kc.name FROM sys.key_constraints kc WHERE kc.parent_object_id = :objid'
               +' AND kc.type = ''PK'') AS pkname',[lID]);
  try
    if WithComments then
      Table.Comment:=Q.FieldByName('comment').AsString;
    Table.PrimaryKeyConstraintName:=Q.FieldByName('pkname').AsString;
  finally
    Q.Free;
  end;
  Result:=ImportColumns(lID,Table.Fields);
end;


function TSQLDBMSSQLDDEngine.ImportIndexes(Table: TDDTableDef): Integer;

Var
  Q : TSQLQuery;
  lID : Integer;
  lName,lType,lFields,lDesc,lInclude,lColumn,lComment,lFilter : String;
  lUnique,lPrimary,lConstraint,lAllDesc,lColumnStore : Boolean;
  lCount : Integer;

  procedure Flush;

  Var
    lIndex : TDDIndexDef;
    lDefault : String;

  begin
    if lName='' then
      Exit;
    lIndex:=Table.Indexes.FindIndex(lName);
    if lIndex=Nil then
      lIndex:=Table.Indexes.AddIndex(lName);
    if lPrimary then
      lIndex.Options:=[ixPrimary,ixUnique]
    else if lUnique then
      lIndex.Options:=[ixUnique]
    else
      lIndex.Options:=[];
    if lAllDesc and (lDesc<>'') then
      lIndex.Options:=lIndex.Options+[ixDescending];
    lIndex.Fields:=lFields;
    lIndex.DescFields:=lDesc;
    lIndex.Expression:='';
    lIndex.WhereClause:=StripOuterParens(lFilter);
    if lPrimary then
      lDefault:='CLUSTERED'
    else
      lDefault:='NONCLUSTERED';
    if SameText(lType,lDefault) then
      lIndex.IndexMethod:=''
    else
      lIndex.IndexMethod:=lType;
    if lPrimary or lConstraint then
      lIndex.ConstraintName:=lName
    else
      lIndex.ConstraintName:='';
    lIndex.IncludedFields:=lInclude;
    lIndex.Source:='';
    if WithComments then
      lIndex.Comment:=lComment;
    Inc(lCount);
  end;

begin
  Result:=0;
  if IsSybase then
    Exit;
  lCount:=0;
  lID:=TableObjectID(Table);
  Q:=OpenQuery('SELECT i.name AS indexname, i.type_desc, CAST(i.is_unique AS int) AS isunique,'
    +' CAST(i.is_primary_key AS int) AS isprimary, CAST(i.is_unique_constraint AS int) AS isconstraint,'
    +' i.filter_definition, CAST(ic.is_descending_key AS int) AS isdesc,'
    +' CAST(ic.is_included_column AS int) AS isincluded, c.name AS colname,'
    +' '+CommentColumn(7,'i.object_id','i.index_id')+' AS comment'
    +' FROM sys.indexes i JOIN sys.index_columns ic ON ic.object_id = i.object_id AND ic.index_id = i.index_id'
    +' JOIN sys.columns c ON c.object_id = ic.object_id AND c.column_id = ic.column_id'
    +' WHERE i.object_id = :objid AND i.type > 0 AND i.is_hypothetical = 0'
    +' ORDER BY i.name, ic.is_included_column, ic.key_ordinal, ic.index_column_id',[lID]);
  try
    lName:='';
    While not Q.EOF do
      begin
      if Q.FieldByName('indexname').AsString<>lName then
        begin
        Flush;
        lName:=Q.FieldByName('indexname').AsString;
        lType:=Q.FieldByName('type_desc').AsString;
        lColumnStore:=Pos('COLUMNSTORE',UpperCase(lType))>0;
        lUnique:=Q.FieldByName('isunique').AsInteger<>0;
        lPrimary:=Q.FieldByName('isprimary').AsInteger<>0;
        lConstraint:=Q.FieldByName('isconstraint').AsInteger<>0;
        lFilter:=Q.FieldByName('filter_definition').AsString;
        lComment:=Q.FieldByName('comment').AsString;
        lFields:='';
        lDesc:='';
        lInclude:='';
        lAllDesc:=True;
        end;
      lColumn:=Q.FieldByName('colname').AsString;
      if (Q.FieldByName('isincluded').AsInteger<>0) and not lColumnStore then
        begin
        if lInclude<>'' then
          lInclude:=lInclude+';';
        lInclude:=lInclude+lColumn;
        end
      else
        begin
        if lFields<>'' then
          lFields:=lFields+';';
        lFields:=lFields+lColumn;
        if Q.FieldByName('isdesc').AsInteger<>0 then
          begin
          if lDesc<>'' then
            lDesc:=lDesc+';';
          lDesc:=lDesc+lColumn;
          end
        else
          lAllDesc:=False;
        end;
      Q.Next;
      end;
    Flush;
  finally
    Q.Free;
  end;
  Result:=lCount;
end;


// Referential action for a referential_action_desc value.
function MSForeignKeyAction(const ADesc : String) : TDDForeignKeyAction;

begin
  case UpperCase(ADesc) of
    'CASCADE' : Result:=faCascade;
    'SET_NULL' : Result:=faSetNull;
    'SET_DEFAULT' : Result:=faSetDefault;
  else
    Result:=faNoAction;
  end;
end;


function TSQLDBMSSQLDDEngine.ImportForeignKeys(ATable: TDDTableDef): Integer;

Var
  Q : TSQLQuery;
  lKey : TDDForeignKeyDef;
  lName : String;

begin
  Result:=0;
  if IsSybase then
    Exit;
  Q:=OpenQuery('SELECT fk.name, rs.name AS refschema, rt.name AS reftable,'
    +' fk.delete_referential_action_desc AS deleteaction, fk.update_referential_action_desc AS updateaction,'
    +' pc.name AS colname, rc.name AS refcolname, '+CommentColumn(1,'fk.object_id','0')+' AS comment'
    +' FROM sys.foreign_keys fk JOIN sys.foreign_key_columns fkc ON fkc.constraint_object_id = fk.object_id'
    +' JOIN sys.columns pc ON pc.object_id = fkc.parent_object_id AND pc.column_id = fkc.parent_column_id'
    +' JOIN sys.columns rc ON rc.object_id = fkc.referenced_object_id AND rc.column_id = fkc.referenced_column_id'
    +' JOIN sys.objects rt ON rt.object_id = fk.referenced_object_id JOIN sys.schemas rs ON rs.schema_id = rt.schema_id'
    +' WHERE fk.parent_object_id = :objid ORDER BY fk.name, fkc.constraint_column_id',[TableObjectID(ATable)]);
  try
    lKey:=Nil;
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('name').AsString;
      if (lKey=Nil) or (lKey.KeyName<>lName) then
        begin
        lKey:=ATable.ForeignKeys.FindForeignKey(lName);
        if lKey=Nil then
          lKey:=ATable.ForeignKeys.AddForeignKey(lName);
        lKey.KeyFields:='';
        lKey.ReferencedFields:='';
        lKey.ReferencesTable:=QualifiedName(Q.FieldByName('refschema').AsString,Q.FieldByName('reftable').AsString);
        lKey.OnDelete:=MSForeignKeyAction(Q.FieldByName('deleteaction').AsString);
        lKey.OnUpdate:=MSForeignKeyAction(Q.FieldByName('updateaction').AsString);
        lKey.MatchType:='';
        lKey.Deferrable:=dfNotDeferrable;
        if WithComments then
          lKey.Comment:=Q.FieldByName('comment').AsString;
        Inc(Result);
        end
      else
        begin
        lKey.KeyFields:=lKey.KeyFields+';';
        lKey.ReferencedFields:=lKey.ReferencedFields+';';
        end;
      lKey.KeyFields:=lKey.KeyFields+Q.FieldByName('colname').AsString;
      lKey.ReferencedFields:=lKey.ReferencedFields+Q.FieldByName('refcolname').AsString;
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBMSSQLDDEngine.ImportCheckConstraints(ATable: TDDTableDef): Integer;

Var
  Q : TSQLQuery;
  lCheck : TDDCheckConstraintDef;
  lName : String;

begin
  Result:=0;
  if IsSybase then
    Exit;
  Q:=OpenQuery('SELECT cc.name, cc.definition, '+CommentColumn(1,'cc.object_id','0')+' AS comment'
    +' FROM sys.check_constraints cc WHERE cc.parent_object_id = :objid ORDER BY cc.name',[TableObjectID(ATable)]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('name').AsString;
      lCheck:=ATable.CheckConstraints.FindCheckConstraint(lName);
      if lCheck=Nil then
        lCheck:=ATable.CheckConstraints.AddCheckConstraint(lName);
      lCheck.Expression:=StripOuterParens(Q.FieldByName('definition').AsString);
      if WithComments then
        lCheck.Comment:=Q.FieldByName('comment').AsString;
      Inc(Result);
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBMSSQLDDEngine.ImportUniqueConstraints(ATable: TDDTableDef): Integer;

Var
  Q : TSQLQuery;
  lUnique : TDDUniqueConstraintDef;
  lName : String;

begin
  Result:=0;
  if IsSybase then
    Exit;
  Q:=OpenQuery('SELECT kc.name, c.name AS colname, '+CommentColumn(1,'kc.object_id','0')+' AS comment'
    +' FROM sys.key_constraints kc'
    +' JOIN sys.index_columns ic ON ic.object_id = kc.parent_object_id AND ic.index_id = kc.unique_index_id'
    +' JOIN sys.columns c ON c.object_id = ic.object_id AND c.column_id = ic.column_id'
    +' WHERE kc.parent_object_id = :objid AND kc.type = ''UQ'' AND ic.is_included_column = 0'
    +' ORDER BY kc.name, ic.key_ordinal',[TableObjectID(ATable)]);
  try
    lUnique:=Nil;
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('name').AsString;
      if (lUnique=Nil) or (lUnique.ConstraintName<>lName) then
        begin
        lUnique:=ATable.UniqueConstraints.FindUniqueConstraint(lName);
        if lUnique=Nil then
          lUnique:=ATable.UniqueConstraints.AddUniqueConstraint(lName);
        lUnique.Fields:=Q.FieldByName('colname').AsString;
        if WithComments then
          lUnique.Comment:=Q.FieldByName('comment').AsString;
        Inc(Result);
        end
      else
        lUnique.Fields:=lUnique.Fields+';'+Q.FieldByName('colname').AsString;
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBMSSQLDDEngine.GetDomainList(List: TStrings): Integer;

begin
  List.Clear;
  if IsSybase then
    Exit(0);
  Result:=GetNameList('SELECT t.name FROM sys.types t JOIN sys.schemas s ON s.schema_id = t.schema_id'
                      +' WHERE t.is_user_defined = 1 AND t.is_table_type = 0 AND t.is_assembly_type = 0'
                      +' ORDER BY s.name, t.name',List);
end;


function TSQLDBMSSQLDDEngine.ImportDomains(Domains: TDDDomainDefs; List: TStrings; UpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lDomain : TDDDomainDef;
  lName,lCollation : String;
  lSize,lPrecision : Integer;

begin
  Result:=0;
  if IsSybase then
    Exit;
  StampDictionary(Domains.DataDictionary);
  Q:=OpenQuery('SELECT t.name, s.name AS schemaname, bt.name AS basetype, CAST(t.max_length AS int) AS maxlength,'
    +' CAST(t.precision AS int) AS prec, CAST(t.scale AS int) AS scale, CAST(t.is_nullable AS int) AS nullable,'
    +' t.collation_name, '+CommentColumn(6,'t.user_type_id','0')+' AS comment'
    +' FROM sys.types t JOIN sys.schemas s ON s.schema_id = t.schema_id'
    +' JOIN sys.types bt ON bt.user_type_id = t.system_type_id'
    +' WHERE t.is_user_defined = 1 AND t.is_table_type = 0 AND t.is_assembly_type = 0'
    +' ORDER BY s.name, t.name',[]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('name').AsString;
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
        lDomain.SchemaName:=Q.FieldByName('schemaname').AsString;
        lDomain.DBTypeName:=MSSQLTypeDeclaration(Q.FieldByName('basetype').AsString,
          Q.FieldByName('maxlength').AsInteger,Q.FieldByName('prec').AsInteger,Q.FieldByName('scale').AsInteger);
        lDomain.FieldType:=MSSQLNativeTypeToFieldType(lDomain.DBTypeName,lSize,lPrecision);
        lDomain.Size:=lSize;
        lDomain.Precision:=lPrecision;
        lDomain.Required:=Q.FieldByName('nullable').AsInteger=0;
        lCollation:=Q.FieldByName('collation_name').AsString;
        if SameText(lCollation,FDatabaseCollation) then
          lCollation:='';
        lDomain.Collation:=lCollation;
        lDomain.DefaultExpression:='';
        lDomain.CheckConstraint:='';
        if WithComments then
          lDomain.Comment:=Q.FieldByName('comment').AsString;
        Inc(Result);
        end;
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBMSSQLDDEngine.GetSequenceList(List: TStrings): Integer;

begin
  List.Clear;
  if IsSybase then
    Exit(0);
  Result:=GetNameList('SELECT sq.name FROM sys.sequences sq JOIN sys.schemas s ON s.schema_id = sq.schema_id'
                      +' WHERE 1 = 1'+ShippedCondition('sq.is_ms_shipped')+' ORDER BY s.name, sq.name',List);
end;


// SQL expression with a sql_variant sequence property as text.
function SequenceValueColumn(const AColumn : String) : String;

begin
  Result:='CAST(CAST('+AColumn+' AS decimal(38,0)) AS varchar(40))';
end;


function TSQLDBMSSQLDDEngine.ImportSequences(Sequences: TDDSequenceDefs; List: TStrings;
  UpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lSeq : TDDSequenceDef;
  lName,lLastUsed : String;
  lMin,lMax,lTypeMin,lTypeMax,lIncrement : Int64;

begin
  Result:=0;
  if IsSybase then
    Exit;
  StampDictionary(Sequences.DataDictionary);
  if FServerMajor>=14 then
    lLastUsed:=SequenceValueColumn('sq.last_used_value')
  else
    lLastUsed:='CAST(NULL AS varchar(40))';
  Q:=OpenQuery('SELECT sq.name, s.name AS schemaname, '+SequenceValueColumn('sq.start_value')+' AS startvalue,'
    +' '+SequenceValueColumn('sq.increment')+' AS increment, '+SequenceValueColumn('sq.minimum_value')+' AS minvalue,'
    +' '+SequenceValueColumn('sq.maximum_value')+' AS maxvalue, CAST(sq.is_cycling AS int) AS cycling,'
    +' CAST(sq.is_cached AS int) AS cached, CAST(sq.cache_size AS int) AS cachesize,'
    +' TYPE_NAME(sq.system_type_id) AS typname, '+lLastUsed+' AS lastused,'
    +' '+CommentColumn(1,'sq.object_id','0')+' AS comment'
    +' FROM sys.sequences sq JOIN sys.schemas s ON s.schema_id = sq.schema_id'
    +' WHERE 1 = 1'+ShippedCondition('sq.is_ms_shipped')+' ORDER BY s.name, sq.name',[]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('name').AsString;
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
        case LowerCase(Q.FieldByName('typname').AsString) of
          'tinyint' :
            begin
            lTypeMin:=0;
            lTypeMax:=255;
            lSeq.DataType:=ftByte;
            end;
          'smallint' :
            begin
            lTypeMin:=-32768;
            lTypeMax:=32767;
            lSeq.DataType:=ftSmallint;
            end;
          'int' :
            begin
            lTypeMin:=-2147483648;
            lTypeMax:=2147483647;
            lSeq.DataType:=ftInteger;
            end;
          'decimal','numeric' :
            begin
            lTypeMin:=Low(Int64);
            lTypeMax:=High(Int64);
            lSeq.DataType:=ftFMTBcd;
            end;
        else
          lTypeMin:=Low(Int64);
          lTypeMax:=High(Int64);
        end;
        lIncrement:=StrToInt64Def(Q.FieldByName('increment').AsString,1);
        lMin:=StrToInt64Def(Q.FieldByName('minvalue').AsString,0);
        lMax:=StrToInt64Def(Q.FieldByName('maxvalue').AsString,0);
        if lMin=lTypeMin then
          lMin:=0;
        if lMax=lTypeMax then
          lMax:=0;
        lSeq.SchemaName:=Q.FieldByName('schemaname').AsString;
        lSeq.StartValue:=StrToInt64Def(Q.FieldByName('startvalue').AsString,0);
        lSeq.Increment:=lIncrement;
        lSeq.MinValue:=lMin;
        lSeq.MaxValue:=lMax;
        lSeq.Cycle:=Q.FieldByName('cycling').AsInteger<>0;
        if Q.FieldByName('cached').AsInteger=0 then
          lSeq.CacheSize:=1
        else
          lSeq.CacheSize:=Q.FieldByName('cachesize').AsInteger;
        lSeq.CurrentValue:=StrToInt64Def(Q.FieldByName('lastused').AsString,0);
        lSeq.OwnedByTable:='';
        lSeq.OwnedByField:='';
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


function TSQLDBMSSQLDDEngine.GetViewList(AList: TStrings): Integer;

begin
  AList.Clear;
  if IsSybase then
    Exit(0);
  Result:=GetNameList('SELECT v.name FROM sys.views v JOIN sys.schemas s ON s.schema_id = v.schema_id'
                      +' WHERE 1 = 1'+ShippedCondition('v.is_ms_shipped')+' ORDER BY s.name, v.name',AList);
end;


// Body of a view definition without terminator and WITH CHECK OPTION.
function ViewSource(const ABody : String) : String;

Const
  SCheckOption = 'WITH CHECK OPTION';

begin
  Result:=Trim(ABody);
  While (Result<>'') and (Result[Length(Result)]=';') do
    Result:=TrimRight(Copy(Result,1,Length(Result)-1));
  if SameText(Copy(Result,Length(Result)-Length(SCheckOption)+1,Length(SCheckOption)),SCheckOption) then
    Result:=TrimRight(Copy(Result,1,Length(Result)-Length(SCheckOption)));
end;


function TSQLDBMSSQLDDEngine.ImportViews(AViews: TDDViewDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lView : TDDViewDef;
  lName,lHeader,lBody,lColumns : String;
  I : Integer;

begin
  Result:=0;
  if IsSybase then
    Exit;
  StampDictionary(AViews.DataDictionary);
  Q:=OpenQuery('SELECT v.object_id, v.name, s.name AS schemaname, m.definition,'
    +' CAST(v.with_check_option AS int) AS checkoption, '+CommentColumn(1,'v.object_id','0')+' AS comment'
    +' FROM sys.views v JOIN sys.schemas s ON s.schema_id = v.schema_id'
    +' LEFT JOIN sys.sql_modules m ON m.object_id = v.object_id'
    +' WHERE 1 = 1'+ShippedCondition('v.is_ms_shipped')+' ORDER BY s.name, v.name',[]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('name').AsString;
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
        lView.SchemaName:=Q.FieldByName('schemaname').AsString;
        MSSQLSplitModule(Q.FieldByName('definition').AsString,lHeader,lBody);
        lView.Source:=ViewSource(lBody);
        if Q.FieldByName('checkoption').AsInteger<>0 then
          lView.CheckOption:=vcCascaded
        else
          lView.CheckOption:=vcNone;
        lView.Materialized:=False;
        lView.SourceDialect:=MSSQLDialectName;
        if WithComments then
          lView.Comment:=Q.FieldByName('comment').AsString;
        lView.Fields.Clear;
        ImportColumns(Q.FieldByName('object_id').AsInteger,lView.Fields);
        lColumns:='';
        For I:=0 to lView.Fields.Count-1 do
          begin
          if I>0 then
            lColumns:=lColumns+';';
          lColumns:=lColumns+lView.Fields[I].FieldName;
          end;
        lView.ColumnNames:=lColumns;
        Inc(Result);
        end;
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBMSSQLDDEngine.GetTriggerList(AList: TStrings): Integer;

begin
  AList.Clear;
  if IsSybase then
    Exit(0);
  Result:=GetNameList('SELECT DISTINCT tr.name FROM sys.triggers tr WHERE tr.parent_class = 1'
                      +ShippedCondition('tr.is_ms_shipped')+' ORDER BY tr.name',AList);
end;


function TSQLDBMSSQLDDEngine.ImportTriggers(ATriggers: TDDTriggerDefs; AList: TStrings;
  AUpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lTrigger : TDDTriggerDef;
  lName,lTable,lHeader,lBody : String;
  lEvents : TDDTriggerEvents;

  // SQL expression that is 1 if the trigger fires on AEvent.
  function EventColumn(const AEvent : String) : String;

  begin
    Result:='CAST(CASE WHEN EXISTS (SELECT 1 FROM sys.trigger_events te WHERE te.object_id = tr.object_id'
            +' AND te.type_desc = '''+AEvent+''') THEN 1 ELSE 0 END AS int)';
  end;

begin
  Result:=0;
  if IsSybase then
    Exit;
  StampDictionary(ATriggers.DataDictionary);
  Q:=OpenQuery('SELECT tr.name, OBJECT_SCHEMA_NAME(tr.parent_id) AS tableschema, OBJECT_NAME(tr.parent_id) AS tablename,'
    +' CAST(tr.is_instead_of_trigger AS int) AS insteadof, CAST(tr.is_disabled AS int) AS disabled, m.definition,'
    +' '+EventColumn('INSERT')+' AS oninsert, '+EventColumn('UPDATE')+' AS onupdate,'
    +' '+EventColumn('DELETE')+' AS ondelete, '+CommentColumn(1,'tr.object_id','0')+' AS comment'
    +' FROM sys.triggers tr LEFT JOIN sys.sql_modules m ON m.object_id = tr.object_id'
    +' WHERE tr.parent_class = 1'+ShippedCondition('tr.is_ms_shipped')
    +' ORDER BY OBJECT_SCHEMA_NAME(tr.parent_id), OBJECT_NAME(tr.parent_id), tr.name',[]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('name').AsString;
      lTable:=QualifiedName(Q.FieldByName('tableschema').AsString,Q.FieldByName('tablename').AsString);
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
        if Q.FieldByName('insteadof').AsInteger<>0 then
          lTrigger.Timing:=trInsteadOf
        else
          lTrigger.Timing:=trAfter;
        lEvents:=[];
        if Q.FieldByName('oninsert').AsInteger<>0 then
          Include(lEvents,teInsert);
        if Q.FieldByName('onupdate').AsInteger<>0 then
          Include(lEvents,teUpdate);
        if Q.FieldByName('ondelete').AsInteger<>0 then
          Include(lEvents,teDelete);
        lTrigger.Events:=lEvents;
        lTrigger.ForEachRow:=False;
        lTrigger.Active:=Q.FieldByName('disabled').AsInteger=0;
        lTrigger.UpdateFields:='';
        lTrigger.WhenClause:='';
        lTrigger.Position:=0;
        MSSQLSplitModule(Q.FieldByName('definition').AsString,lHeader,lBody);
        lTrigger.Body:=lBody;
        lTrigger.SourceDialect:=MSSQLDialectName;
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


function TSQLDBMSSQLDDEngine.GetProcedureList(AList: TStrings): Integer;

begin
  AList.Clear;
  if IsSybase then
    Exit(0);
  Result:=GetNameList('SELECT DISTINCT o.name FROM sys.objects o WHERE o.type IN (''P'',''FN'',''IF'',''TF'')'
                      +ShippedCondition('o.is_ms_shipped')+' ORDER BY o.name',AList);
end;


procedure TSQLDBMSSQLDDEngine.ImportParams(AObjectID: Integer; AProc: TDDProcedureDef);

Var
  Q : TSQLQuery;
  lParam : TDDProcedureParamDef;
  lBase,lType : String;
  lFieldType : TFieldType;
  lSize,lPrecision : Integer;

begin
  AProc.Params.Clear;
  Q:=OpenQuery('SELECT CAST(p.parameter_id AS int) AS paramid, p.name, t.name AS typname,'
    +' SCHEMA_NAME(t.schema_id) AS typschema, CAST(t.is_user_defined AS int) AS userdefined,'
    +' '+BaseTypeColumn+' AS basetype, CAST(p.max_length AS int) AS maxlength, CAST(p.precision AS int) AS prec,'
    +' CAST(p.scale AS int) AS scale, CAST(p.is_output AS int) AS isoutput'
    +' FROM sys.parameters p JOIN sys.types t ON t.user_type_id = p.user_type_id'
    +' LEFT JOIN sys.types bt ON bt.user_type_id = t.system_type_id'
    +' WHERE p.object_id = :objid ORDER BY p.parameter_id',[AObjectID]);
  try
    While not Q.EOF do
      begin
      lBase:=MSSQLTypeDeclaration(Q.FieldByName('basetype').AsString,Q.FieldByName('maxlength').AsInteger,
                                  Q.FieldByName('prec').AsInteger,Q.FieldByName('scale').AsInteger);
      lFieldType:=MSSQLNativeTypeToFieldType(lBase,lSize,lPrecision);
      if Q.FieldByName('userdefined').AsInteger<>0 then
        lType:=QualifiedName(Q.FieldByName('typschema').AsString,Q.FieldByName('typname').AsString)
      else
        lType:=lBase;
      if Q.FieldByName('paramid').AsInteger=0 then
        begin
        AProc.ReturnType:=lType;
        AProc.ReturnFieldType:=lFieldType;
        end
      else
        begin
        lParam:=AProc.Params.AddParam(Q.FieldByName('name').AsString);
        if Q.FieldByName('isoutput').AsInteger<>0 then
          lParam.Direction:=pdOut
        else
          lParam.Direction:=pdIn;
        lParam.DBTypeName:=lType;
        lParam.FieldType:=lFieldType;
        lParam.Size:=lSize;
        lParam.Precision:=lPrecision;
        end;
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


// Text after the last RETURNS keyword of a function header.
function HeaderReturns(const AHeader : String) : String;

Var
  P : Integer;

begin
  P:=RPos('RETURNS',UpperCase(AHeader));
  if P=0 then
    Result:=''
  else
    Result:=Trim(Copy(AHeader,P+Length('RETURNS'),Length(AHeader)));
end;


function TSQLDBMSSQLDDEngine.ImportProcedures(AProcedures: TDDProcedureDefs; AList: TStrings;
  AUpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lProc : TDDProcedureDef;
  lName,lType,lHeader,lBody : String;

begin
  Result:=0;
  if IsSybase then
    Exit;
  StampDictionary(AProcedures.DataDictionary);
  Q:=OpenQuery('SELECT o.object_id, o.name, s.name AS schemaname, CAST(o.type AS varchar(2)) AS objtype,'
    +' m.definition, CAST(OBJECTPROPERTYEX(o.object_id, ''IsDeterministic'') AS int) AS isdeterministic,'
    +' '+CommentColumn(1,'o.object_id','0')+' AS comment'
    +' FROM sys.objects o JOIN sys.schemas s ON s.schema_id = o.schema_id'
    +' LEFT JOIN sys.sql_modules m ON m.object_id = o.object_id'
    +' WHERE o.type IN (''P'',''FN'',''IF'',''TF'')'+ShippedCondition('o.is_ms_shipped')
    +' ORDER BY s.name, o.name',[]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('name').AsString;
      lProc:=Nil;
      if AList.IndexOf(lName)>=0 then
        begin
        lProc:=AProcedures.FindProcedure(lName);
        if lProc=Nil then
          lProc:=AProcedures.AddProcedure(lName)
        else if not AUpdateExisting then
          lProc:=Nil;
        end;
      if Assigned(lProc) then
        begin
        lType:=Trim(Q.FieldByName('objtype').AsString);
        lProc.SchemaName:=Q.FieldByName('schemaname').AsString;
        if lType='P' then
          lProc.Kind:=pkProcedure
        else
          lProc.Kind:=pkFunction;
        lProc.Language:='';
        lProc.Deterministic:=(lType<>'P') and (Q.FieldByName('isdeterministic').AsInteger=1);
        lProc.ReturnType:='';
        lProc.ReturnFieldType:=ftUnknown;
        MSSQLSplitModule(Q.FieldByName('definition').AsString,lHeader,lBody);
        lProc.Body:=lBody;
        lProc.SourceDialect:=MSSQLDialectName;
        if WithComments then
          lProc.Comment:=Q.FieldByName('comment').AsString;
        ImportParams(Q.FieldByName('object_id').AsInteger,lProc);
        if lType='IF' then
          lProc.ReturnType:='TABLE'
        else if lType='TF' then
          lProc.ReturnType:=HeaderReturns(lHeader);
        Inc(Result);
        end;
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBMSSQLDDEngine.GetRoleList(AList: TStrings): Integer;

begin
  AList.Clear;
  if IsSybase then
    Exit(0);
  Result:=GetNameList('SELECT p.name FROM sys.database_principals p WHERE p.type = ''R'''
                      +' AND p.is_fixed_role = 0 AND p.name <> ''public'' ORDER BY p.name',AList);
end;


function TSQLDBMSSQLDDEngine.ImportRoles(ARoles: TDDRoleDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lRole : TDDRoleDef;
  lName : String;

begin
  Result:=0;
  if IsSybase then
    Exit;
  StampDictionary(ARoles.DataDictionary);
  Q:=OpenQuery('SELECT p.name, '+CommentColumn(4,'p.principal_id','0')+' AS comment'
    +' FROM sys.database_principals p WHERE p.type = ''R'' ORDER BY p.name',[]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('name').AsString;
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


// Privilege for a database permission name; False for permissions outside the model.
function MSGrantPrivilege(const AName : String; out APrivilege : TDDGrantPrivilege) : Boolean;

begin
  Result:=True;
  case UpperCase(AName) of
    'SELECT' : APrivilege:=gpSelect;
    'INSERT' : APrivilege:=gpInsert;
    'UPDATE' : APrivilege:=gpUpdate;
    'DELETE' : APrivilege:=gpDelete;
    'REFERENCES' : APrivilege:=gpReferences;
    'EXECUTE' : APrivilege:=gpExecute;
    'ALTER' : APrivilege:=gpAlter;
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


procedure TSQLDBMSSQLDDEngine.CollectGrants(AGrants: TDDGrantDefs);

Var
  Q : TSQLQuery;
  lKey,lLastKey,lClass,lObjType,lSchema,lObjName,lColName,lGrantee : String;
  lPrivileges : TDDGrantPrivileges;
  lMapped : TDDGrantPrivilege;
  lColumnGrants : TStringList;
  lGrantable,lTableType : Boolean;

  procedure Flush;

  Var
    lGrant : TDDGrantDef;
    lType : TObjectType;
    lColumnKey : String;
    I : Integer;

  begin
    if (lLastKey='') or (lPrivileges=[]) then
      Exit;
    if lClass='3' then
      lType:=otSchemaDef
    else if lClass='6' then
      begin
      if lTableType then
        lType:=otUserTypeDef
      else
        lType:=otDomainDef;
      end
    else
      case lObjType of
        'V' : lType:=otViewDef;
        'P','FN','IF','TF' : lType:=otProcedureDef;
        'SO' : lType:=otSequenceDef;
      else
        lType:=otTable;
      end;
    lColumnKey:='';
    if lColName<>'' then
      begin
      lColumnKey:=lSchema+#1+lObjName+#1+lGrantee+#1+BoolToStr(lGrantable,True)+#1+PrivilegesKey(lPrivileges);
      I:=lColumnGrants.IndexOf(lColumnKey);
      if I>=0 then
        begin
        lGrant:=TDDGrantDef(lColumnGrants.Objects[I]);
        lGrant.FieldNames:=lGrant.FieldNames+';'+lColName;
        Exit;
        end;
      end;
    if lType=otSchemaDef then
      lGrant:=AGrants.AddGrant(lType,lObjName,lGrantee)
    else
      lGrant:=AGrants.AddGrant(lType,QualifiedName(lSchema,lObjName),lGrantee);
    lGrant.Privileges:=lPrivileges;
    lGrant.WithGrantOption:=lGrantable;
    if lColName<>'' then
      begin
      lGrant.FieldNames:=lColName;
      lColumnGrants.AddObject(lColumnKey,lGrant);
      end;
  end;

begin
  CheckServerInfo;
  lColumnGrants:=TStringList.Create;
  try
    lColumnGrants.CaseSensitive:=True;
    Q:=OpenQuery('SELECT CAST(p.class AS varchar(2)) AS permclass, CAST(o.type AS varchar(2)) AS objtype,'
      +' COALESCE(os.name, sch.name, ts.name) AS schemaname, COALESCE(o.name, sch.name, t.name) AS objname,'
      +' COALESCE(c.name, '''') AS colname, gp.name AS grantee, p.permission_name,'
      +' CAST(p.state AS varchar(1)) AS permstate, CAST(COALESCE(t.is_table_type, 0) AS int) AS tabletype'
      +' FROM sys.database_permissions p JOIN sys.database_principals gp ON gp.principal_id = p.grantee_principal_id'
      +' LEFT JOIN sys.objects o ON p.class = 1 AND o.object_id = p.major_id'
      +' LEFT JOIN sys.schemas os ON os.schema_id = o.schema_id'
      +' LEFT JOIN sys.columns c ON p.class = 1 AND p.minor_id > 0 AND c.object_id = p.major_id AND c.column_id = p.minor_id'
      +' LEFT JOIN sys.schemas sch ON p.class = 3 AND sch.schema_id = p.major_id'
      +' LEFT JOIN sys.types t ON p.class = 6 AND t.user_type_id = p.major_id'
      +' LEFT JOIN sys.schemas ts ON ts.schema_id = t.schema_id'
      +' WHERE p.class IN (1, 3, 6) AND p.state IN (''G'', ''W'')'
      +' AND (p.class <> 1 OR (o.object_id IS NOT NULL'+ShippedCondition('o.is_ms_shipped')+'))'
      +' AND (p.class <> 3 OR sch.schema_id BETWEEN 5 AND 16383)'
      +' AND (p.class <> 6 OR t.user_type_id IS NOT NULL)'
      +' ORDER BY 1, 3, 4, p.minor_id, 6, 8, 7',[]);
    try
      lLastKey:='';
      lPrivileges:=[];
      While not Q.EOF do
        begin
        lKey:=Q.FieldByName('permclass').AsString+#1+Q.FieldByName('schemaname').AsString+#1
              +Q.FieldByName('objname').AsString+#1+Q.FieldByName('colname').AsString+#1
              +Q.FieldByName('grantee').AsString+#1+Q.FieldByName('permstate').AsString;
        if lKey<>lLastKey then
          begin
          Flush;
          lLastKey:=lKey;
          lPrivileges:=[];
          lClass:=Trim(Q.FieldByName('permclass').AsString);
          lObjType:=Trim(Q.FieldByName('objtype').AsString);
          lSchema:=Q.FieldByName('schemaname').AsString;
          lObjName:=Q.FieldByName('objname').AsString;
          lColName:=Q.FieldByName('colname').AsString;
          lGrantee:=Q.FieldByName('grantee').AsString;
          lGrantable:=Q.FieldByName('permstate').AsString='W';
          lTableType:=Q.FieldByName('tabletype').AsInteger<>0;
          end;
        if MSGrantPrivilege(Q.FieldByName('permission_name').AsString,lMapped) then
          Include(lPrivileges,lMapped);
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


function TSQLDBMSSQLDDEngine.ImportGrants(AGrants: TDDGrantDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

Var
  lGrants : TDDGrantDefs;
  lSource,lTarget : TDDGrantDef;
  I,J : Integer;

begin
  Result:=0;
  if IsSybase then
    Exit;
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


function TSQLDBMSSQLDDEngine.GetSchemaList(AList: TStrings): Integer;

Var
  lCondition : String;

begin
  AList.Clear;
  if IsSybase then
    Exit(0);
  if ioSystemObjects in ImportOptions then
    lCondition:=''
  else
    lCondition:=' WHERE s.schema_id BETWEEN 5 AND 16383';
  Result:=GetNameList('SELECT s.name FROM sys.schemas s'+lCondition+' ORDER BY s.name',AList);
end;


function TSQLDBMSSQLDDEngine.ImportSchemas(ASchemas: TDDSchemaDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lSchema : TDDSchemaDef;
  lName : String;

begin
  Result:=0;
  if IsSybase then
    Exit;
  StampDictionary(ASchemas.DataDictionary);
  Q:=OpenQuery('SELECT s.name, '+CommentColumn(3,'s.schema_id','0')+' AS comment FROM sys.schemas s ORDER BY s.name',[]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('name').AsString;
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


function TSQLDBMSSQLDDEngine.GetUserTypeList(AList: TStrings): Integer;

begin
  AList.Clear;
  if IsSybase then
    Exit(0);
  Result:=GetNameList('SELECT tt.name FROM sys.table_types tt JOIN sys.schemas s ON s.schema_id = tt.schema_id'
                      +' WHERE tt.is_user_defined = 1 ORDER BY s.name, tt.name',AList);
end;


function TSQLDBMSSQLDDEngine.ImportUserTypes(AUserTypes: TDDUserTypeDefs; AList: TStrings;
  AUpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lType : TDDUserTypeDef;
  lName : String;

begin
  Result:=0;
  if IsSybase then
    Exit;
  StampDictionary(AUserTypes.DataDictionary);
  Q:=OpenQuery('SELECT tt.name, s.name AS schemaname, tt.type_table_object_id AS objid,'
    +' '+CommentColumn(6,'tt.user_type_id','0')+' AS comment'
    +' FROM sys.table_types tt JOIN sys.schemas s ON s.schema_id = tt.schema_id'
    +' WHERE tt.is_user_defined = 1 ORDER BY s.name, tt.name',[]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('name').AsString;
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
        lType.SchemaName:=Q.FieldByName('schemaname').AsString;
        lType.Kind:=utComposite;
        lType.Values.Clear;
        lType.Fields.Clear;
        ImportColumns(Q.FieldByName('objid').AsInteger,lType.Fields);
        if WithComments then
          lType.Comment:=Q.FieldByName('comment').AsString;
        Inc(Result);
        end;
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBMSSQLDDEngine.CreateSQLEngine: TFPDDSQLEngine;

begin
  Result:=TFPDDMSSQLEngine.Create;
end;


initialization
  RegisterSQLDialect(MSSQLDialectName,TFPDDMSSQLEngine);

finalization
  UnRegisterSQLDialect(MSSQLDialectName);
end.
