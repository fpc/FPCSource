{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2007 by Michael Van Canneyt, member of the
    Free Pascal development team

    Oracle Data Dictionary Engine Implementation.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

{$IFNDEF FPC_DOTTEDUNITS}
unit FPDDOracle;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, Data.Db, Data.Sqldb, Data.Dict.Base, Data.Dict.Sqldb, Data.Dict.Script;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, db, sqldb, fpdatadict, fpddsqldb, fpddscript;
{$ENDIF FPC_DOTTEDUNITS}

Type

  { TFPDDOracleSQLEngine }

  // SQL generation for Oracle 23ai; TargetVersion selects the syntax of older versions.
  TFPDDOracleSQLEngine = Class(TFPDDSQLEngine, IDDProceduralTerminator)
  Private
    function TypeDeclaration(AFieldType : TFieldType; ASize, APrecision : Integer; const ADBTypeName : String;
      ADictionary : TFPDataDictionary) : String;
    function ParamTypeString(AFieldType : TFieldType; ASize, APrecision : Integer; const ADBTypeName : String;
      ADictionary : TFPDataDictionary) : String;
    function IdentityString(FD : TDDFieldDef) : String;
    function GeneratedName(const APrefix : String; AField : TDDFieldDef) : String;
    function PrivilegesString(AGrant : TDDGrantDef) : String;
    function GranteeString(const AGrantee : String) : String;
    procedure CreateIdentitySQLStrings(AField : TDDFieldDef; ADDL, AProcedural : TStrings);
  Protected
    // False: an Oracle schema is a user and is not created by a script
    Function GetSupportsSchemas : Boolean; override;
    // Name qualified with its owner (schema) when one is given
    Function QualifiedName(const ASchemaName, AName : String) : String; override;
    // True: tables and fields can have comments
    Function GetSupportsComments : Boolean; override;
    // True if indexes can be created on an expression
    Function GetSupportsExpressionIndexes : Boolean; override;
    Function GetSupportsIfNotExists : Boolean; override;
    Procedure FillReservedWords(AList : TStrings); override;
    Function GetSupportsIdentity : Boolean; override;
    Function GetMaxIdentifierLength : Integer; override;
    Function GetSupportsDomains : Boolean; override;
    Function FieldDeclarationString(FD : TDDFieldDef) : String; override;
    // Type of a field: the type of its domain, its native type, or the type chosen by FieldTypeString
    Function FieldDataTypeString(FD : TDDFieldDef) : String; virtual;
  Public
    // Declaration of portable type ft in the dialect
    Function FieldTypeString(ft : TFieldType; ASize,APrecision : Integer) : String; override;
    // Registered dialect name: Oracle
    Class Function DialectName : String; override;
    // True for names that need quotes: special characters, reserved words and mixed case
    Function NeedsQuoting(const AIdentifier : String) : Boolean; override;
    // Map an Oracle type declaration such as NUMBER(10) or VARCHAR2(40 CHAR) to a portable type
    Function NativeTypeToFieldType(const ADBTypeName : String; out ASize, APrecision : Integer) : TFieldType; override;
    // Line that ends a PL/SQL statement in a script: /
    Function ProceduralTerminatorLine : String;
    // CREATE [GLOBAL TEMPORARY] TABLE; local temporary tables become global temporary tables
    Function CreateCreateSQL(Fields,KeyFields : TFPDDFieldList) : String; override; overload;
    // CREATE [UNIQUE | BITMAP] INDEX with expression or descending fields
    Function CreateIndexSQL(Index : TDDIndexDef) : String; override;
    // ALTER TABLE ... ADD CONSTRAINT ... FOREIGN KEY with ON DELETE and deferrability
    Function CreateForeignKeySQL(ForeignKey : TDDForeignKeyDef) : String; override;
    // CREATE SEQUENCE with all options; CacheSize 1 gives NOCACHE
    Function CreateSequenceSQL(Sequence : TDDSequenceDef) : String; override;
    // Empty: Oracle has no domains
    Function CreateDomainSQL(Domain : TDDDomainDef) : String; override;
    // CREATE OR REPLACE VIEW or CREATE MATERIALIZED VIEW
    Function CreateViewSQL(AView : TDDViewDef) : String; override;
    // CREATE OR REPLACE TRIGGER with the PL/SQL block as body
    Function CreateTriggerSQL(ATrigger : TDDTriggerDef) : String; override;
    // CREATE OR REPLACE PROCEDURE or FUNCTION with the PL/SQL body after AS
    Function CreateProcedureSQL(AProc : TDDProcedureDef) : String; override;
    // Empty: an Oracle schema is a user
    Function CreateSchemaSQL(ASchema : TDDSchemaDef) : String; override;
    // CREATE TYPE ... AS OBJECT for composite types; empty for enums and aliases
    Function CreateUserTypeSQL(AUserType : TDDUserTypeDef) : String; override;
    // COMMENT ON TABLE or COLUMN; empty for objects without comments in Oracle
    Function CreateCommentSQL(AObjectType : TObjectType; const AObjectName, AComment : String) : String; override;
    // GRANT, with the column list repeated per privilege; empty if no privilege exists in Oracle
    Function CreateGrantSQL(AGrant : TDDGrantDef) : String; override;
    // REVOKE
    Function RevokeGrantSQL(AGrant : TDDGrantDef) : String; override;
    // Empty: Oracle has no domains
    Function DropDomainSQL(ADomain : TDDDomainDef) : String; override;
    // Empty: an Oracle schema is a user
    Function DropSchemaSQL(ASchema : TDDSchemaDef) : String; override;
    // DROP TYPE for composite types; empty for enums and aliases
    Function DropUserTypeSQL(AUserType : TDDUserTypeDef) : String; override;
    // ALTER TABLE ... DROP COLUMN
    Function DropFieldSQL(AField : TDDFieldDef) : String; override;
    // ALTER TABLE ... MODIFY (field type)
    Function AlterFieldTypeSQL(AField : TDDFieldDef) : String; override;
    // ALTER TABLE ... MODIFY (field NULL | NOT NULL)
    Function AlterFieldNullSQL(AField : TDDFieldDef) : String; override;
    // ALTER TABLE ... MODIFY (field DEFAULT expression | NULL)
    Function AlterFieldDefaultSQL(AField : TDDFieldDef) : String; override;
    // ALTER SEQUENCE ... RESTART START WITH the value that follows AValue
    Function SetSequenceValueSQL(ASequence : TDDSequenceDef; AValue : Int64) : String; override;
    // Sequence and trigger for identity fields when the target version has no identity columns
    Procedure CreateTableExtraSQLStrings(ATable : TDDTableDef; ADDL, AProcedural : TStrings); override;
  end;

  { TSQLDBOracleDDEngine }

  // Import of the schema of the connected user from the Oracle USER_* and ALL_* views.
  TSQLDBOracleDDEngine = Class(TSQLDBDDEngine)
  Private
    FInfoConnection : TSQLConnection;
    FServerVersion : String;
    FServerMajor : Integer;
    FServerMinor : Integer;
    FCurrentUser : String;
    procedure CheckServerInfo;
    function ServerAtLeast(AMajor, AMinor : Integer) : Boolean;
    function OpenQuery(const ASQL : String; const AParams : Array of const) : TSQLQuery;
    function GetNameList(const ASQL : String; AList : TStrings) : Integer;
    function NameList(const ASQL, AName : String) : String;
    function WithComments : Boolean;
    function QualifiedName(const AOwner, AName : String) : String;
    function CleanExpression(const AText : String) : String;
    procedure StampDictionary(ADictionary : TFPDataDictionary);
    function StoredTableName(ATable : TDDTableDef) : String;
    function ImportColumns(const ATableName : String; AFields : TDDFieldDefs) : Integer;
    procedure DetectSequenceTriggers(const ATableName : String; ATable : TDDTableDef);
    function ArgumentTypeName(Q : TDataset) : String;
    procedure ImportParams(AProc : TDDProcedureDef; const AName, AParamText : String);
    procedure CollectGrants(AGrants : TDDGrantDefs);
  Protected
    // Version of the attached server, read once per connection; empty without a connection
    function GetServerVersion : String; override;
    Function CreateConnection(AConnectString  : String) : TSQLConnection; override;
  Public
    // Description shown in engine lists
    Class function Description : string; override;
    // Database type name: Oracle
    Class function DBType : String; override;
    // Kinds of objects the engine imports
    Class function EngineCapabilities : TFPDDEngineCapabilities; override;
    // Name of the SQL dialect: Oracle
    Class function SQLDialect : String; override;
    // Forget the cached server information
    Procedure Disconnect; override;
    // Oracle SQL engine with TargetVersion set to the server version
    Function CreateSQLEngine : TFPDDSQLEngine; override;
    // Names of the tables of the connected user, without materialized view and recycle bin tables
    Function GetTableList(List : TStrings) : Integer; override;
    // Import comment, temporary kind, primary key name and fields of a table
    Function ImportFields(Table : TDDTableDef) : Integer; override;
    // Import the indexes of a table, including the ones backing constraints
    Function ImportIndexes(Table : TDDTableDef) : Integer; override;
    // Import the foreign keys of a table
    Function ImportForeignKeys(ATable : TDDTableDef) : Integer; override;
    // Import the check constraints of a table, without the ones Oracle creates for NOT NULL
    Function ImportCheckConstraints(ATable : TDDTableDef) : Integer; override;
    // Import the unique constraints of a table
    Function ImportUniqueConstraints(ATable : TDDTableDef) : Integer; override;
    // Names of the sequences, without the ones of identity columns
    Function GetSequenceList(List : TStrings) : Integer; override;
    // Import the sequences named in List; the start value is the next value of the sequence
    Function ImportSequences(Sequences : TDDSequenceDefs; List : TStrings; UpdateExisting : Boolean) : Integer; override;
    // Names of the views and materialized views
    Function GetViewList(AList : TStrings) : Integer; override;
    // Import the views and materialized views named in AList
    Function ImportViews(AViews : TDDViewDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Names of the table, view and schema triggers
    Function GetTriggerList(AList : TStrings) : Integer; override;
    // Import the triggers named in AList
    Function ImportTriggers(ATriggers : TDDTriggerDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Names of the standalone procedures and functions
    Function GetProcedureList(AList : TStrings) : Integer; override;
    // Import the procedures and functions named in AList
    Function ImportProcedures(AProcedures : TDDProcedureDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Names of the roles that receive grants on objects of the connected user
    Function GetRoleList(AList : TStrings) : Integer; override;
    // Import the roles named in AList
    Function ImportRoles(ARoles : TDDRoleDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Import the grants on tables, views, sequences, columns and routines of the connected user
    Function ImportGrants(AGrants : TDDGrantDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
  end;

// Map an Oracle type declaration to a portable type; ASize is the length or scale, APrecision the precision
Function OracleNativeTypeToFieldType(const ADBTypeName : String; out ASize, APrecision : Integer) : TFieldType;

Procedure RegisterOracleDDEngine;
Procedure UnRegisterOracleDDEngine;


implementation

{$IFDEF FPC_DOTTEDUNITS}
uses Data.SqlDb.Oracle, System.StrUtils;
{$ELSE FPC_DOTTEDUNITS}
uses oracleconnection, strutils;
{$ENDIF FPC_DOTTEDUNITS}

Resourcestring
  SErrOracleTableNotFound = 'Oracle table "%s" not found';

Const
  OracleDialectName = 'Oracle';
  OracleReservedWords : Array[0..109] of String = (
    'ACCESS','ADD','ALL','ALTER','AND','ANY','AS','ASC','AUDIT','BETWEEN',
    'BY','CHAR','CHECK','CLUSTER','COLUMN','COLUMN_VALUE','COMMENT','COMPRESS','CONNECT','CREATE',
    'CURRENT','DATE','DECIMAL','DEFAULT','DELETE','DESC','DISTINCT','DROP','ELSE','EXCLUSIVE',
    'EXISTS','FILE','FLOAT','FOR','FROM','GRANT','GROUP','HAVING','IDENTIFIED','IMMEDIATE',
    'IN','INCREMENT','INDEX','INITIAL','INSERT','INTEGER','INTERSECT','INTO','IS','LEVEL',
    'LIKE','LOCK','LONG','MAXEXTENTS','MINUS','MLSLABEL','MODE','MODIFY','NESTED_TABLE_ID','NOAUDIT',
    'NOCOMPRESS','NOT','NOWAIT','NULL','NUMBER','OF','OFFLINE','ON','ONLINE','OPTION',
    'OR','ORDER','PCTFREE','PRIOR','PUBLIC','RAW','RENAME','RESOURCE','REVOKE','ROW',
    'ROWID','ROWNUM','ROWS','SELECT','SESSION','SET','SHARE','SIZE','SMALLINT','START',
    'SUCCESSFUL','SYNONYM','SYSDATE','TABLE','THEN','TO','TRIGGER','UID','UNION','UNIQUE',
    'UPDATE','USER','VALIDATE','VALUES','VARCHAR','VARCHAR2','VIEW','WHENEVER','WHERE','WITH');
  ListSeparator = #1;
  EmptyBlock = 'BEGIN'+LineEnding+'  NULL;'+LineEnding+'END;';
  ObjectTypeSubquery = '(SELECT MIN(o.object_type) FROM user_objects o WHERE o.object_name = p.table_name'
                       +' AND o.object_type IN (''TABLE'',''VIEW'',''MATERIALIZED VIEW'',''SEQUENCE'','
                       +'''PROCEDURE'',''FUNCTION''))';

procedure RegisterOracleDDEngine;
begin
  RegisterDictionaryEngine(TSQLDBORACLEDDEngine);
end;

procedure UnRegisterOracleDDEngine;
begin
  UnRegisterDictionaryEngine(TSQLDBORACLEDDEngine);
end;

{ ---------------------------------------------------------------------
  Text helpers
  ---------------------------------------------------------------------}

// True if AWord is an Oracle reserved word, case insensitive.
function IsOracleReserved(const AWord : String) : Boolean;

Var
  S,lWord : String;

begin
  Result:=False;
  lWord:=UpperCase(AWord);
  For S in OracleReservedWords do
    if S=lWord then
      Exit(True);
end;


// True if AName means the same without quotes: upper case, valid characters and not reserved.
function IsPlainUpperName(const AName : String) : Boolean;

Var
  I : Integer;

begin
  Result:=(AName<>'') and (AName[1] in ['A'..'Z']);
  I:=2;
  While Result and (I<=Length(AName)) do
    begin
    Result:=AName[I] in ['A'..'Z','0'..'9','_','$','#'];
    Inc(I);
    end;
  Result:=Result and not IsOracleReserved(AName);
end;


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


// Type declaration without its parenthesized arguments, e.g. TIMESTAMP WITH TIME ZONE for TIMESTAMP(6) WITH TIME ZONE.
function StripTypeArguments(const ADBTypeName : String) : String;

Var
  I,lDepth : Integer;

begin
  Result:='';
  lDepth:=0;
  For I:=1 to Length(ADBTypeName) do
    case ADBTypeName[I] of
      '(' : Inc(lDepth);
      ')' : Dec(lDepth);
    else
      if lDepth=0 then
        Result:=Result+ADBTypeName[I];
    end;
  While Pos('  ',Result)>0 do
    Result:=StringReplace(Result,'  ',' ',[rfReplaceAll]);
  Result:=Trim(Result);
end;


// Arguments of the first parenthesized group of a type declaration, split at the commas.
procedure TypeArguments(const ADBTypeName : String; AList : TStrings);

Var
  P,Q : Integer;

begin
  AList.Clear;
  P:=Pos('(',ADBTypeName);
  if P=0 then
    Exit;
  Q:=PosEx(')',ADBTypeName,P);
  if Q=0 then
    Q:=Length(ADBTypeName)+1;
  SplitList(Copy(ADBTypeName,P+1,Q-P-1),',',AList);
end;


// Leading integer of a type argument such as 40 CHAR; -1 for *, 0 if there is none.
function TypeArgumentValue(AList : TStrings; AIndex : Integer) : Integer;

Var
  S : String;
  I : Integer;

begin
  Result:=0;
  if AIndex>=AList.Count then
    Exit;
  S:=Trim(AList[AIndex]);
  if S='*' then
    Exit(-1);
  I:=1;
  While (I<=Length(S)) and (S[I] in ['0'..'9','-']) do
    Inc(I);
  Result:=StrToIntDef(Copy(S,1,I-1),0);
end;


function OracleNativeTypeToFieldType(const ADBTypeName: String; out ASize, APrecision: Integer): TFieldType;

Var
  lName : String;
  lArgs : TStringList;
  lArg1,lArg2,lCount : Integer;

begin
  ASize:=0;
  APrecision:=0;
  lName:=UpperCase(StripTypeArguments(ADBTypeName));
  lArgs:=TStringList.Create;
  try
    TypeArguments(ADBTypeName,lArgs);
    lCount:=lArgs.Count;
    lArg1:=TypeArgumentValue(lArgs,0);
    lArg2:=TypeArgumentValue(lArgs,1);
  finally
    lArgs.Free;
  end;
  case lName of
    'NUMBER','NUMERIC','DECIMAL','DEC' :
      if lCount=0 then
        Result:=ftFMTBcd
      else if lArg1=-1 then
        begin
        Result:=ftFMTBcd;
        APrecision:=38;
        ASize:=lArg2;
        end
      else if lArg2=0 then
        begin
        if lArg1<=5 then
          Result:=ftSmallint
        else if lArg1<=10 then
          Result:=ftInteger
        else if lArg1<=19 then
          Result:=ftLargeint
        else
          begin
          Result:=ftFMTBcd;
          APrecision:=lArg1;
          end;
        end
      else
        begin
        if (lArg2>0) and (lArg1<=18) then
          Result:=ftBCD
        else
          Result:=ftFMTBcd;
        APrecision:=lArg1;
        ASize:=lArg2;
        end;
    'INTEGER','INT' : Result:=ftInteger;
    'SMALLINT' : Result:=ftSmallint;
    'FLOAT','DOUBLE PRECISION','REAL','BINARY_DOUBLE' : Result:=ftFloat;
    'BINARY_FLOAT' : Result:=ftSingle;
    'VARCHAR2','VARCHAR','CHARACTER VARYING' :
      begin
      Result:=ftString;
      ASize:=lArg1;
      end;
    'NVARCHAR2','NATIONAL CHARACTER VARYING' :
      begin
      Result:=ftWideString;
      ASize:=lArg1;
      end;
    'CHAR','CHARACTER' :
      begin
      Result:=ftFixedChar;
      ASize:=lArg1;
      end;
    'NCHAR','NATIONAL CHARACTER' :
      begin
      Result:=ftFixedWideChar;
      ASize:=lArg1;
      end;
    'DATE' : Result:=ftDate;
    'TIMESTAMP','TIMESTAMP WITH TIME ZONE','TIMESTAMP WITH LOCAL TIME ZONE' : Result:=ftDateTime;
    'INTERVAL DAY TO SECOND','INTERVAL YEAR TO MONTH' : Result:=ftOraInterval;
    'CLOB','LONG','XMLTYPE','JSON' : Result:=ftMemo;
    'NCLOB' : Result:=ftWideMemo;
    'BLOB','LONG RAW','BFILE' : Result:=ftBlob;
    'RAW' :
      begin
      Result:=ftVarBytes;
      ASize:=lArg1;
      end;
    'BOOLEAN','PL/SQL BOOLEAN' : Result:=ftBoolean;
    'ROWID' :
      begin
      Result:=ftString;
      ASize:=18;
      end;
    'UROWID' :
      begin
      Result:=ftString;
      ASize:=lArg1;
      end;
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
  lType:=OracleNativeTypeToFieldType(ADBTypeName,lSize,lPrecision);
  Result:=(lType<>ftUnknown) and ((lType<>AFieldType) or (lSize<>ASize) or (lPrecision<>APrecision));
end;


// Expression text without needless quotes around identifiers and without the schema AOwner in front of names.
function CleanOracleExpression(const AText, AOwner : String) : String;

Var
  I,lStart : Integer;
  lName : String;

begin
  Result:='';
  I:=1;
  While I<=Length(AText) do
    case AText[I] of
      '''' :
        begin
        lStart:=I;
        Inc(I);
        While (I<=Length(AText)) and (AText[I]<>'''') do
          Inc(I);
        Result:=Result+Copy(AText,lStart,I-lStart+1);
        Inc(I);
        end;
      '"' :
        begin
        lStart:=I+1;
        I:=lStart;
        While (I<=Length(AText)) and (AText[I]<>'"') do
          Inc(I);
        lName:=Copy(AText,lStart,I-lStart);
        Inc(I);
        if (AOwner<>'') and (lName=AOwner) and (I<=Length(AText)) and (AText[I]='.') then
          Inc(I)
        else if IsPlainUpperName(lName) then
          Result:=Result+lName
        else
          Result:=Result+'"'+lName+'"';
        end;
    else
      Result:=Result+AText[I];
      Inc(I);
    end;
  Result:=Trim(Result);
end;


// True if ACondition has the form of the check Oracle creates for a NOT NULL column: "NAME" IS NOT NULL.
function IsNotNullCheck(const ACondition : String) : Boolean;

Var
  S : String;
  P : Integer;

begin
  S:=Trim(ACondition);
  Result:=(Length(S)>2) and (S[1]='"');
  if Result then
    begin
    P:=PosEx('"',S,2);
    Result:=(P>0) and (Trim(Copy(S,P+1,Length(S)-P))='IS NOT NULL');
    end;
end;


// Sequence of a default of the form Sequence.NEXTVAL, empty for other defaults.
function DefaultSequenceName(const ADefault : String) : String;

Var
  S : String;
  I : Integer;

begin
  Result:='';
  S:=Trim(ADefault);
  if not AnsiEndsText('.NEXTVAL',S) then
    Exit;
  S:=Copy(S,1,Length(S)-8);
  if S='' then
    Exit;
  For I:=1 to Length(S) do
    if not (S[I] in ['A'..'Z','a'..'z','0'..'9','_','$','#','"','.']) then
      Exit;
  Result:=S;
end;


// Position after the comment or quoted text that starts at AIndex in S, or AIndex if none starts there.
function SkipNonCode(const S : String; AIndex : Integer) : Integer;

Var
  lEnd : Char;

begin
  Result:=AIndex;
  if (Result<Length(S)) and (S[Result]='-') and (S[Result+1]='-') then
    begin
    While (Result<=Length(S)) and not (S[Result] in [#10,#13]) do
      Inc(Result);
    end
  else if (Result<Length(S)) and (S[Result]='/') and (S[Result+1]='*') then
    begin
    Result:=PosEx('*/',S,Result+2);
    if Result=0 then
      Result:=Length(S)+1
    else
      Inc(Result,2);
    end
  else if S[Result] in ['''','"'] then
    begin
    lEnd:=S[Result];
    Inc(Result);
    While (Result<=Length(S)) and (S[Result]<>lEnd) do
      Inc(Result);
    Inc(Result);
    end;
end;


// Position after the word that starts at AIndex in S.
function WordEnd(const S : String; AIndex : Integer) : Integer;

begin
  Result:=AIndex;
  While (Result<=Length(S)) and (S[Result] in ['A'..'Z','a'..'z','0'..'9','_','$','#','.']) do
    Inc(Result);
end;


// Split the source of a procedure or function into its parameter list and the body after IS or AS.
procedure SplitRoutineSource(const ASource : String; out AParams, ABody : String);

Var
  I,J,lClose : Integer;
  lWord : String;
  lSeenName,lSeenParams : Boolean;

begin
  AParams:='';
  ABody:='';
  I:=1;
  lSeenName:=False;
  lSeenParams:=False;
  While I<=Length(ASource) do
    begin
    J:=SkipNonCode(ASource,I);
    if J<>I then
      begin
      lSeenName:=lSeenName or (ASource[I]='"');
      I:=J;
      end
    else if (ASource[I]='(') and not lSeenParams then
      begin
      lSeenParams:=True;
      lClose:=MatchingParen(ASource,I);
      if lClose=0 then
        lClose:=Length(ASource);
      AParams:=Trim(Copy(ASource,I+1,lClose-I-1));
      I:=lClose+1;
      end
    else if ASource[I] in ['A'..'Z','a'..'z','_'] then
      begin
      J:=WordEnd(ASource,I);
      lWord:=UpperCase(Copy(ASource,I,J-I));
      if lSeenName and ((lWord='IS') or (lWord='AS')) then
        begin
        ABody:=Copy(ASource,J,Length(ASource)-J+1);
        While (ABody<>'') and (ABody[1] in [' ',#9]) do
          Delete(ABody,1,1);
        if (ABody<>'') and (ABody[1]=#13) then
          Delete(ABody,1,1);
        if (ABody<>'') and (ABody[1]=#10) then
          Delete(ABody,1,1);
        ABody:=TrimRight(ABody);
        Exit;
        end;
      if (lWord<>'PROCEDURE') and (lWord<>'FUNCTION') and (lWord<>'EDITIONABLE') and (lWord<>'NONEDITIONABLE') then
        lSeenName:=True;
      I:=J;
      end
    else
      Inc(I);
    end;
end;


// Split S at the commas that are not inside parentheses, quotes or comments.
procedure SplitTopLevel(const S : String; AList : TStrings);

Var
  I,J,lDepth,lStart : Integer;

begin
  AList.Clear;
  if Trim(S)='' then
    Exit;
  lDepth:=0;
  lStart:=1;
  I:=1;
  While I<=Length(S) do
    begin
    J:=SkipNonCode(S,I);
    if J<>I then
      I:=J
    else
      begin
      case S[I] of
        '(' : Inc(lDepth);
        ')' : Dec(lDepth);
        ',' :
          if lDepth=0 then
            begin
            AList.Add(Trim(Copy(S,lStart,I-lStart)));
            lStart:=I+1;
            end;
      end;
      Inc(I);
      end;
    end;
  AList.Add(Trim(Copy(S,lStart,Length(S)-lStart+1)));
end;


// Default value in a parameter declaration: the text after DEFAULT or :=, empty if there is none.
function ParamDefault(const ADeclaration : String) : String;

Var
  I,J : Integer;

begin
  Result:='';
  I:=1;
  While I<=Length(ADeclaration) do
    begin
    J:=SkipNonCode(ADeclaration,I);
    if J<>I then
      I:=J
    else if (ADeclaration[I]=':') and (I<Length(ADeclaration)) and (ADeclaration[I+1]='=') then
      Exit(Trim(Copy(ADeclaration,I+2,Length(ADeclaration)-I-1)))
    else if ADeclaration[I] in ['A'..'Z','a'..'z','_'] then
      begin
      J:=WordEnd(ADeclaration,I);
      if SameText(Copy(ADeclaration,I,J-I),'DEFAULT') then
        Exit(Trim(Copy(ADeclaration,J,Length(ADeclaration)-J+1)));
      I:=J;
      end
    else
      Inc(I);
    end;
end;


// Value of option AName, e.g. START WITH, in the IDENTITY_OPTIONS text of USER_TAB_IDENTITY_COLS.
function IdentityOption(const AOptions, AName : String) : Int64;

Var
  P,Q : Integer;

begin
  Result:=0;
  P:=Pos(AName+':',AOptions);
  if P=0 then
    Exit;
  P:=P+Length(AName)+1;
  Q:=PosEx(',',AOptions,P);
  if Q=0 then
    Q:=Length(AOptions)+1;
  Result:=StrToInt64Def(Trim(Copy(AOptions,P,Q-P)),0);
end;


// Declaration of a column type from the columns of USER_TAB_COLS.
function ColumnTypeName(Q : TDataset; const ACurrentUser : String) : String;

Var
  lType,lOwner : String;

begin
  lType:=Q.FieldByName('data_type').AsString;
  case lType of
    'NUMBER' :
      if Q.FieldByName('data_precision').IsNull then
        begin
        if Q.FieldByName('data_scale').IsNull then
          Result:='NUMBER'
        else
          Result:='NUMBER(*,'+Q.FieldByName('data_scale').AsString+')';
        end
      else if Q.FieldByName('data_scale').IsNull or (Q.FieldByName('data_scale').AsInteger=0) then
        Result:='NUMBER('+Q.FieldByName('data_precision').AsString+')'
      else
        Result:='NUMBER('+Q.FieldByName('data_precision').AsString+','+Q.FieldByName('data_scale').AsString+')';
    'FLOAT' :
      if Q.FieldByName('data_precision').IsNull then
        Result:='FLOAT'
      else
        Result:='FLOAT('+Q.FieldByName('data_precision').AsString+')';
    'VARCHAR2','CHAR' :
      if Q.FieldByName('char_used').AsString='C' then
        Result:=lType+'('+Q.FieldByName('char_length').AsString+' CHAR)'
      else
        Result:=lType+'('+Q.FieldByName('char_length').AsString+' BYTE)';
    'NVARCHAR2','NCHAR' :
      Result:=lType+'('+Q.FieldByName('char_length').AsString+')';
    'RAW','UROWID' :
      Result:=lType+'('+Q.FieldByName('data_length').AsString+')';
  else
    lOwner:=Q.FieldByName('data_type_owner').AsString;
    if (lOwner<>'') and (lOwner<>ACurrentUser) and (lOwner<>'SYS') and (lOwner<>'PUBLIC') then
      Result:=lOwner+'.'+lType
    else
      Result:=lType;
  end;
end;


// SQL text of a referential action, empty for no clause.
function ForeignKeyActionString(AAction : TDDForeignKeyAction) : String;

begin
  case AAction of
    faCascade : Result:='CASCADE';
    faSetNull : Result:='SET NULL';
  else
    Result:='';
  end;
end;


// True if the field gets an identity: an identity kind, or an auto-increment type without kind.
function IsIdentityField(FD : TDDFieldDef) : Boolean;

begin
  Result:=(FD.IdentityKind in [ikByDefault,ikAlways]) or ((FD.FieldType=ftAutoInc) and (FD.IdentityKind=ikNone));
end;


// Dictionary of a collection item, Nil if it does not belong to one.
function ItemDictionary(AItem : TCollectionItem) : TFPDataDictionary;

begin
  Result:=Nil;
  if Assigned(AItem) and (AItem.Collection is TDDObjectDefs) then
    Result:=TDDObjectDefs(AItem.Collection).DataDictionary
  else if Assigned(AItem) and (AItem.Collection is TDDTableCollection) then
    Result:=TDDTableCollection(AItem.Collection).DataDictionary;
end;


{ ---------------------------------------------------------------------
  TFPDDOracleSQLEngine
  ---------------------------------------------------------------------}

class function TFPDDOracleSQLEngine.DialectName: String;

begin
  Result:=OracleDialectName;
end;


procedure TFPDDOracleSQLEngine.FillReservedWords(AList: TStrings);

Var
  S : String;

begin
  For S in OracleReservedWords do
    AList.Add(S);
end;


function TFPDDOracleSQLEngine.GetSupportsIdentity: Boolean;

begin
  Result:=TargetVersionAtLeast(12);
end;


function TFPDDOracleSQLEngine.GetMaxIdentifierLength: Integer;

begin
  if TargetVersionAtLeast(12,2) then
    Result:=128
  else
    Result:=30;
end;


function TFPDDOracleSQLEngine.GetSupportsDomains: Boolean;

begin
  Result:=False;
end;


function TFPDDOracleSQLEngine.NeedsQuoting(const AIdentifier: String): Boolean;

Var
  lUpper,lLower : Boolean;
  C : Char;
  I : Integer;

begin
  Result:=False;
  if AIdentifier='' then
    Exit;
  Result:=not (AIdentifier[1] in ['A'..'Z','a'..'z']);
  I:=2;
  While (not Result) and (I<=Length(AIdentifier)) do
    begin
    Result:=not (AIdentifier[I] in ['A'..'Z','a'..'z','0'..'9','_','$','#']);
    Inc(I);
    end;
  if Result then
    Exit;
  lUpper:=False;
  lLower:=False;
  For C in AIdentifier do
    if C in ['A'..'Z'] then
      lUpper:=True
    else if C in ['a'..'z'] then
      lLower:=True;
  Result:=(lUpper and lLower) or IsReservedWord(AIdentifier);
end;


function TFPDDOracleSQLEngine.NativeTypeToFieldType(const ADBTypeName: String; out ASize, APrecision: Integer): TFieldType;

begin
  Result:=OracleNativeTypeToFieldType(ADBTypeName,ASize,APrecision);
end;


function TFPDDOracleSQLEngine.ProceduralTerminatorLine: String;

begin
  Result:='/';
end;


function TFPDDOracleSQLEngine.GetSupportsSchemas: Boolean;

begin
  Result:=False;
end;


function TFPDDOracleSQLEngine.QualifiedName(const ASchemaName, AName: String): String;

begin
  Result:=IdentifierString(AName);
  if ASchemaName<>'' then
    Result:=IdentifierString(ASchemaName)+'.'+Result;
end;


function TFPDDOracleSQLEngine.GetSupportsComments: Boolean;

begin
  Result:=True;
end;


function TFPDDOracleSQLEngine.GetSupportsExpressionIndexes: Boolean;

begin
  Result:=True;
end;


function TFPDDOracleSQLEngine.GetSupportsIfNotExists: Boolean;

begin
  Result:=TargetVersionAtLeast(23);
end;


function TFPDDOracleSQLEngine.FieldTypeString(ft: TFieldType; ASize, APrecision: Integer): String;

begin
  case ft of
    ftString :
      if ASize>0 then
        Result:=Format('VARCHAR2(%d CHAR)',[ASize])
      else
        Result:='VARCHAR2(4000)';
    ftWideString :
      if ASize>0 then
        Result:=Format('NVARCHAR2(%d)',[ASize])
      else
        Result:='NVARCHAR2(2000)';
    ftFixedChar :
      if ASize>0 then
        Result:=Format('CHAR(%d CHAR)',[ASize])
      else
        Result:='CHAR';
    ftFixedWideChar :
      if ASize>0 then
        Result:=Format('NCHAR(%d)',[ASize])
      else
        Result:='NCHAR';
    ftSmallint,ftShortint,ftByte : Result:='NUMBER(5)';
    ftInteger,ftWord,ftAutoInc : Result:='NUMBER(10)';
    ftLargeint,ftLongWord : Result:='NUMBER(19)';
    ftBoolean :
      if TargetVersionAtLeast(23) then
        Result:='BOOLEAN'
      else
        Result:='NUMBER(1)';
    ftFloat,ftExtended : Result:='BINARY_DOUBLE';
    ftSingle : Result:='BINARY_FLOAT';
    ftCurrency : Result:='NUMBER(19,4)';
    ftBCD,ftFMTBcd :
      if APrecision>0 then
        Result:=Format('NUMBER(%d,%d)',[APrecision,ASize])
      else
        Result:='NUMBER';
    ftDate : Result:='DATE';
    ftTime,ftDateTime,ftTimeStamp,ftOraTimeStamp : Result:='TIMESTAMP';
    ftOraInterval : Result:='INTERVAL DAY TO SECOND';
    ftBytes,ftVarBytes :
      if ASize>0 then
        Result:=Format('RAW(%d)',[ASize])
      else
        Result:='RAW(2000)';
    ftBlob,ftGraphic,ftTypedBinary,ftOraBlob,ftParadoxOle,ftDBaseOle : Result:='BLOB';
    ftMemo,ftFmtMemo,ftOraClob : Result:='CLOB';
    ftWideMemo : Result:='NCLOB';
    ftGuid : Result:='CHAR(38)';
  else
    Result:=inherited FieldTypeString(ft,ASize,APrecision);
  end;
end;


function TFPDDOracleSQLEngine.TypeDeclaration(AFieldType: TFieldType; ASize, APrecision: Integer;
  const ADBTypeName: String; ADictionary: TFPDataDictionary): String;

begin
  if (ADBTypeName<>'') and ((AFieldType=ftUnknown)
     or (UseNativeTypes(ADictionary) and not NativeTypeChanged(ADBTypeName,AFieldType,ASize,APrecision))) then
    Result:=ADBTypeName
  else
    Result:=FieldTypeString(AFieldType,ASize,APrecision);
end;


function TFPDDOracleSQLEngine.ParamTypeString(AFieldType: TFieldType; ASize, APrecision: Integer;
  const ADBTypeName: String; ADictionary: TFPDataDictionary): String;

begin
  if (ADBTypeName<>'') and ((AFieldType=ftUnknown) or UseNativeTypes(ADictionary)) then
    Result:=StripTypeArguments(ADBTypeName)
  else if AFieldType=ftBoolean then
    Result:='BOOLEAN'
  else if AFieldType=ftUnknown then
    Result:='NUMBER'
  else
    Result:=StripTypeArguments(FieldTypeString(AFieldType,ASize,APrecision));
end;


function TFPDDOracleSQLEngine.FieldDataTypeString(FD: TDDFieldDef): String;

Var
  D : TDDDomainDef;
  DD : TFPDataDictionary;

begin
  DD:=FD.DataDictionary;
  D:=Nil;
  if FD.DomainName<>'' then
    begin
    D:=FD.Domain;
    if (D=Nil) and Assigned(DD) then
      D:=DD.Domains.FindDomain(FD.DomainName);
    end;
  if Assigned(D) then
    Result:=TypeDeclaration(D.FieldType,D.Size,D.Precision,D.DBTypeName,DD)
  else if FieldUserType(FD)<>Nil then
    Result:=inherited FieldTypeString(FD)
  else
    Result:=TypeDeclaration(FD.FieldType,FD.Size,FD.Precision,FD.DBTypeName,DD);
end;


function TFPDDOracleSQLEngine.IdentityString(FD: TDDFieldDef): String;

Var
  lStart,lIncrement : Int64;

begin
  if FD.IdentityKind=ikAlways then
    Result:=' GENERATED ALWAYS AS IDENTITY'
  else
    Result:=' GENERATED BY DEFAULT ON NULL AS IDENTITY';
  lStart:=FD.IdentityStart;
  lIncrement:=FD.IdentityIncrement;
  if ((lStart=0) or (lStart=1)) and ((lIncrement=0) or (lIncrement=1)) then
    Exit;
  if lStart=0 then
    lStart:=1;
  if lIncrement=0 then
    lIncrement:=1;
  Result:=Result+Format(' (START WITH %d INCREMENT BY %d)',[lStart,lIncrement]);
end;


function TFPDDOracleSQLEngine.FieldDeclarationString(FD: TDDFieldDef): String;

Var
  S : String;

begin
  Result:=FieldNameString(FD)+' '+FieldDataTypeString(FD);
  if FD.Collation<>'' then
    Result:=Result+' COLLATE '+IdentifierString(FD.Collation);
  if FD.ComputedExpression<>'' then
    Result:=Result+' GENERATED ALWAYS AS ('+StripOuterParens(FD.ComputedExpression)+') VIRTUAL'
  else if IsIdentityField(FD) then
    begin
    if SupportsIdentity then
      Result:=Result+IdentityString(FD);
    end
  else if FD.DBDefault<>'' then
    Result:=Result+' DEFAULT '+FD.DBDefault;
  if FD.Required then
    Result:=Result+' NOT NULL';
  S:=FieldCheckString(FD);
  if S<>'' then
    Result:=Result+' '+S;
end;


function TFPDDOracleSQLEngine.CreateCreateSQL(Fields, KeyFields: TFPDDFieldList): String;

begin
  Result:=inherited CreateCreateSQL(Fields,KeyFields);
  if Assigned(TableDef) and (TableDef.Temporary in [tmpLocalDeleteRows,tmpLocalPreserveRows]) then
    Result:=StringReplace(Result,'CREATE LOCAL TEMPORARY TABLE','CREATE GLOBAL TEMPORARY TABLE',[]);
end;


function TFPDDOracleSQLEngine.CreateIndexSQL(Index: TDDIndexDef): String;

Var
  lFields,lDesc : TStringList;
  lColumns : String;
  I : Integer;

begin
  Result:='CREATE ';
  if ixUnique in Index.Options then
    Result:=Result+'UNIQUE '
  else if SameText(Index.IndexMethod,'BITMAP') then
    Result:=Result+'BITMAP ';
  Result:=Result+'INDEX '+IdentifierString(Index.IndexName)+' ON '+ObjectTableReference(Index);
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
      lDesc.CaseSensitive:=False;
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
end;


function TFPDDOracleSQLEngine.CreateForeignKeySQL(ForeignKey: TDDForeignKeyDef): String;

Var
  S : String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(ForeignKey)+' ADD CONSTRAINT '+IdentifierString(ForeignKey.KeyName)
          +' FOREIGN KEY ('+NameListString(ForeignKey.KeyFields)+') REFERENCES '
          +TableReference(ForeignKey.ReferencesTable,ItemDictionary(ForeignKey));
  if ForeignKey.ReferencedFields<>'' then
    Result:=Result+' ('+NameListString(ForeignKey.ReferencedFields)+')';
  S:=ForeignKeyActionString(ForeignKey.OnDelete);
  if S<>'' then
    Result:=Result+' ON DELETE '+S;
  case ForeignKey.Deferrable of
    dfInitiallyImmediate : Result:=Result+' DEFERRABLE';
    dfInitiallyDeferred : Result:=Result+' DEFERRABLE INITIALLY DEFERRED';
  else
    ;
  end;
end;


function TFPDDOracleSQLEngine.CreateSequenceSQL(Sequence: TDDSequenceDef): String;

begin
  Result:='CREATE SEQUENCE '+QualifiedName(Sequence.SchemaName,Sequence.SequenceName);
  if Sequence.StartValue<>0 then
    Result:=Result+' START WITH '+IntToStr(Sequence.StartValue);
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
  if Sequence.Cycle then
    Result:=Result+' CYCLE';
  if Sequence.CacheSize=1 then
    Result:=Result+' NOCACHE'
  else if Sequence.CacheSize>1 then
    Result:=Result+' CACHE '+IntToStr(Sequence.CacheSize);
end;


function TFPDDOracleSQLEngine.CreateDomainSQL(Domain: TDDDomainDef): String;

begin
  Result:='';
end;


function TFPDDOracleSQLEngine.CreateViewSQL(AView: TDDViewDef): String;

Var
  lSource : String;

begin
  if AView.Materialized then
    Result:='CREATE MATERIALIZED VIEW '
  else
    Result:='CREATE OR REPLACE VIEW ';
  Result:=Result+QualifiedName(AView.SchemaName,AView.ViewName);
  if AView.ColumnNames<>'' then
    Result:=Result+' ('+NameListString(AView.ColumnNames)+')';
  lSource:=TrimRight(AView.Source);
  While (lSource<>'') and (lSource[Length(lSource)]=';') do
    lSource:=TrimRight(Copy(lSource,1,Length(lSource)-1));
  Result:=Result+' AS'+LineEnding+lSource;
  if (not AView.Materialized) and (AView.CheckOption in [vcLocal,vcCascaded]) then
    Result:=Result+LineEnding+'WITH CHECK OPTION';
end;


function TFPDDOracleSQLEngine.CreateTriggerSQL(ATrigger: TDDTriggerDef): String;

Const
  TimingNames : Array[TDDTriggerTiming] of String = ('BEFORE','AFTER','INSTEAD OF');
  EventNames : Array[TDDTriggerEvent] of String = ('INSERT','UPDATE','DELETE','TRUNCATE',
    'LOGON','LOGOFF','','','','DDL');

Var
  E : TDDTriggerEvent;
  lEvents,lBody,lTable : String;

begin
  lEvents:='';
  For E in ATrigger.Events do
    if EventNames[E]<>'' then
      begin
      if lEvents<>'' then
        lEvents:=lEvents+' OR ';
      lEvents:=lEvents+EventNames[E];
      if (E=teUpdate) and (ATrigger.UpdateFields<>'') then
        lEvents:=lEvents+' OF '+NameListString(ATrigger.UpdateFields);
      end;
  if ATrigger.TableName='' then
    lTable:='SCHEMA'
  else
    lTable:=TableReference(ATrigger.TableName,ItemDictionary(ATrigger));
  lBody:=Trim(ATrigger.Body);
  if lBody='' then
    lBody:=EmptyBlock;
  if AnsiStartsText('COMPOUND TRIGGER',lBody) then
    Exit('CREATE OR REPLACE TRIGGER '+IdentifierString(ATrigger.TriggerName)+' FOR '+lEvents+' ON '+lTable
         +LineEnding+lBody);
  Result:='CREATE OR REPLACE TRIGGER '+IdentifierString(ATrigger.TriggerName)+' '+TimingNames[ATrigger.Timing]+' '
          +lEvents+' ON '+lTable;
  if (ATrigger.TableName<>'') and (ATrigger.ForEachRow or (ATrigger.Timing=trInsteadOf)) then
    Result:=Result+LineEnding+'FOR EACH ROW';
  if not ATrigger.Active then
    Result:=Result+LineEnding+'DISABLE';
  if ATrigger.WhenClause<>'' then
    Result:=Result+LineEnding+'WHEN ('+StripOuterParens(ATrigger.WhenClause)+')';
  Result:=Result+LineEnding+lBody;
end;


function TFPDDOracleSQLEngine.CreateProcedureSQL(AProc: TDDProcedureDef): String;

Const
  DirectionNames : Array[TDDParamDirection] of String = ('IN','OUT','IN OUT','');

Var
  I : Integer;
  P : TDDProcedureParamDef;
  lParams,lBody : String;
  lDictionary : TFPDataDictionary;

begin
  lDictionary:=ItemDictionary(AProc);
  lParams:='';
  For I:=0 to AProc.Params.Count-1 do
    begin
    P:=AProc.Params[I];
    if P.Direction=pdResult then
      Continue;
    if lParams<>'' then
      lParams:=lParams+', ';
    lParams:=lParams+IdentifierString(P.ParamName)+' '+DirectionNames[P.Direction]+' '
             +ParamTypeString(P.FieldType,P.Size,P.Precision,P.DBTypeName,lDictionary);
    if P.DefaultValue<>'' then
      lParams:=lParams+' DEFAULT '+P.DefaultValue;
    end;
  if AProc.Kind=pkFunction then
    Result:='CREATE OR REPLACE FUNCTION '
  else
    Result:='CREATE OR REPLACE PROCEDURE ';
  Result:=Result+QualifiedName(AProc.SchemaName,AProc.ProcedureName);
  if lParams<>'' then
    Result:=Result+' ('+lParams+')';
  lBody:=TrimRight(AProc.Body);
  if AProc.Kind=pkFunction then
    begin
    Result:=Result+' RETURN '+ParamTypeString(AProc.ReturnFieldType,0,0,AProc.ReturnType,lDictionary);
    if AProc.Deterministic then
      Result:=Result+' DETERMINISTIC';
    if Trim(lBody)='' then
      lBody:='BEGIN'+LineEnding+'  RETURN NULL;'+LineEnding+'END;';
    end
  else if Trim(lBody)='' then
    lBody:=EmptyBlock;
  Result:=Result+LineEnding+'AS'+LineEnding+lBody;
end;


function TFPDDOracleSQLEngine.CreateSchemaSQL(ASchema: TDDSchemaDef): String;

begin
  Result:='';
end;


function TFPDDOracleSQLEngine.CreateUserTypeSQL(AUserType: TDDUserTypeDef): String;

Var
  I : Integer;
  F : TDDFieldDef;
  lDictionary : TFPDataDictionary;

begin
  Result:='';
  if AUserType.Kind<>utComposite then
    Exit;
  lDictionary:=ItemDictionary(AUserType);
  Result:='CREATE TYPE '+QualifiedName(AUserType.SchemaName,AUserType.TypeName)+' AS OBJECT (';
  For I:=0 to AUserType.Fields.Count-1 do
    begin
    F:=AUserType.Fields[I];
    if I>0 then
      Result:=Result+', ';
    Result:=Result+FieldNameString(F)+' '+TypeDeclaration(F.FieldType,F.Size,F.Precision,F.DBTypeName,lDictionary);
    end;
  Result:=Result+')';
end;


function TFPDDOracleSQLEngine.CreateCommentSQL(AObjectType: TObjectType; const AObjectName, AComment: String): String;

Var
  P : Integer;

begin
  case AObjectType of
    otTables,otTable,otViewDefs,otViewDef :
      Result:='COMMENT ON TABLE '+QualifiedNameString(AObjectName);
    otFields,otField :
      begin
      P:=RPos('.',AObjectName);
      if P=0 then
        Exit('');
      Result:='COMMENT ON COLUMN '+QualifiedNameString(Copy(AObjectName,1,P-1))+'.'
              +IdentifierString(Copy(AObjectName,P+1,Length(AObjectName)-P));
      end;
  else
    Exit('');
  end;
  Result:=Result+' IS '+QuoteString(AComment);
end;


function TFPDDOracleSQLEngine.PrivilegesString(AGrant: TDDGrantDef): String;

Const
  PrivilegeNames : Array[TDDGrantPrivilege] of String = ('SELECT','INSERT','UPDATE','DELETE',
    'REFERENCES','EXECUTE','','','','','ALTER','');

Var
  P : TDDGrantPrivilege;
  lColumns : String;

begin
  Result:='';
  lColumns:='';
  if AGrant.FieldNames<>'' then
    lColumns:=' ('+NameListString(AGrant.FieldNames)+')';
  if AGrant.Privileges=[] then
    Exit('ALL PRIVILEGES'+lColumns);
  For P in AGrant.Privileges do
    if PrivilegeNames[P]<>'' then
      begin
      if Result<>'' then
        Result:=Result+', ';
      Result:=Result+PrivilegeNames[P]+lColumns;
      end;
end;


function TFPDDOracleSQLEngine.GranteeString(const AGrantee: String): String;

begin
  if SameText(AGrantee,'PUBLIC') then
    Result:='PUBLIC'
  else
    Result:=IdentifierString(AGrantee);
end;


function TFPDDOracleSQLEngine.CreateGrantSQL(AGrant: TDDGrantDef): String;

Var
  lPrivileges : String;

begin
  if AGrant.ObjectType=otRoleDef then
    begin
    Result:='GRANT '+IdentifierString(AGrant.ObjectName)+' TO '+GranteeString(AGrant.Grantee);
    if AGrant.WithGrantOption then
      Result:=Result+' WITH ADMIN OPTION';
    Exit;
    end;
  lPrivileges:=PrivilegesString(AGrant);
  if lPrivileges='' then
    Exit('');
  Result:='GRANT '+lPrivileges+' ON '+QualifiedNameString(AGrant.ObjectName)+' TO '+GranteeString(AGrant.Grantee);
  if AGrant.WithGrantOption then
    Result:=Result+' WITH GRANT OPTION';
end;


function TFPDDOracleSQLEngine.RevokeGrantSQL(AGrant: TDDGrantDef): String;

Var
  lPrivileges : String;

begin
  if AGrant.ObjectType=otRoleDef then
    Exit('REVOKE '+IdentifierString(AGrant.ObjectName)+' FROM '+GranteeString(AGrant.Grantee));
  lPrivileges:=PrivilegesString(AGrant);
  if lPrivileges='' then
    Exit('');
  Result:='REVOKE '+lPrivileges+' ON '+QualifiedNameString(AGrant.ObjectName)+' FROM '+GranteeString(AGrant.Grantee);
end;


function TFPDDOracleSQLEngine.DropDomainSQL(ADomain: TDDDomainDef): String;

begin
  Result:='';
end;


function TFPDDOracleSQLEngine.DropSchemaSQL(ASchema: TDDSchemaDef): String;

begin
  Result:='';
end;


function TFPDDOracleSQLEngine.DropUserTypeSQL(AUserType: TDDUserTypeDef): String;

begin
  if AUserType.Kind=utComposite then
    Result:='DROP TYPE '+QualifiedName(AUserType.SchemaName,AUserType.TypeName)
  else
    Result:='';
end;


function TFPDDOracleSQLEngine.DropFieldSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' DROP COLUMN '+FieldNameString(AField);
end;


function TFPDDOracleSQLEngine.AlterFieldTypeSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' MODIFY ('+FieldNameString(AField)+' '
          +FieldDataTypeString(AField)+')';
end;


function TFPDDOracleSQLEngine.AlterFieldNullSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' MODIFY ('+FieldNameString(AField);
  if AField.Required then
    Result:=Result+' NOT NULL)'
  else
    Result:=Result+' NULL)';
end;


function TFPDDOracleSQLEngine.AlterFieldDefaultSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' MODIFY ('+FieldNameString(AField)+' DEFAULT ';
  if AField.DBDefault<>'' then
    Result:=Result+AField.DBDefault+')'
  else
    Result:=Result+'NULL)';
end;


function TFPDDOracleSQLEngine.SetSequenceValueSQL(ASequence: TDDSequenceDef; AValue: Int64): String;

Var
  lIncrement : Int64;

begin
  lIncrement:=ASequence.Increment;
  if lIncrement=0 then
    lIncrement:=1;
  Result:='ALTER SEQUENCE '+QualifiedName(ASequence.SchemaName,ASequence.SequenceName)
          +' RESTART START WITH '+IntToStr(AValue+lIncrement);
end;


function TFPDDOracleSQLEngine.GeneratedName(const APrefix: String; AField: TDDFieldDef): String;

Var
  lTable : String;

begin
  lTable:=ObjectTableName(AField);
  Result:=APrefix+lTable+'_'+AField.FieldName;
  if not (NeedsQuoting(lTable) or NeedsQuoting(AField.FieldName)) then
    Result:=UpperCase(Result);
  Result:=Copy(Result,1,MaxIdentifierLength);
end;


procedure TFPDDOracleSQLEngine.CreateIdentitySQLStrings(AField: TDDFieldDef; ADDL, AProcedural: TStrings);

Var
  lSequence,lField,lTrigger : String;
  lStart,lIncrement : Int64;

begin
  if SupportsIdentity or not IsIdentityField(AField) then
    Exit;
  if AField.SequenceName<>'' then
    lSequence:=QualifiedNameString(AField.SequenceName)
  else
    lSequence:=IdentifierString(GeneratedName('SEQ_',AField));
  lField:=FieldNameString(AField);
  lStart:=AField.IdentityStart;
  if lStart=0 then
    lStart:=1;
  lIncrement:=AField.IdentityIncrement;
  if lIncrement=0 then
    lIncrement:=1;
  ADDL.Add('CREATE SEQUENCE '+lSequence+' START WITH '+IntToStr(lStart)+' INCREMENT BY '+IntToStr(lIncrement));
  lTrigger:='CREATE OR REPLACE TRIGGER '+IdentifierString(GeneratedName('TRG_',AField))
            +' BEFORE INSERT ON '+ObjectTableReference(AField)+LineEnding+'FOR EACH ROW';
  if AField.IdentityKind<>ikAlways then
    lTrigger:=lTrigger+LineEnding+'WHEN (NEW.'+lField+' IS NULL)';
  AProcedural.Add(lTrigger+LineEnding
                  +'BEGIN'+LineEnding
                  +'  SELECT '+lSequence+'.NEXTVAL INTO :NEW.'+lField+' FROM DUAL;'+LineEnding
                  +'END;');
end;


procedure TFPDDOracleSQLEngine.CreateTableExtraSQLStrings(ATable: TDDTableDef; ADDL, AProcedural: TStrings);

Var
  I : Integer;

begin
  For I:=0 to ATable.Fields.Count-1 do
    CreateIdentitySQLStrings(ATable.Fields[I],ADDL,AProcedural);
end;


{ ---------------------------------------------------------------------
  TSQLDBOracleDDEngine
  ---------------------------------------------------------------------}

function TSQLDBOracleDDEngine.CreateConnection(AConnectString: String
  ): TSQLConnection;
begin
  Result:=TOracleConnection.Create(Self);
end;

class function TSQLDBOracleDDEngine.Description: string;
begin
  Result:='Oracle connection using SQLDB';
end;

class function TSQLDBOracleDDEngine.DBType: String;
begin
  Result:='Oracle';
end;


class function TSQLDBOracleDDEngine.EngineCapabilities: TFPDDEngineCapabilities;

begin
  Result:=(inherited EngineCapabilities)
          +[ecSequences,ecForeignKeys,ecChecks,ecUniques,ecViews,ecTriggers,ecProcedures,
            ecRoles,ecGrants,ecComments,ecIdentity,ecComputed];
end;


class function TSQLDBOracleDDEngine.SQLDialect: String;

begin
  Result:=OracleDialectName;
end;


procedure TSQLDBOracleDDEngine.Disconnect;

begin
  FInfoConnection:=Nil;
  FServerVersion:='';
  FServerMajor:=0;
  FServerMinor:=0;
  FCurrentUser:='';
  inherited Disconnect;
end;


function TSQLDBOracleDDEngine.CreateSQLEngine: TFPDDSQLEngine;

begin
  Result:=TFPDDOracleSQLEngine.Create;
  if Assigned(Connection) and Connection.Connected then
    begin
    CheckServerInfo;
    Result.TargetVersion:=Format('%d.%d',[FServerMajor,FServerMinor]);
    end;
end;


function TSQLDBOracleDDEngine.GetServerVersion: String;

begin
  if Assigned(Connection) then
    CheckServerInfo;
  Result:=FServerVersion;
end;


procedure TSQLDBOracleDDEngine.CheckServerInfo;

Var
  Q : TSQLQuery;
  S : String;
  P : Integer;

begin
  if (FInfoConnection=Connection) and (FServerVersion<>'') then
    Exit;
  Q:=OpenQuery('SELECT USER AS username, (SELECT MIN(v.version) FROM product_component_version v'
               +' WHERE v.product LIKE ''Oracle%'') AS version FROM dual',[]);
  try
    FCurrentUser:=Q.FieldByName('username').AsString;
    FServerVersion:=Trim(Q.FieldByName('version').AsString);
  finally
    Q.Free;
  end;
  S:=FServerVersion;
  P:=Pos('.',S);
  if P=0 then
    P:=Length(S)+1;
  FServerMajor:=StrToIntDef(Copy(S,1,P-1),0);
  S:=Copy(S,P+1,Length(S)-P);
  P:=Pos('.',S);
  if P=0 then
    P:=Length(S)+1;
  FServerMinor:=StrToIntDef(Copy(S,1,P-1),0);
  FInfoConnection:=Connection;
end;


function TSQLDBOracleDDEngine.ServerAtLeast(AMajor, AMinor: Integer): Boolean;

begin
  CheckServerInfo;
  Result:=(FServerMajor>AMajor) or ((FServerMajor=AMajor) and (FServerMinor>=AMinor));
end;


function TSQLDBOracleDDEngine.OpenQuery(const ASQL: String; const AParams: array of const): TSQLQuery;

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


function TSQLDBOracleDDEngine.GetNameList(const ASQL: String; AList: TStrings): Integer;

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


function TSQLDBOracleDDEngine.NameList(const ASQL, AName: String): String;

Var
  Q : TSQLQuery;

begin
  Result:='';
  Q:=OpenQuery(ASQL,[AName]);
  try
    While not Q.EOF do
      begin
      if Result<>'' then
        Result:=Result+';';
      Result:=Result+Q.Fields[0].AsString;
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBOracleDDEngine.WithComments: Boolean;

begin
  Result:=ioComments in ImportOptions;
end;


function TSQLDBOracleDDEngine.QualifiedName(const AOwner, AName: String): String;

begin
  if (AOwner='') or (AOwner=FCurrentUser) then
    Result:=AName
  else
    Result:=AOwner+'.'+AName;
end;


function TSQLDBOracleDDEngine.CleanExpression(const AText: String): String;

begin
  Result:=CleanOracleExpression(AText,FCurrentUser);
end;


procedure TSQLDBOracleDDEngine.StampDictionary(ADictionary: TFPDataDictionary);

begin
  CheckServerInfo;
  if ADictionary=Nil then
    Exit;
  ADictionary.SourceDialect:=OracleDialectName;
  ADictionary.SourceVersion:=FServerVersion;
end;


function TSQLDBOracleDDEngine.StoredTableName(ATable: TDDTableDef): String;

Var
  Q : TSQLQuery;

begin
  CheckServerInfo;
  Q:=OpenQuery('SELECT table_name, 0 AS namerank FROM user_tables WHERE table_name = :exactname'
               +' UNION ALL SELECT table_name, 1 FROM user_tables WHERE table_name = :uppername'
               +' ORDER BY 2',[ATable.TableName,UpperCase(ATable.TableName)]);
  try
    if Q.EOF then
      Raise EDataDict.CreateFmt(SErrOracleTableNotFound,[ATable.TableName]);
    Result:=Q.FieldByName('table_name').AsString;
  finally
    Q.Free;
  end;
end;


function TSQLDBOracleDDEngine.GetTableList(List: TStrings): Integer;

begin
  Result:=GetNameList('SELECT t.table_name FROM user_tables t WHERE t.dropped = ''NO'' AND t.nested = ''NO'''
                      +' AND t.secondary = ''N'' AND (t.iot_type IS NULL OR t.iot_type = ''IOT'')'
                      +' AND t.table_name NOT LIKE ''MLOG$\_%'' ESCAPE ''\'''
                      +' AND t.table_name NOT LIKE ''RUPD$\_%'' ESCAPE ''\'''
                      +' AND NOT EXISTS (SELECT 1 FROM user_mviews m WHERE m.mview_name = t.table_name)'
                      +' ORDER BY t.table_name',List);
end;


function TSQLDBOracleDDEngine.ImportColumns(const ATableName: String; AFields: TDDFieldDefs): Integer;

Var
  Q : TSQLQuery;
  F : TDDFieldDef;
  lIdentity,lCollation,lName,lDefault,lSequence : String;
  lIdentities : TStringList;
  lSize,lPrecision,I : Integer;

begin
  Result:=0;
  lIdentities:=TStringList.Create;
  try
    if ServerAtLeast(12,1) then
      begin
      lIdentity:='c.identity_column';
      Q:=OpenQuery('SELECT column_name, generation_type, identity_options FROM user_tab_identity_cols'
                   +' WHERE table_name = :tablename',[ATableName]);
      try
        While not Q.EOF do
          begin
          lIdentities.Add(Q.FieldByName('column_name').AsString+'='+Q.FieldByName('generation_type').AsString
                          +ListSeparator+Q.FieldByName('identity_options').AsString);
          Q.Next;
          end;
      finally
        Q.Free;
      end;
      end
    else
      lIdentity:='CAST(''NO'' AS VARCHAR2(3))';
    if ServerAtLeast(12,2) then
      lCollation:='c.collation'
    else
      lCollation:='CAST(NULL AS VARCHAR2(100))';
    Q:=OpenQuery('SELECT c.column_name, c.data_type, c.data_type_owner, c.data_length, c.data_precision, c.data_scale,'
      +' c.char_length, c.char_used, c.nullable, c.virtual_column, '+lIdentity+' AS identity_column,'
      +' '+lCollation+' AS collation_name, cc.comments, c.data_default'
      +' FROM user_tab_cols c LEFT JOIN user_col_comments cc ON cc.table_name = c.table_name'
      +' AND cc.column_name = c.column_name'
      +' WHERE c.table_name = :tablename AND c.hidden_column = ''NO'' ORDER BY c.column_id',[ATableName]);
    try
      While not Q.EOF do
        begin
        lName:=Q.FieldByName('column_name').AsString;
        F:=AFields.FindField(lName);
        if F=Nil then
          F:=AFields.AddField(lName);
        F.DBTypeName:=ColumnTypeName(Q,FCurrentUser);
        F.FieldType:=OracleNativeTypeToFieldType(F.DBTypeName,lSize,lPrecision);
        F.Size:=lSize;
        F.Precision:=lPrecision;
        F.Required:=Q.FieldByName('nullable').AsString='N';
        F.DomainName:='';
        lCollation:=Q.FieldByName('collation_name').AsString;
        if SameText(lCollation,'USING_NLS_COMP') then
          lCollation:='';
        F.Collation:=lCollation;
        F.CharacterSet:='';
        if WithComments then
          F.Comment:=Q.FieldByName('comments').AsString;
        F.DBDefault:='';
        F.IdentityKind:=ikNone;
        F.IdentityStart:=0;
        F.IdentityIncrement:=0;
        F.SequenceName:='';
        F.ComputedExpression:='';
        F.ComputedStored:=False;
        lDefault:=CleanExpression(Q.FieldByName('data_default').AsString);
        if SameText(lDefault,'NULL') then
          lDefault:='';
        if Q.FieldByName('identity_column').AsString='YES' then
          begin
          I:=lIdentities.IndexOfName(lName);
          F.IdentityKind:=ikByDefault;
          if I>=0 then
            begin
            lIdentity:=lIdentities.ValueFromIndex[I];
            if Copy(lIdentity,1,6)='ALWAYS' then
              F.IdentityKind:=ikAlways;
            F.IdentityStart:=IdentityOption(lIdentity,'START WITH');
            F.IdentityIncrement:=IdentityOption(lIdentity,'INCREMENT BY');
            end;
          end
        else if Q.FieldByName('virtual_column').AsString='YES' then
          F.ComputedExpression:=StripOuterParens(lDefault)
        else
          begin
          F.DBDefault:=lDefault;
          lSequence:=DefaultSequenceName(lDefault);
          if lSequence<>'' then
            begin
            F.IdentityKind:=ikSequenceTrigger;
            F.SequenceName:=lSequence;
            end;
          end;
        F.Index:=Result;
        Inc(Result);
        Q.Next;
        end;
    finally
      Q.Free;
    end;
  finally
    lIdentities.Free;
  end;
end;


// Identifier at APos of the upper-cased text AText, advancing APos past it.
function ReadIdentifier(const AText : String; var APos : Integer) : String;

Var
  lStart : Integer;

begin
  Result:='';
  While (APos<=Length(AText)) and (AText[APos] in [' ',#9,#10,#13]) do
    Inc(APos);
  if (APos<=Length(AText)) and (AText[APos]='"') then
    begin
    lStart:=APos+1;
    APos:=lStart;
    While (APos<=Length(AText)) and (AText[APos]<>'"') do
      Inc(APos);
    Result:=Copy(AText,lStart,APos-lStart);
    Inc(APos);
    end
  else
    begin
    lStart:=APos;
    While (APos<=Length(AText)) and (AText[APos] in ['A'..'Z','0'..'9','_','$','#']) do
      Inc(APos);
    Result:=Copy(AText,lStart,APos-lStart);
    end;
end;


// True if AWord follows at APos after white space in AText, advancing APos past it.
function ExpectWord(const AText, AWord : String; var APos : Integer) : Boolean;

begin
  While (APos<=Length(AText)) and (AText[APos] in [' ',#9,#10,#13]) do
    Inc(APos);
  Result:=Copy(AText,APos,Length(AWord))=AWord;
  if Result then
    Inc(APos,Length(AWord));
end;


procedure TSQLDBOracleDDEngine.DetectSequenceTriggers(const ATableName: String; ATable: TDDTableDef);

Var
  Q : TSQLQuery;

  // Mark a field that gets its value from a sequence in a trigger.
  procedure MarkField(const AFieldName, ASequence : String);

  Var
    lField : TDDFieldDef;

  begin
    lField:=ATable.Fields.FindField(AFieldName);
    if Assigned(lField) and (lField.IdentityKind=ikNone) and (ASequence<>'') then
      begin
      lField.IdentityKind:=ikSequenceTrigger;
      lField.SequenceName:=ASequence;
      end;
  end;

  // Scan a trigger body for :NEW.Field := Sequence.NEXTVAL and SELECT Sequence.NEXTVAL INTO :NEW.Field.
  procedure ScanBody(const ABody : String);

  Var
    lText,lField,lSequence : String;
    lFound,lPos : Integer;

  begin
    lText:=UpperCase(ABody);
    lFound:=Pos(':NEW.',lText);
    While lFound>0 do
      begin
      lPos:=lFound+5;
      lField:=ReadIdentifier(lText,lPos);
      if ExpectWord(lText,':=',lPos) then
        begin
        lSequence:=ReadIdentifier(lText,lPos);
        if ExpectWord(lText,'.NEXTVAL',lPos) then
          MarkField(lField,lSequence);
        end;
      lFound:=PosEx(':NEW.',lText,lPos);
      end;
    lFound:=Pos('SELECT',lText);
    While lFound>0 do
      begin
      lPos:=lFound+6;
      lSequence:=ReadIdentifier(lText,lPos);
      if ExpectWord(lText,'.NEXTVAL',lPos) and ExpectWord(lText,'INTO',lPos) and ExpectWord(lText,':NEW.',lPos) then
        MarkField(ReadIdentifier(lText,lPos),lSequence);
      lFound:=PosEx('SELECT',lText,lPos);
      end;
  end;

begin
  Q:=OpenQuery('SELECT t.trigger_body FROM user_triggers t WHERE t.table_name = :tablename'
               +' AND t.base_object_type = ''TABLE'' AND t.trigger_type = ''BEFORE EACH ROW'''
               +' AND t.triggering_event LIKE ''%INSERT%'' AND t.status = ''ENABLED''',[ATableName]);
  try
    While not Q.EOF do
      begin
      ScanBody(Q.Fields[0].AsString);
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBOracleDDEngine.ImportFields(Table: TDDTableDef): Integer;

Var
  Q : TSQLQuery;
  lName : String;

begin
  lName:=StoredTableName(Table);
  StampDictionary(Table.DataDictionary);
  Q:=OpenQuery('SELECT t.temporary, t.duration, c.comments,'
               +' (SELECT k.constraint_name FROM user_constraints k WHERE k.table_name = t.table_name'
               +' AND k.constraint_type = ''P'') AS pkname'
               +' FROM user_tables t LEFT JOIN user_tab_comments c ON c.table_name = t.table_name'
               +' WHERE t.table_name = :tablename',[lName]);
  try
    if WithComments then
      Table.Comment:=Q.FieldByName('comments').AsString;
    Table.PrimaryKeyConstraintName:=Q.FieldByName('pkname').AsString;
    if Q.FieldByName('temporary').AsString<>'Y' then
      Table.Temporary:=tmpNone
    else if Q.FieldByName('duration').AsString='SYS$SESSION' then
      Table.Temporary:=tmpGlobalPreserveRows
    else
      Table.Temporary:=tmpGlobalDeleteRows;
  finally
    Q.Free;
  end;
  Result:=ImportColumns(lName,Table.Fields);
  DetectSequenceTriggers(lName,Table);
end;


function TSQLDBOracleDDEngine.ImportIndexes(Table: TDDTableDef): Integer;

Var
  Q : TSQLQuery;
  lTableName,lName,lExpression,lFields,lDesc,lItem : String;
  lColumns,lItems : TStringList;
  lIndex : TDDIndexDef;
  lOptions : TIndexOptions;
  I : Integer;
  lHasExpression,lAllDesc : Boolean;

begin
  Result:=0;
  lTableName:=StoredTableName(Table);
  lColumns:=TStringList.Create;
  lItems:=TStringList.Create;
  try
    Q:=OpenQuery('SELECT ic.index_name, ic.column_name, ic.descend, e.column_expression'
      +' FROM user_ind_columns ic LEFT JOIN user_ind_expressions e ON e.index_name = ic.index_name'
      +' AND e.column_position = ic.column_position'
      +' WHERE ic.table_name = :tablename ORDER BY ic.index_name, ic.column_position',[lTableName]);
    try
      While not Q.EOF do
        begin
        lName:=Q.FieldByName('index_name').AsString;
        lExpression:=Trim(Q.FieldByName('column_expression').AsString);
        if lExpression='' then
          lItem:='C'+Q.FieldByName('column_name').AsString
        else
          begin
          lExpression:=CleanExpression(lExpression);
          if (Length(lExpression)>1) and (lExpression[1]='"') and (PosEx('"',lExpression,2)=Length(lExpression)) then
            lItem:='C'+Copy(lExpression,2,Length(lExpression)-2)
          else if IsPlainUpperName(lExpression) then
            lItem:='C'+lExpression
          else
            lItem:='E'+lExpression;
          end;
        if Q.FieldByName('descend').AsString='DESC' then
          lItem:='D'+lItem
        else
          lItem:='A'+lItem;
        I:=lColumns.IndexOfName(lName);
        if I<0 then
          lColumns.Add(lName+'='+lItem)
        else
          lColumns.ValueFromIndex[I]:=lColumns.ValueFromIndex[I]+ListSeparator+lItem;
        Q.Next;
        end;
    finally
      Q.Free;
    end;
    Q:=OpenQuery('SELECT i.index_name, i.index_type, i.uniqueness, c.constraint_name, c.constraint_type'
      +' FROM user_indexes i LEFT JOIN user_constraints c ON c.table_name = i.table_name'
      +' AND c.index_name = i.index_name AND c.constraint_type IN (''P'',''U'')'
      +' WHERE i.table_name = :tablename AND i.index_type NOT IN (''LOB'',''DOMAIN'',''CLUSTER'')'
      +' ORDER BY i.index_name',[lTableName]);
    try
      While not Q.EOF do
        begin
        lName:=Q.FieldByName('index_name').AsString;
        I:=lColumns.IndexOfName(lName);
        if I>=0 then
          SplitList(lColumns.ValueFromIndex[I],ListSeparator,lItems)
        else
          lItems.Clear;
        lOptions:=[];
        if Q.FieldByName('constraint_type').AsString='P' then
          begin
          lOptions:=[ixPrimary,ixUnique];
          lName:=Q.FieldByName('constraint_name').AsString;
          end
        else if Q.FieldByName('uniqueness').AsString='UNIQUE' then
          lOptions:=[ixUnique];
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
        lIndex.WhereClause:='';
        if Pos('BITMAP',Q.FieldByName('index_type').AsString)>0 then
          lIndex.IndexMethod:='BITMAP'
        else
          lIndex.IndexMethod:='';
        lIndex.ConstraintName:=Q.FieldByName('constraint_name').AsString;
        Inc(Result);
        Q.Next;
        end;
    finally
      Q.Free;
    end;
  finally
    lItems.Free;
    lColumns.Free;
  end;
end;


// Referential action for a DELETE_RULE of USER_CONSTRAINTS.
function OracleForeignKeyAction(const ARule : String) : TDDForeignKeyAction;

begin
  case ARule of
    'CASCADE' : Result:=faCascade;
    'SET NULL' : Result:=faSetNull;
    'SET DEFAULT' : Result:=faSetDefault;
    'RESTRICT' : Result:=faRestrict;
  else
    Result:=faNoAction;
  end;
end;


function TSQLDBOracleDDEngine.ImportForeignKeys(ATable: TDDTableDef): Integer;

Var
  Q : TSQLQuery;
  lKey : TDDForeignKeyDef;
  lName : String;

begin
  Result:=0;
  Q:=OpenQuery('SELECT c.constraint_name, c.delete_rule, c.deferrable, c.deferred, r.owner AS refowner,'
    +' r.table_name AS reftable,'
    +' (SELECT LISTAGG(k.column_name, '';'') WITHIN GROUP (ORDER BY k.position) FROM user_cons_columns k'
    +' WHERE k.constraint_name = c.constraint_name AND k.table_name = c.table_name) AS keyfields,'
    +' (SELECT LISTAGG(k.column_name, '';'') WITHIN GROUP (ORDER BY k.position) FROM all_cons_columns k'
    +' WHERE k.owner = c.r_owner AND k.constraint_name = c.r_constraint_name) AS reffields'
    +' FROM user_constraints c JOIN all_constraints r ON r.owner = c.r_owner AND r.constraint_name = c.r_constraint_name'
    +' WHERE c.table_name = :tablename AND c.constraint_type = ''R'' ORDER BY c.constraint_name',
    [StoredTableName(ATable)]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('constraint_name').AsString;
      lKey:=ATable.ForeignKeys.FindForeignKey(lName);
      if lKey=Nil then
        lKey:=ATable.ForeignKeys.AddForeignKey(lName);
      lKey.KeyFields:=Q.FieldByName('keyfields').AsString;
      lKey.ReferencesTable:=QualifiedName(Q.FieldByName('refowner').AsString,Q.FieldByName('reftable').AsString);
      lKey.ReferencedFields:=Q.FieldByName('reffields').AsString;
      lKey.OnDelete:=OracleForeignKeyAction(Q.FieldByName('delete_rule').AsString);
      lKey.OnUpdate:=faNoAction;
      lKey.MatchType:='';
      if Q.FieldByName('deferrable').AsString<>'DEFERRABLE' then
        lKey.Deferrable:=dfNotDeferrable
      else if Q.FieldByName('deferred').AsString='DEFERRED' then
        lKey.Deferrable:=dfInitiallyDeferred
      else
        lKey.Deferrable:=dfInitiallyImmediate;
      Inc(Result);
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBOracleDDEngine.ImportCheckConstraints(ATable: TDDTableDef): Integer;

Var
  Q : TSQLQuery;
  lCheck : TDDCheckConstraintDef;
  lName,lCondition : String;

begin
  Result:=0;
  Q:=OpenQuery('SELECT c.constraint_name, c.generated, c.search_condition FROM user_constraints c'
    +' WHERE c.table_name = :tablename AND c.constraint_type = ''C'' ORDER BY c.constraint_name',
    [StoredTableName(ATable)]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('constraint_name').AsString;
      lCondition:=Trim(Q.FieldByName('search_condition').AsString);
      if not ((Q.FieldByName('generated').AsString='GENERATED NAME') and IsNotNullCheck(lCondition)) then
        begin
        lCheck:=ATable.CheckConstraints.FindCheckConstraint(lName);
        if lCheck=Nil then
          lCheck:=ATable.CheckConstraints.AddCheckConstraint(lName);
        lCheck.Expression:=lCondition;
        Inc(Result);
        end;
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBOracleDDEngine.ImportUniqueConstraints(ATable: TDDTableDef): Integer;

Var
  Q : TSQLQuery;
  lUnique : TDDUniqueConstraintDef;
  lName : String;

begin
  Result:=0;
  Q:=OpenQuery('SELECT c.constraint_name,'
    +' (SELECT LISTAGG(k.column_name, '';'') WITHIN GROUP (ORDER BY k.position) FROM user_cons_columns k'
    +' WHERE k.constraint_name = c.constraint_name AND k.table_name = c.table_name) AS fields'
    +' FROM user_constraints c WHERE c.table_name = :tablename AND c.constraint_type = ''U'''
    +' ORDER BY c.constraint_name',[StoredTableName(ATable)]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('constraint_name').AsString;
      lUnique:=ATable.UniqueConstraints.FindUniqueConstraint(lName);
      if lUnique=Nil then
        lUnique:=ATable.UniqueConstraints.AddUniqueConstraint(lName);
      lUnique.Fields:=Q.FieldByName('fields').AsString;
      Inc(Result);
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBOracleDDEngine.GetSequenceList(List: TStrings): Integer;

begin
  Result:=GetNameList('SELECT s.sequence_name FROM user_sequences s'
                      +' WHERE s.sequence_name NOT LIKE ''ISEQ$$\_%'' ESCAPE ''\'' ORDER BY s.sequence_name',List);
end;


function TSQLDBOracleDDEngine.ImportSequences(Sequences: TDDSequenceDefs; List: TStrings;
  UpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lSeq : TDDSequenceDef;
  lName : String;
  lMin,lMax,lIncrement,lLast,lCache : Int64;

begin
  Result:=0;
  StampDictionary(Sequences.DataDictionary);
  Q:=OpenQuery('SELECT sequence_name, TO_CHAR(min_value) AS minval, TO_CHAR(max_value) AS maxval,'
    +' TO_CHAR(increment_by) AS incrementby, cycle_flag, TO_CHAR(cache_size) AS cachesize,'
    +' TO_CHAR(last_number) AS lastnumber FROM user_sequences ORDER BY sequence_name',[]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('sequence_name').AsString;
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
        lIncrement:=StrToInt64Def(Q.FieldByName('incrementby').AsString,1);
        if not TryStrToInt64(Q.FieldByName('minval').AsString,lMin) then
          lMin:=0;
        if not TryStrToInt64(Q.FieldByName('maxval').AsString,lMax) then
          lMax:=0;
        if (lIncrement>0) and (lMin=1) then
          lMin:=0;
        if (lIncrement<0) and (lMax=-1) then
          lMax:=0;
        lCache:=StrToInt64Def(Q.FieldByName('cachesize').AsString,0);
        if lCache=20 then
          lCache:=0
        else if lCache=0 then
          lCache:=1;
        lLast:=StrToInt64Def(Q.FieldByName('lastnumber').AsString,0);
        lSeq.SchemaName:='';
        lSeq.StartValue:=lLast;
        lSeq.Increment:=lIncrement;
        lSeq.CurrentValue:=lLast-lIncrement;
        lSeq.MinValue:=lMin;
        lSeq.MaxValue:=lMax;
        lSeq.CacheSize:=lCache;
        lSeq.Cycle:=Q.FieldByName('cycle_flag').AsString='Y';
        lSeq.OwnedByTable:='';
        lSeq.OwnedByField:='';
        Inc(Result);
        end;
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBOracleDDEngine.GetViewList(AList: TStrings): Integer;

begin
  Result:=GetNameList('SELECT view_name FROM user_views UNION SELECT mview_name FROM user_mviews ORDER BY 1',AList);
end;


function TSQLDBOracleDDEngine.ImportViews(AViews: TDDViewDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lMaterialized : Boolean;

  // Fill a view from the current record of Q, whose source column is ASourceField.
  procedure ImportView(const ASourceField : String);

  Var
    lView : TDDViewDef;
    lName,lSource : String;

  begin
    lName:=Q.Fields[0].AsString;
    if AList.IndexOf(lName)<0 then
      Exit;
    lView:=AViews.FindView(lName);
    if lView=Nil then
      lView:=AViews.AddView(lName)
    else if not AUpdateExisting then
      Exit;
    lSource:=Trim(Q.FieldByName(ASourceField).AsString);
    While (lSource<>'') and (lSource[Length(lSource)]=';') do
      lSource:=TrimRight(Copy(lSource,1,Length(lSource)-1));
    lView.SchemaName:='';
    lView.Source:=lSource;
    lView.Materialized:=lMaterialized;
    if (not lMaterialized) and (NameList('SELECT COUNT(*) FROM user_constraints WHERE table_name = :viewname'
                                         +' AND constraint_type = ''V''',lName)<>'0') then
      lView.CheckOption:=vcCascaded
    else
      lView.CheckOption:=vcNone;
    lView.ColumnNames:=NameList('SELECT column_name FROM user_tab_cols WHERE table_name = :viewname'
                                +' AND hidden_column = ''NO'' ORDER BY column_id',lName);
    lView.SourceDialect:=OracleDialectName;
    if WithComments then
      lView.Comment:=Q.FieldByName('comments').AsString;
    lView.Fields.Clear;
    ImportColumns(lName,lView.Fields);
    Inc(Result);
  end;

begin
  Result:=0;
  StampDictionary(AViews.DataDictionary);
  lMaterialized:=False;
  Q:=OpenQuery('SELECT v.view_name, c.comments, v.text FROM user_views v'
               +' LEFT JOIN user_tab_comments c ON c.table_name = v.view_name ORDER BY v.view_name',[]);
  try
    While not Q.EOF do
      begin
      ImportView('text');
      Q.Next;
      end;
  finally
    Q.Free;
  end;
  lMaterialized:=True;
  Q:=OpenQuery('SELECT m.mview_name, c.comments, m.query FROM user_mviews m'
               +' LEFT JOIN user_mview_comments c ON c.mview_name = m.mview_name ORDER BY m.mview_name',[]);
  try
    While not Q.EOF do
      begin
      ImportView('query');
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBOracleDDEngine.GetTriggerList(AList: TStrings): Integer;

begin
  Result:=GetNameList('SELECT trigger_name FROM user_triggers'
                      +' WHERE base_object_type IN (''TABLE'',''VIEW'',''SCHEMA'',''DATABASE'')'
                      +' AND trigger_name NOT LIKE ''BIN$%'' ORDER BY trigger_name',AList);
end;


// Trigger events for the TRIGGERING_EVENT text of USER_TRIGGERS, e.g. INSERT OR UPDATE.
function OracleTriggerEvents(const AText : String) : TDDTriggerEvents;

Var
  lList : TStringList;
  S : String;

begin
  Result:=[];
  lList:=TStringList.Create;
  try
    lList.Text:=StringReplace(Trim(AText),' OR ',LineEnding,[rfReplaceAll]);
    For S in lList do
      case Trim(S) of
        'INSERT' : Include(Result,teInsert);
        'UPDATE' : Include(Result,teUpdate);
        'DELETE' : Include(Result,teDelete);
        'TRUNCATE' : Include(Result,teTruncate);
        'LOGON' : Include(Result,teConnect);
        'LOGOFF' : Include(Result,teDisconnect);
        '' : ;
      else
        Include(Result,teDDL);
      end;
  finally
    lList.Free;
  end;
end;


function TSQLDBOracleDDEngine.ImportTriggers(ATriggers: TDDTriggerDefs; AList: TStrings;
  AUpdateExisting: Boolean): Integer;

Var
  Q : TSQLQuery;
  lTrigger : TDDTriggerDef;
  lName,lTable,lType : String;

begin
  Result:=0;
  StampDictionary(ATriggers.DataDictionary);
  Q:=OpenQuery('SELECT t.trigger_name, t.trigger_type, t.triggering_event, t.table_owner, t.table_name,'
    +' t.base_object_type, t.when_clause, t.status, t.trigger_body FROM user_triggers t'
    +' WHERE t.base_object_type IN (''TABLE'',''VIEW'',''SCHEMA'',''DATABASE'')'
    +' ORDER BY t.table_name, t.trigger_name',[]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('trigger_name').AsString;
      if Q.FieldByName('base_object_type').AsString[1] in ['T','V'] then
        lTable:=QualifiedName(Q.FieldByName('table_owner').AsString,Q.FieldByName('table_name').AsString)
      else
        lTable:='';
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
        lType:=Q.FieldByName('trigger_type').AsString;
        if AnsiStartsStr('BEFORE',lType) then
          lTrigger.Timing:=trBefore
        else if AnsiStartsStr('INSTEAD OF',lType) then
          lTrigger.Timing:=trInsteadOf
        else
          lTrigger.Timing:=trAfter;
        lTrigger.ForEachRow:=(Pos('EACH ROW',lType)>0) or (lType='INSTEAD OF');
        lTrigger.Events:=OracleTriggerEvents(Q.FieldByName('triggering_event').AsString);
        lTrigger.Active:=Q.FieldByName('status').AsString='ENABLED';
        lTrigger.WhenClause:=Trim(Q.FieldByName('when_clause').AsString);
        lTrigger.Body:=Trim(Q.FieldByName('trigger_body').AsString);
        lTrigger.UpdateFields:=NameList('SELECT DISTINCT column_name FROM user_trigger_cols'
                                        +' WHERE trigger_name = :triggername AND column_list = ''YES'''
                                        +' ORDER BY column_name',lName);
        lTrigger.Position:=0;
        lTrigger.SourceDialect:=OracleDialectName;
        Inc(Result);
        end;
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


function TSQLDBOracleDDEngine.GetProcedureList(AList: TStrings): Integer;

begin
  Result:=GetNameList('SELECT object_name FROM user_objects WHERE object_type IN (''PROCEDURE'',''FUNCTION'')'
                      +' ORDER BY object_name',AList);
end;


function TSQLDBOracleDDEngine.ArgumentTypeName(Q: TDataset): String;

Var
  lTypeName : String;

begin
  Result:=Q.FieldByName('data_type').AsString;
  lTypeName:=Q.FieldByName('type_name').AsString;
  case Result of
    'PL/SQL BOOLEAN' : Result:='BOOLEAN';
    'REF CURSOR' : Result:='SYS_REFCURSOR';
    'OBJECT','TABLE','VARRAY','REF','PL/SQL RECORD','PL/SQL TABLE','PL/SQL INDEX TABLE','UNDEFINED' :
      if lTypeName<>'' then
        Result:=QualifiedName(Q.FieldByName('type_owner').AsString,lTypeName);
  end;
end;


procedure TSQLDBOracleDDEngine.ImportParams(AProc: TDDProcedureDef; const AName, AParamText: String);

Var
  Q : TSQLQuery;
  lParam : TDDProcedureParamDef;
  lDeclarations : TStringList;
  lType : String;
  lSize,lPrecision,lCount : Integer;

begin
  AProc.Params.Clear;
  AProc.ReturnType:='';
  AProc.ReturnFieldType:=ftUnknown;
  lDeclarations:=TStringList.Create;
  try
    SplitTopLevel(AParamText,lDeclarations);
    lCount:=0;
    Q:=OpenQuery('SELECT argument_name, position, in_out, data_type, type_owner, type_name FROM user_arguments'
                 +' WHERE object_name = :procname AND package_name IS NULL AND data_level = 0'
                 +' ORDER BY sequence',[AName]);
    try
      While not Q.EOF do
        begin
        lType:=ArgumentTypeName(Q);
        if lType<>'' then
          begin
          if Q.FieldByName('position').AsInteger=0 then
            begin
            AProc.ReturnType:=lType;
            AProc.ReturnFieldType:=OracleNativeTypeToFieldType(lType,lSize,lPrecision);
            end
          else if Q.FieldByName('argument_name').AsString<>'' then
            begin
            lParam:=AProc.Params.AddParam(Q.FieldByName('argument_name').AsString);
            case Q.FieldByName('in_out').AsString of
              'OUT' : lParam.Direction:=pdOut;
              'IN/OUT' : lParam.Direction:=pdInOut;
            else
              lParam.Direction:=pdIn;
            end;
            lParam.DBTypeName:=lType;
            lParam.FieldType:=OracleNativeTypeToFieldType(lType,lSize,lPrecision);
            lParam.Size:=lSize;
            lParam.Precision:=lPrecision;
            if lCount<lDeclarations.Count then
              lParam.DefaultValue:=ParamDefault(lDeclarations[lCount]);
            Inc(lCount);
            end;
          end;
        Q.Next;
        end;
    finally
      Q.Free;
    end;
  finally
    lDeclarations.Free;
  end;
end;


function TSQLDBOracleDDEngine.ImportProcedures(AProcedures: TDDProcedureDefs; AList: TStrings;
  AUpdateExisting: Boolean): Integer;

Var
  Q,lSourceQuery : TSQLQuery;
  lProc : TDDProcedureDef;
  lName,lType,lSource,lParams,lBody : String;

begin
  Result:=0;
  StampDictionary(AProcedures.DataDictionary);
  Q:=OpenQuery('SELECT o.object_name, o.object_type, p.deterministic FROM user_objects o'
    +' LEFT JOIN user_procedures p ON p.object_name = o.object_name AND p.object_type = o.object_type'
    +' AND p.procedure_name IS NULL'
    +' WHERE o.object_type IN (''PROCEDURE'',''FUNCTION'') ORDER BY o.object_name',[]);
  try
    While not Q.EOF do
      begin
      lName:=Q.FieldByName('object_name').AsString;
      lType:=Q.FieldByName('object_type').AsString;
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
        lSource:='';
        lSourceQuery:=OpenQuery('SELECT text FROM user_source WHERE name = :procname AND type = :proctype'
                                +' ORDER BY line',[lName,lType]);
        try
          While not lSourceQuery.EOF do
            begin
            lSource:=lSource+lSourceQuery.Fields[0].AsString;
            lSourceQuery.Next;
            end;
        finally
          lSourceQuery.Free;
        end;
        SplitRoutineSource(lSource,lParams,lBody);
        lProc.SchemaName:='';
        if lType='FUNCTION' then
          lProc.Kind:=pkFunction
        else
          lProc.Kind:=pkProcedure;
        lProc.Language:='';
        lProc.Deterministic:=Q.FieldByName('deterministic').AsString='YES';
        lProc.Body:=lBody;
        lProc.SourceDialect:=OracleDialectName;
        ImportParams(lProc,lName,lParams);
        Inc(Result);
        end;
      Q.Next;
      end;
  finally
    Q.Free;
  end;
end;


// Privilege for a privilege name of USER_TAB_PRIVS_MADE; False for privileges outside the model.
function OracleGrantPrivilege(const AName : String; out APrivilege : TDDGrantPrivilege) : Boolean;

begin
  Result:=True;
  case AName of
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


procedure TSQLDBOracleDDEngine.CollectGrants(AGrants: TDDGrantDefs);

Var
  Q : TSQLQuery;
  lKey,lLastKey,lObjType,lObjName,lColName,lGrantee : String;
  lPrivileges : TDDGrantPrivileges;
  lMapped : TDDGrantPrivilege;
  lColumnGrants : TStringList;
  lGrantable : Boolean;

  // Add the grant collected for the previous key.
  procedure Flush;

  Var
    lGrant : TDDGrantDef;
    lType : TObjectType;
    lColumnKey : String;
    I : Integer;

  begin
    if (lLastKey='') or (lPrivileges=[]) then
      Exit;
    case lObjType of
      'VIEW','MATERIALIZED VIEW' : lType:=otViewDef;
      'SEQUENCE' : lType:=otSequenceDef;
      'PROCEDURE','FUNCTION' : lType:=otProcedureDef;
    else
      lType:=otTable;
    end;
    lColumnKey:='';
    if lColName<>'' then
      begin
      lColumnKey:=lObjName+#1+lGrantee+#1+BoolToStr(lGrantable,True)+#1+PrivilegesKey(lPrivileges);
      I:=lColumnGrants.IndexOf(lColumnKey);
      if I>=0 then
        begin
        lGrant:=TDDGrantDef(lColumnGrants.Objects[I]);
        lGrant.FieldNames:=lGrant.FieldNames+';'+lColName;
        Exit;
        end;
      end;
    lGrant:=AGrants.AddGrant(lType,lObjName,lGrantee);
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
    Q:=OpenQuery('SELECT g.objtype, g.table_name, g.column_name, g.grantee, g.privilege, g.grantable FROM ('
      +'SELECT '+ObjectTypeSubquery+' AS objtype, p.table_name, CAST(NULL AS VARCHAR2(128)) AS column_name,'
      +' p.grantee, p.privilege, p.grantable FROM user_tab_privs_made p'
      +' UNION ALL SELECT '+ObjectTypeSubquery+', p.table_name, p.column_name, p.grantee, p.privilege, p.grantable'
      +' FROM user_col_privs_made p) g WHERE g.objtype IS NOT NULL'
      +' ORDER BY g.table_name, g.column_name, g.grantee, g.grantable, g.privilege',[]);
    try
      lLastKey:='';
      lPrivileges:=[];
      While not Q.EOF do
        begin
        lKey:=Q.FieldByName('table_name').AsString+#1+Q.FieldByName('column_name').AsString+#1
              +Q.FieldByName('grantee').AsString+#1+Q.FieldByName('grantable').AsString;
        if lKey<>lLastKey then
          begin
          Flush;
          lLastKey:=lKey;
          lPrivileges:=[];
          lObjType:=Q.FieldByName('objtype').AsString;
          lObjName:=Q.FieldByName('table_name').AsString;
          lColName:=Q.FieldByName('column_name').AsString;
          lGrantee:=Q.FieldByName('grantee').AsString;
          lGrantable:=Q.FieldByName('grantable').AsString='YES';
          end;
        if OracleGrantPrivilege(Q.FieldByName('privilege').AsString,lMapped) then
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


function TSQLDBOracleDDEngine.GetRoleList(AList: TStrings): Integer;

begin
  Result:=GetNameList('SELECT g.grantee FROM (SELECT grantee FROM user_tab_privs_made'
                      +' UNION SELECT grantee FROM user_col_privs_made) g'
                      +' WHERE g.grantee <> ''PUBLIC'''
                      +' AND NOT EXISTS (SELECT 1 FROM all_users u WHERE u.username = g.grantee)'
                      +' ORDER BY g.grantee',AList);
end;


function TSQLDBOracleDDEngine.ImportRoles(ARoles: TDDRoleDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

Var
  lRole : TDDRoleDef;
  I : Integer;

begin
  Result:=0;
  StampDictionary(ARoles.DataDictionary);
  For I:=0 to AList.Count-1 do
    begin
    lRole:=ARoles.FindRole(AList[I]);
    if lRole=Nil then
      lRole:=ARoles.AddRole(AList[I])
    else if not AUpdateExisting then
      Continue;
    Inc(Result);
    end;
end;


function TSQLDBOracleDDEngine.ImportGrants(AGrants: TDDGrantDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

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


initialization
  RegisterSQLDialect(OracleDialectName,TFPDDOracleSQLEngine);

finalization
  UnRegisterSQLDialect(OracleDialectName);
end.
