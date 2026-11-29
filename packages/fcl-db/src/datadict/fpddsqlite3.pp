{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2007 by Michael Van Canneyt, member of the
    Free Pascal development team

    SQLite3 Data Dictionary Engine Implementation.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit FPDDSQLite3;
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
  { TSQLDBSQLite3DDEngine }

  // Data dictionary engine importing from sqlite_master and the table, index and foreign key pragmas.
  // An INTEGER PRIMARY KEY AUTOINCREMENT column is imported as identity ikByDefault without a primary
  // key index; a plain INTEGER PRIMARY KEY column becomes a primary key index without identity.
  TSQLDBSQLite3DDEngine = Class(TSQLDBDDEngine)
  Private
    function OpenQuery(const aSQL : String; const aParams : Array of String) : TSQLQuery;
    function SchemaSQL(const aType, aName : String) : String;
    function HasPrimaryKeyIndex(const aTableName : String) : Boolean;
    function IncludeObject(const aName : String) : Boolean;
    function GetNameList(const aType : String; aList : TStrings) : Integer;
    function PrimaryKeyFields(const aTableName : String) : String;
    procedure SetSourceInfo(aDD : TFPDataDictionary);
  Protected
    Function CreateConnection(AConnectString  : String) : TSQLConnection; override;
    // Version of the SQLite library, from sqlite_version(); empty without a connection
    Function GetServerVersion : String; override;
  Public
    Class function Description : string; override;
    Class function DBType : String; override;
    Class function EngineCapabilities : TFPDDEngineCapabilities; override;
    Class function SQLDialect : String; override;
    // Names of the tables; sqlite_ tables only with ioSystemObjects
    Function GetTableList(List : TStrings) : Integer; override;
    // Import the columns of a table, including generated columns
    Function ImportFields(Table : TDDTableDef) : Integer; override;
    // Import the primary key and the explicitly created indexes of a table
    Function ImportIndexes(Table : TDDTableDef) : Integer; override;
    // Import the foreign keys of a table, named after their CONSTRAINT clause
    Function ImportForeignKeys(aTable : TDDTableDef) : Integer; override;
    // Import the named column checks and the table checks of a table
    Function ImportCheckConstraints(aTable : TDDTableDef) : Integer; override;
    // Import the UNIQUE constraints of a table
    Function ImportUniqueConstraints(aTable : TDDTableDef) : Integer; override;
    // Names of the views
    Function GetViewList(aList : TStrings) : Integer; override;
    // Import views with their column names, SELECT text and result columns
    Function ImportViews(aViews : TDDViewDefs; aList : TStrings; aUpdateExisting : Boolean) : Integer; override;
    // Names of the triggers
    Function GetTriggerList(aList : TStrings) : Integer; override;
    // Import triggers with timing, event, WHEN clause and the BEGIN ... END body
    Function ImportTriggers(aTriggers : TDDTriggerDefs; aList : TStrings; aUpdateExisting : Boolean) : Integer; override;
  end;

  { TFPDDSQLiteSQLEngine }

  // SQL generation for SQLite 3. Keys and constraints are declared inside CREATE TABLE; statements
  // SQLite cannot run on an existing table return an empty string and need RebuildTableSQL.
  TFPDDSQLiteSQLEngine = Class(TFPDDSQLEngine, IDDTableRebuilder)
  Private
    function FieldDomain(aField : TDDFieldDef) : TDDDomainDef;
    function FieldDataType(aField : TDDFieldDef) : String;
    function ColumnSQL(aField : TDDFieldDef; aPrimaryKey : Boolean; const aPKName : String) : String;
    function ForeignKeyClauseSQL(aKey : TDDForeignKeyDef) : String;
    function BuildCreateTable(aTable : TDDTableDef; const aTableName : String; aFields, aKeyFields : TFPDDFieldList) : String;
  Protected
    // False: SQLite stores no comments
    Function GetSupportsComments : Boolean; override;
    // True if indexes can be created on an expression
    Function GetSupportsExpressionIndexes : Boolean; override;
    Function GetSupportsIfNotExists : Boolean; override;
    Procedure FillReservedWords(AList : TStrings); override;
    Function GetCanAlterFieldType : Boolean; override;
    Function GetCanAlterNullability : Boolean; override;
    Function GetSupportsTransactionalDDL : Boolean; override;
    Function GetSupportsSchemas : Boolean; override;
    Function GetSupportsDomains : Boolean; override;
    Function GetSupportsEnumTypes : Boolean; override;
    Function FieldDeclarationString(FD : TDDFieldDef) : String; override;
  Public
    // Declaration of portable type ft in the dialect
    Function FieldTypeString(ft : TFieldType; ASize,APrecision : Integer) : String; override;
    Constructor Create; override;
    Class Function DialectName : String; override;
    // Default expression as SQLite accepts it after DEFAULT: literals as is, other expressions in parentheses
    Function DefaultSQL(const aDefault : String) : String;
    // Map a declared SQLite type to a portable type, by name and else by SQLite type affinity
    Function NativeTypeToFieldType(const ADBTypeName : String; out ASize, APrecision : Integer) : TFieldType; override;
    // CREATE TABLE with primary key, unique, check and foreign key constraints inline
    Function CreateCreateSQL(Fields,KeyFields : TFPDDFieldList) : String; override; overload;
    // CREATE INDEX with COLLATE NOCASE, DESC, expression and WHERE; empty for primary key and constraint indexes
    Function CreateIndexSQL(Index : TDDIndexDef) : String; override;
    // Empty: foreign keys are declared in CREATE TABLE
    Function CreateForeignKeySQL(ForeignKey: TDDForeignKeyDef) : String; override;
    // Empty: SQLite has no sequences
    Function CreateSequenceSQL(Sequence : TDDSequenceDef) : String; override;
    // Empty: SQLite has no domains
    Function CreateDomainSQL(Domain : TDDDomainDef) : String; override;
    // Empty: check constraints are declared in CREATE TABLE
    Function CreateCheckConstraintSQL(ACheck : TDDCheckConstraintDef) : String; override;
    // Empty: unique constraints are declared in CREATE TABLE
    Function CreateUniqueConstraintSQL(AUnique : TDDUniqueConstraintDef) : String; override;
    // CREATE VIEW with the column names and the stored SELECT
    Function CreateViewSQL(AView : TDDViewDef) : String; override;
    // CREATE TRIGGER with the stored body; raises EDataDict for a SQLite trigger without exactly one event.
    // A trigger of another dialect gets its events joined with OR
    Function CreateTriggerSQL(ATrigger : TDDTriggerDef) : String; override;
    // Empty: SQLite has no stored procedures
    Function CreateProcedureSQL(AProc : TDDProcedureDef) : String; override;
    // Empty: SQLite has no schemas
    Function CreateSchemaSQL(ASchema : TDDSchemaDef) : String; override;
    // Empty: SQLite has no roles
    Function CreateRoleSQL(ARole : TDDRoleDef) : String; override;
    // Empty: user types are mapped on the columns that use them
    Function CreateUserTypeSQL(AUserType : TDDUserTypeDef) : String; override;
    // Empty: SQLite has no comments
    Function CreateCommentSQL(AObjectType : TObjectType; const AObjectName, AComment : String) : String; override;
    // Empty: SQLite has no grants
    Function CreateGrantSQL(AGrant : TDDGrantDef) : String; override;
    // Empty: SQLite has no grants
    Function RevokeGrantSQL(AGrant : TDDGrantDef) : String; override;
    // DROP VIEW
    Function DropViewSQL(AView : TDDViewDef) : String; override;
    // Empty: dropping a foreign key needs RebuildTableSQL
    Function DropForeignKeySQL(AForeignKey : TDDForeignKeyDef) : String; override;
    // Empty: dropping a constraint needs RebuildTableSQL
    Function DropConstraintSQL(const ATableName, AConstraintName : String) : String; override;
    // Empty: SQLite has no stored procedures
    Function DropProcedureSQL(AProc : TDDProcedureDef) : String; override;
    // Empty: SQLite has no sequences
    Function DropSequenceSQL(ASequence : TDDSequenceDef) : String; override;
    // Empty: SQLite has no domains
    Function DropDomainSQL(ADomain : TDDDomainDef) : String; override;
    // Empty: SQLite has no schemas
    Function DropSchemaSQL(ASchema : TDDSchemaDef) : String; override;
    // Empty: SQLite has no roles
    Function DropRoleSQL(ARole : TDDRoleDef) : String; override;
    // Empty: SQLite has no user types
    Function DropUserTypeSQL(AUserType : TDDUserTypeDef) : String; override;
    // ALTER TABLE ... ADD COLUMN; check CanAddFieldInPlace first
    Function AddFieldSQL(AField : TDDFieldDef) : String; override;
    // ALTER TABLE ... DROP COLUMN; empty for a target version before 3.35
    Function DropFieldSQL(AField : TDDFieldDef) : String; override;
    // Empty: changing a type needs RebuildTableSQL
    Function AlterFieldTypeSQL(AField : TDDFieldDef) : String; override;
    // Empty: changing nullability needs RebuildTableSQL
    Function AlterFieldNullSQL(AField : TDDFieldDef) : String; override;
    // Empty: changing a default needs RebuildTableSQL
    Function AlterFieldDefaultSQL(AField : TDDFieldDef) : String; override;
    // ALTER TABLE ... RENAME COLUMN; empty for a target version before 3.25
    Function RenameFieldSQL(AField : TDDFieldDef; const ANewName : String) : String; override;
    // Empty: SQLite has no sequences
    Function SetSequenceValueSQL(ASequence : TDDSequenceDef; AValue : Int64) : String; override;
    // True if ALTER TABLE ADD COLUMN can add aField: no key, identity, unique, stored computed value,
    // NOT NULL without default, or CURRENT_* or parenthesized default
    Function CanAddFieldInPlace(aField : TDDFieldDef) : Boolean;
    // Add to aSQL, one statement per item, the table rebuild that gives aOldTable the definition of aNewTable:
    //   PRAGMA legacy_alter_table=ON; CREATE TABLE <new name>__rebuild; INSERT ... SELECT of the fields
    //   present in both; DROP TABLE <old name>; ALTER TABLE <new name>__rebuild RENAME TO <new name>;
    //   CREATE INDEX and CREATE TRIGGER for aNewTable; PRAGMA legacy_alter_table=OFF.
    // aFieldMap holds NewField=OldField pairs; other fields take the old field of the same name.
    // Run the statements in one transaction, with PRAGMA foreign_keys=OFF set before that transaction.
    Procedure RebuildTableSQL(aOldTable, aNewTable : TDDTableDef; aSQL : TStrings; aFieldMap : TStrings = Nil);
    // IDDTableRebuilder.RebuildTableSQL maps to RebuildTable
    Function IDDTableRebuilder.RebuildTableSQL = RebuildTable;
  Public
    // Add the rebuild of aCurrent into aDesired to aSQL; True if statements were added
    Function RebuildTable(aCurrent, aDesired : TDDTableDef; aSQL : TStrings) : Boolean;
  end;

Procedure RegisterSQLite3DDEngine;
Procedure UnRegisterSQLite3DDEngine;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses Data.SqlDb.Sqlite3;
{$ELSE FPC_DOTTEDUNITS}
uses sqlite3conn;
{$ENDIF FPC_DOTTEDUNITS}

Resourcestring
  SErrSQLiteTriggerEvents = 'SQLite trigger "%s" must have exactly one of the events INSERT, UPDATE or DELETE';

Const
  SQLiteDialectName = 'SQLite';
  RebuildSuffix = '__rebuild';

Type
  TSQLiteTokenKind = (stkEOF, stkIdent, stkQuoted, stkString, stkNumber, stkSymbol);

  TSQLiteToken = record
    Kind : TSQLiteTokenKind;
    Value : String;
    StartPos, EndPos : Integer;
  end;

  { TSQLiteParser }

  // Tokenizer with helpers to walk the CREATE statements stored in sqlite_master.
  TSQLiteParser = class
  private
    FSQL : String;
    FTokens : Array of TSQLiteToken;
    FCount : Integer;
    FPos : Integer;
    procedure AddToken(aKind : TSQLiteTokenKind; const aValue : String; aStart, aEnd : Integer);
    procedure Tokenize;
  public
    // Tokenize aSQL; comments are skipped
    constructor Create(const aSQL : String);
    // Token at the current position plus aOffset; stkEOF past the end
    function Token(aOffset : Integer = 0) : TSQLiteToken;
    // True when all tokens are consumed
    function AtEnd : Boolean;
    // True if the token at aOffset is the unquoted keyword aKeyword
    function IsKeyword(const aKeyword : String; aOffset : Integer = 0) : Boolean;
    // True if the token at aOffset is the symbol aSymbol
    function IsSymbol(aSymbol : Char; aOffset : Integer = 0) : Boolean;
    // Skip the keyword if it is the current token
    function Accept(const aKeyword : String) : Boolean;
    // Skip the symbol if it is the current token
    function AcceptSymbol(aSymbol : Char) : Boolean;
    // Go to the next token
    procedure Next;
    // Skip ON CONFLICT <resolution> if it is next
    procedure SkipConflictClause;
    // Read a possibly quoted and schema-qualified name; returns the name without schema
    function ReadName : String;
    // At '(': skip past the matching ')' and return the index of that ')'
    function SkipGroup : Integer;
    // At '(': return the text between the parentheses and skip past the ')'
    function GroupText : String;
    // At '(': return the first name of each comma-separated element, separated by ';'
    function GroupNames : String;
    // Source text from token aFirst up to and including token aLast
    function SpanText(aFirst, aLast : Integer) : String;
    // Index of the last token that is not a ';'
    function LastIndex : Integer;
    // Current token index
    property Position : Integer read FPos write FPos;
    // Number of tokens
    property Count : Integer read FCount;
  end;

  // Column details of a CREATE TABLE statement that the pragmas do not give.
  TSQLiteColumnParse = record
    Name, Collation, DefaultValue, Check, ComputedExpression : String;
    HasDefault, AutoIncrement, ComputedStored : Boolean;
  end;

  // A named or unnamed table constraint of a CREATE TABLE statement.
  TSQLiteConstraintParse = record
    Name, Fields, Expression, RefTable, RefFields : String;
    Deferrable : TDDDeferrable;
  end;
  TSQLiteConstraintParseArray = Array of TSQLiteConstraintParse;

  { TSQLiteTableParse }

  // Result of parsing a CREATE TABLE statement.
  TSQLiteTableParse = class
  private
    procedure AddConstraint(var aList : TSQLiteConstraintParseArray; const aName, aFields, aExpression : String);
    procedure ParseForeignKey(aParser : TSQLiteParser; const aName, aFields : String);
    procedure ParseColumn(aParser : TSQLiteParser);
    procedure ParseTableConstraint(aParser : TSQLiteParser);
  public
    Columns : Array of TSQLiteColumnParse;
    Checks, Uniques, ForeignKeys : TSQLiteConstraintParseArray;
    PrimaryKeyName : String;
    // Fill the fields from aSQL
    procedure Parse(const aSQL : String);
    // Index of the column named aName, -1 if not found
    function FindColumn(const aName : String) : Integer;
  end;

  // One key column of a CREATE INDEX statement.
  TSQLiteIndexColumn = record
    Name, Expression, Collation : String;
    Descending : Boolean;
  end;

  { TSQLiteIndexParse }

  // Result of parsing a CREATE INDEX statement.
  TSQLiteIndexParse = class
  public
    Columns : Array of TSQLiteIndexColumn;
    KeyText, WhereClause : String;
    // Fill the fields from aSQL
    procedure Parse(const aSQL : String);
  end;


procedure RegisterSQLite3DDEngine;

begin
  RegisterDictionaryEngine(TSQLDBSQLITE3DDEngine);
end;


procedure UnRegisterSQLite3DDEngine;

begin
  UnRegisterDictionaryEngine(TSQLDBSQLITE3DDEngine);
end;


// Append aName to the ';'-separated list aList.
procedure AddName(var aList : String; const aName : String);

begin
  if aList<>'' then
    aList:=aList+';';
  aList:=aList+aName;
end;


// True if aName occurs in the ';'-separated list aList, case insensitive.
function InNameList(const aName, aList : String) : Boolean;

begin
  Result:=Pos(';'+UpperCase(aName)+';',';'+UpperCase(StringReplace(aList,' ','',[rfReplaceAll]))+';')>0;
end;


// Map a declared SQLite column type to a portable type: known type names first, then SQLite type affinity.
function SQLiteTypeToFieldType(const aType : String; out aSize, aPrecision : Integer) : TFieldType;

Var
  lName,lArgs : String;
  P,Q,lArg1,lArg2 : Integer;

begin
  aSize:=0;
  aPrecision:=0;
  lArg1:=0;
  lArg2:=0;
  lName:=UpperCase(Trim(aType));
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
  While Pos('  ',lName)>0 do
    lName:=StringReplace(lName,'  ',' ',[rfReplaceAll]);
  case lName of
    'INTEGER','INT','INT4','MEDIUMINT' :
      Result:=ftInteger;
    'BIGINT','INT8','LARGEINT','UNSIGNED BIG INT' :
      Result:=ftLargeint;
    'SMALLINT','INT2','TINYINT' :
      Result:=ftSmallint;
    'WORD' :
      Result:=ftWord;
    'BOOLEAN','BOOL' :
      Result:=ftBoolean;
    'REAL','FLOAT4' :
      Result:=ftSingle;
    'FLOAT','FLOAT8','DOUBLE','DOUBLE PRECISION' :
      Result:=ftFloat;
    'CURRENCY','MONEY' :
      Result:=ftCurrency;
    'NUMERIC','DECIMAL','DEC' :
      begin
      if lArg1>18 then
        Result:=ftFMTBcd
      else
        Result:=ftBCD;
      aPrecision:=lArg1;
      aSize:=lArg2;
      end;
    'DATE' :
      Result:=ftDate;
    'TIME' :
      Result:=ftTime;
    'DATETIME','TIMESTAMP' :
      Result:=ftDateTime;
    'VARCHAR','CHARACTER VARYING','CHAR VARYING','VARYING CHARACTER' :
      begin
      Result:=ftString;
      aSize:=lArg1;
      end;
    'NVARCHAR','NATIONAL CHARACTER VARYING','NATIONAL CHAR VARYING','NATIVE CHARACTER' :
      begin
      Result:=ftWideString;
      aSize:=lArg1;
      end;
    'CHAR','CHARACTER' :
      begin
      Result:=ftFixedChar;
      aSize:=lArg1;
      if aSize=0 then
        aSize:=1;
      end;
    'NCHAR','NATIONAL CHARACTER','NATIONAL CHAR' :
      begin
      Result:=ftFixedWideChar;
      aSize:=lArg1;
      if aSize=0 then
        aSize:=1;
      end;
    'TEXT','CLOB' :
      Result:=ftMemo;
    'NTEXT','NCLOB' :
      Result:=ftWideMemo;
    'BLOB','' :
      Result:=ftBlob;
    'BINARY' :
      begin
      Result:=ftBytes;
      aSize:=lArg1;
      end;
    'VARBINARY' :
      begin
      Result:=ftVarBytes;
      aSize:=lArg1;
      end;
    'GUID','UUID' :
      begin
      Result:=ftGuid;
      aSize:=38;
      end;
  else
    if Copy(lName,1,9)='TIMESTAMP' then
      Result:=ftDateTime
    else if Copy(lName,1,5)='TIME ' then
      Result:=ftTime
    else if Pos('INT',lName)>0 then
      Result:=ftLargeint
    else if (Pos('CHAR',lName)>0) or (Pos('CLOB',lName)>0) or (Pos('TEXT',lName)>0) then
      Result:=ftMemo
    else if Pos('BLOB',lName)>0 then
      Result:=ftBlob
    else if (Pos('REAL',lName)>0) or (Pos('FLOA',lName)>0) or (Pos('DOUB',lName)>0) then
      Result:=ftFloat
    else
      Result:=ftFMTBcd;
  end;
end;


// SQL text of an FK action; empty for faNone and faNoAction.
function ForeignKeyActionSQL(aAction : TDDForeignKeyAction) : String;

begin
  case aAction of
    faRestrict : Result:='RESTRICT';
    faCascade : Result:='CASCADE';
    faSetNull : Result:='SET NULL';
    faSetDefault : Result:='SET DEFAULT';
  else
    Result:='';
  end;
end;


// FK action as reported by pragma foreign_key_list.
function ForeignKeyActionFromSQLite(const aAction : String) : TDDForeignKeyAction;

begin
  case UpperCase(Trim(aAction)) of
    'CASCADE' : Result:=faCascade;
    'SET NULL' : Result:=faSetNull;
    'SET DEFAULT' : Result:=faSetDefault;
    'RESTRICT' : Result:=faRestrict;
  else
    Result:=faNoAction;
  end;
end;


// True if aExpr is one parenthesized group.
function IsParenthesized(const aExpr : String) : Boolean;

Var
  lParser : TSQLiteParser;

begin
  lParser:=TSQLiteParser.Create(aExpr);
  try
    Result:=lParser.IsSymbol('(') and (lParser.SkipGroup=lParser.Count-1);
  finally
    lParser.Free;
  end;
end;


// aExpr in parentheses unless it is one parenthesized group already.
function WrapParentheses(const aExpr : String) : String;

begin
  Result:=Trim(aExpr);
  if not IsParenthesized(Result) then
    Result:='('+Result+')';
end;


// aExpr with every unquoted identifier aOld replaced by aNew.
function ReplaceIdentifier(const aExpr, aOld, aNew : String) : String;

Var
  lParser : TSQLiteParser;
  lLast,I : Integer;

begin
  Result:='';
  lLast:=1;
  lParser:=TSQLiteParser.Create(aExpr);
  try
    For I:=0 to lParser.Count-1 do
      if lParser.IsKeyword(aOld,I) then
        begin
        Result:=Result+Copy(aExpr,lLast,lParser.Token(I).StartPos-lLast)+aNew;
        lLast:=lParser.Token(I).EndPos;
        end;
  finally
    lParser.Free;
  end;
  Result:=Result+Copy(aExpr,lLast,Length(aExpr)-lLast+1);
end;


{ TSQLiteParser }

constructor TSQLiteParser.Create(const aSQL : String);

begin
  FSQL:=aSQL;
  Tokenize;
end;


procedure TSQLiteParser.AddToken(aKind : TSQLiteTokenKind; const aValue : String; aStart, aEnd : Integer);

begin
  if FCount=Length(FTokens) then
    SetLength(FTokens,FCount*2+16);
  FTokens[FCount].Kind:=aKind;
  FTokens[FCount].Value:=aValue;
  FTokens[FCount].StartPos:=aStart;
  FTokens[FCount].EndPos:=aEnd;
  Inc(FCount);
end;


procedure TSQLiteParser.Tokenize;

Const
  IdentStart = ['A'..'Z','a'..'z','_',#128..#255];
  IdentChars = IdentStart+['0'..'9','$'];

Var
  P,L,lStart : Integer;
  C,lQuote : Char;
  lValue : String;

begin
  FCount:=0;
  L:=Length(FSQL);
  P:=1;
  While P<=L do
    begin
    C:=FSQL[P];
    lStart:=P;
    if C in [#0..' '] then
      Inc(P)
    else if (C='-') and (P<L) and (FSQL[P+1]='-') then
      begin
      While (P<=L) and not (FSQL[P] in [#10,#13]) do
        Inc(P);
      end
    else if (C='/') and (P<L) and (FSQL[P+1]='*') then
      begin
      Inc(P,2);
      While (P<L) and not ((FSQL[P]='*') and (FSQL[P+1]='/')) do
        Inc(P);
      Inc(P,2);
      end
    else if C in ['''','"','`','['] then
      begin
      if C='[' then
        lQuote:=']'
      else
        lQuote:=C;
      lValue:='';
      Inc(P);
      While P<=L do
        begin
        if FSQL[P]=lQuote then
          begin
          if (lQuote<>']') and (P<L) and (FSQL[P+1]=lQuote) then
            begin
            lValue:=lValue+lQuote;
            Inc(P,2);
            Continue;
            end;
          Inc(P);
          Break;
          end;
        lValue:=lValue+FSQL[P];
        Inc(P);
        end;
      if C='''' then
        AddToken(stkString,lValue,lStart,P)
      else
        AddToken(stkQuoted,lValue,lStart,P);
      end
    else if C in IdentStart then
      begin
      While (P<=L) and (FSQL[P] in IdentChars) do
        Inc(P);
      AddToken(stkIdent,Copy(FSQL,lStart,P-lStart),lStart,P);
      end
    else if (C in ['0'..'9']) or ((C='.') and (P<L) and (FSQL[P+1] in ['0'..'9'])) then
      begin
      While (P<=L) and (FSQL[P] in ['0'..'9','.','A'..'Z','a'..'z','_']) do
        begin
        if (FSQL[P] in ['e','E']) and (P<L) and (FSQL[P+1] in ['+','-']) then
          Inc(P);
        Inc(P);
        end;
      AddToken(stkNumber,Copy(FSQL,lStart,P-lStart),lStart,P);
      end
    else
      begin
      Inc(P);
      AddToken(stkSymbol,C,lStart,P);
      end;
    end;
  FPos:=0;
end;


function TSQLiteParser.Token(aOffset : Integer) : TSQLiteToken;

Var
  I : Integer;

begin
  I:=FPos+aOffset;
  if (I>=0) and (I<FCount) then
    Result:=FTokens[I]
  else
    begin
    Result.Kind:=stkEOF;
    Result.Value:='';
    Result.StartPos:=Length(FSQL)+1;
    Result.EndPos:=Length(FSQL)+1;
    end;
end;


function TSQLiteParser.AtEnd : Boolean;

begin
  Result:=FPos>=FCount;
end;


function TSQLiteParser.IsKeyword(const aKeyword : String; aOffset : Integer) : Boolean;

Var
  lToken : TSQLiteToken;

begin
  lToken:=Token(aOffset);
  Result:=(lToken.Kind=stkIdent) and SameText(lToken.Value,aKeyword);
end;


function TSQLiteParser.IsSymbol(aSymbol : Char; aOffset : Integer) : Boolean;

Var
  lToken : TSQLiteToken;

begin
  lToken:=Token(aOffset);
  Result:=(lToken.Kind=stkSymbol) and (lToken.Value=aSymbol);
end;


function TSQLiteParser.Accept(const aKeyword : String) : Boolean;

begin
  Result:=IsKeyword(aKeyword);
  if Result then
    Next;
end;


function TSQLiteParser.AcceptSymbol(aSymbol : Char) : Boolean;

begin
  Result:=IsSymbol(aSymbol);
  if Result then
    Next;
end;


procedure TSQLiteParser.Next;

begin
  if FPos<FCount then
    Inc(FPos);
end;


procedure TSQLiteParser.SkipConflictClause;

begin
  if IsKeyword('ON') and IsKeyword('CONFLICT',1) then
    begin
    Next;
    Next;
    Next;
    end;
end;


function TSQLiteParser.ReadName : String;

begin
  Result:='';
  if Token.Kind in [stkIdent,stkQuoted,stkString] then
    begin
    Result:=Token.Value;
    Next;
    if IsSymbol('.') and (Token(1).Kind in [stkIdent,stkQuoted,stkString]) then
      begin
      Next;
      Result:=Token.Value;
      Next;
      end;
    end;
end;


function TSQLiteParser.SkipGroup : Integer;

Var
  lDepth : Integer;

begin
  Result:=-1;
  if not IsSymbol('(') then
    Exit;
  lDepth:=0;
  While FPos<FCount do
    begin
    if IsSymbol('(') then
      Inc(lDepth)
    else if IsSymbol(')') then
      begin
      Dec(lDepth);
      if lDepth=0 then
        begin
        Result:=FPos;
        Next;
        Exit;
        end;
      end;
    Next;
    end;
  Result:=FCount-1;
end;


function TSQLiteParser.GroupText : String;

Var
  lStart,lEnd : Integer;

begin
  Result:='';
  lStart:=FPos+1;
  lEnd:=SkipGroup;
  if lEnd>lStart then
    Result:=SpanText(lStart,lEnd-1);
end;


function TSQLiteParser.GroupNames : String;

begin
  Result:='';
  if not AcceptSymbol('(') then
    Exit;
  While not AtEnd do
    begin
    AddName(Result,ReadName);
    While not (AtEnd or IsSymbol(',') or IsSymbol(')')) do
      if IsSymbol('(') then
        SkipGroup
      else
        Next;
    if AcceptSymbol(')') then
      Break;
    AcceptSymbol(',');
    end;
end;


function TSQLiteParser.SpanText(aFirst, aLast : Integer) : String;

begin
  if (aFirst<0) or (aLast<aFirst) or (aLast>=FCount) then
    Result:=''
  else
    Result:=Copy(FSQL,FTokens[aFirst].StartPos,FTokens[aLast].EndPos-FTokens[aFirst].StartPos);
end;


function TSQLiteParser.LastIndex : Integer;

begin
  Result:=FCount-1;
  While (Result>=0) and (FTokens[Result].Kind=stkSymbol) and (FTokens[Result].Value=';') do
    Dec(Result);
end;


{ TSQLiteTableParse }

procedure TSQLiteTableParse.AddConstraint(var aList : TSQLiteConstraintParseArray; const aName, aFields, aExpression : String);

Var
  I : Integer;

begin
  I:=Length(aList);
  SetLength(aList,I+1);
  aList[I].Name:=aName;
  aList[I].Fields:=aFields;
  aList[I].Expression:=aExpression;
  aList[I].RefTable:='';
  aList[I].RefFields:='';
  aList[I].Deferrable:=dfNotDeferrable;
end;


procedure TSQLiteTableParse.ParseForeignKey(aParser : TSQLiteParser; const aName, aFields : String);

Var
  I : Integer;

begin
  AddConstraint(ForeignKeys,aName,aFields,'');
  I:=Length(ForeignKeys)-1;
  aParser.Accept('REFERENCES');
  ForeignKeys[I].RefTable:=aParser.ReadName;
  if aParser.IsSymbol('(') then
    ForeignKeys[I].RefFields:=aParser.GroupNames;
  While not aParser.AtEnd do
    if aParser.Accept('ON') then
      begin
      aParser.Next;
      if aParser.IsKeyword('SET') or aParser.IsKeyword('NO') then
        aParser.Next;
      aParser.Next;
      end
    else if aParser.Accept('MATCH') then
      aParser.Next
    else if aParser.IsKeyword('NOT') and aParser.IsKeyword('DEFERRABLE',1) then
      begin
      aParser.Next;
      aParser.Next;
      ForeignKeys[I].Deferrable:=dfNotDeferrable;
      if aParser.Accept('INITIALLY') then
        aParser.Next;
      end
    else if aParser.Accept('DEFERRABLE') then
      begin
      ForeignKeys[I].Deferrable:=dfInitiallyImmediate;
      if aParser.Accept('INITIALLY') then
        begin
        if aParser.IsKeyword('DEFERRED') then
          ForeignKeys[I].Deferrable:=dfInitiallyDeferred;
        aParser.Next;
        end;
      end
    else
      Break;
end;


procedure TSQLiteTableParse.ParseColumn(aParser : TSQLiteParser);

Const
  ConstraintWords : Array[0..10] of String = ('CONSTRAINT','PRIMARY','NOT','NULL','UNIQUE','CHECK',
    'DEFAULT','COLLATE','REFERENCES','GENERATED','AS');

Var
  C,lStart : Integer;
  lName,lExpr : String;

  // True if the current token starts a column constraint.
  function AtConstraint : Boolean;

  Var
    S : String;

  begin
    Result:=False;
    for S in ConstraintWords do
      if aParser.IsKeyword(S) then
        Exit(True);
  end;

begin
  C:=Length(Columns);
  SetLength(Columns,C+1);
  Columns[C].Name:=aParser.ReadName;
  While not (aParser.AtEnd or aParser.IsSymbol(',') or aParser.IsSymbol(')') or AtConstraint) do
    if aParser.IsSymbol('(') then
      aParser.SkipGroup
    else
      aParser.Next;
  While not (aParser.AtEnd or aParser.IsSymbol(',') or aParser.IsSymbol(')')) do
    begin
    lName:='';
    if aParser.Accept('CONSTRAINT') then
      lName:=aParser.ReadName;
    if aParser.Accept('PRIMARY') then
      begin
      aParser.Accept('KEY');
      if not aParser.Accept('ASC') then
        aParser.Accept('DESC');
      aParser.SkipConflictClause;
      PrimaryKeyName:=lName;
      if aParser.Accept('AUTOINCREMENT') then
        Columns[C].AutoIncrement:=True;
      end
    else if aParser.Accept('NOT') or aParser.Accept('NULL') then
      begin
      aParser.Accept('NULL');
      aParser.SkipConflictClause;
      end
    else if aParser.Accept('UNIQUE') then
      begin
      aParser.SkipConflictClause;
      AddConstraint(Uniques,lName,Columns[C].Name,'');
      end
    else if aParser.Accept('CHECK') then
      begin
      lExpr:=aParser.GroupText;
      if lName<>'' then
        AddConstraint(Checks,lName,'',lExpr)
      else if Columns[C].Check='' then
        Columns[C].Check:=lExpr
      else
        Columns[C].Check:='('+Columns[C].Check+') AND ('+lExpr+')';
      end
    else if aParser.Accept('DEFAULT') then
      begin
      Columns[C].HasDefault:=True;
      if aParser.IsSymbol('(') then
        Columns[C].DefaultValue:=aParser.GroupText
      else
        begin
        lStart:=aParser.Position;
        if aParser.IsSymbol('+') or aParser.IsSymbol('-') then
          aParser.Next;
        Columns[C].DefaultValue:=aParser.SpanText(lStart,aParser.Position);
        aParser.Next;
        end;
      end
    else if aParser.Accept('COLLATE') then
      Columns[C].Collation:=aParser.ReadName
    else if aParser.IsKeyword('REFERENCES') then
      ParseForeignKey(aParser,lName,Columns[C].Name)
    else if aParser.IsKeyword('GENERATED') or aParser.IsKeyword('AS') then
      begin
      aParser.Accept('GENERATED');
      aParser.Accept('ALWAYS');
      aParser.Accept('AS');
      Columns[C].ComputedExpression:=aParser.GroupText;
      if aParser.Accept('STORED') then
        Columns[C].ComputedStored:=True
      else
        aParser.Accept('VIRTUAL');
      end
    else if lName='' then
      aParser.Next;
    end;
end;


procedure TSQLiteTableParse.ParseTableConstraint(aParser : TSQLiteParser);

Var
  lName,lFields : String;

begin
  lName:='';
  if aParser.Accept('CONSTRAINT') then
    lName:=aParser.ReadName;
  if aParser.Accept('PRIMARY') then
    begin
    aParser.Accept('KEY');
    aParser.GroupNames;
    PrimaryKeyName:=lName;
    end
  else if aParser.Accept('UNIQUE') then
    AddConstraint(Uniques,lName,aParser.GroupNames,'')
  else if aParser.Accept('CHECK') then
    AddConstraint(Checks,lName,'',aParser.GroupText)
  else if aParser.Accept('FOREIGN') then
    begin
    aParser.Accept('KEY');
    lFields:=aParser.GroupNames;
    ParseForeignKey(aParser,lName,lFields);
    end;
  While not (aParser.AtEnd or aParser.IsSymbol(',') or aParser.IsSymbol(')')) do
    if aParser.IsSymbol('(') then
      aParser.SkipGroup
    else
      aParser.Next;
end;


procedure TSQLiteTableParse.Parse(const aSQL : String);

Var
  lParser : TSQLiteParser;

begin
  Columns:=Nil;
  Checks:=Nil;
  Uniques:=Nil;
  ForeignKeys:=Nil;
  PrimaryKeyName:='';
  lParser:=TSQLiteParser.Create(aSQL);
  try
    While not (lParser.AtEnd or lParser.IsSymbol('(')) do
      lParser.Next;
    if not lParser.AcceptSymbol('(') then
      Exit;
    While not lParser.AtEnd do
      begin
      if lParser.IsKeyword('CONSTRAINT') or lParser.IsKeyword('PRIMARY') or lParser.IsKeyword('UNIQUE')
         or lParser.IsKeyword('CHECK') or lParser.IsKeyword('FOREIGN') then
        ParseTableConstraint(lParser)
      else
        ParseColumn(lParser);
      if lParser.AcceptSymbol(')') then
        Break;
      lParser.AcceptSymbol(',');
      end;
  finally
    lParser.Free;
  end;
end;


function TSQLiteTableParse.FindColumn(const aName : String) : Integer;

begin
  Result:=Length(Columns)-1;
  While (Result>=0) and not SameText(Columns[Result].Name,aName) do
    Dec(Result);
end;


{ TSQLiteIndexParse }

procedure TSQLiteIndexParse.Parse(const aSQL : String);

Var
  lParser : TSQLiteParser;
  lFirst,lLast,lStart,C : Integer;

begin
  Columns:=Nil;
  KeyText:='';
  WhereClause:='';
  lParser:=TSQLiteParser.Create(aSQL);
  try
    While not (lParser.AtEnd or lParser.IsKeyword('ON')) do
      lParser.Next;
    lParser.Accept('ON');
    lParser.ReadName;
    if not lParser.IsSymbol('(') then
      Exit;
    lStart:=lParser.Position+1;
    lParser.Next;
    While not lParser.AtEnd do
      begin
      lFirst:=lParser.Position;
      While not (lParser.AtEnd or lParser.IsSymbol(',') or lParser.IsSymbol(')')) do
        if lParser.IsSymbol('(') then
          lParser.SkipGroup
        else
          lParser.Next;
      lLast:=lParser.Position-1;
      C:=Length(Columns);
      SetLength(Columns,C+1);
      Columns[C].Descending:=False;
      if lParser.IsKeyword('DESC',lLast-lParser.Position) then
        begin
        Columns[C].Descending:=True;
        Dec(lLast);
        end
      else if lParser.IsKeyword('ASC',lLast-lParser.Position) then
        Dec(lLast);
      if (lLast-1>lFirst) and lParser.IsKeyword('COLLATE',lLast-1-lParser.Position) then
        begin
        Columns[C].Collation:=lParser.Token(lLast-lParser.Position).Value;
        Dec(lLast,2);
        end;
      if (lLast=lFirst) and (lParser.Token(lFirst-lParser.Position).Kind in [stkIdent,stkQuoted]) then
        Columns[C].Name:=lParser.Token(lFirst-lParser.Position).Value
      else
        Columns[C].Expression:=lParser.SpanText(lFirst,lLast);
      if lParser.IsSymbol(')') then
        begin
        KeyText:=lParser.SpanText(lStart,lParser.Position-1);
        lParser.Next;
        Break;
        end;
      lParser.Next;
      end;
    if lParser.Accept('WHERE') then
      WhereClause:=lParser.SpanText(lParser.Position,lParser.LastIndex);
  finally
    lParser.Free;
  end;
end;


// Skip CREATE [TEMP|TEMPORARY] <aKind> [IF NOT EXISTS] <name>.
procedure SkipCreateHeader(aParser : TSQLiteParser; const aKind : String);

begin
  aParser.Accept('CREATE');
  if not aParser.Accept('TEMP') then
    aParser.Accept('TEMPORARY');
  aParser.Accept(aKind);
  if aParser.IsKeyword('IF') then
    begin
    aParser.Next;
    aParser.Accept('NOT');
    aParser.Accept('EXISTS');
    end;
  aParser.ReadName;
end;


// Fill the column names and SELECT text of a view from its CREATE VIEW statement.
procedure ParseViewSQL(const aSQL : String; aView : TDDViewDef);

Var
  lParser : TSQLiteParser;

begin
  lParser:=TSQLiteParser.Create(aSQL);
  try
    SkipCreateHeader(lParser,'VIEW');
    if lParser.IsSymbol('(') then
      aView.ColumnNames:=lParser.GroupNames
    else
      aView.ColumnNames:='';
    lParser.Accept('AS');
    aView.Source:=lParser.SpanText(lParser.Position,lParser.LastIndex);
  finally
    lParser.Free;
  end;
end;


// Fill timing, event, update fields, WHEN clause and body of a trigger from its CREATE TRIGGER statement.
procedure ParseTriggerSQL(const aSQL : String; aTrigger : TDDTriggerDef);

Var
  lParser : TSQLiteParser;
  lStart : Integer;
  lFields : String;

begin
  aTrigger.Timing:=trBefore;
  aTrigger.Events:=[];
  aTrigger.UpdateFields:='';
  aTrigger.WhenClause:='';
  aTrigger.Body:='';
  aTrigger.ForEachRow:=True;
  lParser:=TSQLiteParser.Create(aSQL);
  try
    SkipCreateHeader(lParser,'TRIGGER');
    if lParser.Accept('AFTER') then
      aTrigger.Timing:=trAfter
    else if lParser.Accept('INSTEAD') then
      begin
      lParser.Accept('OF');
      aTrigger.Timing:=trInsteadOf;
      end
    else
      lParser.Accept('BEFORE');
    if lParser.Accept('INSERT') then
      aTrigger.Events:=[teInsert]
    else if lParser.Accept('DELETE') then
      aTrigger.Events:=[teDelete]
    else if lParser.Accept('UPDATE') then
      begin
      aTrigger.Events:=[teUpdate];
      if lParser.Accept('OF') then
        begin
        lFields:='';
        Repeat
          AddName(lFields,lParser.ReadName);
        Until not lParser.AcceptSymbol(',');
        aTrigger.UpdateFields:=lFields;
        end;
      end;
    lParser.Accept('ON');
    lParser.ReadName;
    if lParser.Accept('FOR') then
      begin
      lParser.Accept('EACH');
      lParser.Accept('ROW');
      end;
    if lParser.Accept('WHEN') then
      begin
      lStart:=lParser.Position;
      While not (lParser.AtEnd or lParser.IsKeyword('BEGIN')) do
        if lParser.IsSymbol('(') then
          lParser.SkipGroup
        else
          lParser.Next;
      aTrigger.WhenClause:=lParser.SpanText(lStart,lParser.Position-1);
      end;
    aTrigger.Body:=lParser.SpanText(lParser.Position,lParser.LastIndex);
  finally
    lParser.Free;
  end;
end;


{ TSQLDBSQLite3DDEngine }

function TSQLDBSQLite3DDEngine.CreateConnection(AConnectString: String
  ): TSQLConnection;
begin
  Result:=TSQLITE3Connection.Create(Self);
end;


class function TSQLDBSQLite3DDEngine.Description: string;
begin
  Result:='SQLite 3 database using SQLDB';
end;


class function TSQLDBSQLite3DDEngine.DBType: String;
begin
  Result:='SQLITE3';
end;


class function TSQLDBSQLite3DDEngine.EngineCapabilities : TFPDDEngineCapabilities;

begin
  Result:=inherited EngineCapabilities+[ecForeignKeys,ecChecks,ecUniques,ecViews,ecTriggers,ecIdentity,ecComputed];
end;


class function TSQLDBSQLite3DDEngine.SQLDialect : String;

begin
  Result:=SQLiteDialectName;
end;


function TSQLDBSQLite3DDEngine.OpenQuery(const aSQL : String; const aParams : Array of String) : TSQLQuery;

Var
  I : Integer;

begin
  Result:=CreateSQLQuery(Nil);
  try
    Result.ReadOnly:=True;
    Result.SQL.Text:=aSQL;
    For I:=0 to Length(aParams)-1 do
      Result.Params[I].AsString:=aParams[I];
    Result.Open;
  except
    Result.Free;
    Raise;
  end;
end;


function TSQLDBSQLite3DDEngine.SchemaSQL(const aType, aName : String) : String;

Var
  lQuery : TSQLQuery;

begin
  lQuery:=OpenQuery('SELECT sql FROM sqlite_master WHERE type = :t AND name = :n COLLATE NOCASE',[aType,aName]);
  try
    if lQuery.EOF then
      Result:=''
    else
      Result:=lQuery.Fields[0].AsString;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBSQLite3DDEngine.HasPrimaryKeyIndex(const aTableName : String) : Boolean;

Var
  lQuery : TSQLQuery;

begin
  lQuery:=OpenQuery('SELECT name FROM pragma_index_list(:t) WHERE origin = ''pk''',[aTableName]);
  try
    Result:=not lQuery.EOF;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBSQLite3DDEngine.IncludeObject(const aName : String) : Boolean;

begin
  Result:=(ioSystemObjects in ImportOptions) or not SameText(Copy(aName,1,7),'sqlite_');
end;


function TSQLDBSQLite3DDEngine.GetNameList(const aType : String; aList : TStrings) : Integer;

Var
  lQuery : TSQLQuery;

begin
  aList.Clear;
  lQuery:=OpenQuery('SELECT name FROM sqlite_master WHERE type = :t ORDER BY name',[aType]);
  try
    While not lQuery.EOF do
      begin
      if IncludeObject(lQuery.Fields[0].AsString) then
        aList.Add(lQuery.Fields[0].AsString);
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
  Result:=aList.Count;
end;


function TSQLDBSQLite3DDEngine.PrimaryKeyFields(const aTableName : String) : String;

Var
  lQuery : TSQLQuery;

begin
  Result:='';
  lQuery:=OpenQuery('SELECT name FROM pragma_table_xinfo(:t) WHERE pk > 0 ORDER BY pk',[aTableName]);
  try
    While not lQuery.EOF do
      begin
      AddName(Result,lQuery.Fields[0].AsString);
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


procedure TSQLDBSQLite3DDEngine.SetSourceInfo(aDD : TFPDataDictionary);

begin
  if aDD=Nil then
    Exit;
  aDD.SourceDialect:=SQLDialect;
  aDD.SourceVersion:=ServerVersion;
end;


function TSQLDBSQLite3DDEngine.GetServerVersion : String;

Var
  lQuery : TSQLQuery;

begin
  if Connection=Nil then
    Exit('');
  lQuery:=OpenQuery('SELECT sqlite_version()',[]);
  try
    Result:=lQuery.Fields[0].AsString;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBSQLite3DDEngine.GetTableList(List : TStrings) : Integer;

begin
  Result:=GetNameList('table',List);
end;


function TSQLDBSQLite3DDEngine.ImportFields(Table : TDDTableDef) : Integer;

Var
  lParse : TSQLiteTableParse;
  lQuery : TSQLQuery;
  lField : TDDFieldDef;
  lRowID,lAlias : Boolean;
  lPKCount,lCol,lHidden,lSize,lPrecision : Integer;
  lName,lType : String;

begin
  Result:=0;
  SetSourceInfo(Table.DataDictionary);
  lParse:=TSQLiteTableParse.Create;
  try
    lParse.Parse(SchemaSQL('table',Table.TableName));
    lRowID:=not HasPrimaryKeyIndex(Table.TableName);
    lQuery:=OpenQuery('SELECT name, type, "notnull", dflt_value, pk, hidden FROM pragma_table_xinfo(:t) ORDER BY cid',
                      [Table.TableName]);
    try
      lPKCount:=0;
      While not lQuery.EOF do
        begin
        if lQuery.Fields[4].AsInteger>0 then
          Inc(lPKCount);
        lQuery.Next;
        end;
      lQuery.First;
      While not lQuery.EOF do
        begin
        lHidden:=lQuery.Fields[5].AsInteger;
        if lHidden<>1 then
          begin
          lName:=lQuery.Fields[0].AsString;
          lType:=lQuery.Fields[1].AsString;
          lField:=Table.Fields.FindField(lName);
          if lField=Nil then
            lField:=Table.Fields.AddField(lName);
          lAlias:=lRowID and (lPKCount=1) and (lQuery.Fields[4].AsInteger>0) and SameText(Trim(lType),'INTEGER');
          lField.DBTypeName:=lType;
          lField.FieldType:=SQLiteTypeToFieldType(lType,lSize,lPrecision);
          lField.Size:=lSize;
          lField.Precision:=lPrecision;
          lField.Required:=(lQuery.Fields[2].AsInteger<>0) or lAlias;
          lCol:=lParse.FindColumn(lName);
          if (lCol>=0) and lParse.Columns[lCol].HasDefault then
            lField.DBDefault:=lParse.Columns[lCol].DefaultValue
          else
            lField.DBDefault:=lQuery.Fields[3].AsString;
          lField.Collation:='';
          lField.Constraint:='';
          lField.ComputedExpression:='';
          lField.ComputedStored:=False;
          lField.IdentityKind:=ikNone;
          if lCol>=0 then
            begin
            lField.Collation:=lParse.Columns[lCol].Collation;
            lField.Constraint:=lParse.Columns[lCol].Check;
            if lAlias and lParse.Columns[lCol].AutoIncrement then
              lField.IdentityKind:=ikByDefault;
            end;
          if lHidden in [2,3] then
            begin
            if lCol>=0 then
              lField.ComputedExpression:=lParse.Columns[lCol].ComputedExpression;
            lField.ComputedStored:=(lHidden=3);
            end;
          Inc(Result);
          end;
        lQuery.Next;
        end;
    finally
      lQuery.Free;
    end;
  finally
    lParse.Free;
  end;
end;


function TSQLDBSQLite3DDEngine.ImportIndexes(Table : TDDTableDef) : Integer;

Type
  TIndexEntry = record
    Name, Origin : String;
    Unique, Partial : Boolean;
  end;

Var
  lParse : TSQLiteTableParse;
  lIndexParse : TSQLiteIndexParse;
  lQuery : TSQLQuery;
  lEntries : Array of TIndexEntry;
  lIndex : TDDIndexDef;
  I,J,C : Integer;
  lName,lFields,lDesc,lCaseIns : String;
  lHasExpr : Boolean;

  // Existing or new index aName with its key properties cleared.
  function GetIndex(const aName : String) : TDDIndexDef;

  begin
    Result:=Table.Indexes.FindIndex(aName);
    if Result=Nil then
      Result:=Table.Indexes.AddIndex(aName);
    Result.Fields:='';
    Result.Expression:='';
    Result.DescFields:='';
    Result.CaseInsFields:='';
    Result.WhereClause:='';
    Result.ConstraintName:='';
    Result.Options:=[];
  end;

  // Add the primary key index aName on aFields.
  procedure AddPrimaryKey(const aName, aFields : String);

  begin
    lIndex:=GetIndex(aName);
    lIndex.Fields:=aFields;
    lIndex.Options:=[ixPrimary,ixUnique];
    lIndex.ConstraintName:=lParse.PrimaryKeyName;
    if lParse.PrimaryKeyName<>'' then
      Table.PrimaryKeyConstraintName:=lParse.PrimaryKeyName;
    Inc(Result);
  end;

begin
  Result:=0;
  lEntries:=Nil;
  lParse:=TSQLiteTableParse.Create;
  lIndexParse:=TSQLiteIndexParse.Create;
  try
    lParse.Parse(SchemaSQL('table',Table.TableName));
    lQuery:=OpenQuery('SELECT name, "unique", origin, partial FROM pragma_index_list(:t) ORDER BY seq',[Table.TableName]);
    try
      While not lQuery.EOF do
        begin
        C:=Length(lEntries);
        SetLength(lEntries,C+1);
        lEntries[C].Name:=lQuery.Fields[0].AsString;
        lEntries[C].Unique:=lQuery.Fields[1].AsInteger<>0;
        lEntries[C].Origin:=lQuery.Fields[2].AsString;
        lEntries[C].Partial:=lQuery.Fields[3].AsInteger<>0;
        lQuery.Next;
        end;
    finally
      lQuery.Free;
    end;
    J:=-1;
    For I:=0 to Length(lEntries)-1 do
      if lEntries[I].Origin='pk' then
        J:=I;
    if J>=0 then
      begin
      lFields:='';
      lQuery:=OpenQuery('SELECT name FROM pragma_index_xinfo(:i) WHERE key = 1 ORDER BY seqno',[lEntries[J].Name]);
      try
        While not lQuery.EOF do
          begin
          AddName(lFields,lQuery.Fields[0].AsString);
          lQuery.Next;
          end;
      finally
        lQuery.Free;
      end;
      lName:=lParse.PrimaryKeyName;
      if lName='' then
        lName:=lEntries[J].Name;
      AddPrimaryKey(lName,lFields);
      end
    else
      begin
      lFields:=PrimaryKeyFields(Table.TableName);
      I:=lParse.FindColumn(lFields);
      if (lFields<>'')
         and ((lParse.PrimaryKeyName<>'') or (I<0) or not lParse.Columns[I].AutoIncrement) then
        begin
        lName:=lParse.PrimaryKeyName;
        if lName='' then
          lName:=Table.TableName+'_PK';
        AddPrimaryKey(lName,lFields);
        end;
      end;
    For I:=0 to Length(lEntries)-1 do
      if lEntries[I].Origin='c' then
        begin
        lIndexParse.Parse(SchemaSQL('index',lEntries[I].Name));
        lIndex:=GetIndex(lEntries[I].Name);
        lFields:='';
        lDesc:='';
        lCaseIns:='';
        lHasExpr:=False;
        J:=0;
        lQuery:=OpenQuery('SELECT cid, name, "desc" FROM pragma_index_xinfo(:i) WHERE key = 1 ORDER BY seqno',
                          [lEntries[I].Name]);
        try
          While not lQuery.EOF do
            begin
            if lQuery.Fields[0].AsInteger=-2 then
              lHasExpr:=True
            else
              begin
              lName:=lQuery.Fields[1].AsString;
              AddName(lFields,lName);
              if lQuery.Fields[2].AsInteger<>0 then
                AddName(lDesc,lName);
              if (J<Length(lIndexParse.Columns)) and SameText(lIndexParse.Columns[J].Collation,'NOCASE') then
                AddName(lCaseIns,lName);
              end;
            Inc(J);
            lQuery.Next;
            end;
        finally
          lQuery.Free;
        end;
        if lHasExpr then
          begin
          lIndex.Expression:=lIndexParse.KeyText;
          lIndex.Options:=[ixExpression];
          end
        else
          begin
          lIndex.Fields:=lFields;
          lIndex.DescFields:=lDesc;
          lIndex.CaseInsFields:=lCaseIns;
          if lDesc<>'' then
            lIndex.Options:=lIndex.Options+[ixDescending];
          if lCaseIns<>'' then
            lIndex.Options:=lIndex.Options+[ixCaseInsensitive];
          end;
        if lEntries[I].Unique then
          lIndex.Options:=lIndex.Options+[ixUnique];
        if lEntries[I].Partial then
          lIndex.WhereClause:=lIndexParse.WhereClause;
        Inc(Result);
        end;
  finally
    lIndexParse.Free;
    lParse.Free;
  end;
end;


function TSQLDBSQLite3DDEngine.ImportForeignKeys(aTable : TDDTableDef) : Integer;

Type
  TKeyEntry = record
    ID : Integer;
    RefTable, FromFields, ToFields, OnUpdate, OnDelete : String;
    MissingTo : Boolean;
  end;

Var
  lParse : TSQLiteTableParse;
  lQuery : TSQLQuery;
  lEntries : Array of TKeyEntry;
  lUsed : Array of Boolean;
  lKey : TDDForeignKeyDef;
  I,J,C,lDecl : Integer;
  lName : String;

begin
  Result:=0;
  lEntries:=Nil;
  lUsed:=Nil;
  lParse:=TSQLiteTableParse.Create;
  try
    lParse.Parse(SchemaSQL('table',aTable.TableName));
    lQuery:=OpenQuery('SELECT id, "table", "from", "to", on_update, on_delete FROM pragma_foreign_key_list(:t) ORDER BY id, seq',
                      [aTable.TableName]);
    try
      C:=-1;
      While not lQuery.EOF do
        begin
        if (C<0) or (lEntries[C].ID<>lQuery.Fields[0].AsInteger) then
          begin
          C:=Length(lEntries);
          SetLength(lEntries,C+1);
          lEntries[C].ID:=lQuery.Fields[0].AsInteger;
          lEntries[C].RefTable:=lQuery.Fields[1].AsString;
          lEntries[C].FromFields:='';
          lEntries[C].ToFields:='';
          lEntries[C].MissingTo:=False;
          lEntries[C].OnUpdate:=lQuery.Fields[4].AsString;
          lEntries[C].OnDelete:=lQuery.Fields[5].AsString;
          end;
        AddName(lEntries[C].FromFields,lQuery.Fields[2].AsString);
        if lQuery.Fields[3].IsNull or (lQuery.Fields[3].AsString='') then
          lEntries[C].MissingTo:=True
        else
          AddName(lEntries[C].ToFields,lQuery.Fields[3].AsString);
        lQuery.Next;
        end;
    finally
      lQuery.Free;
    end;
    SetLength(lUsed,Length(lParse.ForeignKeys));
    For I:=0 to Length(lUsed)-1 do
      lUsed[I]:=False;
    For I:=Length(lEntries)-1 downto 0 do
      begin
      lDecl:=-1;
      For J:=0 to Length(lParse.ForeignKeys)-1 do
        if (lDecl<0) and not lUsed[J]
           and SameText(lParse.ForeignKeys[J].RefTable,lEntries[I].RefTable)
           and SameText(lParse.ForeignKeys[J].Fields,lEntries[I].FromFields) then
          lDecl:=J;
      if lDecl<0 then
        begin
        J:=Length(lEntries)-1-I;
        if (J<Length(lUsed)) and not lUsed[J] then
          lDecl:=J;
        end;
      lName:='';
      if lDecl>=0 then
        begin
        lUsed[lDecl]:=True;
        lName:=lParse.ForeignKeys[lDecl].Name;
        end;
      if lName='' then
        lName:=Format('fk_%s_%d',[aTable.TableName,Length(lEntries)-I]);
      lKey:=aTable.ForeignKeys.FindForeignKey(lName);
      if lKey=Nil then
        lKey:=aTable.ForeignKeys.AddForeignKey(lName);
      lKey.ReferencesTable:=lEntries[I].RefTable;
      lKey.KeyFields:=lEntries[I].FromFields;
      if lEntries[I].MissingTo then
        lKey.ReferencedFields:=PrimaryKeyFields(lEntries[I].RefTable)
      else
        lKey.ReferencedFields:=lEntries[I].ToFields;
      lKey.OnDelete:=ForeignKeyActionFromSQLite(lEntries[I].OnDelete);
      lKey.OnUpdate:=ForeignKeyActionFromSQLite(lEntries[I].OnUpdate);
      if lDecl>=0 then
        lKey.Deferrable:=lParse.ForeignKeys[lDecl].Deferrable
      else
        lKey.Deferrable:=dfNotDeferrable;
      lKey.MatchType:='';
      Inc(Result);
      end;
  finally
    lParse.Free;
  end;
end;


function TSQLDBSQLite3DDEngine.ImportCheckConstraints(aTable : TDDTableDef) : Integer;

Var
  lParse : TSQLiteTableParse;
  lCheck : TDDCheckConstraintDef;
  I,lUnnamed : Integer;
  lName : String;

begin
  Result:=0;
  lUnnamed:=0;
  lParse:=TSQLiteTableParse.Create;
  try
    lParse.Parse(SchemaSQL('table',aTable.TableName));
    For I:=0 to Length(lParse.Checks)-1 do
      begin
      lName:=lParse.Checks[I].Name;
      if lName='' then
        begin
        Inc(lUnnamed);
        lName:=Format('ck_%s_%d',[aTable.TableName,lUnnamed]);
        end;
      lCheck:=aTable.CheckConstraints.FindCheckConstraint(lName);
      if lCheck=Nil then
        lCheck:=aTable.CheckConstraints.AddCheckConstraint(lName);
      lCheck.Expression:=lParse.Checks[I].Expression;
      Inc(Result);
      end;
  finally
    lParse.Free;
  end;
end;


function TSQLDBSQLite3DDEngine.ImportUniqueConstraints(aTable : TDDTableDef) : Integer;

Var
  lParse : TSQLiteTableParse;
  lUnique : TDDUniqueConstraintDef;
  I,lUnnamed : Integer;
  lName : String;

begin
  Result:=0;
  lUnnamed:=0;
  lParse:=TSQLiteTableParse.Create;
  try
    lParse.Parse(SchemaSQL('table',aTable.TableName));
    For I:=0 to Length(lParse.Uniques)-1 do
      begin
      lName:=lParse.Uniques[I].Name;
      if lName='' then
        begin
        Inc(lUnnamed);
        lName:=Format('uq_%s_%d',[aTable.TableName,lUnnamed]);
        end;
      lUnique:=aTable.UniqueConstraints.FindUniqueConstraint(lName);
      if lUnique=Nil then
        lUnique:=aTable.UniqueConstraints.AddUniqueConstraint(lName);
      lUnique.Fields:=lParse.Uniques[I].Fields;
      Inc(Result);
      end;
  finally
    lParse.Free;
  end;
end;


function TSQLDBSQLite3DDEngine.GetViewList(aList : TStrings) : Integer;

begin
  Result:=GetNameList('view',aList);
end;


function TSQLDBSQLite3DDEngine.ImportViews(aViews : TDDViewDefs; aList : TStrings; aUpdateExisting : Boolean) : Integer;

Var
  lView : TDDViewDef;
  lField : TDDFieldDef;
  lQuery : TSQLQuery;
  I,lSize,lPrecision : Integer;

begin
  Result:=0;
  SetSourceInfo(aViews.DataDictionary);
  For I:=0 to aList.Count-1 do
    begin
    lView:=aViews.FindView(aList[I]);
    if lView=Nil then
      lView:=aViews.AddView(aList[I])
    else if not aUpdateExisting then
      Continue;
    ParseViewSQL(SchemaSQL('view',aList[I]),lView);
    lView.SourceDialect:=SQLDialect;
    lView.Fields.Clear;
    lQuery:=OpenQuery('SELECT name, type FROM pragma_table_xinfo(:t) ORDER BY cid',[aList[I]]);
    try
      While not lQuery.EOF do
        begin
        lField:=lView.Fields.AddField(lQuery.Fields[0].AsString);
        lField.DBTypeName:=lQuery.Fields[1].AsString;
        lField.FieldType:=SQLiteTypeToFieldType(lField.DBTypeName,lSize,lPrecision);
        lField.Size:=lSize;
        lField.Precision:=lPrecision;
        lQuery.Next;
        end;
    finally
      lQuery.Free;
    end;
    Inc(Result);
    end;
end;


function TSQLDBSQLite3DDEngine.GetTriggerList(aList : TStrings) : Integer;

begin
  Result:=GetNameList('trigger',aList);
end;


function TSQLDBSQLite3DDEngine.ImportTriggers(aTriggers : TDDTriggerDefs; aList : TStrings; aUpdateExisting : Boolean) : Integer;

Var
  lTrigger : TDDTriggerDef;
  lQuery : TSQLQuery;
  I : Integer;
  lSQL,lTable : String;

begin
  Result:=0;
  SetSourceInfo(aTriggers.DataDictionary);
  For I:=0 to aList.Count-1 do
    begin
    lQuery:=OpenQuery('SELECT sql, tbl_name FROM sqlite_master WHERE type = ''trigger'' AND name = :n',[aList[I]]);
    try
      lSQL:=lQuery.Fields[0].AsString;
      lTable:=lQuery.Fields[1].AsString;
    finally
      lQuery.Free;
    end;
    if lSQL='' then
      Continue;
    lTrigger:=aTriggers.FindTrigger(aList[I],lTable);
    if lTrigger=Nil then
      lTrigger:=aTriggers.AddTrigger(aList[I],lTable)
    else if not aUpdateExisting then
      Continue;
    ParseTriggerSQL(lSQL,lTrigger);
    lTrigger.SourceDialect:=SQLDialect;
    Inc(Result);
    end;
end;


{ TFPDDSQLiteSQLEngine }

constructor TFPDDSQLiteSQLEngine.Create;

begin
  inherited Create;
  Options:=Options+[eoSkipForeignkeys];
end;


class function TFPDDSQLiteSQLEngine.DialectName : String;

begin
  Result:=SQLiteDialectName;
end;


procedure TFPDDSQLiteSQLEngine.FillReservedWords(AList : TStrings);

Const
  SQLiteKeywords : Array[0..146] of String = (
    'ABORT','ACTION','ADD','AFTER','ALL','ALTER','ALWAYS','ANALYZE','AND','AS',
    'ASC','ATTACH','AUTOINCREMENT','BEFORE','BEGIN','BETWEEN','BY','CASCADE','CASE','CAST',
    'CHECK','COLLATE','COLUMN','COMMIT','CONFLICT','CONSTRAINT','CREATE','CROSS','CURRENT','CURRENT_DATE',
    'CURRENT_TIME','CURRENT_TIMESTAMP','DATABASE','DEFAULT','DEFERRABLE','DEFERRED','DELETE','DESC','DETACH','DISTINCT',
    'DO','DROP','EACH','ELSE','END','ESCAPE','EXCEPT','EXCLUDE','EXCLUSIVE','EXISTS',
    'EXPLAIN','FAIL','FILTER','FIRST','FOLLOWING','FOR','FOREIGN','FROM','FULL','GENERATED',
    'GLOB','GROUP','GROUPS','HAVING','IF','IGNORE','IMMEDIATE','IN','INDEX','INDEXED',
    'INITIALLY','INNER','INSERT','INSTEAD','INTERSECT','INTO','IS','ISNULL','JOIN','KEY',
    'LAST','LEFT','LIKE','LIMIT','MATCH','MATERIALIZED','NATURAL','NO','NOT','NOTHING',
    'NOTNULL','NULL','NULLS','OF','OFFSET','ON','OR','ORDER','OTHERS','OUTER',
    'OVER','PARTITION','PLAN','PRAGMA','PRECEDING','PRIMARY','QUERY','RAISE','RANGE','RECURSIVE',
    'REFERENCES','REGEXP','REINDEX','RELEASE','RENAME','REPLACE','RESTRICT','RETURNING','RIGHT','ROLLBACK',
    'ROW','ROWS','SAVEPOINT','SELECT','SET','TABLE','TEMP','TEMPORARY','THEN','TIES',
    'TO','TRANSACTION','TRIGGER','UNBOUNDED','UNION','UNIQUE','UPDATE','USING','VACUUM','VALUES',
    'VIEW','VIRTUAL','WHEN','WHERE','WINDOW','WITH','WITHOUT');

Var
  S : String;

begin
  For S in SQLiteKeywords do
    AList.Add(S);
end;


function TFPDDSQLiteSQLEngine.GetCanAlterFieldType : Boolean;

begin
  Result:=False;
end;


function TFPDDSQLiteSQLEngine.GetCanAlterNullability : Boolean;

begin
  Result:=False;
end;


function TFPDDSQLiteSQLEngine.GetSupportsTransactionalDDL : Boolean;

begin
  Result:=True;
end;


function TFPDDSQLiteSQLEngine.GetSupportsSchemas : Boolean;

begin
  Result:=False;
end;


function TFPDDSQLiteSQLEngine.GetSupportsDomains : Boolean;

begin
  Result:=False;
end;


function TFPDDSQLiteSQLEngine.GetSupportsEnumTypes : Boolean;

begin
  Result:=False;
end;


function TFPDDSQLiteSQLEngine.GetSupportsComments: Boolean;

begin
  Result:=False;
end;


function TFPDDSQLiteSQLEngine.GetSupportsExpressionIndexes: Boolean;

begin
  Result:=True;
end;


function TFPDDSQLiteSQLEngine.GetSupportsIfNotExists: Boolean;

begin
  Result:=True;
end;


function TFPDDSQLiteSQLEngine.FieldTypeString(ft : TFieldType; ASize, APrecision : Integer) : String;

  // aName with the size in parentheses when it is set.
  function Sized(const aName : String) : String;

  begin
    if ASize>0 then
      Result:=Format('%s(%d)',[aName,ASize])
    else
      Result:=aName;
  end;

begin
  case ft of
    ftString,ftWideString :
      begin
      if ASize<=0 then
        Result:='TEXT'
      else if ft=ftString then
        Result:=Sized('VARCHAR')
      else
        Result:=Sized('NVARCHAR');
      end;
    ftFixedChar : Result:=Sized('CHAR');
    ftFixedWideChar : Result:=Sized('NCHAR');
    ftSmallint,ftShortint,ftByte : Result:='SMALLINT';
    ftInteger,ftAutoInc : Result:='INTEGER';
    ftWord : Result:='WORD';
    ftLongWord,ftLargeint : Result:='BIGINT';
    ftBoolean : Result:='BOOLEAN';
    ftFloat,ftExtended : Result:='DOUBLE PRECISION';
    ftSingle : Result:='REAL';
    ftCurrency : Result:='CURRENCY';
    ftBCD,ftFMTBcd :
      begin
      if APrecision>0 then
        Result:=Format('NUMERIC(%d,%d)',[APrecision,ASize])
      else
        Result:='NUMERIC';
      end;
    ftDate : Result:='DATE';
    ftTime : Result:='TIME';
    ftDateTime,ftTimeStamp : Result:='TIMESTAMP';
    ftBytes : Result:=Sized('BINARY');
    ftVarBytes : Result:=Sized('VARBINARY');
    ftBlob,ftGraphic,ftTypedBinary,ftOraBlob,ftParadoxOle,ftDBaseOle : Result:='BLOB';
    ftMemo,ftFmtMemo,ftOraClob : Result:='TEXT';
    ftWideMemo : Result:='NCLOB';
    ftGuid : Result:='VARCHAR(38)';
  else
    Result:=inherited FieldTypeString(ft,ASize,APrecision);
  end;
end;


function TFPDDSQLiteSQLEngine.FieldDomain(aField : TDDFieldDef) : TDDDomainDef;

Var
  lDD : TFPDataDictionary;

begin
  Result:=Nil;
  if aField.DomainName='' then
    Exit;
  lDD:=aField.DataDictionary;
  if Assigned(lDD) then
    Result:=lDD.Domains.FindDomain(aField.DomainName)
  else
    Result:=aField.Domain;
end;


function TFPDDSQLiteSQLEngine.FieldDataType(aField : TDDFieldDef) : String;

Var
  lUserType : TDDUserTypeDef;
  lDomain : TDDDomainDef;
  I,lLen : Integer;

begin
  if aField.IdentityKind<>ikNone then
    Exit('INTEGER');
  lUserType:=FieldUserType(aField);
  lDomain:=FieldDomain(aField);
  if Assigned(lUserType) then
    case lUserType.Kind of
      utEnum :
        begin
        lLen:=1;
        For I:=0 to lUserType.Values.Count-1 do
          if Length(lUserType.Values[I])>lLen then
            lLen:=Length(lUserType.Values[I]);
        Result:=Format('VARCHAR(%d)',[lLen]);
        end;
      utAlias :
        Result:=FieldTypeString(lUserType.FieldType,lUserType.Size,lUserType.Precision);
    else
      Result:='TEXT';
    end
  else if (aField.DBTypeName<>'') and UseNativeTypes(aField.DataDictionary) then
    Result:=aField.DBTypeName
  else if Assigned(lDomain) then
    Result:=FieldTypeString(lDomain.FieldType,lDomain.Size,lDomain.Precision)
  else
    Result:=FieldTypeString(aField.FieldType,aField.Size,aField.Precision);
end;


function TFPDDSQLiteSQLEngine.DefaultSQL(const aDefault : String) : String;

Var
  lParser : TSQLiteParser;
  lSimple : Boolean;

begin
  Result:=Trim(aDefault);
  lParser:=TSQLiteParser.Create(Result);
  try
    Case lParser.Count of
      0,1 : lSimple:=True;
      2 : lSimple:=(lParser.IsSymbol('-') or lParser.IsSymbol('+')) and (lParser.Token(1).Kind=stkNumber);
    else
      lSimple:=False;
    end;
    if not lSimple then
      lSimple:=lParser.IsSymbol('(') and (lParser.SkipGroup=lParser.Count-1);
  finally
    lParser.Free;
  end;
  if not lSimple then
    Result:='('+Result+')';
end;


function TFPDDSQLiteSQLEngine.ColumnSQL(aField : TDDFieldDef; aPrimaryKey : Boolean; const aPKName : String) : String;

Var
  lDomain : TDDDomainDef;
  lUserType : TDDUserTypeDef;
  lDefault,lCollation,lValues : String;
  I : Integer;

begin
  lDomain:=FieldDomain(aField);
  lUserType:=FieldUserType(aField);
  Result:=IdentifierString(aField.FieldName)+' '+FieldDataType(aField);
  if aPrimaryKey then
    begin
    if aPKName<>'' then
      Result:=Result+' CONSTRAINT '+IdentifierString(aPKName);
    Result:=Result+' PRIMARY KEY AUTOINCREMENT';
    end
  else if aField.Required or (Assigned(lDomain) and lDomain.Required) then
    Result:=Result+' NOT NULL';
  lDefault:=aField.DBDefault;
  if (lDefault='') and Assigned(lDomain) then
    lDefault:=lDomain.DefaultExpression;
  if (lDefault<>'') and (aField.ComputedExpression='') then
    Result:=Result+' DEFAULT '+DefaultSQL(lDefault);
  lCollation:=aField.Collation;
  if (lCollation='') and Assigned(lDomain) then
    lCollation:=lDomain.Collation;
  if lCollation<>'' then
    Result:=Result+' COLLATE '+IdentifierString(lCollation);
  if aField.ComputedExpression<>'' then
    begin
    Result:=Result+' GENERATED ALWAYS AS '+WrapParentheses(aField.ComputedExpression);
    if aField.ComputedStored then
      Result:=Result+' STORED'
    else
      Result:=Result+' VIRTUAL';
    end;
  if Trim(aField.Constraint)<>'' then
    Result:=Result+' CHECK '+WrapParentheses(aField.Constraint);
  if Assigned(lDomain) and (lDomain.CheckConstraint<>'') then
    Result:=Result+' CHECK '+WrapParentheses(ReplaceIdentifier(lDomain.CheckConstraint,'VALUE',IdentifierString(aField.FieldName)));
  if Assigned(lUserType) and (lUserType.Kind=utEnum) and (lUserType.Values.Count>0) then
    begin
    lValues:='';
    For I:=0 to lUserType.Values.Count-1 do
      begin
      if lValues<>'' then
        lValues:=lValues+', ';
      lValues:=lValues+QuoteString(lUserType.Values[I]);
      end;
    Result:=Result+' CHECK ('+IdentifierString(aField.FieldName)+' IN ('+lValues+'))';
    end;
end;


function TFPDDSQLiteSQLEngine.FieldDeclarationString(FD : TDDFieldDef) : String;

begin
  Result:=ColumnSQL(FD,False,'');
end;


function TFPDDSQLiteSQLEngine.ForeignKeyClauseSQL(aKey : TDDForeignKeyDef) : String;

Var
  S : String;

begin
  Result:='';
  if aKey.KeyName<>'' then
    Result:='CONSTRAINT '+IdentifierString(aKey.KeyName)+' ';
  Result:=Result+'FOREIGN KEY ('+NameListString(aKey.KeyFields)+') REFERENCES '+TableReference(aKey.ReferencesTable,Nil);
  if aKey.ReferencedFields<>'' then
    Result:=Result+' ('+NameListString(aKey.ReferencedFields)+')';
  S:=ForeignKeyActionSQL(aKey.OnDelete);
  if S<>'' then
    Result:=Result+' ON DELETE '+S;
  S:=ForeignKeyActionSQL(aKey.OnUpdate);
  if S<>'' then
    Result:=Result+' ON UPDATE '+S;
  case aKey.Deferrable of
    dfInitiallyImmediate : Result:=Result+' DEFERRABLE INITIALLY IMMEDIATE';
    dfInitiallyDeferred : Result:=Result+' DEFERRABLE INITIALLY DEFERRED';
  else
    ;
  end;
end;


function TFPDDSQLiteSQLEngine.BuildCreateTable(aTable : TDDTableDef; const aTableName : String;
  aFields, aKeyFields : TFPDDFieldList) : String;

Var
  lLines : TStringList;
  lPKIndex : TDDIndexDef;
  lIdentity,lField : TDDFieldDef;
  lUnique : TDDUniqueConstraintDef;
  lCheck : TDDCheckConstraintDef;
  lPKName,lKeys,S : String;
  lInlinePK : Boolean;
  I : Integer;

begin
  lPKIndex:=aTable.PrimaryIndexDef;
  lPKName:='';
  if Assigned(lPKIndex) then
    lPKName:=lPKIndex.ConstraintName;
  lIdentity:=Nil;
  For I:=0 to aFields.Count-1 do
    if (lIdentity=Nil) and (aFields[I].IdentityKind<>ikNone) then
      lIdentity:=aFields[I];
  lInlinePK:=Assigned(lIdentity)
             and ((aKeyFields=Nil) or (aKeyFields.Count=0)
                  or ((aKeyFields.Count=1) and SameText(aKeyFields[0].FieldName,lIdentity.FieldName)));
  lLines:=TStringList.Create;
  try
    For I:=0 to aFields.Count-1 do
      begin
      lField:=aFields[I];
      lLines.Add(ColumnSQL(lField,lInlinePK and (lField=lIdentity),lPKName));
      end;
    if (not lInlinePK) and Assigned(aKeyFields) and (aKeyFields.Count>0) then
      begin
      lKeys:='';
      For I:=0 to aKeyFields.Count-1 do
        begin
        if lKeys<>'' then
          lKeys:=lKeys+', ';
        lKeys:=lKeys+IdentifierString(aKeyFields[I].FieldName);
        end;
      S:='';
      if lPKName<>'' then
        S:='CONSTRAINT '+IdentifierString(lPKName)+' ';
      lLines.Add(S+'PRIMARY KEY ('+lKeys+')');
      end;
    For I:=0 to aTable.UniqueConstraints.Count-1 do
      begin
      lUnique:=aTable.UniqueConstraints[I];
      S:='';
      if lUnique.ConstraintName<>'' then
        S:='CONSTRAINT '+IdentifierString(lUnique.ConstraintName)+' ';
      lLines.Add(S+'UNIQUE ('+NameListString(lUnique.Fields)+')');
      end;
    For I:=0 to aTable.CheckConstraints.Count-1 do
      begin
      lCheck:=aTable.CheckConstraints[I];
      S:='';
      if lCheck.ConstraintName<>'' then
        S:='CONSTRAINT '+IdentifierString(lCheck.ConstraintName)+' ';
      lLines.Add(S+'CHECK '+WrapParentheses(lCheck.Expression));
      end;
    For I:=0 to aTable.ForeignKeys.Count-1 do
      lLines.Add(ForeignKeyClauseSQL(aTable.ForeignKeys[I]));
    if aTable.Temporary<>tmpNone then
      Result:='CREATE TEMPORARY TABLE '
    else
      Result:='CREATE TABLE ';
    Result:=Result+IdentifierString(aTableName)+' (';
    For I:=0 to lLines.Count-1 do
      begin
      Result:=Result+LineEnding+StringOfChar(' ',Indent)+lLines[I];
      if I<lLines.Count-1 then
        Result:=Result+',';
      end;
    Result:=Result+LineEnding+')';
  finally
    lLines.Free;
  end;
end;


function TFPDDSQLiteSQLEngine.NativeTypeToFieldType(const ADBTypeName : String; out ASize, APrecision : Integer) : TFieldType;

begin
  Result:=SQLiteTypeToFieldType(ADBTypeName,ASize,APrecision);
end;


function TFPDDSQLiteSQLEngine.CreateCreateSQL(Fields, KeyFields : TFPDDFieldList) : String;

begin
  CheckTableDef;
  Result:=BuildCreateTable(TableDef,TableDef.TableName,Fields,KeyFields);
  FixUpStatement(Result);
end;


function TFPDDSQLiteSQLEngine.CreateIndexSQL(Index : TDDIndexDef) : String;

Var
  lNames : TStringList;
  lCols,S : String;
  I : Integer;

begin
  Result:='';
  if (ixPrimary in Index.Options) or (Index.ConstraintName<>'') then
    Exit;
  if Index.Expression<>'' then
    lCols:=Index.Expression
  else
    begin
    lCols:='';
    lNames:=TStringList.Create;
    try
      lNames.StrictDelimiter:=True;
      lNames.Delimiter:=';';
      lNames.DelimitedText:=Index.Fields;
      For I:=0 to lNames.Count-1 do
        begin
        S:=Trim(lNames[I]);
        if S='' then
          Continue;
        if lCols<>'' then
          lCols:=lCols+', ';
        lCols:=lCols+IdentifierString(S);
        if InNameList(S,Index.CaseInsFields) or ((Index.CaseInsFields='') and (ixCaseInsensitive in Index.Options)) then
          lCols:=lCols+' COLLATE NOCASE';
        if InNameList(S,Index.DescFields) or ((Index.DescFields='') and (ixDescending in Index.Options)) then
          lCols:=lCols+' DESC';
        end;
    finally
      lNames.Free;
    end;
    end;
  Result:='CREATE ';
  if ixUnique in Index.Options then
    Result:=Result+'UNIQUE ';
  Result:=Result+'INDEX '+IdentifierString(Index.IndexName)+' ON '+ObjectTableReference(Index)+' ('+lCols+')';
  if Index.WhereClause<>'' then
    Result:=Result+' WHERE '+Index.WhereClause;
end;


function TFPDDSQLiteSQLEngine.CreateForeignKeySQL(ForeignKey : TDDForeignKeyDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.CreateSequenceSQL(Sequence : TDDSequenceDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.CreateDomainSQL(Domain : TDDDomainDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.CreateCheckConstraintSQL(ACheck : TDDCheckConstraintDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.CreateUniqueConstraintSQL(AUnique : TDDUniqueConstraintDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.CreateViewSQL(AView : TDDViewDef) : String;

begin
  Result:='CREATE VIEW '+IdentifierString(AView.ViewName);
  if AView.ColumnNames<>'' then
    Result:=Result+' ('+NameListString(AView.ColumnNames)+')';
  Result:=Result+' AS'+LineEnding+AView.Source;
end;


function TFPDDSQLiteSQLEngine.CreateTriggerSQL(ATrigger : TDDTriggerDef) : String;

Const
  TimingNames : Array[TDDTriggerTiming] of String = ('BEFORE','AFTER','INSTEAD OF');

Var
  lEvent,lDialect : String;
  lDD : TFPDataDictionary;

begin
  lDialect:=ATrigger.SourceDialect;
  if (lDialect='') and (ATrigger.Collection is TDDObjectDefs) then
    begin
    lDD:=TDDObjectDefs(ATrigger.Collection).DataDictionary;
    if Assigned(lDD) then
      lDialect:=lDD.SourceDialect;
    end;
  if ATrigger.Events=[teInsert] then
    lEvent:='INSERT'
  else if ATrigger.Events=[teDelete] then
    lEvent:='DELETE'
  else if ATrigger.Events=[teUpdate] then
    begin
    lEvent:='UPDATE';
    if ATrigger.UpdateFields<>'' then
      lEvent:=lEvent+' OF '+NameListString(ATrigger.UpdateFields);
    end
  else if (lDialect<>'') and not SameText(lDialect,DialectName) then
    begin
    lEvent:='';
    if teInsert in ATrigger.Events then
      lEvent:='INSERT';
    if teUpdate in ATrigger.Events then
      lEvent:=lEvent+' OR UPDATE';
    if teDelete in ATrigger.Events then
      lEvent:=lEvent+' OR DELETE';
    if Copy(lEvent,1,4)=' OR ' then
      Delete(lEvent,1,4);
    end
  else
    Raise EDataDict.CreateFmt(SErrSQLiteTriggerEvents,[ATrigger.TriggerName]);
  Result:='CREATE TRIGGER '+IdentifierString(ATrigger.TriggerName)+' '+TimingNames[ATrigger.Timing]+' '+lEvent
          +' ON '+IdentifierString(ATrigger.TableName)+' FOR EACH ROW';
  if ATrigger.WhenClause<>'' then
    Result:=Result+' WHEN '+ATrigger.WhenClause;
  Result:=Result+LineEnding+ATrigger.Body;
end;


function TFPDDSQLiteSQLEngine.CreateProcedureSQL(AProc : TDDProcedureDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.CreateSchemaSQL(ASchema : TDDSchemaDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.CreateRoleSQL(ARole : TDDRoleDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.CreateUserTypeSQL(AUserType : TDDUserTypeDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.CreateCommentSQL(AObjectType : TObjectType; const AObjectName, AComment : String) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.CreateGrantSQL(AGrant : TDDGrantDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.RevokeGrantSQL(AGrant : TDDGrantDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.DropViewSQL(AView : TDDViewDef) : String;

begin
  Result:='DROP VIEW '+IdentifierString(AView.ViewName);
end;


function TFPDDSQLiteSQLEngine.DropForeignKeySQL(AForeignKey : TDDForeignKeyDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.DropConstraintSQL(const ATableName, AConstraintName : String) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.DropProcedureSQL(AProc : TDDProcedureDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.DropSequenceSQL(ASequence : TDDSequenceDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.DropDomainSQL(ADomain : TDDDomainDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.DropSchemaSQL(ASchema : TDDSchemaDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.DropRoleSQL(ARole : TDDRoleDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.DropUserTypeSQL(AUserType : TDDUserTypeDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.AddFieldSQL(AField : TDDFieldDef) : String;

begin
  Result:='ALTER TABLE '+IdentifierString(ObjectTableName(AField))+' ADD COLUMN '+FieldDeclarationString(AField);
end;


function TFPDDSQLiteSQLEngine.DropFieldSQL(AField : TDDFieldDef) : String;

begin
  if TargetVersionAtLeast(3,35) then
    Result:='ALTER TABLE '+IdentifierString(ObjectTableName(AField))+' DROP COLUMN '+IdentifierString(AField.FieldName)
  else
    Result:='';
end;


function TFPDDSQLiteSQLEngine.AlterFieldTypeSQL(AField : TDDFieldDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.AlterFieldNullSQL(AField : TDDFieldDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.AlterFieldDefaultSQL(AField : TDDFieldDef) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.RenameFieldSQL(AField : TDDFieldDef; const ANewName : String) : String;

begin
  if TargetVersionAtLeast(3,25) then
    Result:='ALTER TABLE '+IdentifierString(ObjectTableName(AField))+' RENAME COLUMN '+IdentifierString(AField.FieldName)
            +' TO '+IdentifierString(ANewName)
  else
    Result:='';
end;


function TFPDDSQLiteSQLEngine.SetSequenceValueSQL(ASequence : TDDSequenceDef; AValue : Int64) : String;

begin
  Result:='';
end;


function TFPDDSQLiteSQLEngine.CanAddFieldInPlace(aField : TDDFieldDef) : Boolean;

Var
  lTable : TDDTableDef;
  lDefault : String;
  I : Integer;

begin
  Result:=(aField.IdentityKind=ikNone) and not ((aField.ComputedExpression<>'') and aField.ComputedStored);
  lTable:=Nil;
  if aField.Collection is TDDFieldDefs then
    lTable:=TDDFieldDefs(aField.Collection).TableDef;
  if Result and Assigned(lTable) then
    begin
    if Assigned(lTable.PrimaryIndexDef) and InNameList(aField.FieldName,lTable.PrimaryIndexDef.Fields) then
      Result:=False;
    For I:=0 to lTable.UniqueConstraints.Count-1 do
      if InNameList(aField.FieldName,lTable.UniqueConstraints[I].Fields) then
        Result:=False;
    end;
  if not Result then
    Exit;
  lDefault:=Trim(aField.DBDefault);
  if aField.Required and ((lDefault='') or SameText(lDefault,'NULL')) then
    Exit(False);
  if lDefault<>'' then
    case UpperCase(lDefault) of
      'CURRENT_TIME','CURRENT_DATE','CURRENT_TIMESTAMP' : Result:=False;
    else
      Result:=Copy(DefaultSQL(lDefault),1,1)<>'(';
    end;
end;


function TFPDDSQLiteSQLEngine.RebuildTable(aCurrent, aDesired: TDDTableDef; aSQL: TStrings): Boolean;

Var
  lCount : Integer;

begin
  lCount:=aSQL.Count;
  RebuildTableSQL(aCurrent,aDesired,aSQL);
  Result:=aSQL.Count>lCount;
end;


procedure TFPDDSQLiteSQLEngine.RebuildTableSQL(aOldTable, aNewTable : TDDTableDef; aSQL : TStrings; aFieldMap : TStrings);

Var
  lFields,lKeys : TFPDDFieldList;
  lPKIndex : TDDIndexDef;
  lNewField,lOldField : TDDFieldDef;
  lTriggers : TFPDDTriggerList;
  lTemp,lInto,lFrom,lOldName : String;
  I : Integer;

  // Add a statement with the terminator Options ask for.
  procedure AddStatement(aStatement : String);

  begin
    if aStatement='' then
      Exit;
    FixUpStatement(aStatement);
    aSQL.Add(aStatement);
  end;

begin
  lTemp:=aNewTable.TableName+RebuildSuffix;
  AddStatement('PRAGMA legacy_alter_table = ON');
  lFields:=TFPDDFieldList.CreateFromTableDef(aNewTable);
  lKeys:=TFPDDFieldList.Create(False);
  try
    lFields.OwnsObjects:=False;
    lKeys.OwnsObjects:=False;
    lPKIndex:=aNewTable.PrimaryIndexDef;
    if Assigned(lPKIndex) then
      aNewTable.Fields.FillFieldList(lPKIndex.Fields,lKeys);
    AddStatement(BuildCreateTable(aNewTable,lTemp,lFields,lKeys));
  finally
    lKeys.Free;
    lFields.Free;
  end;
  lInto:='';
  lFrom:='';
  For I:=0 to aNewTable.Fields.Count-1 do
    begin
    lNewField:=aNewTable.Fields[I];
    if lNewField.ComputedExpression<>'' then
      Continue;
    lOldName:=lNewField.FieldName;
    if Assigned(aFieldMap) and (aFieldMap.IndexOfName(lOldName)>=0) then
      lOldName:=aFieldMap.Values[lOldName];
    lOldField:=aOldTable.Fields.FindField(lOldName);
    if (lOldField=Nil) or (lOldField.ComputedExpression<>'') then
      Continue;
    if lInto<>'' then
      begin
      lInto:=lInto+', ';
      lFrom:=lFrom+', ';
      end;
    lInto:=lInto+IdentifierString(lNewField.FieldName);
    lFrom:=lFrom+IdentifierString(lOldField.FieldName);
    end;
  if lInto<>'' then
    AddStatement('INSERT INTO '+IdentifierString(lTemp)+' ('+lInto+') SELECT '+lFrom
                 +' FROM '+IdentifierString(aOldTable.TableName));
  AddStatement('DROP TABLE '+IdentifierString(aOldTable.TableName));
  AddStatement('ALTER TABLE '+IdentifierString(lTemp)+' RENAME TO '+IdentifierString(aNewTable.TableName));
  For I:=0 to aNewTable.Indexes.Count-1 do
    AddStatement(CreateIndexSQL(aNewTable.Indexes[I]));
  lTriggers:=aNewTable.Triggers;
  For I:=0 to lTriggers.Count-1 do
    AddStatement(CreateTriggerSQL(lTriggers[I]));
  AddStatement('PRAGMA legacy_alter_table = OFF');
end;


initialization
  RegisterSQLDialect(SQLiteDialectName,TFPDDSQLiteSQLEngine);

finalization
  UnRegisterSQLDialect(SQLiteDialectName);
end.
