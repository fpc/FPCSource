{
    MySQL and MariaDB data dictionary: information_schema import and SQL dialect.
    Copyright (c) 2026 by Michael Van Canneyt, member of the Free Pascal development team.
    See the file COPYING.FPC, included in this distribution, for details about the copyright.
 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpddmysqlbase;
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

  { TFPDDMySQLSQLEngine }

  // SQL generation for MySQL 8.0 and later; TargetVersion selects older syntax.
  TFPDDMySQLSQLEngine = Class(TFPDDSQLEngine)
  Private
    function ItemTableDef(aItem : TCollectionItem) : TDDTableDef;
    function FieldDomain(aField : TDDFieldDef) : TDDDomainDef;
    function UseNameAttributes(aDictionary : TFPDataDictionary) : Boolean;
    function FieldDataTypeString(aField : TDDFieldDef) : String;
    function EnumTypeString(aUserType : TDDUserTypeDef) : String;
    function IndexKeyPart(const aPart : String) : String;
    function TableSchemaName(const aTableName : String; aDictionary : TFPDataDictionary) : String;
    function PrivilegesString(aGrant : TDDGrantDef) : String;
    function GrantObjectString(aGrant : TDDGrantDef) : String;
    function GranteeString(const aGrantee : String) : String;
  Protected
    // True: tables and fields can have comments
    Function GetSupportsComments : Boolean; override;
    // True if indexes can be created on an expression
    Function GetSupportsExpressionIndexes : Boolean; override;
    Function GetSupportsIfNotExists : Boolean; override;
    Procedure FillReservedWords(aList : TStrings); override;
    Function GetSupportsDomains : Boolean; override;
    Function GetSupportsEnumTypes : Boolean; override;
    Function GetNeedsSetTerm : Boolean; override;
    Function GetMaxIdentifierLength : Integer; override;
    Function QuoteString(const aText : String) : String; override;
    Function FieldDefaultString(FD : TDDFieldDef) : String; override;
    Function FieldDeclarationString(FD : TDDFieldDef) : String; override;
  Public
    // Declaration of portable type ft in the dialect
    Function FieldTypeString(ft : TFieldType; aSize,aPrecision : Integer) : String; override;
    // Use backticks for quoted identifiers
    Constructor Create; override;
    // Registered dialect name: MySQL
    Class Function DialectName : String; override;
    // True for names with characters other than letters, digits, _ and $, and for reserved words
    Function NeedsQuoting(const aIdentifier : String) : Boolean; override;
    // Map a MySQL column type as in information_schema.COLUMNS.COLUMN_TYPE to a portable type
    Function NativeTypeToFieldType(const aDBTypeName : String; out aSize, aPrecision : Integer) : TFieldType; override;
    // Default as MySQL accepts it after DEFAULT: literals as is, other expressions in parentheses, ON UPDATE kept
    Function DefaultSQL(const aDefault : String) : String;
    // CREATE TABLE with the primary key and the AUTO_INCREMENT and COMMENT table options
    Function CreateCreateSQL(Fields,KeyFields : TFPDDFieldList) : String; override; overload;
    // CREATE [UNIQUE|FULLTEXT|SPATIAL] INDEX with prefix and expression key parts; empty for the primary key
    Function CreateIndexSQL(Index : TDDIndexDef) : String; override;
    // ALTER TABLE ... ADD CONSTRAINT ... FOREIGN KEY with the referential actions
    Function CreateForeignKeySQL(ForeignKey : TDDForeignKeyDef) : String; override;
    // Empty: MySQL has no sequences
    Function CreateSequenceSQL(Sequence : TDDSequenceDef) : String; override;
    // Empty: MySQL has no domains, fields use the domain's type, default and check
    Function CreateDomainSQL(Domain : TDDDomainDef) : String; override;
    // CREATE OR REPLACE VIEW; a materialized view becomes a plain view
    Function CreateViewSQL(aView : TDDViewDef) : String; override;
    // CREATE TRIGGER for the first event, in the schema of its table, with FOLLOWS for its position
    Function CreateTriggerSQL(aTrigger : TDDTriggerDef) : String; override;
    // CREATE PROCEDURE or CREATE FUNCTION with its characteristics and the stored body
    Function CreateProcedureSQL(aProc : TDDProcedureDef) : String; override;
    // Empty: enum types are declared on the fields that use them
    Function CreateUserTypeSQL(aUserType : TDDUserTypeDef) : String; override;
    // ALTER TABLE ... COMMENT for tables; empty for other objects, whose comments are part of their definition
    Function CreateCommentSQL(aObjectType : TObjectType; const aObjectName, aComment : String) : String; override;
    // GRANT on a table, view, routine or database, or GRANT role
    Function CreateGrantSQL(aGrant : TDDGrantDef) : String; override;
    // REVOKE
    Function RevokeGrantSQL(aGrant : TDDGrantDef) : String; override;
    // DROP INDEX ... ON table
    Function DropIndexSQL(aIndex : TDDIndexDef) : String; override;
    // ALTER TABLE ... DROP FOREIGN KEY
    Function DropForeignKeySQL(aForeignKey : TDDForeignKeyDef) : String; override;
    // DROP VIEW
    Function DropViewSQL(aView : TDDViewDef) : String; override;
    // DROP TRIGGER in the schema of its table
    Function DropTriggerSQL(aTrigger : TDDTriggerDef) : String; override;
    // Empty: MySQL has no sequences
    Function DropSequenceSQL(aSequence : TDDSequenceDef) : String; override;
    // Empty: MySQL has no domains
    Function DropDomainSQL(aDomain : TDDDomainDef) : String; override;
    // Empty: MySQL has no user types
    Function DropUserTypeSQL(aUserType : TDDUserTypeDef) : String; override;
    // ALTER TABLE ... ADD COLUMN
    Function AddFieldSQL(aField : TDDFieldDef) : String; override;
    // ALTER TABLE ... DROP COLUMN
    Function DropFieldSQL(aField : TDDFieldDef) : String; override;
    // ALTER TABLE ... MODIFY COLUMN with the full field declaration
    Function AlterFieldTypeSQL(aField : TDDFieldDef) : String; override;
    // ALTER TABLE ... MODIFY COLUMN with the full field declaration
    Function AlterFieldNullSQL(aField : TDDFieldDef) : String; override;
    // ALTER TABLE ... ALTER COLUMN ... SET/DROP DEFAULT, MODIFY COLUMN for an ON UPDATE default
    Function AlterFieldDefaultSQL(aField : TDDFieldDef) : String; override;
    // RENAME TABLE, keeping the table in its schema
    Function RenameTableSQL(aTable : TDDTableDef; const aNewName : String) : String; override;
    // Empty: MySQL has no sequences
    Function SetSequenceValueSQL(aSequence : TDDSequenceDef; aValue : Int64) : String; override;
  end;

  { TSQLDBMySQLDDEngine }

  // Import from information_schema of MySQL 5.0 and later and MariaDB; older servers get the generic import.
  TSQLDBMySQLDDEngine = Class(TSQLDBDDEngine)
  Private
    FInfoConnection : TSQLConnection;
    FServerVersion : String;
    FVersionNum : Integer;
    FMariaDB : Boolean;
    FDatabase : String;
    FCurrentUser : String;
    FPrivilegeTables : Integer;
    FQuoter : TFPDDMySQLSQLEngine;
    FDefaultSchemaOnly : Boolean;
    function GetIsMariaDB : Boolean;
    function GetPrivilegeTablesReadable : Boolean;
    procedure CheckServerInfo;
    function HasInformationSchema : Boolean;
    function VersionAtLeast(aMySQL, aMariaDB : Integer) : Boolean;
    function OpenQuery(const aSQL : String; const aParams : Array of const) : TSQLQuery;
    function GetQualifiedNameList(const aSQL : String; aList : TStrings) : Integer;
    function WithComments : Boolean;
    function SchemaCondition(const aColumn : String) : String;
    function QualifiedName(const aSchema, aName : String) : String;
    procedure SplitName(const aName : String; out aSchema, aObject : String);
    function Quoter : TFPDDMySQLSQLEngine;
    procedure StampDictionary(aDictionary : TFPDataDictionary);
    function FindTableSchema(const aSchema, aName : String; aViews : Boolean) : String;
    function TableSchema(aTable : TDDTableDef) : String;
    function ReadAutoIncrement(const aSchema, aTable : String) : Int64;
    function ImportColumns(const aSchema, aTable, aDefaultCollation : String; aFields : TDDFieldDefs;
      out aHasAutoIncrement : Boolean) : Integer;
    procedure ImportParams(const aSchema, aName, aKind : String; aProc : TDDProcedureDef);
    procedure CollectGrants(aGrants : TDDGrantDefs);
  Protected
    // Version of the attached server, read once per connection; empty without a connection
    function GetServerVersion : String; override;
  Public
    // Free the identifier quoter
    Destructor Destroy; override;
    // Capabilities of an information_schema import
    Class function EngineCapabilities : TFPDDEngineCapabilities; override;
    // MySQL
    Class function SQLDialect : String; override;
    // Forget the cached server information
    Procedure Disconnect; override;
    // Tables of all accessible databases; tables outside the current database are named Database.Table
    Function GetTableList(List : TStrings) : Integer; override;
    // Import schema, comment, primary key name and fields of a table
    Function ImportFields(Table : TDDTableDef) : Integer; override;
    // Import the indexes of a table, including the ones backing the primary key, unique keys and foreign keys
    Function ImportIndexes(Table : TDDTableDef) : Integer; override;
    // Import the foreign keys of a table
    Function ImportForeignKeys(aTable : TDDTableDef) : Integer; override;
    // Import the check constraints of a table; 0 before MySQL 8.0.16
    Function ImportCheckConstraints(aTable : TDDTableDef) : Integer; override;
    // Import the unique keys on plain columns as unique constraints
    Function ImportUniqueConstraints(aTable : TDDTableDef) : Integer; override;
    // Views of all accessible databases, named like the tables
    Function GetViewList(aList : TStrings) : Integer; override;
    // Import the views named in aList
    Function ImportViews(aViews : TDDViewDefs; aList : TStrings; aUpdateExisting : Boolean) : Integer; override;
    // Triggers of all accessible databases; triggers outside the current database are named Database.Trigger
    Function GetTriggerList(aList : TStrings) : Integer; override;
    // Import the triggers named in aList
    Function ImportTriggers(aTriggers : TDDTriggerDefs; aList : TStrings; aUpdateExisting : Boolean) : Integer; override;
    // Procedures and functions of all accessible databases, named like the tables
    Function GetProcedureList(aList : TStrings) : Integer; override;
    // Import the procedures and functions named in aList
    Function ImportProcedures(aProcedures : TDDProcedureDefs; aList : TStrings; aUpdateExisting : Boolean) : Integer; override;
    // Roles from mysql.user when readable, else the roles granted to the current user
    Function GetRoleList(aList : TStrings) : Integer; override;
    // Import the roles named in aList
    Function ImportRoles(aRoles : TDDRoleDefs; aList : TStrings; aUpdateExisting : Boolean) : Integer; override;
    // Import the grants to other users and roles from the mysql privilege tables; 0 when these cannot be read
    Function ImportGrants(aGrants : TDDGrantDefs; aList : TStrings; aUpdateExisting : Boolean) : Integer; override;
    // Accessible databases other than the current one, without system databases unless ioSystemObjects is set; none with DefaultSchemaOnly
    Function GetSchemaList(aList : TStrings) : Integer; override;
    // Import the databases named in aList as schemas
    Function ImportSchemas(aSchemas : TDDSchemaDefs; aList : TStrings; aUpdateExisting : Boolean) : Integer; override;
    // True if the server is MariaDB
    Property IsMariaDB : Boolean Read GetIsMariaDB;
    // True if the mysql privilege tables can be read
    Property PrivilegeTablesReadable : Boolean Read GetPrivilegeTablesReadable;
    // Only list the objects of the current database
    Property DefaultSchemaOnly : Boolean Read FDefaultSchemaOnly Write FDefaultSchemaOnly;
  end;

// Map a MySQL column type to a portable type; aSize is the length or scale, aPrecision the precision
Function MySQLNativeTypeToFieldType(const aDBTypeName : String; out aSize, aPrecision : Integer) : TFieldType;
// Expression text from information_schema without its backslash escapes, character set introducers and outer parentheses
Function MySQLCleanExpression(const aText : String) : String;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses System.StrUtils;
{$ELSE FPC_DOTTEDUNITS}
uses strutils;
{$ENDIF FPC_DOTTEDUNITS}

Resourcestring
  SErrMySQLTableNotFound = 'MySQL table "%s" not found';

Const
  MySQLDialectName = 'MySQL';
  SystemSchemas = '''mysql'',''information_schema'',''performance_schema'',''sys''';
  IdentStart = ['A'..'Z','a'..'z','_','$'];
  IdentChars = ['A'..'Z','a'..'z','0'..'9','_','$'];

{ ---------------------------------------------------------------------
  Text helpers
  ---------------------------------------------------------------------}

// Position of the parenthesis closing the one at aStart, skipping quoted text; 0 if unbalanced.
function MatchingParen(const aText : String; aStart : Integer) : Integer;

Var
  lIndex,lDepth : Integer;
  lQuote : Char;

begin
  Result:=0;
  lDepth:=0;
  lQuote:=#0;
  lIndex:=aStart;
  While (Result=0) and (lIndex<=Length(aText)) do
    begin
    if lQuote<>#0 then
      begin
      if (aText[lIndex]='\') and (lQuote<>'`') then
        Inc(lIndex)
      else if aText[lIndex]=lQuote then
        lQuote:=#0;
      end
    else if aText[lIndex] in ['''','"','`'] then
      lQuote:=aText[lIndex]
    else if aText[lIndex]='(' then
      Inc(lDepth)
    else if aText[lIndex]=')' then
      begin
      Dec(lDepth);
      if lDepth=0 then
        Result:=lIndex;
      end;
    Inc(lIndex);
    end;
end;


// aText without parentheses that enclose all of it.
function StripOuterParens(const aText : String) : String;

begin
  Result:=Trim(aText);
  While (Length(Result)>1) and (Result[1]='(') and (MatchingParen(Result,1)=Length(Result)) do
    Result:=Trim(Copy(Result,2,Length(Result)-2));
end;


// True if aText is enclosed in one pair of parentheses.
function IsBracketed(const aText : String) : Boolean;

begin
  Result:=(Length(aText)>1) and (aText[1]='(') and (MatchingParen(aText,1)=Length(aText));
end;


// Split aText at commas outside parentheses and quotes into trimmed parts.
procedure SplitTopLevel(const aText : String; aList : TStrings);

Var
  lIndex,lStart,lDepth : Integer;
  lQuote : Char;

begin
  aList.Clear;
  lDepth:=0;
  lQuote:=#0;
  lStart:=1;
  lIndex:=1;
  While lIndex<=Length(aText) do
    begin
    if lQuote<>#0 then
      begin
      if (aText[lIndex]='\') and (lQuote<>'`') then
        Inc(lIndex)
      else if aText[lIndex]=lQuote then
        lQuote:=#0;
      end
    else if aText[lIndex] in ['''','"','`'] then
      lQuote:=aText[lIndex]
    else if aText[lIndex]='(' then
      Inc(lDepth)
    else if aText[lIndex]=')' then
      Dec(lDepth)
    else if (aText[lIndex]=',') and (lDepth=0) then
      begin
      aList.Add(Trim(Copy(aText,lStart,lIndex-lStart)));
      lStart:=lIndex+1;
      end;
    Inc(lIndex);
    end;
  if Trim(Copy(aText,lStart,Length(aText)-lStart+1))<>'' then
    aList.Add(Trim(Copy(aText,lStart,Length(aText)-lStart+1)));
end;


// Values of an enum(...) or set(...) list, unquoted.
procedure SplitQuotedList(const aText : String; aList : TStrings);

Var
  lIndex : Integer;
  lValue : String;
  lInQuote : Boolean;

begin
  aList.Clear;
  lValue:='';
  lInQuote:=False;
  lIndex:=1;
  While lIndex<=Length(aText) do
    begin
    if lInQuote then
      begin
      if (aText[lIndex]='''') and (lIndex<Length(aText)) and (aText[lIndex+1]='''') then
        begin
        lValue:=lValue+'''';
        Inc(lIndex);
        end
      else if aText[lIndex]='''' then
        begin
        lInQuote:=False;
        aList.Add(lValue);
        lValue:='';
        end
      else if (aText[lIndex]='\') and (lIndex<Length(aText)) then
        begin
        Inc(lIndex);
        lValue:=lValue+aText[lIndex];
        end
      else
        lValue:=lValue+aText[lIndex];
      end
    else if aText[lIndex]='''' then
      lInQuote:=True;
    Inc(lIndex);
    end;
end;


// Remove one level of backslash escapes.
function UnescapeBackslashes(const aText : String) : String;

Var
  lIndex : Integer;

begin
  Result:='';
  lIndex:=1;
  While lIndex<=Length(aText) do
    begin
    if (aText[lIndex]='\') and (lIndex<Length(aText)) then
      Inc(lIndex);
    Result:=Result+aText[lIndex];
    Inc(lIndex);
    end;
end;


// Remove character set introducers such as _utf8mb4 in front of string literals.
function RemoveIntroducers(const aText : String) : String;

Var
  lIndex,lEnd : Integer;
  lQuote : Char;

begin
  Result:='';
  lQuote:=#0;
  lIndex:=1;
  While lIndex<=Length(aText) do
    begin
    if lQuote<>#0 then
      begin
      Result:=Result+aText[lIndex];
      if (aText[lIndex]='\') and (lQuote<>'`') and (lIndex<Length(aText)) then
        begin
        Inc(lIndex);
        Result:=Result+aText[lIndex];
        end
      else if aText[lIndex]=lQuote then
        lQuote:=#0;
      Inc(lIndex);
      end
    else if aText[lIndex] in ['''','"','`'] then
      begin
      lQuote:=aText[lIndex];
      Result:=Result+aText[lIndex];
      Inc(lIndex);
      end
    else if (aText[lIndex]='_') and ((lIndex=1) or not (aText[lIndex-1] in IdentChars)) then
      begin
      lEnd:=lIndex+1;
      While (lEnd<=Length(aText)) and (aText[lEnd] in ['A'..'Z','a'..'z','0'..'9']) do
        Inc(lEnd);
      if (lEnd>lIndex+1) and (lEnd<=Length(aText)) and (aText[lEnd]='''') then
        lIndex:=lEnd
      else
        begin
        Result:=Result+Copy(aText,lIndex,lEnd-lIndex);
        lIndex:=lEnd;
        end;
      end
    else
      begin
      Result:=Result+aText[lIndex];
      Inc(lIndex);
      end;
    end;
end;


Function MySQLCleanExpression(const aText : String) : String;

begin
  Result:=StripOuterParens(RemoveIntroducers(UnescapeBackslashes(aText)));
end;


// aText with every occurrence of the quoted identifier aName followed by a dot removed.
function RemoveQualifier(const aText, aName : String) : String;

Var
  lQualifier : String;

begin
  Result:=aText;
  if aName='' then
    Exit;
  lQualifier:='`'+StringReplace(aName,'`','``',[rfReplaceAll])+'`.';
  Result:=StringReplace(Result,lQualifier,'',[rfReplaceAll]);
end;


// Split Schema.Name at the first dot; False and an empty aSchema for a name without schema.
function SplitQualified(const aName : String; out aSchema, aObject : String) : Boolean;

Var
  lPos : Integer;

begin
  lPos:=Pos('.',aName);
  Result:=(lPos>1) and (lPos<Length(aName));
  if Result then
    begin
    aSchema:=Copy(aName,1,lPos-1);
    aObject:=Copy(aName,lPos+1,Length(aName)-lPos);
    end
  else
    begin
    aSchema:='';
    aObject:=aName;
    end;
end;


// aExpression with the whole identifier aName replaced by aReplacement, outside quotes.
function ReplaceIdentifier(const aExpression, aName, aReplacement : String) : String;

Var
  lIndex,lEnd : Integer;
  lQuote : Char;

begin
  Result:='';
  lQuote:=#0;
  lIndex:=1;
  While lIndex<=Length(aExpression) do
    begin
    if lQuote<>#0 then
      begin
      if aExpression[lIndex]=lQuote then
        lQuote:=#0;
      Result:=Result+aExpression[lIndex];
      Inc(lIndex);
      end
    else if aExpression[lIndex] in ['''','"','`'] then
      begin
      lQuote:=aExpression[lIndex];
      Result:=Result+aExpression[lIndex];
      Inc(lIndex);
      end
    else if aExpression[lIndex] in IdentStart then
      begin
      lEnd:=lIndex;
      While (lEnd<=Length(aExpression)) and (aExpression[lEnd] in IdentChars) do
        Inc(lEnd);
      if SameText(Copy(aExpression,lIndex,lEnd-lIndex),aName) then
        Result:=Result+aReplacement
      else
        Result:=Result+Copy(aExpression,lIndex,lEnd-lIndex);
      lIndex:=lEnd;
      end
    else
      begin
      Result:=Result+aExpression[lIndex];
      Inc(lIndex);
      end;
    end;
end;


// Text before the first occurrence of ' ON UPDATE ' outside quotes; aOnUpdate gets the rest.
function SplitOnUpdate(const aDefault : String; out aOnUpdate : String) : String;

Var
  lIndex : Integer;
  lQuote : Char;
  lUpper : String;

begin
  lUpper:=UpperCase(aDefault);
  lQuote:=#0;
  For lIndex:=1 to Length(aDefault) do
    if lQuote<>#0 then
      begin
      if aDefault[lIndex]=lQuote then
        lQuote:=#0;
      end
    else if aDefault[lIndex] in ['''','"','`'] then
      lQuote:=aDefault[lIndex]
    else if Copy(lUpper,lIndex,11)=' ON UPDATE ' then
      begin
      aOnUpdate:=Trim(Copy(aDefault,lIndex+11,Length(aDefault)));
      Exit(Trim(Copy(aDefault,1,lIndex-1)));
      end;
  aOnUpdate:='';
  Result:=Trim(aDefault);
end;


// True if aText is one string literal, possibly with a character set introducer.
function IsStringLiteral(const aText : String) : Boolean;

Var
  lStart,lIndex : Integer;

begin
  Result:=False;
  lStart:=1;
  if (aText<>'') and (aText[1] in ['_','N','n','X','x','B','b']) then
    begin
    lStart:=Pos('''',aText);
    if lStart=0 then
      Exit;
    end;
  if (lStart>Length(aText)) or (aText[lStart]<>'''') or (aText[Length(aText)]<>'''') or (Length(aText)<lStart+1) then
    Exit;
  lIndex:=lStart+1;
  While lIndex<Length(aText) do
    begin
    if aText[lIndex]='\' then
      Inc(lIndex)
    else if aText[lIndex]='''' then
      begin
      if aText[lIndex+1]<>'''' then
        Exit;
      Inc(lIndex);
      end;
    Inc(lIndex);
    end;
  Result:=True;
end;


// True if aText can follow DEFAULT without parentheses.
function IsLiteralDefault(const aText : String) : Boolean;

Var
  lUpper : String;
  lValue : Double;
  lFormat : TFormatSettings;

begin
  lFormat:=DefaultFormatSettings;
  lFormat.DecimalSeparator:='.';
  lUpper:=UpperCase(Trim(aText));
  Result:=(lUpper='NULL') or (lUpper='TRUE') or (lUpper='FALSE')
          or (lUpper='CURRENT_TIMESTAMP') or AnsiStartsStr('CURRENT_TIMESTAMP(',lUpper)
          or (lUpper='NOW()') or (lUpper='LOCALTIME') or (lUpper='LOCALTIMESTAMP')
          or AnsiStartsStr('LOCALTIMESTAMP(',lUpper) or AnsiStartsStr('LOCALTIME(',lUpper)
          or (Copy(lUpper,1,2)='0X') or IsStringLiteral(Trim(aText)) or IsBracketed(Trim(aText))
          or TryStrToFloat(Trim(aText),lValue,lFormat);
end;


{ ---------------------------------------------------------------------
  Type mapping
  ---------------------------------------------------------------------}

Function MySQLNativeTypeToFieldType(const aDBTypeName : String; out aSize, aPrecision : Integer) : TFieldType;

Var
  lName,lArgs,lRest : String;
  lP,lQ,lArg1,lArg2,lIndex,lLen : Integer;
  lUnsigned : Boolean;
  lValues : TStringList;

begin
  aSize:=0;
  aPrecision:=0;
  lName:=LowerCase(Trim(aDBTypeName));
  lArgs:='';
  lRest:='';
  lP:=Pos('(',lName);
  if lP>0 then
    begin
    lQ:=MatchingParen(lName,lP);
    if lQ=0 then
      lQ:=Length(lName)+1;
    lArgs:=Copy(lName,lP+1,lQ-lP-1);
    lRest:=Copy(lName,lQ+1,Length(lName)-lQ);
    lName:=Trim(Copy(lName,1,lP-1));
    end
  else
    begin
    lP:=Pos(' ',lName);
    if (lP>0) and not (AnsiStartsStr('double precision',lName) or AnsiStartsStr('long ',lName)
                       or AnsiStartsStr('national ',lName)) then
      begin
      lRest:=Copy(lName,lP+1,Length(lName)-lP);
      lName:=Copy(lName,1,lP-1);
      end;
    end;
  lUnsigned:=Pos('unsigned',lRest)>0;
  lArg1:=0;
  lArg2:=0;
  if (lName<>'enum') and (lName<>'set') and (lArgs<>'') then
    begin
    lP:=Pos(',',lArgs);
    if lP>0 then
      begin
      lArg1:=StrToIntDef(Trim(Copy(lArgs,1,lP-1)),0);
      lArg2:=StrToIntDef(Trim(Copy(lArgs,lP+1,Length(lArgs)-lP)),0);
      end
    else
      lArg1:=StrToIntDef(Trim(lArgs),0);
    end;
  case lName of
    'tinyint' :
      if lArgs='1' then
        Result:=ftBoolean
      else
        Result:=ftSmallint;
    'bool','boolean' : Result:=ftBoolean;
    'smallint' :
      if lUnsigned then
        Result:=ftInteger
      else
        Result:=ftSmallint;
    'mediumint' : Result:=ftInteger;
    'int','integer' :
      if lUnsigned then
        Result:=ftLargeint
      else
        Result:=ftInteger;
    'bigint','serial' : Result:=ftLargeint;
    'decimal','numeric','dec','fixed' :
      begin
      if lArgs='' then
        lArg1:=10;
      if lArg1>18 then
        Result:=ftFMTBcd
      else
        Result:=ftBCD;
      aPrecision:=lArg1;
      aSize:=lArg2;
      end;
    'float' :
      if (Pos(',',lArgs)=0) and (lArg1>24) then
        Result:=ftFloat
      else
        Result:=ftSingle;
    'double','real','double precision' : Result:=ftFloat;
    'bit' :
      if lArg1<=1 then
        Result:=ftBoolean
      else
        Result:=ftLargeint;
    'date' : Result:=ftDate;
    'time' : Result:=ftTime;
    'datetime','timestamp' : Result:=ftDateTime;
    'year' : Result:=ftSmallint;
    'char','nchar','national char','character' :
      begin
      Result:=ftFixedChar;
      aSize:=lArg1;
      if aSize=0 then
        aSize:=1;
      end;
    'varchar','nvarchar','national varchar','character varying' :
      begin
      Result:=ftString;
      aSize:=lArg1;
      end;
    'binary' :
      begin
      Result:=ftBytes;
      aSize:=lArg1;
      if aSize=0 then
        aSize:=1;
      end;
    'varbinary' :
      begin
      Result:=ftVarBytes;
      aSize:=lArg1;
      end;
    'tinytext','text','mediumtext','longtext','json','long','long varchar' : Result:=ftMemo;
    'tinyblob','blob','mediumblob','longblob','long varbinary' : Result:=ftBlob;
    'geometry','point','linestring','polygon','multipoint','multilinestring','multipolygon',
    'geometrycollection','geomcollection' : Result:=ftBlob;
    'enum','set' :
      begin
      Result:=ftString;
      lValues:=TStringList.Create;
      try
        SplitQuotedList(lArgs,lValues);
        lLen:=0;
        For lIndex:=0 to lValues.Count-1 do
          if lName='enum' then
            begin
            if Length(lValues[lIndex])>lLen then
              lLen:=Length(lValues[lIndex]);
            end
          else
            lLen:=lLen+Length(lValues[lIndex])+Ord(lIndex>0);
        aSize:=lLen;
      finally
        lValues.Free;
      end;
      end;
  else
    Result:=ftUnknown;
  end;
end;


{ ---------------------------------------------------------------------
  TFPDDMySQLSQLEngine
  ---------------------------------------------------------------------}

constructor TFPDDMySQLSQLEngine.Create;

begin
  inherited Create;
  FieldQuoteChar:='`';
end;


class function TFPDDMySQLSQLEngine.DialectName: String;

begin
  Result:=MySQLDialectName;
end;


procedure TFPDDMySQLSQLEngine.FillReservedWords(aList: TStrings);

Const
  MySQLReservedWords : Array[0..131] of String = (
    'ACCESSIBLE','ADD','ALL','ALTER','ANALYZE','AND','AS','ASC','ASENSITIVE','BEFORE',
    'BETWEEN','BIGINT','BINARY','BLOB','BOTH','BY','CALL','CASCADE','CASE','CHANGE',
    'CHAR','CHARACTER','CHECK','COLLATE','COLUMN','CONDITION','CONSTRAINT','CONTINUE','CONVERT','CREATE',
    'CROSS','CUBE','CUME_DIST','CURRENT_DATE','CURRENT_TIME','CURRENT_TIMESTAMP','CURRENT_USER','CURSOR','DATABASE','DATABASES',
    'DAY_HOUR','DAY_MICROSECOND','DAY_MINUTE','DAY_SECOND','DEC','DECIMAL','DECLARE','DEFAULT','DELAYED','DELETE',
    'DENSE_RANK','DESC','DESCRIBE','DETERMINISTIC','DISTINCT','DISTINCTROW','DIV','DOUBLE','DROP','DUAL',
    'EACH','ELSE','ELSEIF','EMPTY','ENCLOSED','ESCAPED','EXCEPT','EXISTS','EXIT','EXPLAIN',
    'FALSE','FETCH','FIRST_VALUE','FLOAT','FLOAT4','FLOAT8','FOR','FORCE','FOREIGN','FROM',
    'FULLTEXT','FUNCTION','GENERATED','GET','GRANT','GROUP','GROUPING','GROUPS','HAVING','HIGH_PRIORITY',
    'HOUR_MICROSECOND','HOUR_MINUTE','HOUR_SECOND','IF','IGNORE','IN','INDEX','INFILE','INNER','INOUT',
    'INSENSITIVE','INSERT','INT','INT1','INT2','INT3','INT4','INT8','INTEGER','INTERSECT',
    'INTERVAL','INTO','IO_AFTER_GTIDS','IO_BEFORE_GTIDS','IS','ITERATE','JOIN','JSON_TABLE','KEY','KEYS',
    'KILL','LAG','LAST_VALUE','LATERAL','LEAD','LEADING','LEAVE','LEFT','LIKE','LIMIT',
    'LINEAR','LINES');
  MySQLReservedWords2 : Array[0..129] of String = (
    'LOAD','LOCALTIME','LOCALTIMESTAMP','LOCK','LONG','LONGBLOB','LONGTEXT','LOOP','LOW_PRIORITY','MASTER_BIND',
    'MASTER_SSL_VERIFY_SERVER_CERT','MATCH','MAXVALUE','MEDIUMBLOB','MEDIUMINT','MEDIUMTEXT','MIDDLEINT','MINUTE_MICROSECOND','MINUTE_SECOND','MOD',
    'MODIFIES','NATURAL','NOT','NO_WRITE_TO_BINLOG','NTH_VALUE','NTILE','NULL','NUMERIC','OF','ON',
    'OPTIMIZE','OPTIMIZER_COSTS','OPTION','OPTIONALLY','OR','ORDER','OUT','OUTER','OUTFILE','OVER',
    'PARTITION','PERCENT_RANK','PRECISION','PRIMARY','PROCEDURE','PURGE','RANGE','RANK','READ','READS',
    'READ_WRITE','REAL','RECURSIVE','REFERENCES','REGEXP','RELEASE','RENAME','REPEAT','REPLACE','REQUIRE',
    'RESIGNAL','RESTRICT','RETURN','REVOKE','RIGHT','RLIKE','ROW','ROWS','ROW_NUMBER','SCHEMA',
    'SCHEMAS','SECOND_MICROSECOND','SELECT','SENSITIVE','SEPARATOR','SET','SHOW','SIGNAL','SMALLINT','SPATIAL',
    'SPECIFIC','SQL','SQLEXCEPTION','SQLSTATE','SQLWARNING','SQL_BIG_RESULT','SQL_CALC_FOUND_ROWS','SQL_SMALL_RESULT','SSL','STARTING',
    'STORED','STRAIGHT_JOIN','SYSTEM','TABLE','TERMINATED','THEN','TINYBLOB','TINYINT','TINYTEXT','TO',
    'TRAILING','TRIGGER','TRUE','UNDO','UNION','UNIQUE','UNLOCK','UNSIGNED','UPDATE','USAGE',
    'USE','USING','UTC_DATE','UTC_TIME','UTC_TIMESTAMP','VALUES','VARBINARY','VARCHAR','VARCHARACTER','VARYING',
    'VIRTUAL','WHEN','WHERE','WHILE','WINDOW','WITH','WRITE','XOR','YEAR_MONTH','ZEROFILL');

Var
  lWord : String;

begin
  For lWord in MySQLReservedWords do
    aList.Add(lWord);
  For lWord in MySQLReservedWords2 do
    aList.Add(lWord);
end;


function TFPDDMySQLSQLEngine.GetSupportsDomains: Boolean;

begin
  Result:=False;
end;


function TFPDDMySQLSQLEngine.GetSupportsEnumTypes: Boolean;

begin
  Result:=False;
end;


function TFPDDMySQLSQLEngine.GetNeedsSetTerm: Boolean;

begin
  Result:=True;
end;


function TFPDDMySQLSQLEngine.GetMaxIdentifierLength: Integer;

begin
  Result:=64;
end;


function TFPDDMySQLSQLEngine.QuoteString(const aText: String): String;

begin
  Result:=''''+StringReplace(StringReplace(aText,'\','\\',[rfReplaceAll]),'''','''''',[rfReplaceAll])+'''';
end;


function TFPDDMySQLSQLEngine.NeedsQuoting(const aIdentifier: String): Boolean;

Var
  lIndex : Integer;

begin
  Result:=False;
  if aIdentifier='' then
    Exit;
  Result:=not (aIdentifier[1] in IdentStart);
  lIndex:=2;
  While (not Result) and (lIndex<=Length(aIdentifier)) do
    begin
    Result:=not (aIdentifier[lIndex] in IdentChars);
    Inc(lIndex);
    end;
  if not Result then
    Result:=IsReservedWord(aIdentifier);
end;


function TFPDDMySQLSQLEngine.NativeTypeToFieldType(const aDBTypeName: String; out aSize, aPrecision: Integer): TFieldType;

begin
  Result:=MySQLNativeTypeToFieldType(aDBTypeName,aSize,aPrecision);
end;


function TFPDDMySQLSQLEngine.ItemTableDef(aItem: TCollectionItem): TDDTableDef;

begin
  Result:=Nil;
  if Assigned(aItem) and (aItem.Collection is TDDTableCollection) then
    Result:=TDDTableCollection(aItem.Collection).TableDef;
  if Result=Nil then
    Result:=TableDef;
end;


function TFPDDMySQLSQLEngine.FieldDomain(aField: TDDFieldDef): TDDDomainDef;

Var
  lDD : TFPDataDictionary;

begin
  Result:=Nil;
  if aField.DomainName='' then
    Exit;
  lDD:=aField.DataDictionary;
  if Assigned(lDD) then
    Result:=lDD.Domains.FindDomain(aField.DomainName);
  if Result=Nil then
    Result:=aField.Domain;
end;


function TFPDDMySQLSQLEngine.UseNameAttributes(aDictionary: TFPDataDictionary): Boolean;

begin
  Result:=(aDictionary=Nil) or (aDictionary.SourceDialect='') or UseNativeTypes(aDictionary);
end;


// True if a native type declaration maps to another portable type, size or precision than the model has.
function NativeTypeChanged(const aDBTypeName : String; aFieldType : TFieldType; aSize, aPrecision : Integer) : Boolean;

Var
  lType : TFieldType;
  lSize,lPrecision : Integer;

begin
  lType:=MySQLNativeTypeToFieldType(aDBTypeName,lSize,lPrecision);
  Result:=(lType<>ftUnknown) and ((lType<>aFieldType) or (lSize<>aSize) or (lPrecision<>aPrecision));
end;


function TFPDDMySQLSQLEngine.EnumTypeString(aUserType: TDDUserTypeDef): String;

Var
  lIndex : Integer;

begin
  Result:='';
  For lIndex:=0 to aUserType.Values.Count-1 do
    begin
    if Result<>'' then
      Result:=Result+',';
    Result:=Result+QuoteString(aUserType.Values[lIndex]);
    end;
  Result:='ENUM('+Result+')';
end;


function TFPDDMySQLSQLEngine.FieldDataTypeString(aField: TDDFieldDef): String;

Var
  lUserType : TDDUserTypeDef;
  lDomain : TDDDomainDef;
  lDD : TFPDataDictionary;

begin
  lDD:=aField.DataDictionary;
  lUserType:=FieldUserType(aField);
  lDomain:=FieldDomain(aField);
  if Assigned(lUserType) then
    case lUserType.Kind of
      utEnum :
        if lUserType.Values.Count>0 then
          Result:=EnumTypeString(lUserType)
        else
          Result:=FieldTypeString(ftString,255,0);
      utAlias :
        if (lUserType.DBTypeName<>'') and UseNativeTypes(lDD) then
          Result:=lUserType.DBTypeName
        else
          Result:=FieldTypeString(lUserType.FieldType,lUserType.Size,lUserType.Precision);
    else
      Result:='JSON';
    end
  else if (aField.DBTypeName<>'') and (aField.FieldType=ftUnknown) then
    Result:=aField.DBTypeName
  else if (aField.DBTypeName<>'') and UseNativeTypes(lDD)
          and not NativeTypeChanged(aField.DBTypeName,aField.FieldType,aField.Size,aField.Precision) then
    Result:=aField.DBTypeName
  else if Assigned(lDomain) then
    begin
    if (lDomain.DBTypeName<>'') and UseNativeTypes(lDD) then
      Result:=lDomain.DBTypeName
    else
      Result:=FieldTypeString(lDomain.FieldType,lDomain.Size,lDomain.Precision);
    end
  else
    Result:=FieldTypeString(aField.FieldType,aField.Size,aField.Precision);
end;


function TFPDDMySQLSQLEngine.GetSupportsComments: Boolean;

begin
  Result:=True;
end;


function TFPDDMySQLSQLEngine.GetSupportsExpressionIndexes: Boolean;

begin
  Result:=True;
end;


function TFPDDMySQLSQLEngine.GetSupportsIfNotExists: Boolean;

begin
  Result:=True;
end;


function TFPDDMySQLSQLEngine.FieldTypeString(ft: TFieldType; aSize, aPrecision: Integer): String;

begin
  case ft of
    ftString,ftWideString :
      if aSize>0 then
        Result:=Format('VARCHAR(%d)',[aSize])
      else
        Result:='LONGTEXT';
    ftFixedChar,ftFixedWideChar :
      if aSize>0 then
        Result:=Format('CHAR(%d)',[aSize])
      else
        Result:='CHAR';
    ftShortint : Result:='TINYINT';
    ftByte : Result:='TINYINT UNSIGNED';
    ftSmallint : Result:='SMALLINT';
    ftWord : Result:='SMALLINT UNSIGNED';
    ftInteger,ftAutoInc : Result:='INT';
    ftLongWord : Result:='INT UNSIGNED';
    ftLargeint : Result:='BIGINT';
    ftBoolean : Result:='BOOLEAN';
    ftFloat,ftExtended : Result:='DOUBLE';
    ftSingle : Result:='FLOAT';
    ftCurrency : Result:='DECIMAL(19,4)';
    ftBCD,ftFMTBcd :
      if aPrecision>0 then
        Result:=Format('DECIMAL(%d,%d)',[aPrecision,aSize])
      else
        Result:='DECIMAL(65,30)';
    ftDate : Result:='DATE';
    ftTime :
      if aPrecision in [1..6] then
        Result:=Format('TIME(%d)',[aPrecision])
      else
        Result:='TIME';
    ftDateTime,ftTimeStamp,ftOraTimeStamp :
      if aPrecision in [1..6] then
        Result:=Format('DATETIME(%d)',[aPrecision])
      else
        Result:='DATETIME';
    ftBytes :
      if aSize>0 then
        Result:=Format('BINARY(%d)',[aSize])
      else
        Result:='BINARY';
    ftVarBytes :
      if aSize>0 then
        Result:=Format('VARBINARY(%d)',[aSize])
      else
        Result:='LONGBLOB';
    ftBlob,ftGraphic,ftTypedBinary,ftOraBlob,ftParadoxOle,ftDBaseOle : Result:='LONGBLOB';
    ftMemo,ftWideMemo,ftFmtMemo,ftOraClob : Result:='LONGTEXT';
    ftGuid : Result:='CHAR(38)';
  else
    Result:=inherited FieldTypeString(ft,aSize,aPrecision);
  end;
end;


function TFPDDMySQLSQLEngine.DefaultSQL(const aDefault: String): String;

Var
  lHead,lOnUpdate : String;

begin
  lHead:=SplitOnUpdate(aDefault,lOnUpdate);
  if (lHead<>'') and not IsLiteralDefault(lHead) then
    lHead:='('+lHead+')';
  Result:=lHead;
  if lOnUpdate<>'' then
    Result:=Result+' ON UPDATE '+lOnUpdate;
end;


function TFPDDMySQLSQLEngine.FieldDefaultString(FD: TDDFieldDef): String;

Var
  lDefault,lOnUpdate : String;
  lDomain : TDDDomainDef;

begin
  Result:='';
  lDefault:=FD.DBDefault;
  if lDefault='' then
    begin
    lDomain:=FieldDomain(FD);
    if Assigned(lDomain) then
      lDefault:=lDomain.DefaultExpression;
    end;
  if lDefault='' then
    Exit;
  lDefault:=DefaultSQL(lDefault);
  if IsBracketed(SplitOnUpdate(lDefault,lOnUpdate)) and not TargetVersionAtLeast(8,0) then
    Exit;
  Result:='DEFAULT '+lDefault;
end;


// True if the field becomes an AUTO_INCREMENT column.
function IsAutoIncField(FD : TDDFieldDef) : Boolean;

begin
  Result:=(FD.IdentityKind<>ikNone) or (FD.FieldType=ftAutoInc);
end;


function TFPDDMySQLSQLEngine.FieldDeclarationString(FD: TDDFieldDef): String;

Var
  lDomain : TDDDomainDef;
  lDefault,lCheck,lCollation : String;
  lDD : TFPDataDictionary;

begin
  lDD:=FD.DataDictionary;
  lDomain:=FieldDomain(FD);
  Result:=FieldNameString(FD)+' '+FieldDataTypeString(FD);
  if UseNameAttributes(lDD) then
    begin
    if FD.CharacterSet<>'' then
      Result:=Result+' CHARACTER SET '+IdentifierString(FD.CharacterSet);
    lCollation:=FD.Collation;
    if (lCollation='') and Assigned(lDomain) then
      lCollation:=lDomain.Collation;
    if lCollation<>'' then
      Result:=Result+' COLLATE '+IdentifierString(lCollation);
    end;
  if FD.ComputedExpression<>'' then
    begin
    Result:=Result+' GENERATED ALWAYS AS ('+StripOuterParens(FD.ComputedExpression)+')';
    if FD.ComputedStored then
      Result:=Result+' STORED'
    else
      Result:=Result+' VIRTUAL';
    if FD.Required then
      Result:=Result+' NOT NULL';
    end
  else
    begin
    if FD.Required or (Assigned(lDomain) and lDomain.Required) then
      Result:=Result+' NOT NULL';
    if IsAutoIncField(FD) then
      Result:=Result+' AUTO_INCREMENT'
    else
      begin
      lDefault:=FieldDefaultString(FD);
      if lDefault<>'' then
        Result:=Result+' '+lDefault;
      end;
    end;
  lCheck:=Trim(FD.Constraint);
  if lCheck<>'' then
    Result:=Result+' CHECK ('+StripOuterParens(lCheck)+')';
  if Assigned(lDomain) and (Trim(lDomain.CheckConstraint)<>'') then
    Result:=Result+' CHECK ('+StripOuterParens(ReplaceIdentifier(lDomain.CheckConstraint,'VALUE',FieldNameString(FD)))+')';
  if FD.Comment<>'' then
    Result:=Result+' COMMENT '+QuoteString(FD.Comment);
end;


function TFPDDMySQLSQLEngine.CreateCreateSQL(Fields, KeyFields: TFPDDFieldList): String;

Var
  lIndex : Integer;
  lLines,lKeys,lOptions : String;
  lStart : Int64;

begin
  CheckTableDef;
  if TableDef.Temporary<>tmpNone then
    Result:='CREATE TEMPORARY TABLE '
  else
    Result:='CREATE TABLE ';
  Result:=Result+TableNameString(TableDef)+' (';
  lLines:='';
  lStart:=0;
  For lIndex:=0 to Fields.Count-1 do
    begin
    if lLines<>'' then
      lLines:=lLines+','+LineEnding;
    lLines:=lLines+StringOfChar(' ',Indent)+FieldDeclarationString(Fields[lIndex]);
    if (lStart=0) and IsAutoIncField(Fields[lIndex]) and (Fields[lIndex].IdentityStart>1) then
      lStart:=Fields[lIndex].IdentityStart;
    end;
  if Assigned(KeyFields) and (KeyFields.Count>0) then
    begin
    lKeys:='';
    For lIndex:=0 to KeyFields.Count-1 do
      begin
      if lKeys<>'' then
        lKeys:=lKeys+', ';
      lKeys:=lKeys+FieldNameString(KeyFields[lIndex]);
      end;
    if lLines<>'' then
      lLines:=lLines+','+LineEnding;
    lLines:=lLines+StringOfChar(' ',Indent)+'PRIMARY KEY ('+lKeys+')';
    end;
  Result:=Result+LineEnding+lLines+LineEnding+')';
  lOptions:='';
  if lStart>1 then
    lOptions:=lOptions+' AUTO_INCREMENT='+IntToStr(lStart);
  if TableDef.Comment<>'' then
    lOptions:=lOptions+' COMMENT='+QuoteString(TableDef.Comment);
  Result:=Result+lOptions;
  FixUpStatement(Result);
end;


function TFPDDMySQLSQLEngine.IndexKeyPart(const aPart: String): String;

Var
  lCore,lOrder,lUpper : String;
  lIndex,lPos : Integer;
  lPlain : Boolean;

begin
  lCore:=Trim(aPart);
  lOrder:='';
  lUpper:=UpperCase(lCore);
  if AnsiEndsStr(' DESC',lUpper) then
    begin
    lOrder:=' DESC';
    lCore:=TrimRight(Copy(lCore,1,Length(lCore)-5));
    end
  else if AnsiEndsStr(' ASC',lUpper) then
    lCore:=TrimRight(Copy(lCore,1,Length(lCore)-4));
  if IsBracketed(lCore) then
    Exit(lCore+lOrder);
  lIndex:=1;
  if (lCore<>'') and (lCore[1]='`') then
    begin
    lIndex:=2;
    While (lIndex<=Length(lCore)) and (lCore[lIndex]<>'`') do
      Inc(lIndex);
    Inc(lIndex);
    end
  else
    While (lIndex<=Length(lCore)) and (lCore[lIndex] in IdentChars) do
      Inc(lIndex);
  lPlain:=lIndex>Length(lCore);
  if (not lPlain) and (lIndex>1) and (lCore[lIndex]='(') and (lCore[Length(lCore)]=')') then
    begin
    lPlain:=Length(lCore)-lIndex>1;
    For lPos:=lIndex+1 to Length(lCore)-1 do
      lPlain:=lPlain and (lCore[lPos] in ['0'..'9']);
    end;
  if lPlain then
    Result:=lCore+lOrder
  else
    Result:='('+lCore+')'+lOrder;
end;


function TFPDDMySQLSQLEngine.CreateIndexSQL(Index: TDDIndexDef): String;

Var
  lTable : TDDTableDef;
  lParts,lFields,lDesc : TStringList;
  lColumns,lMethod : String;
  lIndex : Integer;
  lAllDesc : Boolean;

begin
  if ixPrimary in Index.Options then
    Exit('');
  lTable:=ItemTableDef(Index);
  lMethod:=UpperCase(Trim(Index.IndexMethod));
  Result:='CREATE ';
  if (lMethod='FULLTEXT') or (lMethod='SPATIAL') then
    Result:=Result+lMethod+' '
  else if ixUnique in Index.Options then
    Result:=Result+'UNIQUE ';
  Result:=Result+'INDEX '+IdentifierString(Index.IndexName);
  if (lMethod='HASH') or (lMethod='BTREE') then
    Result:=Result+' USING '+lMethod;
  Result:=Result+' ON ';
  if Assigned(lTable) then
    Result:=Result+TableNameString(lTable)
  else
    Result:=Result+QualifiedNameString(ObjectTableName(Index));
  lColumns:='';
  if ((ixExpression in Index.Options) or (Trim(Index.Fields)='')) and (Trim(Index.Expression)<>'') then
    begin
    lParts:=TStringList.Create;
    try
      SplitTopLevel(Index.Expression,lParts);
      For lIndex:=0 to lParts.Count-1 do
        begin
        if lColumns<>'' then
          lColumns:=lColumns+', ';
        lColumns:=lColumns+IndexKeyPart(lParts[lIndex]);
        end;
    finally
      lParts.Free;
    end;
    end
  else
    begin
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
      For lIndex:=0 to lFields.Count-1 do
        if Trim(lFields[lIndex])<>'' then
          begin
          if lColumns<>'' then
            lColumns:=lColumns+', ';
          lColumns:=lColumns+IdentifierString(Trim(lFields[lIndex]));
          if lAllDesc or (lDesc.IndexOf(Trim(lFields[lIndex]))<>-1) then
            lColumns:=lColumns+' DESC';
          end;
    finally
      lDesc.Free;
      lFields.Free;
    end;
    end;
  Result:=Result+' ('+lColumns+')';
  if Index.Comment<>'' then
    Result:=Result+' COMMENT '+QuoteString(Index.Comment);
end;


// SQL text of a referential action, empty for no clause.
function ForeignKeyActionString(aAction : TDDForeignKeyAction) : String;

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


function TFPDDMySQLSQLEngine.CreateForeignKeySQL(ForeignKey: TDDForeignKeyDef): String;

Var
  lDictionary : TFPDataDictionary;
  lAction : String;

begin
  lDictionary:=Nil;
  if ForeignKey.Collection is TDDTableCollection then
    lDictionary:=TDDTableCollection(ForeignKey.Collection).DataDictionary;
  Result:='ALTER TABLE '+ObjectTableReference(ForeignKey)+' ADD CONSTRAINT '+IdentifierString(ForeignKey.KeyName)
          +' FOREIGN KEY ('+NameListString(ForeignKey.KeyFields)+') REFERENCES '
          +TableReference(ForeignKey.ReferencesTable,lDictionary);
  if ForeignKey.ReferencedFields<>'' then
    Result:=Result+' ('+NameListString(ForeignKey.ReferencedFields)+')';
  lAction:=ForeignKeyActionString(ForeignKey.OnDelete);
  if lAction<>'' then
    Result:=Result+' ON DELETE '+lAction;
  lAction:=ForeignKeyActionString(ForeignKey.OnUpdate);
  if lAction<>'' then
    Result:=Result+' ON UPDATE '+lAction;
end;


function TFPDDMySQLSQLEngine.CreateSequenceSQL(Sequence: TDDSequenceDef): String;

begin
  Result:='';
end;


function TFPDDMySQLSQLEngine.CreateDomainSQL(Domain: TDDDomainDef): String;

begin
  Result:='';
end;


function TFPDDMySQLSQLEngine.CreateViewSQL(aView: TDDViewDef): String;

begin
  Result:='CREATE OR REPLACE VIEW '+QualifiedName(aView.SchemaName,aView.ViewName);
  if aView.ColumnNames<>'' then
    Result:=Result+' ('+NameListString(aView.ColumnNames)+')';
  Result:=Result+' AS'+LineEnding+aView.Source;
  case aView.CheckOption of
    vcLocal : Result:=Result+LineEnding+'WITH LOCAL CHECK OPTION';
    vcCascaded : Result:=Result+LineEnding+'WITH CASCADED CHECK OPTION';
  else
    ;
  end;
end;


function TFPDDMySQLSQLEngine.TableSchemaName(const aTableName: String; aDictionary: TFPDataDictionary): String;

Var
  lName : String;
  lTable : TDDTableDef;

begin
  Result:='';
  if SplitQualified(aTableName,Result,lName) then
    Exit;
  lTable:=Nil;
  if Assigned(aDictionary) then
    lTable:=aDictionary.Tables.FindTable(aTableName);
  if Assigned(lTable) then
    Result:=lTable.SchemaName;
end;


function TFPDDMySQLSQLEngine.CreateTriggerSQL(aTrigger: TDDTriggerDef): String;

Const
  TimingNames : Array[TDDTriggerTiming] of String = ('BEFORE','AFTER','BEFORE');
  EventNames : Array[teInsert..teDelete] of String = ('INSERT','UPDATE','DELETE');

Var
  lEvent,lEvt : TDDTriggerEvent;
  lFound : Boolean;
  lDictionary : TFPDataDictionary;
  lIndex : Integer;
  lOther : TDDTriggerDef;
  lFollows : String;

begin
  lDictionary:=Nil;
  if aTrigger.Collection is TDDObjectDefs then
    lDictionary:=TDDObjectDefs(aTrigger.Collection).DataDictionary;
  lEvent:=teInsert;
  lFound:=False;
  For lEvt in aTrigger.Events do
    if (not lFound) and (lEvt<=teDelete) then
      begin
      lEvent:=lEvt;
      lFound:=True;
      end;
  lFollows:='';
  if Assigned(lDictionary) and (aTrigger.Position>1) then
    For lIndex:=0 to lDictionary.Triggers.Count-1 do
      begin
      lOther:=lDictionary.Triggers[lIndex];
      if (lOther<>aTrigger) and SameText(lOther.TableName,aTrigger.TableName) and (lOther.Timing=aTrigger.Timing)
         and (lOther.Events=aTrigger.Events) and (lOther.Position=aTrigger.Position-1) then
        lFollows:=lOther.TriggerName;
      end;
  Result:='CREATE TRIGGER '+QualifiedName(TableSchemaName(aTrigger.TableName,lDictionary),aTrigger.TriggerName)
          +' '+TimingNames[aTrigger.Timing]+' '+EventNames[lEvent]
          +' ON '+TableReference(aTrigger.TableName,lDictionary)+' FOR EACH ROW';
  if lFollows<>'' then
    Result:=Result+' FOLLOWS '+IdentifierString(lFollows);
  Result:=Result+LineEnding+aTrigger.Body;
end;


function TFPDDMySQLSQLEngine.CreateProcedureSQL(aProc: TDDProcedureDef): String;

Const
  DirectionNames : Array[TDDParamDirection] of String = ('IN ','OUT ','INOUT ','');

Var
  lIndex : Integer;
  lParam : TDDProcedureParamDef;
  lParams,lType : String;
  lDD : TFPDataDictionary;

begin
  lDD:=Nil;
  if aProc.Collection is TDDObjectDefs then
    lDD:=TDDObjectDefs(aProc.Collection).DataDictionary;
  lParams:='';
  For lIndex:=0 to aProc.Params.Count-1 do
    begin
    lParam:=aProc.Params[lIndex];
    if lParam.Direction=pdResult then
      Continue;
    if lParams<>'' then
      lParams:=lParams+', ';
    if aProc.Kind=pkProcedure then
      lParams:=lParams+DirectionNames[lParam.Direction];
    if (lParam.DBTypeName<>'') and ((lParam.FieldType=ftUnknown) or UseNativeTypes(lDD)) then
      lType:=lParam.DBTypeName
    else
      lType:=FieldTypeString(lParam.FieldType,lParam.Size,lParam.Precision);
    lParams:=lParams+IdentifierString(lParam.ParamName)+' '+lType;
    end;
  if aProc.Kind=pkFunction then
    Result:='CREATE FUNCTION '
  else
    Result:='CREATE PROCEDURE ';
  Result:=Result+QualifiedName(aProc.SchemaName,aProc.ProcedureName)+' ('+lParams+')';
  if aProc.Kind=pkFunction then
    begin
    if (aProc.ReturnType<>'') and ((aProc.ReturnFieldType=ftUnknown) or UseNativeTypes(lDD)) then
      lType:=aProc.ReturnType
    else if aProc.ReturnFieldType<>ftUnknown then
      lType:=FieldTypeString(aProc.ReturnFieldType,0,0)
    else
      lType:='INT';
    Result:=Result+' RETURNS '+lType;
    end;
  if aProc.Deterministic then
    Result:=Result+LineEnding+'DETERMINISTIC';
  case aProc.DataAccess of
    dacContainsSQL : Result:=Result+LineEnding+'CONTAINS SQL';
    dacNoSQL : Result:=Result+LineEnding+'NO SQL';
    dacReadsSQLData : Result:=Result+LineEnding+'READS SQL DATA';
    dacModifiesSQLData : Result:=Result+LineEnding+'MODIFIES SQL DATA';
  end;
  case aProc.SQLSecurity of
    sqsDefiner : Result:=Result+LineEnding+'SQL SECURITY DEFINER';
    sqsInvoker : Result:=Result+LineEnding+'SQL SECURITY INVOKER';
  end;
  if aProc.Comment<>'' then
    Result:=Result+LineEnding+'COMMENT '+QuoteString(aProc.Comment);
  Result:=Result+LineEnding+aProc.Body;
end;


function TFPDDMySQLSQLEngine.CreateUserTypeSQL(aUserType: TDDUserTypeDef): String;

begin
  Result:='';
end;


function TFPDDMySQLSQLEngine.CreateCommentSQL(aObjectType: TObjectType; const aObjectName, aComment: String): String;

begin
  if aObjectType in [otTables,otTable] then
    Result:='ALTER TABLE '+QualifiedNameString(aObjectName)+' COMMENT = '+QuoteString(aComment)
  else
    Result:='';
end;


function TFPDDMySQLSQLEngine.PrivilegesString(aGrant: TDDGrantDef): String;

Const
  PrivilegeNames : Array[TDDGrantPrivilege] of String = ('SELECT','INSERT','UPDATE','DELETE',
    'REFERENCES','EXECUTE','','TRIGGER','','CREATE','ALTER','DROP');

Var
  lPrivilege : TDDGrantPrivilege;
  lColumns : String;

begin
  Result:='';
  lColumns:='';
  if aGrant.FieldNames<>'' then
    lColumns:=' ('+NameListString(aGrant.FieldNames)+')';
  For lPrivilege in aGrant.Privileges do
    if PrivilegeNames[lPrivilege]<>'' then
      begin
      if Result<>'' then
        Result:=Result+', ';
      Result:=Result+PrivilegeNames[lPrivilege]+lColumns;
      end;
  if (Result='') and (aGrant.Privileges=[]) then
    Result:='ALL PRIVILEGES'+lColumns;
end;


function TFPDDMySQLSQLEngine.GrantObjectString(aGrant: TDDGrantDef): String;

Var
  lDD : TFPDataDictionary;
  lProc : TDDProcedureDef;
  lTable : TDDTableDef;
  lView : TDDViewDef;
  lSchema,lName : String;

begin
  lDD:=Nil;
  if aGrant.Collection is TDDObjectDefs then
    lDD:=TDDObjectDefs(aGrant.Collection).DataDictionary;
  case aGrant.ObjectType of
    otSchemaDefs,otSchemaDef :
      Result:=IdentifierString(aGrant.ObjectName)+'.*';
    otProcedureDefs,otProcedureDef :
      begin
      lProc:=Nil;
      if Assigned(lDD) then
        lProc:=lDD.Procedures.FindProcedure(aGrant.ObjectName);
      if Assigned(lProc) then
        Result:=QualifiedName(lProc.SchemaName,lProc.ProcedureName)
      else
        Result:=QualifiedNameString(aGrant.ObjectName);
      if Assigned(lProc) and (lProc.Kind=pkFunction) then
        Result:='FUNCTION '+Result
      else
        Result:='PROCEDURE '+Result;
      end;
  else
    lSchema:='';
    lName:=aGrant.ObjectName;
    if Assigned(lDD) and (Pos('.',lName)=0) then
      begin
      lTable:=lDD.Tables.FindTable(lName);
      if Assigned(lTable) then
        lSchema:=lTable.SchemaName
      else
        begin
        lView:=lDD.Views.FindView(lName);
        if Assigned(lView) then
          lSchema:=lView.SchemaName;
        end;
      end;
    if lSchema<>'' then
      Result:=QualifiedName(lSchema,lName)
    else
      Result:=QualifiedNameString(lName);
  end;
end;


function TFPDDMySQLSQLEngine.GranteeString(const aGrantee: String): String;

Var
  lPos : Integer;

begin
  lPos:=RPos('@',aGrantee);
  if lPos>1 then
    Result:=QuoteIdentifier(Copy(aGrantee,1,lPos-1))+'@'+QuoteIdentifier(Copy(aGrantee,lPos+1,Length(aGrantee)-lPos))
  else
    Result:=IdentifierString(aGrantee);
end;


function TFPDDMySQLSQLEngine.CreateGrantSQL(aGrant: TDDGrantDef): String;

Var
  lPrivileges : String;

begin
  if SameText(aGrant.Grantee,'PUBLIC') then
    Exit('');
  if aGrant.ObjectType=otRoleDef then
    begin
    Result:='GRANT '+GranteeString(aGrant.ObjectName)+' TO '+GranteeString(aGrant.Grantee);
    if aGrant.WithGrantOption then
      Result:=Result+' WITH ADMIN OPTION';
    end
  else
    begin
    lPrivileges:=PrivilegesString(aGrant);
    if lPrivileges='' then
      Exit('');
    Result:='GRANT '+lPrivileges+' ON '+GrantObjectString(aGrant)+' TO '+GranteeString(aGrant.Grantee);
    if aGrant.WithGrantOption then
      Result:=Result+' WITH GRANT OPTION';
    end;
end;


function TFPDDMySQLSQLEngine.RevokeGrantSQL(aGrant: TDDGrantDef): String;

Var
  lPrivileges : String;

begin
  if SameText(aGrant.Grantee,'PUBLIC') then
    Exit('');
  if aGrant.ObjectType=otRoleDef then
    Result:='REVOKE '+GranteeString(aGrant.ObjectName)+' FROM '+GranteeString(aGrant.Grantee)
  else
    begin
    lPrivileges:=PrivilegesString(aGrant);
    if lPrivileges='' then
      Exit('');
    Result:='REVOKE '+lPrivileges+' ON '+GrantObjectString(aGrant)+' FROM '+GranteeString(aGrant.Grantee);
    end;
end;


function TFPDDMySQLSQLEngine.DropIndexSQL(aIndex: TDDIndexDef): String;

Var
  lTable : TDDTableDef;

begin
  lTable:=ItemTableDef(aIndex);
  Result:='DROP INDEX '+IdentifierString(aIndex.IndexName)+' ON ';
  if Assigned(lTable) then
    Result:=Result+TableNameString(lTable)
  else
    Result:=Result+QualifiedNameString(ObjectTableName(aIndex));
end;


function TFPDDMySQLSQLEngine.DropForeignKeySQL(aForeignKey: TDDForeignKeyDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(aForeignKey)+' DROP FOREIGN KEY '+IdentifierString(aForeignKey.KeyName);
end;


function TFPDDMySQLSQLEngine.DropViewSQL(aView: TDDViewDef): String;

begin
  Result:='DROP VIEW '+QualifiedName(aView.SchemaName,aView.ViewName);
end;


function TFPDDMySQLSQLEngine.DropTriggerSQL(aTrigger: TDDTriggerDef): String;

Var
  lDictionary : TFPDataDictionary;

begin
  lDictionary:=Nil;
  if aTrigger.Collection is TDDObjectDefs then
    lDictionary:=TDDObjectDefs(aTrigger.Collection).DataDictionary;
  Result:='DROP TRIGGER '+QualifiedName(TableSchemaName(aTrigger.TableName,lDictionary),aTrigger.TriggerName);
end;


function TFPDDMySQLSQLEngine.DropSequenceSQL(aSequence: TDDSequenceDef): String;

begin
  Result:='';
end;


function TFPDDMySQLSQLEngine.DropDomainSQL(aDomain: TDDDomainDef): String;

begin
  Result:='';
end;


function TFPDDMySQLSQLEngine.DropUserTypeSQL(aUserType: TDDUserTypeDef): String;

begin
  Result:='';
end;


function TFPDDMySQLSQLEngine.AddFieldSQL(aField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(aField)+' ADD COLUMN '+FieldDeclarationString(aField);
end;


function TFPDDMySQLSQLEngine.DropFieldSQL(aField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(aField)+' DROP COLUMN '+FieldNameString(aField);
end;


function TFPDDMySQLSQLEngine.AlterFieldTypeSQL(aField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(aField)+' MODIFY COLUMN '+FieldDeclarationString(aField);
end;


function TFPDDMySQLSQLEngine.AlterFieldNullSQL(aField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(aField)+' MODIFY COLUMN '+FieldDeclarationString(aField);
end;


function TFPDDMySQLSQLEngine.AlterFieldDefaultSQL(aField: TDDFieldDef): String;

Var
  lOnUpdate : String;

begin
  SplitOnUpdate(aField.DBDefault,lOnUpdate);
  if lOnUpdate<>'' then
    Exit('ALTER TABLE '+ObjectTableReference(aField)+' MODIFY COLUMN '+FieldDeclarationString(aField));
  Result:='ALTER TABLE '+ObjectTableReference(aField)+' ALTER COLUMN '+FieldNameString(aField);
  if aField.DBDefault<>'' then
    Result:=Result+' SET DEFAULT '+DefaultSQL(aField.DBDefault)
  else
    Result:=Result+' DROP DEFAULT';
end;


function TFPDDMySQLSQLEngine.RenameTableSQL(aTable: TDDTableDef; const aNewName: String): String;

begin
  Result:='RENAME TABLE '+TableNameString(aTable)+' TO '+QualifiedName(aTable.SchemaName,aNewName);
end;


function TFPDDMySQLSQLEngine.SetSequenceValueSQL(aSequence: TDDSequenceDef; aValue: Int64): String;

begin
  Result:='';
end;


{ ---------------------------------------------------------------------
  TSQLDBMySQLDDEngine
  ---------------------------------------------------------------------}

destructor TSQLDBMySQLDDEngine.Destroy;

begin
  FreeAndNil(FQuoter);
  inherited Destroy;
end;


class function TSQLDBMySQLDDEngine.EngineCapabilities: TFPDDEngineCapabilities;

begin
  Result:=(inherited EngineCapabilities)
          +[ecForeignKeys,ecChecks,ecUniques,ecViews,ecTriggers,ecProcedures,
            ecRoles,ecGrants,ecComments,ecSchemas,ecIdentity,ecComputed];
end;


class function TSQLDBMySQLDDEngine.SQLDialect: String;

begin
  Result:=MySQLDialectName;
end;


procedure TSQLDBMySQLDDEngine.Disconnect;

begin
  FInfoConnection:=Nil;
  FServerVersion:='';
  FVersionNum:=0;
  FMariaDB:=False;
  FDatabase:='';
  FCurrentUser:='';
  FPrivilegeTables:=0;
  inherited Disconnect;
end;


function TSQLDBMySQLDDEngine.GetServerVersion: String;

begin
  if Assigned(Connection) then
    CheckServerInfo;
  Result:=FServerVersion;
end;


function TSQLDBMySQLDDEngine.GetIsMariaDB: Boolean;

begin
  if Assigned(Connection) then
    CheckServerInfo;
  Result:=FMariaDB;
end;


procedure TSQLDBMySQLDDEngine.CheckServerInfo;

Var
  lQuery : TSQLQuery;
  lVersion : String;
  lParts : TStringList;
  lIndex,lPos : Integer;

begin
  if (FInfoConnection=Connection) and (FServerVersion<>'') then
    Exit;
  lQuery:=OpenQuery('SELECT VERSION() AS version, DATABASE() AS dbname, CURRENT_USER() AS curuser',[]);
  try
    lVersion:=Trim(lQuery.FieldByName('version').AsString);
    FDatabase:=lQuery.FieldByName('dbname').AsString;
    FCurrentUser:=lQuery.FieldByName('curuser').AsString;
  finally
    lQuery.Free;
  end;
  FMariaDB:=Pos('MARIADB',UpperCase(lVersion))>0;
  lPos:=Pos('-',lVersion);
  if lPos>0 then
    lVersion:=Copy(lVersion,1,lPos-1);
  if FMariaDB then
    FServerVersion:=lVersion+'-MariaDB'
  else
    FServerVersion:=lVersion;
  FVersionNum:=0;
  lParts:=TStringList.Create;
  try
    lParts.Delimiter:='.';
    lParts.StrictDelimiter:=True;
    lParts.DelimitedText:=lVersion;
    For lIndex:=0 to 2 do
      begin
      FVersionNum:=FVersionNum*100;
      if lIndex<lParts.Count then
        FVersionNum:=FVersionNum+StrToIntDef(lParts[lIndex],0);
      end;
  finally
    lParts.Free;
  end;
  FPrivilegeTables:=0;
  FInfoConnection:=Connection;
end;


function TSQLDBMySQLDDEngine.HasInformationSchema: Boolean;

begin
  CheckServerInfo;
  Result:=FVersionNum>=50000;
end;


function TSQLDBMySQLDDEngine.VersionAtLeast(aMySQL, aMariaDB: Integer): Boolean;

begin
  CheckServerInfo;
  if FMariaDB then
    Result:=(aMariaDB>0) and (FVersionNum>=aMariaDB)
  else
    Result:=(aMySQL>0) and (FVersionNum>=aMySQL);
end;


function TSQLDBMySQLDDEngine.OpenQuery(const aSQL: String; const aParams: array of const): TSQLQuery;

Var
  lIndex : Integer;

begin
  Result:=CreateSQLQuery(Nil);
  try
    Result.ReadOnly:=True;
    Result.SQL.Text:=aSQL;
    For lIndex:=0 to High(aParams) do
      With Result.Params[lIndex] do
        case aParams[lIndex].VType of
          vtInteger : AsInteger:=aParams[lIndex].VInteger;
          vtInt64 : AsLargeInt:=aParams[lIndex].VInt64^;
          vtAnsiString : AsString:=AnsiString(aParams[lIndex].VAnsiString);
          vtUnicodeString : AsString:=String(UnicodeString(aParams[lIndex].VUnicodeString));
          vtString : AsString:=aParams[lIndex].VString^;
          vtChar : AsString:=aParams[lIndex].VChar;
        end;
    Result.Open;
  except
    Result.Free;
    Raise;
  end;
end;


function TSQLDBMySQLDDEngine.GetQualifiedNameList(const aSQL: String; aList: TStrings): Integer;

Var
  lQuery : TSQLQuery;

begin
  CheckServerInfo;
  aList.Clear;
  lQuery:=OpenQuery(aSQL,[]);
  try
    While not lQuery.EOF do
      begin
      aList.Add(QualifiedName(lQuery.Fields[0].AsString,lQuery.Fields[1].AsString));
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
  Result:=aList.Count;
end;


function TSQLDBMySQLDDEngine.WithComments: Boolean;

begin
  Result:=ioComments in ImportOptions;
end;


function TSQLDBMySQLDDEngine.SchemaCondition(const aColumn: String): String;

begin
  if ioSystemObjects in ImportOptions then
    Result:=''
  else
    Result:=' AND '+aColumn+' NOT IN ('+SystemSchemas+')';
  if FDefaultSchemaOnly then
    Result:=Result+' AND '+aColumn+' = DATABASE()';
end;


function TSQLDBMySQLDDEngine.QualifiedName(const aSchema, aName: String): String;

begin
  if (aSchema='') or (aSchema=FDatabase) then
    Result:=aName
  else
    Result:=aSchema+'.'+aName;
end;


procedure TSQLDBMySQLDDEngine.SplitName(const aName: String; out aSchema, aObject: String);

begin
  if not SplitQualified(aName,aSchema,aObject) then
    aSchema:=FDatabase;
end;


function TSQLDBMySQLDDEngine.Quoter: TFPDDMySQLSQLEngine;

begin
  if FQuoter=Nil then
    FQuoter:=TFPDDMySQLSQLEngine.Create;
  Result:=FQuoter;
end;


procedure TSQLDBMySQLDDEngine.StampDictionary(aDictionary: TFPDataDictionary);

begin
  CheckServerInfo;
  if aDictionary=Nil then
    Exit;
  aDictionary.SourceDialect:=MySQLDialectName;
  aDictionary.SourceVersion:=FServerVersion;
end;


function TSQLDBMySQLDDEngine.FindTableSchema(const aSchema, aName: String; aViews: Boolean): String;

Var
  lQuery : TSQLQuery;
  lTypes : String;

begin
  if aViews then
    lTypes:='''VIEW'''
  else
    lTypes:='''BASE TABLE'',''SYSTEM VIEW''';
  lQuery:=OpenQuery('SELECT TABLE_SCHEMA AS tschema FROM information_schema.TABLES'
                    +' WHERE TABLE_NAME = :tname AND TABLE_TYPE IN ('+lTypes+')'
                    +' AND (:tschema = '''' OR TABLE_SCHEMA = :tschema2)'
                    +' ORDER BY CASE WHEN TABLE_SCHEMA = DATABASE() THEN 0 ELSE 1 END, TABLE_SCHEMA LIMIT 1',
                    [aName,aSchema,aSchema]);
  try
    if lQuery.EOF then
      Result:=''
    else
      Result:=lQuery.FieldByName('tschema').AsString;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBMySQLDDEngine.TableSchema(aTable: TDDTableDef): String;

Var
  lSchema,lName,lFull : String;

begin
  CheckServerInfo;
  lSchema:=aTable.SchemaName;
  lName:=aTable.TableName;
  lFull:=lName;
  if (lSchema='') and SplitQualified(lFull,lSchema,lName) then
    aTable.TableName:=lName;
  Result:=FindTableSchema(lSchema,lName,False);
  if Result='' then
    Raise EDataDict.CreateFmt(SErrMySQLTableNotFound,[aTable.TableName]);
  if Result=FDatabase then
    aTable.SchemaName:=''
  else
    aTable.SchemaName:=Result;
end;


function TSQLDBMySQLDDEngine.GetTableList(List: TStrings): Integer;

Var
  lTypes : String;

begin
  if not HasInformationSchema then
    Exit(inherited GetTableList(List));
  if ioSystemObjects in ImportOptions then
    lTypes:='''BASE TABLE'',''SYSTEM VIEW'''
  else
    lTypes:='''BASE TABLE''';
  Result:=GetQualifiedNameList('SELECT TABLE_SCHEMA, TABLE_NAME FROM information_schema.TABLES'
                               +' WHERE TABLE_TYPE IN ('+lTypes+')'+SchemaCondition('TABLE_SCHEMA')
                               +' ORDER BY CASE WHEN TABLE_SCHEMA = DATABASE() THEN 0 ELSE 1 END, TABLE_SCHEMA, TABLE_NAME',
                               List);
end;


function TSQLDBMySQLDDEngine.ReadAutoIncrement(const aSchema, aTable: String): Int64;

Var
  lQuery : TSQLQuery;
  lText : String;
  lPos,lEnd : Integer;

begin
  Result:=0;
  lQuery:=OpenQuery('SHOW CREATE TABLE '+Quoter.QuoteIdentifier(aSchema)+'.'+Quoter.QuoteIdentifier(aTable),[]);
  try
    if not lQuery.EOF then
      lText:=lQuery.Fields[1].AsString
    else
      lText:='';
  finally
    lQuery.Free;
  end;
  lPos:=RPos(#10,lText);
  lText:=Copy(lText,lPos+1,Length(lText)-lPos);
  lPos:=Pos('AUTO_INCREMENT=',UpperCase(lText));
  if lPos=0 then
    Exit;
  Inc(lPos,15);
  lEnd:=lPos;
  While (lEnd<=Length(lText)) and (lText[lEnd] in ['0'..'9']) do
    Inc(lEnd);
  Result:=StrToInt64Def(Copy(lText,lPos,lEnd-lPos),0);
end;


// MySQL literal default for a column of data type aDataType, as SQL text.
function LiteralDefault(aQuoter : TFPDDMySQLSQLEngine; const aDataType, aValue : String; aFieldType : TFieldType) : String;

begin
  case LowerCase(aDataType) of
    'char','varchar','tinytext','text','mediumtext','longtext','enum','set','date','time','datetime','timestamp' :
      Result:=aQuoter.QuoteString(aValue);
  else
    Result:=aValue;
  end;
  if aFieldType=ftBoolean then
    if Result='1' then
      Result:='TRUE'
    else if Result='0' then
      Result:='FALSE';
end;


function TSQLDBMySQLDDEngine.ImportColumns(const aSchema, aTable, aDefaultCollation: String; aFields: TDDFieldDefs;
  out aHasAutoIncrement: Boolean): Integer;

Var
  lQuery : TSQLQuery;
  lField : TDDFieldDef;
  lName,lExtra,lDefault,lGenerated,lCollation,lUpper : String;
  lType : TFieldType;
  lSize,lPrecision : Integer;

begin
  Result:=0;
  aHasAutoIncrement:=False;
  if VersionAtLeast(50706,100205) then
    lGenerated:='c.GENERATION_EXPRESSION'
  else
    lGenerated:='CAST(NULL AS CHAR)';
  lQuery:=OpenQuery('SELECT c.COLUMN_NAME AS colname, c.COLUMN_DEFAULT AS coldefault, c.IS_NULLABLE AS nullable,'
    +' c.DATA_TYPE AS datatype, c.COLUMN_TYPE AS coltype, c.CHARACTER_SET_NAME AS charset,'
    +' c.COLLATION_NAME AS collname, c.EXTRA AS extra, '+lGenerated+' AS genexpr, c.COLUMN_COMMENT AS colcomment,'
    +' co.IS_DEFAULT AS colldefault'
    +' FROM information_schema.COLUMNS c'
    +' LEFT JOIN information_schema.COLLATIONS co ON co.COLLATION_NAME = c.COLLATION_NAME'
    +' WHERE c.TABLE_SCHEMA = :tschema AND c.TABLE_NAME = :tname ORDER BY c.ORDINAL_POSITION',[aSchema,aTable]);
  try
    While not lQuery.EOF do
      begin
      lName:=lQuery.FieldByName('colname').AsString;
      lField:=aFields.FindField(lName);
      if lField=Nil then
        lField:=aFields.AddField(lName);
      lType:=MySQLNativeTypeToFieldType(lQuery.FieldByName('coltype').AsString,lSize,lPrecision);
      lField.FieldType:=lType;
      lField.Size:=lSize;
      lField.Precision:=lPrecision;
      lField.DBTypeName:=lQuery.FieldByName('coltype').AsString;
      lField.Required:=SameText(lQuery.FieldByName('nullable').AsString,'NO');
      lField.DomainName:='';
      lCollation:=lQuery.FieldByName('collname').AsString;
      if (lCollation='') or SameText(lCollation,aDefaultCollation) then
        begin
        lField.CharacterSet:='';
        lField.Collation:='';
        end
      else
        begin
        lField.CharacterSet:=lQuery.FieldByName('charset').AsString;
        if SameText(lQuery.FieldByName('colldefault').AsString,'Yes') then
          lField.Collation:=''
        else
          lField.Collation:=lCollation;
        end;
      if WithComments then
        lField.Comment:=lQuery.FieldByName('colcomment').AsString;
      lField.DBDefault:='';
      lField.IdentityKind:=ikNone;
      lField.IdentityStart:=0;
      lField.IdentityIncrement:=0;
      lField.SequenceName:='';
      lField.ComputedExpression:='';
      lField.ComputedStored:=False;
      lExtra:=lQuery.FieldByName('extra').AsString;
      lUpper:=UpperCase(lExtra);
      if Pos('AUTO_INCREMENT',lUpper)>0 then
        begin
        lField.IdentityKind:=ikByDefault;
        lField.IdentityStart:=1;
        lField.IdentityIncrement:=1;
        aHasAutoIncrement:=True;
        end
      else if (Pos('VIRTUAL GENERATED',lUpper)>0) or (Pos('STORED GENERATED',lUpper)>0)
              or (Pos('PERSISTENT',lUpper)>0) then
        begin
        lField.ComputedExpression:=MySQLCleanExpression(lQuery.FieldByName('genexpr').AsString);
        lField.ComputedStored:=(Pos('STORED',lUpper)>0) or (Pos('PERSISTENT',lUpper)>0);
        end
      else if not lQuery.FieldByName('coldefault').IsNull then
        begin
        lDefault:=lQuery.FieldByName('coldefault').AsString;
        if FMariaDB then
          begin
          if SameText(lDefault,'NULL') then
            lDefault:=''
          else if lType=ftBoolean then
            lDefault:=LiteralDefault(Quoter,'',lDefault,lType);
          end
        else if Pos('DEFAULT_GENERATED',lUpper)>0 then
          lDefault:=RemoveIntroducers(UnescapeBackslashes(lDefault))
        else
          lDefault:=LiteralDefault(Quoter,lQuery.FieldByName('datatype').AsString,lDefault,lType);
        lField.DBDefault:=lDefault;
        end;
      if Pos('ON UPDATE ',lUpper)>0 then
        begin
        if lField.DBDefault='' then
          lField.DBDefault:='NULL';
        lField.DBDefault:=lField.DBDefault+' ON UPDATE '+Trim(Copy(lExtra,Pos('ON UPDATE ',lUpper)+10,Length(lExtra)));
        end;
      Inc(Result);
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBMySQLDDEngine.ImportFields(Table: TDDTableDef): Integer;

Var
  lQuery : TSQLQuery;
  lSchema,lCollation : String;
  lHasAutoInc : Boolean;
  lStart : Int64;
  lIndex : Integer;

begin
  if not HasInformationSchema then
    Exit(inherited ImportFields(Table));
  lSchema:=TableSchema(Table);
  StampDictionary(Table.DataDictionary);
  lQuery:=OpenQuery('SELECT t.TABLE_COMMENT AS tcomment, t.TABLE_COLLATION AS tcollation,'
    +' (SELECT COUNT(*) FROM information_schema.TABLE_CONSTRAINTS tc WHERE tc.TABLE_SCHEMA = t.TABLE_SCHEMA'
    +' AND tc.TABLE_NAME = t.TABLE_NAME AND tc.CONSTRAINT_TYPE = ''PRIMARY KEY'') AS haspk'
    +' FROM information_schema.TABLES t WHERE t.TABLE_SCHEMA = :tschema AND t.TABLE_NAME = :tname',
    [lSchema,Table.TableName]);
  try
    if WithComments then
      Table.Comment:=lQuery.FieldByName('tcomment').AsString;
    lCollation:=lQuery.FieldByName('tcollation').AsString;
    if lQuery.FieldByName('haspk').AsInteger>0 then
      Table.PrimaryKeyConstraintName:='PRIMARY'
    else
      Table.PrimaryKeyConstraintName:='';
  finally
    lQuery.Free;
  end;
  Result:=ImportColumns(lSchema,Table.TableName,lCollation,Table.Fields,lHasAutoInc);
  if lHasAutoInc then
    begin
    lStart:=ReadAutoIncrement(lSchema,Table.TableName);
    if lStart>1 then
      For lIndex:=0 to Table.Fields.Count-1 do
        if Table.Fields[lIndex].IdentityKind=ikByDefault then
          Table.Fields[lIndex].IdentityStart:=lStart;
    end;
end;


Type
  { TMySQLIndexInfo }

  // Key parts and properties of one index, collected from information_schema.STATISTICS.
  TMySQLIndexInfo = Class
    FIndexName : String;
    FUnique : Boolean;
    FPrimary : Boolean;
    FIndexType : String;
    FComment : String;
    FFields : String;
    FDescFields : String;
    FParts : String;
    FHasExpression : Boolean;
    FAllDesc : Boolean;
    FPlainColumns : Boolean;
  end;


// Fill aList with one TMySQLIndexInfo per index of a table, in index name order.
procedure LoadIndexInfo(aEngine : TSQLDBMySQLDDEngine; const aSchema, aTable : String; aList : TList);

Var
  lQuery : TSQLQuery;
  lInfo : TMySQLIndexInfo;
  lExpression,lPart,lColumn : String;
  lDesc : Boolean;

begin
  if aEngine.VersionAtLeast(80013,0) then
    lExpression:='EXPRESSION'
  else
    lExpression:='CAST(NULL AS CHAR)';
  lQuery:=aEngine.OpenQuery('SELECT INDEX_NAME AS iname, NON_UNIQUE AS nonunique, COLUMN_NAME AS colname,'
    +' COLLATION AS coll, SUB_PART AS subpart, INDEX_TYPE AS itype, INDEX_COMMENT AS icomment,'
    +' '+lExpression+' AS expr FROM information_schema.STATISTICS'
    +' WHERE TABLE_SCHEMA = :tschema AND TABLE_NAME = :tname ORDER BY INDEX_NAME, SEQ_IN_INDEX',[aSchema,aTable]);
  try
    lInfo:=Nil;
    While not lQuery.EOF do
      begin
      if (lInfo=Nil) or (lInfo.FIndexName<>lQuery.FieldByName('iname').AsString) then
        begin
        lInfo:=TMySQLIndexInfo.Create;
        aList.Add(lInfo);
        lInfo.FIndexName:=lQuery.FieldByName('iname').AsString;
        lInfo.FPrimary:=lInfo.FIndexName='PRIMARY';
        lInfo.FUnique:=lQuery.FieldByName('nonunique').AsInteger=0;
        lInfo.FIndexType:=UpperCase(lQuery.FieldByName('itype').AsString);
        lInfo.FComment:=lQuery.FieldByName('icomment').AsString;
        lInfo.FAllDesc:=True;
        lInfo.FPlainColumns:=(lInfo.FIndexType='BTREE') and (lInfo.FComment='');
        end;
      lDesc:=lQuery.FieldByName('coll').AsString='D';
      lInfo.FAllDesc:=lInfo.FAllDesc and lDesc;
      lColumn:=lQuery.FieldByName('colname').AsString;
      if lColumn='' then
        begin
        lPart:=MySQLCleanExpression(lQuery.FieldByName('expr').AsString);
        if Pos(' ',Trim(lPart))>0 then
          lPart:='('+lPart+')';
        lInfo.FHasExpression:=True;
        lInfo.FPlainColumns:=False;
        end
      else
        begin
        lPart:=aEngine.Quoter.IdentifierString(lColumn);
        if not lQuery.FieldByName('subpart').IsNull then
          begin
          lPart:=lPart+'('+lQuery.FieldByName('subpart').AsString+')';
          lInfo.FHasExpression:=True;
          lInfo.FPlainColumns:=False;
          end;
        if lInfo.FFields<>'' then
          lInfo.FFields:=lInfo.FFields+';';
        lInfo.FFields:=lInfo.FFields+lColumn;
        if lDesc then
          begin
          if lInfo.FDescFields<>'' then
            lInfo.FDescFields:=lInfo.FDescFields+';';
          lInfo.FDescFields:=lInfo.FDescFields+lColumn;
          lInfo.FPlainColumns:=False;
          end;
        end;
      if lDesc then
        lPart:=lPart+' DESC';
      if lInfo.FParts<>'' then
        lInfo.FParts:=lInfo.FParts+', ';
      lInfo.FParts:=lInfo.FParts+lPart;
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


// Free the TMySQLIndexInfo objects in aList.
procedure FreeIndexInfo(aList : TList);

Var
  lIndex : Integer;

begin
  For lIndex:=0 to aList.Count-1 do
    TObject(aList[lIndex]).Free;
  aList.Clear;
end;


function TSQLDBMySQLDDEngine.ImportIndexes(Table: TDDTableDef): Integer;

Var
  lSchema : String;
  lList : TList;
  lForeignKeys : TStringList;
  lQuery : TSQLQuery;
  lInfo : TMySQLIndexInfo;
  lIndex : Integer;
  lDef : TDDIndexDef;
  lOptions : TIndexOptions;

begin
  if not HasInformationSchema then
    Exit(inherited ImportIndexes(Table));
  Result:=0;
  lSchema:=TableSchema(Table);
  lList:=TList.Create;
  lForeignKeys:=TStringList.Create;
  try
    lQuery:=OpenQuery('SELECT CONSTRAINT_NAME AS cname FROM information_schema.TABLE_CONSTRAINTS'
                      +' WHERE TABLE_SCHEMA = :tschema AND TABLE_NAME = :tname AND CONSTRAINT_TYPE = ''FOREIGN KEY''',
                      [lSchema,Table.TableName]);
    try
      While not lQuery.EOF do
        begin
        lForeignKeys.Add(lQuery.FieldByName('cname').AsString);
        lQuery.Next;
        end;
    finally
      lQuery.Free;
    end;
    LoadIndexInfo(Self,lSchema,Table.TableName,lList);
    For lIndex:=0 to lList.Count-1 do
      begin
      lInfo:=TMySQLIndexInfo(lList[lIndex]);
      lDef:=Table.Indexes.FindIndex(lInfo.FIndexName);
      if lDef=Nil then
        lDef:=Table.Indexes.AddIndex(lInfo.FIndexName);
      if lInfo.FPrimary then
        lOptions:=[ixPrimary,ixUnique]
      else if lInfo.FUnique then
        lOptions:=[ixUnique]
      else
        lOptions:=[];
      if lInfo.FHasExpression then
        begin
        Include(lOptions,ixExpression);
        lDef.Fields:='';
        lDef.DescFields:='';
        lDef.Expression:=lInfo.FParts;
        end
      else
        begin
        if lInfo.FAllDesc then
          Include(lOptions,ixDescending);
        lDef.Fields:=lInfo.FFields;
        lDef.DescFields:=lInfo.FDescFields;
        lDef.Expression:='';
        end;
      lDef.Options:=lOptions;
      lDef.WhereClause:='';
      if (lInfo.FIndexType='BTREE') or (lInfo.FIndexType='') then
        lDef.IndexMethod:=''
      else
        lDef.IndexMethod:=LowerCase(lInfo.FIndexType);
      if lInfo.FPrimary then
        lDef.ConstraintName:='PRIMARY'
      else if (lInfo.FUnique and lInfo.FPlainColumns) or (lForeignKeys.IndexOf(lInfo.FIndexName)<>-1) then
        lDef.ConstraintName:=lInfo.FIndexName
      else
        lDef.ConstraintName:='';
      if WithComments then
        lDef.Comment:=lInfo.FComment;
      Inc(Result);
      end;
  finally
    FreeIndexInfo(lList);
    lList.Free;
    lForeignKeys.Free;
  end;
end;


// Referential action for an UPDATE_RULE or DELETE_RULE value.
function MySQLForeignKeyAction(const aRule : String) : TDDForeignKeyAction;

begin
  case UpperCase(aRule) of
    'RESTRICT' : Result:=faRestrict;
    'CASCADE' : Result:=faCascade;
    'SET NULL' : Result:=faSetNull;
    'SET DEFAULT' : Result:=faSetDefault;
  else
    Result:=faNoAction;
  end;
end;


function TSQLDBMySQLDDEngine.ImportForeignKeys(aTable: TDDTableDef): Integer;

Var
  lQuery : TSQLQuery;
  lSchema,lName : String;
  lKey : TDDForeignKeyDef;

begin
  Result:=0;
  if not HasInformationSchema then
    Exit;
  lSchema:=TableSchema(aTable);
  lQuery:=OpenQuery('SELECT rc.CONSTRAINT_NAME AS cname, rc.UPDATE_RULE AS updrule, rc.DELETE_RULE AS delrule,'
    +' rc.MATCH_OPTION AS matchopt, k.COLUMN_NAME AS colname, k.REFERENCED_TABLE_SCHEMA AS refschema,'
    +' k.REFERENCED_TABLE_NAME AS reftable, k.REFERENCED_COLUMN_NAME AS refcol'
    +' FROM information_schema.REFERENTIAL_CONSTRAINTS rc'
    +' JOIN information_schema.KEY_COLUMN_USAGE k ON k.CONSTRAINT_SCHEMA = rc.CONSTRAINT_SCHEMA'
    +' AND k.CONSTRAINT_NAME = rc.CONSTRAINT_NAME AND k.TABLE_NAME = rc.TABLE_NAME'
    +' WHERE rc.CONSTRAINT_SCHEMA = :tschema AND rc.TABLE_NAME = :tname'
    +' ORDER BY rc.CONSTRAINT_NAME, k.ORDINAL_POSITION',[lSchema,aTable.TableName]);
  try
    lKey:=Nil;
    While not lQuery.EOF do
      begin
      lName:=lQuery.FieldByName('cname').AsString;
      if (lKey=Nil) or (lKey.KeyName<>lName) then
        begin
        lKey:=aTable.ForeignKeys.FindForeignKey(lName);
        if lKey=Nil then
          lKey:=aTable.ForeignKeys.AddForeignKey(lName);
        lKey.KeyFields:='';
        lKey.ReferencedFields:='';
        lKey.ReferencesTable:=QualifiedName(lQuery.FieldByName('refschema').AsString,
                                            lQuery.FieldByName('reftable').AsString);
        lKey.OnUpdate:=MySQLForeignKeyAction(lQuery.FieldByName('updrule').AsString);
        lKey.OnDelete:=MySQLForeignKeyAction(lQuery.FieldByName('delrule').AsString);
        if SameText(lQuery.FieldByName('matchopt').AsString,'NONE') then
          lKey.MatchType:=''
        else
          lKey.MatchType:=UpperCase(lQuery.FieldByName('matchopt').AsString);
        lKey.Deferrable:=dfNotDeferrable;
        Inc(Result);
        end;
      if lKey.KeyFields<>'' then
        begin
        lKey.KeyFields:=lKey.KeyFields+';';
        lKey.ReferencedFields:=lKey.ReferencedFields+';';
        end;
      lKey.KeyFields:=lKey.KeyFields+lQuery.FieldByName('colname').AsString;
      lKey.ReferencedFields:=lKey.ReferencedFields+lQuery.FieldByName('refcol').AsString;
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBMySQLDDEngine.ImportCheckConstraints(aTable: TDDTableDef): Integer;

Var
  lQuery : TSQLQuery;
  lSchema,lName : String;
  lCheck : TDDCheckConstraintDef;

begin
  Result:=0;
  if not VersionAtLeast(80016,100222) then
    Exit;
  lSchema:=TableSchema(aTable);
  if FMariaDB then
    lQuery:=OpenQuery('SELECT CONSTRAINT_NAME AS cname, CHECK_CLAUSE AS clause FROM information_schema.CHECK_CONSTRAINTS'
                      +' WHERE CONSTRAINT_SCHEMA = :tschema AND TABLE_NAME = :tname ORDER BY CONSTRAINT_NAME',
                      [lSchema,aTable.TableName])
  else
    lQuery:=OpenQuery('SELECT tc.CONSTRAINT_NAME AS cname, cc.CHECK_CLAUSE AS clause'
                      +' FROM information_schema.TABLE_CONSTRAINTS tc'
                      +' JOIN information_schema.CHECK_CONSTRAINTS cc ON cc.CONSTRAINT_SCHEMA = tc.CONSTRAINT_SCHEMA'
                      +' AND cc.CONSTRAINT_NAME = tc.CONSTRAINT_NAME'
                      +' WHERE tc.TABLE_SCHEMA = :tschema AND tc.TABLE_NAME = :tname AND tc.CONSTRAINT_TYPE = ''CHECK'''
                      +' ORDER BY tc.CONSTRAINT_NAME',[lSchema,aTable.TableName]);
  try
    While not lQuery.EOF do
      begin
      lName:=lQuery.FieldByName('cname').AsString;
      lCheck:=aTable.CheckConstraints.FindCheckConstraint(lName);
      if lCheck=Nil then
        lCheck:=aTable.CheckConstraints.AddCheckConstraint(lName);
      lCheck.Expression:=MySQLCleanExpression(lQuery.FieldByName('clause').AsString);
      Inc(Result);
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBMySQLDDEngine.ImportUniqueConstraints(aTable: TDDTableDef): Integer;

Var
  lSchema : String;
  lList : TList;
  lInfo : TMySQLIndexInfo;
  lIndex : Integer;
  lUnique : TDDUniqueConstraintDef;

begin
  Result:=0;
  if not HasInformationSchema then
    Exit;
  lSchema:=TableSchema(aTable);
  lList:=TList.Create;
  try
    LoadIndexInfo(Self,lSchema,aTable.TableName,lList);
    For lIndex:=0 to lList.Count-1 do
      begin
      lInfo:=TMySQLIndexInfo(lList[lIndex]);
      if lInfo.FPrimary or not (lInfo.FUnique and lInfo.FPlainColumns) then
        Continue;
      lUnique:=aTable.UniqueConstraints.FindUniqueConstraint(lInfo.FIndexName);
      if lUnique=Nil then
        lUnique:=aTable.UniqueConstraints.AddUniqueConstraint(lInfo.FIndexName);
      lUnique.Fields:=lInfo.FFields;
      Inc(Result);
      end;
  finally
    FreeIndexInfo(lList);
    lList.Free;
  end;
end;


function TSQLDBMySQLDDEngine.GetViewList(aList: TStrings): Integer;

begin
  Result:=0;
  aList.Clear;
  if not HasInformationSchema then
    Exit;
  Result:=GetQualifiedNameList('SELECT TABLE_SCHEMA, TABLE_NAME FROM information_schema.VIEWS WHERE 1 = 1'
                               +SchemaCondition('TABLE_SCHEMA')
                               +' ORDER BY CASE WHEN TABLE_SCHEMA = DATABASE() THEN 0 ELSE 1 END, TABLE_SCHEMA, TABLE_NAME',
                               aList);
end;


function TSQLDBMySQLDDEngine.ImportViews(aViews: TDDViewDefs; aList: TStrings; aUpdateExisting: Boolean): Integer;

Var
  lQuery : TSQLQuery;
  lIndex,lCol : Integer;
  lSchema,lName,lColumns,lCollation : String;
  lView : TDDViewDef;
  lDummy : Boolean;

begin
  Result:=0;
  if not HasInformationSchema then
    Exit;
  StampDictionary(aViews.DataDictionary);
  For lIndex:=0 to aList.Count-1 do
    begin
    SplitName(aList[lIndex],lSchema,lName);
    lView:=aViews.FindView(aList[lIndex]);
    if Assigned(lView) and not aUpdateExisting then
      Continue;
    lQuery:=OpenQuery('SELECT v.VIEW_DEFINITION AS vdef, v.CHECK_OPTION AS vcheck, s.DEFAULT_COLLATION_NAME AS scoll'
                      +' FROM information_schema.VIEWS v'
                      +' JOIN information_schema.SCHEMATA s ON s.SCHEMA_NAME = v.TABLE_SCHEMA'
                      +' WHERE v.TABLE_SCHEMA = :vschema AND v.TABLE_NAME = :vname',[lSchema,lName]);
    try
      if lQuery.EOF then
        Continue;
      if lView=Nil then
        lView:=aViews.AddView(QualifiedName(lSchema,lName));
      if lSchema=FDatabase then
        lView.SchemaName:=''
      else
        lView.SchemaName:=lSchema;
      lView.Source:=Trim(RemoveQualifier(lQuery.FieldByName('vdef').AsString,FDatabase));
      case UpperCase(lQuery.FieldByName('vcheck').AsString) of
        'LOCAL' : lView.CheckOption:=vcLocal;
        'CASCADED' : lView.CheckOption:=vcCascaded;
      else
        lView.CheckOption:=vcNone;
      end;
      lView.Materialized:=False;
      lView.SourceDialect:=MySQLDialectName;
      lCollation:=lQuery.FieldByName('scoll').AsString;
    finally
      lQuery.Free;
    end;
    lView.Fields.Clear;
    ImportColumns(lSchema,lName,lCollation,lView.Fields,lDummy);
    lColumns:='';
    For lCol:=0 to lView.Fields.Count-1 do
      begin
      if lColumns<>'' then
        lColumns:=lColumns+';';
      lColumns:=lColumns+lView.Fields[lCol].FieldName;
      end;
    lView.ColumnNames:=lColumns;
    Inc(Result);
    end;
end;


function TSQLDBMySQLDDEngine.GetTriggerList(aList: TStrings): Integer;

begin
  Result:=0;
  aList.Clear;
  if not VersionAtLeast(50002,50002) then
    Exit;
  Result:=GetQualifiedNameList('SELECT TRIGGER_SCHEMA, TRIGGER_NAME FROM information_schema.TRIGGERS WHERE 1 = 1'
                               +SchemaCondition('TRIGGER_SCHEMA')
                               +' ORDER BY CASE WHEN TRIGGER_SCHEMA = DATABASE() THEN 0 ELSE 1 END, TRIGGER_SCHEMA,'
                               +' EVENT_OBJECT_TABLE, ACTION_TIMING, EVENT_MANIPULATION, ACTION_ORDER',aList);
end;


function TSQLDBMySQLDDEngine.ImportTriggers(aTriggers: TDDTriggerDefs; aList: TStrings; aUpdateExisting: Boolean): Integer;

Var
  lQuery : TSQLQuery;
  lIndex : Integer;
  lSchema,lName,lTable : String;
  lTrigger : TDDTriggerDef;

begin
  Result:=0;
  if not VersionAtLeast(50002,50002) then
    Exit;
  StampDictionary(aTriggers.DataDictionary);
  For lIndex:=0 to aList.Count-1 do
    begin
    SplitName(aList[lIndex],lSchema,lName);
    lQuery:=OpenQuery('SELECT EVENT_MANIPULATION AS tevent, EVENT_OBJECT_SCHEMA AS tschema, EVENT_OBJECT_TABLE AS ttable,'
                      +' ACTION_ORDER AS torder, ACTION_STATEMENT AS tbody, ACTION_TIMING AS ttiming'
                      +' FROM information_schema.TRIGGERS WHERE TRIGGER_SCHEMA = :sname AND TRIGGER_NAME = :tname',
                      [lSchema,lName]);
    try
      if lQuery.EOF then
        Continue;
      lTable:=QualifiedName(lQuery.FieldByName('tschema').AsString,lQuery.FieldByName('ttable').AsString);
      lTrigger:=aTriggers.FindTrigger(lName,lTable);
      if Assigned(lTrigger) and not aUpdateExisting then
        Continue;
      if lTrigger=Nil then
        lTrigger:=aTriggers.AddTrigger(lName,lTable);
      if SameText(lQuery.FieldByName('ttiming').AsString,'AFTER') then
        lTrigger.Timing:=trAfter
      else
        lTrigger.Timing:=trBefore;
      case UpperCase(lQuery.FieldByName('tevent').AsString) of
        'UPDATE' : lTrigger.Events:=[teUpdate];
        'DELETE' : lTrigger.Events:=[teDelete];
      else
        lTrigger.Events:=[teInsert];
      end;
      lTrigger.Position:=lQuery.FieldByName('torder').AsInteger;
      lTrigger.ForEachRow:=True;
      lTrigger.Active:=True;
      lTrigger.WhenClause:='';
      lTrigger.UpdateFields:='';
      lTrigger.Body:=lQuery.FieldByName('tbody').AsString;
      lTrigger.SourceDialect:=MySQLDialectName;
      Inc(Result);
    finally
      lQuery.Free;
    end;
    end;
end;


function TSQLDBMySQLDDEngine.GetProcedureList(aList: TStrings): Integer;

Var
  lIndex : Integer;

begin
  Result:=0;
  aList.Clear;
  if not HasInformationSchema then
    Exit;
  GetQualifiedNameList('SELECT ROUTINE_SCHEMA, ROUTINE_NAME FROM information_schema.ROUTINES'
                       +' WHERE ROUTINE_TYPE IN (''PROCEDURE'',''FUNCTION'')'+SchemaCondition('ROUTINE_SCHEMA')
                       +' ORDER BY CASE WHEN ROUTINE_SCHEMA = DATABASE() THEN 0 ELSE 1 END, ROUTINE_SCHEMA, ROUTINE_NAME',
                       aList);
  For lIndex:=aList.Count-1 downto 1 do
    if aList[lIndex]=aList[lIndex-1] then
      aList.Delete(lIndex);
  Result:=aList.Count;
end;


procedure TSQLDBMySQLDDEngine.ImportParams(const aSchema, aName, aKind: String; aProc: TDDProcedureDef);

Var
  lQuery : TSQLQuery;
  lParam : TDDProcedureParamDef;
  lSize,lPrecision : Integer;

begin
  aProc.Params.Clear;
  if not VersionAtLeast(50500,50500) then
    Exit;
  lQuery:=OpenQuery('SELECT PARAMETER_MODE AS pmode, PARAMETER_NAME AS pname, DTD_IDENTIFIER AS ptype'
                    +' FROM information_schema.PARAMETERS'
                    +' WHERE SPECIFIC_SCHEMA = :pschema AND SPECIFIC_NAME = :pname AND ROUTINE_TYPE = :pkind'
                    +' AND ORDINAL_POSITION > 0 ORDER BY ORDINAL_POSITION',[aSchema,aName,aKind]);
  try
    While not lQuery.EOF do
      begin
      lParam:=aProc.Params.AddParam(lQuery.FieldByName('pname').AsString);
      case UpperCase(lQuery.FieldByName('pmode').AsString) of
        'OUT' : lParam.Direction:=pdOut;
        'INOUT' : lParam.Direction:=pdInOut;
      else
        lParam.Direction:=pdIn;
      end;
      lParam.DBTypeName:=lQuery.FieldByName('ptype').AsString;
      lParam.FieldType:=MySQLNativeTypeToFieldType(lParam.DBTypeName,lSize,lPrecision);
      lParam.Size:=lSize;
      lParam.Precision:=lPrecision;
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBMySQLDDEngine.ImportProcedures(aProcedures: TDDProcedureDefs; aList: TStrings;
  aUpdateExisting: Boolean): Integer;

Var
  lQuery : TSQLQuery;
  lIndex,lItem : Integer;
  lSchema,lName,lQualified,lKind,lAccess,lStoredSchema : String;
  lProc : TDDProcedureDef;
  lSize,lPrecision : Integer;

begin
  Result:=0;
  if not HasInformationSchema then
    Exit;
  StampDictionary(aProcedures.DataDictionary);
  For lIndex:=0 to aList.Count-1 do
    begin
    SplitName(aList[lIndex],lSchema,lName);
    lQualified:=QualifiedName(lSchema,lName);
    if lSchema=FDatabase then
      lStoredSchema:=''
    else
      lStoredSchema:=lSchema;
    if aProcedures.FindProcedure(lQualified)<>Nil then
      begin
      if not aUpdateExisting then
        Continue;
      For lItem:=aProcedures.Count-1 downto 0 do
        if SameText(aProcedures[lItem].ProcedureName,lName) and SameText(aProcedures[lItem].SchemaName,lStoredSchema) then
          aProcedures[lItem].Free;
      end;
    lQuery:=OpenQuery('SELECT ROUTINE_TYPE AS rtype, DTD_IDENTIFIER AS rreturn, ROUTINE_DEFINITION AS rbody,'
                      +' IS_DETERMINISTIC AS rdet, SQL_DATA_ACCESS AS raccess, SECURITY_TYPE AS rsecurity,'
                      +' ROUTINE_COMMENT AS rcomment FROM information_schema.ROUTINES'
                      +' WHERE ROUTINE_SCHEMA = :rschema AND ROUTINE_NAME = :rname'
                      +' AND ROUTINE_TYPE IN (''PROCEDURE'',''FUNCTION'') ORDER BY ROUTINE_TYPE DESC',[lSchema,lName]);
    try
      While not lQuery.EOF do
        begin
        lKind:=UpperCase(lQuery.FieldByName('rtype').AsString);
        lProc:=aProcedures.AddProcedure(lQualified,True);
        lProc.SchemaName:=lStoredSchema;
        if lKind='FUNCTION' then
          begin
          lProc.Kind:=pkFunction;
          lProc.ReturnType:=lQuery.FieldByName('rreturn').AsString;
          lProc.ReturnFieldType:=MySQLNativeTypeToFieldType(lProc.ReturnType,lSize,lPrecision);
          end
        else
          begin
          lProc.Kind:=pkProcedure;
          lProc.ReturnType:='';
          lProc.ReturnFieldType:=ftUnknown;
          end;
        lProc.Language:='';
        lProc.Deterministic:=SameText(lQuery.FieldByName('rdet').AsString,'YES');
        lAccess:=UpperCase(lQuery.FieldByName('raccess').AsString);
        if lAccess='NO SQL' then
          lProc.DataAccess:=dacNoSQL
        else if lAccess='READS SQL DATA' then
          lProc.DataAccess:=dacReadsSQLData
        else if lAccess='MODIFIES SQL DATA' then
          lProc.DataAccess:=dacModifiesSQLData
        else
          lProc.DataAccess:=dacDefault;
        if SameText(lQuery.FieldByName('rsecurity').AsString,'INVOKER') then
          lProc.SQLSecurity:=sqsInvoker
        else
          lProc.SQLSecurity:=sqsDefault;
        lProc.Body:=lQuery.FieldByName('rbody').AsString;
        lProc.SourceDialect:=MySQLDialectName;
        if WithComments then
          lProc.Comment:=lQuery.FieldByName('rcomment').AsString;
        ImportParams(lSchema,lName,lKind,lProc);
        Inc(Result);
        lQuery.Next;
        end;
    finally
      lQuery.Free;
    end;
    end;
end;


function TSQLDBMySQLDDEngine.GetPrivilegeTablesReadable: Boolean;

Var
  lQuery : TSQLQuery;

begin
  CheckServerInfo;
  if FPrivilegeTables=0 then
    begin
    FPrivilegeTables:=-1;
    try
      lQuery:=OpenQuery('SELECT COUNT(*) FROM mysql.user u, mysql.tables_priv t, mysql.procs_priv p WHERE 1 = 0',[]);
      lQuery.Free;
      FPrivilegeTables:=1;
    except
      on E : EDatabaseError do
        FPrivilegeTables:=-1;
    end;
    end;
  Result:=FPrivilegeTables=1;
end;


function TSQLDBMySQLDDEngine.GetRoleList(aList: TStrings): Integer;

Var
  lQuery : TSQLQuery;
  lSQL : String;

begin
  aList.Clear;
  Result:=0;
  if not VersionAtLeast(80000,100005) then
    Exit;
  if PrivilegeTablesReadable then
    begin
    if FMariaDB then
      lSQL:='SELECT User AS rname FROM mysql.user WHERE is_role = ''Y'' ORDER BY User'
    else
      lSQL:='SELECT User AS rname FROM mysql.user WHERE account_locked = ''Y'' AND password_expired = ''Y'''
            +' AND authentication_string = '''' AND Host = ''%'' ORDER BY User';
    end
  else if not FMariaDB and VersionAtLeast(80019,0) then
    lSQL:='SELECT DISTINCT ROLE_NAME AS rname FROM information_schema.APPLICABLE_ROLES ORDER BY ROLE_NAME'
  else
    Exit;
  lQuery:=OpenQuery(lSQL,[]);
  try
    While not lQuery.EOF do
      begin
      aList.Add(lQuery.FieldByName('rname').AsString);
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
  Result:=aList.Count;
end;


function TSQLDBMySQLDDEngine.ImportRoles(aRoles: TDDRoleDefs; aList: TStrings; aUpdateExisting: Boolean): Integer;

Var
  lIndex : Integer;

begin
  Result:=0;
  For lIndex:=0 to aList.Count-1 do
    if aRoles.FindRole(aList[lIndex])=Nil then
      begin
      aRoles.AddRole(aList[lIndex]);
      Inc(Result);
      end
    else if aUpdateExisting then
      Inc(Result);
end;


// Grantee name: the user name, followed by @host unless the host is %.
function GranteeName(const aUser, aHost : String) : String;

begin
  if (aHost='%') or (aHost='') then
    Result:=aUser
  else
    Result:=aUser+'@'+aHost;
end;


// Privileges of a comma-separated mysql privilege set such as 'Select,Insert,Grant'.
function PrivilegeSet(const aPrivileges : String; out aGrantOption : Boolean) : TDDGrantPrivileges;

Var
  lList : TStringList;
  lIndex : Integer;

begin
  Result:=[];
  aGrantOption:=False;
  lList:=TStringList.Create;
  try
    lList.StrictDelimiter:=True;
    lList.CommaText:=aPrivileges;
    For lIndex:=0 to lList.Count-1 do
      case LowerCase(Trim(lList[lIndex])) of
        'select' : Include(Result,gpSelect);
        'insert' : Include(Result,gpInsert);
        'update' : Include(Result,gpUpdate);
        'delete' : Include(Result,gpDelete);
        'references' : Include(Result,gpReferences);
        'execute' : Include(Result,gpExecute);
        'trigger' : Include(Result,gpTrigger);
        'create' : Include(Result,gpCreate);
        'alter','alter routine' : Include(Result,gpAlter);
        'drop' : Include(Result,gpDrop);
        'grant' : aGrantOption:=True;
      end;
  finally
    lList.Free;
  end;
end;


procedure TSQLDBMySQLDDEngine.CollectGrants(aGrants: TDDGrantDefs);

Var
  lQuery : TSQLQuery;
  lGrant : TDDGrantDef;
  lUser,lHost,lGrantee,lCurUser,lCurHost : String;
  lPrivileges : TDDGrantPrivileges;
  lGrantOption : Boolean;
  lType : TObjectType;
  lPos : Integer;

  // True if the grantee is the current user.
  function IsCurrentUser : Boolean;

  begin
    Result:=(lUser=lCurUser) and (lHost=lCurHost);
  end;

  // Add a grant unless it is empty.
  procedure AddGrant(aType : TObjectType; const aName, aFields : String);

  begin
    if (lPrivileges=[]) and (aType<>otRoleDef) then
      Exit;
    lGrant:=aGrants.AddGrant(aType,aName,lGrantee);
    lGrant.Privileges:=lPrivileges;
    lGrant.FieldNames:=aFields;
    lGrant.WithGrantOption:=lGrantOption;
  end;

begin
  lPos:=RPos('@',FCurrentUser);
  lCurUser:=Copy(FCurrentUser,1,lPos-1);
  lCurHost:=Copy(FCurrentUser,lPos+1,Length(FCurrentUser)-lPos);
  lQuery:=OpenQuery('SELECT tp.User AS guser, tp.Host AS ghost, tp.Db AS gdb, tp.Table_name AS gname,'
    +' CAST(tp.Table_priv AS CHAR) AS gpriv, t.TABLE_TYPE AS gtype FROM mysql.tables_priv tp'
    +' LEFT JOIN information_schema.TABLES t ON t.TABLE_SCHEMA = tp.Db AND t.TABLE_NAME = tp.Table_name'
    +' WHERE tp.Table_priv <> '''''+SchemaCondition('tp.Db')
    +' ORDER BY tp.Db, tp.Table_name, tp.User, tp.Host',[]);
  try
    While not lQuery.EOF do
      begin
      lUser:=lQuery.FieldByName('guser').AsString;
      lHost:=lQuery.FieldByName('ghost').AsString;
      if not IsCurrentUser then
        begin
        lGrantee:=GranteeName(lUser,lHost);
        lPrivileges:=PrivilegeSet(lQuery.FieldByName('gpriv').AsString,lGrantOption);
        if SameText(lQuery.FieldByName('gtype').AsString,'VIEW') then
          lType:=otViewDef
        else
          lType:=otTable;
        AddGrant(lType,QualifiedName(lQuery.FieldByName('gdb').AsString,lQuery.FieldByName('gname').AsString),'');
        end;
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
  lQuery:=OpenQuery('SELECT User AS guser, Host AS ghost, Db AS gdb, Table_name AS gname,'
    +' CAST(Column_priv AS CHAR) AS gpriv, GROUP_CONCAT(Column_name ORDER BY Column_name SEPARATOR '';'') AS gcols'
    +' FROM mysql.columns_priv WHERE Column_priv <> '''''+SchemaCondition('Db')
    +' GROUP BY User, Host, Db, Table_name, Column_priv ORDER BY Db, Table_name, User, Host',[]);
  try
    While not lQuery.EOF do
      begin
      lUser:=lQuery.FieldByName('guser').AsString;
      lHost:=lQuery.FieldByName('ghost').AsString;
      if not IsCurrentUser then
        begin
        lGrantee:=GranteeName(lUser,lHost);
        lPrivileges:=PrivilegeSet(lQuery.FieldByName('gpriv').AsString,lGrantOption);
        AddGrant(otTable,QualifiedName(lQuery.FieldByName('gdb').AsString,lQuery.FieldByName('gname').AsString),
                 lQuery.FieldByName('gcols').AsString);
        end;
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
  lQuery:=OpenQuery('SELECT User AS guser, Host AS ghost, Db AS gdb, Routine_name AS gname,'
    +' CAST(Proc_priv AS CHAR) AS gpriv FROM mysql.procs_priv WHERE Proc_priv <> '''''+SchemaCondition('Db')
    +' ORDER BY Db, Routine_name, User, Host',[]);
  try
    While not lQuery.EOF do
      begin
      lUser:=lQuery.FieldByName('guser').AsString;
      lHost:=lQuery.FieldByName('ghost').AsString;
      if not IsCurrentUser then
        begin
        lGrantee:=GranteeName(lUser,lHost);
        lPrivileges:=PrivilegeSet(lQuery.FieldByName('gpriv').AsString,lGrantOption);
        AddGrant(otProcedureDef,QualifiedName(lQuery.FieldByName('gdb').AsString,lQuery.FieldByName('gname').AsString),'');
        end;
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
  lQuery:=OpenQuery('SELECT User AS guser, Host AS ghost, Db AS gdb, CONCAT_WS('','','
    +' IF(Select_priv = ''Y'', ''Select'', NULL), IF(Insert_priv = ''Y'', ''Insert'', NULL),'
    +' IF(Update_priv = ''Y'', ''Update'', NULL), IF(Delete_priv = ''Y'', ''Delete'', NULL),'
    +' IF(Create_priv = ''Y'', ''Create'', NULL), IF(Drop_priv = ''Y'', ''Drop'', NULL),'
    +' IF(Alter_priv = ''Y'', ''Alter'', NULL), IF(References_priv = ''Y'', ''References'', NULL),'
    +' IF(Execute_priv = ''Y'', ''Execute'', NULL), IF(Trigger_priv = ''Y'', ''Trigger'', NULL),'
    +' IF(Grant_priv = ''Y'', ''Grant'', NULL)) AS gpriv FROM mysql.db'
    +' WHERE Db <> DATABASE() AND Db NOT LIKE ''%\%%'''+SchemaCondition('Db')
    +' ORDER BY Db, User, Host',[]);
  try
    While not lQuery.EOF do
      begin
      lUser:=lQuery.FieldByName('guser').AsString;
      lHost:=lQuery.FieldByName('ghost').AsString;
      if not IsCurrentUser then
        begin
        lGrantee:=GranteeName(lUser,lHost);
        lPrivileges:=PrivilegeSet(lQuery.FieldByName('gpriv').AsString,lGrantOption);
        AddGrant(otSchemaDef,lQuery.FieldByName('gdb').AsString,'');
        end;
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
  if FMariaDB then
    lQuery:=OpenQuery('SELECT User AS guser, Host AS ghost, Role AS grole, Admin_option AS gadmin'
                      +' FROM mysql.roles_mapping ORDER BY Role, User, Host',[])
  else
    lQuery:=OpenQuery('SELECT TO_USER AS guser, TO_HOST AS ghost, FROM_USER AS grole, WITH_ADMIN_OPTION AS gadmin'
                      +' FROM mysql.role_edges ORDER BY FROM_USER, TO_USER, TO_HOST',[]);
  try
    While not lQuery.EOF do
      begin
      lUser:=lQuery.FieldByName('guser').AsString;
      lHost:=lQuery.FieldByName('ghost').AsString;
      if not IsCurrentUser then
        begin
        lGrantee:=GranteeName(lUser,lHost);
        lPrivileges:=[];
        lGrantOption:=SameText(lQuery.FieldByName('gadmin').AsString,'Y');
        AddGrant(otRoleDef,lQuery.FieldByName('grole').AsString,'');
        end;
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBMySQLDDEngine.ImportGrants(aGrants: TDDGrantDefs; aList: TStrings; aUpdateExisting: Boolean): Integer;

Var
  lCount,lIndex : Integer;

begin
  Result:=0;
  if not (HasInformationSchema and PrivilegeTablesReadable) then
    Exit;
  lCount:=aGrants.Count;
  CollectGrants(aGrants);
  if Assigned(aList) and (aList.Count>0) then
    For lIndex:=aGrants.Count-1 downto lCount do
      if aList.IndexOf(aGrants[lIndex].ObjectName)=-1 then
        aGrants[lIndex].Free;
  Result:=aGrants.Count-lCount;
end;


function TSQLDBMySQLDDEngine.GetSchemaList(aList: TStrings): Integer;

Var
  lQuery : TSQLQuery;
  lCondition : String;

begin
  aList.Clear;
  Result:=0;
  if not HasInformationSchema or FDefaultSchemaOnly then
    Exit;
  if ioSystemObjects in ImportOptions then
    lCondition:=''
  else
    lCondition:=' WHERE SCHEMA_NAME <> DATABASE() AND SCHEMA_NAME NOT IN ('+SystemSchemas+')';
  lQuery:=OpenQuery('SELECT SCHEMA_NAME AS sname FROM information_schema.SCHEMATA'+lCondition+' ORDER BY SCHEMA_NAME',[]);
  try
    While not lQuery.EOF do
      begin
      aList.Add(lQuery.FieldByName('sname').AsString);
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
  Result:=aList.Count;
end;


function TSQLDBMySQLDDEngine.ImportSchemas(aSchemas: TDDSchemaDefs; aList: TStrings; aUpdateExisting: Boolean): Integer;

Var
  lIndex : Integer;

begin
  Result:=0;
  StampDictionary(aSchemas.DataDictionary);
  For lIndex:=0 to aList.Count-1 do
    if aSchemas.FindSchema(aList[lIndex])=Nil then
      begin
      aSchemas.AddSchema(aList[lIndex]);
      Inc(Result);
      end
    else if aUpdateExisting then
      Inc(Result);
end;


initialization
  RegisterSQLDialect(MySQLDialectName,TFPDDMySQLSQLEngine);
finalization
  UnRegisterSQLDialect(MySQLDialectName);
end.
