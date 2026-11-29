{
    This file is part of the Free Pascal run time library.
    Copyright (c) 2007 by Michael Van Canneyt, member of the
    Free Pascal development team

    Firebird/Interbase Data Dictionary Engine Implementation.

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit FPDDFB;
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

  { TFPDDFBSQLEngine }

  TFPDDFBSQLEngine = Class(TFPDDSQLEngine)
  Private
    function UseNativeType(aDD : TFPDataDictionary; aFieldType : TFieldType; const aDBTypeName : String) : Boolean;
    function TypeDeclaration(aFieldType : TFieldType; aSize, aPrecision : Integer; const aDBTypeName, aCharacterSet : String;
      aDD : TFPDataDictionary) : String;
    function ForeignKeyActionSQL(aAction : TDDForeignKeyAction) : String;
    function GrantObjectSQL(aGrant : TDDGrantDef) : String;
    function GranteeSQL(aGrant : TDDGrantDef) : String;
    function GrantPrivilegeList(aGrant : TDDGrantDef) : String;
    function ProcedureParamSQL(aParam : TDDProcedureParamDef) : String;
    function BodySQL(const aBody : String) : String;
    function StoredName(const aName : String) : String;
    function SequenceKeyword : String;
  Protected
    // True: tables and fields can have comments
    Function GetSupportsComments : Boolean; override;
    // True if indexes can be created on an expression
    Function GetSupportsExpressionIndexes : Boolean; override;
    Procedure FillReservedWords(AList : TStrings); override;
    Function GetCanAlterNullability : Boolean; override;
    Function GetSupportsTransactionalDDL : Boolean; override;
    Function GetSupportsIdentity : Boolean; override;
    Function GetSupportsSchemas : Boolean; override;
    Function GetNeedsSetTerm : Boolean; override;
    Function GetMaxIdentifierLength : Integer; override;
    Function GetSupportsDomains : Boolean; override;
    Function GetSupportsEnumTypes : Boolean; override;
    Function ObjectTypeSQL(AObjectType : TObjectType) : String; override;
    Function FieldNameString(FD : TDDFieldDef) : string; override;
    Function TableNameString(TD : TDDTableDef) : string; override;
    Function FieldCheckString(FD : TDDFieldDef) : String; override;
    Function FieldDeclarationString(FD : TDDFieldDef) : String; override;
  Public
    // Declaration of portable type ft in the dialect
    Function FieldTypeString(ft : TFieldType; ASize,APrecision : Integer) : String; override;
    // Firebird
    Class Function DialectName : String; override;
    // Portable type of a Firebird type declaration, including BLOB sub-types, INT128 and DECFLOAT
    Function NativeTypeToFieldType(const ADBTypeName : String; out ASize, APrecision : Integer) : TFieldType; override;
    // CREATE [UNIQUE] [DESCENDING] INDEX, COMPUTED BY for expression indexes, WHERE on Firebird 5
    Function CreateIndexSQL(Index : TDDIndexDef) : String; override;
    // ALTER TABLE ... ADD CONSTRAINT ... FOREIGN KEY with ON DELETE and ON UPDATE actions
    Function CreateForeignKeySQL(ForeignKey : TDDForeignKeyDef) : String; override;
    // CREATE GENERATOR before Firebird 3, CREATE SEQUENCE with start value and increment from 3 on
    Function CreateSequenceSQL(Sequence : TDDSequenceDef) : String; override;
    // CREATE DOMAIN with character set, default, NOT NULL, check and collation
    Function CreateDomainSQL(Domain : TDDDomainDef) : String; override;
    // ALTER TABLE ... ADD CONSTRAINT ... CHECK
    Function CreateCheckConstraintSQL(ACheck : TDDCheckConstraintDef) : String; override;
    // ALTER TABLE ... ADD CONSTRAINT ... UNIQUE
    Function CreateUniqueConstraintSQL(AUnique : TDDUniqueConstraintDef) : String; override;
    // CREATE OR ALTER VIEW
    Function CreateViewSQL(AView : TDDViewDef) : String; override;
    // CREATE OR ALTER TRIGGER for table, database and DDL triggers
    Function CreateTriggerSQL(ATrigger : TDDTriggerDef) : String; override;
    // CREATE OR ALTER PROCEDURE, or CREATE OR ALTER FUNCTION for functions
    Function CreateProcedureSQL(AProc : TDDProcedureDef) : String; override;
    // CREATE EXCEPTION with its message
    Function CreateExceptionSQL(AException : TDDExceptionDef) : String; override;
    // Empty: Firebird has no schemas
    Function CreateSchemaSQL(ASchema : TDDSchemaDef) : String; override;
    // Domain for enum and alias types, empty for composite types
    Function CreateUserTypeSQL(AUserType : TDDUserTypeDef) : String; override;
    // COMMENT ON; empty for constraints, IS NULL for an empty comment
    Function CreateCommentSQL(AObjectType : TObjectType; const AObjectName, AComment : String) : String; override;
    // GRANT, with the grantee kind (ROLE, PROCEDURE, ...) looked up in the dictionary
    Function CreateGrantSQL(AGrant : TDDGrantDef) : String; override;
    // REVOKE, with the grantee kind looked up in the dictionary
    Function RevokeGrantSQL(AGrant : TDDGrantDef) : String; override;
    // DROP GENERATOR before Firebird 3, DROP SEQUENCE from 3 on
    Function DropSequenceSQL(ASequence : TDDSequenceDef) : String; override;
    // DROP EXCEPTION
    Function DropExceptionSQL(AException : TDDExceptionDef) : String; override;
    // Empty: Firebird has no schemas
    Function DropSchemaSQL(ASchema : TDDSchemaDef) : String; override;
    // ALTER TABLE ... ADD with the Firebird field declaration
    Function AddFieldSQL(AField : TDDFieldDef) : String; override;
    // ALTER TABLE ... ALTER COLUMN ... TYPE
    Function AlterFieldTypeSQL(AField : TDDFieldDef) : String; override;
    // SET/DROP NOT NULL from Firebird 3 on, an update of RDB$RELATION_FIELDS before
    Function AlterFieldNullSQL(AField : TDDFieldDef) : String; override;
    // ALTER TABLE ... ALTER COLUMN ... SET DEFAULT or DROP DEFAULT
    Function AlterFieldDefaultSQL(AField : TDDFieldDef) : String; override;
    // ALTER TABLE ... ALTER COLUMN ... TO
    Function RenameFieldSQL(AField : TDDFieldDef; const ANewName : String) : String; override;
    // Raises EDataDict: Firebird cannot rename tables
    Function RenameTableSQL(ATable : TDDTableDef; const ANewName : String) : String; override;
    // Set the current value of the sequence to AValue; the next value is AValue+Increment
    Function SetSequenceValueSQL(ASequence : TDDSequenceDef; AValue : Int64) : String; override;
    // Name of the generator that feeds an identity field on Firebird 2.5
    Function IdentityGeneratorName(AField : TDDFieldDef) : String;
    // Name of the trigger that fills an identity field on Firebird 2.5
    Function IdentityTriggerName(AField : TDDFieldDef) : String;
    // Generator statements in ADDL and trigger in AProcedural emulating an identity field before Firebird 3; nothing on 3 and later
    Procedure CreateIdentitySQLStrings(AField : TDDFieldDef; ADDL, AProcedural : TStrings);
    // Identity emulation of the fields of ATable before Firebird 3
    Procedure CreateTableExtraSQLStrings(ATable : TDDTableDef; ADDL, AProcedural : TStrings); override;
  end;

  { TSQLDBFBDDEngine }

  TSQLDBFBDDEngine = Class(TSQLDBDDEngine)
  private
    FInfoConnection : TSQLConnection;
    FServerVersion : String;
    FServerMajor : Integer;
    FServerMinor : Integer;
    FDefaultCharacterSet : String;
    procedure ReadServerInfo;
    function GetServerMajor: Integer;
    function GetServerMinor: Integer;
    function GetDefaultCharacterSet: String;
    procedure SetSourceInfo(aDD : TFPDataDictionary);
    function OpenQuery(const aSQL : String; const aParams : array of String) : TSQLQuery;
    function FillNameList(const aSQL : String; aList : TStrings) : Integer;
    function IndexSegments(const aIndexName : String) : String;
    function SequenceCurrentValue(const aSequenceName : String) : Int64;
    function FieldsSQL : String;
    function ImportRelationFields(const aRelationName : String; aFields : TDDFieldDefs; aIsView : Boolean) : Integer;
    procedure DetectSequenceTriggers(aTable : TDDTableDef);
    function ImportParams(aProc : TDDProcedureDef; aIsFunction : Boolean) : Integer;
  Protected
    // Version of the attached server, read once per connection; empty without a connection
    function GetServerVersion : String; override;
    Function CreateConnection(AConnectString  : String) : TSQLConnection; override;
  Public
    // Disconnect and forget the server information
    Procedure Disconnect; override;
    // Names of the tables, without views; system tables only with ioSystemObjects
    Function GetTableList(List : TStrings) : Integer; override;
    // Import fields, table comment and temporary kind from RDB$RELATION_FIELDS and RDB$FIELDS
    function ImportFields(Table: TDDTableDef): Integer; override;
    // Import indexes, including those that back constraints and expression indexes
    Function ImportIndexes(Table : TDDTableDef) : Integer; override;
    // Import foreign keys with their referential actions; RESTRICT becomes faNoAction
    Function ImportForeignKeys(ATable : TDDTableDef) : Integer; override;
    // Import check constraints from their check triggers
    Function ImportCheckConstraints(ATable : TDDTableDef) : Integer; override;
    // Import unique constraints
    Function ImportUniqueConstraints(ATable : TDDTableDef) : Integer; override;
    // Names of the user generators, without identity generators
    function GetSequenceList(List : TStrings) : integer; override;
    // Import generators with their first value, increment and current value
    Function ImportSequences(Sequences : TDDSequenceDefs; List : TStrings; UpdateExisting : boolean) : Integer; override;
    // Names of the user domains
    function GetDomainList(List : TStrings) : integer; override;
    // Import domains with type, default, check, character set, collation and comment
    Function ImportDomains(Domains : TDDDomainDefs; List : TStrings; UpdateExisting : boolean) : Integer; override;
    // Names of the user views
    Function GetViewList(AList : TStrings) : Integer; override;
    // Import views with source, column names and result columns
    Function ImportViews(AViews : TDDViewDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Names of the user triggers, without check constraint triggers
    Function GetTriggerList(AList : TStrings) : Integer; override;
    // Import table, database and DDL triggers
    Function ImportTriggers(ATriggers : TDDTriggerDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Names of the stored procedures and, from Firebird 3 on, the PSQL functions
    Function GetProcedureList(AList : TStrings) : Integer; override;
    // Import procedures and functions with parameters and body
    Function ImportProcedures(AProcedures : TDDProcedureDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Names of the exceptions
    Function GetExceptionList(AList : TStrings) : Integer; override;
    // Import exceptions with their message
    Function ImportExceptions(AExceptions : TDDExceptionDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Names of the user roles
    Function GetRoleList(AList : TStrings) : Integer; override;
    // Import roles
    Function ImportRoles(ARoles : TDDRoleDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Import the privileges of RDB$USER_PRIVILEGES, without those of object owners
    Function ImportGrants(AGrants : TDDGrantDefs; AList : TStrings; AUpdateExisting : Boolean) : Integer; override;
    // Firebird SQL engine; TargetVersion is the server version when connected
    Function CreateSQLEngine : TFPDDSQLEngine; override;
    // Import of every object kind Firebird has; no schemas or user types
    Class function EngineCapabilities : TFPDDEngineCapabilities; override;
    // Firebird
    Class function SQLDialect : String; override;
    // Description of the engine
    Class function Description : string; override;
    // Database type name
    Class function DBType : String; override;
    // Major engine version of the connected server
    Property ServerMajor : Integer Read GetServerMajor;
    // Minor engine version of the connected server
    Property ServerMinor : Integer Read GetServerMinor;
    // Default character set of the connected database
    Property DefaultCharacterSet : String Read GetDefaultCharacterSet;
  end;

  // Backwards compatibility
  TSQLDBIBDDEngine = TSQLDBFBDDEngine;


// Register TSQLDBFBDDEngine as dictionary engine
Procedure RegisterFBDDEngine;
// Remove the registration of TSQLDBFBDDEngine
Procedure UnRegisterFBDDEngine;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses Data.SqlDb.Ib;
{$ELSE FPC_DOTTEDUNITS}
uses ibconnection;
{$ENDIF FPC_DOTTEDUNITS}

Const
  SFirebird = 'Firebird';

Resourcestring
  SErrFBNoRenameTable = 'Firebird cannot rename table "%s"';

Type
  // Portable and native type of a Firebird field or parameter.
  TFBTypeInfo = record
    FieldType : TFieldType;
    Size : Integer;
    Precision : Integer;
    DBTypeName : String;
  end;

Procedure RegisterFBDDEngine;

begin
  RegisterDictionaryEngine(TSQLDBFBDDEngine);
end;


Procedure UnRegisterFBDDEngine;

begin
  UnRegisterDictionaryEngine(TSQLDBFBDDEngine);
end;


// Index of the parenthesis closing the one at aStart, skipping quoted text; 0 if unbalanced.
function MatchingParen(const aText : String; aStart : Integer) : Integer;

var
  lDepth, lIndex : Integer;
  lQuote : Char;

begin
  Result:=0;
  lDepth:=0;
  lQuote:=#0;
  lIndex:=aStart;
  While lIndex<=Length(aText) do
    begin
    if lQuote<>#0 then
      begin
      if aText[lIndex]=lQuote then
        lQuote:=#0;
      end
    else
      case aText[lIndex] of
        '''','"' : lQuote:=aText[lIndex];
        '(' : Inc(lDepth);
        ')' :
          begin
          Dec(lDepth);
          if lDepth=0 then
            Exit(lIndex);
          end;
      end;
    Inc(lIndex);
    end;
end;


// aText without the parentheses enclosing all of it.
function StripOuterParens(const aText : String) : String;

begin
  Result:=Trim(aText);
  While (Length(Result)>1) and (Result[1]='(') and (MatchingParen(Result,1)=Length(Result)) do
    Result:=Trim(Copy(Result,2,Length(Result)-2));
end;


// aText enclosed in parentheses unless they already enclose all of it.
function ParenthesizedSQL(const aText : String) : String;

begin
  Result:=Trim(aText);
  if (Result='') or (Result[1]<>'(') or (MatchingParen(Result,1)<>Length(Result)) then
    Result:='('+Result+')';
end;


// aText without a leading keyword, e.g. DEFAULT or CHECK.
function StripKeyword(const aText, aKeyword : String) : String;

var
  lLen : Integer;

begin
  Result:=Trim(aText);
  lLen:=Length(aKeyword);
  if (Length(Result)>lLen) and SameText(Copy(Result,1,lLen),aKeyword) and (Result[lLen+1] in [' ',#9,#10,#13,'(']) then
    Result:=Trim(Copy(Result,lLen+1,Length(Result)-lLen));
end;


// Default value from an RDB$DEFAULT_SOURCE text.
function StripDefault(const aText : String) : String;

begin
  Result:=StripKeyword(aText,'DEFAULT');
  if (Result<>'') and (Result[1]='=') then
    Result:=Trim(Copy(Result,2,Length(Result)-1));
end;


// Check expression from an RDB$VALIDATION_SOURCE or check trigger text.
function StripCheck(const aText : String) : String;

begin
  Result:=StripOuterParens(StripKeyword(aText,'CHECK'));
end;


// Body text from an RDB$TRIGGER_SOURCE text.
function StripAs(const aText : String) : String;

begin
  Result:=StripKeyword(aText,'AS');
end;


// Portable and native type from the type columns of RDB$FIELDS.
function DecodeFBType(aType, aSubType, aScale, aPrecision, aLength, aCharLength, aBytesPerChar : Integer;
  const aCharacterSet : String) : TFBTypeInfo;

var
  lNumericName : String;

begin
  Result.FieldType:=ftUnknown;
  Result.Size:=0;
  Result.Precision:=0;
  Result.DBTypeName:='';
  if (aType in [7,8,16,26]) and ((aSubType in [1,2]) or (aScale<0)) then
    begin
    if aPrecision=0 then
      case aType of
        7 : aPrecision:=4;
        8 : aPrecision:=9;
        16 : aPrecision:=18;
      else
        aPrecision:=38;
      end;
    if (aType=26) or (aPrecision>18) then
      Result.FieldType:=ftFMTBcd
    else
      Result.FieldType:=ftBCD;
    Result.Size:=-aScale;
    Result.Precision:=aPrecision;
    if aSubType=2 then
      lNumericName:='DECIMAL'
    else
      lNumericName:='NUMERIC';
    Result.DBTypeName:=Format('%s(%d,%d)',[lNumericName,aPrecision,-aScale]);
    Exit;
    end;
  if (aType in [14,37,40]) then
    begin
    if aCharLength>0 then
      Result.Size:=aCharLength
    else if aBytesPerChar>0 then
      Result.Size:=aLength div aBytesPerChar
    else
      Result.Size:=aLength;
    end;
  case aType of
    7 :
      begin
      Result.FieldType:=ftSmallint;
      Result.DBTypeName:='SMALLINT';
      end;
    8 :
      begin
      Result.FieldType:=ftInteger;
      Result.DBTypeName:='INTEGER';
      end;
    9,16 :
      begin
      Result.FieldType:=ftLargeint;
      Result.DBTypeName:='BIGINT';
      end;
    26 :
      begin
      Result.FieldType:=ftFMTBcd;
      Result.Precision:=38;
      Result.DBTypeName:='INT128';
      end;
    10 :
      begin
      Result.FieldType:=ftSingle;
      Result.DBTypeName:='FLOAT';
      end;
    11,27 :
      begin
      Result.FieldType:=ftFloat;
      Result.DBTypeName:='DOUBLE PRECISION';
      end;
    12 :
      begin
      Result.FieldType:=ftDate;
      Result.DBTypeName:='DATE';
      end;
    13 :
      begin
      Result.FieldType:=ftTime;
      Result.DBTypeName:='TIME';
      end;
    28 :
      begin
      Result.FieldType:=ftTime;
      Result.DBTypeName:='TIME WITH TIME ZONE';
      end;
    35 :
      begin
      Result.FieldType:=ftDateTime;
      Result.DBTypeName:='TIMESTAMP';
      end;
    29 :
      begin
      Result.FieldType:=ftDateTime;
      Result.DBTypeName:='TIMESTAMP WITH TIME ZONE';
      end;
    23 :
      begin
      Result.FieldType:=ftBoolean;
      Result.DBTypeName:='BOOLEAN';
      end;
    24,25 :
      begin
      Result.FieldType:=ftFMTBcd;
      if aType=24 then
        Result.Precision:=16
      else
        Result.Precision:=34;
      Result.DBTypeName:=Format('DECFLOAT(%d)',[Result.Precision]);
      end;
    14 :
      begin
      if SameText(aCharacterSet,'OCTETS') then
        Result.FieldType:=ftBytes
      else
        Result.FieldType:=ftFixedChar;
      Result.DBTypeName:=Format('CHAR(%d)',[Result.Size]);
      end;
    37,40 :
      begin
      if SameText(aCharacterSet,'OCTETS') then
        Result.FieldType:=ftVarBytes
      else
        Result.FieldType:=ftString;
      if aType=40 then
        Result.DBTypeName:=Format('CSTRING(%d)',[Result.Size])
      else
        Result.DBTypeName:=Format('VARCHAR(%d)',[Result.Size]);
      end;
    261 :
      case aSubType of
        0 :
          begin
          Result.FieldType:=ftBlob;
          Result.DBTypeName:='BLOB SUB_TYPE BINARY';
          end;
        1 :
          begin
          Result.FieldType:=ftMemo;
          Result.DBTypeName:='BLOB SUB_TYPE TEXT';
          end;
      else
        Result.FieldType:=ftBlob;
        Result.DBTypeName:=Format('BLOB SUB_TYPE %d',[aSubType]);
      end;
  end;
end;


// Type of the current row of a query that selects the RDB$FIELDS type columns under the usual aliases.
function DecodeQueryType(aQuery : TDataSet) : TFBTypeInfo;

begin
  Result:=DecodeFBType(aQuery.FieldByName('FTYPE').AsInteger,aQuery.FieldByName('FSUBTYPE').AsInteger,
    aQuery.FieldByName('FSCALE').AsInteger,aQuery.FieldByName('FPRECISION').AsInteger,
    aQuery.FieldByName('FLENGTH').AsInteger,aQuery.FieldByName('FCHARLENGTH').AsInteger,
    aQuery.FieldByName('FBYTESPERCHAR').AsInteger,Trim(aQuery.FieldByName('FCHARSET').AsString));
end;


// Timing and events of an RDB$TRIGGER_TYPE value; aDatabase is set for database and DDL triggers.
procedure DecodeTriggerType(aType : Int64; out aTiming : TDDTriggerTiming; out aEvents : TDDTriggerEvents;
  out aDatabase : Boolean);

Const
  DBEvents : Array[0..4] of TDDTriggerEvent = (teConnect,teDisconnect,teTransactionStart,
                                              teTransactionCommit,teTransactionRollback);

var
  lBits : Int64;
  lSlot, lCode : Integer;

begin
  aTiming:=trBefore;
  aEvents:=[];
  aDatabase:=(aType and $6000)<>0;
  if (aType and $4000)<>0 then
    begin
    if (aType and 1)=1 then
      aTiming:=trAfter;
    aEvents:=[teDDL];
    end
  else if aDatabase then
    begin
    lCode:=aType-$2000;
    if (lCode>=Low(DBEvents)) and (lCode<=High(DBEvents)) then
      aEvents:=[DBEvents[lCode]];
    end
  else
    begin
    lBits:=aType+1;
    if (lBits and 1)=1 then
      aTiming:=trAfter;
    lBits:=lBits and not Int64(1);
    For lSlot:=1 to 3 do
      begin
      lCode:=(lBits shr (2*lSlot-1)) and 3;
      case lCode of
        1 : Include(aEvents,teInsert);
        2 : Include(aEvents,teUpdate);
        3 : Include(aEvents,teDelete);
      end;
      end;
    end;
end;


// Referential action from an RDB$UPDATE_RULE or RDB$DELETE_RULE value.
function DecodeRule(const aRule : String) : TDDForeignKeyAction;

begin
  case UpperCase(Trim(aRule)) of
    'CASCADE' : Result:=faCascade;
    'SET NULL' : Result:=faSetNull;
    'SET DEFAULT' : Result:=faSetDefault;
  else
    Result:=faNoAction;
  end;
end;


// Add aName to a semicolon-separated list.
procedure AddToList(var aList : String; const aName : String);

begin
  if aList<>'' then
    aList:=aList+';';
  aList:=aList+aName;
end;


// True if aList is nil or empty, or contains aName.
function InNameList(aList : TStrings; const aName : String) : Boolean;

begin
  Result:=(aList=Nil) or (aList.Count=0) or (aList.IndexOf(aName)>=0);
end;


{ ---------------------------------------------------------------------
  TSQLDBFBDDEngine
  ---------------------------------------------------------------------}

function TSQLDBFBDDEngine.CreateConnection(AConnectString: String): TSQLConnection;

begin
  Result:=TIBConnection.Create(Self);
end;


procedure TSQLDBFBDDEngine.Disconnect;

begin
  FInfoConnection:=Nil;
  FServerVersion:='';
  FServerMajor:=0;
  FServerMinor:=0;
  FDefaultCharacterSet:='';
  inherited Disconnect;
end;


class function TSQLDBFBDDEngine.EngineCapabilities: TFPDDEngineCapabilities;

begin
  Result:=[ecImport,ecCreateTable,ecViewTable,ecTableIndexes,ecRunQuery,ecRowsAffected,ecSequences,ecDomains,
           ecForeignKeys,ecChecks,ecUniques,ecViews,ecTriggers,ecProcedures,ecExceptions,ecRoles,ecGrants,
           ecComments,ecIdentity,ecComputed];
end;


class function TSQLDBFBDDEngine.SQLDialect: String;

begin
  Result:=SFirebird;
end;


class function TSQLDBFBDDEngine.Description: string;

begin
  Result:='Firebird/Interbase connection using SQLDB';
end;


class function TSQLDBFBDDEngine.DBType: String;

begin
  Result:='Firebird/Interbase';
end;


procedure TSQLDBFBDDEngine.ReadServerInfo;

var
  lQuery : TSQLQuery;
  lText : String;
  lPos : Integer;

begin
  if (FInfoConnection=Connection) and (FServerVersion<>'') then
    Exit;
  lQuery:=OpenQuery('SELECT RDB$CHARACTER_SET_NAME AS CHARSET FROM RDB$DATABASE',[]);
  try
    FDefaultCharacterSet:=Trim(lQuery.FieldByName('CHARSET').AsString);
  finally
    lQuery.Free;
  end;
  try
    lQuery:=OpenQuery('SELECT RDB$GET_CONTEXT(''SYSTEM'', ''ENGINE_VERSION'') AS VERSION FROM RDB$DATABASE',[]);
    try
      FServerVersion:=Trim(lQuery.FieldByName('VERSION').AsString);
    finally
      lQuery.Free;
    end;
  except
    FServerVersion:='';
  end;
  // Major.minor version reported by the attachment when ENGINE_VERSION is unavailable
  if FServerVersion='' then
    FServerVersion:=Trim(Connection.GetConnectionInfo(citServerVersion));
  if FDefaultCharacterSet='' then
    FDefaultCharacterSet:='NONE';
  lText:=FServerVersion;
  lPos:=Pos('.',lText);
  if lPos=0 then
    lPos:=Length(lText)+1;
  FServerMajor:=StrToIntDef(Copy(lText,1,lPos-1),0);
  Delete(lText,1,lPos);
  lPos:=Pos('.',lText);
  if lPos=0 then
    lPos:=Length(lText)+1;
  FServerMinor:=StrToIntDef(Copy(lText,1,lPos-1),0);
  FInfoConnection:=Connection;
end;


function TSQLDBFBDDEngine.GetServerMajor: Integer;

begin
  ReadServerInfo;
  Result:=FServerMajor;
end;


function TSQLDBFBDDEngine.GetServerMinor: Integer;

begin
  ReadServerInfo;
  Result:=FServerMinor;
end;


function TSQLDBFBDDEngine.GetServerVersion: String;

begin
  if Assigned(Connection) then
    ReadServerInfo;
  Result:=FServerVersion;
end;


function TSQLDBFBDDEngine.GetDefaultCharacterSet: String;

begin
  ReadServerInfo;
  Result:=FDefaultCharacterSet;
end;


procedure TSQLDBFBDDEngine.SetSourceInfo(aDD: TFPDataDictionary);

begin
  if aDD=Nil then
    Exit;
  aDD.SourceDialect:=SFirebird;
  aDD.SourceVersion:=ServerVersion;
end;


function TSQLDBFBDDEngine.OpenQuery(const aSQL: String; const aParams: array of String): TSQLQuery;

var
  lIndex : Integer;

begin
  Result:=CreateSQLQuery(Nil);
  try
    Result.ParseSQL:=False;
    Result.SQL.Text:=aSQL;
    For lIndex:=0 to High(aParams) do
      Result.Params[lIndex].AsString:=aParams[lIndex];
    Result.Open;
  except
    Result.Free;
    Raise;
  end;
end;


function TSQLDBFBDDEngine.FillNameList(const aSQL: String; aList: TStrings): Integer;

var
  lQuery : TSQLQuery;

begin
  aList.Clear;
  lQuery:=OpenQuery(aSQL,[]);
  try
    While not lQuery.EOF do
      begin
      aList.Add(Trim(lQuery.Fields[0].AsString));
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
  Result:=aList.Count;
end;


function TSQLDBFBDDEngine.IndexSegments(const aIndexName: String): String;

var
  lQuery : TSQLQuery;

begin
  Result:='';
  lQuery:=OpenQuery('SELECT RDB$FIELD_NAME FROM RDB$INDEX_SEGMENTS WHERE RDB$INDEX_NAME = :INDEXNAME '
               +'ORDER BY RDB$FIELD_POSITION',[aIndexName]);
  try
    While not lQuery.EOF do
      begin
      AddToList(Result,Trim(lQuery.Fields[0].AsString));
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBFBDDEngine.SequenceCurrentValue(const aSequenceName: String): Int64;

var
  lQuery : TSQLQuery;

begin
  lQuery:=OpenQuery('SELECT GEN_ID("'+StringReplace(aSequenceName,'"','""',[rfReplaceAll])+'", 0) FROM RDB$DATABASE',[]);
  try
    Result:=lQuery.Fields[0].AsLargeInt;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBFBDDEngine.GetTableList(List: TStrings): Integer;

var
  lText : String;

begin
  lText:='SELECT RDB$RELATION_NAME FROM RDB$RELATIONS WHERE RDB$VIEW_BLR IS NULL';
  if not (ioSystemObjects in ImportOptions) then
    lText:=lText+' AND COALESCE(RDB$SYSTEM_FLAG, 0) = 0';
  Result:=FillNameList(lText+' ORDER BY RDB$RELATION_NAME',List);
end;


function TSQLDBFBDDEngine.FieldsSQL: String;

begin
  Result:='SELECT RF.RDB$FIELD_NAME AS FNAME, RF.RDB$FIELD_SOURCE AS FSOURCE, RF.RDB$NULL_FLAG AS FNULL,'
         +' RF.RDB$DEFAULT_SOURCE AS FDEFAULT, RF.RDB$DESCRIPTION AS FDESCRIPTION, RF.RDB$COLLATION_ID AS FCOLLATIONID,'
         +' D.RDB$NULL_FLAG AS DNULL, D.RDB$DEFAULT_SOURCE AS DDEFAULT, D.RDB$COMPUTED_SOURCE AS FCOMPUTED,'
         +' D.RDB$COLLATION_ID AS DCOLLATIONID,'
         +' D.RDB$FIELD_TYPE AS FTYPE, D.RDB$FIELD_SUB_TYPE AS FSUBTYPE, D.RDB$FIELD_SCALE AS FSCALE,'
         +' D.RDB$FIELD_PRECISION AS FPRECISION, D.RDB$FIELD_LENGTH AS FLENGTH, D.RDB$CHARACTER_LENGTH AS FCHARLENGTH,'
         +' CS.RDB$CHARACTER_SET_NAME AS FCHARSET, CS.RDB$BYTES_PER_CHARACTER AS FBYTESPERCHAR,'
         +' CS.RDB$DEFAULT_COLLATE_NAME AS FDEFAULTCOLLATION, CO.RDB$COLLATION_NAME AS FCOLLATION,';
  if ServerMajor>=3 then
    Result:=Result+' RF.RDB$IDENTITY_TYPE AS FIDENTITYTYPE, G.RDB$INITIAL_VALUE AS FIDENTITYSTART,'
                  +' G.RDB$GENERATOR_INCREMENT AS FIDENTITYINCREMENT'
  else
    Result:=Result+' CAST(NULL AS SMALLINT) AS FIDENTITYTYPE, CAST(NULL AS BIGINT) AS FIDENTITYSTART,'
                  +' CAST(NULL AS INTEGER) AS FIDENTITYINCREMENT';
  Result:=Result+' FROM RDB$RELATION_FIELDS RF'
                +' JOIN RDB$FIELDS D ON D.RDB$FIELD_NAME = RF.RDB$FIELD_SOURCE'
                +' LEFT JOIN RDB$CHARACTER_SETS CS ON CS.RDB$CHARACTER_SET_ID = D.RDB$CHARACTER_SET_ID'
                +' LEFT JOIN RDB$COLLATIONS CO ON CO.RDB$CHARACTER_SET_ID = D.RDB$CHARACTER_SET_ID'
                +'   AND CO.RDB$COLLATION_ID = COALESCE(RF.RDB$COLLATION_ID, D.RDB$COLLATION_ID)';
  if ServerMajor>=3 then
    Result:=Result+' LEFT JOIN RDB$GENERATORS G ON G.RDB$GENERATOR_NAME = RF.RDB$GENERATOR_NAME';
  Result:=Result+' WHERE RF.RDB$RELATION_NAME = :RELATIONNAME ORDER BY RF.RDB$FIELD_POSITION';
end;


function TSQLDBFBDDEngine.ImportRelationFields(const aRelationName: String; aFields: TDDFieldDefs;
  aIsView: Boolean): Integer;

var
  lQuery : TSQLQuery;
  lField : TDDFieldDef;
  lInfo : TFBTypeInfo;
  lName, lSource, lCollation, lCharSet : String;
  lImplicit : Boolean;

begin
  Result:=0;
  lQuery:=OpenQuery(FieldsSQL,[aRelationName]);
  try
    While not lQuery.EOF do
      begin
      lName:=Trim(lQuery.FieldByName('FNAME').AsString);
      lSource:=Trim(lQuery.FieldByName('FSOURCE').AsString);
      lImplicit:=SameText(Copy(lSource,1,4),'RDB$');
      lField:=aFields.FindField(lName);
      if lField=Nil then
        lField:=aFields.AddField(lName);
      lInfo:=DecodeQueryType(lQuery);
      lField.FieldType:=lInfo.FieldType;
      lField.Size:=lInfo.Size;
      lField.Precision:=lInfo.Precision;
      lField.DBTypeName:=lInfo.DBTypeName;
      if lImplicit then
        lField.DomainName:=''
      else
        lField.DomainName:=lSource;
      lField.Required:=(lQuery.FieldByName('FNULL').AsInteger=1)
                       or (lImplicit and (lQuery.FieldByName('DNULL').AsInteger=1));
      lField.DBDefault:='';
      lField.ComputedExpression:='';
      lField.ComputedStored:=False;
      lField.IdentityKind:=ikNone;
      lField.IdentityStart:=0;
      lField.IdentityIncrement:=0;
      lField.SequenceName:='';
      if not aIsView then
        begin
        lField.DBDefault:=StripDefault(lQuery.FieldByName('FDEFAULT').AsString);
        if (lField.DBDefault='') and lImplicit then
          lField.DBDefault:=StripDefault(lQuery.FieldByName('DDEFAULT').AsString);
        if not lQuery.FieldByName('FCOMPUTED').IsNull then
          lField.ComputedExpression:=StripOuterParens(lQuery.FieldByName('FCOMPUTED').AsString);
        if not lQuery.FieldByName('FIDENTITYTYPE').IsNull then
          begin
          if lQuery.FieldByName('FIDENTITYTYPE').AsInteger=0 then
            lField.IdentityKind:=ikAlways
          else
            lField.IdentityKind:=ikByDefault;
          if ServerMajor>=4 then
            begin
            lField.IdentityStart:=lQuery.FieldByName('FIDENTITYSTART').AsLargeInt;
            lField.IdentityIncrement:=lQuery.FieldByName('FIDENTITYINCREMENT').AsLargeInt;
            end
          else
            begin
            lField.IdentityStart:=lQuery.FieldByName('FIDENTITYSTART').AsLargeInt+1;
            lField.IdentityIncrement:=1;
            end;
          end;
        end;
      lCharSet:=Trim(lQuery.FieldByName('FCHARSET').AsString);
      lCollation:=Trim(lQuery.FieldByName('FCOLLATION').AsString);
      if SameText(lCollation,Trim(lQuery.FieldByName('FDEFAULTCOLLATION').AsString)) then
        lCollation:='';
      if lImplicit then
        begin
        if SameText(lCharSet,DefaultCharacterSet) then
          lCharSet:='';
        end
      else
        begin
        lCharSet:='';
        if lQuery.FieldByName('FCOLLATIONID').IsNull
           or (lQuery.FieldByName('FCOLLATIONID').AsInteger=lQuery.FieldByName('DCOLLATIONID').AsInteger) then
          lCollation:='';
        end;
      if (lInfo.FieldType in [ftBytes,ftVarBytes]) then
        lCharSet:='';
      lField.CharacterSet:=lCharSet;
      lField.Collation:=lCollation;
      if ioComments in ImportOptions then
        begin
        lField.Comment:=lQuery.FieldByName('FDESCRIPTION').AsString;
        if lField.Comment<>'' then
          lField.Hint:=lField.Comment;
        end;
      lField.Index:=Result;
      Inc(Result);
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


procedure TSQLDBFBDDEngine.DetectSequenceTriggers(aTable: TDDTableDef);

var
  lQuery : TSQLQuery;
  lTiming : TDDTriggerTiming;
  lEvents : TDDTriggerEvents;
  lDatabase : Boolean;

  // Identifier at position aPos of the upper-cased body, advancing aPos.
  function ReadIdent(const aText : String; var aPos : Integer) : String;

  var
    lStart : Integer;

  begin
    Result:='';
    While (aPos<=Length(aText)) and (aText[aPos] in [' ',#9,#10,#13]) do
      Inc(aPos);
    if (aPos<=Length(aText)) and (aText[aPos]='"') then
      begin
      lStart:=aPos+1;
      aPos:=lStart;
      While (aPos<=Length(aText)) and (aText[aPos]<>'"') do
        Inc(aPos);
      Result:=Copy(aText,lStart,aPos-lStart);
      Inc(aPos);
      end
    else
      begin
      lStart:=aPos;
      While (aPos<=Length(aText)) and (aText[aPos] in ['A'..'Z','0'..'9','_','$']) do
        Inc(aPos);
      Result:=Copy(aText,lStart,aPos-lStart);
      end;
  end;

  // True if aWord follows at aPos after white space, advancing aPos past it.
  function Expect(const aText, aWord : String; var aPos : Integer) : Boolean;

  begin
    While (aPos<=Length(aText)) and (aText[aPos] in [' ',#9,#10,#13]) do
      Inc(aPos);
    Result:=Copy(aText,aPos,Length(aWord))=aWord;
    if Result then
      Inc(aPos,Length(aWord));
  end;

  // Mark the fields assigned from a generator in a trigger body.
  procedure ScanBody(const aBody : String);

  var
    lText, lFieldName, lGenerator : String;
    lFound, lPos : Integer;
    lField : TDDFieldDef;

  begin
    lText:=UpperCase(aBody);
    lFound:=Pos('NEW.',lText);
    While lFound>0 do
      begin
      lPos:=lFound+4;
      lFieldName:=ReadIdent(lText,lPos);
      lGenerator:='';
      if Expect(lText,'=',lPos) then
        begin
        if Expect(lText,'GEN_ID',lPos) and Expect(lText,'(',lPos) then
          lGenerator:=ReadIdent(lText,lPos)
        else if Expect(lText,'NEXT',lPos) and Expect(lText,'VALUE',lPos) and Expect(lText,'FOR',lPos) then
          lGenerator:=ReadIdent(lText,lPos);
        end;
      if lGenerator<>'' then
        begin
        lField:=aTable.Fields.FindField(lFieldName);
        if Assigned(lField) and (lField.IdentityKind=ikNone) then
          begin
          lField.IdentityKind:=ikSequenceTrigger;
          lField.SequenceName:=lGenerator;
          end;
        end;
      lFound:=Pos('NEW.',lText,lPos);
      end;
  end;

begin
  lQuery:=OpenQuery('SELECT T.RDB$TRIGGER_TYPE, T.RDB$TRIGGER_SOURCE FROM RDB$TRIGGERS T'
               +' WHERE T.RDB$RELATION_NAME = :TABLENAME AND COALESCE(T.RDB$SYSTEM_FLAG, 0) = 0'
               +' AND COALESCE(T.RDB$TRIGGER_INACTIVE, 0) = 0 ORDER BY T.RDB$TRIGGER_SEQUENCE',[aTable.TableName]);
  try
    While not lQuery.EOF do
      begin
      DecodeTriggerType(lQuery.Fields[0].AsLargeInt,lTiming,lEvents,lDatabase);
      if (not lDatabase) and (lTiming=trBefore) and (teInsert in lEvents) then
        ScanBody(lQuery.Fields[1].AsString);
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBFBDDEngine.ImportFields(Table: TDDTableDef): Integer;

var
  lQuery : TSQLQuery;

begin
  SetSourceInfo(Table.DataDictionary);
  lQuery:=OpenQuery('SELECT RDB$DESCRIPTION, RDB$RELATION_TYPE FROM RDB$RELATIONS WHERE RDB$RELATION_NAME = :TABLENAME',
               [Table.TableName]);
  try
    if not lQuery.EOF then
      begin
      if ioComments in ImportOptions then
        Table.Comment:=lQuery.Fields[0].AsString;
      case lQuery.Fields[1].AsInteger of
        4 : Table.Temporary:=tmpGlobalPreserveRows;
        5 : Table.Temporary:=tmpGlobalDeleteRows;
      else
        Table.Temporary:=tmpNone;
      end;
      end;
  finally
    lQuery.Free;
  end;
  Result:=ImportRelationFields(Table.TableName,Table.Fields,False);
  DetectSequenceTriggers(Table);
end;


function TSQLDBFBDDEngine.ImportIndexes(Table: TDDTableDef): Integer;

var
  lQuery : TSQLQuery;
  lIndex : TDDIndexDef;
  lName, lConstraintName, lConstraintType, lText : String;
  lOptions : TIndexOptions;

begin
  Result:=0;
  lText:='SELECT I.RDB$INDEX_NAME AS INAME, I.RDB$INDEX_TYPE AS ITYPE, I.RDB$UNIQUE_FLAG AS IUNIQUE,'
    +' I.RDB$EXPRESSION_SOURCE AS IEXPRESSION, I.RDB$DESCRIPTION AS IDESCRIPTION,'
    +' RC.RDB$CONSTRAINT_TYPE AS CTYPE, RC.RDB$CONSTRAINT_NAME AS CNAME,';
  if ServerMajor>=5 then
    lText:=lText+' I.RDB$CONDITION_SOURCE AS ICONDITION'
  else
    lText:=lText+' CAST(NULL AS VARCHAR(10)) AS ICONDITION';
  lText:=lText+' FROM RDB$INDICES I LEFT JOIN RDB$RELATION_CONSTRAINTS RC ON RC.RDB$INDEX_NAME = I.RDB$INDEX_NAME'
      +' WHERE I.RDB$RELATION_NAME = :TABLENAME ORDER BY I.RDB$INDEX_NAME';
  lQuery:=OpenQuery(lText,[Table.TableName]);
  try
    While not lQuery.EOF do
      begin
      lName:=Trim(lQuery.FieldByName('INAME').AsString);
      lConstraintName:=Trim(lQuery.FieldByName('CNAME').AsString);
      lConstraintType:=Trim(lQuery.FieldByName('CTYPE').AsString);
      if lConstraintType='PRIMARY KEY' then
        begin
        lName:=lConstraintName;
        Table.PrimaryKeyConstraintName:=lConstraintName;
        end;
      lIndex:=Table.Indexes.FindIndex(lName);
      if lIndex=Nil then
        lIndex:=Table.Indexes.AddIndex(lName);
      lOptions:=[];
      if lConstraintType='PRIMARY KEY' then
        lOptions:=[ixPrimary,ixUnique]
      else if lQuery.FieldByName('IUNIQUE').AsInteger=1 then
        Include(lOptions,ixUnique);
      lIndex.ConstraintName:=lConstraintName;
      if lQuery.FieldByName('IEXPRESSION').IsNull then
        begin
        lIndex.Fields:=IndexSegments(Trim(lQuery.FieldByName('INAME').AsString));
        lIndex.Expression:='';
        end
      else
        begin
        Include(lOptions,ixExpression);
        lIndex.Fields:='';
        lIndex.Expression:=StripOuterParens(lQuery.FieldByName('IEXPRESSION').AsString);
        end;
      if lQuery.FieldByName('ITYPE').AsInteger=1 then
        begin
        Include(lOptions,ixDescending);
        lIndex.DescFields:=lIndex.Fields;
        end
      else
        lIndex.DescFields:='';
      lIndex.Options:=lOptions;
      lIndex.WhereClause:=StripKeyword(lQuery.FieldByName('ICONDITION').AsString,'WHERE');
      if ioComments in ImportOptions then
        lIndex.Comment:=lQuery.FieldByName('IDESCRIPTION').AsString;
      Inc(Result);
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBFBDDEngine.ImportForeignKeys(ATable: TDDTableDef): Integer;

var
  lQuery : TSQLQuery;
  lKey : TDDForeignKeyDef;
  lName : String;

begin
  Result:=0;
  lQuery:=OpenQuery('SELECT RC.RDB$CONSTRAINT_NAME AS CNAME, RC.RDB$INDEX_NAME AS INAME,'
               +' REF.RDB$UPDATE_RULE AS UPDATERULE, REF.RDB$DELETE_RULE AS DELETERULE,'
               +' UQ.RDB$RELATION_NAME AS REFTABLE, UQ.RDB$INDEX_NAME AS REFINDEX'
               +' FROM RDB$RELATION_CONSTRAINTS RC'
               +' JOIN RDB$REF_CONSTRAINTS REF ON REF.RDB$CONSTRAINT_NAME = RC.RDB$CONSTRAINT_NAME'
               +' JOIN RDB$RELATION_CONSTRAINTS UQ ON UQ.RDB$CONSTRAINT_NAME = REF.RDB$CONST_NAME_UQ'
               +' WHERE RC.RDB$RELATION_NAME = :TABLENAME AND RC.RDB$CONSTRAINT_TYPE = ''FOREIGN KEY'''
               +' ORDER BY RC.RDB$CONSTRAINT_NAME',[ATable.TableName]);
  try
    While not lQuery.EOF do
      begin
      lName:=Trim(lQuery.FieldByName('CNAME').AsString);
      lKey:=ATable.ForeignKeys.FindForeignKey(lName);
      if lKey=Nil then
        lKey:=ATable.ForeignKeys.AddForeignKey(lName);
      lKey.KeyFields:=IndexSegments(Trim(lQuery.FieldByName('INAME').AsString));
      lKey.ReferencesTable:=Trim(lQuery.FieldByName('REFTABLE').AsString);
      lKey.ReferencedFields:=IndexSegments(Trim(lQuery.FieldByName('REFINDEX').AsString));
      lKey.OnUpdate:=DecodeRule(lQuery.FieldByName('UPDATERULE').AsString);
      lKey.OnDelete:=DecodeRule(lQuery.FieldByName('DELETERULE').AsString);
      Inc(Result);
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBFBDDEngine.ImportCheckConstraints(ATable: TDDTableDef): Integer;

var
  lQuery : TSQLQuery;
  lCheck : TDDCheckConstraintDef;
  lName : String;

begin
  Result:=0;
  lQuery:=OpenQuery('SELECT RC.RDB$CONSTRAINT_NAME AS CNAME,'
               +' (SELECT FIRST 1 T.RDB$TRIGGER_SOURCE FROM RDB$CHECK_CONSTRAINTS CC'
               +'   JOIN RDB$TRIGGERS T ON T.RDB$TRIGGER_NAME = CC.RDB$TRIGGER_NAME'
               +'   WHERE CC.RDB$CONSTRAINT_NAME = RC.RDB$CONSTRAINT_NAME) AS CSOURCE'
               +' FROM RDB$RELATION_CONSTRAINTS RC'
               +' WHERE RC.RDB$RELATION_NAME = :TABLENAME AND RC.RDB$CONSTRAINT_TYPE = ''CHECK'''
               +' ORDER BY RC.RDB$CONSTRAINT_NAME',[ATable.TableName]);
  try
    While not lQuery.EOF do
      begin
      lName:=Trim(lQuery.FieldByName('CNAME').AsString);
      lCheck:=ATable.CheckConstraints.FindCheckConstraint(lName);
      if lCheck=Nil then
        lCheck:=ATable.CheckConstraints.AddCheckConstraint(lName);
      lCheck.Expression:=StripCheck(lQuery.FieldByName('CSOURCE').AsString);
      Inc(Result);
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBFBDDEngine.ImportUniqueConstraints(ATable: TDDTableDef): Integer;

var
  lQuery : TSQLQuery;
  lUnique : TDDUniqueConstraintDef;
  lName : String;

begin
  Result:=0;
  lQuery:=OpenQuery('SELECT RC.RDB$CONSTRAINT_NAME AS CNAME, RC.RDB$INDEX_NAME AS INAME'
               +' FROM RDB$RELATION_CONSTRAINTS RC'
               +' WHERE RC.RDB$RELATION_NAME = :TABLENAME AND RC.RDB$CONSTRAINT_TYPE = ''UNIQUE'''
               +' ORDER BY RC.RDB$CONSTRAINT_NAME',[ATable.TableName]);
  try
    While not lQuery.EOF do
      begin
      lName:=Trim(lQuery.FieldByName('CNAME').AsString);
      lUnique:=ATable.UniqueConstraints.FindUniqueConstraint(lName);
      if lUnique=Nil then
        lUnique:=ATable.UniqueConstraints.AddUniqueConstraint(lName);
      lUnique.Fields:=IndexSegments(Trim(lQuery.FieldByName('INAME').AsString));
      Inc(Result);
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBFBDDEngine.GetSequenceList(List: TStrings): integer;

begin
  Result:=FillNameList('SELECT RDB$GENERATOR_NAME FROM RDB$GENERATORS WHERE COALESCE(RDB$SYSTEM_FLAG, 0) = 0'
                       +' ORDER BY RDB$GENERATOR_NAME',List);
end;


function TSQLDBFBDDEngine.ImportSequences(Sequences: TDDSequenceDefs; List: TStrings;
  UpdateExisting: boolean): Integer;

var
  lQuery : TSQLQuery;
  lSeq : TDDSequenceDef;
  lName, lText : String;
  lStart, lIncrement : Int64;

begin
  Result:=0;
  SetSourceInfo(Sequences.DataDictionary);
  if ServerMajor>=3 then
    lText:='SELECT RDB$GENERATOR_NAME AS GNAME, RDB$INITIAL_VALUE AS GSTART, RDB$GENERATOR_INCREMENT AS GINCREMENT,'
  else
    lText:='SELECT RDB$GENERATOR_NAME AS GNAME, CAST(0 AS BIGINT) AS GSTART, CAST(1 AS INTEGER) AS GINCREMENT,';
  lText:=lText+' RDB$DESCRIPTION AS GDESCRIPTION FROM RDB$GENERATORS WHERE COALESCE(RDB$SYSTEM_FLAG, 0) = 0'
      +' ORDER BY RDB$GENERATOR_NAME';
  lQuery:=OpenQuery(lText,[]);
  try
    While not lQuery.EOF do
      begin
      lName:=Trim(lQuery.FieldByName('GNAME').AsString);
      if InNameList(List,lName) then
        begin
        lSeq:=Sequences.FindSequence(lName);
        if not Assigned(lSeq) then
          lSeq:=Sequences.AddSequence(lName)
        else if not UpdateExisting then
          lSeq:=Nil;
        if Assigned(lSeq) then
          begin
          lStart:=lQuery.FieldByName('GSTART').AsLargeInt;
          lIncrement:=lQuery.FieldByName('GINCREMENT').AsLargeInt;
          if lIncrement=0 then
            lIncrement:=1;
          if ServerMajor<4 then
            lStart:=lStart+lIncrement;
          lSeq.StartValue:=lStart;
          lSeq.Increment:=lIncrement;
          lSeq.CurrentValue:=SequenceCurrentValue(lName);
          if ioComments in ImportOptions then
            lSeq.Comment:=lQuery.FieldByName('GDESCRIPTION').AsString;
          Inc(Result);
          end;
        end;
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBFBDDEngine.GetDomainList(List: TStrings): integer;

begin
  Result:=FillNameList('SELECT RDB$FIELD_NAME FROM RDB$FIELDS WHERE COALESCE(RDB$SYSTEM_FLAG, 0) = 0'
                       +' AND RDB$FIELD_NAME NOT STARTING WITH ''RDB$'' ORDER BY RDB$FIELD_NAME',List);
end;


function TSQLDBFBDDEngine.ImportDomains(Domains: TDDDomainDefs; List: TStrings; UpdateExisting: boolean): Integer;

var
  lQuery : TSQLQuery;
  lDomain : TDDDomainDef;
  lInfo : TFBTypeInfo;
  lName, lCharSet, lCollation : String;

begin
  Result:=0;
  SetSourceInfo(Domains.DataDictionary);
  lQuery:=OpenQuery('SELECT D.RDB$FIELD_NAME AS DNAME, D.RDB$NULL_FLAG AS DNULL, D.RDB$DEFAULT_SOURCE AS DDEFAULT,'
               +' D.RDB$VALIDATION_SOURCE AS DCHECK, D.RDB$DESCRIPTION AS DDESCRIPTION,'
               +' D.RDB$FIELD_TYPE AS FTYPE, D.RDB$FIELD_SUB_TYPE AS FSUBTYPE, D.RDB$FIELD_SCALE AS FSCALE,'
               +' D.RDB$FIELD_PRECISION AS FPRECISION, D.RDB$FIELD_LENGTH AS FLENGTH, D.RDB$CHARACTER_LENGTH AS FCHARLENGTH,'
               +' CS.RDB$CHARACTER_SET_NAME AS FCHARSET, CS.RDB$BYTES_PER_CHARACTER AS FBYTESPERCHAR,'
               +' CS.RDB$DEFAULT_COLLATE_NAME AS FDEFAULTCOLLATION, CO.RDB$COLLATION_NAME AS FCOLLATION'
               +' FROM RDB$FIELDS D'
               +' LEFT JOIN RDB$CHARACTER_SETS CS ON CS.RDB$CHARACTER_SET_ID = D.RDB$CHARACTER_SET_ID'
               +' LEFT JOIN RDB$COLLATIONS CO ON CO.RDB$CHARACTER_SET_ID = D.RDB$CHARACTER_SET_ID'
               +'   AND CO.RDB$COLLATION_ID = D.RDB$COLLATION_ID'
               +' WHERE COALESCE(D.RDB$SYSTEM_FLAG, 0) = 0 AND D.RDB$FIELD_NAME NOT STARTING WITH ''RDB$'''
               +' ORDER BY D.RDB$FIELD_NAME',[]);
  try
    While not lQuery.EOF do
      begin
      lName:=Trim(lQuery.FieldByName('DNAME').AsString);
      if InNameList(List,lName) then
        begin
        lDomain:=Domains.FindDomain(lName);
        if not Assigned(lDomain) then
          lDomain:=Domains.AddDomain(lName)
        else if not UpdateExisting then
          lDomain:=Nil;
        if Assigned(lDomain) then
          begin
          lInfo:=DecodeQueryType(lQuery);
          lDomain.FieldType:=lInfo.FieldType;
          lDomain.Size:=lInfo.Size;
          lDomain.Precision:=lInfo.Precision;
          lDomain.DBTypeName:=lInfo.DBTypeName;
          lDomain.Required:=lQuery.FieldByName('DNULL').AsInteger=1;
          lDomain.DefaultExpression:=StripDefault(lQuery.FieldByName('DDEFAULT').AsString);
          lDomain.CheckConstraint:=StripCheck(lQuery.FieldByName('DCHECK').AsString);
          lCharSet:=Trim(lQuery.FieldByName('FCHARSET').AsString);
          if SameText(lCharSet,DefaultCharacterSet) or (lInfo.FieldType in [ftBytes,ftVarBytes]) then
            lCharSet:='';
          lCollation:=Trim(lQuery.FieldByName('FCOLLATION').AsString);
          if SameText(lCollation,Trim(lQuery.FieldByName('FDEFAULTCOLLATION').AsString)) then
            lCollation:='';
          lDomain.CharacterSet:=lCharSet;
          lDomain.Collation:=lCollation;
          if ioComments in ImportOptions then
            lDomain.Comment:=lQuery.FieldByName('DDESCRIPTION').AsString;
          Inc(Result);
          end;
        end;
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBFBDDEngine.GetViewList(AList: TStrings): Integer;

begin
  Result:=FillNameList('SELECT RDB$RELATION_NAME FROM RDB$RELATIONS WHERE RDB$VIEW_BLR IS NOT NULL'
                       +' AND COALESCE(RDB$SYSTEM_FLAG, 0) = 0 ORDER BY RDB$RELATION_NAME',AList);
end;


function TSQLDBFBDDEngine.ImportViews(AViews: TDDViewDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

Const
  SCheckOption = 'WITH CHECK OPTION';

var
  lQuery : TSQLQuery;
  lView : TDDViewDef;
  lName, lSource, lColumns : String;
  lIndex : Integer;

begin
  Result:=0;
  SetSourceInfo(AViews.DataDictionary);
  lQuery:=OpenQuery('SELECT RDB$RELATION_NAME AS VNAME, RDB$VIEW_SOURCE AS VSOURCE, RDB$DESCRIPTION AS VDESCRIPTION'
               +' FROM RDB$RELATIONS WHERE RDB$VIEW_BLR IS NOT NULL AND COALESCE(RDB$SYSTEM_FLAG, 0) = 0'
               +' ORDER BY RDB$RELATION_NAME',[]);
  try
    While not lQuery.EOF do
      begin
      lName:=Trim(lQuery.FieldByName('VNAME').AsString);
      if InNameList(AList,lName) then
        begin
        lView:=AViews.FindView(lName);
        if lView=Nil then
          lView:=AViews.AddView(lName)
        else if not AUpdateExisting then
          lView:=Nil;
        if Assigned(lView) then
          begin
          lSource:=Trim(lQuery.FieldByName('VSOURCE').AsString);
          lView.CheckOption:=vcNone;
          if SameText(Copy(lSource,Length(lSource)-Length(SCheckOption)+1,Length(SCheckOption)),SCheckOption) then
            begin
            lView.CheckOption:=vcCascaded;
            lSource:=Trim(Copy(lSource,1,Length(lSource)-Length(SCheckOption)));
            end;
          lView.Source:=lSource;
          lView.SourceDialect:=SFirebird;
          if ioComments in ImportOptions then
            lView.Comment:=lQuery.FieldByName('VDESCRIPTION').AsString;
          lView.Fields.Clear;
          ImportRelationFields(lName,lView.Fields,True);
          lColumns:='';
          For lIndex:=0 to lView.Fields.Count-1 do
            AddToList(lColumns,lView.Fields[lIndex].FieldName);
          lView.ColumnNames:=lColumns;
          Inc(Result);
          end;
        end;
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBFBDDEngine.GetTriggerList(AList: TStrings): Integer;

begin
  Result:=FillNameList('SELECT T.RDB$TRIGGER_NAME FROM RDB$TRIGGERS T WHERE COALESCE(T.RDB$SYSTEM_FLAG, 0) = 0'
                       +' AND NOT EXISTS (SELECT 1 FROM RDB$CHECK_CONSTRAINTS CC'
                       +' WHERE CC.RDB$TRIGGER_NAME = T.RDB$TRIGGER_NAME) ORDER BY T.RDB$TRIGGER_NAME',AList);
end;


function TSQLDBFBDDEngine.ImportTriggers(ATriggers: TDDTriggerDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

var
  lQuery : TSQLQuery;
  lTrigger : TDDTriggerDef;
  lName, lTableName : String;
  lTiming : TDDTriggerTiming;
  lEvents : TDDTriggerEvents;
  lDatabase : Boolean;

begin
  Result:=0;
  SetSourceInfo(ATriggers.DataDictionary);
  lQuery:=OpenQuery('SELECT T.RDB$TRIGGER_NAME AS TNAME, T.RDB$RELATION_NAME AS TTABLE, T.RDB$TRIGGER_TYPE AS TTYPE,'
               +' T.RDB$TRIGGER_SEQUENCE AS TPOSITION, T.RDB$TRIGGER_INACTIVE AS TINACTIVE,'
               +' T.RDB$TRIGGER_SOURCE AS TSOURCE, T.RDB$DESCRIPTION AS TDESCRIPTION'
               +' FROM RDB$TRIGGERS T WHERE COALESCE(T.RDB$SYSTEM_FLAG, 0) = 0'
               +' AND NOT EXISTS (SELECT 1 FROM RDB$CHECK_CONSTRAINTS CC WHERE CC.RDB$TRIGGER_NAME = T.RDB$TRIGGER_NAME)'
               +' ORDER BY T.RDB$TRIGGER_NAME',[]);
  try
    While not lQuery.EOF do
      begin
      lName:=Trim(lQuery.FieldByName('TNAME').AsString);
      if InNameList(AList,lName) then
        begin
        lTableName:=Trim(lQuery.FieldByName('TTABLE').AsString);
        lTrigger:=ATriggers.FindTrigger(lName);
        if lTrigger=Nil then
          lTrigger:=ATriggers.AddTrigger(lName,lTableName)
        else if not AUpdateExisting then
          lTrigger:=Nil;
        if Assigned(lTrigger) then
          begin
          DecodeTriggerType(lQuery.FieldByName('TTYPE').AsLargeInt,lTiming,lEvents,lDatabase);
          lTrigger.TableName:=lTableName;
          lTrigger.Timing:=lTiming;
          lTrigger.Events:=lEvents;
          lTrigger.ForEachRow:=not lDatabase;
          lTrigger.Position:=lQuery.FieldByName('TPOSITION').AsInteger;
          lTrigger.Active:=lQuery.FieldByName('TINACTIVE').AsInteger=0;
          lTrigger.Body:=StripAs(lQuery.FieldByName('TSOURCE').AsString);
          lTrigger.SourceDialect:=SFirebird;
          if ioComments in ImportOptions then
            lTrigger.Comment:=lQuery.FieldByName('TDESCRIPTION').AsString;
          Inc(Result);
          end;
        end;
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBFBDDEngine.GetProcedureList(AList: TStrings): Integer;

var
  lText : String;

begin
  lText:='SELECT RDB$PROCEDURE_NAME FROM RDB$PROCEDURES WHERE COALESCE(RDB$SYSTEM_FLAG, 0) = 0';
  if ServerMajor>=3 then
    lText:=lText+' AND RDB$PACKAGE_NAME IS NULL'
        +' UNION SELECT RDB$FUNCTION_NAME FROM RDB$FUNCTIONS WHERE COALESCE(RDB$SYSTEM_FLAG, 0) = 0'
        +' AND RDB$PACKAGE_NAME IS NULL AND COALESCE(RDB$LEGACY_FLAG, 0) = 0';
  Result:=FillNameList(lText+' ORDER BY 1',AList);
end;


function TSQLDBFBDDEngine.ImportParams(aProc: TDDProcedureDef; aIsFunction: Boolean): Integer;

var
  lQuery : TSQLQuery;
  lParam : TDDProcedureParamDef;
  lInfo : TFBTypeInfo;
  lName, lSource, lRelation, lText : String;

begin
  Result:=0;
  aProc.Params.Clear;
  lText:=' D.RDB$FIELD_TYPE AS FTYPE, D.RDB$FIELD_SUB_TYPE AS FSUBTYPE, D.RDB$FIELD_SCALE AS FSCALE,'
    +' D.RDB$FIELD_PRECISION AS FPRECISION, D.RDB$FIELD_LENGTH AS FLENGTH, D.RDB$CHARACTER_LENGTH AS FCHARLENGTH,'
    +' CS.RDB$CHARACTER_SET_NAME AS FCHARSET, CS.RDB$BYTES_PER_CHARACTER AS FBYTESPERCHAR';
  if aIsFunction then
    lText:='SELECT A.RDB$ARGUMENT_NAME AS PNAME, A.RDB$FIELD_SOURCE AS PSOURCE, A.RDB$DEFAULT_SOURCE AS PDEFAULT,'
      +' A.RDB$ARGUMENT_MECHANISM AS PMECHANISM, A.RDB$RELATION_NAME AS PRELATION, A.RDB$FIELD_NAME AS PFIELD,'
      +' CASE WHEN A.RDB$ARGUMENT_POSITION = F.RDB$RETURN_ARGUMENT THEN 2 ELSE 0 END AS PTYPE,'+lText
      +' FROM RDB$FUNCTION_ARGUMENTS A'
      +' JOIN RDB$FUNCTIONS F ON F.RDB$FUNCTION_NAME = A.RDB$FUNCTION_NAME AND F.RDB$PACKAGE_NAME IS NULL'
      +' JOIN RDB$FIELDS D ON D.RDB$FIELD_NAME = A.RDB$FIELD_SOURCE'
      +' LEFT JOIN RDB$CHARACTER_SETS CS ON CS.RDB$CHARACTER_SET_ID = D.RDB$CHARACTER_SET_ID'
      +' WHERE A.RDB$FUNCTION_NAME = :PROCNAME AND A.RDB$PACKAGE_NAME IS NULL ORDER BY A.RDB$ARGUMENT_POSITION'
  else
    lText:='SELECT P.RDB$PARAMETER_NAME AS PNAME, P.RDB$FIELD_SOURCE AS PSOURCE, P.RDB$DEFAULT_SOURCE AS PDEFAULT,'
      +' P.RDB$PARAMETER_MECHANISM AS PMECHANISM, P.RDB$RELATION_NAME AS PRELATION, P.RDB$FIELD_NAME AS PFIELD,'
      +' P.RDB$PARAMETER_TYPE AS PTYPE,'+lText
      +' FROM RDB$PROCEDURE_PARAMETERS P'
      +' JOIN RDB$FIELDS D ON D.RDB$FIELD_NAME = P.RDB$FIELD_SOURCE'
      +' LEFT JOIN RDB$CHARACTER_SETS CS ON CS.RDB$CHARACTER_SET_ID = D.RDB$CHARACTER_SET_ID'
      +' WHERE P.RDB$PROCEDURE_NAME = :PROCNAME'
      +BoolToStr(ServerMajor>=3,' AND P.RDB$PACKAGE_NAME IS NULL','')
      +' ORDER BY P.RDB$PARAMETER_TYPE, P.RDB$PARAMETER_NUMBER';
  lQuery:=OpenQuery(lText,[aProc.ProcedureName]);
  try
    While not lQuery.EOF do
      begin
      lInfo:=DecodeQueryType(lQuery);
      lSource:=Trim(lQuery.FieldByName('PSOURCE').AsString);
      lRelation:=Trim(lQuery.FieldByName('PRELATION').AsString);
      if lRelation<>'' then
        lInfo.DBTypeName:='TYPE OF COLUMN '+lRelation+'.'+Trim(lQuery.FieldByName('PFIELD').AsString)
      else if not SameText(Copy(lSource,1,4),'RDB$') then
        begin
        if lQuery.FieldByName('PMECHANISM').AsInteger=1 then
          lInfo.DBTypeName:='TYPE OF '+lSource
        else
          lInfo.DBTypeName:=lSource;
        end;
      if lQuery.FieldByName('PTYPE').AsInteger=2 then
        begin
        aProc.ReturnFieldType:=lInfo.FieldType;
        aProc.ReturnType:=lInfo.DBTypeName;
        end
      else
        begin
        lName:=Trim(lQuery.FieldByName('PNAME').AsString);
        lParam:=aProc.Params.AddParam(lName);
        if lQuery.FieldByName('PTYPE').AsInteger=1 then
          lParam.Direction:=pdOut
        else
          lParam.Direction:=pdIn;
        lParam.FieldType:=lInfo.FieldType;
        lParam.Size:=lInfo.Size;
        lParam.Precision:=lInfo.Precision;
        lParam.DBTypeName:=lInfo.DBTypeName;
        lParam.DefaultValue:=StripDefault(lQuery.FieldByName('PDEFAULT').AsString);
        Inc(Result);
        end;
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBFBDDEngine.ImportProcedures(AProcedures: TDDProcedureDefs; AList: TStrings;
  AUpdateExisting: Boolean): Integer;

var
  lQuery : TSQLQuery;
  lProc : TDDProcedureDef;
  lName, lText : String;
  lKind : TDDProcedureKind;
  lIndex : Integer;

begin
  Result:=0;
  SetSourceInfo(AProcedures.DataDictionary);
  lText:='SELECT RDB$PROCEDURE_NAME AS PNAME, RDB$PROCEDURE_SOURCE AS PSOURCE, RDB$DESCRIPTION AS PDESCRIPTION,'
    +' 0 AS PKIND, 0 AS PDETERMINISTIC FROM RDB$PROCEDURES WHERE COALESCE(RDB$SYSTEM_FLAG, 0) = 0';
  if ServerMajor>=3 then
    lText:=lText+' AND RDB$PACKAGE_NAME IS NULL'
        +' UNION ALL SELECT RDB$FUNCTION_NAME, RDB$FUNCTION_SOURCE, RDB$DESCRIPTION, 1, RDB$DETERMINISTIC_FLAG'
        +' FROM RDB$FUNCTIONS WHERE COALESCE(RDB$SYSTEM_FLAG, 0) = 0 AND RDB$PACKAGE_NAME IS NULL'
        +' AND COALESCE(RDB$LEGACY_FLAG, 0) = 0';
  lQuery:=OpenQuery(lText+' ORDER BY 1',[]);
  try
    While not lQuery.EOF do
      begin
      lName:=Trim(lQuery.FieldByName('PNAME').AsString);
      if lQuery.FieldByName('PKIND').AsInteger=1 then
        lKind:=pkFunction
      else
        lKind:=pkProcedure;
      if InNameList(AList,lName) then
        begin
        lProc:=Nil;
        For lIndex:=0 to AProcedures.Count-1 do
          if SameText(AProcedures[lIndex].ProcedureName,lName) and (AProcedures[lIndex].Kind=lKind) then
            lProc:=AProcedures[lIndex];
        if lProc=Nil then
          lProc:=AProcedures.AddProcedure(lName,True)
        else if not AUpdateExisting then
          lProc:=Nil;
        if Assigned(lProc) then
          begin
          lProc.Kind:=lKind;
          lProc.ReturnType:='';
          lProc.ReturnFieldType:=ftUnknown;
          lProc.Deterministic:=lQuery.FieldByName('PDETERMINISTIC').AsInteger=1;
          lProc.Body:=Trim(lQuery.FieldByName('PSOURCE').AsString);
          lProc.SourceDialect:=SFirebird;
          if ioComments in ImportOptions then
            lProc.Comment:=lQuery.FieldByName('PDESCRIPTION').AsString;
          ImportParams(lProc,lKind=pkFunction);
          Inc(Result);
          end;
        end;
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBFBDDEngine.GetExceptionList(AList: TStrings): Integer;

begin
  Result:=FillNameList('SELECT RDB$EXCEPTION_NAME FROM RDB$EXCEPTIONS WHERE COALESCE(RDB$SYSTEM_FLAG, 0) = 0'
                       +' ORDER BY RDB$EXCEPTION_NAME',AList);
end;


function TSQLDBFBDDEngine.ImportExceptions(AExceptions: TDDExceptionDefs; AList: TStrings;
  AUpdateExisting: Boolean): Integer;

var
  lQuery : TSQLQuery;
  lException : TDDExceptionDef;
  lName : String;

begin
  Result:=0;
  SetSourceInfo(AExceptions.DataDictionary);
  lQuery:=OpenQuery('SELECT RDB$EXCEPTION_NAME AS ENAME, RDB$MESSAGE AS EMESSAGE, RDB$DESCRIPTION AS EDESCRIPTION'
               +' FROM RDB$EXCEPTIONS WHERE COALESCE(RDB$SYSTEM_FLAG, 0) = 0 ORDER BY RDB$EXCEPTION_NAME',[]);
  try
    While not lQuery.EOF do
      begin
      lName:=Trim(lQuery.FieldByName('ENAME').AsString);
      if InNameList(AList,lName) then
        begin
        lException:=AExceptions.FindException(lName);
        if lException=Nil then
          lException:=AExceptions.AddException(lName)
        else if not AUpdateExisting then
          lException:=Nil;
        if Assigned(lException) then
          begin
          lException.Message:=lQuery.FieldByName('EMESSAGE').AsString;
          if ioComments in ImportOptions then
            lException.Comment:=lQuery.FieldByName('EDESCRIPTION').AsString;
          Inc(Result);
          end;
        end;
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBFBDDEngine.GetRoleList(AList: TStrings): Integer;

begin
  Result:=FillNameList('SELECT RDB$ROLE_NAME FROM RDB$ROLES WHERE COALESCE(RDB$SYSTEM_FLAG, 0) = 0'
                       +' ORDER BY RDB$ROLE_NAME',AList);
end;


function TSQLDBFBDDEngine.ImportRoles(ARoles: TDDRoleDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

var
  lQuery : TSQLQuery;
  lRole : TDDRoleDef;
  lName : String;

begin
  Result:=0;
  SetSourceInfo(ARoles.DataDictionary);
  lQuery:=OpenQuery('SELECT RDB$ROLE_NAME AS RNAME, RDB$DESCRIPTION AS RDESCRIPTION FROM RDB$ROLES'
               +' WHERE COALESCE(RDB$SYSTEM_FLAG, 0) = 0 ORDER BY RDB$ROLE_NAME',[]);
  try
    While not lQuery.EOF do
      begin
      lName:=Trim(lQuery.FieldByName('RNAME').AsString);
      if InNameList(AList,lName) then
        begin
        lRole:=ARoles.FindRole(lName);
        if lRole=Nil then
          lRole:=ARoles.AddRole(lName)
        else if not AUpdateExisting then
          lRole:=Nil;
        if Assigned(lRole) then
          begin
          if ioComments in ImportOptions then
            lRole.Comment:=lQuery.FieldByName('RDESCRIPTION').AsString;
          Inc(Result);
          end;
        end;
      lQuery.Next;
      end;
  finally
    lQuery.Free;
  end;
end;


function TSQLDBFBDDEngine.ImportGrants(AGrants: TDDGrantDefs; AList: TStrings; AUpdateExisting: Boolean): Integer;

var
  lQuery : TSQLQuery;
  lFieldLists : TStringList;
  lGrant : TDDGrantDef;
  lObjectType : TObjectType;
  lPrivilege : TDDGrantPrivilege;
  lHasPrivilege, lWithOption : Boolean;
  lObjectName, lGrantee, lFieldName, lKey : String;
  lIndex, lPart, lPos, lAdded : Integer;

  // Grant with the given properties, created when it does not exist.
  function FindOrAddGrant(aType : TObjectType; const aName, aGrantee, aFields : String; aOption : Boolean) : TDDGrantDef;

  var
    lItem : Integer;

  begin
    For lItem:=0 to AGrants.Count-1 do
      begin
      Result:=AGrants[lItem];
      if (Result.ObjectType=aType) and SameText(Result.ObjectName,aName) and SameText(Result.Grantee,aGrantee)
         and SameText(Result.FieldNames,aFields) and (Result.WithGrantOption=aOption) then
        Exit;
      end;
    Result:=AGrants.AddGrant(aType,aName,aGrantee);
    Result.FieldNames:=aFields;
    Result.WithGrantOption:=aOption;
    Inc(lAdded);
  end;

begin
  lAdded:=0;
  SetSourceInfo(AGrants.DataDictionary);
  lFieldLists:=TStringList.Create;
  try
    lQuery:=OpenQuery('SELECT P.RDB$USER AS GGRANTEE, P.RDB$PRIVILEGE AS GPRIVILEGE, P.RDB$GRANT_OPTION AS GOPTION,'
                 +' P.RDB$RELATION_NAME AS GOBJECT, P.RDB$FIELD_NAME AS GFIELD, P.RDB$OBJECT_TYPE AS GTYPE,'
                 +' CASE WHEN EXISTS (SELECT 1 FROM RDB$RELATIONS R WHERE R.RDB$RELATION_NAME = P.RDB$RELATION_NAME'
                 +'   AND R.RDB$VIEW_BLR IS NOT NULL) THEN 1 ELSE 0 END AS GISVIEW'
                 +' FROM RDB$USER_PRIVILEGES P'
                 +' WHERE P.RDB$OBJECT_TYPE IN (0, 5, 7, 9, 13, 14, 15)'
                 +' AND NOT (P.RDB$USER = COALESCE(P.RDB$GRANTOR, '''') AND P.RDB$PRIVILEGE <> ''M'')'
                 +' AND P.RDB$RELATION_NAME NOT STARTING WITH ''RDB$'' AND P.RDB$RELATION_NAME NOT STARTING WITH ''MON$'''
                 +' AND P.RDB$RELATION_NAME NOT STARTING WITH ''SEC$'' AND P.RDB$RELATION_NAME NOT STARTING WITH ''SQL$'''
                 +' ORDER BY P.RDB$RELATION_NAME, P.RDB$USER, P.RDB$GRANT_OPTION, P.RDB$PRIVILEGE, P.RDB$FIELD_NAME',[]);
    try
      While not lQuery.EOF do
        begin
        lObjectName:=Trim(lQuery.FieldByName('GOBJECT').AsString);
        lGrantee:=Trim(lQuery.FieldByName('GGRANTEE').AsString);
        lHasPrivilege:=True;
        lPrivilege:=gpSelect;
        case Trim(lQuery.FieldByName('GPRIVILEGE').AsString) of
          'S' : lPrivilege:=gpSelect;
          'I' : lPrivilege:=gpInsert;
          'U' : lPrivilege:=gpUpdate;
          'D' : lPrivilege:=gpDelete;
          'R' : lPrivilege:=gpReferences;
          'X' : lPrivilege:=gpExecute;
          'G' : lPrivilege:=gpUsage;
          'C' : lPrivilege:=gpCreate;
          'L' : lPrivilege:=gpAlter;
          'O' : lPrivilege:=gpDrop;
          'M' : lHasPrivilege:=False;
        else
          lObjectName:='';
        end;
        case lQuery.FieldByName('GTYPE').AsInteger of
          0 : if lQuery.FieldByName('GISVIEW').AsInteger=1 then
                lObjectType:=otViewDef
              else
                lObjectType:=otTable;
          5,15 : lObjectType:=otProcedureDef;
          7 : lObjectType:=otExceptionDef;
          9 : lObjectType:=otDomainDef;
          13 : lObjectType:=otRoleDef;
        else
          lObjectType:=otSequenceDef;
        end;
        if (lObjectName<>'') and InNameList(AList,lObjectName) then
          begin
          lFieldName:=Trim(lQuery.FieldByName('GFIELD').AsString);
          lWithOption:=lQuery.FieldByName('GOPTION').AsInteger<>0;
          lKey:=IntToStr(Ord(lObjectType))+#1+lObjectName+#1+lGrantee+#1+BoolToStr(lWithOption,'1','0')
                +#1+IntToStr(Ord(lPrivilege))+#1+BoolToStr(lHasPrivilege,'1','0');
          lIndex:=lFieldLists.IndexOfName(lKey);
          if lIndex<0 then
            lIndex:=lFieldLists.Add(lKey+'=');
          if lFieldName<>'' then
            begin
            lFieldLists.ValueFromIndex[lIndex]:=lFieldLists.ValueFromIndex[lIndex]+';'+lFieldName;
            end;
          end;
        lQuery.Next;
        end;
    finally
      lQuery.Free;
    end;
    For lIndex:=0 to lFieldLists.Count-1 do
      begin
      lKey:=lFieldLists.Names[lIndex];
      lFieldName:=lFieldLists.ValueFromIndex[lIndex];
      if (lFieldName<>'') and (lFieldName[1]=';') then
        Delete(lFieldName,1,1);
      lPart:=0;
      lObjectType:=otUnknown;
      lObjectName:='';
      lGrantee:='';
      lWithOption:=False;
      lPrivilege:=gpSelect;
      lHasPrivilege:=True;
      While lKey<>'' do
        begin
        lPos:=Pos(#1,lKey);
        if lPos=0 then
          lPos:=Length(lKey)+1;
        case lPart of
          0 : lObjectType:=TObjectType(StrToInt(Copy(lKey,1,lPos-1)));
          1 : lObjectName:=Copy(lKey,1,lPos-1);
          2 : lGrantee:=Copy(lKey,1,lPos-1);
          3 : lWithOption:=Copy(lKey,1,lPos-1)='1';
          4 : lPrivilege:=TDDGrantPrivilege(StrToInt(Copy(lKey,1,lPos-1)));
          5 : lHasPrivilege:=Copy(lKey,1,lPos-1)='1';
        end;
        Delete(lKey,1,lPos);
        Inc(lPart);
        end;
      lGrant:=FindOrAddGrant(lObjectType,lObjectName,lGrantee,lFieldName,lWithOption);
      if lHasPrivilege then
        lGrant.Privileges:=lGrant.Privileges+[lPrivilege];
      end;
  finally
    lFieldLists.Free;
  end;
  Result:=lAdded;
end;


function TSQLDBFBDDEngine.CreateSQLEngine: TFPDDSQLEngine;

begin
  Result:=TFPDDFBSQLEngine.Create;
  if Connected and Assigned(Connection) then
    Result.TargetVersion:=Format('%d.%d',[ServerMajor,ServerMinor]);
end;


{ ---------------------------------------------------------------------
  TFPDDFBSQLEngine
  ---------------------------------------------------------------------}

class function TFPDDFBSQLEngine.DialectName: String;

begin
  Result:=SFirebird;
end;


procedure TFPDDFBSQLEngine.FillReservedWords(AList: TStrings);

Const
  FBReservedWords : Array[0..199] of String = (
    'ADD','ADMIN','ALL','ALTER','AND','ANY','AS','AT','AVG','BEGIN',
    'BETWEEN','BIGINT','BINARY','BIT_LENGTH','BLOB','BOOLEAN','BOTH','BY','CASE','CAST',
    'CHAR','CHAR_LENGTH','CHARACTER','CHARACTER_LENGTH','CHECK','CLOSE','COLLATE','COLUMN','COMMENT','COMMIT',
    'CONNECT','CONSTRAINT','CORR','COUNT','COVAR_POP','COVAR_SAMP','CREATE','CROSS','CURRENT','CURRENT_CONNECTION',
    'CURRENT_DATE','CURRENT_ROLE','CURRENT_TIME','CURRENT_TIMESTAMP','CURRENT_TRANSACTION','CURRENT_USER','CURSOR','DATE','DAY','DEC',
    'DECFLOAT','DECIMAL','DECLARE','DEFAULT','DELETE','DELETING','DETERMINISTIC','DISCONNECT','DISTINCT','DOUBLE',
    'DROP','ELSE','END','ESCAPE','EXECUTE','EXISTS','EXTERNAL','EXTRACT','FALSE','FETCH',
    'FILTER','FLOAT','FOR','FOREIGN','FROM','FULL','FUNCTION','GDSCODE','GLOBAL','GRANT',
    'GROUP','HAVING','HOUR','IN','INDEX','INNER','INSENSITIVE','INSERT','INSERTING','INT',
    'INT128','INTEGER','INTO','IS','JOIN','LAG','LEAD','LEADING','LEFT','LIKE',
    'LOCAL','LOCALTIME','LOCALTIMESTAMP','LONG','LOWER','MAX','MERGE','MIN','MINUTE','MONTH',
    'NATIONAL','NATURAL','NCHAR','NO','NOT','NULL','NUMERIC','OCTET_LENGTH','OF','OFFSET',
    'ON','ONLY','OPEN','OR','ORDER','OUTER','OVER','PARAMETER','PLAN','POSITION',
    'POST_EVENT','PRECISION','PRIMARY','PROCEDURE','PUBLIC','RDB$DB_KEY','RDB$ERROR','RDB$GET_CONTEXT','RDB$GET_TRANSACTION_CN','RDB$RECORD_VERSION',
    'RDB$ROLE_IN_USE','RDB$SET_CONTEXT','RDB$SYSTEM_PRIVILEGE','REAL','RECORD_VERSION','RECREATE','RECURSIVE','REFERENCES','REGR_AVGX','REGR_AVGY',
    'REGR_COUNT','REGR_INTERCEPT','REGR_R2','REGR_SLOPE','REGR_SXX','REGR_SXY','REGR_SYY','RELEASE','RESETTING','RETURN',
    'RETURNING_VALUES','RETURNS','REVOKE','RIGHT','ROLLBACK','ROW','ROW_COUNT','ROWS','SAVEPOINT','SCROLL',
    'SECOND','SELECT','SENSITIVE','SET','SIMILAR','SMALLINT','SOME','SQLCODE','SQLSTATE','START',
    'STDDEV_POP','STDDEV_SAMP','SUM','TABLE','THEN','TIME','TIMESTAMP','TIMEZONE_HOUR','TIMEZONE_MINUTE','TO',
    'TRAILING','TRIGGER','TRIM','TRUE','UNBOUNDED','UNION','UNIQUE','UNKNOWN','UPDATE','UPDATING');
  FBReservedWords2 : Array[0..14] of String = (
    'UPPER','USER','USING','VALUE','VALUES','VAR_POP','VAR_SAMP','VARBINARY','VARCHAR','VARIABLE',
    'VARYING','VIEW','WHEN','WHERE','WHILE');
  FBReservedWords3 : Array[0..4] of String = (
    'WINDOW','WITH','WITHOUT','YEAR','DOMAIN');

var
  lText : String;

begin
  For lText in FBReservedWords do
    AList.Add(lText);
  For lText in FBReservedWords2 do
    AList.Add(lText);
  For lText in FBReservedWords3 do
    AList.Add(lText);
end;


function TFPDDFBSQLEngine.GetCanAlterNullability: Boolean;

begin
  Result:=TargetVersionAtLeast(3);
end;


function TFPDDFBSQLEngine.GetSupportsTransactionalDDL: Boolean;

begin
  Result:=True;
end;


function TFPDDFBSQLEngine.GetSupportsIdentity: Boolean;

begin
  Result:=TargetVersionAtLeast(3);
end;


function TFPDDFBSQLEngine.GetSupportsSchemas: Boolean;

begin
  Result:=False;
end;


function TFPDDFBSQLEngine.GetNeedsSetTerm: Boolean;

begin
  Result:=True;
end;


function TFPDDFBSQLEngine.GetMaxIdentifierLength: Integer;

begin
  if TargetVersionAtLeast(4) then
    Result:=63
  else
    Result:=31;
end;


function TFPDDFBSQLEngine.GetSupportsDomains: Boolean;

begin
  Result:=True;
end;


function TFPDDFBSQLEngine.GetSupportsEnumTypes: Boolean;

begin
  Result:=False;
end;


function TFPDDFBSQLEngine.SequenceKeyword: String;

begin
  if TargetVersionAtLeast(3) then
    Result:='SEQUENCE'
  else
    Result:='GENERATOR';
end;


function TFPDDFBSQLEngine.ObjectTypeSQL(AObjectType: TObjectType): String;

begin
  case AObjectType of
    otSequenceDefs,otSequenceDef : Result:=SequenceKeyword;
  else
    Result:=inherited ObjectTypeSQL(AObjectType);
  end;
end;


function TFPDDFBSQLEngine.FieldNameString(FD: TDDFieldDef): string;

begin
  Result:=IdentifierString(FD.FieldName);
end;


function TFPDDFBSQLEngine.TableNameString(TD: TDDTableDef): string;

begin
  Result:=IdentifierString(TD.TableName);
end;


function TFPDDFBSQLEngine.StoredName(const aName: String): String;

begin
  if NeedsQuoting(aName) then
    Result:=aName
  else
    Result:=UpperCase(aName);
end;


function TFPDDFBSQLEngine.GetSupportsComments: Boolean;

begin
  Result:=True;
end;


function TFPDDFBSQLEngine.GetSupportsExpressionIndexes: Boolean;

begin
  Result:=True;
end;


function TFPDDFBSQLEngine.FieldTypeString(ft: TFieldType; ASize, APrecision: Integer): String;

var
  lMaxPrecision : Integer;

begin
  case ft of
    ftString :
      Result:=Format('VARCHAR(%d)',[ASize]);
    ftWideString :
      Result:=Format('VARCHAR(%d) CHARACTER SET UTF8',[ASize]);
    ftFixedChar :
      Result:=Format('CHAR(%d)',[ASize]);
    ftFixedWideChar :
      Result:=Format('CHAR(%d) CHARACTER SET UTF8',[ASize]);
    ftSmallint,ftShortint,ftByte :
      Result:='SMALLINT';
    ftInteger,ftWord,ftAutoInc :
      Result:='INTEGER';
    ftLargeint,ftLongWord :
      Result:='BIGINT';
    ftBoolean :
      if TargetVersionAtLeast(3) then
        Result:='BOOLEAN'
      else
        Result:='SMALLINT';
    ftFloat,ftExtended :
      Result:='DOUBLE PRECISION';
    ftSingle :
      Result:='FLOAT';
    ftCurrency :
      Result:='NUMERIC(18,4)';
    ftBCD,ftFMTBcd :
      begin
      if TargetVersionAtLeast(4) then
        lMaxPrecision:=38
      else
        lMaxPrecision:=18;
      if (APrecision<=0) or (APrecision>lMaxPrecision) then
        APrecision:=lMaxPrecision;
      Result:=Format('NUMERIC(%d,%d)',[APrecision,ASize]);
      end;
    ftDate :
      Result:='DATE';
    ftTime :
      Result:='TIME';
    ftDateTime,ftTimeStamp :
      Result:='TIMESTAMP';
    ftBlob,ftGraphic,ftTypedBinary,ftOraBlob,ftParadoxOle,ftDBaseOle :
      Result:='BLOB SUB_TYPE BINARY';
    ftMemo,ftFmtMemo,ftOraClob :
      Result:='BLOB SUB_TYPE TEXT';
    ftWideMemo :
      Result:='BLOB SUB_TYPE TEXT CHARACTER SET UTF8';
    ftBytes :
      Result:=Format('CHAR(%d) CHARACTER SET OCTETS',[ASize]);
    ftVarBytes :
      Result:=Format('VARCHAR(%d) CHARACTER SET OCTETS',[ASize]);
    ftGuid :
      Result:='CHAR(38)';
  else
    Result:=inherited FieldTypeString(ft,ASize,APrecision);
  end;
end;


function TFPDDFBSQLEngine.UseNativeType(aDD: TFPDataDictionary; aFieldType: TFieldType; const aDBTypeName: String): Boolean;

var
  lText : String;

begin
  Result:=(aDBTypeName<>'') and ((aFieldType=ftUnknown) or UseNativeTypes(aDD));
  if not Result then
    Exit;
  lText:=UpperCase(aDBTypeName);
  if (not TargetVersionAtLeast(3)) and (Pos('BOOLEAN',lText)>0) then
    Result:=False
  else if (not TargetVersionAtLeast(4))
          and ((Pos('INT128',lText)>0) or (Pos('DECFLOAT',lText)>0) or (Pos('TIME ZONE',lText)>0)) then
    Result:=False;
end;


function TFPDDFBSQLEngine.TypeDeclaration(aFieldType: TFieldType; aSize, aPrecision: Integer; const aDBTypeName,
  aCharacterSet: String; aDD: TFPDataDictionary): String;

begin
  if UseNativeType(aDD,aFieldType,aDBTypeName) then
    Result:=aDBTypeName
  else if aCharacterSet='' then
    Result:=FieldTypeString(aFieldType,aSize,aPrecision)
  else
    case aFieldType of
      ftWideString : Result:=FieldTypeString(ftString,aSize,aPrecision);
      ftFixedWideChar : Result:=FieldTypeString(ftFixedChar,aSize,aPrecision);
      ftWideMemo : Result:=FieldTypeString(ftMemo,aSize,aPrecision);
    else
      Result:=FieldTypeString(aFieldType,aSize,aPrecision);
    end;
  if (aCharacterSet<>'') and (Pos('CHARACTER SET',UpperCase(Result))=0) then
    Result:=Result+' CHARACTER SET '+aCharacterSet;
end;


function TFPDDFBSQLEngine.FieldCheckString(FD: TDDFieldDef): String;

begin
  Result:=Trim(FD.Constraint);
  if Result<>'' then
    Result:='CHECK '+ParenthesizedSQL(Result);
end;


function TFPDDFBSQLEngine.FieldDeclarationString(FD: TDDFieldDef): String;

var
  lOptions, lText : String;
  lStart : Int64;

begin
  Result:=FieldNameString(FD);
  if FD.ComputedExpression<>'' then
    Exit(Result+' COMPUTED BY '+ParenthesizedSQL(FD.ComputedExpression));
  if FD.DomainName<>'' then
    Result:=Result+' '+IdentifierString(FD.DomainName)
  else
    Result:=Result+' '+TypeDeclaration(FD.FieldType,FD.Size,FD.Precision,FD.DBTypeName,FD.CharacterSet,FD.DataDictionary);
  if (FD.IdentityKind in [ikByDefault,ikAlways]) and TargetVersionAtLeast(3) then
    begin
    if (FD.IdentityKind=ikAlways) and TargetVersionAtLeast(4) then
      Result:=Result+' GENERATED ALWAYS AS IDENTITY'
    else
      Result:=Result+' GENERATED BY DEFAULT AS IDENTITY';
    lOptions:='';
    if (FD.IdentityStart<>0) and (FD.IdentityStart<>1) then
      begin
      lStart:=FD.IdentityStart;
      if not TargetVersionAtLeast(4) then
        Dec(lStart);
      lOptions:='START WITH '+IntToStr(lStart);
      end;
    if TargetVersionAtLeast(4) and (FD.IdentityIncrement<>0) and (FD.IdentityIncrement<>1) then
      begin
      if lOptions<>'' then
        lOptions:=lOptions+' ';
      lOptions:=lOptions+'INCREMENT BY '+IntToStr(FD.IdentityIncrement);
      end;
    if lOptions<>'' then
      Result:=Result+' ('+lOptions+')';
    end
  else if FD.DBDefault<>'' then
    Result:=Result+' DEFAULT '+FD.DBDefault;
  if FD.Required then
    Result:=Result+' NOT NULL';
  lText:=FieldCheckString(FD);
  if lText<>'' then
    Result:=Result+' '+lText;
  if FD.Collation<>'' then
    Result:=Result+' COLLATE '+FD.Collation;
end;


function TFPDDFBSQLEngine.NativeTypeToFieldType(const ADBTypeName: String; out ASize, APrecision: Integer): TFieldType;

var
  lText : String;
  lPos : Integer;
  lOctets : Boolean;

begin
  lText:=UpperCase(Trim(ADBTypeName));
  lOctets:=Pos('CHARACTER SET OCTETS',lText)>0;
  lPos:=Pos(' CHARACTER SET',lText);
  if lPos>0 then
    lText:=Trim(Copy(lText,1,lPos-1));
  lPos:=Pos(' COLLATE',lText);
  if lPos>0 then
    lText:=Trim(Copy(lText,1,lPos-1));
  ASize:=0;
  APrecision:=0;
  if Copy(lText,1,4)='BLOB' then
    begin
    if (Pos('TEXT',lText)>0) or (Pos('SUB_TYPE 1',lText)>0) then
      Result:=ftMemo
    else
      Result:=ftBlob;
    end
  else if lText='FLOAT' then
    Result:=ftSingle
  else if lText='INT128' then
    begin
    Result:=ftFMTBcd;
    APrecision:=38;
    end
  else if Copy(lText,1,8)='DECFLOAT' then
    begin
    Result:=ftFMTBcd;
    if Pos('16',lText)>0 then
      APrecision:=16
    else
      APrecision:=34;
    end
  else
    begin
    if Copy(lText,1,8)='CSTRING(' then
      lText:='VARCHAR'+Copy(lText,8,Length(lText)-7);
    Result:=inherited NativeTypeToFieldType(lText,ASize,APrecision);
    if lOctets then
      case Result of
        ftFixedChar : Result:=ftBytes;
        ftString : Result:=ftVarBytes;
      else
        ;
      end;
    end;
end;


function TFPDDFBSQLEngine.ForeignKeyActionSQL(aAction: TDDForeignKeyAction): String;

begin
  case aAction of
    faNoAction,faRestrict : Result:='NO ACTION';
    faCascade : Result:='CASCADE';
    faSetNull : Result:='SET NULL';
    faSetDefault : Result:='SET DEFAULT';
  else
    Result:='';
  end;
end;


function TFPDDFBSQLEngine.CreateIndexSQL(Index: TDDIndexDef): String;

begin
  Result:='CREATE ';
  if ixUnique in Index.Options then
    Result:=Result+'UNIQUE ';
  if (ixDescending in Index.Options)
     or ((Index.DescFields<>'') and SameText(Index.DescFields,Index.Fields)) then
    Result:=Result+'DESCENDING ';
  Result:=Result+'INDEX '+IdentifierString(Index.IndexName)+' ON '+ObjectTableReference(Index);
  if (Index.Expression<>'') and ((ixExpression in Index.Options) or (Index.Fields='')) then
    Result:=Result+' COMPUTED BY '+ParenthesizedSQL(Index.Expression)
  else
    Result:=Result+' ('+NameListString(Index.Fields)+')';
  if (Index.WhereClause<>'') and TargetVersionAtLeast(5) then
    Result:=Result+' WHERE '+Index.WhereClause;
end;


function TFPDDFBSQLEngine.CreateForeignKeySQL(ForeignKey: TDDForeignKeyDef): String;

var
  lText : String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(ForeignKey)
          +' ADD CONSTRAINT '+IdentifierString(ForeignKey.KeyName)
          +' FOREIGN KEY ('+NameListString(ForeignKey.KeyFields)+')'
          +' REFERENCES '+IdentifierString(ForeignKey.ReferencesTable)
          +' ('+NameListString(ForeignKey.ReferencedFields)+')';
  lText:=ForeignKeyActionSQL(ForeignKey.OnDelete);
  if lText<>'' then
    Result:=Result+' ON DELETE '+lText;
  lText:=ForeignKeyActionSQL(ForeignKey.OnUpdate);
  if lText<>'' then
    Result:=Result+' ON UPDATE '+lText;
end;


function TFPDDFBSQLEngine.CreateSequenceSQL(Sequence: TDDSequenceDef): String;

var
  lIncrement, lStart : Int64;

begin
  if not TargetVersionAtLeast(3) then
    Exit('CREATE GENERATOR '+IdentifierString(Sequence.SequenceName));
  Result:='CREATE SEQUENCE '+IdentifierString(Sequence.SequenceName);
  lIncrement:=Sequence.Increment;
  if lIncrement=0 then
    lIncrement:=1;
  lStart:=Sequence.StartValue;
  if TargetVersionAtLeast(4) then
    begin
    if (lStart<>0) and (lStart<>1) then
      Result:=Result+' START WITH '+IntToStr(lStart);
    end
  else if (lStart<>0) and (lStart-lIncrement<>0) then
    Result:=Result+' START WITH '+IntToStr(lStart-lIncrement);
  if lIncrement<>1 then
    Result:=Result+' INCREMENT BY '+IntToStr(lIncrement);
end;


function TFPDDFBSQLEngine.CreateDomainSQL(Domain: TDDDomainDef): String;

var
  lDD : TFPDataDictionary;

begin
  lDD:=Nil;
  if Domain.Collection is TDDDomainDefs then
    lDD:=TDDDomainDefs(Domain.Collection).DataDictionary;
  Result:='CREATE DOMAIN '+IdentifierString(Domain.DomainName)+' AS '
          +TypeDeclaration(Domain.FieldType,Domain.Size,Domain.Precision,Domain.DBTypeName,Domain.CharacterSet,lDD);
  if Domain.DefaultExpression<>'' then
    Result:=Result+' DEFAULT '+Domain.DefaultExpression;
  if Domain.Required then
    Result:=Result+' NOT NULL';
  if Trim(Domain.CheckConstraint)<>'' then
    Result:=Result+' CHECK '+ParenthesizedSQL(Domain.CheckConstraint);
  if Domain.Collation<>'' then
    Result:=Result+' COLLATE '+Domain.Collation;
end;


function TFPDDFBSQLEngine.CreateCheckConstraintSQL(ACheck: TDDCheckConstraintDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(ACheck)
          +' ADD CONSTRAINT '+IdentifierString(ACheck.ConstraintName)+' CHECK '+ParenthesizedSQL(ACheck.Expression);
end;


function TFPDDFBSQLEngine.CreateUniqueConstraintSQL(AUnique: TDDUniqueConstraintDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AUnique)
          +' ADD CONSTRAINT '+IdentifierString(AUnique.ConstraintName)
          +' UNIQUE ('+NameListString(AUnique.Fields)+')';
end;


function TFPDDFBSQLEngine.CreateViewSQL(AView: TDDViewDef): String;

begin
  Result:='CREATE OR ALTER VIEW '+IdentifierString(AView.ViewName);
  if AView.ColumnNames<>'' then
    Result:=Result+' ('+NameListString(AView.ColumnNames)+')';
  Result:=Result+' AS'+LineEnding+Trim(AView.Source);
  if AView.CheckOption<>vcNone then
    Result:=Result+LineEnding+'WITH CHECK OPTION';
end;


function TFPDDFBSQLEngine.BodySQL(const aBody: String): String;

begin
  Result:=Trim(aBody);
  if StripAs(Result)=Result then
    Result:='AS'+LineEnding+Result;
end;


function TFPDDFBSQLEngine.CreateTriggerSQL(ATrigger: TDDTriggerDef): String;

Const
  EventNames : Array[TDDTriggerEvent] of String = ('INSERT','UPDATE','DELETE','',
    'CONNECT','DISCONNECT','TRANSACTION START','TRANSACTION COMMIT','TRANSACTION ROLLBACK','ANY DDL STATEMENT');

var
  lEvent : TDDTriggerEvent;
  lEvents, lState : String;

begin
  lEvents:='';
  For lEvent in ATrigger.Events do
    if EventNames[lEvent]<>'' then
      begin
      if lEvents<>'' then
        lEvents:=lEvents+' OR ';
      lEvents:=lEvents+EventNames[lEvent];
      end;
  if ATrigger.Active then
    lState:='ACTIVE'
  else
    lState:='INACTIVE';
  Result:='CREATE OR ALTER TRIGGER '+IdentifierString(ATrigger.TriggerName);
  if ATrigger.TableName<>'' then
    Result:=Result+' FOR '+IdentifierString(ATrigger.TableName);
  Result:=Result+LineEnding+lState+' ';
  if (ATrigger.TableName<>'') or (teDDL in ATrigger.Events) then
    begin
    if ATrigger.Timing=trAfter then
      Result:=Result+'AFTER '
    else
      Result:=Result+'BEFORE ';
    end
  else
    Result:=Result+'ON ';
  Result:=Result+lEvents+' POSITION '+IntToStr(ATrigger.Position)+LineEnding+BodySQL(ATrigger.Body);
end;


function TFPDDFBSQLEngine.ProcedureParamSQL(aParam: TDDProcedureParamDef): String;

var
  lDD : TFPDataDictionary;

begin
  lDD:=Nil;
  if aParam.Collection is TDDObjectDefs then
    lDD:=TDDObjectDefs(aParam.Collection).DataDictionary;
  if (lDD=Nil) and (aParam.Collection is TDDProcedureParamDefs)
     and Assigned(TDDProcedureParamDefs(aParam.Collection).ProcedureDef)
     and (TDDProcedureParamDefs(aParam.Collection).ProcedureDef.Collection is TDDObjectDefs) then
    lDD:=TDDObjectDefs(TDDProcedureParamDefs(aParam.Collection).ProcedureDef.Collection).DataDictionary;
  Result:=IdentifierString(aParam.ParamName)+' '
          +TypeDeclaration(aParam.FieldType,aParam.Size,aParam.Precision,aParam.DBTypeName,'',lDD);
  if aParam.DefaultValue<>'' then
    Result:=Result+' DEFAULT '+aParam.DefaultValue;
end;


function TFPDDFBSQLEngine.CreateProcedureSQL(AProc: TDDProcedureDef): String;

var
  lIndex : Integer;
  lParam : TDDProcedureParamDef;
  lIn, lOut, lReturn : String;
  lDD : TFPDataDictionary;

begin
  lIn:='';
  lOut:='';
  For lIndex:=0 to AProc.Params.Count-1 do
    begin
    lParam:=AProc.Params[lIndex];
    case lParam.Direction of
      pdIn,pdInOut :
        begin
        if lIn<>'' then
          lIn:=lIn+', ';
        lIn:=lIn+ProcedureParamSQL(lParam);
        end;
      pdOut :
        begin
        if lOut<>'' then
          lOut:=lOut+', ';
        lOut:=lOut+ProcedureParamSQL(lParam);
        end;
    else
      ;
    end;
    end;
  if AProc.Kind=pkFunction then
    begin
    lDD:=Nil;
    if AProc.Collection is TDDObjectDefs then
      lDD:=TDDObjectDefs(AProc.Collection).DataDictionary;
    Result:='CREATE OR ALTER FUNCTION '+IdentifierString(AProc.ProcedureName);
    Result:=Result+' ('+lIn+')';
    lReturn:=TypeDeclaration(AProc.ReturnFieldType,0,0,AProc.ReturnType,'',lDD);
    Result:=Result+' RETURNS '+lReturn;
    if AProc.Deterministic then
      Result:=Result+' DETERMINISTIC';
    end
  else
    begin
    Result:='CREATE OR ALTER PROCEDURE '+IdentifierString(AProc.ProcedureName);
    if lIn<>'' then
      Result:=Result+' ('+lIn+')';
    if lOut<>'' then
      Result:=Result+LineEnding+'RETURNS ('+lOut+')';
    end;
  Result:=Result+LineEnding+BodySQL(AProc.Body);
end;


function TFPDDFBSQLEngine.CreateExceptionSQL(AException: TDDExceptionDef): String;

begin
  Result:='CREATE EXCEPTION '+IdentifierString(AException.ExceptionName)+' '+QuoteString(AException.Message);
end;


function TFPDDFBSQLEngine.CreateSchemaSQL(ASchema: TDDSchemaDef): String;

begin
  Result:='';
end;


function TFPDDFBSQLEngine.CreateUserTypeSQL(AUserType: TDDUserTypeDef): String;

var
  lIndex, lLen : Integer;
  lValues : String;

begin
  case AUserType.Kind of
    utEnum :
      begin
      lLen:=1;
      lValues:='';
      For lIndex:=0 to AUserType.Values.Count-1 do
        begin
        if Length(AUserType.Values[lIndex])>lLen then
          lLen:=Length(AUserType.Values[lIndex]);
        if lValues<>'' then
          lValues:=lValues+', ';
        lValues:=lValues+QuoteString(AUserType.Values[lIndex]);
        end;
      Result:='CREATE DOMAIN '+IdentifierString(AUserType.TypeName)+' AS VARCHAR('+IntToStr(lLen)+')';
      if lValues<>'' then
        Result:=Result+' CHECK (VALUE IN ('+lValues+'))';
      end;
    utAlias :
      Result:='CREATE DOMAIN '+IdentifierString(AUserType.TypeName)+' AS '
              +TypeDeclaration(AUserType.FieldType,AUserType.Size,AUserType.Precision,AUserType.DBTypeName,'',Nil);
  else
    Result:='';
  end;
end;


function TFPDDFBSQLEngine.CreateCommentSQL(AObjectType: TObjectType; const AObjectName, AComment: String): String;

var
  lPos : Integer;
  lKind : String;

begin
  lKind:=ObjectTypeSQL(AObjectType);
  if (lKind='') or (lKind='CONSTRAINT') or (lKind='SCHEMA') or (lKind='TYPE') then
    Exit('');
  lPos:=Pos('.',AObjectName);
  if ((lKind='COLUMN') or (lKind='PARAMETER')) and (lPos>0) then
    Result:='COMMENT ON '+lKind+' '+IdentifierString(Copy(AObjectName,1,lPos-1))+'.'
            +IdentifierString(Copy(AObjectName,lPos+1,Length(AObjectName)-lPos))
  else
    Result:='COMMENT ON '+lKind+' '+IdentifierString(AObjectName);
  if AComment='' then
    Result:=Result+' IS NULL'
  else
    Result:=Result+' IS '+QuoteString(AComment);
end;


function TFPDDFBSQLEngine.GrantObjectSQL(aGrant: TDDGrantDef): String;

var
  lDD : TFPDataDictionary;
  lProc : TDDProcedureDef;

begin
  case aGrant.ObjectType of
    otProcedureDef,otProcedureDefs :
      begin
      Result:='PROCEDURE ';
      lDD:=Nil;
      if aGrant.Collection is TDDObjectDefs then
        lDD:=TDDObjectDefs(aGrant.Collection).DataDictionary;
      if Assigned(lDD) then
        begin
        lProc:=lDD.Procedures.FindProcedure(aGrant.ObjectName);
        if Assigned(lProc) and (lProc.Kind=pkFunction) then
          Result:='FUNCTION ';
        end;
      end;
    otSequenceDef,otSequenceDefs : Result:=SequenceKeyword+' ';
    otExceptionDef,otExceptionDefs : Result:='EXCEPTION ';
    otDomainDef,otDomainDefs : Result:='DOMAIN ';
  else
    Result:='';
  end;
  Result:=Result+IdentifierString(aGrant.ObjectName);
end;


function TFPDDFBSQLEngine.GranteeSQL(aGrant: TDDGrantDef): String;

var
  lDD : TFPDataDictionary;
  lProc : TDDProcedureDef;

begin
  if SameText(aGrant.Grantee,'PUBLIC') then
    Exit('PUBLIC');
  Result:='';
  lDD:=Nil;
  if aGrant.Collection is TDDObjectDefs then
    lDD:=TDDObjectDefs(aGrant.Collection).DataDictionary;
  if Assigned(lDD) then
    begin
    lProc:=lDD.Procedures.FindProcedure(aGrant.Grantee);
    if Assigned(lDD.Roles.FindRole(aGrant.Grantee)) then
      Result:='ROLE '
    else if Assigned(lProc) then
      begin
      if lProc.Kind=pkFunction then
        Result:='FUNCTION '
      else
        Result:='PROCEDURE ';
      end
    else if Assigned(lDD.Triggers.FindTrigger(aGrant.Grantee)) then
      Result:='TRIGGER '
    else if Assigned(lDD.Views.FindView(aGrant.Grantee)) then
      Result:='VIEW ';
    end;
  Result:=Result+IdentifierString(aGrant.Grantee);
end;


function TFPDDFBSQLEngine.GrantPrivilegeList(aGrant: TDDGrantDef): String;

Const
  PrivilegeNames : Array[TDDGrantPrivilege] of String = ('SELECT','INSERT','UPDATE','DELETE',
    'REFERENCES','EXECUTE','USAGE','','','CREATE','ALTER','DROP');

var
  lPrivilege : TDDGrantPrivilege;

begin
  Result:='';
  For lPrivilege in aGrant.Privileges do
    if PrivilegeNames[lPrivilege]<>'' then
      begin
      if Result<>'' then
        Result:=Result+', ';
      Result:=Result+PrivilegeNames[lPrivilege];
      end;
  if Result='' then
    Result:='ALL';
  if aGrant.FieldNames<>'' then
    Result:=Result+' ('+NameListString(aGrant.FieldNames)+')';
end;


function TFPDDFBSQLEngine.CreateGrantSQL(AGrant: TDDGrantDef): String;

begin
  if AGrant.ObjectType=otRoleDef then
    begin
    Result:='GRANT '+IdentifierString(AGrant.ObjectName)+' TO '+IdentifierString(AGrant.Grantee);
    if AGrant.WithGrantOption then
      Result:=Result+' WITH ADMIN OPTION';
    end
  else
    begin
    Result:='GRANT '+GrantPrivilegeList(AGrant)+' ON '+GrantObjectSQL(AGrant)+' TO '+GranteeSQL(AGrant);
    if AGrant.WithGrantOption then
      Result:=Result+' WITH GRANT OPTION';
    end;
end;


function TFPDDFBSQLEngine.RevokeGrantSQL(AGrant: TDDGrantDef): String;

begin
  if AGrant.ObjectType=otRoleDef then
    Result:='REVOKE '+IdentifierString(AGrant.ObjectName)+' FROM '+IdentifierString(AGrant.Grantee)
  else
    Result:='REVOKE '+GrantPrivilegeList(AGrant)+' ON '+GrantObjectSQL(AGrant)+' FROM '+GranteeSQL(AGrant);
end;


function TFPDDFBSQLEngine.DropSequenceSQL(ASequence: TDDSequenceDef): String;

begin
  Result:='DROP '+SequenceKeyword+' '+IdentifierString(ASequence.SequenceName);
end;


function TFPDDFBSQLEngine.DropExceptionSQL(AException: TDDExceptionDef): String;

begin
  Result:='DROP EXCEPTION '+IdentifierString(AException.ExceptionName);
end;


function TFPDDFBSQLEngine.DropSchemaSQL(ASchema: TDDSchemaDef): String;

begin
  Result:='';
end;


function TFPDDFBSQLEngine.AddFieldSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' ADD '+FieldDeclarationString(AField);
end;


function TFPDDFBSQLEngine.AlterFieldTypeSQL(AField: TDDFieldDef): String;

var
  lText : String;

begin
  if AField.DomainName<>'' then
    lText:=IdentifierString(AField.DomainName)
  else
    lText:=TypeDeclaration(AField.FieldType,AField.Size,AField.Precision,AField.DBTypeName,AField.CharacterSet,
                       AField.DataDictionary);
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' ALTER COLUMN '+FieldNameString(AField)
          +' TYPE '+lText;
end;


function TFPDDFBSQLEngine.AlterFieldNullSQL(AField: TDDFieldDef): String;

begin
  if TargetVersionAtLeast(3) then
    begin
    Result:='ALTER TABLE '+ObjectTableReference(AField)+' ALTER COLUMN '+FieldNameString(AField);
    if AField.Required then
      Result:=Result+' SET NOT NULL'
    else
      Result:=Result+' DROP NOT NULL';
    end
  else
    begin
    Result:='UPDATE RDB$RELATION_FIELDS SET RDB$NULL_FLAG = ';
    if AField.Required then
      Result:=Result+'1'
    else
      Result:=Result+'NULL';
    Result:=Result+' WHERE RDB$RELATION_NAME = '+QuoteString(StoredName(ObjectTableName(AField)))
            +' AND RDB$FIELD_NAME = '+QuoteString(StoredName(AField.FieldName));
    end;
end;


function TFPDDFBSQLEngine.AlterFieldDefaultSQL(AField: TDDFieldDef): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' ALTER COLUMN '+FieldNameString(AField);
  if AField.DBDefault<>'' then
    Result:=Result+' SET DEFAULT '+AField.DBDefault
  else
    Result:=Result+' DROP DEFAULT';
end;


function TFPDDFBSQLEngine.RenameFieldSQL(AField: TDDFieldDef; const ANewName: String): String;

begin
  Result:='ALTER TABLE '+ObjectTableReference(AField)+' ALTER COLUMN '+FieldNameString(AField)
          +' TO '+IdentifierString(ANewName);
end;


function TFPDDFBSQLEngine.RenameTableSQL(ATable: TDDTableDef; const ANewName: String): String;

begin
  Result:='';
  Raise EDataDict.CreateFmt(SErrFBNoRenameTable,[ATable.TableName]);
end;


function TFPDDFBSQLEngine.SetSequenceValueSQL(ASequence: TDDSequenceDef; AValue: Int64): String;

var
  lIncrement : Int64;

begin
  if not TargetVersionAtLeast(3) then
    Exit('SET GENERATOR '+IdentifierString(ASequence.SequenceName)+' TO '+IntToStr(AValue));
  lIncrement:=ASequence.Increment;
  if lIncrement=0 then
    lIncrement:=1;
  if TargetVersionAtLeast(4) then
    AValue:=AValue+lIncrement;
  Result:='ALTER SEQUENCE '+IdentifierString(ASequence.SequenceName)+' RESTART WITH '+IntToStr(AValue);
end;


function TFPDDFBSQLEngine.IdentityGeneratorName(AField: TDDFieldDef): String;

begin
  if AField.SequenceName<>'' then
    Result:=AField.SequenceName
  else
    Result:=Copy('GEN_'+ObjectTableName(AField)+'_'+AField.FieldName,1,MaxIdentifierLength);
end;


function TFPDDFBSQLEngine.IdentityTriggerName(AField: TDDFieldDef): String;

begin
  Result:=Copy('TRG_'+ObjectTableName(AField)+'_'+AField.FieldName,1,MaxIdentifierLength);
end;


procedure TFPDDFBSQLEngine.CreateIdentitySQLStrings(AField: TDDFieldDef; ADDL, AProcedural: TStrings);

var
  lGenerator, lField : String;
  lIncrement : Int64;

begin
  if TargetVersionAtLeast(3) or not (AField.IdentityKind in [ikByDefault,ikAlways]) then
    Exit;
  lGenerator:=IdentifierString(IdentityGeneratorName(AField));
  lField:=FieldNameString(AField);
  lIncrement:=AField.IdentityIncrement;
  if lIncrement=0 then
    lIncrement:=1;
  ADDL.Add('CREATE GENERATOR '+lGenerator);
  if (AField.IdentityStart<>0) and (AField.IdentityStart<>lIncrement) then
    ADDL.Add('SET GENERATOR '+lGenerator+' TO '+IntToStr(AField.IdentityStart-lIncrement));
  AProcedural.Add('CREATE OR ALTER TRIGGER '+IdentifierString(IdentityTriggerName(AField))
           +' FOR '+ObjectTableReference(AField)+LineEnding
           +'ACTIVE BEFORE INSERT POSITION 0'+LineEnding
           +'AS'+LineEnding
           +'BEGIN'+LineEnding
           +'  IF (NEW.'+lField+' IS NULL) THEN'+LineEnding
           +'    NEW.'+lField+' = GEN_ID('+lGenerator+', '+IntToStr(lIncrement)+');'+LineEnding
           +'END');
end;


procedure TFPDDFBSQLEngine.CreateTableExtraSQLStrings(ATable: TDDTableDef; ADDL, AProcedural: TStrings);

var
  lIndex : Integer;

begin
  For lIndex:=0 to ATable.Fields.Count-1 do
    CreateIdentitySQLStrings(ATable.Fields[lIndex],ADDL,AProcedural);
end;


initialization
  RegisterSQLDialect(SFirebird,TFPDDFBSQLEngine);

finalization
  UnRegisterSQLDialect(SFirebird);
end.
