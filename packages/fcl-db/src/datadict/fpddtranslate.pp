{
    Data dictionary translation between SQL dialects: expressions, types and objects.
    Copyright (c) 2026 by Michael Van Canneyt, member of the Free Pascal development team.
    See the file COPYING.FPC, included in this distribution, for details about the copyright.
 **********************************************************************}
{$IFNDEF FPC_DOTTEDUNITS}
unit fpddtranslate;
{$ENDIF FPC_DOTTEDUNITS}

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.Contnrs, Data.Db, Data.Dict.Base, Data.Dict.Diff, Data.Dict.Script;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, contnrs, db, fpdatadict, fpdddiff, fpddscript;
{$ENDIF FPC_DOTTEDUNITS}

Type
  EDDTranslate = Class(EDataDict);

  // Kind of a token of an SQL expression
  TDDTokenKind = (tkIdentifier, tkQuotedIdentifier, tkString, tkNumber, tkOperator, tkSymbol, tkParameter);

  // Kind of a node of a parsed SQL expression
  TDDExprNodeKind = (enToken, enGroup, enCall, enCast);

  TDDExprNode = Class;

  { TDDExprNodes }

  TDDExprNodes = Class(TFPObjectList)
  private
    function GetNode(aIndex : Integer): TDDExprNode;
  Public
    // Create an owning list
    Constructor Create;
    // SQL text of the nodes aFrom to aTo; aTo=-1 means up to the last node
    Function SQLText(aFrom : Integer = 0; aTo : Integer = -1) : String;
    // Move the nodes aFrom to aTo to the end of aTarget
    Procedure MoveNodes(aFrom, aTo : Integer; aTarget : TDDExprNodes);
    // Index of the first node at or after aFrom that is the word aWord, -1 if none
    Function IndexOfWord(const aWord : String; aFrom : Integer = 0) : Integer;
    // Index of the first node at or after aFrom that is the symbol or operator aSymbol, -1 if none
    Function IndexOfSymbol(const aSymbol : String; aFrom : Integer = 0) : Integer;
    // Nodes of the list
    Property Nodes[aIndex : Integer] : TDDExprNode Read GetNode; default;
  end;

  { TDDExprNode }

  TDDExprNode = Class
  private
    FKind: TDDExprNodeKind;
    FTokenKind: TDDTokenKind;
    FText: String;
    FPrefix: String;
    FOpenPrefix: String;
    FClosePrefix: String;
    FTypeText: String;
    FItems: TDDExprNodes;
    function GetItems: TDDExprNodes;
  Public
    // Create a node; aText is the token text, the function name of a call or the opening bracket of a group
    Constructor Create(aKind : TDDExprNodeKind; aTokenKind : TDDTokenKind; const aText : String; const aPrefix : String = '');
    // Free the child nodes
    Destructor Destroy; override;
    // True for an unquoted identifier or keyword token equal to aWord, case insensitive
    Function IsWord(const aWord : String) : Boolean;
    // True for a symbol or operator token with text aSymbol
    Function IsSymbol(const aSymbol : String) : Boolean;
    // True for a string literal token
    Function IsString : Boolean;
    // True for a numeric literal token
    Function IsNumber : Boolean;
    // True if the node has child nodes
    Function HasItems : Boolean;
    // SQL text of the node, with its leading white space
    Function SQL : String;
    // Kind of node
    Property Kind : TDDExprNodeKind Read FKind Write FKind;
    // Kind of token, for enToken nodes
    Property TokenKind : TDDTokenKind Read FTokenKind Write FTokenKind;
    // Token text, function name of a call, opening bracket of a group (empty for the root), CAST or :: for a cast
    Property Text : String Read FText Write FText;
    // White space and comments before the node
    Property Prefix : String Read FPrefix Write FPrefix;
    // White space between a function name and its opening parenthesis
    Property OpenPrefix : String Read FOpenPrefix Write FOpenPrefix;
    // White space before the closing bracket of a group or call, or at the end of the root
    Property ClosePrefix : String Read FClosePrefix Write FClosePrefix;
    // Target type of a cast
    Property TypeText : String Read FTypeText Write FTypeText;
    // Content of a group, arguments of a call, operand of a cast
    Property Items : TDDExprNodes Read GetItems;
  end;

  TDDExpressionTranslator = Class;

  // Way a dialect concatenates strings
  TDDConcatStyle = (ccOperator, ccPlus, ccFunction);
  // Kinds of computed fields a dialect supports
  TDDComputedStorage = (cpBoth, cpVirtualOnly, cpStoredOnly);

  { TDDDialectRules }

  TDDDialectRules = Class
  private
    FToPortable : TStringList;
    FFromPortable : TStringList;
    FKeywordsToPortable : TStringList;
    FKeywordsFromPortable : TStringList;
    FCallsToPortable : TStringList;
    FCharacterSets : TStringList;
  Protected
    // Fill the function name maps, as NATIVE=PORTABLE and PORTABLE=NATIVE lines
    Procedure FillFunctionMaps(aToPortable, aFromPortable : TStrings); virtual;
    // Fill the keyword maps: native keyword to portable SQL, and portable keyword to native SQL
    Procedure FillKeywordMaps(aToPortable, aFromPortable : TStrings); virtual;
    // Fill the map of function calls without arguments to portable SQL, e.g. NOW=CURRENT_TIMESTAMP
    Procedure FillCallMap(aToPortable : TStrings); virtual;
    // Fill the character set map as NATIVE=PORTABLE lines; the first line for a portable name is its native name
    Procedure FillCharacterSets(aMap : TStrings); virtual;
    // Replace aList[aIndex..aIndex+aCount-1] by the nodes of aSQL parsed with these rules
    Procedure ReplaceBySQL(aList : TDDExprNodes; aIndex, aCount : Integer; const aSQL : String);
  Public
    // Create the rules and fill the maps
    Constructor Create; virtual;
    // Free the maps
    Destructor Destroy; override;
    // Dialect name the rules are registered for
    Class Function DialectName : String; virtual;
    // Opening quote of a quoted identifier
    Function IdentifierQuoteOpen : Char; virtual;
    // Closing quote of a quoted identifier
    Function IdentifierQuoteClose : Char; virtual;
    // True if text in double quotes is a string literal
    Function DoubleQuotedStrings : Boolean; virtual;
    // True if the dialect has the PostgreSQL :: cast operator
    Function HasDoubleColonCast : Boolean; virtual;
    // Way the dialect concatenates strings
    Function ConcatStyle : TDDConcatStyle; virtual;
    // True if TRUE and FALSE can be used as literals for aEngine
    Function HasBooleanLiterals(aEngine : TFPDDSQLEngine) : Boolean; virtual;
    // Kinds of computed fields
    Function ComputedStorage : TDDComputedStorage; virtual;
    // True if the declared type of a computed field is kept; False if the database derives it from the expression
    Function ComputedFieldTypes : Boolean; virtual;
    // True if a column default can take the next value of a sequence
    Function SequenceInDefault : Boolean; virtual;
    // True if indexes can have a WHERE clause for aEngine
    Function SupportsPartialIndexes(aEngine : TFPDDSQLEngine) : Boolean; virtual;
    // True if indexes can be declared with method aMethod
    Function SupportsIndexMethod(const aMethod : String) : Boolean; virtual;
    // True if sequences have minimum, maximum, cycle and cache options
    Function SupportsSequenceOptions : Boolean; virtual;
    // True if fields and domains can have a character set
    Function SupportsCharacterSets : Boolean; virtual;
    // Portable name (UTF8, LATIN1, ASCII, WIN1252) of a character set of the dialect, empty if unknown
    Function PortableCharacterSet(const aName : String) : String;
    // Character set of the dialect for a portable name, empty if there is none
    Function NativeCharacterSet(const aPortable : String) : String;
    // True if indexes can have non-key INCLUDE columns for aEngine
    Function SupportsIncludedFields(aEngine : TFPDDSQLEngine) : Boolean; virtual;
    // True if a sequence can be declared with a data type
    Function SupportsSequenceDataType : Boolean; virtual;
    // True if routines can be declared SQL SECURITY DEFINER or INVOKER
    Function SupportsSQLSecurity : Boolean; virtual;
    // True if routines can declare their SQL data access
    Function SupportsDataAccess : Boolean; virtual;
    // True if functions can be declared immutable, stable or volatile
    Function SupportsVolatility : Boolean; virtual;
    // True if composite types can be created
    Function SupportsCompositeTypes : Boolean; virtual;
    // True if views can be materialized
    Function SupportsMaterializedViews : Boolean; virtual;
    // True if foreign keys can be deferrable
    Function SupportsDeferrable : Boolean; virtual;
    // True if foreign keys can have a MATCH clause
    Function SupportsMatchType : Boolean; virtual;
    // True if foreign keys can have ON UPDATE actions
    Function SupportsOnUpdateActions : Boolean; virtual;
    // True if VARCHAR needs a length
    Function VarcharNeedsLength : Boolean; virtual;
    // True if an index expression must be enclosed in parentheses unless it is a function call
    Function IndexExpressionNeedsParens : Boolean; virtual;
    // True if the database creates an index for every foreign key
    Function ForeignKeyIndexes : Boolean; virtual;
    // True if domains can have a default and a check
    Function SupportsDomainConstraints : Boolean; virtual;
    // True if identity columns are always generated, without BY DEFAULT
    Function IdentityAlwaysOnly : Boolean; virtual;
    // True if national (wide) character types differ from the plain ones
    Function WideCharacterTypes : Boolean; virtual;
    // True if the single identity column of a table without primary key index is its primary key
    Function IdentityIsPrimaryKey : Boolean; virtual;
    // True if identity columns can be ALWAYS and have a start value and increment
    Function SupportsIdentityOptions : Boolean; virtual;
    // Type of an identity column, ftUnknown if any integer type can be used
    Function IdentityFieldType : TFieldType; virtual;
    // True if the indexes of unique constraints are part of the dictionary
    Function UniqueConstraintIndexes : Boolean; virtual;
    // Schema used for objects without explicit schema, empty if none
    Function DefaultSchema : String; virtual;
    // SQL for the next value of sequence aSequence, empty if the dialect cannot express it
    Function NextValueSQL(const aSequence : String) : String; virtual;
    // Portable name of native function aName, aName itself if it has no mapping
    Function PortableFunctionName(const aName : String) : String;
    // Native name of portable function aName, aName itself if it has no mapping
    Function NativeFunctionName(const aName : String) : String;
    // True if aNode is an operator or keyword that only this dialect understands
    Function IsDialectOnly(aNode : TDDExprNode) : Boolean; virtual;
    // Rewrite constructs of this dialect in aList, one level, to the portable form
    Procedure ToPortable(aTranslator : TDDExpressionTranslator; aList : TDDExprNodes); virtual;
    // Rewrite portable constructs in aList, one level, to this dialect
    Procedure FromPortable(aTranslator : TDDExpressionTranslator; aList : TDDExprNodes); virtual;
  end;
  TDDDialectRulesClass = Class of TDDDialectRules;

  { TDDFirebirdRules }

  TDDFirebirdRules = Class(TDDDialectRules)
  Protected
    Procedure FillCharacterSets(aMap : TStrings); override;
  Public
    Class Function DialectName : String; override;
    Function HasBooleanLiterals(aEngine : TFPDDSQLEngine) : Boolean; override;
    Function ComputedStorage : TDDComputedStorage; override;
    Function ComputedFieldTypes : Boolean; override;
    Function SequenceInDefault : Boolean; override;
    Function ForeignKeyIndexes : Boolean; override;
    Function SupportsPartialIndexes(aEngine : TFPDDSQLEngine) : Boolean; override;
    Function SupportsSequenceOptions : Boolean; override;
    Function SupportsMaterializedViews : Boolean; override;
    Function SupportsDeferrable : Boolean; override;
    Function SupportsMatchType : Boolean; override;
    Function NextValueSQL(const aSequence : String) : String; override;
    Procedure ToPortable(aTranslator : TDDExpressionTranslator; aList : TDDExprNodes); override;
    Procedure FromPortable(aTranslator : TDDExpressionTranslator; aList : TDDExprNodes); override;
  end;

  { TDDPostgreSQLRules }

  TDDPostgreSQLRules = Class(TDDDialectRules)
  Protected
    Procedure FillFunctionMaps(aToPortable, aFromPortable : TStrings); override;
    Procedure FillCallMap(aToPortable : TStrings); override;
    Procedure FillCharacterSets(aMap : TStrings); override;
  Public
    Class Function DialectName : String; override;
    Function HasDoubleColonCast : Boolean; override;
    Function ComputedStorage : TDDComputedStorage; override;
    Function SupportsIndexMethod(const aMethod : String) : Boolean; override;
    Function SupportsCharacterSets : Boolean; override;
    Function SupportsIncludedFields(aEngine : TFPDDSQLEngine) : Boolean; override;
    Function SupportsSequenceDataType : Boolean; override;
    Function SupportsSQLSecurity : Boolean; override;
    Function SupportsVolatility : Boolean; override;
    Function SupportsCompositeTypes : Boolean; override;
    Function SupportsMaterializedViews : Boolean; override;
    Function VarcharNeedsLength : Boolean; override;
    Function IndexExpressionNeedsParens : Boolean; override;
    Function DefaultSchema : String; override;
    Function NextValueSQL(const aSequence : String) : String; override;
    Function IsDialectOnly(aNode : TDDExprNode) : Boolean; override;
    Procedure ToPortable(aTranslator : TDDExpressionTranslator; aList : TDDExprNodes); override;
  end;

  { TDDSQLiteRules }

  TDDSQLiteRules = Class(TDDDialectRules)
  Protected
    Procedure FillFunctionMaps(aToPortable, aFromPortable : TStrings); override;
  Public
    Class Function DialectName : String; override;
    Function IdentityIsPrimaryKey : Boolean; override;
    Function SupportsIdentityOptions : Boolean; override;
    Function IdentityFieldType : TFieldType; override;
    Function UniqueConstraintIndexes : Boolean; override;
    Function SequenceInDefault : Boolean; override;
    Function SupportsSequenceOptions : Boolean; override;
    Function SupportsCharacterSets : Boolean; override;
    Function SupportsMaterializedViews : Boolean; override;
    Function SupportsDeferrable : Boolean; override;
    Function SupportsMatchType : Boolean; override;
    Function VarcharNeedsLength : Boolean; override;
    Function IndexExpressionNeedsParens : Boolean; override;
    Function NextValueSQL(const aSequence : String) : String; override;
    Procedure ToPortable(aTranslator : TDDExpressionTranslator; aList : TDDExprNodes); override;
  end;

  { TDDMySQLRules }

  TDDMySQLRules = Class(TDDDialectRules)
  Protected
    Procedure FillFunctionMaps(aToPortable, aFromPortable : TStrings); override;
    Procedure FillCallMap(aToPortable : TStrings); override;
    Procedure FillCharacterSets(aMap : TStrings); override;
  Public
    Class Function DialectName : String; override;
    Function IdentifierQuoteOpen : Char; override;
    Function IdentifierQuoteClose : Char; override;
    Function DoubleQuotedStrings : Boolean; override;
    Function ConcatStyle : TDDConcatStyle; override;
    Function SequenceInDefault : Boolean; override;
    Function ForeignKeyIndexes : Boolean; override;
    Function SupportsPartialIndexes(aEngine : TFPDDSQLEngine) : Boolean; override;
    Function SupportsSequenceOptions : Boolean; override;
    Function SupportsSQLSecurity : Boolean; override;
    Function SupportsDataAccess : Boolean; override;
    Function SupportsMaterializedViews : Boolean; override;
    Function SupportsDeferrable : Boolean; override;
    Function SupportsMatchType : Boolean; override;
    Function IndexExpressionNeedsParens : Boolean; override;
    Function NextValueSQL(const aSequence : String) : String; override;
    Procedure ToPortable(aTranslator : TDDExpressionTranslator; aList : TDDExprNodes); override;
  end;

  { TDDMSSQLRules }

  TDDMSSQLRules = Class(TDDDialectRules)
  Protected
    Procedure FillFunctionMaps(aToPortable, aFromPortable : TStrings); override;
    Procedure FillKeywordMaps(aToPortable, aFromPortable : TStrings); override;
    Procedure FillCallMap(aToPortable : TStrings); override;
  Public
    Class Function DialectName : String; override;
    Function IdentifierQuoteOpen : Char; override;
    Function IdentifierQuoteClose : Char; override;
    Function ConcatStyle : TDDConcatStyle; override;
    Function HasBooleanLiterals(aEngine : TFPDDSQLEngine) : Boolean; override;
    Function ComputedFieldTypes : Boolean; override;
    Function SupportsDomainConstraints : Boolean; override;
    Function IdentityAlwaysOnly : Boolean; override;
    Function WideCharacterTypes : Boolean; override;
    Function SequenceInDefault : Boolean; override;
    Function SupportsSequenceOptions : Boolean; override;
    Function SupportsCharacterSets : Boolean; override;
    Function SupportsIncludedFields(aEngine : TFPDDSQLEngine) : Boolean; override;
    Function SupportsSequenceDataType : Boolean; override;
    Function SupportsMaterializedViews : Boolean; override;
    Function SupportsDeferrable : Boolean; override;
    Function SupportsMatchType : Boolean; override;
    Function DefaultSchema : String; override;
    Procedure ToPortable(aTranslator : TDDExpressionTranslator; aList : TDDExprNodes); override;
    Procedure FromPortable(aTranslator : TDDExpressionTranslator; aList : TDDExprNodes); override;
  end;

  { TDDOracleRules }

  TDDOracleRules = Class(TDDDialectRules)
  Protected
    Procedure FillFunctionMaps(aToPortable, aFromPortable : TStrings); override;
    Procedure FillKeywordMaps(aToPortable, aFromPortable : TStrings); override;
    Procedure FillCharacterSets(aMap : TStrings); override;
  Public
    Class Function DialectName : String; override;
    Function HasBooleanLiterals(aEngine : TFPDDSQLEngine) : Boolean; override;
    Function ComputedStorage : TDDComputedStorage; override;
    Function WideCharacterTypes : Boolean; override;
    Function SupportsPartialIndexes(aEngine : TFPDDSQLEngine) : Boolean; override;
    Function SupportsDeferrable : Boolean; override;
    Function SupportsMatchType : Boolean; override;
    Function SupportsOnUpdateActions : Boolean; override;
    Function NextValueSQL(const aSequence : String) : String; override;
    Procedure ToPortable(aTranslator : TDDExpressionTranslator; aList : TDDExprNodes); override;
  end;

  { TDDExpressionTranslator }

  TDDExpressionTranslator = Class
  private
    FSourceDialect: String;
    FTargetDialect: String;
    FSourceRules : TDDDialectRules;
    FTargetRules : TDDDialectRules;
    FSourceEngine : TFPDDSQLEngine;
    FTargetEngine : TFPDDSQLEngine;
    FOwnsTargetEngine : Boolean;
    FDictionary: TFPDataDictionary;
    FNames : TStringList;
    FLastError: String;
    procedure SetDictionary(aValue: TFPDataDictionary);
    procedure SetTargetEngine(aValue: TFPDDSQLEngine);
    procedure CheckRules;
    function GetSourceRules : TDDDialectRules;
    function GetTargetRules : TDDDialectRules;
    function GetSourceEngine : TFPDDSQLEngine;
    function GetTargetEngine : TFPDDSQLEngine;
    procedure FreeRules;
    function IsSameDialect : Boolean;
    procedure WalkToPortable(aList : TDDExprNodes);
    procedure WalkFromPortable(aList : TDDExprNodes);
    procedure WalkCanonical(aList : TDDExprNodes);
    procedure CanonicalInLists(aList : TDDExprNodes);
    function NodesText(aList : TDDExprNodes; aFrom, aTo : Integer) : String;
    procedure TranslateCasts(aList : TDDExprNodes);
    procedure TranslateIdentifiers(aList : TDDExprNodes);
    procedure TranslateBooleans(aList : TDDExprNodes);
    procedure TranslateConcat(aList : TDDExprNodes);
    procedure CheckDialectOnly(aList : TDDExprNodes);
    function CanonicalText(aRoot : TDDExprNode) : String;
  Public
    // Create a translator from aSourceDialect to aTargetDialect
    Constructor Create(const aSourceDialect, aTargetDialect : String);
    // Free the rules and the owned engines
    Destructor Destroy; override;
    // Parse aText with the rules of the source dialect; the root node holds the expression
    Function Parse(const aText : String) : TDDExprNode;
    // Translate an expression or query; returns False and sets LastError when it cannot be translated
    Function Translate(const aText : String; out aTranslated : String) : Boolean;
    // Translate an expression or query; raises EDDTranslate when it cannot be translated
    Function TranslateText(const aText : String) : String;
    // Comparable form of an expression of the source dialect: portable, without casts and redundant parentheses
    Function CanonicalExpression(const aText : String) : String;
    // Portable type of native type aTypeName of the source dialect; ftUnknown if it is not known
    Function SourceFieldType(const aTypeName : String; out aSize, aPrecision : Integer) : TFieldType;
    // Declaration of a portable type in the target dialect, empty if it cannot be declared
    Function TargetTypeString(aType : TFieldType; aSize, aPrecision : Integer) : String;
    // Raise EDDTranslate with a message
    Procedure Error(const aMessage : String);
    // Dialect of the text to translate
    Property SourceDialect : String Read FSourceDialect;
    // Dialect to translate to
    Property TargetDialect : String Read FTargetDialect;
    // Rules of the source dialect
    Property SourceRules : TDDDialectRules Read GetSourceRules;
    // Rules of the target dialect
    Property TargetRules : TDDDialectRules Read GetTargetRules;
    // SQL engine of the source dialect, used for native type names
    Property SourceEngine : TFPDDSQLEngine Read GetSourceEngine;
    // SQL engine of the target dialect, used for types and identifiers; Nil if the dialect is not registered
    Property TargetEngine : TFPDDSQLEngine Read GetTargetEngine Write SetTargetEngine;
    // Dictionary whose table, field and view names are quoted when the target needs it
    Property Dictionary : TFPDataDictionary Read FDictionary Write SetDictionary;
    // Reason the last translation failed
    Property LastError : String Read FLastError;
  end;

  // Severity of a translation issue: adapted, lossy, or not translated
  TDDTranslateIssueKind = (tikInfo, tikWarning, tikUntranslated);

  { TDDTranslateIssue }

  TDDTranslateIssue = Class(TCollectionItem)
  private
    FKind: TDDTranslateIssueKind;
    FMessage: String;
    FObjectName: String;
    FObjectType: TObjectType;
    FPropName: String;
    FSourceText: String;
  Public
    // Readable one-line description
    Function AsString : String;
    // Severity
    Property Kind : TDDTranslateIssueKind Read FKind Write FKind;
    // Kind of object the issue is about
    Property ObjectType : TObjectType Read FObjectType Write FObjectType;
    // Name of the object; fields, constraints and indexes as Table.Name
    Property ObjectName : String Read FObjectName Write FObjectName;
    // Property the issue is about, empty for the whole object
    Property PropName : String Read FPropName Write FPropName;
    // Text in the source dialect
    Property SourceText : String Read FSourceText Write FSourceText;
    // Description of what was done
    Property Message : String Read FMessage Write FMessage;
  end;

  { TDDTranslateIssues }

  TDDTranslateIssues = Class(TCollection)
  private
    function GetIssue(aIndex : Integer): TDDTranslateIssue;
  Public
    // Create an empty list
    Constructor Create;
    // Add an issue
    Function AddIssue(aKind : TDDTranslateIssueKind; aObjectType : TObjectType; const aObjectName, aPropName,
      aSourceText, aMessage : String) : TDDTranslateIssue;
    // Index of the first issue about object aObjectName of type aObjectType, and property aPropName if given; -1 if none
    Function IndexOfIssue(aObjectType : TObjectType; const aObjectName : String; const aPropName : String = '') : Integer;
    // First issue about an object, Nil if none
    Function FindIssue(aObjectType : TObjectType; const aObjectName : String; const aPropName : String = '') : TDDTranslateIssue;
    // True if an object was left out or not translated
    Function IsUntranslated(aObjectType : TObjectType; const aObjectName : String) : Boolean;
    // Number of issues of kind aKind
    Function CountOf(aKind : TDDTranslateIssueKind) : Integer;
    // Add AsString of every issue to aList
    Procedure ToStrings(aList : TStrings);
    // Issues by index
    Property Issues[aIndex : Integer] : TDDTranslateIssue Read GetIssue; default;
  end;

  // Called for every expression; set aHandled to use aTargetText as the translation
  TDDTranslateExpressionEvent = Procedure(Sender : TObject; aObject : TPersistent; const aPropName, aSourceText : String;
                                          var aTargetText : String; var aHandled : Boolean) of object;

  // Options of the dictionary translation
  TDDTranslateOption = (toKeepGrants, toKeepCollations, toKeepCharacterSets);
  TDDTranslateOptions = Set of TDDTranslateOption;

  { TDDDictionaryTranslator }

  TDDDictionaryTranslator = Class(TComponent)
  private
    FTargetDialect: String;
    FTargetVersion: String;
    FSourceDialect: String;
    FTargetEngine: TFPDDSQLEngine;
    FOwnedEngine: TFPDDSQLEngine;
    FCollationMap: TStrings;
    FCharacterSetMap: TStrings;
    FOptions: TDDTranslateOptions;
    FIssues: TDDTranslateIssues;
    FOnTranslateSource: TDDTranslateSourceEvent;
    FOnTranslateExpression: TDDTranslateExpressionEvent;
    FExpr : TDDExpressionTranslator;
    FDD : TFPDataDictionary;
    FSource : String;
    FSchemasSupported : Boolean;
    procedure SetCharacterSetMap(aValue: TStrings);
    procedure SetCollationMap(aValue: TStrings);
    procedure SetTargetEngine(aValue: TFPDDSQLEngine);
    function Rules : TDDDialectRules;
    procedure Issue(aKind : TDDTranslateIssueKind; aObjectType : TObjectType; const aName, aProp, aText, aMessage : String);
    function TranslateExpr(aObject : TPersistent; aObjectType : TObjectType; const aName, aProp, aText : String;
      out aResult : String) : Boolean;
    function MapName(aMap : TStrings; const aName : String; out aMapped : String) : Boolean;
    function MapType(var aType : TFieldType; var aSize, aPrecision : Integer; const aDBTypeName : String;
      aObjectType : TObjectType; const aName : String) : Boolean;
    function StripSchema(const aName : String) : String;
    procedure TranslateSchemas;
    procedure TranslateUserTypes;
    procedure TranslateDomains;
    procedure InlineDomains;
    procedure MoveDomainConstraints;
    procedure TranslateSequences;
    procedure TranslateExceptions;
    procedure TranslateField(aTable : TDDTableDef; aField : TDDFieldDef);
    procedure TranslateTable(aTable : TDDTableDef);
    procedure AddIdentityPrimaryKey(aTable : TDDTableDef);
    procedure TranslateViews;
    procedure TranslateRoutines;
    procedure TranslateTriggers;
    procedure TranslateGrants;
    procedure TranslateComments;
    procedure TranslateCollation(var aCollation : String; aObjectType : TObjectType; const aName : String);
    procedure TranslateCharacterSet(var aCharacterSet : String; aObjectType : TObjectType; const aName : String);
    function TranslateProcedural(aObject : TDDObjectDef; var aSource : String; const aSourceDialect : String) : Boolean;
    function EngineRejects(aObject : TDDObjectDef) : Boolean;
    function DefaultCharacterSet(const aCharacterSet : String; out aMapped : String) : Boolean;
    procedure TranslateRoutineCharacteristics(aProc : TDDProcedureDef);
  Public
    // Create a translator with empty maps
    Constructor Create(aOwner : TComponent); override;
    // Free the maps, the issues and the owned engine
    Destructor Destroy; override;
    // Fill aTarget with aSource adapted to the target dialect; returns True if every object could be translated
    Function Translate(aSource, aTarget : TFPDataDictionary) : Boolean;
    // Create script of aSource for the target dialect, with statement terminators
    Procedure CreateScript(aSource : TFPDataDictionary; aScript : TStrings; aOptions : TDDScriptOptions = DefaultScriptOptions);
    // Create statements of aSource for the target dialect, one per item, without terminators
    Procedure CreateStatements(aSource : TFPDataDictionary; aList : TStrings; aOptions : TDDScriptOptions = DefaultScriptOptions);
    // SQL engine of the target dialect: TargetEngine if set, else an engine created for TargetDialect
    Function Engine : TFPDDSQLEngine;
    // Set TargetDialect and TargetVersion from an engine connected to the target server
    Procedure SetTargetServer(aEngine : TFPDDEngine);
    // Issues of the last translation
    Property Issues : TDDTranslateIssues Read FIssues;
  Published
    // Dialect to translate to, as registered with RegisterSQLDialect
    Property TargetDialect : String Read FTargetDialect Write FTargetDialect;
    // Server version to generate for, applied to the engine created for TargetDialect
    Property TargetVersion : String Read FTargetVersion Write FTargetVersion;
    // Dialect of the source dictionary; empty to use its SourceDialect
    Property SourceDialect : String Read FSourceDialect Write FSourceDialect;
    // SQL engine of the target; not owned. When set, TargetDialect defaults to its dialect name
    Property TargetEngine : TFPDDSQLEngine Read FTargetEngine Write SetTargetEngine;
    // Collation names of the source mapped to the target, as Source=Target lines; unmapped collations are dropped
    Property CollationMap : TStrings Read FCollationMap Write SetCollationMap;
    // Character set names of the source mapped to the target, as Source=Target lines; overrides the default mapping
    Property CharacterSetMap : TStrings Read FCharacterSetMap Write SetCharacterSetMap;
    // Translation options
    Property Options : TDDTranslateOptions Read FOptions Write FOptions;
    // Hook to translate the body of a view, procedure or trigger; ASQL holds the body
    Property OnTranslateSource : TDDTranslateSourceEvent Read FOnTranslateSource Write FOnTranslateSource;
    // Hook to translate a default, check, computed or index expression
    Property OnTranslateExpression : TDDTranslateExpressionEvent Read FOnTranslateExpression Write FOnTranslateExpression;
  end;

  { TDDTypeEquivalence }

  TDDTypeEquivalence = Class
  private
    FSourceDialect: String;
    FTargetDialect: String;
    FSourceRules : TDDDialectRules;
    FTargetRules : TDDDialectRules;
    FSourceExpr : TDDExpressionTranslator;
    FTargetExpr : TDDExpressionTranslator;
    FEngine : TFPDDSQLEngine;
    procedure FreeHelpers;
    procedure CheckHelpers;
    procedure SetSourceDialect(const aValue: String);
    procedure SetTargetDialect(const aValue: String);
    function IsCross : Boolean;
    function IsDefaultSchema(const aSchema : String) : Boolean;
  Public
    // Create an equivalence between a dictionary of aSourceDialect and one of aTargetDialect
    Constructor Create(const aSourceDialect, aTargetDialect : String);
    // Free the helpers
    Destructor Destroy; override;
    // True if two portable types are declared the same way in the target dialect
    Function FieldTypesEquivalent(aType1 : TFieldType; aSize1, aPrecision1 : Integer;
      aType2 : TFieldType; aSize2, aPrecision2 : Integer) : Boolean;
    // True if two native type names map to equivalent portable types
    Function NativeTypesEquivalent(const aSourceType, aTargetType : String) : Boolean;
    // True if an expression of the source dialect and one of the target dialect have the same canonical form
    Function ExpressionsEquivalent(const aSourceText, aTargetText : String) : Boolean;
    // True if two property values of matched objects are equivalent across the dialects
    Function ValuesEquivalent(aSource, aTarget : TObject; const aPropName, aSourceValue, aTargetValue : String) : Boolean;
    // Handler for TCustomDDDiffer.OnCompareValue
    Procedure CompareValue(Sender : TObject; aSource, aTarget : TObject; const aPropName, aSourceValue,
      aTargetValue : String; var aEqual : Boolean);
    // Dialect of the source dictionary
    Property SourceDialect : String Read FSourceDialect Write SetSourceDialect;
    // Dialect of the target dictionary
    Property TargetDialect : String Read FTargetDialect Write SetTargetDialect;
  end;

  { TDDCrossDiffer }

  TDDCrossDiffer = Class(TDDDiffer)
  private
    FEquivalence : TDDTypeEquivalence;
  protected
    procedure BeginCompare; override;
    function ValuesEqual(aSource, aTarget: TObject; const aPropName, aSourceValue, aTargetValue: String): Boolean; override;
  public
    // Free the equivalence rules
    destructor Destroy; override;
    // Equivalence rules of the last comparison, set up from the dialects of SourceDD and TargetDD
    property Equivalence : TDDTypeEquivalence read FEquivalence;
  end;

Const
  // Name used for the portable (canonical) form
  DDPortableDialect = 'ANSI';

// Register dialect rules under their dialect name, replacing an existing registration
Procedure RegisterDDDialectRules(aClass : TDDDialectRulesClass);
// Remove the dialect rules registered under aDialect
Procedure UnRegisterDDDialectRules(const aDialect : String);
// Rules class registered for aDialect, the ANSI rules if none is registered
Function FindDDDialectRules(const aDialect : String) : TDDDialectRulesClass;
// Translate an expression between two dialects; raises EDDTranslate when it cannot be translated
Function DDTranslateExpression(const aText, aSourceDialect, aTargetDialect : String) : String;
// Parse aText with the rules aRules into a root node
Function DDParseExpression(const aText : String; aRules : TDDDialectRules) : TDDExprNode;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses System.StrUtils;
{$ELSE FPC_DOTTEDUNITS}
uses strutils;
{$ENDIF FPC_DOTTEDUNITS}

Resourcestring
  SErrUnbalanced         = 'Unbalanced brackets in "%s"';
  SErrUnterminated       = 'Unterminated literal or identifier in "%s"';
  SErrCastType           = 'Type %s of a cast cannot be translated';
  SErrDialectOnly        = '%s cannot be translated from %s to %s';
  SErrNoNextValue        = 'The next value of sequence %s cannot be expressed in %s';
  SErrNoTargetDialect    = 'Dictionary translator: no target dialect set';
  SIssueDropped          = 'left out: %s';
  SIssueNotTranslated    = 'not translated: %s';
  SIssueSchemaDropped    = 'schemas are not supported by %s';
  SIssueDomainInlined    = 'domains are not supported by %s; the definition is copied into the fields';
  SIssueEnumToDomain     = 'enum type created as a domain with a check';
  SIssueEnumToCheck      = 'enum type replaced by a check on the fields';
  SIssueCompositeDropped = 'composite types are not supported by %s';
  SIssueSequenceDropped  = 'sequences are not supported by %s';
  SIssueSequenceOptions  = 'sequence options are not supported by %s';
  SIssueIdentitySequence = 'sequence of an identity column is created by the target';
  SIssueExceptionDropped = 'exceptions are not supported by %s';
  SIssueCollation        = 'collation %s has no equivalent in %s';
  SIssueCharacterSet     = 'character set %s has no equivalent in %s';
  SIssueType             = 'native type %s has no portable equivalent';
  SIssueVarchar          = 'string without length declared as memo';
  SIssueStored           = 'computed field storage changed to what %s supports';
  SIssueSequenceDefault  = 'a default from a sequence is not supported by %s';
  SIssueWhereDropped     = 'partial indexes are not supported by %s';
  SIssueMethodDropped    = 'index method %s is not supported by %s';
  SIssueMaterialized     = 'materialized views are not supported by %s';
  SIssueDeferrable       = 'deferrable foreign keys are not supported by %s';
  SIssueMatchType        = 'MATCH clauses are not supported by %s';
  SIssueOnUpdate         = 'ON UPDATE actions are not supported by %s';
  SIssueGrants           = 'grants are only kept for the same dialect';
  SIssueViewDepends      = 'depends on view %s, which was not translated';
  SIssueProcedural       = 'procedural source of dialect %s is not translated to %s';
  SIssueBooleanDefault   = 'boolean default written as a boolean literal';
  SIssueDomainChecks     = 'domains of %s have no default or check; they are copied to the fields';
  SIssueIdentityAlways   = 'identity columns of %s are always generated';
  SIssueIdentityKey      = 'identity column %s declared as primary key';
  SIssueIdentityOptions  = 'identity options are not supported by %s';
  SIssueComments         = 'comments are not supported by %s';
  SIssueUniqueIndex      = 'index of a unique constraint is not part of a %s dictionary';
  SIssueForeignKeyIndex  = 'index of a foreign key is not created by %s';
  SIssueExpressionIndex  = 'expression indexes are not supported by %s';
  SIssueIncludedFields   = 'included index columns are not supported by %s';
  SIssueSequenceDataType = 'sequence data types are not supported by %s';
  SIssueSQLSecurity      = 'SQL SECURITY of routines is not supported by %s';
  SIssueDataAccess       = 'SQL data access of routines is not supported by %s';
  SIssueVolatility       = 'volatility of functions is not supported by %s';

Const
  IdentStartChars = ['A'..'Z','a'..'z','_',#128..#255];
  IdentChars = IdentStartChars+['0'..'9','$'];
  OperatorChars = ['=','<','>','+','-','*','/','%','~','^','&','|','!','?','@','#'];
  MultiCharOperators : Array[0..21] of String = ('!~~*','~~*','!~~','->>','#>>','!~*','::','||','<>','!=','<=',
    '>=','~~','->','#>','@>','<@','~*','!~','?|','?&','=>');
  NotCallWords : Array[0..47] of String = ('AND','OR','NOT','IN','EXISTS','ANY','ALL','SOME','AS','ON','VALUES',
    'SELECT','FROM','WHERE','JOIN','THEN','ELSE','WHEN','CASE','END','IS','NULL','LIKE','BETWEEN','USING','OVER',
    'FILTER','WITHIN','ARRAY','DISTINCT','UNION','INTERSECT','EXCEPT','HAVING','BY','INTO','SET','CHECK',
    'DEFAULT','FOR','WITH','LATERAL','ILIKE','SIMILAR','ESCAPE','INNER','OUTER','CROSS');
  MultiWordTypes : Array[0..9] of String = ('character varying','char varying','double precision',
    'timestamp with time zone','timestamp without time zone','time with time zone','time without time zone',
    'national character varying','national character','bit varying');
  CharTypes = [ftString,ftFixedChar,ftWideString,ftFixedWideChar,ftMemo,ftWideMemo,ftFmtMemo,ftOraClob];
  NumericTypes = [ftBCD,ftFMTBcd];

Var
  DDDialectRules : TStringList = nil;


// Declaration of a portable type in the dialect of aEngine.
function EngineTypeString(aEngine : TFPDDSQLEngine; aType : TFieldType; aSize, aPrecision : Integer) : String;

begin
  Result:=aEngine.FieldTypeString(aType,aSize,aPrecision);
end;

{ ---------------------------------------------------------------------
  Registration
  ---------------------------------------------------------------------}

procedure RegisterDDDialectRules(aClass: TDDDialectRulesClass);

Var
  lIdx : Integer;

begin
  if not Assigned(DDDialectRules) then
    begin
    DDDialectRules:=TStringList.Create;
    DDDialectRules.Sorted:=True;
    DDDialectRules.CaseSensitive:=False;
    end;
  lIdx:=DDDialectRules.IndexOf(aClass.DialectName);
  if lIdx=-1 then
    DDDialectRules.AddObject(aClass.DialectName,TObject(aClass))
  else
    DDDialectRules.Objects[lIdx]:=TObject(aClass);
end;


procedure UnRegisterDDDialectRules(const aDialect: String);

Var
  lIdx : Integer;

begin
  if not Assigned(DDDialectRules) then
    Exit;
  lIdx:=DDDialectRules.IndexOf(aDialect);
  if lIdx<>-1 then
    DDDialectRules.Delete(lIdx);
end;


function FindDDDialectRules(const aDialect: String): TDDDialectRulesClass;

Var
  lIdx : Integer;

begin
  Result:=TDDDialectRules;
  if not Assigned(DDDialectRules) then
    Exit;
  lIdx:=DDDialectRules.IndexOf(aDialect);
  if lIdx<>-1 then
    Result:=TDDDialectRulesClass(DDDialectRules.Objects[lIdx]);
end;


function DDTranslateExpression(const aText, aSourceDialect, aTargetDialect: String): String;

Var
  lTranslator : TDDExpressionTranslator;

begin
  lTranslator:=TDDExpressionTranslator.Create(aSourceDialect,aTargetDialect);
  try
    Result:=lTranslator.TranslateText(aText);
  finally
    lTranslator.Free;
  end;
end;


// SQL engine for a dialect: the registered one, or the ANSI engine when the dialect is not registered.
function DDCreateEngine(const aDialect : String) : TFPDDSQLEngine;

Var
  lClass : TFPDDSQLEngineClass;

begin
  lClass:=FindSQLDialect(aDialect);
  if lClass=Nil then
    lClass:=TFPDDSQLEngine;
  Result:=lClass.Create;
end;


{ ---------------------------------------------------------------------
  Expression nodes
  ---------------------------------------------------------------------}

constructor TDDExprNodes.Create;

begin
  Inherited Create(True);
end;


function TDDExprNodes.GetNode(aIndex : Integer): TDDExprNode;

begin
  Result:=TDDExprNode(Items[aIndex]);
end;


function TDDExprNodes.SQLText(aFrom: Integer; aTo: Integer): String;

Var
  I : Integer;

begin
  Result:='';
  if aTo<0 then
    aTo:=Count-1;
  For I:=aFrom to aTo do
    Result:=Result+Nodes[I].SQL;
end;


procedure TDDExprNodes.MoveNodes(aFrom, aTo: Integer; aTarget: TDDExprNodes);

Var
  I : Integer;

begin
  OwnsObjects:=False;
  try
    For I:=aFrom to aTo do
      aTarget.Add(Items[I]);
    For I:=aTo downto aFrom do
      Delete(I);
  finally
    OwnsObjects:=True;
  end;
end;


function TDDExprNodes.IndexOfWord(const aWord: String; aFrom: Integer): Integer;

begin
  Result:=aFrom;
  While (Result<Count) and not Nodes[Result].IsWord(aWord) do
    Inc(Result);
  if Result>=Count then
    Result:=-1;
end;


function TDDExprNodes.IndexOfSymbol(const aSymbol: String; aFrom: Integer): Integer;

begin
  Result:=aFrom;
  While (Result<Count) and not Nodes[Result].IsSymbol(aSymbol) do
    Inc(Result);
  if Result>=Count then
    Result:=-1;
end;


constructor TDDExprNode.Create(aKind: TDDExprNodeKind; aTokenKind: TDDTokenKind; const aText: String;
  const aPrefix: String);

begin
  FKind:=aKind;
  FTokenKind:=aTokenKind;
  FText:=aText;
  FPrefix:=aPrefix;
end;


destructor TDDExprNode.Destroy;

begin
  FreeAndNil(FItems);
  inherited Destroy;
end;


function TDDExprNode.GetItems: TDDExprNodes;

begin
  if FItems=Nil then
    FItems:=TDDExprNodes.Create;
  Result:=FItems;
end;


function TDDExprNode.IsWord(const aWord: String): Boolean;

begin
  Result:=(FKind=enToken) and (FTokenKind=tkIdentifier) and SameText(FText,aWord);
end;


function TDDExprNode.IsSymbol(const aSymbol: String): Boolean;

begin
  Result:=(FKind=enToken) and (FTokenKind in [tkSymbol,tkOperator]) and (FText=aSymbol);
end;


function TDDExprNode.IsString: Boolean;

begin
  Result:=(FKind=enToken) and (FTokenKind=tkString);
end;


function TDDExprNode.IsNumber: Boolean;

begin
  Result:=(FKind=enToken) and (FTokenKind=tkNumber);
end;


function TDDExprNode.HasItems: Boolean;

begin
  Result:=Assigned(FItems) and (FItems.Count>0);
end;


function TDDExprNode.SQL: String;

Var
  lInner : String;

begin
  if Assigned(FItems) then
    lInner:=FItems.SQLText
  else
    lInner:='';
  case FKind of
    enToken :
      Result:=FPrefix+FText;
    enGroup :
      if FText='' then
        Result:=FPrefix+lInner+FClosePrefix
      else if FText='[' then
        Result:=FPrefix+'['+lInner+FClosePrefix+']'
      else
        Result:=FPrefix+'('+lInner+FClosePrefix+')';
    enCall :
      Result:=FPrefix+FText+FOpenPrefix+'('+lInner+FClosePrefix+')';
    enCast :
      Result:=FPrefix+'CAST('+TrimLeft(lInner)+' AS '+FTypeText+')';
  end;
end;


{ ---------------------------------------------------------------------
  Parser
  ---------------------------------------------------------------------}

// True if aNode is an operand an operator applies to: a literal, identifier, group, call or cast.
function IsOperand(aNode : TDDExprNode) : Boolean;

begin
  Result:=(aNode.Kind<>enToken) or (aNode.TokenKind in [tkIdentifier,tkQuotedIdentifier,tkString,tkNumber,tkParameter]);
end;


// Split aText into tokens; white space and comments go into the prefix of the next token. Returns the trailing text.
function DDTokenize(const aText : String; aRules : TDDDialectRules; aTokens : TDDExprNodes) : String;

Var
  P,lLen,lStart : Integer;
  lPrefix,lTag : String;
  C,lQuote : Char;
  lKind : TDDTokenKind;
  lFound : Boolean;
  lOp : String;

  procedure AddToken(aKind : TDDTokenKind; const aToken : String);

  begin
    aTokens.Add(TDDExprNode.Create(enToken,aKind,aToken,lPrefix));
    lPrefix:='';
  end;

  // Position after a quoted text starting at P with quote aQuote; doubled quotes are part of the text.
  function SkipQuoted(aQuote : Char) : Integer;

  begin
    Result:=P+1;
    While True do
      begin
      if Result>lLen then
        Raise EDDTranslate.CreateFmt(SErrUnterminated,[aText]);
      if aText[Result]=aQuote then
        begin
        if (Result<lLen) and (aText[Result+1]=aQuote) then
          Inc(Result,2)
        else
          Exit(Result+1);
        end
      else
        Inc(Result);
      end;
  end;

begin
  lLen:=Length(aText);
  P:=1;
  lPrefix:='';
  While P<=lLen do
    begin
    C:=aText[P];
    lStart:=P;
    if C in [' ',#9,#10,#13] then
      begin
      While (P<=lLen) and (aText[P] in [' ',#9,#10,#13]) do
        Inc(P);
      lPrefix:=lPrefix+Copy(aText,lStart,P-lStart);
      end
    else if (C='-') and (P<lLen) and (aText[P+1]='-') then
      begin
      While (P<=lLen) and not (aText[P] in [#10,#13]) do
        Inc(P);
      lPrefix:=lPrefix+Copy(aText,lStart,P-lStart);
      end
    else if (C='/') and (P<lLen) and (aText[P+1]='*') then
      begin
      P:=PosEx('*/',aText,P+2);
      if P=0 then
        P:=lLen+1
      else
        Inc(P,2);
      lPrefix:=lPrefix+Copy(aText,lStart,P-lStart);
      end
    else if (C=aRules.IdentifierQuoteOpen) and not ((C='"') and aRules.DoubleQuotedStrings) then
      begin
      lQuote:=aRules.IdentifierQuoteClose;
      P:=SkipQuoted(lQuote);
      AddToken(tkQuotedIdentifier,Copy(aText,lStart,P-lStart));
      end
    else if (C='''') or ((C='"') and aRules.DoubleQuotedStrings) then
      begin
      P:=SkipQuoted(C);
      AddToken(tkString,Copy(aText,lStart,P-lStart));
      end
    else if (C in ['E','e','N','n']) and (P<lLen) and (aText[P+1]='''') then
      begin
      Inc(P);
      P:=SkipQuoted('''');
      AddToken(tkString,Copy(aText,lStart,P-lStart));
      end
    else if (C='$') and (P<lLen) and (aText[P+1] in ['$','A'..'Z','a'..'z','_']) and aRules.HasDoubleColonCast then
      begin
      lTag:='$';
      Inc(P);
      While (P<=lLen) and (aText[P]<>'$') do
        begin
        lTag:=lTag+aText[P];
        Inc(P);
        end;
      lTag:=lTag+'$';
      P:=PosEx(lTag,aText,P+1);
      if P=0 then
        Raise EDDTranslate.CreateFmt(SErrUnterminated,[aText]);
      P:=P+Length(lTag);
      AddToken(tkString,Copy(aText,lStart,P-lStart));
      end
    else if (C in ['0'..'9']) or ((C='.') and (P<lLen) and (aText[P+1] in ['0'..'9'])) then
      begin
      While (P<=lLen) and (aText[P] in ['0'..'9','.']) do
        Inc(P);
      if (P<=lLen) and (aText[P] in ['e','E']) and (P<lLen) and (aText[P+1] in ['0'..'9','+','-']) then
        begin
        Inc(P,2);
        While (P<=lLen) and (aText[P] in ['0'..'9']) do
          Inc(P);
        end;
      AddToken(tkNumber,Copy(aText,lStart,P-lStart));
      end
    else if C in IdentStartChars then
      begin
      While (P<=lLen) and (aText[P] in IdentChars) do
        Inc(P);
      AddToken(tkIdentifier,Copy(aText,lStart,P-lStart));
      end
    else if (C=':') and (P<lLen) and (aText[P+1] in IdentStartChars) then
      begin
      Inc(P);
      While (P<=lLen) and (aText[P] in IdentChars) do
        Inc(P);
      AddToken(tkParameter,Copy(aText,lStart,P-lStart));
      end
    else if C in ['(',')',',','.',';','[',']'] then
      begin
      Inc(P);
      AddToken(tkSymbol,C);
      end
    else
      begin
      lFound:=False;
      For lOp in MultiCharOperators do
        if (not lFound) and (Copy(aText,P,Length(lOp))=lOp) then
          begin
          lFound:=True;
          Inc(P,Length(lOp));
          AddToken(tkOperator,lOp);
          end;
      if not lFound then
        begin
        if C in OperatorChars then
          lKind:=tkOperator
        else
          lKind:=tkSymbol;
        Inc(P);
        AddToken(lKind,C);
        end;
      end;
    end;
  Result:=lPrefix;
end;


// True if aWord may not be the name of a function call.
function IsNotCallWord(const aWord : String) : Boolean;

Var
  S : String;

begin
  Result:=False;
  For S in NotCallWords do
    if SameText(S,aWord) then
      Exit(True);
end;


// Index of the first node of the identifier chain a.b.c that ends at aIndex.
function ChainStart(aList : TDDExprNodes; aIndex : Integer) : Integer;

begin
  Result:=aIndex;
  While (Result>=2) and aList[Result-1].IsSymbol('.')
        and (aList[Result-2].Kind=enToken) and (aList[Result-2].TokenKind in [tkIdentifier,tkQuotedIdentifier]) do
    Dec(Result,2);
end;


// Turn identifier + group into calls, CAST calls into casts and x::type into casts, one level.
procedure StructureList(aList : TDDExprNodes; aRules : TDDDialectRules);

Var
  I,J,K,lAs : Integer;
  N,G,lCast : TDDExprNode;
  lType,lWord : String;
  lMore : Boolean;

  // True if aPhrase is a multi-word type name or the start of one.
  function IsTypePrefix(const aPhrase : String) : Boolean;

  Var
    S : String;

  begin
    Result:=False;
    For S in MultiWordTypes do
      if AnsiStartsText(aPhrase+' ',S+' ') then
        Exit(True);
  end;

begin
  I:=0;
  While I<aList.Count-1 do
    begin
    N:=aList[I];
    G:=aList[I+1];
    if (N.Kind=enToken) and (N.TokenKind in [tkIdentifier,tkQuotedIdentifier]) and (G.Kind=enGroup) and (G.Text='(')
       and not ((N.TokenKind=tkIdentifier) and IsNotCallWord(N.Text)) then
      begin
      N.Kind:=enCall;
      N.OpenPrefix:=G.Prefix;
      N.ClosePrefix:=G.ClosePrefix;
      G.Items.MoveNodes(0,G.Items.Count-1,N.Items);
      aList.Delete(I+1);
      if SameText(N.Text,'CAST') then
        begin
        lAs:=-1;
        For J:=0 to N.Items.Count-1 do
          if N.Items[J].IsWord('AS') then
            lAs:=J;
        if lAs>0 then
          begin
          N.Kind:=enCast;
          N.TypeText:=Trim(N.Items.SQLText(lAs+1));
          For J:=N.Items.Count-1 downto lAs do
            N.Items.Delete(J);
          end;
        end;
      end;
    Inc(I);
    end;
  if not aRules.HasDoubleColonCast then
    Exit;
  I:=1;
  While I<aList.Count do
    begin
    if aList[I].IsSymbol('::') and (I+1<aList.Count) and IsOperand(aList[I-1]) then
      begin
      J:=I+1;
      lType:='';
      if (aList[J].Kind=enToken) and (aList[J].TokenKind in [tkIdentifier,tkQuotedIdentifier]) then
        begin
        lType:=aList[J].Text;
        Inc(J);
        lMore:=True;
        While lMore and (J<aList.Count) do
          begin
          lMore:=False;
          if aList[J].IsSymbol('.') and (J+1<aList.Count) and (aList[J+1].Kind=enToken)
             and (aList[J+1].TokenKind in [tkIdentifier,tkQuotedIdentifier]) then
            begin
            lType:=lType+'.'+aList[J+1].Text;
            Inc(J,2);
            lMore:=True;
            end
          else if (aList[J].Kind=enToken) and (aList[J].TokenKind=tkIdentifier) then
            begin
            lWord:=lType+' '+aList[J].Text;
            if IsTypePrefix(lWord) then
              begin
              lType:=lWord;
              Inc(J);
              lMore:=True;
              end;
            end;
          end;
        end
      else if (aList[J].Kind=enCall) then
        begin
        lType:=Trim(aList[J].SQL);
        Inc(J);
        end;
      if lType<>'' then
        begin
        if (J<aList.Count) and (aList[J].Kind=enGroup) and (aList[J].Text='(') then
          begin
          lType:=lType+Trim(aList[J].SQL);
          Inc(J);
          end;
        While (J<aList.Count) and (aList[J].Kind=enGroup) and (aList[J].Text='[') do
          begin
          lType:=lType+Trim(aList[J].SQL);
          Inc(J);
          end;
        K:=ChainStart(aList,I-1);
        lCast:=TDDExprNode.Create(enCast,tkOperator,'::',aList[K].Prefix);
        aList[K].Prefix:='';
        lCast.TypeText:=lType;
        For lAs:=J-1 downto I do
          aList.Delete(lAs);
        aList.MoveNodes(K,I-1,lCast.Items);
        aList.Insert(K,lCast);
        I:=K;
        end;
      end;
    Inc(I);
    end;
end;


// Build nested groups from the tokens, starting at aPos, until the closing bracket aClose (#0 for the end).
procedure BuildGroup(aTokens : TDDExprNodes; var aPos : Integer; aGroup : TDDExprNode; aClose : Char;
  aRules : TDDDialectRules; const aText : String);

Var
  N,G : TDDExprNode;

begin
  While aPos<aTokens.Count do
    begin
    N:=aTokens[aPos];
    Inc(aPos);
    if N.IsSymbol('(') or N.IsSymbol('[') then
      begin
      G:=TDDExprNode.Create(enGroup,tkSymbol,N.Text,N.Prefix);
      aGroup.Items.Add(G);
      if N.Text='(' then
        BuildGroup(aTokens,aPos,G,')',aRules,aText)
      else
        BuildGroup(aTokens,aPos,G,']',aRules,aText);
      end
    else if N.IsSymbol(')') or N.IsSymbol(']') then
      begin
      if (aClose=#0) or (N.Text<>aClose) then
        Raise EDDTranslate.CreateFmt(SErrUnbalanced,[aText]);
      aGroup.ClosePrefix:=N.Prefix;
      StructureList(aGroup.Items,aRules);
      Exit;
      end
    else
      aGroup.Items.Add(TDDExprNode.Create(enToken,N.TokenKind,N.Text,N.Prefix));
    end;
  if aClose<>#0 then
    Raise EDDTranslate.CreateFmt(SErrUnbalanced,[aText]);
  StructureList(aGroup.Items,aRules);
end;


function DDParseExpression(const aText: String; aRules: TDDDialectRules): TDDExprNode;

Var
  lTokens : TDDExprNodes;
  lPos : Integer;
  lTrailing : String;

begin
  lTokens:=TDDExprNodes.Create;
  Result:=TDDExprNode.Create(enGroup,tkSymbol,'');
  try
    lTrailing:=DDTokenize(aText,aRules,lTokens);
    lPos:=0;
    BuildGroup(lTokens,lPos,Result,#0,aRules,aText);
    Result.ClosePrefix:=lTrailing;
  except
    Result.Free;
    lTokens.Free;
    Raise;
  end;
  lTokens.Free;
end;


{ ---------------------------------------------------------------------
  Node helpers
  ---------------------------------------------------------------------}

// Arguments of a call split at the top-level commas, as SQL texts.
procedure SplitArguments(aCall : TDDExprNode; aArgs : TStrings);

Var
  I,lStart : Integer;

begin
  aArgs.Clear;
  if not aCall.HasItems then
    Exit;
  lStart:=0;
  For I:=0 to aCall.Items.Count-1 do
    if aCall.Items[I].IsSymbol(',') then
      begin
      aArgs.Add(Trim(aCall.Items.SQLText(lStart,I-1)));
      lStart:=I+1;
      end;
  aArgs.Add(Trim(aCall.Items.SQLText(lStart)));
end;


// Number of arguments of a call.
function ArgumentCount(aCall : TDDExprNode) : Integer;

Var
  I : Integer;

begin
  if not aCall.HasItems then
    Exit(0);
  Result:=1;
  For I:=0 to aCall.Items.Count-1 do
    if aCall.Items[I].IsSymbol(',') then
      Inc(Result);
end;


// Text of a string literal without quotes.
function StringValue(const aLiteral : String) : String;

Var
  S : String;

begin
  S:=aLiteral;
  if (S<>'') and (S[1] in ['E','e','N','n']) then
    Delete(S,1,1);
  Result:=S;
  if (Length(S)>=2) and (S[1] in ['''','"']) then
    begin
    Result:=Copy(S,2,Length(S)-2);
    Result:=StringReplace(Result,S[1]+S[1],S[1],[rfReplaceAll]);
    end;
end;


// Name without the identifier quotes aOpen and aClose.
function UnquoteIdentifier(const aName : String; aOpen, aClose : Char) : String;

begin
  Result:=aName;
  if (Length(Result)>=2) and (Result[1]=aOpen) and (Result[Length(Result)]=aClose) then
    begin
    Result:=Copy(Result,2,Length(Result)-2);
    Result:=StringReplace(Result,aClose+aClose,aClose,[rfReplaceAll]);
    end;
end;


// Sequence name of a NEXTVAL argument: a string literal, identifier or quoted identifier.
function SequenceArgument(aNode : TDDExprNode; aRules : TDDDialectRules) : String;

begin
  Result:='';
  if aNode.Kind=enCast then
    begin
    if aNode.Items.Count=1 then
      Result:=SequenceArgument(aNode.Items[0],aRules);
    end
  else if aNode.IsString then
    Result:=StringValue(aNode.Text)
  else if (aNode.Kind=enToken) and (aNode.TokenKind=tkQuotedIdentifier) then
    Result:=UnquoteIdentifier(aNode.Text,aRules.IdentifierQuoteOpen,aRules.IdentifierQuoteClose)
  else if (aNode.Kind=enToken) and (aNode.TokenKind=tkIdentifier) then
    Result:=aNode.Text;
end;


// Replace aList[aIndex..aIndex+aCount-1] by a portable NEXTVAL call for aSequence.
procedure ReplaceByNextVal(aList : TDDExprNodes; aIndex, aCount : Integer; const aSequence : String);

Var
  N : TDDExprNode;
  I : Integer;

begin
  N:=TDDExprNode.Create(enCall,tkIdentifier,'NEXTVAL',aList[aIndex].Prefix);
  N.Items.Add(TDDExprNode.Create(enToken,tkIdentifier,aSequence));
  For I:=aIndex+aCount-1 downto aIndex do
    aList.Delete(I);
  aList.Insert(aIndex,N);
end;


// Convert SUBSTRING(a FROM b FOR c) in call aNode to SUBSTRING(a, b, c).
procedure SubstringFromForToCommas(aNode : TDDExprNode);

Var
  I : Integer;

begin
  if not aNode.HasItems then
    Exit;
  For I:=0 to aNode.Items.Count-1 do
    if aNode.Items[I].IsWord('FROM') or aNode.Items[I].IsWord('FOR') then
      begin
      aNode.Items[I].TokenKind:=tkSymbol;
      aNode.Items[I].Text:=',';
      aNode.Items[I].Prefix:='';
      if I+1<aNode.Items.Count then
        aNode.Items[I+1].Prefix:=' ';
      end;
end;


// Convert SUBSTRING(a, b, c) in call aNode to SUBSTRING(a FROM b FOR c).
procedure SubstringCommasToFromFor(aNode : TDDExprNode);

Var
  I,lCount : Integer;

begin
  if not aNode.HasItems then
    Exit;
  lCount:=0;
  For I:=0 to aNode.Items.Count-1 do
    if aNode.Items[I].IsSymbol(',') then
      begin
      Inc(lCount);
      aNode.Items[I].TokenKind:=tkIdentifier;
      aNode.Items[I].Prefix:=' ';
      if lCount=1 then
        aNode.Items[I].Text:='FROM'
      else
        aNode.Items[I].Text:='FOR';
      end;
end;


{ ---------------------------------------------------------------------
  TDDDialectRules
  ---------------------------------------------------------------------}

constructor TDDDialectRules.Create;

  function NewMap : TStringList;

  begin
    Result:=TStringList.Create;
    Result.CaseSensitive:=False;
  end;

begin
  FToPortable:=NewMap;
  FFromPortable:=NewMap;
  FKeywordsToPortable:=NewMap;
  FKeywordsFromPortable:=NewMap;
  FCallsToPortable:=NewMap;
  FCharacterSets:=NewMap;
  FillFunctionMaps(FToPortable,FFromPortable);
  FillKeywordMaps(FKeywordsToPortable,FKeywordsFromPortable);
  FillCallMap(FCallsToPortable);
  FillCharacterSets(FCharacterSets);
end;


destructor TDDDialectRules.Destroy;

begin
  FreeAndNil(FToPortable);
  FreeAndNil(FFromPortable);
  FreeAndNil(FKeywordsToPortable);
  FreeAndNil(FKeywordsFromPortable);
  FreeAndNil(FCallsToPortable);
  FreeAndNil(FCharacterSets);
  inherited Destroy;
end;


class function TDDDialectRules.DialectName: String;

begin
  Result:='ANSI';
end;


procedure TDDDialectRules.FillFunctionMaps(aToPortable, aFromPortable: TStrings);

begin
  aToPortable.Add('CHARACTER_LENGTH=CHAR_LENGTH');
  aToPortable.Add('CEIL=CEILING');
end;


procedure TDDDialectRules.FillKeywordMaps(aToPortable, aFromPortable: TStrings);

begin
end;


procedure TDDDialectRules.FillCallMap(aToPortable: TStrings);

begin
end;


procedure TDDDialectRules.ReplaceBySQL(aList: TDDExprNodes; aIndex, aCount: Integer; const aSQL: String);

Var
  lRoot : TDDExprNode;
  lPrefix : String;
  I : Integer;

begin
  lPrefix:=aList[aIndex].Prefix;
  For I:=aIndex+aCount-1 downto aIndex do
    aList.Delete(I);
  lRoot:=DDParseExpression(aSQL,Self);
  try
    if lRoot.HasItems then
      lRoot.Items[0].Prefix:=lPrefix;
    For I:=lRoot.Items.Count-1 downto 0 do
      begin
      lRoot.Items.OwnsObjects:=False;
      aList.Insert(aIndex,lRoot.Items[I]);
      lRoot.Items.Delete(I);
      lRoot.Items.OwnsObjects:=True;
      end;
  finally
    lRoot.Free;
  end;
end;


function TDDDialectRules.IdentifierQuoteOpen: Char;

begin
  Result:='"';
end;


function TDDDialectRules.IdentifierQuoteClose: Char;

begin
  Result:='"';
end;


function TDDDialectRules.DoubleQuotedStrings: Boolean;

begin
  Result:=False;
end;


function TDDDialectRules.HasDoubleColonCast: Boolean;

begin
  Result:=False;
end;


function TDDDialectRules.ConcatStyle: TDDConcatStyle;

begin
  Result:=ccOperator;
end;


function TDDDialectRules.HasBooleanLiterals(aEngine: TFPDDSQLEngine): Boolean;

begin
  Result:=True;
end;


function TDDDialectRules.ComputedStorage: TDDComputedStorage;

begin
  Result:=cpBoth;
end;


function TDDDialectRules.ComputedFieldTypes: Boolean;

begin
  Result:=True;
end;


function TDDDialectRules.SequenceInDefault: Boolean;

begin
  Result:=True;
end;


function TDDDialectRules.SupportsPartialIndexes(aEngine: TFPDDSQLEngine): Boolean;

begin
  Result:=True;
end;


function TDDDialectRules.SupportsIndexMethod(const aMethod: String): Boolean;

begin
  Result:=(aMethod='') or SameText(aMethod,'btree');
end;


function TDDDialectRules.SupportsSequenceOptions: Boolean;

begin
  Result:=True;
end;


function TDDDialectRules.SupportsCharacterSets: Boolean;

begin
  Result:=True;
end;


procedure TDDDialectRules.FillCharacterSets(aMap: TStrings);

begin
end;


function TDDDialectRules.PortableCharacterSet(const aName: String): String;

begin
  Result:=FCharacterSets.Values[aName];
end;


function TDDDialectRules.NativeCharacterSet(const aPortable: String): String;

Var
  I : Integer;

begin
  Result:='';
  For I:=0 to FCharacterSets.Count-1 do
    if SameText(FCharacterSets.ValueFromIndex[I],aPortable) then
      Exit(FCharacterSets.Names[I]);
end;


function TDDDialectRules.SupportsIncludedFields(aEngine: TFPDDSQLEngine): Boolean;

begin
  Result:=False;
end;


function TDDDialectRules.SupportsSequenceDataType: Boolean;

begin
  Result:=False;
end;


function TDDDialectRules.SupportsSQLSecurity: Boolean;

begin
  Result:=False;
end;


function TDDDialectRules.SupportsDataAccess: Boolean;

begin
  Result:=False;
end;


function TDDDialectRules.SupportsVolatility: Boolean;

begin
  Result:=False;
end;


function TDDDialectRules.SupportsCompositeTypes: Boolean;

begin
  Result:=False;
end;


function TDDDialectRules.SupportsMaterializedViews: Boolean;

begin
  Result:=True;
end;


function TDDDialectRules.SupportsDeferrable: Boolean;

begin
  Result:=True;
end;


function TDDDialectRules.SupportsMatchType: Boolean;

begin
  Result:=True;
end;


function TDDDialectRules.SupportsOnUpdateActions: Boolean;

begin
  Result:=True;
end;


function TDDDialectRules.VarcharNeedsLength: Boolean;

begin
  Result:=True;
end;


function TDDDialectRules.ForeignKeyIndexes: Boolean;

begin
  Result:=False;
end;


function TDDDialectRules.SupportsDomainConstraints: Boolean;

begin
  Result:=True;
end;


function TDDDialectRules.IdentityAlwaysOnly: Boolean;

begin
  Result:=False;
end;


function TDDDialectRules.WideCharacterTypes: Boolean;

begin
  Result:=False;
end;


function TDDDialectRules.IdentityIsPrimaryKey: Boolean;

begin
  Result:=False;
end;


function TDDDialectRules.SupportsIdentityOptions: Boolean;

begin
  Result:=True;
end;


function TDDDialectRules.IdentityFieldType: TFieldType;

begin
  Result:=ftUnknown;
end;


function TDDDialectRules.UniqueConstraintIndexes: Boolean;

begin
  Result:=True;
end;


function TDDDialectRules.IndexExpressionNeedsParens: Boolean;

begin
  Result:=False;
end;


function TDDDialectRules.DefaultSchema: String;

begin
  Result:='';
end;


function TDDDialectRules.NextValueSQL(const aSequence: String): String;

begin
  Result:='NEXT VALUE FOR '+aSequence;
end;


function TDDDialectRules.PortableFunctionName(const aName: String): String;

begin
  Result:=FToPortable.Values[aName];
  if Result='' then
    Result:=aName;
end;


function TDDDialectRules.NativeFunctionName(const aName: String): String;

begin
  Result:=FFromPortable.Values[aName];
  if Result='' then
    Result:=aName;
end;


function TDDDialectRules.IsDialectOnly(aNode: TDDExprNode): Boolean;

begin
  Result:=aNode.IsSymbol('::');
end;


procedure TDDDialectRules.ToPortable(aTranslator: TDDExpressionTranslator; aList: TDDExprNodes);

Var
  I : Integer;
  N : TDDExprNode;
  S : String;

begin
  I:=0;
  While I<aList.Count do
    begin
    N:=aList[I];
    if (N.Kind=enToken) and (N.TokenKind=tkIdentifier) and (FKeywordsToPortable.IndexOfName(N.Text)<>-1)
       and not ((I>0) and aList[I-1].IsSymbol('.')) then
      ReplaceBySQL(aList,I,1,FKeywordsToPortable.Values[N.Text])
    else if N.Kind=enCall then
      begin
      if (not N.HasItems) and (FCallsToPortable.IndexOfName(N.Text)<>-1) then
        ReplaceBySQL(aList,I,1,FCallsToPortable.Values[N.Text])
      else if SameText(N.Text,'NEXTVAL') and (ArgumentCount(N)=1) then
        begin
        S:=SequenceArgument(N.Items[0],Self);
        if S<>'' then
          ReplaceByNextVal(aList,I,1,S);
        end
      else
        N.Text:=PortableFunctionName(N.Text);
      end
    else if N.IsWord('NEXT') and (I+3<aList.Count) and aList[I+1].IsWord('VALUE') and aList[I+2].IsWord('FOR') then
      ReplaceByNextVal(aList,I,4,SequenceArgument(aList[I+3],Self));
    Inc(I);
    end;
end;


procedure TDDDialectRules.FromPortable(aTranslator: TDDExpressionTranslator; aList: TDDExprNodes);

Var
  I : Integer;
  N : TDDExprNode;
  S : String;

begin
  I:=0;
  While I<aList.Count do
    begin
    N:=aList[I];
    if (N.Kind=enToken) and (N.TokenKind=tkIdentifier) and (FKeywordsFromPortable.IndexOfName(N.Text)<>-1)
       and not ((I>0) and aList[I-1].IsSymbol('.')) then
      ReplaceBySQL(aList,I,1,FKeywordsFromPortable.Values[N.Text])
    else if N.Kind=enCall then
      begin
      if SameText(N.Text,'NEXTVAL') and (ArgumentCount(N)=1) then
        begin
        S:=NextValueSQL(SequenceArgument(N.Items[0],Self));
        if S='' then
          aTranslator.Error(Format(SErrNoNextValue,[N.Items.SQLText,DialectName]));
        ReplaceBySQL(aList,I,1,S);
        end
      else
        N.Text:=NativeFunctionName(N.Text);
      end;
    Inc(I);
    end;
end;


{ TDDFirebirdRules }

class function TDDFirebirdRules.DialectName: String;

begin
  Result:='Firebird';
end;


procedure TDDFirebirdRules.FillCharacterSets(aMap: TStrings);

begin
  aMap.Add('UTF8=UTF8');
  aMap.Add('UNICODE_FSS=UTF8');
  aMap.Add('ISO8859_1=LATIN1');
  aMap.Add('ASCII=ASCII');
  aMap.Add('WIN1252=WIN1252');
end;


function TDDFirebirdRules.HasBooleanLiterals(aEngine: TFPDDSQLEngine): Boolean;

begin
  Result:=(aEngine=Nil) or aEngine.TargetVersionAtLeast(3);
end;


function TDDFirebirdRules.ComputedStorage: TDDComputedStorage;

begin
  Result:=cpVirtualOnly;
end;


function TDDFirebirdRules.ComputedFieldTypes: Boolean;

begin
  Result:=False;
end;


function TDDFirebirdRules.ForeignKeyIndexes: Boolean;

begin
  Result:=True;
end;


function TDDFirebirdRules.SequenceInDefault: Boolean;

begin
  Result:=False;
end;


function TDDFirebirdRules.SupportsPartialIndexes(aEngine: TFPDDSQLEngine): Boolean;

begin
  Result:=(aEngine=Nil) or aEngine.TargetVersionAtLeast(5);
end;


function TDDFirebirdRules.SupportsSequenceOptions: Boolean;

begin
  Result:=False;
end;


function TDDFirebirdRules.SupportsMaterializedViews: Boolean;

begin
  Result:=False;
end;


function TDDFirebirdRules.SupportsDeferrable: Boolean;

begin
  Result:=False;
end;


function TDDFirebirdRules.SupportsMatchType: Boolean;

begin
  Result:=False;
end;


function TDDFirebirdRules.NextValueSQL(const aSequence: String): String;

begin
  Result:='NEXT VALUE FOR '+aSequence;
end;


procedure TDDFirebirdRules.ToPortable(aTranslator: TDDExpressionTranslator; aList: TDDExprNodes);

Var
  I : Integer;
  N : TDDExprNode;
  lArgs : TStringList;

begin
  lArgs:=TStringList.Create;
  try
    For I:=0 to aList.Count-1 do
      begin
      N:=aList[I];
      if N.Kind<>enCall then
        Continue;
      if SameText(N.Text,'GEN_ID') then
        begin
        SplitArguments(N,lArgs);
        if (lArgs.Count=2) and (lArgs[1]='1') then
          ReplaceByNextVal(aList,I,1,SequenceArgument(N.Items[0],Self));
        end
      else if SameText(N.Text,'SUBSTRING') then
        SubstringFromForToCommas(N);
      end;
  finally
    lArgs.Free;
  end;
  inherited ToPortable(aTranslator,aList);
end;


procedure TDDFirebirdRules.FromPortable(aTranslator: TDDExpressionTranslator; aList: TDDExprNodes);

Var
  I : Integer;

begin
  inherited FromPortable(aTranslator,aList);
  For I:=0 to aList.Count-1 do
    if (aList[I].Kind=enCall) and SameText(aList[I].Text,'SUBSTRING') then
      SubstringCommasToFromFor(aList[I]);
end;


{ TDDPostgreSQLRules }

class function TDDPostgreSQLRules.DialectName: String;

begin
  Result:='PostgreSQL';
end;


procedure TDDPostgreSQLRules.FillFunctionMaps(aToPortable, aFromPortable: TStrings);

begin
  inherited FillFunctionMaps(aToPortable,aFromPortable);
  aToPortable.Add('LENGTH=CHAR_LENGTH');
  aToPortable.Add('SUBSTR=SUBSTRING');
end;


procedure TDDPostgreSQLRules.FillCallMap(aToPortable: TStrings);

begin
  aToPortable.Add('NOW=CURRENT_TIMESTAMP');
  aToPortable.Add('TRANSACTION_TIMESTAMP=CURRENT_TIMESTAMP');
end;


procedure TDDPostgreSQLRules.FillCharacterSets(aMap: TStrings);

begin
  aMap.Add('UTF8=UTF8');
  aMap.Add('LATIN1=LATIN1');
  aMap.Add('SQL_ASCII=ASCII');
  aMap.Add('WIN1252=WIN1252');
end;


function TDDPostgreSQLRules.SupportsIncludedFields(aEngine: TFPDDSQLEngine): Boolean;

begin
  Result:=(aEngine=Nil) or aEngine.TargetVersionAtLeast(11);
end;


function TDDPostgreSQLRules.SupportsSequenceDataType: Boolean;

begin
  Result:=True;
end;


function TDDPostgreSQLRules.SupportsSQLSecurity: Boolean;

begin
  Result:=True;
end;


function TDDPostgreSQLRules.SupportsVolatility: Boolean;

begin
  Result:=True;
end;


function TDDPostgreSQLRules.HasDoubleColonCast: Boolean;

begin
  Result:=True;
end;


function TDDPostgreSQLRules.ComputedStorage: TDDComputedStorage;

begin
  Result:=cpStoredOnly;
end;


function TDDPostgreSQLRules.SupportsIndexMethod(const aMethod: String): Boolean;

begin
  Result:=True;
end;


function TDDPostgreSQLRules.SupportsCharacterSets: Boolean;

begin
  Result:=False;
end;


function TDDPostgreSQLRules.SupportsCompositeTypes: Boolean;

begin
  Result:=True;
end;


function TDDPostgreSQLRules.SupportsMaterializedViews: Boolean;

begin
  Result:=True;
end;


function TDDPostgreSQLRules.VarcharNeedsLength: Boolean;

begin
  Result:=False;
end;


function TDDPostgreSQLRules.IndexExpressionNeedsParens: Boolean;

begin
  Result:=True;
end;


function TDDPostgreSQLRules.DefaultSchema: String;

begin
  Result:='public';
end;


function TDDPostgreSQLRules.NextValueSQL(const aSequence: String): String;

begin
  Result:='nextval('''+StringReplace(aSequence,'''','''''',[rfReplaceAll])+''')';
end;


function TDDPostgreSQLRules.IsDialectOnly(aNode: TDDExprNode): Boolean;

Const
  PGOperators : Array[0..15] of String = ('~','~*','!~','!~*','@>','<@','->','->>','#>','#>>','?','?|','?&',
    '~~*','!~~*','::');

Var
  S : String;

begin
  Result:=aNode.IsWord('ILIKE');
  For S in PGOperators do
    if aNode.IsSymbol(S) then
      Exit(True);
end;


// Bracket group of an ARRAY[...] constructor that makes up aList, looking through casts and parentheses; Nil if none.
function ArrayElements(aList : TDDExprNodes) : TDDExprNode;

begin
  Result:=Nil;
  if (aList.Count=1) and ((aList[0].Kind=enCast) or ((aList[0].Kind=enGroup) and (aList[0].Text='('))) then
    Result:=ArrayElements(aList[0].Items)
  else if (aList.Count=2) and aList[0].IsWord('ARRAY') and (aList[1].Kind=enGroup) and (aList[1].Text='[') then
    Result:=aList[1];
end;


procedure TDDPostgreSQLRules.ToPortable(aTranslator: TDDExpressionTranslator; aList: TDDExprNodes);

Var
  I : Integer;
  N,G,lArray : TDDExprNode;
  lElements : TDDExprNodes;
  lNot : Boolean;

begin
  I:=0;
  While I<aList.Count do
    begin
    N:=aList[I];
    if N.IsSymbol('~~') then
      begin
      N.TokenKind:=tkIdentifier;
      N.Text:='LIKE';
      end
    else if N.IsSymbol('!~~') then
      begin
      N.TokenKind:=tkIdentifier;
      N.Text:='NOT LIKE';
      end
    else if (N.IsSymbol('=') or N.IsSymbol('<>') or N.IsSymbol('!=')) and (I+2<aList.Count)
            and ((N.IsSymbol('=') and aList[I+1].IsWord('ANY')) or ((not N.IsSymbol('=')) and aList[I+1].IsWord('ALL')))
            and (aList[I+2].Kind=enGroup) and (aList[I+2].Text='(') then
      begin
      G:=aList[I+2];
      lArray:=ArrayElements(G.Items);
      if Assigned(lArray) then
        begin
        lNot:=not N.IsSymbol('=');
        N.TokenKind:=tkIdentifier;
        if lNot then
          N.Text:='NOT IN'
        else
          N.Text:='IN';
        G.Text:='(';
        G.ClosePrefix:='';
        lElements:=TDDExprNodes.Create;
        try
          lArray.Items.MoveNodes(0,lArray.Items.Count-1,lElements);
          G.Items.Clear;
          lElements.MoveNodes(0,lElements.Count-1,G.Items);
        finally
          lElements.Free;
        end;
        aList.Delete(I+1);
        end;
      end
    else if (N.Kind=enCall) and SameText(N.Text,'nextval') and (ArgumentCount(N)=1) then
      ReplaceByNextVal(aList,I,1,SequenceArgument(N.Items[0],Self))
    else if (N.Kind=enCall) and SameText(N.Text,'SUBSTRING') then
      SubstringFromForToCommas(N);
    Inc(I);
    end;
  inherited ToPortable(aTranslator,aList);
end;


{ TDDSQLiteRules }

class function TDDSQLiteRules.DialectName: String;

begin
  Result:='SQLite';
end;


procedure TDDSQLiteRules.FillFunctionMaps(aToPortable, aFromPortable: TStrings);

begin
  inherited FillFunctionMaps(aToPortable,aFromPortable);
  aToPortable.Add('LENGTH=CHAR_LENGTH');
  aToPortable.Add('SUBSTR=SUBSTRING');
  aToPortable.Add('IFNULL=COALESCE');
  aFromPortable.Add('CHAR_LENGTH=LENGTH');
  aFromPortable.Add('SUBSTRING=SUBSTR');
end;


function TDDSQLiteRules.IdentityIsPrimaryKey: Boolean;

begin
  Result:=True;
end;


function TDDSQLiteRules.SupportsIdentityOptions: Boolean;

begin
  Result:=False;
end;


function TDDSQLiteRules.IdentityFieldType: TFieldType;

begin
  Result:=ftInteger;
end;


function TDDSQLiteRules.UniqueConstraintIndexes: Boolean;

begin
  Result:=False;
end;


function TDDSQLiteRules.SequenceInDefault: Boolean;

begin
  Result:=False;
end;


function TDDSQLiteRules.SupportsSequenceOptions: Boolean;

begin
  Result:=False;
end;


function TDDSQLiteRules.SupportsCharacterSets: Boolean;

begin
  Result:=False;
end;


function TDDSQLiteRules.SupportsMaterializedViews: Boolean;

begin
  Result:=False;
end;


function TDDSQLiteRules.SupportsDeferrable: Boolean;

begin
  Result:=True;
end;


function TDDSQLiteRules.SupportsMatchType: Boolean;

begin
  Result:=False;
end;


function TDDSQLiteRules.VarcharNeedsLength: Boolean;

begin
  Result:=False;
end;


function TDDSQLiteRules.IndexExpressionNeedsParens: Boolean;

begin
  Result:=False;
end;


function TDDSQLiteRules.NextValueSQL(const aSequence: String): String;

begin
  Result:='';
end;


procedure TDDSQLiteRules.ToPortable(aTranslator: TDDExpressionTranslator; aList: TDDExprNodes);

Var
  I : Integer;
  N : TDDExprNode;

begin
  For I:=0 to aList.Count-1 do
    begin
    N:=aList[I];
    if (N.Kind=enCall) and (SameText(N.Text,'datetime') or SameText(N.Text,'date') or SameText(N.Text,'time'))
       and (N.Items.Count=1) and N.Items[0].IsString and SameText(StringValue(N.Items[0].Text),'now') then
      begin
      if SameText(N.Text,'datetime') then
        ReplaceBySQL(aList,I,1,'CURRENT_TIMESTAMP')
      else if SameText(N.Text,'date') then
        ReplaceBySQL(aList,I,1,'CURRENT_DATE')
      else
        ReplaceBySQL(aList,I,1,'CURRENT_TIME');
      end;
    end;
  inherited ToPortable(aTranslator,aList);
end;


{ TDDMySQLRules }

class function TDDMySQLRules.DialectName: String;

begin
  Result:='MySQL';
end;


procedure TDDMySQLRules.FillFunctionMaps(aToPortable, aFromPortable: TStrings);

begin
  inherited FillFunctionMaps(aToPortable,aFromPortable);
  aToPortable.Add('LENGTH=OCTET_LENGTH');
  aToPortable.Add('SUBSTR=SUBSTRING');
  aToPortable.Add('IFNULL=COALESCE');
  aToPortable.Add('LCASE=LOWER');
  aToPortable.Add('UCASE=UPPER');
  aFromPortable.Add('OCTET_LENGTH=LENGTH');
end;


procedure TDDMySQLRules.FillCallMap(aToPortable: TStrings);

begin
  aToPortable.Add('NOW=CURRENT_TIMESTAMP');
  aToPortable.Add('CURRENT_TIMESTAMP=CURRENT_TIMESTAMP');
  aToPortable.Add('CURDATE=CURRENT_DATE');
  aToPortable.Add('CURRENT_DATE=CURRENT_DATE');
  aToPortable.Add('CURTIME=CURRENT_TIME');
end;


procedure TDDMySQLRules.FillCharacterSets(aMap: TStrings);

begin
  aMap.Add('utf8mb4=UTF8');
  aMap.Add('utf8mb3=UTF8');
  aMap.Add('utf8=UTF8');
  aMap.Add('latin1=LATIN1');
  aMap.Add('ascii=ASCII');
end;


function TDDMySQLRules.SupportsSQLSecurity: Boolean;

begin
  Result:=True;
end;


function TDDMySQLRules.SupportsDataAccess: Boolean;

begin
  Result:=True;
end;


function TDDMySQLRules.IdentifierQuoteOpen: Char;

begin
  Result:='`';
end;


function TDDMySQLRules.IdentifierQuoteClose: Char;

begin
  Result:='`';
end;


function TDDMySQLRules.DoubleQuotedStrings: Boolean;

begin
  Result:=True;
end;


function TDDMySQLRules.ConcatStyle: TDDConcatStyle;

begin
  Result:=ccFunction;
end;


function TDDMySQLRules.ForeignKeyIndexes: Boolean;

begin
  Result:=True;
end;


function TDDMySQLRules.SequenceInDefault: Boolean;

begin
  Result:=False;
end;


function TDDMySQLRules.SupportsPartialIndexes(aEngine: TFPDDSQLEngine): Boolean;

begin
  Result:=False;
end;


function TDDMySQLRules.SupportsSequenceOptions: Boolean;

begin
  Result:=False;
end;


function TDDMySQLRules.SupportsMaterializedViews: Boolean;

begin
  Result:=False;
end;


function TDDMySQLRules.SupportsDeferrable: Boolean;

begin
  Result:=False;
end;


function TDDMySQLRules.SupportsMatchType: Boolean;

begin
  Result:=False;
end;


function TDDMySQLRules.IndexExpressionNeedsParens: Boolean;

begin
  Result:=True;
end;


function TDDMySQLRules.NextValueSQL(const aSequence: String): String;

begin
  Result:='';
end;


procedure TDDMySQLRules.ToPortable(aTranslator: TDDExpressionTranslator; aList: TDDExprNodes);

Var
  I,J : Integer;
  N : TDDExprNode;

begin
  For I:=0 to aList.Count-1 do
    begin
    N:=aList[I];
    if (N.Kind=enCall) and SameText(N.Text,'CONCAT') and (ArgumentCount(N)>1) then
      begin
      N.Kind:=enGroup;
      N.Text:='(';
      N.OpenPrefix:='';
      For J:=0 to N.Items.Count-1 do
        if N.Items[J].IsSymbol(',') then
          begin
          N.Items[J].TokenKind:=tkOperator;
          N.Items[J].Text:='||';
          N.Items[J].Prefix:=' ';
          end;
      end;
    end;
  inherited ToPortable(aTranslator,aList);
end;


{ TDDMSSQLRules }

class function TDDMSSQLRules.DialectName: String;

begin
  Result:='MSSQL';
end;


procedure TDDMSSQLRules.FillFunctionMaps(aToPortable, aFromPortable: TStrings);

begin
  inherited FillFunctionMaps(aToPortable,aFromPortable);
  aToPortable.Add('LEN=CHAR_LENGTH');
  aToPortable.Add('DATALENGTH=OCTET_LENGTH');
  aToPortable.Add('ISNULL=COALESCE');
  aFromPortable.Add('CHAR_LENGTH=LEN');
  aFromPortable.Add('OCTET_LENGTH=DATALENGTH');
end;


procedure TDDMSSQLRules.FillKeywordMaps(aToPortable, aFromPortable: TStrings);

begin
  aFromPortable.Add('CURRENT_DATE=CAST(GETDATE() AS DATE)');
  aFromPortable.Add('CURRENT_TIME=CAST(GETDATE() AS TIME)');
  aFromPortable.Add('LOCALTIMESTAMP=GETDATE()');
end;


procedure TDDMSSQLRules.FillCallMap(aToPortable: TStrings);

begin
  aToPortable.Add('GETDATE=CURRENT_TIMESTAMP');
  aToPortable.Add('SYSDATETIME=CURRENT_TIMESTAMP');
end;


function TDDMSSQLRules.SupportsCharacterSets: Boolean;

begin
  Result:=False;
end;


function TDDMSSQLRules.SupportsIncludedFields(aEngine: TFPDDSQLEngine): Boolean;

begin
  Result:=True;
end;


function TDDMSSQLRules.SupportsSequenceDataType: Boolean;

begin
  Result:=True;
end;


function TDDMSSQLRules.IdentifierQuoteOpen: Char;

begin
  Result:='[';
end;


function TDDMSSQLRules.IdentifierQuoteClose: Char;

begin
  Result:=']';
end;


function TDDMSSQLRules.ConcatStyle: TDDConcatStyle;

begin
  Result:=ccPlus;
end;


function TDDMSSQLRules.HasBooleanLiterals(aEngine: TFPDDSQLEngine): Boolean;

begin
  Result:=False;
end;


function TDDMSSQLRules.ComputedFieldTypes: Boolean;

begin
  Result:=False;
end;


function TDDMSSQLRules.SupportsDomainConstraints: Boolean;

begin
  Result:=False;
end;


function TDDMSSQLRules.IdentityAlwaysOnly: Boolean;

begin
  Result:=True;
end;


function TDDMSSQLRules.WideCharacterTypes: Boolean;

begin
  Result:=True;
end;


function TDDMSSQLRules.SequenceInDefault: Boolean;

begin
  Result:=True;
end;


function TDDMSSQLRules.SupportsSequenceOptions: Boolean;

begin
  Result:=True;
end;


function TDDMSSQLRules.SupportsMaterializedViews: Boolean;

begin
  Result:=False;
end;


function TDDMSSQLRules.SupportsDeferrable: Boolean;

begin
  Result:=False;
end;


function TDDMSSQLRules.SupportsMatchType: Boolean;

begin
  Result:=False;
end;


function TDDMSSQLRules.DefaultSchema: String;

begin
  Result:='dbo';
end;


procedure TDDMSSQLRules.ToPortable(aTranslator: TDDExpressionTranslator; aList: TDDExprNodes);

Var
  I,lComma : Integer;
  N : TDDExprNode;

begin
  For I:=1 to aList.Count-2 do
    if aList[I].IsSymbol('+') and (aList[I-1].IsString or aList[I+1].IsString) then
      aList[I].Text:='||';
  For I:=0 to aList.Count-1 do
    begin
    N:=aList[I];
    if (N.Kind=enCall) and SameText(N.Text,'CONVERT') and (ArgumentCount(N)=2) then
      begin
      lComma:=N.Items.IndexOfSymbol(',');
      N.Kind:=enCast;
      N.Text:='CAST';
      N.TypeText:=UnquoteIdentifier(Trim(N.Items.SQLText(0,lComma-1)),'[',']');
      For lComma:=lComma downto 0 do
        N.Items.Delete(lComma);
      end;
    end;
  inherited ToPortable(aTranslator,aList);
end;


procedure TDDMSSQLRules.FromPortable(aTranslator: TDDExpressionTranslator; aList: TDDExprNodes);

Var
  I : Integer;
  N : TDDExprNode;

begin
  inherited FromPortable(aTranslator,aList);
  For I:=0 to aList.Count-1 do
    begin
    N:=aList[I];
    if (N.Kind=enCall) and SameText(N.Text,'MOD') and (ArgumentCount(N)=2) then
      begin
      N.Kind:=enGroup;
      N.Text:='(';
      N.OpenPrefix:='';
      N.Items[N.Items.IndexOfSymbol(',')].Text:=' %';
      end;
    end;
end;


{ TDDOracleRules }

class function TDDOracleRules.DialectName: String;

begin
  Result:='Oracle';
end;


procedure TDDOracleRules.FillFunctionMaps(aToPortable, aFromPortable: TStrings);

begin
  inherited FillFunctionMaps(aToPortable,aFromPortable);
  aToPortable.Add('LENGTH=CHAR_LENGTH');
  aToPortable.Add('LENGTHB=OCTET_LENGTH');
  aToPortable.Add('SUBSTR=SUBSTRING');
  aToPortable.Add('NVL=COALESCE');
  aFromPortable.Add('CHAR_LENGTH=LENGTH');
  aFromPortable.Add('OCTET_LENGTH=LENGTHB');
  aFromPortable.Add('SUBSTRING=SUBSTR');
  aFromPortable.Add('CEILING=CEIL');
end;


procedure TDDOracleRules.FillKeywordMaps(aToPortable, aFromPortable: TStrings);

begin
  aToPortable.Add('SYSDATE=CURRENT_TIMESTAMP');
  aToPortable.Add('SYSTIMESTAMP=CURRENT_TIMESTAMP');
end;


procedure TDDOracleRules.FillCharacterSets(aMap: TStrings);

begin
  aMap.Add('AL32UTF8=UTF8');
  aMap.Add('UTF8=UTF8');
  aMap.Add('WE8ISO8859P1=LATIN1');
  aMap.Add('US7ASCII=ASCII');
  aMap.Add('WE8MSWIN1252=WIN1252');
end;


function TDDOracleRules.HasBooleanLiterals(aEngine: TFPDDSQLEngine): Boolean;

begin
  Result:=(aEngine<>Nil) and (aEngine.TargetVersion<>'') and aEngine.TargetVersionAtLeast(23);
end;


function TDDOracleRules.ComputedStorage: TDDComputedStorage;

begin
  Result:=cpVirtualOnly;
end;


function TDDOracleRules.WideCharacterTypes: Boolean;

begin
  Result:=True;
end;


function TDDOracleRules.SupportsPartialIndexes(aEngine: TFPDDSQLEngine): Boolean;

begin
  Result:=False;
end;


function TDDOracleRules.SupportsDeferrable: Boolean;

begin
  Result:=True;
end;


function TDDOracleRules.SupportsMatchType: Boolean;

begin
  Result:=False;
end;


function TDDOracleRules.SupportsOnUpdateActions: Boolean;

begin
  Result:=False;
end;


function TDDOracleRules.NextValueSQL(const aSequence: String): String;

begin
  Result:=aSequence+'.NEXTVAL';
end;


procedure TDDOracleRules.ToPortable(aTranslator: TDDExpressionTranslator; aList: TDDExprNodes);

Var
  I : Integer;
  N : TDDExprNode;

begin
  inherited ToPortable(aTranslator,aList);
  I:=0;
  While I<aList.Count do
    begin
    N:=aList[I];
    if N.IsWord('NEXTVAL') and (I>=2) and aList[I-1].IsSymbol('.') then
      ReplaceByNextVal(aList,I-2,3,SequenceArgument(aList[I-2],Self))
    else if (N.Kind=enCall) and SameText(N.Text,'TRUNC') and (N.Items.Count=1)
            and N.Items[0].IsWord('CURRENT_TIMESTAMP') then
      ReplaceBySQL(aList,I,1,'CURRENT_DATE');
    Inc(I);
    end;
end;


{ ---------------------------------------------------------------------
  TDDExpressionTranslator
  ---------------------------------------------------------------------}

constructor TDDExpressionTranslator.Create(const aSourceDialect, aTargetDialect: String);

begin
  FSourceDialect:=aSourceDialect;
  FTargetDialect:=aTargetDialect;
  FNames:=TStringList.Create;
  FNames.Sorted:=True;
  FNames.CaseSensitive:=False;
  FNames.Duplicates:=dupIgnore;
end;


destructor TDDExpressionTranslator.Destroy;

begin
  FreeRules;
  if FOwnsTargetEngine then
    FreeAndNil(FTargetEngine);
  FreeAndNil(FNames);
  inherited Destroy;
end;


procedure TDDExpressionTranslator.FreeRules;

begin
  FreeAndNil(FSourceRules);
  FreeAndNil(FTargetRules);
  FreeAndNil(FSourceEngine);
end;


procedure TDDExpressionTranslator.CheckRules;

begin
  if FSourceRules<>Nil then
    Exit;
  FSourceRules:=FindDDDialectRules(FSourceDialect).Create;
  FTargetRules:=FindDDDialectRules(FTargetDialect).Create;
  FSourceEngine:=DDCreateEngine(FSourceDialect);
  if (FTargetEngine=Nil) and (FindSQLDialect(FTargetDialect)<>Nil) then
    begin
    FTargetEngine:=CreateSQLDialectEngine(FTargetDialect);
    FOwnsTargetEngine:=True;
    end;
end;


function TDDExpressionTranslator.GetSourceRules: TDDDialectRules;

begin
  CheckRules;
  Result:=FSourceRules;
end;


function TDDExpressionTranslator.GetTargetRules: TDDDialectRules;

begin
  CheckRules;
  Result:=FTargetRules;
end;


function TDDExpressionTranslator.GetSourceEngine: TFPDDSQLEngine;

begin
  CheckRules;
  Result:=FSourceEngine;
end;


function TDDExpressionTranslator.GetTargetEngine: TFPDDSQLEngine;

begin
  CheckRules;
  Result:=FTargetEngine;
end;


procedure TDDExpressionTranslator.SetTargetEngine(aValue: TFPDDSQLEngine);

begin
  if FTargetEngine=aValue then
    Exit;
  if FOwnsTargetEngine then
    FreeAndNil(FTargetEngine);
  FOwnsTargetEngine:=False;
  FTargetEngine:=aValue;
end;


procedure TDDExpressionTranslator.SetDictionary(aValue: TFPDataDictionary);

Var
  I,J : Integer;

begin
  FDictionary:=aValue;
  FNames.Clear;
  if aValue=Nil then
    Exit;
  For I:=0 to aValue.Tables.Count-1 do
    With aValue.Tables[I] do
      begin
      FNames.Add(TableName);
      For J:=0 to Fields.Count-1 do
        FNames.Add(Fields[J].FieldName);
      end;
  For I:=0 to aValue.Views.Count-1 do
    FNames.Add(aValue.Views[I].ViewName);
end;


function TDDExpressionTranslator.IsSameDialect: Boolean;

begin
  Result:=SameText(FSourceDialect,FTargetDialect);
end;


procedure TDDExpressionTranslator.Error(const aMessage: String);

begin
  Raise EDDTranslate.Create(aMessage);
end;


function TDDExpressionTranslator.Parse(const aText: String): TDDExprNode;

begin
  CheckRules;
  Result:=DDParseExpression(aText,FSourceRules);
end;


function TDDExpressionTranslator.SourceFieldType(const aTypeName: String; out aSize, aPrecision: Integer): TFieldType;

begin
  CheckRules;
  aSize:=0;
  aPrecision:=0;
  try
    Result:=FSourceEngine.NativeTypeToFieldType(aTypeName,aSize,aPrecision);
  except
    Result:=ftUnknown;
  end;
end;


function TDDExpressionTranslator.TargetTypeString(aType: TFieldType; aSize, aPrecision: Integer): String;

begin
  CheckRules;
  Result:='';
  if FTargetEngine=Nil then
    Exit;
  try
    Result:=EngineTypeString(FTargetEngine,aType,aSize,aPrecision);
  except
    Result:='';
  end;
end;


procedure TDDExpressionTranslator.WalkToPortable(aList: TDDExprNodes);

Var
  I : Integer;

begin
  For I:=0 to aList.Count-1 do
    if aList[I].HasItems then
      WalkToPortable(aList[I].Items);
  FSourceRules.ToPortable(Self,aList);
end;


// True if a node list is only an identifier chain such as a.b.c.
function IsIdentifierChain(aList : TDDExprNodes) : Boolean;

Var
  I : Integer;

begin
  Result:=aList.Count>0;
  For I:=0 to aList.Count-1 do
    if Odd(I) then
      Result:=Result and aList[I].IsSymbol('.')
    else
      Result:=Result and (aList[I].Kind=enToken) and (aList[I].TokenKind in [tkIdentifier,tkQuotedIdentifier]);
  Result:=Result and not Odd(aList.Count-1);
end;


// Operand of a cast, unwrapped from enclosing parentheses.
function CastOperand(aCast : TDDExprNode) : TDDExprNodes;

begin
  Result:=aCast.Items;
  While (Result.Count=1) and (Result[0].Kind=enGroup) and (Result[0].Text='(') do
    Result:=Result[0].Items;
end;


// Replace the cast at aIndex by its operand.
procedure DropCast(aList : TDDExprNodes; aIndex : Integer);

Var
  N : TDDExprNode;
  lPrefix : String;
  I : Integer;

begin
  N:=aList[aIndex];
  lPrefix:=N.Prefix;
  aList.OwnsObjects:=False;
  aList.Delete(aIndex);
  aList.OwnsObjects:=True;
  try
    if (N.Items.Count>1) and not IsIdentifierChain(N.Items) then
      begin
      N.Kind:=enGroup;
      N.Text:='(';
      N.ClosePrefix:='';
      if N.HasItems then
        N.Items[0].Prefix:=TrimLeft(N.Items[0].Prefix);
      aList.Insert(aIndex,N);
      N:=Nil;
      end
    else
      begin
      if N.HasItems then
        N.Items[0].Prefix:=lPrefix;
      For I:=N.Items.Count-1 downto 0 do
        begin
        N.Items.OwnsObjects:=False;
        aList.Insert(aIndex,N.Items[I]);
        N.Items.Delete(I);
        N.Items.OwnsObjects:=True;
        end;
      end;
  finally
    N.Free;
  end;
end;


procedure TDDExpressionTranslator.TranslateCasts(aList: TDDExprNodes);

Var
  I,lSize,lPrecision : Integer;
  N : TDDExprNode;
  lOperand : TDDExprNodes;
  lType : TFieldType;
  lTarget,lName : String;
  lLiteral,lIdent,lDrop : Boolean;

begin
  I:=0;
  While I<aList.Count do
    begin
    N:=aList[I];
    if N.Kind=enCast then
      begin
      lOperand:=CastOperand(N);
      lType:=SourceFieldType(N.TypeText,lSize,lPrecision);
      lLiteral:=(lOperand.Count=1) and (lOperand[0].IsString or lOperand[0].IsNumber);
      lIdent:=IsIdentifierChain(lOperand);
      if N.Text<>'::' then
        lDrop:=False
      else if lType=ftUnknown then
        lDrop:=lLiteral and lOperand[0].IsString
      else if lType in CharTypes then
        lDrop:=(lLiteral and lOperand[0].IsString) or (lIdent and ((lSize=0) or (lType in [ftMemo,ftWideMemo])))
      else if lType in NumericTypes then
        lDrop:=(lLiteral or lIdent) and (lPrecision=0)
      else
        lDrop:=False;
      if lDrop then
        begin
        DropCast(aList,I);
        Continue;
        end;
      if lType=ftUnknown then
        begin
        lName:=UnquoteIdentifier(N.TypeText,FSourceRules.IdentifierQuoteOpen,FSourceRules.IdentifierQuoteClose);
        if Assigned(FDictionary)
           and ((FDictionary.Domains.FindDomain(lName)<>Nil) or (FDictionary.UserTypes.FindUserType(lName)<>Nil)) then
          begin
          if Assigned(FTargetEngine) then
            N.TypeText:=FTargetEngine.IdentifierString(lName);
          end
        else
          Error(Format(SErrCastType,[N.TypeText]));
        end
      else
        begin
        lTarget:=TargetTypeString(lType,lSize,lPrecision);
        if lTarget='' then
          Error(Format(SErrCastType,[N.TypeText]));
        N.TypeText:=lTarget;
        if (lType=ftDate) and (lOperand.Count=1) and lOperand[0].IsWord('CURRENT_TIMESTAMP') then
          begin
          lName:=N.Prefix;
          N.Kind:=enToken;
          N.TokenKind:=tkIdentifier;
          N.Text:='CURRENT_DATE';
          N.Items.Clear;
          N.Prefix:=lName;
          end;
        end;
      end;
    Inc(I);
    end;
end;


procedure TDDExpressionTranslator.TranslateIdentifiers(aList: TDDExprNodes);

Var
  I : Integer;
  N : TDDExprNode;
  lName : String;

begin
  if FTargetEngine=Nil then
    Exit;
  For I:=0 to aList.Count-1 do
    begin
    N:=aList[I];
    if (N.Kind<>enToken) then
      Continue;
    if N.TokenKind=tkQuotedIdentifier then
      begin
      lName:=UnquoteIdentifier(N.Text,FSourceRules.IdentifierQuoteOpen,FSourceRules.IdentifierQuoteClose);
      N.Text:=FTargetEngine.IdentifierString(lName);
      if N.Text=lName then
        N.TokenKind:=tkIdentifier;
      end
    else if (N.TokenKind=tkIdentifier) and (FNames.IndexOf(N.Text)<>-1) and FTargetEngine.NeedsQuoting(N.Text) then
      begin
      N.Text:=FTargetEngine.QuoteIdentifier(N.Text);
      N.TokenKind:=tkQuotedIdentifier;
      end;
    end;
end;


procedure TDDExpressionTranslator.TranslateBooleans(aList: TDDExprNodes);

Var
  I : Integer;
  N : TDDExprNode;

begin
  if FTargetRules.HasBooleanLiterals(FTargetEngine) then
    Exit;
  For I:=0 to aList.Count-1 do
    begin
    N:=aList[I];
    if N.IsWord('TRUE') or N.IsWord('FALSE') then
      begin
      if N.IsWord('TRUE') then
        N.Text:='1'
      else
        N.Text:='0';
      N.TokenKind:=tkNumber;
      end;
    end;
end;


// True if aNode ends an operand of string concatenation: a lower precedence operator, keyword or comma.
function IsConcatBoundary(aNode : TDDExprNode) : Boolean;

Const
  BoundaryWords : Array[0..17] of String = ('AND','OR','NOT','IS','IN','LIKE','BETWEEN','THEN','ELSE','WHEN',
    'END','AS','FROM','WHERE','ON','SELECT','CASE','ESCAPE');
  BoundarySymbols : Array[0..8] of String = (',','=','<>','!=','<','>','<=','>=',';');

Var
  S : String;

begin
  Result:=False;
  For S in BoundaryWords do
    if aNode.IsWord(S) then
      Exit(True);
  For S in BoundarySymbols do
    if aNode.IsSymbol(S) then
      Exit(True);
end;


procedure TDDExpressionTranslator.TranslateConcat(aList: TDDExprNodes);

Var
  I,lStart,lEnd,J : Integer;
  lCall : TDDExprNode;

begin
  if aList.IndexOfSymbol('||')=-1 then
    Exit;
  case FTargetRules.ConcatStyle of
    ccOperator : ;
    ccPlus :
      For I:=0 to aList.Count-1 do
        if aList[I].IsSymbol('||') then
          aList[I].Text:='+';
    ccFunction :
      begin
      I:=aList.IndexOfSymbol('||');
      While I<>-1 do
        begin
        lStart:=I;
        While (lStart>0) and not IsConcatBoundary(aList[lStart-1]) do
          Dec(lStart);
        lEnd:=I;
        While (lEnd<aList.Count-1) and not IsConcatBoundary(aList[lEnd+1]) do
          Inc(lEnd);
        lCall:=TDDExprNode.Create(enCall,tkIdentifier,'CONCAT',aList[lStart].Prefix);
        aList[lStart].Prefix:='';
        aList.MoveNodes(lStart,lEnd,lCall.Items);
        For J:=0 to lCall.Items.Count-1 do
          if lCall.Items[J].IsSymbol('||') then
            begin
            lCall.Items[J].TokenKind:=tkSymbol;
            lCall.Items[J].Text:=',';
            lCall.Items[J].Prefix:='';
            end;
        aList.Insert(lStart,lCall);
        I:=aList.IndexOfSymbol('||');
        end;
      end;
  end;
end;


procedure TDDExpressionTranslator.CheckDialectOnly(aList: TDDExprNodes);

Var
  I : Integer;

begin
  For I:=0 to aList.Count-1 do
    if FSourceRules.IsDialectOnly(aList[I]) and not FTargetRules.IsDialectOnly(aList[I]) then
      Error(Format(SErrDialectOnly,[aList[I].Text,FSourceDialect,FTargetDialect]));
end;


procedure TDDExpressionTranslator.WalkFromPortable(aList: TDDExprNodes);

Var
  I : Integer;

begin
  For I:=0 to aList.Count-1 do
    if aList[I].HasItems then
      WalkFromPortable(aList[I].Items);
  CheckDialectOnly(aList);
  TranslateCasts(aList);
  TranslateIdentifiers(aList);
  TranslateBooleans(aList);
  FTargetRules.FromPortable(Self,aList);
  TranslateConcat(aList);
end;


function TDDExpressionTranslator.Translate(const aText: String; out aTranslated: String): Boolean;

Var
  lRoot : TDDExprNode;

begin
  FLastError:='';
  aTranslated:=aText;
  if IsSameDialect or (Trim(aText)='') then
    Exit(True);
  lRoot:=Nil;
  try
    lRoot:=Parse(aText);
    WalkToPortable(lRoot.Items);
    WalkFromPortable(lRoot.Items);
    aTranslated:=lRoot.SQL;
    Result:=True;
  except
    on E : EDDTranslate do
      begin
      FLastError:=E.Message;
      Result:=False;
      end;
  end;
  lRoot.Free;
end;


function TDDExpressionTranslator.TranslateText(const aText: String): String;

begin
  if not Translate(aText,Result) then
    Raise EDDTranslate.Create(FLastError);
end;


// Binding strength of an operator node in a canonical expression; 0 for boundaries, 99 for none.
function OperatorPrecedence(aNode : TDDExprNode) : Integer;

begin
  Result:=99;
  if aNode.Kind<>enToken then
    Exit;
  if aNode.TokenKind=tkIdentifier then
    case UpperCase(aNode.Text) of
      'OR' : Result:=1;
      'AND' : Result:=2;
      'NOT' : Result:=3;
      'IS','IN','LIKE','BETWEEN','ILIKE','SIMILAR','NOT IN','NOT LIKE' : Result:=4;
      'SELECT','FROM','WHERE','JOIN','ON','WHEN','THEN','ELSE','END','GROUP','ORDER','HAVING','BY','UNION',
      'CASE','LEFT','RIGHT','INNER','OUTER','FULL','CROSS','AS','DISTINCT','ALL' : Result:=0;
    end
  else if aNode.TokenKind in [tkOperator,tkSymbol] then
    case aNode.Text of
      '=','<>','!=','<','>','<=','>=' : Result:=4;
      '||','+','-' : Result:=5;
      '*','/','%' : Result:=6;
      ',',';' : Result:=0;
    else
      Result:=7;
    end;
end;


// True if the parentheses of the group at aIndex can be left out without changing the meaning.
function RedundantGroup(aList : TDDExprNodes; aIndex : Integer) : Boolean;

Var
  G,lPrev : TDDExprNode;
  I,lInner,lOuter,lPrec : Integer;

begin
  G:=aList[aIndex];
  Result:=False;
  if (G.Kind<>enGroup) or (G.Text<>'(') or not G.HasItems then
    Exit;
  if G.Items[0].IsWord('SELECT') or (G.Items.IndexOfSymbol(',')<>-1) then
    Exit;
  if aIndex>0 then
    begin
    lPrev:=aList[aIndex-1];
    if lPrev.IsWord('IN') or lPrev.IsWord('NOT IN') or lPrev.IsWord('EXISTS') or lPrev.IsWord('ANY')
       or lPrev.IsWord('ALL') or lPrev.IsWord('SOME') or lPrev.IsWord('VALUES') or lPrev.IsWord('OVER') then
      Exit;
    if IsOperand(lPrev) and (OperatorPrecedence(lPrev)=99) then
      Exit;
    if lPrev.IsWord('FROM') or lPrev.IsWord('JOIN') then
      Exit(True);
    end;
  lInner:=99;
  For I:=0 to G.Items.Count-1 do
    begin
    lPrec:=OperatorPrecedence(G.Items[I]);
    if lPrec<lInner then
      lInner:=lPrec;
    end;
  if lInner=99 then
    Exit(True);
  lOuter:=0;
  if aIndex>0 then
    lOuter:=OperatorPrecedence(aList[aIndex-1]);
  if (aIndex<aList.Count-1) and (OperatorPrecedence(aList[aIndex+1])>lOuter) then
    lOuter:=OperatorPrecedence(aList[aIndex+1]);
  if lOuter=99 then
    lOuter:=0;
  Result:=(lInner>lOuter) or ((lInner=lOuter) and (lInner in [1,2]));
end;


// Remove the parentheses of the group at aIndex.
procedure UnwrapGroup(aList : TDDExprNodes; aIndex : Integer);

Var
  G : TDDExprNode;
  I : Integer;

begin
  G:=aList[aIndex];
  aList.OwnsObjects:=False;
  aList.Delete(aIndex);
  aList.OwnsObjects:=True;
  try
    For I:=G.Items.Count-1 downto 0 do
      begin
      G.Items.OwnsObjects:=False;
      aList.Insert(aIndex,G.Items[I]);
      G.Items.Delete(I);
      G.Items.OwnsObjects:=True;
      end;
  finally
    G.Free;
  end;
end;


procedure TDDExpressionTranslator.WalkCanonical(aList: TDDExprNodes);

Var
  I : Integer;
  lChanged : Boolean;

begin
  For I:=0 to aList.Count-1 do
    if aList[I].HasItems then
      WalkCanonical(aList[I].Items);
  I:=0;
  While I<aList.Count do
    if aList[I].Kind=enCast then
      DropCast(aList,I)
    else
      Inc(I);
  repeat
    lChanged:=False;
    I:=0;
    While I<aList.Count do
      begin
      if RedundantGroup(aList,I) then
        begin
        UnwrapGroup(aList,I);
        lChanged:=True;
        end
      else
        Inc(I);
      end;
  until not lChanged;
  I:=0;
  While I<aList.Count-1 do
    if aList[I].IsWord('AS') and (aList[I+1].Kind=enToken)
       and (aList[I+1].TokenKind in [tkIdentifier,tkQuotedIdentifier])
       and ((I+2>=aList.Count) or aList[I+2].IsSymbol(',') or aList[I+2].IsWord('FROM')) then
      begin
      aList.Delete(I+1);
      aList.Delete(I);
      end
    else
      Inc(I);
  While (aList.Count>0) and aList[aList.Count-1].IsSymbol(';') do
    aList.Delete(aList.Count-1);
  CanonicalInLists(aList);
end;


procedure CanonicalNodes(aList : TDDExprNodes; aRules : TDDDialectRules; var aText : String); forward;


function TDDExpressionTranslator.NodesText(aList: TDDExprNodes; aFrom, aTo: Integer): String;

Var
  lList : TDDExprNodes;
  I : Integer;

begin
  Result:='';
  lList:=TDDExprNodes.Create;
  try
    lList.OwnsObjects:=False;
    For I:=aFrom to aTo do
      lList.Add(aList[I]);
    CanonicalNodes(lList,FSourceRules,Result);
  finally
    lList.Free;
  end;
end;


procedure TDDExpressionTranslator.CanonicalInLists(aList: TDDExprNodes);

Var
  lStarts : Array of Integer;
  I,J,lEnd,lCount : Integer;
  lKey,S : String;
  lSame : Boolean;
  G : TDDExprNode;
  lValues : TStringList;

begin
  lStarts:=[0];
  For I:=0 to aList.Count-1 do
    if aList[I].IsWord('OR') then
      lStarts:=Concat(lStarts,[I+1]);
  lCount:=Length(lStarts);
  lSame:=lCount>1;
  lKey:='';
  J:=0;
  While lSame and (J<lCount) do
    begin
    if J<lCount-1 then
      lEnd:=lStarts[J+1]-2
    else
      lEnd:=aList.Count-1;
    lSame:=(lEnd-lStarts[J]>=2) and (aList[lEnd].IsString or aList[lEnd].IsNumber) and aList[lEnd-1].IsSymbol('=');
    if lSame then
      begin
      S:=NodesText(aList,lStarts[J],lEnd-2);
      lSame:=(J=0) or (S=lKey);
      lKey:=S;
      end;
    Inc(J);
    end;
  if lSame then
    begin
    G:=TDDExprNode.Create(enGroup,tkSymbol,'(');
    For J:=0 to lCount-1 do
      begin
      if J<lCount-1 then
        lEnd:=lStarts[J+1]-2
      else
        lEnd:=aList.Count-1;
      if J>0 then
        G.Items.Add(TDDExprNode.Create(enToken,tkSymbol,','));
      G.Items.Add(TDDExprNode.Create(enToken,aList[lEnd].TokenKind,aList[lEnd].Text));
      end;
    For I:=aList.Count-1 downto lStarts[1]-3 do
      aList.Delete(I);
    aList.Add(TDDExprNode.Create(enToken,tkIdentifier,'IN'));
    aList.Add(G);
    end;
  lValues:=TStringList.Create;
  try
    For I:=0 to aList.Count-2 do
      if (aList[I].IsWord('IN') or aList[I].IsWord('NOT IN')) and (aList[I+1].Kind=enGroup)
         and (aList[I+1].Text='(') then
        begin
        G:=aList[I+1];
        lValues.Clear;
        lSame:=True;
        For J:=0 to G.Items.Count-1 do
          if Odd(J) then
            lSame:=lSame and G.Items[J].IsSymbol(',')
          else if G.Items[J].IsString or G.Items[J].IsNumber then
            lValues.Add(G.Items[J].Text)
          else
            lSame:=False;
        if lSame then
          begin
          lValues.Sort;
          For J:=0 to lValues.Count-1 do
            G.Items[J*2].Text:=lValues[J];
          end;
        end;
  finally
    lValues.Free;
  end;
end;


// Canonical text of a node list: tokens separated by single spaces, words in lowercase.
procedure CanonicalNodes(aList : TDDExprNodes; aRules : TDDDialectRules; var aText : String);

Var
  I : Integer;
  N : TDDExprNode;

  procedure Append(const S : String);

  begin
    if aText<>'' then
      aText:=aText+' ';
    aText:=aText+S;
  end;

begin
  For I:=0 to aList.Count-1 do
    begin
    N:=aList[I];
    case N.Kind of
      enToken :
        case N.TokenKind of
          tkString : Append(N.Text);
          tkQuotedIdentifier : Append(LowerCase(UnquoteIdentifier(N.Text,aRules.IdentifierQuoteOpen,
                                                                   aRules.IdentifierQuoteClose)));
        else
          Append(LowerCase(N.Text));
        end;
      enGroup :
        begin
        if N.Text='[' then
          Append('[')
        else
          Append('(');
        CanonicalNodes(N.Items,aRules,aText);
        if N.Text='[' then
          Append(']')
        else
          Append(')');
        end;
      enCall :
        begin
        Append(LowerCase(N.Text)+' (');
        CanonicalNodes(N.Items,aRules,aText);
        Append(')');
        end;
      enCast :
        CanonicalNodes(N.Items,aRules,aText);
    end;
    end;
end;


function TDDExpressionTranslator.CanonicalText(aRoot: TDDExprNode): String;

begin
  Result:='';
  CanonicalNodes(aRoot.Items,FSourceRules,Result);
end;


function TDDExpressionTranslator.CanonicalExpression(const aText: String): String;

Var
  lRoot : TDDExprNode;

begin
  lRoot:=Nil;
  try
    lRoot:=Parse(aText);
    WalkToPortable(lRoot.Items);
    WalkCanonical(lRoot.Items);
    Result:=CanonicalText(lRoot);
  except
    on E : EDDTranslate do
      Result:=LowerCase(DelSpace(aText));
  end;
  lRoot.Free;
end;


{ ---------------------------------------------------------------------
  Issues
  ---------------------------------------------------------------------}

function TDDTranslateIssue.AsString: String;

Const
  KindNames : Array[TDDTranslateIssueKind] of String = ('Info','Warning','Untranslated');

begin
  Result:=KindNames[FKind]+': '+FObjectName;
  if FPropName<>'' then
    Result:=Result+'.'+FPropName;
  Result:=Result+': '+FMessage;
end;


constructor TDDTranslateIssues.Create;

begin
  Inherited Create(TDDTranslateIssue);
end;


function TDDTranslateIssues.GetIssue(aIndex : Integer): TDDTranslateIssue;

begin
  Result:=TDDTranslateIssue(Items[aIndex]);
end;


function TDDTranslateIssues.AddIssue(aKind: TDDTranslateIssueKind; aObjectType: TObjectType; const aObjectName,
  aPropName, aSourceText, aMessage: String): TDDTranslateIssue;

begin
  Result:=Add as TDDTranslateIssue;
  Result.Kind:=aKind;
  Result.ObjectType:=aObjectType;
  Result.ObjectName:=aObjectName;
  Result.PropName:=aPropName;
  Result.SourceText:=aSourceText;
  Result.Message:=aMessage;
end;


function TDDTranslateIssues.IndexOfIssue(aObjectType: TObjectType; const aObjectName: String;
  const aPropName: String): Integer;

begin
  Result:=0;
  While (Result<Count)
        and not ((Issues[Result].ObjectType=aObjectType) and SameText(Issues[Result].ObjectName,aObjectName)
                 and ((aPropName='') or SameText(Issues[Result].PropName,aPropName))) do
    Inc(Result);
  if Result>=Count then
    Result:=-1;
end;


function TDDTranslateIssues.FindIssue(aObjectType: TObjectType; const aObjectName: String;
  const aPropName: String): TDDTranslateIssue;

Var
  lIdx : Integer;

begin
  lIdx:=IndexOfIssue(aObjectType,aObjectName,aPropName);
  if lIdx=-1 then
    Result:=Nil
  else
    Result:=Issues[lIdx];
end;


function TDDTranslateIssues.IsUntranslated(aObjectType: TObjectType; const aObjectName: String): Boolean;

Var
  I : Integer;

begin
  Result:=False;
  For I:=0 to Count-1 do
    With Issues[I] do
      if (Kind=tikUntranslated) and (ObjectType=aObjectType) and SameText(ObjectName,aObjectName)
         and (PropName='') then
        Exit(True);
end;


function TDDTranslateIssues.CountOf(aKind: TDDTranslateIssueKind): Integer;

Var
  I : Integer;

begin
  Result:=0;
  For I:=0 to Count-1 do
    if Issues[I].Kind=aKind then
      Inc(Result);
end;


procedure TDDTranslateIssues.ToStrings(aList: TStrings);

Var
  I : Integer;

begin
  For I:=0 to Count-1 do
    aList.Add(Issues[I].AsString);
end;


{ ---------------------------------------------------------------------
  TDDDictionaryTranslator
  ---------------------------------------------------------------------}

constructor TDDDictionaryTranslator.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FCollationMap:=TStringList.Create;
  FCharacterSetMap:=TStringList.Create;
  FIssues:=TDDTranslateIssues.Create;
end;


destructor TDDDictionaryTranslator.Destroy;

begin
  FreeAndNil(FExpr);
  FreeAndNil(FOwnedEngine);
  FreeAndNil(FIssues);
  FreeAndNil(FCharacterSetMap);
  FreeAndNil(FCollationMap);
  inherited Destroy;
end;


procedure TDDDictionaryTranslator.SetCharacterSetMap(aValue: TStrings);

begin
  FCharacterSetMap.Assign(aValue);
end;


procedure TDDDictionaryTranslator.SetCollationMap(aValue: TStrings);

begin
  FCollationMap.Assign(aValue);
end;


procedure TDDDictionaryTranslator.SetTargetEngine(aValue: TFPDDSQLEngine);

begin
  FTargetEngine:=aValue;
  if Assigned(aValue) and (FTargetDialect='') then
    FTargetDialect:=aValue.DialectName;
end;


function TDDDictionaryTranslator.Engine: TFPDDSQLEngine;

begin
  if Assigned(FTargetEngine) then
    Exit(FTargetEngine);
  if FTargetDialect='' then
    Raise EDDTranslate.Create(SErrNoTargetDialect);
  if Assigned(FOwnedEngine) and not SameText(FOwnedEngine.DialectName,FTargetDialect) then
    FreeAndNil(FOwnedEngine);
  if FOwnedEngine=Nil then
    FOwnedEngine:=CreateSQLDialectEngine(FTargetDialect);
  FOwnedEngine.TargetVersion:=FTargetVersion;
  Result:=FOwnedEngine;
end;


procedure TDDDictionaryTranslator.SetTargetServer(aEngine: TFPDDEngine);

begin
  FTargetDialect:=aEngine.SQLDialect;
  FTargetVersion:=aEngine.ServerVersion;
end;


function TDDDictionaryTranslator.Rules: TDDDialectRules;

begin
  Result:=FExpr.TargetRules;
end;


procedure TDDDictionaryTranslator.Issue(aKind: TDDTranslateIssueKind; aObjectType: TObjectType; const aName, aProp,
  aText, aMessage: String);

begin
  FIssues.AddIssue(aKind,aObjectType,aName,aProp,aText,aMessage);
end;


function TDDDictionaryTranslator.TranslateExpr(aObject: TPersistent; aObjectType: TObjectType; const aName,
  aProp, aText: String; out aResult: String): Boolean;

Var
  lHandled : Boolean;

begin
  aResult:=aText;
  if Trim(aText)='' then
    Exit(True);
  lHandled:=False;
  if Assigned(FOnTranslateExpression) then
    FOnTranslateExpression(Self,aObject,aProp,aText,aResult,lHandled);
  if lHandled then
    Exit(True);
  Result:=FExpr.Translate(aText,aResult);
  if not Result then
    Issue(tikUntranslated,aObjectType,aName,aProp,aText,Format(SIssueNotTranslated,[FExpr.LastError]));
end;


function TDDDictionaryTranslator.MapName(aMap: TStrings; const aName: String; out aMapped: String): Boolean;

Var
  lIdx : Integer;

begin
  lIdx:=aMap.IndexOfName(aName);
  Result:=lIdx<>-1;
  if Result then
    aMapped:=aMap.ValueFromIndex[lIdx]
  else
    aMapped:='';
end;


function TDDDictionaryTranslator.MapType(var aType: TFieldType; var aSize, aPrecision: Integer;
  const aDBTypeName: String; aObjectType: TObjectType; const aName: String): Boolean;

Var
  lType : TFieldType;
  lSize,lPrecision : Integer;

begin
  Result:=True;
  if (aType=ftUnknown) and (aDBTypeName<>'') then
    begin
    lType:=FExpr.SourceFieldType(aDBTypeName,lSize,lPrecision);
    if lType=ftUnknown then
      begin
      Issue(tikWarning,aObjectType,aName,'DBTypeName',aDBTypeName,Format(SIssueType,[aDBTypeName]));
      Exit(False);
      end;
    aType:=lType;
    aSize:=lSize;
    aPrecision:=lPrecision;
    end;
  if (aType in [ftString,ftWideString]) and (aSize<=0) and Rules.VarcharNeedsLength then
    begin
    Issue(tikWarning,aObjectType,aName,'Size','',SIssueVarchar);
    if aType=ftWideString then
      aType:=ftWideMemo
    else
      aType:=ftMemo;
    end
  else if (aType in [ftFixedChar,ftFixedWideChar]) and (aSize<=0) then
    aSize:=1;
end;


function TDDDictionaryTranslator.StripSchema(const aName: String): String;

Var
  lSchema,lName : String;
  P : Integer;

begin
  Result:=aName;
  P:=Pos('.',aName);
  if (P<=1) or (P>=Length(aName)) then
    Exit;
  lSchema:=Copy(aName,1,P-1);
  lName:=Copy(aName,P+1,Length(aName)-P);
  if (not FSchemasSupported) or SameText(lSchema,FExpr.SourceRules.DefaultSchema) then
    Result:=lName
  else
    Result:=lSchema+'.'+lName;
end;


procedure TDDDictionaryTranslator.TranslateCollation(var aCollation: String; aObjectType: TObjectType;
  const aName: String);

Var
  lMapped : String;

begin
  if aCollation='' then
    Exit;
  if MapName(FCollationMap,aCollation,lMapped) then
    aCollation:=lMapped
  else if not (toKeepCollations in FOptions) then
    begin
    Issue(tikWarning,aObjectType,aName,'Collation',aCollation,Format(SIssueCollation,[aCollation,FTargetDialect]));
    aCollation:='';
    end;
end;


procedure TDDDictionaryTranslator.TranslateCharacterSet(var aCharacterSet: String; aObjectType: TObjectType;
  const aName: String);

Var
  lMapped : String;

begin
  if aCharacterSet='' then
    Exit;
  if not Rules.SupportsCharacterSets then
    begin
    Issue(tikInfo,aObjectType,aName,'CharacterSet',aCharacterSet,Format(SIssueCharacterSet,[aCharacterSet,FTargetDialect]));
    aCharacterSet:='';
    end
  else if MapName(FCharacterSetMap,aCharacterSet,lMapped) then
    aCharacterSet:=lMapped
  else if DefaultCharacterSet(aCharacterSet,lMapped) then
    aCharacterSet:=lMapped
  else if not (toKeepCharacterSets in FOptions) then
    begin
    Issue(tikWarning,aObjectType,aName,'CharacterSet',aCharacterSet,Format(SIssueCharacterSet,[aCharacterSet,FTargetDialect]));
    aCharacterSet:='';
    end;
end;


function TDDDictionaryTranslator.DefaultCharacterSet(const aCharacterSet: String; out aMapped: String): Boolean;

Var
  lPortable : String;

begin
  lPortable:=FExpr.SourceRules.PortableCharacterSet(aCharacterSet);
  if lPortable='' then
    lPortable:=aCharacterSet;
  aMapped:=Rules.NativeCharacterSet(lPortable);
  Result:=aMapped<>'';
end;


procedure TDDDictionaryTranslator.TranslateSchemas;

Var
  I : Integer;
  lDefault : String;
  lSupported : Boolean;

  function Adapt(const aSchema : String) : String;

  begin
    if (not lSupported) or ((lDefault<>'') and SameText(aSchema,lDefault)) then
      Result:=''
    else
      Result:=aSchema;
  end;

begin
  lSupported:=Engine.SupportsSchemas;
  FSchemasSupported:=lSupported;
  lDefault:=FExpr.SourceRules.DefaultSchema;
  if not lSupported then
    For I:=FDD.Schemas.Count-1 downto 0 do
      begin
      Issue(tikInfo,otSchemaDef,FDD.Schemas[I].SchemaName,'','',Format(SIssueSchemaDropped,[FTargetDialect]));
      FDD.Schemas[I].Free;
      end;
  For I:=0 to FDD.Tables.Count-1 do
    FDD.Tables[I].SchemaName:=Adapt(FDD.Tables[I].SchemaName);
  For I:=0 to FDD.Views.Count-1 do
    FDD.Views[I].SchemaName:=Adapt(FDD.Views[I].SchemaName);
  For I:=0 to FDD.Procedures.Count-1 do
    FDD.Procedures[I].SchemaName:=Adapt(FDD.Procedures[I].SchemaName);
  For I:=0 to FDD.Sequences.Count-1 do
    begin
    FDD.Sequences[I].SchemaName:=Adapt(FDD.Sequences[I].SchemaName);
    FDD.Sequences[I].OwnedByTable:=StripSchema(FDD.Sequences[I].OwnedByTable);
    end;
  For I:=0 to FDD.Domains.Count-1 do
    FDD.Domains[I].SchemaName:=Adapt(FDD.Domains[I].SchemaName);
  For I:=0 to FDD.UserTypes.Count-1 do
    FDD.UserTypes[I].SchemaName:=Adapt(FDD.UserTypes[I].SchemaName);
  For I:=0 to FDD.Triggers.Count-1 do
    FDD.Triggers[I].TableName:=StripSchema(FDD.Triggers[I].TableName);
end;


// Length of the longest value of an enum type, at least 1.
function EnumLength(aType : TDDUserTypeDef) : Integer;

Var
  I : Integer;

begin
  Result:=1;
  For I:=0 to aType.Values.Count-1 do
    if Length(aType.Values[I])>Result then
      Result:=Length(aType.Values[I]);
end;


// Comma-separated quoted values of an enum type.
function EnumValueList(aType : TDDUserTypeDef) : String;

Var
  I : Integer;

begin
  Result:='';
  For I:=0 to aType.Values.Count-1 do
    begin
    if I>0 then
      Result:=Result+', ';
    Result:=Result+''''+StringReplace(aType.Values[I],'''','''''',[rfReplaceAll])+'''';
    end;
end;


// Fields of all tables whose native type names user type aName.
procedure FieldsOfUserType(aDD : TFPDataDictionary; const aName : String; aList : TFPList);

Var
  I,J : Integer;
  F : TDDFieldDef;

begin
  aList.Clear;
  For I:=0 to aDD.Tables.Count-1 do
    For J:=0 to aDD.Tables[I].Fields.Count-1 do
      begin
      F:=aDD.Tables[I].Fields[J];
      if SameText(Trim(F.DBTypeName),aName) then
        aList.Add(F);
      end;
end;


procedure TDDDictionaryTranslator.TranslateUserTypes;

Var
  I,J : Integer;
  UT : TDDUserTypeDef;
  D : TDDDomainDef;
  F : TDDFieldDef;
  lFields : TFPList;
  lName : String;
  lType : TFieldType;
  lSize,lPrecision : Integer;

begin
  lFields:=TFPList.Create;
  try
    For I:=FDD.UserTypes.Count-1 downto 0 do
      begin
      UT:=FDD.UserTypes[I];
      lName:=UT.TypeName;
      FieldsOfUserType(FDD,lName,lFields);
      case UT.Kind of
        utEnum :
          if not Engine.SupportsEnumTypes then
            begin
            if Engine.SupportsDomains then
              begin
              Issue(tikInfo,otUserTypeDef,lName,'','',SIssueEnumToDomain);
              D:=FDD.Domains.AddDomain(lName);
              D.FieldType:=ftString;
              D.Size:=EnumLength(UT);
              D.SchemaName:=UT.SchemaName;
              D.Comment:=UT.Comment;
              if UT.Values.Count>0 then
                D.CheckConstraint:='VALUE IN ('+EnumValueList(UT)+')';
              For J:=0 to lFields.Count-1 do
                begin
                F:=TDDFieldDef(lFields[J]);
                F.DBTypeName:='';
                F.FieldType:=ftString;
                F.Size:=D.Size;
                F.DomainName:=lName;
                end;
              end
            else
              begin
              Issue(tikInfo,otUserTypeDef,lName,'','',SIssueEnumToCheck);
              For J:=0 to lFields.Count-1 do
                begin
                F:=TDDFieldDef(lFields[J]);
                F.DBTypeName:='';
                F.FieldType:=ftString;
                F.Size:=EnumLength(UT);
                if (UT.Values.Count>0) and (Trim(F.Constraint)='') then
                  F.Constraint:=F.FieldName+' IN ('+EnumValueList(UT)+')';
                end;
              end;
            UT.Free;
            end;
        utComposite :
          if not Rules.SupportsCompositeTypes then
            begin
            Issue(tikUntranslated,otUserTypeDef,lName,'','',Format(SIssueCompositeDropped,[FTargetDialect]));
            UT.Free;
            end;
        utAlias :
          begin
          lType:=UT.FieldType;
          lSize:=UT.Size;
          lPrecision:=UT.Precision;
          MapType(lType,lSize,lPrecision,UT.DBTypeName,otUserTypeDef,lName);
          UT.FieldType:=lType;
          UT.Size:=lSize;
          UT.Precision:=lPrecision;
          if not Engine.SupportsDomains then
            begin
            Issue(tikInfo,otUserTypeDef,lName,'','',Format(SIssueDomainInlined,[FTargetDialect]));
            For J:=0 to lFields.Count-1 do
              begin
              F:=TDDFieldDef(lFields[J]);
              F.DBTypeName:='';
              F.FieldType:=UT.FieldType;
              F.Size:=UT.Size;
              F.Precision:=UT.Precision;
              end;
            UT.Free;
            end
          else
            UT.DBTypeName:='';
          end;
      end;
      end;
  finally
    lFields.Free;
  end;
end;


procedure TDDDictionaryTranslator.TranslateDomains;

Var
  I : Integer;
  D : TDDDomainDef;
  lType : TFieldType;
  lSize,lPrecision : Integer;
  lName,S,lCollation,lCharSet : String;

begin
  For I:=0 to FDD.Domains.Count-1 do
    begin
    D:=FDD.Domains[I];
    lName:=D.DomainName;
    lType:=D.FieldType;
    lSize:=D.Size;
    lPrecision:=D.Precision;
    if MapType(lType,lSize,lPrecision,D.DBTypeName,otDomainDef,lName) then
      D.DBTypeName:='';
    D.FieldType:=lType;
    D.Size:=lSize;
    D.Precision:=lPrecision;
    lCollation:=D.Collation;
    TranslateCollation(lCollation,otDomainDef,lName);
    D.Collation:=lCollation;
    lCharSet:=D.CharacterSet;
    TranslateCharacterSet(lCharSet,otDomainDef,lName);
    D.CharacterSet:=lCharSet;
    if TranslateExpr(D,otDomainDef,lName,'DefaultExpression',D.DefaultExpression,S) then
      D.DefaultExpression:=S
    else
      D.DefaultExpression:='';
    if TranslateExpr(D,otDomainDef,lName,'CheckConstraint',D.CheckConstraint,S) then
      D.CheckConstraint:=S
    else
      D.CheckConstraint:='';
    end;
end;


// aExpression with every VALUE keyword replaced by aFieldName.
function ReplaceValueKeyword(const aExpression, aFieldName : String; aRules : TDDDialectRules) : String;

Var
  lRoot : TDDExprNode;

  procedure Walk(aList : TDDExprNodes);

  Var
    I : Integer;

  begin
    For I:=0 to aList.Count-1 do
      if aList[I].IsWord('VALUE') then
        aList[I].Text:=aFieldName
      else if aList[I].HasItems then
        Walk(aList[I].Items);
  end;

begin
  lRoot:=DDParseExpression(aExpression,aRules);
  try
    Walk(lRoot.Items);
    Result:=Trim(lRoot.SQL);
  finally
    lRoot.Free;
  end;
end;


procedure TDDDictionaryTranslator.InlineDomains;

Var
  I,J : Integer;
  F : TDDFieldDef;
  D : TDDDomainDef;
  S : String;

begin
  For I:=0 to FDD.Tables.Count-1 do
    For J:=0 to FDD.Tables[I].Fields.Count-1 do
      begin
      F:=FDD.Tables[I].Fields[J];
      if F.DomainName='' then
        Continue;
      D:=FDD.Domains.FindDomain(F.DomainName);
      F.DomainName:='';
      if D=Nil then
        Continue;
      F.FieldType:=D.FieldType;
      F.Size:=D.Size;
      F.Precision:=D.Precision;
      F.Required:=F.Required or D.Required;
      if (F.DBDefault='') then
        F.DBDefault:=D.DefaultExpression;
      if (F.Collation='') then
        F.Collation:=D.Collation;
      if (F.CharacterSet='') then
        F.CharacterSet:=D.CharacterSet;
      if Trim(D.CheckConstraint)<>'' then
        begin
        S:=ReplaceValueKeyword(D.CheckConstraint,F.FieldName,Rules);
        if Trim(F.Constraint)<>'' then
          F.Constraint:='('+F.Constraint+') AND ('+S+')'
        else
          F.Constraint:=S;
        end;
      end;
  For I:=FDD.Domains.Count-1 downto 0 do
    begin
    Issue(tikInfo,otDomainDef,FDD.Domains[I].DomainName,'','',Format(SIssueDomainInlined,[FTargetDialect]));
    FDD.Domains[I].Free;
    end;
end;


procedure TDDDictionaryTranslator.MoveDomainConstraints;

Var
  I,J : Integer;
  T : TDDTableDef;
  F : TDDFieldDef;
  D : TDDDomainDef;
  lName : String;

begin
  For I:=0 to FDD.Tables.Count-1 do
    begin
    T:=FDD.Tables[I];
    For J:=0 to T.Fields.Count-1 do
      begin
      F:=T.Fields[J];
      if F.DomainName='' then
        Continue;
      D:=FDD.Domains.FindDomain(F.DomainName);
      if D=Nil then
        Continue;
      if (F.DBDefault='') and (F.IdentityKind=ikNone) then
        F.DBDefault:=D.DefaultExpression;
      if Trim(D.CheckConstraint)<>'' then
        begin
        lName:=Copy('ck_'+T.TableName+'_'+F.FieldName,1,Engine.MaxIdentifierLength);
        if T.TableName=UpperCase(T.TableName) then
          lName:=UpperCase(lName);
        if T.CheckConstraints.FindCheckConstraint(lName)=Nil then
          T.CheckConstraints.AddCheckConstraint(lName).Expression:=ReplaceValueKeyword(D.CheckConstraint,F.FieldName,Rules);
        end;
      end;
    end;
  For I:=0 to FDD.Domains.Count-1 do
    begin
    D:=FDD.Domains[I];
    if (D.DefaultExpression<>'') or (Trim(D.CheckConstraint)<>'') then
      begin
      Issue(tikInfo,otDomainDef,D.DomainName,'','',Format(SIssueDomainChecks,[FTargetDialect]));
      D.DefaultExpression:='';
      D.CheckConstraint:='';
      end;
    end;
end;


// True if aSequence feeds an identity column of a table of aDD.
function IsIdentityOwned(aDD : TFPDataDictionary; aSequence : TDDSequenceDef) : Boolean;

Var
  T : TDDTableDef;
  F : TDDFieldDef;

begin
  Result:=False;
  if (aSequence.OwnedByTable='') or (aSequence.OwnedByField='') then
    Exit;
  T:=aDD.Tables.FindTable(aSequence.OwnedByTable);
  if T=Nil then
    Exit;
  F:=T.Fields.FindField(aSequence.OwnedByField);
  Result:=Assigned(F) and (F.IdentityKind in [ikByDefault,ikAlways]);
end;


procedure TDDDictionaryTranslator.TranslateSequences;

Var
  I : Integer;
  Q : TDDSequenceDef;

begin
  For I:=FDD.Sequences.Count-1 downto 0 do
    begin
    Q:=FDD.Sequences[I];
    if IsIdentityOwned(FDD,Q) then
      begin
      Issue(tikInfo,otSequenceDef,Q.SequenceName,'','',SIssueIdentitySequence);
      Q.Free;
      Continue;
      end;
    if Engine.CreateSequenceSQL(Q)='' then
      begin
      Issue(tikUntranslated,otSequenceDef,Q.SequenceName,'','',Format(SIssueSequenceDropped,[FTargetDialect]));
      Q.Free;
      Continue;
      end;
    if (not Rules.SupportsSequenceOptions)
            and ((Q.MinValue<>0) or (Q.MaxValue<>0) or Q.Cycle or (Q.CacheSize>1)) then
      begin
      Issue(tikWarning,otSequenceDef,Q.SequenceName,'','',Format(SIssueSequenceOptions,[FTargetDialect]));
      Q.MinValue:=0;
      Q.MaxValue:=0;
      Q.Cycle:=False;
      Q.CacheSize:=0;
      end;
    if (Q.DataType<>ftUnknown) and not Rules.SupportsSequenceDataType then
      begin
      Issue(tikInfo,otSequenceDef,Q.SequenceName,'DataType','',Format(SIssueSequenceDataType,[FTargetDialect]));
      Q.DataType:=ftUnknown;
      end;
    end;
end;


procedure TDDDictionaryTranslator.TranslateExceptions;

Var
  I : Integer;

begin
  For I:=FDD.Exceptions.Count-1 downto 0 do
    if Engine.CreateExceptionSQL(FDD.Exceptions[I])='' then
      begin
      Issue(tikUntranslated,otExceptionDef,FDD.Exceptions[I].ExceptionName,'','',
            Format(SIssueExceptionDropped,[FTargetDialect]));
      FDD.Exceptions[I].Free;
      end;
end;


procedure TDDDictionaryTranslator.TranslateField(aTable: TDDTableDef; aField: TDDFieldDef);

Var
  lName,S,lCollation,lCharSet : String;
  lType : TFieldType;
  lSize,lPrecision : Integer;
  lStored : Boolean;

begin
  lName:=aTable.TableName+'.'+aField.FieldName;
  if (aField.IdentityKind=ikByDefault) and Rules.IdentityAlwaysOnly then
    begin
    Issue(tikInfo,otField,lName,'IdentityKind','',Format(SIssueIdentityAlways,[FTargetDialect]));
    aField.IdentityKind:=ikAlways;
    end;
  if (aField.IdentityKind in [ikByDefault,ikAlways]) and not Rules.SupportsIdentityOptions then
    begin
    if (aField.IdentityKind=ikAlways) or not (aField.IdentityStart in [0,1])
       or not (aField.IdentityIncrement in [0,1]) then
      Issue(tikWarning,otField,lName,'IdentityKind','',Format(SIssueIdentityOptions,[FTargetDialect]));
    aField.IdentityKind:=ikByDefault;
    aField.IdentityStart:=0;
    aField.IdentityIncrement:=0;
    end;
  if (aField.IdentityKind in [ikByDefault,ikAlways]) and (Rules.IdentityFieldType<>ftUnknown) then
    aField.FieldType:=Rules.IdentityFieldType;
  if (aField.DBTypeName='') or (FDD.UserTypes.FindUserType(Trim(aField.DBTypeName))=Nil) then
    begin
    lType:=aField.FieldType;
    lSize:=aField.Size;
    lPrecision:=aField.Precision;
    if MapType(lType,lSize,lPrecision,aField.DBTypeName,otField,lName) then
      aField.DBTypeName:='';
    aField.FieldType:=lType;
    aField.Size:=lSize;
    aField.Precision:=lPrecision;
    end;
  lCollation:=aField.Collation;
  TranslateCollation(lCollation,otField,lName);
  aField.Collation:=lCollation;
  lCharSet:=aField.CharacterSet;
  TranslateCharacterSet(lCharSet,otField,lName);
  aField.CharacterSet:=lCharSet;
  if aField.ComputedExpression<>'' then
    begin
    if TranslateExpr(aField,otField,lName,'ComputedExpression',aField.ComputedExpression,S) then
      aField.ComputedExpression:=S
    else
      aField.ComputedExpression:='';
    lStored:=aField.ComputedStored;
    case Rules.ComputedStorage of
      cpVirtualOnly : lStored:=False;
      cpStoredOnly : lStored:=True;
    else
      ;
    end;
    if (aField.ComputedExpression<>'') and (lStored<>aField.ComputedStored) then
      Issue(tikInfo,otField,lName,'ComputedStored','',Format(SIssueStored,[FTargetDialect]));
    aField.ComputedStored:=lStored;
    end;
  if aField.DBDefault<>'' then
    begin
    if (not Rules.SequenceInDefault) and (Pos('nextval (',FExpr.CanonicalExpression(aField.DBDefault))>0) then
      begin
      Issue(tikInfo,otField,lName,'DBDefault',aField.DBDefault,Format(SIssueSequenceDefault,[FTargetDialect]));
      aField.DBDefault:='';
      if aField.IdentityKind in [ikNone,ikSequenceTrigger] then
        begin
        aField.IdentityKind:=ikByDefault;
        aField.SequenceName:='';
        end;
      end
    else if (aField.FieldType=ftBoolean) and ((aField.DBDefault='1') or (aField.DBDefault='0'))
            and Rules.HasBooleanLiterals(Engine)
            and not FExpr.SourceRules.HasBooleanLiterals(FExpr.SourceEngine) then
      begin
      Issue(tikInfo,otField,lName,'DBDefault',aField.DBDefault,SIssueBooleanDefault);
      if aField.DBDefault='1' then
        aField.DBDefault:='TRUE'
      else
        aField.DBDefault:='FALSE';
      end
    else if TranslateExpr(aField,otField,lName,'DBDefault',aField.DBDefault,S) then
      aField.DBDefault:=S
    else
      aField.DBDefault:='';
    end;
  if TranslateExpr(aField,otField,lName,'Constraint',aField.Constraint,S) then
    aField.Constraint:=S
  else
    aField.Constraint:='';
end;


// True if aExpression is a single function call or is enclosed in one pair of parentheses.
function IsCallOrGroup(const aExpression : String; aRules : TDDDialectRules) : Boolean;

Var
  lRoot : TDDExprNode;

begin
  Result:=False;
  try
    lRoot:=DDParseExpression(aExpression,aRules);
    try
      Result:=(lRoot.Items.Count=1) and (lRoot.Items[0].Kind in [enCall,enGroup,enCast]);
    finally
      lRoot.Free;
    end;
  except
    on E : EDDTranslate do
      Result:=False;
  end;
end;


procedure TDDDictionaryTranslator.AddIdentityPrimaryKey(aTable: TDDTableDef);

Var
  I : Integer;
  F : TDDFieldDef;
  X : TDDIndexDef;
  lName : String;

begin
  if aTable.PrimaryIndexDef<>Nil then
    Exit;
  F:=Nil;
  For I:=0 to aTable.Fields.Count-1 do
    if aTable.Fields[I].IdentityKind in [ikByDefault,ikAlways] then
      begin
      if Assigned(F) then
        Exit;
      F:=aTable.Fields[I];
      end;
  if F=Nil then
    Exit;
  lName:=Copy('pk_'+aTable.TableName,1,Engine.MaxIdentifierLength);
  if aTable.TableName=UpperCase(aTable.TableName) then
    lName:=UpperCase(lName);
  X:=aTable.Indexes.AddIndex(lName);
  X.Fields:=F.FieldName;
  X.Options:=[ixPrimary,ixUnique];
  X.ConstraintName:=lName;
  aTable.PrimaryKeyConstraintName:=lName;
  Issue(tikInfo,otField,aTable.TableName+'.'+F.FieldName,'','',Format(SIssueIdentityKey,[F.FieldName]));
end;


procedure TDDDictionaryTranslator.TranslateTable(aTable: TDDTableDef);

Var
  I : Integer;
  X : TDDIndexDef;
  K : TDDForeignKeyDef;
  C : TDDCheckConstraintDef;
  lName,lTable,S : String;
  lDrop : Boolean;

begin
  lTable:=aTable.TableName;
  if FExpr.SourceRules.IdentityIsPrimaryKey and not Rules.IdentityIsPrimaryKey then
    AddIdentityPrimaryKey(aTable);
  For I:=0 to aTable.Fields.Count-1 do
    TranslateField(aTable,aTable.Fields[I]);
  For I:=aTable.Indexes.Count-1 downto 0 do
    begin
    X:=aTable.Indexes[I];
    lName:=lTable+'.'+X.IndexName;
    if (X.ConstraintName<>'') and (aTable.ForeignKeys.FindForeignKey(X.ConstraintName)<>Nil)
       and not Rules.ForeignKeyIndexes then
      begin
      Issue(tikInfo,otIndexDef,lName,'','',Format(SIssueForeignKeyIndex,[FTargetDialect]));
      X.Free;
      Continue;
      end;
    if (X.ConstraintName<>'') and (aTable.UniqueConstraints.FindUniqueConstraint(X.ConstraintName)<>Nil)
       and not Rules.UniqueConstraintIndexes then
      begin
      Issue(tikInfo,otIndexDef,lName,'','',Format(SIssueUniqueIndex,[FTargetDialect]));
      X.Free;
      Continue;
      end;
    lDrop:=False;
    if X.Expression<>'' then
      begin
      if TranslateExpr(X,otIndexDef,lName,'Expression',X.Expression,S) then
        begin
        if Rules.IndexExpressionNeedsParens and not IsCallOrGroup(S,Rules) then
          S:='('+Trim(S)+')';
        X.Expression:=S;
        end
      else
        lDrop:=True;
      end;
    if (not lDrop) and (Trim(X.WhereClause)<>'') then
      begin
      if not Rules.SupportsPartialIndexes(Engine) then
        begin
        if ixUnique in X.Options then
          begin
          Issue(tikUntranslated,otIndexDef,lName,'','',Format(SIssueWhereDropped,[FTargetDialect]));
          lDrop:=True;
          end
        else
          begin
          Issue(tikWarning,otIndexDef,lName,'WhereClause',X.WhereClause,Format(SIssueWhereDropped,[FTargetDialect]));
          X.WhereClause:='';
          end;
        end
      else if TranslateExpr(X,otIndexDef,lName,'WhereClause',X.WhereClause,S) then
        X.WhereClause:=S
      else
        lDrop:=True;
      end;
    if lDrop then
      begin
      if not FIssues.IsUntranslated(otIndexDef,lName) then
        Issue(tikUntranslated,otIndexDef,lName,'','',Format(SIssueDropped,[X.IndexName]));
      X.Free;
      Continue;
      end;
    if ((ixExpression in X.Options) or ((X.Expression<>'') and (Trim(X.Fields)='')))
       and not Engine.SupportsExpressionIndexes then
      begin
      Issue(tikUntranslated,otIndexDef,lName,'','',Format(SIssueExpressionIndex,[FTargetDialect]));
      X.Free;
      Continue;
      end;
    if (X.IncludedFields<>'') and not Rules.SupportsIncludedFields(Engine) then
      begin
      Issue(tikWarning,otIndexDef,lName,'IncludedFields',X.IncludedFields,Format(SIssueIncludedFields,[FTargetDialect]));
      X.IncludedFields:='';
      end;
    if not Rules.SupportsIndexMethod(X.IndexMethod) then
      begin
      Issue(tikWarning,otIndexDef,lName,'IndexMethod',X.IndexMethod,
            Format(SIssueMethodDropped,[X.IndexMethod,FTargetDialect]));
      X.IndexMethod:='';
      end;
    end;
  For I:=aTable.CheckConstraints.Count-1 downto 0 do
    begin
    C:=aTable.CheckConstraints[I];
    lName:=lTable+'.'+C.ConstraintName;
    if TranslateExpr(C,otCheckConstraintDef,lName,'Expression',C.Expression,S) then
      C.Expression:=S
    else
      begin
      Issue(tikUntranslated,otCheckConstraintDef,lName,'','',Format(SIssueDropped,[C.ConstraintName]));
      C.Free;
      end;
    end;
  For I:=0 to aTable.ForeignKeys.Count-1 do
    begin
    K:=aTable.ForeignKeys[I];
    lName:=lTable+'.'+K.KeyName;
    K.ReferencesTable:=StripSchema(K.ReferencesTable);
    if (K.MatchType<>'') and not Rules.SupportsMatchType then
      begin
      if not SameText(K.MatchType,'SIMPLE') then
        Issue(tikWarning,otForeignKeyDef,lName,'MatchType',K.MatchType,Format(SIssueMatchType,[FTargetDialect]));
      K.MatchType:='';
      end;
    if (K.Deferrable<>dfNotDeferrable) and not Rules.SupportsDeferrable then
      begin
      Issue(tikWarning,otForeignKeyDef,lName,'Deferrable','',Format(SIssueDeferrable,[FTargetDialect]));
      K.Deferrable:=dfNotDeferrable;
      end;
    if (K.OnUpdate in [faCascade,faSetNull,faSetDefault]) and not Rules.SupportsOnUpdateActions then
      begin
      Issue(tikWarning,otForeignKeyDef,lName,'OnUpdate','',Format(SIssueOnUpdate,[FTargetDialect]));
      K.OnUpdate:=faNone;
      end;
    end;
end;


function TDDDictionaryTranslator.EngineRejects(aObject: TDDObjectDef): Boolean;

begin
  Result:=False;
  try
    if aObject is TDDViewDef then
      Engine.CreateViewSQL(TDDViewDef(aObject))
    else if aObject is TDDProcedureDef then
      Engine.CreateProcedureSQL(TDDProcedureDef(aObject))
    else if aObject is TDDTriggerDef then
      Engine.CreateTriggerSQL(TDDTriggerDef(aObject));
  except
    on E : Exception do
      begin
      Issue(tikUntranslated,aObject.DDObjectType,aObject.ObjectName,'','',Format(SIssueDropped,[E.Message]));
      Result:=True;
      end;
  end;
end;


function TDDDictionaryTranslator.TranslateProcedural(aObject: TDDObjectDef; var aSource: String;
  const aSourceDialect: String): Boolean;

Var
  S : String;

begin
  S:=aSource;
  Result:=False;
  if Assigned(FOnTranslateSource) then
    FOnTranslateSource(Self,aObject,aSourceDialect,S,Result);
  if Result then
    aSource:=S;
end;


procedure TDDDictionaryTranslator.TranslateViews;

Var
  I,J : Integer;
  V : TDDViewDef;
  lDialect,S : String;
  lHandled,lChanged : Boolean;
  lDropped : TStringList;

begin
  lDropped:=TStringList.Create;
  try
    For I:=FDD.Views.Count-1 downto 0 do
      begin
      V:=FDD.Views[I];
      lDialect:=V.SourceDialect;
      if lDialect='' then
        lDialect:=FSource;
      if SameText(lDialect,FTargetDialect) then
        Continue;
      S:=V.Source;
      lHandled:=TranslateProcedural(V,S,lDialect);
      if (not lHandled) and SameText(lDialect,FSource) then
        lHandled:=TranslateExpr(V,otViewDef,V.ViewName,'Source',V.Source,S);
      if lHandled then
        begin
        V.Source:=S;
        V.SourceDialect:=FTargetDialect;
        if V.Materialized and not Rules.SupportsMaterializedViews then
          begin
          Issue(tikWarning,otViewDef,V.ViewName,'Materialized','',Format(SIssueMaterialized,[FTargetDialect]));
          V.Materialized:=False;
          end;
        end
      else
        begin
        if not FIssues.IsUntranslated(otViewDef,V.ViewName) then
          Issue(tikUntranslated,otViewDef,V.ViewName,'',V.Source,Format(SIssueProcedural,[lDialect,FTargetDialect]));
        lDropped.Add(V.ViewName);
        V.Free;
        end;
      end;
    For I:=FDD.Views.Count-1 downto 0 do
      if EngineRejects(FDD.Views[I]) then
        begin
        lDropped.Add(FDD.Views[I].ViewName);
        FDD.Views[I].Free;
        end;
    repeat
      lChanged:=False;
      For I:=FDD.Views.Count-1 downto 0 do
        begin
        V:=FDD.Views[I];
        For J:=0 to lDropped.Count-1 do
          if Assigned(V) and DDSourceRefersTo(V.Source,lDropped[J]) then
            begin
            Issue(tikUntranslated,otViewDef,V.ViewName,'',V.Source,Format(SIssueViewDepends,[lDropped[J]]));
            lDropped.Add(V.ViewName);
            V.Free;
            V:=Nil;
            lChanged:=True;
            end;
        end;
    until not lChanged;
  finally
    lDropped.Free;
  end;
end;


procedure TDDDictionaryTranslator.TranslateRoutines;

Var
  I,J : Integer;
  P : TDDProcedureDef;
  A : TDDProcedureParamDef;
  lType : TFieldType;
  lSize,lPrecision : Integer;
  lDialect,S : String;

begin
  For I:=0 to FDD.Procedures.Count-1 do
    begin
    P:=FDD.Procedures[I];
    For J:=0 to P.Params.Count-1 do
      begin
      A:=P.Params[J];
      if (A.DBTypeName<>'') and (FDD.UserTypes.FindUserType(Trim(A.DBTypeName))<>Nil) then
        Continue;
      lType:=A.FieldType;
      lSize:=A.Size;
      lPrecision:=A.Precision;
      if MapType(lType,lSize,lPrecision,A.DBTypeName,otProcedureParamDef,P.ProcedureName+'.'+A.ParamName) then
        A.DBTypeName:='';
      A.FieldType:=lType;
      A.Size:=lSize;
      A.Precision:=lPrecision;
      end;
    TranslateRoutineCharacteristics(P);
    if P.ReturnType<>'' then
      begin
      lType:=FExpr.SourceFieldType(P.ReturnType,lSize,lPrecision);
      if lType<>ftUnknown then
        begin
        if P.ReturnFieldType=ftUnknown then
          P.ReturnFieldType:=lType;
        P.ReturnType:='';
        end;
      end;
    lDialect:=P.SourceDialect;
    if lDialect='' then
      lDialect:=FSource;
    if SameText(lDialect,FTargetDialect) then
      Continue;
    S:=P.Body;
    if TranslateProcedural(P,S,lDialect) then
      begin
      P.Body:=S;
      P.SourceDialect:=FTargetDialect;
      end
    else
      begin
      P.SourceDialect:=lDialect;
      Issue(tikUntranslated,otProcedureDef,P.ProcedureName,'',P.Body,Format(SIssueProcedural,[lDialect,FTargetDialect]));
      end;
    end;
  For I:=FDD.Procedures.Count-1 downto 0 do
    if EngineRejects(FDD.Procedures[I]) then
      FDD.Procedures[I].Free;
end;


procedure TDDDictionaryTranslator.TranslateRoutineCharacteristics(aProc: TDDProcedureDef);

begin
  if (aProc.SQLSecurity<>sqsDefault) and not Rules.SupportsSQLSecurity then
    begin
    Issue(tikInfo,otProcedureDef,aProc.ProcedureName,'SQLSecurity','',Format(SIssueSQLSecurity,[FTargetDialect]));
    aProc.SQLSecurity:=sqsDefault;
    end;
  if (aProc.DataAccess<>dacDefault) and not Rules.SupportsDataAccess then
    begin
    Issue(tikInfo,otProcedureDef,aProc.ProcedureName,'DataAccess','',Format(SIssueDataAccess,[FTargetDialect]));
    aProc.DataAccess:=dacDefault;
    end;
  if (aProc.Volatility<>volDefault) and not Rules.SupportsVolatility then
    begin
    Issue(tikInfo,otProcedureDef,aProc.ProcedureName,'Volatility','',Format(SIssueVolatility,[FTargetDialect]));
    aProc.Volatility:=volDefault;
    end;
end;


procedure TDDDictionaryTranslator.TranslateTriggers;

Var
  I : Integer;
  T : TDDTriggerDef;
  lDialect,S : String;

begin
  For I:=0 to FDD.Triggers.Count-1 do
    begin
    T:=FDD.Triggers[I];
    lDialect:=T.SourceDialect;
    if lDialect='' then
      lDialect:=FSource;
    if SameText(lDialect,FTargetDialect) then
      Continue;
    if (T.WhenClause<>'') and FExpr.Translate(T.WhenClause,S) then
      T.WhenClause:=S;
    S:=T.Body;
    if TranslateProcedural(T,S,lDialect) then
      begin
      T.Body:=S;
      T.SourceDialect:=FTargetDialect;
      end
    else
      begin
      T.SourceDialect:=lDialect;
      Issue(tikUntranslated,otTriggerDef,T.TriggerName,'',T.Body,Format(SIssueProcedural,[lDialect,FTargetDialect]));
      end;
    end;
  For I:=FDD.Triggers.Count-1 downto 0 do
    if EngineRejects(FDD.Triggers[I]) then
      FDD.Triggers[I].Free;
end;


procedure TDDDictionaryTranslator.TranslateGrants;

Var
  I : Integer;
  G : TDDGrantDef;
  lKeep : Boolean;

begin
  For I:=FDD.Grants.Count-1 downto 0 do
    begin
    G:=FDD.Grants[I];
    lKeep:=toKeepGrants in FOptions;
    if lKeep then
      case G.ObjectType of
        otTable,otTables : lKeep:=FDD.Tables.FindTable(StripSchema(G.ObjectName))<>Nil;
        otViewDef,otViewDefs : lKeep:=FDD.Views.FindView(StripSchema(G.ObjectName))<>Nil;
      else
        lKeep:=False;
      end;
    if lKeep then
      G.ObjectName:=StripSchema(G.ObjectName)
    else
      begin
      Issue(tikInfo,otGrantDef,G.ObjectName,'','',SIssueGrants);
      G.Free;
      end;
    end;
end;


procedure TDDDictionaryTranslator.TranslateComments;

Var
  I,J : Integer;
  T : TDDTableDef;
  lFound : Boolean;

begin
  if Engine.SupportsComments then
    Exit;
  lFound:=False;
  For I:=0 to FDD.Tables.Count-1 do
    begin
    T:=FDD.Tables[I];
    lFound:=lFound or (T.Comment<>'');
    T.Comment:='';
    For J:=0 to T.Fields.Count-1 do
      begin
      lFound:=lFound or (T.Fields[J].Comment<>'');
      T.Fields[J].Comment:='';
      end;
    For J:=0 to T.Indexes.Count-1 do
      T.Indexes[J].Comment:='';
    For J:=0 to T.ForeignKeys.Count-1 do
      T.ForeignKeys[J].Comment:='';
    For J:=0 to T.CheckConstraints.Count-1 do
      T.CheckConstraints[J].Comment:='';
    For J:=0 to T.UniqueConstraints.Count-1 do
      T.UniqueConstraints[J].Comment:='';
    end;
  For I:=0 to FDD.Views.Count-1 do
    begin
    lFound:=lFound or (FDD.Views[I].Comment<>'');
    FDD.Views[I].Comment:='';
    end;
  For I:=0 to FDD.Procedures.Count-1 do
    FDD.Procedures[I].Comment:='';
  For I:=0 to FDD.Triggers.Count-1 do
    FDD.Triggers[I].Comment:='';
  For I:=0 to FDD.Sequences.Count-1 do
    FDD.Sequences[I].Comment:='';
  For I:=0 to FDD.Domains.Count-1 do
    FDD.Domains[I].Comment:='';
  if lFound then
    Issue(tikInfo,otUnknown,'','Comment','',Format(SIssueComments,[FTargetDialect]));
end;


function TDDDictionaryTranslator.Translate(aSource, aTarget: TFPDataDictionary): Boolean;

Var
  I : Integer;
  lEngine : TFPDDSQLEngine;

begin
  FIssues.Clear;
  aTarget.Assign(aSource);
  lEngine:=Engine;
  if FTargetDialect='' then
    FTargetDialect:=lEngine.DialectName;
  FSource:=FSourceDialect;
  if FSource='' then
    FSource:=aSource.SourceDialect;
  if FSource='' then
    FSource:=DDPortableDialect;
  if SameText(FSource,FTargetDialect) then
    Exit(True);
  FreeAndNil(FExpr);
  FExpr:=TDDExpressionTranslator.Create(FSource,FTargetDialect);
  FExpr.TargetEngine:=lEngine;
  FExpr.Dictionary:=aTarget;
  FDD:=aTarget;
  try
    aTarget.SourceDialect:=FTargetDialect;
    aTarget.SourceVersion:=lEngine.TargetVersion;
    TranslateSchemas;
    TranslateUserTypes;
    TranslateDomains;
    For I:=0 to FDD.Tables.Count-1 do
      TranslateTable(FDD.Tables[I]);
    if lEngine.SupportsDomains and not Rules.SupportsDomainConstraints then
      MoveDomainConstraints;
    TranslateSequences;
    TranslateExceptions;
    if not lEngine.SupportsDomains then
      InlineDomains;
    TranslateViews;
    TranslateRoutines;
    TranslateTriggers;
    TranslateGrants;
    TranslateComments;
  finally
    FDD:=Nil;
  end;
  Result:=FIssues.CountOf(tikUntranslated)=0;
end;


procedure TDDDictionaryTranslator.CreateScript(aSource: TFPDataDictionary; aScript: TStrings;
  aOptions: TDDScriptOptions);

Var
  lDD : TFPDataDictionary;
  lBuilder : TDDScriptBuilder;

begin
  lDD:=TFPDataDictionary.Create;
  try
    Translate(aSource,lDD);
    lBuilder:=TDDScriptBuilder.Create(Nil);
    try
      lBuilder.Dictionary:=lDD;
      lBuilder.Engine:=Engine;
      lBuilder.Options:=aOptions;
      lBuilder.CreateScript(aScript);
    finally
      lBuilder.Free;
    end;
  finally
    lDD.Free;
  end;
end;


procedure TDDDictionaryTranslator.CreateStatements(aSource: TFPDataDictionary; aList: TStrings;
  aOptions: TDDScriptOptions);

Var
  lDD : TFPDataDictionary;
  lBuilder : TDDScriptBuilder;

begin
  lDD:=TFPDataDictionary.Create;
  try
    Translate(aSource,lDD);
    lBuilder:=TDDScriptBuilder.Create(Nil);
    try
      lBuilder.Dictionary:=lDD;
      lBuilder.Engine:=Engine;
      lBuilder.Options:=aOptions;
      lBuilder.CreateStatements(aList);
    finally
      lBuilder.Free;
    end;
  finally
    lDD.Free;
  end;
end;


{ ---------------------------------------------------------------------
  TDDTypeEquivalence
  ---------------------------------------------------------------------}

constructor TDDTypeEquivalence.Create(const aSourceDialect, aTargetDialect: String);

begin
  FSourceDialect:=aSourceDialect;
  FTargetDialect:=aTargetDialect;
end;


destructor TDDTypeEquivalence.Destroy;

begin
  FreeHelpers;
  inherited Destroy;
end;


procedure TDDTypeEquivalence.FreeHelpers;

begin
  FreeAndNil(FSourceRules);
  FreeAndNil(FTargetRules);
  FreeAndNil(FSourceExpr);
  FreeAndNil(FTargetExpr);
  FreeAndNil(FEngine);
end;


procedure TDDTypeEquivalence.CheckHelpers;

begin
  if Assigned(FEngine) then
    Exit;
  FSourceRules:=FindDDDialectRules(FSourceDialect).Create;
  FTargetRules:=FindDDDialectRules(FTargetDialect).Create;
  FSourceExpr:=TDDExpressionTranslator.Create(FSourceDialect,FSourceDialect);
  FTargetExpr:=TDDExpressionTranslator.Create(FTargetDialect,FTargetDialect);
  FEngine:=DDCreateEngine(FTargetDialect);
end;


procedure TDDTypeEquivalence.SetSourceDialect(const aValue: String);

begin
  if FSourceDialect=aValue then
    Exit;
  FreeHelpers;
  FSourceDialect:=aValue;
end;


procedure TDDTypeEquivalence.SetTargetDialect(const aValue: String);

begin
  if FTargetDialect=aValue then
    Exit;
  FreeHelpers;
  FTargetDialect:=aValue;
end;


function TDDTypeEquivalence.IsCross: Boolean;

begin
  Result:=not SameText(FSourceDialect,FTargetDialect);
end;


function TDDTypeEquivalence.IsDefaultSchema(const aSchema: String): Boolean;

begin
  CheckHelpers;
  Result:=((FSourceRules.DefaultSchema<>'') and SameText(aSchema,FSourceRules.DefaultSchema))
          or ((FTargetRules.DefaultSchema<>'') and SameText(aSchema,FTargetRules.DefaultSchema));
end;


// Plain character type of a national (wide) character type; other types unchanged.
function PlainCharacterType(aType : TFieldType) : TFieldType;

begin
  case aType of
    ftWideString : Result:=ftString;
    ftFixedWideChar : Result:=ftFixedChar;
    ftWideMemo : Result:=ftMemo;
  else
    Result:=aType;
  end;
end;


function TDDTypeEquivalence.FieldTypesEquivalent(aType1: TFieldType; aSize1, aPrecision1: Integer;
  aType2: TFieldType; aSize2, aPrecision2: Integer): Boolean;

Var
  S1,S2 : String;

begin
  if (aType1=aType2) and (aSize1=aSize2) and (aPrecision1=aPrecision2) then
    Exit(True);
  CheckHelpers;
  if not FTargetRules.WideCharacterTypes then
    begin
    aType1:=PlainCharacterType(aType1);
    aType2:=PlainCharacterType(aType2);
    if (aType1=aType2) and (aSize1=aSize2) and (aPrecision1=aPrecision2) then
      Exit(True);
    end;
  try
    S1:=EngineTypeString(FEngine,aType1,aSize1,aPrecision1);
    S2:=EngineTypeString(FEngine,aType2,aSize2,aPrecision2);
    Result:=(S1<>'') and SameText(S1,S2);
  except
    Result:=False;
  end;
end;


function TDDTypeEquivalence.NativeTypesEquivalent(const aSourceType, aTargetType: String): Boolean;

Var
  T1,T2 : TFieldType;
  S1,P1,S2,P2 : Integer;

begin
  if SameText(Trim(aSourceType),Trim(aTargetType)) then
    Exit(True);
  CheckHelpers;
  T1:=FSourceExpr.SourceFieldType(aSourceType,S1,P1);
  T2:=FTargetExpr.SourceFieldType(aTargetType,S2,P2);
  if (T1=ftUnknown) or (T2=ftUnknown) then
    Result:=IsCross
  else
    Result:=FieldTypesEquivalent(T1,S1,P1,T2,S2,P2);
end;


function TDDTypeEquivalence.ExpressionsEquivalent(const aSourceText, aTargetText: String): Boolean;

begin
  CheckHelpers;
  Result:=FSourceExpr.CanonicalExpression(aSourceText)=FTargetExpr.CanonicalExpression(aTargetText);
end;


// Portable type, size and precision of a field, domain, parameter or user type; False for other objects.
function GetTypeOf(aObject : TObject; out aType : TFieldType; out aSize, aPrecision : Integer) : Boolean;

begin
  Result:=True;
  if aObject is TDDFieldDef then
    With TDDFieldDef(aObject) do
      begin
      aType:=FieldType;
      aSize:=Size;
      aPrecision:=Precision;
      end
  else if aObject is TDDDomainDef then
    With TDDDomainDef(aObject) do
      begin
      aType:=FieldType;
      aSize:=Size;
      aPrecision:=Precision;
      end
  else if aObject is TDDProcedureParamDef then
    With TDDProcedureParamDef(aObject) do
      begin
      aType:=FieldType;
      aSize:=Size;
      aPrecision:=Precision;
      end
  else if aObject is TDDUserTypeDef then
    With TDDUserTypeDef(aObject) do
      begin
      aType:=FieldType;
      aSize:=Size;
      aPrecision:=Precision;
      end
  else
    Result:=False;
end;


// Name without its schema prefix.
function BareName(const aName : String) : String;

begin
  Result:=Copy(aName,LastDelimiter('.',aName)+1,Length(aName));
end;


function TDDTypeEquivalence.ValuesEquivalent(aSource, aTarget: TObject; const aPropName, aSourceValue,
  aTargetValue: String): Boolean;

Var
  T1,T2 : TFieldType;
  S1,P1,S2,P2 : Integer;
  lComputed : Boolean;

begin
  if aSourceValue=aTargetValue then
    Exit(True);
  CheckHelpers;
  case aPropName of
    'SourceDialect','SourceVersion' :
      Result:=IsCross;
    'DBTypeName','ReturnType' :
      Result:=NativeTypesEquivalent(aSourceValue,aTargetValue);
    'FieldType','Size','Precision' :
      begin
      Result:=False;
      if GetTypeOf(aSource,T1,S1,P1) and GetTypeOf(aTarget,T2,S2,P2) then
        begin
        lComputed:=(aSource is TDDFieldDef) and (aTarget is TDDFieldDef)
                   and (TDDFieldDef(aSource).ComputedExpression<>'') and (TDDFieldDef(aTarget).ComputedExpression<>'');
        Result:=(lComputed and not (FSourceRules.ComputedFieldTypes and FTargetRules.ComputedFieldTypes))
                or FieldTypesEquivalent(T1,S1,P1,T2,S2,P2);
        end;
      end;
    'IdentityKind' :
      Result:=((aSourceValue='ikByDefault') or (aSourceValue='ikSequenceTrigger'))
              and ((aTargetValue='ikByDefault') or (aTargetValue='ikSequenceTrigger'));
    'IdentityStart','IdentityIncrement' :
      Result:=((aSourceValue='0') or (aSourceValue='1')) and ((aTargetValue='0') or (aTargetValue='1'));
    'SequenceName' :
      Result:=IsCross and ((aSourceValue='') or (aTargetValue=''));
    'ComputedStored' :
      Result:=IsCross and ((FSourceRules.ComputedStorage<>cpBoth) or (FTargetRules.ComputedStorage<>cpBoth));
    'Collation','CharacterSet' :
      Result:=IsCross and ((aSourceValue='') or (aTargetValue=''));
    'SchemaName' :
      Result:=((aSourceValue='') and (IsDefaultSchema(aTargetValue) or not FEngine.SupportsSchemas))
              or ((aTargetValue='') and (IsDefaultSchema(aSourceValue) or not FEngine.SupportsSchemas));
    'OwnedByTable','ReferencesTable','TableName' :
      Result:=SameText(BareName(aSourceValue),BareName(aTargetValue));
    'MatchType' :
      Result:=((aSourceValue='') or SameText(aSourceValue,'SIMPLE'))
              and ((aTargetValue='') or SameText(aTargetValue,'SIMPLE'));
    'MinValue' :
      Result:=(aSource is TDDSequenceDef) and (TDDSequenceDef(aSource).Increment>=0)
              and ((aSourceValue='0') or (aSourceValue='1')) and ((aTargetValue='0') or (aTargetValue='1'));
    'DBDefault' :
      Result:=ExpressionsEquivalent(aSourceValue,aTargetValue)
              or ((aSource is TDDFieldDef) and (aTarget is TDDFieldDef)
                  and (TDDFieldDef(aSource).IdentityKind<>ikNone) and (TDDFieldDef(aTarget).IdentityKind<>ikNone)
                  and (((aSourceValue='') and (Pos('nextval (',FTargetExpr.CanonicalExpression(aTargetValue))>0))
                       or ((aTargetValue='') and (Pos('nextval (',FSourceExpr.CanonicalExpression(aSourceValue))>0))));
    'DefaultExpression','Constraint','CheckConstraint','Expression','ComputedExpression',
    'WhereClause','WhenClause','Source' :
      Result:=ExpressionsEquivalent(aSourceValue,aTargetValue);
  else
    Result:=False;
  end;
end;


procedure TDDTypeEquivalence.CompareValue(Sender: TObject; aSource, aTarget: TObject; const aPropName,
  aSourceValue, aTargetValue: String; var aEqual: Boolean);

begin
  if not aEqual then
    aEqual:=ValuesEquivalent(aSource,aTarget,aPropName,aSourceValue,aTargetValue);
end;


{ TDDCrossDiffer }

destructor TDDCrossDiffer.Destroy;

begin
  FreeAndNil(FEquivalence);
  inherited Destroy;
end;


// Dialect of a dictionary, the portable dialect when it has none.
function DictionaryDialect(aDD : TFPDataDictionary) : String;

begin
  Result:='';
  if Assigned(aDD) then
    Result:=aDD.SourceDialect;
  if Result='' then
    Result:=DDPortableDialect;
end;


procedure TDDCrossDiffer.BeginCompare;

begin
  inherited BeginCompare;
  FreeAndNil(FEquivalence);
  FEquivalence:=TDDTypeEquivalence.Create(DictionaryDialect(SourceDD),DictionaryDialect(TargetDD));
end;


function TDDCrossDiffer.ValuesEqual(aSource, aTarget: TObject; const aPropName, aSourceValue,
  aTargetValue: String): Boolean;

begin
  Result:=inherited ValuesEqual(aSource,aTarget,aPropName,aSourceValue,aTargetValue);
  if (not Result) and Assigned(FEquivalence) then
    Result:=FEquivalence.ValuesEquivalent(aSource,aTarget,aPropName,aSourceValue,aTargetValue);
end;


initialization
  RegisterDDDialectRules(TDDDialectRules);
  RegisterDDDialectRules(TDDFirebirdRules);
  RegisterDDDialectRules(TDDPostgreSQLRules);
  RegisterDDDialectRules(TDDSQLiteRules);
  RegisterDDDialectRules(TDDMySQLRules);
  RegisterDDDialectRules(TDDMSSQLRules);
  RegisterDDDialectRules(TDDOracleRules);

finalization
  FreeAndNil(DDDialectRules);
end.
