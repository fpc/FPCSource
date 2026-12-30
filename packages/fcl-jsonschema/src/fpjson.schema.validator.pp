{
    This file is part of the Free Component Library

    JSON Schema validator - validate JSON data
    Copyright (c) 2024 by Michael Van Canneyt michael@freepascal.org

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}

unit FpJson.Schema.Validator;

{$mode ObjFPC}
{$H+}
{$modeswitch typehelpers}

interface

uses
  {$IFDEF FPC_DOTTEDUNITS}
  System.Classes, System.SysUtils, System.Contnrs, FpJson.Data, FpJson.Schema.Types, FpJson.Schema.Schema;
  {$ELSE}
  Classes, SysUtils, contnrs, fpjson, FpJson.Schema.Types, FpJson.Schema.Schema;
  {$ENDIF}

Type
  TValidationMessageType = (vmtInfo,vmtWarning,vmtError);
  TValidationMessageTypes = set of TValidationMessageType;

{ TValidationMessageTypeHelper }

  TValidationMessageTypeHelper = type helper for TValidationMessageType
  private
    Function ToString: String;
  public
    Property AsString : String Read ToString;
  end;

  { TValidationMessage }

  TValidationMessage = Class(TObject)
  private
    FKeyword: TJSONSchemaKeyword;
    FMessage: String;
    FPath: TJSONStringType;
    FSchema: TJSONSchema;
    FType: TValidationMessageType;
  Public
    Constructor Create(aSchema :TJSONSchema; aKeyword : TJSONSchemaKeyword; aType : TValidationMessageType; const aMessage : string; const aPath : TJSONStringType);
    procedure AsJSON(aJSON : TJSONObject); virtual;
    function AsJSON : TJSONObject;
    Property Schema : TJSONSchema Read FSchema Write FSchema;
    Property Keyword : TJSONSchemaKeyword Read FKeyword Write FKeyword;
    Property MessageType : TValidationMessageType Read FType Write FType;
    Property Message : String Read FMessage Write FMessage;
    Property Path : TJSONStringType Read FPath Write FPath;
  end;

  { TValidationMessageList }

  TValidationMessageList = Class sealed (TFPObjectList)
  private
    function GetMessage(aIndex : Integer): TValidationMessage;
  Public
    procedure AddMessages(aList:TValidationMessageList);
    Procedure Add(aMessage : TValidationMessage); reintroduce;
    procedure AsJSON(aJSON : TJSONArray); virtual;
    function AsJSON : TJSONArray;
    function AddMessage(aSchema : TJSONSchema; aKeyword : TJSONSchemaKeyword; aType: TValidationMessageType; const aMessage : String; const aPath : TJSONStringType) : TValidationMessage;
    Function ErrorCount(StartAt : Integer = 0) : Integer;
    Property Messages[aIndex : Integer] : TValidationMessage Read GetMessage; default;
  end;

  // The drafts that differ in how a schema is to be applied.
  TValidationDialect = (vdDraft7, vdDraft201909, vdLatest);

  { TJSONSchemaValidator }
  TResolveSchemaEvent = Procedure (Sender : TObject; const aRef : String; Var aSchema : TJSONSchema) of object;
  TJSONSchemaValidator = class(TComponent)
  private
    FEpsilon: Double;
    FMessages: TValidationMessageList;
    FMessageTypes: TValidationMessageTypes;
    FOnResolveSchemaURI: TResolveSchemaEvent;
    FPath : Array of String;
    FPathCount : Integer;
    FLastArr : TJSONArray;
    FLastContains : TJSONSchema;
    FLastContainsCount : Integer;
    // Pairs of referenced schema and instance being validated, to stop reference loops.
    FActiveRefs : TFPList;
    // The schemas being applied right now, outermost first.
    FScope : TFPList;
    // What $ref can point to: "uri" and "uri#anchor" of all documents seen so far.
    FResources : TStringList;
    // The "uri#name" of every $dynamicAnchor.
    FDynamicAnchors : TStringList;
    // The indexed documents, with the URI they were retrieved from.
    FDocuments : TStringList;
    FUnresolved : TStringList;
    // Names or indexes of the members of FEvaluatedData that the current schema has looked at.
    FEvaluated : TStringList;
    FEvaluatedData : TJSONData;
    FDefaultSchema : String;
    FIgnoreUnresolvedRefs : Boolean;
    FDialect : TValidationDialect;
    // The meta-schema of the document leaves out the validation vocabulary.
    FNoAssertions : Boolean;
    function DialectOf(aSchema : TJSONSchema) : TValidationDialect;
    function LacksValidationVocabulary(aSchema : TJSONSchema) : Boolean;
    function RecursiveTarget(aSchema : TJSONSchema) : TJSONSchema;
    function ResourceID(aSchema : TJSONSchema) : String;
    function BaseURI(aSchema : TJSONSchema) : String;
    procedure IndexSchema(aSchema : TJSONSchema; aBase : String);
    procedure IndexDocument(aSchema : TJSONSchema; const aURI : String);
    function FindResource(const aKey : String) : TJSONSchema;
    function FetchSchema(const aURI, aRetrievedFrom : String) : TJSONSchema;
    function LookupRef(const aURI : String) : TJSONSchema;
    function DynamicTarget(const aName : String; aTarget : TJSONSchema) : TJSONSchema;
    function IsEvaluated(const aKey : String) : Boolean;
    function BranchScore : Integer;
    procedure ValidateMember(const aKey : String; aJSON : TJSONData; aSchema : TJSONSchema);
    procedure ValidateRef(aJSON : TJSONData; aTarget : TJSONSchema);
    procedure CleanUpValidation;
    function GetCurrentPath: String;
  protected
    procedure PushPath(aPath : String);
    procedure PopPath;
    function CreateMessageList : TValidationMessageList;
    function SaveMessages : TValidationMessageList;
    procedure RestoreMessages(aList : TValidationMessageList);
    function AddMessage(aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword; aType: TValidationMessageType; const aMessage: String;
      const aPath: TJSONStringType): TValidationMessage;
    function AddMessage(aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword; aType: TValidationMessageType; const aMessage: String
      ): TValidationMessage;
    procedure Info(aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword; aValue: string);
    function EqualData(aData1, aData2: TJSONData): Boolean; virtual;
    // Other checks. To be overridden
    function CheckOtherKeyword(aJSON: TJSONData; aSchema: TJSONSchema; aKeyword: TJSONStringType) : Boolean; virtual;
    function CheckOtherKeyword(aJSON: TJSONData; aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword) : Boolean; virtual;
    // String value checks
    function CheckFormat(aSchema: TJSONSchema; aValue: TJSONStringType; aFormat: TStringFormatValidator) : Boolean; virtual;
    function CheckString(aJSON: TJSONData; aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword) : Boolean; virtual;
    // Numerical value checks
    function CheckNumerical(aJSON: TJSONData; aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword): Boolean; virtual;
    // Array value checks
    function CheckArray(aJSON: TJSONData; aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword): Boolean; virtual;
    function CheckArrayItems(Arr: TJSONArray; aStart: Integer; aSchema: TJSONSchema): Integer; virtual;
    function CheckArrayPrefixItems(Arr: TJSONArray; aItems: TJSONSchemaList): Integer; virtual;
    function CheckArrayUniqueItems(Arr: TJSONArray): Integer; virtual;
    function GetArrayContainsCount(Arr: TJSONArray; aContains: TJSONSchema): Integer; virtual;
    // Object checks
    function CheckObject(aJSON: TJSONData; aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword): Boolean; virtual;
    function CheckObjectPatternProperties(Obj: TJSONObject; aProperties: TJSONSchemaList): Boolean; virtual;
    function CheckObjectProperties(Obj: TJSONObject; aProperties: TJSONSchemaList): Boolean; virtual;
    function CheckObjectproperty(Obj: TJSONObject; aIndex: Integer; aSchema: TJSONSchema): Boolean; virtual;
    function CheckObjectAdditionalProperties(Obj: TJSONObject; aSchema: TJSONSchema): Boolean;
    function CheckObjectPropertyNames(Obj: TJSONObject; aSchema: TJSONSchema): Boolean;
    procedure CollectObjectProperties(Obj: TJSONObject; aProperties: TJSONSchemaList; aList: TStrings);
    procedure CollectPatternProperties(Obj: TJSONObject; aProperties: TJSONSchemaList; aList: TStrings);
    function GetMissingObjectProperties(Obj: TJSONObject; aList: TStrings): String; virtual;
    function CheckObjectDependentRequired(Obj: TJSONObject; aSchema: TJSONSchema): Boolean;
    function CheckObjectDependentSchemas(Obj: TJSONObject; aList: TJSONSchemaList): Boolean;
    // General checks
    function CheckConst(aJSON: TJSONData; aSchema: TJSONSchema): Boolean;
    function CheckEnum(aJSON: TJSONData; aSchema: TJSONSchema; aList : TJSONArray): Boolean;
    function CheckType(aJSON: TJSONData; aSchema: TJSONSchema) : Boolean; virtual;
    function CheckInList(aJSON: TJSONData; aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword): Boolean;
    function CheckNot(aJSON: TJSONData; aNotSchema: TJSONSchema): Boolean;
    function CheckIf(aJSON: TJSONData; aSchema: TJSONSchema): Boolean;
    // Entry point for keywords
    function CheckKeyword(aJSON: TJSONData; aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword) : Boolean; virtual;
     //
    function ResolveSchema(aSchema: TJSONSchema): TJSONSchema; virtual;

    procedure MarkEvaluated(const aKey : String);
    // unevaluatedItems and unevaluatedProperties. Must run after all other keywords.
    procedure CheckUnevaluated(aJSON : TJSONData; aSchema : TJSONSchema); virtual;

    procedure DoValidateJSON(aJSON : TJSONData; aSchema : TJSONSchema); virtual;
    property CurrentPath : String Read GetCurrentPath;
  Public
    constructor Create(aOwner : TComponent); override;
    Destructor Destroy; override;
    Procedure Reset;
    Function ValidateJSON(aJSON : TJSONData; aSchema : TJSONSchema) : Boolean;
    property Messages : TValidationMessageList Read FMessages;
    Property MessageTypes : TValidationMessageTypes Read FMessageTypes Write FMessageTypes;
    Property Epsilon : Double Read FEpsilon Write FEpsilon;
    // Accept any value where a $ref cannot be resolved, as earlier versions did.
    // The reference is then reported as a warning instead of an error.
    Property IgnoreUnresolvedRefs : Boolean Read FIgnoreUnresolvedRefs Write FIgnoreUnresolvedRefs;
    // The $schema to assume for a document that does not declare one.
    Property DefaultSchema : String Read FDefaultSchema Write FDefaultSchema;
    Property OnResolveSchemaURI : TResolveSchemaEvent Read FOnResolveSchemaURI Write FOnResolveSchemaURI;
  end;

implementation

uses
  {$IFDEF FPC_DOTTEDUNITS}
  FpJson.Schema.Consts, System.Character, System.URegexpr
  {$ELSE}
  FpJson.Schema.Consts, Character, uregexpr
  {$ENDIF}
  ;


{ URI helpers }

function HasScheme(const aURI : String) : Boolean;

var
  I : Integer;

begin
  I:=1;
  While (I<=Length(aURI)) and not (aURI[I] in [':','/','?','#']) do
    Inc(I);
  Result:=(I>1) and (I<=Length(aURI)) and (aURI[I]=':');
end;

// Splits "document#fragment".
procedure SplitURI(const aURI : String; out aDocument, aFragment : String);

var
  P : Integer;

begin
  P:=Pos('#',aURI);
  if P=0 then
    P:=Length(aURI)+1;
  aDocument:=Copy(aURI,1,P-1);
  aFragment:=Copy(aURI,P+1);
end;

// Reference resolution as in RFC 3986, for the forms that occur in schemas.
function ResolveURI(const aBase, aRef : String) : String;

var
  Base,Fragment : String;
  Root,P,Last : Integer;

begin
  if HasScheme(aRef) then
    Exit(aRef);
  SplitURI(aBase,Base,Fragment);
  if aRef='' then
    Exit(Base);
  if (Base='') or (aRef[1]='#') then
    Exit(Base+aRef);
  if Copy(aRef,1,2)='//' then
    Exit(Copy(Base,1,Pos(':',Base))+aRef);
  // Root is the length of "scheme://authority".
  Root:=Pos('://',Base);
  if Root>0 then
    begin
    P:=Pos('/',Copy(Base,Root+3,Length(Base)));
    if P=0 then
      begin
      Root:=Length(Base);
      Base:=Base+'/';
      end
    else
      Root:=Root+1+P;
    end;
  if aRef[1]='/' then
    Exit(Copy(Base,1,Root)+aRef);
  Last:=Length(Base);
  While (Last>Root) and (Base[Last]<>'/') do
    Dec(Last);
  Base:=Copy(Base,1,Last);
  Result:=aRef;
  // Leading ./ and ../ segments
  While (Pos('./',Result)=1) or (Pos('../',Result)=1) do
    begin
    if Pos('../',Result)=1 then
      begin
      Last:=Length(Base)-1;
      While (Last>Root) and (Base[Last]<>'/') do
        Dec(Last);
      if Last>Root then
        Base:=Copy(Base,1,Last);
      end;
    Delete(Result,1,Pos('/',Result));
    end;
  Result:=Base+Result;
end;

// The number of code points in a UTF-8 string.
function CharacterCount(const aValue : String) : SizeInt;

var
  I : Integer;

begin
  Result:=0;
  For I:=1 to Length(aValue) do
    if (Ord(aValue[I]) and $C0)<>$80 then
      Inc(Result);
end;

// Whether aValue is a whole multiple of aFactor, allowing for rounding in the division.
function IsMultipleOf(aValue, aFactor, aEpsilon : Double) : Boolean;

var
  Quotient,Distance : Double;

begin
  try
    Quotient:=aValue/aFactor;
    Distance:=Abs(Frac(Quotient));
    if Distance>0.5 then
      Distance:=1-Distance;
    // About two units in the last place of the quotient.
    Result:=Distance<=aEpsilon+Abs(Quotient)*4e-16;
  except
    on EMathError do
      Result:=False;
  end;
end;

function PercentDecode(const aValue : String) : String;

var
  I,Code : Integer;

begin
  Result:='';
  I:=1;
  While I<=Length(aValue) do
    begin
    if (aValue[I]='%') and (I+2<=Length(aValue)) and TryStrToInt('$'+Copy(aValue,I+1,2),Code) then
      begin
      Result:=Result+AnsiChar(Code);
      Inc(I,3);
      end
    else
      begin
      Result:=Result+aValue[I];
      Inc(I);
      end;
    end;
end;

const
  // The keywords of the validation vocabulary.
  AssertionKeywords = [jskType,jskConst,jskEnum,jskMultipleOf,jskMaximum,jskExclusiveMaximum,
    jskMinimum,jskExclusiveMinimum,jskMaxLength,jskMinLength,jskPattern,jskMaxItems,jskMinItems,
    jskUniqueItems,jskMaxContains,jskMinContains,jskMaxProperties,jskMinProperties,jskRequired,
    jskDependentRequired];

{ Regular expressions }

// The characters of a Unicode general category such as "L" or "Nd", or of
// all others, as the contents of a character class. Empty if unknown.
function CategoryRanges(const aName : String; aNegated : Boolean) : UnicodeString;

const
  Short : array[TUnicodeCategory] of String = (
    'Lu','Ll','Lt','Lm','Lo','Mn','Mc','Me','Nd','Nl','No','Pc','Pd','Ps','Pe','Pi','Pf','Po',
    'Sm','Sc','Sk','So','Zs','Zl','Zp','Cc','Cf','Cs','Co','Cn');
  // Long names that stand for a short one.
  Long : array[0..17,0..1] of String = (
    ('Letter','L'),('Mark','M'),('Number','N'),('Punctuation','P'),('punct','P'),('Symbol','S'),
    ('Separator','Z'),('Other','C'),('Uppercase_Letter','Lu'),('Lowercase_Letter','Ll'),
    ('Titlecase_Letter','Lt'),('Modifier_Letter','Lm'),('Other_Letter','Lo'),('Decimal_Number','Nd'),
    ('digit','Nd'),('Letter_Number','Nl'),('Other_Number','No'),('Space_Separator','Zs'));

var
  Name : String;
  Wanted : set of TUnicodeCategory;
  Category : TUnicodeCategory;
  I,Code,First : Integer;
  Match : Boolean;

begin
  Result:='';
  Name:=aName;
  For I:=Low(Long) to High(Long) do
    if aName=Long[I,0] then
      Name:=Long[I,1];
  Wanted:=[];
  For Category:=Low(TUnicodeCategory) to High(TUnicodeCategory) do
    // "L" stands for every category that starts with L.
    if (Name<>'') and (Copy(Short[Category],1,Length(Name))=Name) then
      Include(Wanted,Category);
  if Wanted=[] then
    exit;
  // The basic multilingual plane: a character of the expression is one UTF-16 code unit.
  First:=-1;
  For Code:=0 to $10000 do
    begin
    Match:=(Code<$10000) and ((TCharacter.GetUnicodeCategory(UnicodeChar(Code)) in Wanted)<>aNegated);
    if Match and (First<0) then
      First:=Code
    else if (not Match) and (First>=0) then
      begin
      Result:=Result+UnicodeString('\x{'+IntToHex(First,4)+'}');
      if Code-1>First then
        Result:=Result+UnicodeString('-\x{'+IntToHex(Code-1,4)+'}');
      First:=-1;
      end;
    end;
end;

// Replaces \p{..} and \P{..}, which the regular expression unit does not know.
// Anything it cannot replace is left as it is, for that unit to complain about.
function ExpandCategories(const aPattern : UnicodeString) : UnicodeString;

var
  I,Close : Integer;
  InClass,Negated : Boolean;
  Ranges : UnicodeString;

begin
  Result:='';
  InClass:=False;
  I:=1;
  While I<=Length(aPattern) do
    begin
    if (aPattern[I]='\') and (I<Length(aPattern)) then
      begin
      Negated:=aPattern[I+1]='P';
      if (Negated or (aPattern[I+1]='p')) and (I+2<=Length(aPattern)) and (aPattern[I+2]='{') then
        begin
        Close:=I+3;
        While (Close<=Length(aPattern)) and (aPattern[Close]<>'}') do
          Inc(Close);
        Ranges:='';
        if Close<=Length(aPattern) then
          Ranges:=CategoryRanges(String(Copy(aPattern,I+3,Close-I-3)),Negated);
        if Ranges<>'' then
          begin
          if InClass then
            Result:=Result+Ranges
          else
            Result:=Result+'['+Ranges+']';
          I:=Close+1;
          Continue;
          end;
        end;
      // Any other escape, as it is.
      Result:=Result+Copy(aPattern,I,2);
      Inc(I,2);
      Continue;
      end;
    if aPattern[I]='[' then
      InClass:=True
    else if aPattern[I]=']' then
      InClass:=False;
    Result:=Result+aPattern[I];
    Inc(I);
    end;
end;

function CreatePattern(const aPattern : String) : TRegExpr;

begin
  Result:=TRegExpr.Create;
  try
    Result.Expression:=ExpandCategories(UTF8Decode(aPattern));
  except
    Result.Free;
    Raise;
  end;
end;

{ TValidationMessageTypeHelper }

function TValidationMessageTypeHelper.ToString: String;

Const
  Names : Array[TValidationMessageType] of string = ('Info','Warning','Error');

begin
  Result:=Names[Self];
end;

{ TValidationMessage }

constructor TValidationMessage.Create(aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword; aType: TValidationMessageType;
  const aMessage: string; const aPath: TJSONStringType);
begin
  FType:=aType;
  FSchema:=aSchema;
  FMessage:=aMessage;
  FPath:=aPath;
  FKeyword:=aKeyword;
end;

procedure TValidationMessage.AsJSON(aJSON: TJSONObject);
begin
  aJSON.Add('schema',Schema.Path);
  if Schema.HasKeywordData(jskID) then
    aJSON.Add('schemaID',Schema.ID);
  aJSON.Add('keyword',Keyword.AsString);
  aJSON.Add('type',MessageType.AsString);
  aJSON.Add('path',Path);
  aJSON.Add('message',Message);
end;

function TValidationMessage.AsJSON: TJSONObject;
begin
  Result:=TJSONObject.Create;
  try
    asJSON(Result);
  except
    Result.Free;
    Raise;
  end;
end;

{ TValidationMessageList }

function TValidationMessageList.GetMessage(aIndex : Integer): TValidationMessage;
begin
  Result:=Items[aIndex] as TValidationMessage;
end;

procedure TValidationMessageList.AddMessages(aList: TValidationMessageList);

var
  Msg : TValidationMessage;

begin
  // Extract shrinks the list: always take the first one.
  While aList.Count>0 do
    begin
    Msg:=aList.Extract(aList[0]) as TValidationMessage;
    Add(Msg);
    end;
end;

procedure TValidationMessageList.Add(aMessage: TValidationMessage);
begin
  Inherited add(aMessage);
end;

procedure TValidationMessageList.AsJSON(aJSON: TJSONArray);

var
  I : integer;

begin
  For I:=0 to Count-1 do
    aJSON.Add(Messages[i].AsJSON);
end;

function TValidationMessageList.AsJSON: TJSONArray;
begin
  Result:=TJSONArray.Create;
  try
    AsJSON(Result);
  except
    Result.Free;
    Raise;
  end;
end;

function TValidationMessageList.AddMessage(aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword; aType: TValidationMessageType;
  const aMessage: String; const aPath: TJSONStringType): TValidationMessage;
begin
  Result:=TValidationMessage.Create(aSchema,aKeyword,aType,aMessage,aPath);
  Add(Result);
end;

function TValidationMessageList.ErrorCount(StartAt: Integer): Integer;

var
  i : Integer;

begin
  Result:=0;
  For I:=StartAt to Count-1 do
    if GetMessage(I).MessageType=vmtError then
      inc(Result);
end;

{ TJSONSchemaValidator }

function TJSONSchemaValidator.GetCurrentPath: String;

var
  i : Integer;

begin
  Result:='';
  if FPathCount=0 then Exit;
  Result:=FPath[0];
  For I:=1 to FPathCount-1 do
    Result:=Result+'.'+FPath[i];
end;

procedure TJSONSchemaValidator.PushPath(aPath: String);
begin
  if FPathCount=Length(FPath) then
    SetLength(FPath,FPathCount+10);
  FPath[FPathCount]:=aPath;
  inc(FPathCount);
end;

procedure TJSONSchemaValidator.PopPath;
begin
  if FPathCount>0 then
    Dec(FPathCount);
end;

function TJSONSchemaValidator.CreateMessageList: TValidationMessageList;
begin
  Result:=TValidationMessageList.Create(True);
end;

function TJSONSchemaValidator.SaveMessages: TValidationMessageList;
begin
  Result:=FMessages;
  FMessages:=CreateMessageList;
end;

procedure TJSONSchemaValidator.RestoreMessages(aList: TValidationMessageList);
begin
  FreeAndNil(FMessages);
  FMessages:=aList;
end;

function TJSONSchemaValidator.ResourceID(aSchema: TJSONSchema): String;

var
  Fragment : String;

begin
  Result:='';
  if not aSchema.HasKeywordData(jskID) then
    exit;
  // Before draft 2019-09, $ref hides its siblings, $id included.
  if (FDialect=vdDraft7) and aSchema.HasKeywordData(jskRef) then
    exit;
  SplitURI(aSchema.Id,Result,Fragment);
end;

function TJSONSchemaValidator.BaseURI(aSchema: TJSONSchema): String;

var
  I : Integer;
  ID : String;

begin
  if Assigned(aSchema.Parent) then
    Result:=BaseURI(aSchema.Parent)
  else
    begin
    I:=FDocuments.Count-1;
    While (I>=0) and (FDocuments.Objects[I]<>aSchema) do
      Dec(I);
    if I>=0 then
      Result:=FDocuments[I]
    else
      Result:='';
    end;
  ID:=ResourceID(aSchema);
  if ID<>'' then
    Result:=ResolveURI(Result,ID);
end;

procedure TJSONSchemaValidator.IndexSchema(aSchema: TJSONSchema; aBase: String);

  procedure Register(const aKey : String);

  begin
    // The first one wins.
    if FResources.IndexOf(aKey)<0 then
      FResources.AddObject(aKey,aSchema);
  end;

var
  I : Integer;
  ID,Document,Fragment : String;

begin
  ID:=ResourceID(aSchema);
  if ID<>'' then
    aBase:=ResolveURI(aBase,ID);
  if (ID<>'') or (aSchema.Parent=Nil) then
    Register(aBase);
  // Draft-07 writes an anchor as "$id": "#name".
  if aSchema.HasKeywordData(jskID) then
    begin
    SplitURI(aSchema.Id,Document,Fragment);
    if Fragment<>'' then
      Register(aBase+'#'+Fragment);
    end;
  if aSchema.Anchor<>'' then
    Register(aBase+'#'+aSchema.Anchor);
  if aSchema.DynamicAnchor<>'' then
    begin
    Register(aBase+'#'+aSchema.DynamicAnchor);
    FDynamicAnchors.Add(aBase+'#'+aSchema.DynamicAnchor);
    end;
  For I:=0 to aSchema.ChildSchemaCount-1 do
    IndexSchema(aSchema.ChildSchemas[I],aBase);
end;

procedure TJSONSchemaValidator.IndexDocument(aSchema: TJSONSchema; const aURI: String);

var
  I : Integer;

begin
  For I:=0 to FDocuments.Count-1 do
    if FDocuments.Objects[I]=aSchema then
      exit;
  FDocuments.AddObject(aURI,aSchema);
  // A document can be referred to by the URI it came from, whatever its $id says.
  if FResources.IndexOf(aURI)<0 then
    FResources.AddObject(aURI,aSchema);
  IndexSchema(aSchema,aURI);
end;

function TJSONSchemaValidator.FindResource(const aKey: String): TJSONSchema;

var
  I : Integer;

begin
  I:=FResources.IndexOf(aKey);
  if I<0 then
    Result:=Nil
  else
    Result:=TJSONSchema(FResources.Objects[I]);
end;

function TJSONSchemaValidator.FetchSchema(const aURI, aRetrievedFrom: String): TJSONSchema;

begin
  Result:=Nil;
  if Assigned(OnResolveSchemaURI) then
    OnResolveSchemaURI(Self,aURI,Result);
  if Assigned(Result) then
    IndexDocument(Result.RootSchema,aRetrievedFrom);
end;

function TJSONSchemaValidator.LookupRef(const aURI: String): TJSONSchema;

var
  Document,Fragment : String;
  Resource : TJSONSchema;

begin
  SplitURI(aURI,Document,Fragment);
  Fragment:=PercentDecode(Fragment);
  Resource:=FindResource(Document);
  if Resource=Nil then
    begin
    // The handler may answer for the whole reference, or only for the document.
    Result:=FetchSchema(aURI,Document);
    if Assigned(Result) or (Document=aURI) then
      exit;
    Resource:=FetchSchema(Document,Document);
    if Resource=Nil then
      exit;
    end;
  if Fragment='' then
    Result:=Resource
  else if Fragment[1]='/' then
    Result:=Resource.Find(Copy(Fragment,2,Length(Fragment)))
  else
    Result:=FindResource(Document+'#'+Fragment);
  if (Result=Nil) and Assigned(OnResolveSchemaURI) then
    OnResolveSchemaURI(Self,aURI,Result);
end;

// The outermost schema in scope with a $dynamicAnchor of this name takes over.
function TJSONSchemaValidator.DynamicTarget(const aName: String; aTarget: TJSONSchema): TJSONSchema;

var
  I : Integer;
  Key : String;

begin
  For I:=0 to FScope.Count-1 do
    begin
    Key:=BaseURI(TJSONSchema(FScope[I]))+'#'+aName;
    if FDynamicAnchors.IndexOf(Key)>=0 then
      Exit(FindResource(Key));
    end;
  Result:=aTarget;
end;

function TJSONSchemaValidator.ResolveSchema(aSchema: TJSONSchema): TJSONSchema;

var
  aRef,Document,Fragment : String;
  IsDynamic : Boolean;

begin
  IsDynamic:=False;
  aRef:='';
  if aSchema.HasKeywordData(jskRef) then
    aRef:=aSchema.Ref;
  if (aRef='') and aSchema.HasKeywordData(jskDynamicRef) then
    begin
    aRef:=aSchema.DynamicRef;
    IsDynamic:=True;
    end;
  if aRef='' then
    Exit(aSchema);
  IndexDocument(aSchema.RootSchema,'');
  Result:=LookupRef(ResolveURI(BaseURI(aSchema),aRef));
  // $dynamicRef only looks further when it first lands on a matching $dynamicAnchor.
  if IsDynamic and Assigned(Result) then
    begin
    SplitURI(aRef,Document,Fragment);
    if (Fragment<>'') and (Result.DynamicAnchor=Fragment) then
      Result:=DynamicTarget(Fragment,Result);
    end;
end;

function TJSONSchemaValidator.CheckOtherKeyword(aJSON: TJSONData; aSchema: TJSONSchema; aKeyword: TJSONStringType): Boolean;

begin
  // Do nothing

end;

function TJSONSchemaValidator.CheckOtherKeyword(aJSON: TJSONData; aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword): Boolean;

begin
  CheckOtherKeyword(aJSON,aSchema,aKeyword.AsString);
end;

function TJSONSchemaValidator.CheckType(aJSON: TJSONData; aSchema: TJSONSchema): Boolean;

Const
  JSONTypes : Array[TSchemaSimpleType] of TJSONType = (
    jtUnknown, jtNull,jtBoolean,jtNumber,jtNumber,jtString,jtArray,jtObject,jtUnknown
  );

var
  St : TSchemaSimpleType;
  Found : Boolean;

begin
  if aSchema.Validations.Types=[] then
    exit;
  Found:=False;
  for St in aSchema.Validations.Types do
    case St of
      sstNone : ;
      sstAny : Found:=True;
      // 1.0 is an integer too.
      sstInteger : Found:=Found or ((aJSON.JSONType=jtNumber) and
        ((TJSONNumber(aJSON).NumberType<>ntFloat) or (Frac(aJSON.AsFloat)=0)));
    else
      Found:=Found or (aJSON.JSONType=JSONTypes[St]);
    end;
  if not Found then
    AddMessage(aSchema,jskType,vmtError,Format(SErrTypeMismatch,[JSONTypeName(aJSON.JSONType),aSchema.Validations.Types.AsString]));
  Result:=Found;
end;

procedure TJSONSchemaValidator.Info(aSchema : TJSONSchema; aKeyword : TJSONSchemaKeyword; aValue : string);

begin
  if vmtInfo in MessageTypes then
    AddMessage(aSchema,aKeyword,vmtInfo,Format(SSchemaInfo,[aKeyword.AsString,aValue]),CurrentPath);
end;

function TJSONSchemaValidator.CheckFormat(aSchema: TJSONSchema; aValue: TJSONStringType; aFormat: TStringFormatValidator): Boolean;

var
  OK : Boolean;

begin
  OK:=True;
  Result:=OK;
end;

function TJSONSchemaValidator.CheckString(aJSON: TJSONData; aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword): Boolean;

var
  sCheck,sCond : TJSONStringType;
  OK : Boolean;
  Rex : TRegExpr;

begin
  if aJSON.JSONType<>jtString then
    begin
    AddMessage(aSchema, aKeyword, vmtWarning, Format(SNotStringData, [aJSON.AsJSON, aKeyword.AsString]), CurrentPath);
    exit(False);
    end;
  sCheck:=aJSON.AsString;
  case aKeyword of
    jskMinLength :
      begin
      Ok:=CharacterCount(sCheck)>=aSchema.Validations.MinLength;
      sCond:=IntToStr(aSchema.Validations.MinLength);
      end;
    jskMaxLength :
      begin
      Ok:=CharacterCount(sCheck)<=aSchema.Validations.MaxLength;
      sCond:=IntToStr(aSchema.Validations.MaxLength);
      end;
    jskPattern:
      begin
      sCond:=aSchema.Validations.Pattern;
      Rex:=CreatePattern(sCond);
      try
        Ok:=Rex.Exec(UTF8Decode(sCheck));
      finally
        Rex.Free;
      end;
      end;
    jskFormat:
      begin
      OK:=CheckFormat(aSchema,sCheck,aSchema.Validations.FormatValidator);
      end;
    jskContentEncoding,
    jskContentMediaType,
    jskContentSchema:
       info(aSchema,aKeyword,Format(SNotImplementedInValidator,[ClassName]));
  end;
  if not OK then
    AddMessage(aSchema, aKeyword, vmtError, Format(SViolatesStringCondition, [sCheck, aKeyword.AsString, sCond]));
  Result:=OK;
end;

function TJSONSchemaValidator.CheckNumerical(aJSON: TJSONData; aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword): Boolean;

var
  OK : Boolean;
  TValue,CondValue : double;
begin
  if aJSON.JSONType<>jtNumber then
    begin
    AddMessage(aSchema, aKeyword, vmtWarning, Format(SNotNumericalData, [aJSON.AsJSON, aKeyword.AsString]), CurrentPath);
    exit(False);
    end;
  TValue:=aJSON.AsFloat;
  case aKeyword of
    jskMultipleOf :
       begin
       CondValue:=aschema.Validations.MultipleOf;
       OK:=IsMultipleOf(TValue,CondValue,Epsilon);
       end;
    jskMaximum :
       begin
       CondValue:=aschema.Validations.Maximum;
       OK:=(TValue<=CondValue);
       end;
    jskExclusiveMaximum :
      begin
      CondValue:=aschema.Validations.ExclusiveMaximum;
      OK:=(CondValue-TValue)>FEpsilon;
      end;
    jskMinimum :
      begin
      CondValue:=aschema.Validations.Minimum;
      OK:=(TValue>=CondValue);
      end;
    jskExclusiveMinimum :
      begin
      CondValue:=aschema.Validations.ExclusiveMinimum;
      OK:=(TValue-CondValue)>FEpsilon;
      end;
  end;
  if not OK then
    AddMessage(aSchema, aKeyword, vmtError, Format(SViolatesNumericalCondition, [TValue, aKeyword.AsString, condValue]));
  Result:=OK;
end;

function TJSONSchemaValidator.CheckArrayUniqueItems(Arr : TJSONArray) : Integer;
// Return index of element that does not correspond.

var
  I,J : Integer;

begin
  Result:=-1;
  I:=1;
  While (Result=-1) and (I<Arr.Count) do
    begin
    J:=0;
    While (Result=-1) and (J<I) do
      begin
      if EqualData(Arr.Items[I],Arr.Items[J]) then
        Result:=I;
      Inc(J);
      end;
    Inc(I);
    end;
end;

function TJSONSchemaValidator.GetArrayContainsCount(Arr : TJSONArray; aContains : TJSONSchema) : Integer;

var
  M : TValidationMessageList;
  I : Integer;

begin
  if ((Arr=FLastArr) and (aContains=FLastContains)) then
    Exit(FLastContainsCount);
  FLastArr:=Arr;
  FLastContains:=aContains;
  FLastContainsCount:=0;
  M:=SaveMessages;
  try
    For I:=0 to Arr.Count-1 do
      begin
      DoValidateJSON(Arr[i],aContains);
      if (Messages.ErrorCount=0) then
        begin
        inc(FLastContainsCount);
        if FDialect<>vdDraft201909 then
          MarkEvaluated(IntToStr(I));
        end;
      Messages.Clear;
      end;
  finally
    RestoreMessages(M);
  end;
  Result:=FLastContainsCount;
end;


function TJSONSchemaValidator.GetMissingObjectProperties(Obj : TJSONObject; aList : TStrings) : String;

var
  N : String;

begin
  Result:='';
  For N in aList do
    if Obj.IndexOfName(N)=-1 then
      begin
      if (Result<>'') then
        Result:=Result+',';
      Result:=Result+N;
      end;
end;

function TJSONSchemaValidator.CheckObjectproperty(Obj : TJSONObject; aIndex : Integer; aSchema :TJSONSchema) : Boolean;

var
  aCount : Integer;

begin
  aCount:=Messages.Count;
  PushPath(Obj.Names[aIndex]);
  DoValidateJSON(Obj.Items[aIndex],aSchema);
  Result:=Messages.ErrorCount(aCount)=0;
  PopPath;
  MarkEvaluated(Obj.Names[aIndex]);
end;

function TJSONSchemaValidator.CheckObjectProperties(Obj : TJSONObject; aProperties: TJSONSchemaList) : Boolean;

var
  I,Idx : Integer;

begin
  Result:=True;
  for I:=0 to aProperties.Count-1 do
    begin
    Idx:=Obj.IndexOfName(aProperties[I].Name);
    if Idx<>-1 then
      Result:=CheckObjectproperty(Obj,Idx,aProperties[i]) and Result;
    end;
end;

procedure TJSONSchemaValidator.CollectObjectProperties(Obj : TJSONObject; aProperties: TJSONSchemaList; aList : TStrings);

var
  I,Idx : integer;

begin
  For I:=0 to aProperties.Count-1 do
    begin
    Idx:=Obj.IndexOfName(aProperties[I].Name);
    if Idx<>-1 then
      aList.Add(Obj.Names[Idx]);
    end;
end;

procedure TJSONSchemaValidator.CollectPatternProperties(Obj : TJSONObject; aProperties: TJSONSchemaList; aList : TStrings);

var
  I,Idx : integer;
  Rex : TRegExpr;

begin
  For I:=0 to aProperties.Count-1 do
    begin
    Rex:=CreatePattern(aProperties[i].Name);
    try
      for Idx:=0 to Obj.Count-1 do
        begin
        if Rex.Exec(UTF8Decode(Obj.Names[Idx])) then
          aList.AddObject(Obj.Names[Idx],Obj.Items[Idx]);
        end;
    finally
      Rex.Free;
    end;
    end;
end;

function TJSONSchemaValidator.CheckObjectAdditionalProperties(Obj : TJSONObject; aSchema : TJSONSchema) : Boolean;

var
  List : TStringList;
  lSchema : TJSONSchema;
  I,aCount : Integer;

begin
  Result:=True;
  lSchema:=aSchema.AdditionalProperties;
  if lSchema=Nil then
    exit;
  if lSchema.MatchType=smAny then
    begin
    // Anything is allowed, so every property counts as looked at.
    for I:=0 to Obj.Count-1 do
      MarkEvaluated(Obj.Names[I]);
    exit;
    end;
  List:=TstringList.Create;
  try
    List.CaseSensitive:=True;
    CollectObjectProperties(Obj,aSchema.Properties,List);
    CollectPatternProperties(Obj,aSchema.PatternProperties,List);
    for I:=0 to Obj.Count-1 do
      if List.IndexOf(Obj.Names[I])=-1 then
        begin
        aCount:=Messages.Count;
        PushPath(Obj.Names[I]);
        if lSchema.MatchType=smNone then
          AddMessage(aSchema,jskAdditionalProperties,vmtError,Format(SErrPropertyNotAllowed,[Obj.Names[I]]))
        else
          DoValidateJSON(Obj.Items[I],lSchema);
        PopPath;
        MarkEvaluated(Obj.Names[I]);
        Result:=(Messages.ErrorCount(aCount)=0) and Result;
        end;
  finally
    List.Free;
  end;
end;

function TJSONSchemaValidator.CheckObjectPatternProperties(Obj : TJSONObject; aProperties: TJSONSchemaList) : Boolean;

var
  I,Idx : Integer;
  Rex : TRegexpr;

begin
  Result:=True;
  For I:=0 to aProperties.Count-1 do
    begin
    Rex:=CreatePattern(aProperties[i].Name);
    try
      for Idx:=0 to Obj.Count-1 do
        begin
          if Rex.Exec(UTF8Decode(Obj.Names[Idx])) then
            Result:=CheckObjectproperty(Obj,Idx,aProperties[i]) and Result;
          end;
      finally
        Rex.Free;
      end;
    end;
end;

function TJSONSchemaValidator.CheckObjectDependentRequired(Obj: TJSONObject; aSchema: TJSONSchema) : Boolean;

var
  I : Integer;
  D : TSchemaDependentRequired;
  Itm : TJSONData;
  N : String;


begin
  Result:=True;
  if (aSchema.Validations.DependentRequired.Count=0) then exit;
  For I:=0 to aSchema.Validations.DependentRequired.Count-1 do
    begin
    D:=aSchema.Validations.DependentRequired[I];
    Itm:=Obj.Find(D.Name);
    if Assigned(Itm) then
      begin
      PushPath(D.Name);
      For N in D.Required do
        if Obj.IndexOfName(N)=-1 then
          begin
          Result:=False;
          AddMessage(aSchema,jskDependentRequired, vmtError,Format(SErrMissingRequiredDependent,[N]));
          end;
      PopPath;
      end;
    end;
end;

function TJSONSchemaValidator.CheckObjectDependentSchemas(Obj: TJSONObject; aList: TJSONSchemaList): Boolean;

var
  I,Current : Integer;
  S : TJSONSchema;

begin
  Result:=True;
  if (aList.Count=0) then exit;
  For I:=0 to aList.Count-1 do
    begin
    S:=aList[I];
    if S.Name<>'' then
      begin
      // The schema applies to the whole object, not to the value of the property.
      if Obj.IndexOfName(S.Name)<>-1 then
        begin
        Current:=Messages.Count;
        DoValidateJSON(Obj,S);
        if Messages.ErrorCount(Current)>0 then
          Result:=False;
        end;
      end;
    end;
end;

function TJSONSchemaValidator.CheckObjectPropertyNames(Obj: TJSONObject; aSchema: TJSONSchema): Boolean;

var
  J : TJSONString;
  I : Integer;

begin
  Result:=True;
  if aSchema.MatchType=smAny then exit;
  J:=TJSONString.Create('');
  Try
    For I:=0 to Obj.Count-1 do
      begin
      J.AsString:=Obj.names[I];
      PushPath(Obj.names[I]);
      DoValidateJSON(J,aSchema);
      PopPath;
      end;
  finally
    J.Free;
  end;
end;


function TJSONSchemaValidator.CheckObject(aJSON: TJSONData; aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword): Boolean;

var
  ShowError,OK : Boolean;
  Obj : TJSONObject absolute aJSON;
  sValue,sCond : String;

begin
  if aJSON.JSONType<>jtObject then
    begin
    AddMessage(aSchema, aKeyword, vmtWarning, Format(SNotArrayData, [aJSON.AsJSON, aKeyword.AsString]), CurrentPath);
    exit(False);
    end;
  // Keywords that are not implemented must pass.
  OK:=True;
  ShowError:=True;
  case aKeyword of
    jskMaxProperties:
      begin
      ok:=aJSON.Count<=aSchema.Validations.MaxProperties;
      if not OK then
        begin
        sValue:=IntToStr(aJSON.Count);
        sCond:=IntToStr(aSchema.Validations.MaxProperties);
        end;
      end;
    jskMinProperties:
      begin
      ok:=aJSON.Count>=aSchema.Validations.MinProperties;
      if not OK then
        begin
        sValue:=IntToStr(aJSON.Count);
        sCond:=IntToStr(aSchema.Validations.MinProperties);
        end;
      end;
    jskRequired:
      begin
      SValue:=GetMissingObjectProperties(Obj,aSchema.Validations.Required);
      OK:=sValue='';
      if not OK then
        sCond:=aSchema.Validations.Required.CommaText;
      end;
    jskAdditionalProperties:
      begin
      OK:=CheckObjectAdditionalProperties(Obj,aSchema);
      ShowError:=False;
      end;
    jskPropertyNames:
      begin
      OK:=CheckObjectPropertyNames(Obj,aSchema.PropertyNames);
      ShowError:=False;
      end;
    jskPatternProperties:
      begin
      OK:=CheckObjectPatternProperties(Obj,aSchema.PatternProperties);
      ShowError:=False;
      end;
    jskProperties:
       begin
       CheckObjectProperties(Obj,aSchema.Properties);
       ShowError:=False;
       end;
    jskDependentRequired :
      begin
      CheckObjectDependentRequired(Obj,aSchema);
      ShowError:=False;
      end;
    jskDependentSchemas:
      begin
      CheckObjectDependentSchemas(Obj,aSchema.DependentSchemas);
      ShowError:=False;
      end;
  end;
  if ShowError and not OK then
    AddMessage(aSchema,aKeyword,vmtError,Format(SViolatesObjectCondition,[sValue,aKeyword.AsString,sCond]));
  Result:=OK;
end;

function TJSONSchemaValidator.CheckArrayItems(Arr : TJSONArray; aStart : Integer; aSchema : TJSONSchema) : Integer;
// Return index of element that does not correspond to schema.
var
  M : TValidationMessageList;
  I,aCount : Integer;

begin
  Result:=-1;
  aCount:=Arr.Count;
  M:=SaveMessages;
  try
    I:=aStart;
    While (Result=-1) and (I<aCount) do
      begin
      Messages.Clear;
      PushPath(IntToStr(I));
      DoValidateJSON(Arr[i],aSchema);
      PopPath;
      if (Messages.ErrorCount>0) then
        Result:=I;
      inc(I);
      end;
    M.AddMessages(Messages);
  finally
    RestoreMessages(M);
  end;
  for I:=aStart to aCount-1 do
    MarkEvaluated(IntToStr(I));
end;

function TJSONSchemaValidator.CheckArrayPrefixItems(Arr : TJSONArray; aItems : TJSONSchemaList) : Integer;
// Return index of first element that does not correspond to schema in aItems.
var
  M : TValidationMessageList;
  I,aCount : Integer;

begin
  // if there are less items than in prefix count, this is OK.
  aCount:=aItems.Count;
  if aCount>Arr.Count then
    aCount:=Arr.Count;
  Result:=-1;
  M:=SaveMessages;
  try
    I:=0;
    While (Result=-1) and (I<aCount) do
      begin
      Messages.Clear;
      PushPath(IntToStr(I));
      DoValidateJSON(Arr[i],aItems[I]);
      if (Messages.ErrorCount>0) then
        Result:=I;
      Inc(I);
      PopPath;
      end;
    M.AddMessages(Messages);
  finally
    RestoreMessages(M);
  end;
  for I:=0 to aCount-1 do
    MarkEvaluated(IntToStr(I));
end;

function TJSONSchemaValidator.CheckArray(aJSON: TJSONData; aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword): Boolean;

var
  OK : Boolean;
  Arr : TJSONArray absolute aJSON;
  sCond,sValue : String;
  aStartAt,aCount : Integer;

begin
  if aJSON.JSONType<>jtArray then
    begin
    AddMessage(aSchema, aKeyword, vmtWarning, Format(SNotArrayData, [aJSON.AsJSON, aKeyword.AsString]), CurrentPath);
    exit(False);
    end;
  OK:=true;
  case aKeyword of
  jskUniqueItems :
    begin
    if aSchema.Validations.UniqueItems then
      begin
      aCount:=CheckArrayUniqueItems(arr);
      OK:=(aCount=-1);
      if Not OK then
        begin
        sCond:='';
        sValue:=Format('%d',[aCount]);
        end;
      end;
    end;
  jskMaxItems :
    begin
    aCount:=aSchema.Validations.MaxItems;
    OK:=Arr.Count<=aCount;
    if not OK then
      begin
      sCond:=IntToStr(aCount);
      sValue:=IntToStr(Arr.Count);
      end;
    end;
  jskMinItems :
    begin
    aCount:=aSchema.Validations.MinItems;
    OK:=Arr.Count>=aCount;
    if not OK then
      begin
      sCond:=IntToStr(aCount);
      sValue:=IntToStr(Arr.Count);
      end;
    end;
  jskContains:
    begin
    aCount:=GetArrayContainsCount(Arr,aSchema.Contains);
    if (aCount=0) then
      begin
      OK:=(aSchema.HasKeywordData(jskMinContains) and
          (aSchema.Validations.MinContains=0));
      if not OK then
        begin
        sCond:='';
        sValue:='0';
        end;
      end;
    end;
  jskMaxContains :
    if aSchema.HasKeywordData(jskContains) then
      begin
      aCount:=GetArrayContainsCount(Arr,aSchema.Contains);
      OK:=aCount<=aSchema.Validations.MaxContains;
      if not Ok then
        begin
        sCond:=IntToStr(aSchema.Validations.MaxContains);
        sValue:=IntToStr(aCount);
        end;
      end;
  jskMinContains :
    if aSchema.HasKeywordData(jskContains) then
      begin
      aCount:=GetArrayContainsCount(Arr,aSchema.Contains);
      OK:=aCount>=aSchema.Validations.MinContains;
      if not Ok then
        begin
        sCond:=IntToStr(aSchema.Validations.MinContains);
        sValue:=IntToStr(aCount);
        end;
      end;
  jskItems:
     begin
     if aSchema.HasKeywordData(jskPrefixItems) then
       aStartAt:=aSchema.PrefixItems.Count
     else
       aStartAt:=0;
     if aSchema.ItemsIsArray or (aSchema.Items.Count>1) then
       aCount:=CheckArrayPrefixItems(Arr,aSchema.Items)
     else
       aCount:=CheckArrayItems(Arr,aStartAt,aSchema.Items[0]);
     OK:=aCount=-1;
     if Not OK then
       begin
       sCond:='<Items list>';
       sValue:=Format('Item %d',[aCount]);
       end;
     end;
  jskAdditionalItems:
     // Only has a meaning next to an items array.
     if aSchema.ItemsIsArray then
       begin
       aCount:=CheckArrayItems(Arr,aSchema.Items.Count,aSchema.AdditionalItems);
       OK:=aCount=-1;
       if Not OK then
         begin
         sCond:='<Additional items>';
         sValue:=Format('Item %d',[aCount]);
         end;
       end;
  jskPrefixItems:
     begin
     acount:=CheckArrayPrefixItems(Arr,aSchema.PrefixItems);
     OK:=aCount=-1;
     if Not OK then
       begin
       sCond:='<Items list>';
       sValue:=Format('Item %d',[aCount]);
       end;
     end;
  end;
  // For items, the errors of the failing element have been reported already.
  if not OK and not (aKeyword in [jskItems,jskPrefixItems,jskAdditionalItems]) then
    AddMessage(aSchema, aKeyword,vmtError, Format(SViolatesArrayCondition, [sValue, aKeyword.AsString,sCond]));
  Result:=OK;
end;

function TJSONSchemaValidator.CheckNot(aJSON : TJSONData; aNotSchema : TJSONSchema) : Boolean;

var
  M : TValidationMessageList;
  lData : TJSONData;

begin
  M:=SaveMessages;
  lData:=FEvaluatedData;
  try
    // What is evaluated inside not does not count.
    FEvaluatedData:=Nil;
    DoValidateJSON(aJSON,aNotSchema);
    Result:=Messages.ErrorCount>0;
  finally
    FEvaluatedData:=lData;
    RestoreMessages(M);
  end;
  if not Result then
    AddMessage(aNotSchema,jskNot,vmtError,SErrSchemaMatchesNot)
end;

function TJSONSchemaValidator.CheckIf(aJSON: TJSONData; aSchema: TJSONSchema): Boolean;
var
  M : TValidationMessageList;
  CondSchema : TJSONSchema;
  IfOK : Boolean;


begin
  Result:=True;
  // Exit if no condition
  if not aSchema.HasKeywordData(jskIf) then
    exit;
  M:=SaveMessages;
  try
    DoValidateJSON(aJSON,aSchema.IfSchema);
    IfOK:=Messages.ErrorCount=0;
    Info(aSchema.IfSchema,jskIf,Format(SIfResult,[aSchema.IfSchema.Path,BoolToStr(IfOK,'True','False')]));
    Messages.Clear;
    CondSchema:=nil;
    if IfOK and aSchema.HasKeywordData(jskThen) then
      CondSchema:=aSchema.ThenSchema
    else if (not IfOK) and aSchema.HasKeywordData(jskElse) then
      CondSchema:=aSchema.ElseSchema;
    if Assigned(CondSchema) then
      begin
      DoValidateJSON(aJSON,condSchema);
      Result:=Messages.ErrorCount=0;
      end;
    if not Result then
      M.AddMessages(Messages);
  finally
    RestoreMessages(M);
  end;
end;

function TJSONSchemaValidator.CheckInList(aJSON: TJSONData; aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword): Boolean;

var
  aList : TJSONSchemaList;
  i,aCount : Integer;
  M,Failed,Best : TValidationMessageList;
  Score,BestScore : Integer;

begin
  Result:=True;
  aList:=Nil;
  Case aKeyword of
    jskAnyOf : aList:=aSchema.AnyOf;
    jskAllOf : aList:=aSchema.AllOf;
    jskOneOf : aList:=aSchema.OneOf;
  end;
  if (Not Assigned(aList)) or (aList.Count=0) then
    Exit;
  M:=SaveMessages;
  // allOf reports the errors of every branch that fails,
  // anyOf and oneOf those of the branch that came closest.
  Failed:=CreateMessageList;
  Best:=Nil;
  BestScore:=Low(Integer);
  try
    aCount:=0;
    for I:=0 to aList.Count-1 do
      begin
      Messages.Clear;
      DoValidateJSON(aJSON,AList[i]);
      if Messages.ErrorCount=0 then
        Inc(aCount)
      else if aKeyword=jskAllOf then
        Failed.AddMessages(Messages)
      else
        begin
        Score:=BranchScore;
        if Score>BestScore then
          begin
          BestScore:=Score;
          FreeAndNil(Best);
          Best:=SaveMessages;
          end;
        end;
      end;
    Case aKeyword of
      jskAnyOf : Result:=(aCount>0);
      jskAllOf : Result:=(aCount=aList.Count);
      jskOneOf : Result:=(aCount=1);
    end
  finally
    RestoreMessages(M);
    if not Result then
      begin
      Messages.AddMessages(Failed);
      if (aCount=0) and Assigned(Best) then
        Messages.AddMessages(Best);
      end;
    Failed.Free;
    Best.Free;
  end;
  if not Result and (aKeyword<>jskAllOf) then
    AddMessage(aSchema,aKeyword,vmtError,Format(SErrListCountMismatch,[aKeyword.AsString,aCount,aList.Count]));
end;

// How close the current messages, those of a failed branch, are to a match.
function TJSONSchemaValidator.BranchScore: Integer;

var
  I,Depth : Integer;
  lPath : String;

begin
  lPath:=CurrentPath;
  Depth:=0;
  for I:=0 to Messages.Count-1 do
    if Messages[I].MessageType=vmtError then
      begin
      // A branch for another type of value is the least likely one.
      if (Messages[I].Keyword=jskType) and (Messages[I].Path=lPath) then
        exit(Low(Integer)+1);
      // Otherwise the deeper it got, the better.
      if Length(Messages[I].Path)>Depth then
        Depth:=Length(Messages[I].Path);
      end;
  Result:=Depth*1000-Messages.ErrorCount;
end;

function TJSONSchemaValidator.EqualData(aData1,aData2 : TJSONData) : Boolean;

Const
  Integers = [ntInteger,ntInt64];

var
  I,J : Integer;
  Obj1,Obj2 : TJSONObject;

begin
  Result:=aData1.JSONType=aData2.JSONType;
  if not Result then
    exit;
  case aData1.JSONType of
    jtNumber :
      if (TJSONNumber(aData1).NumberType in Integers) and (TJSONNumber(aData2).NumberType in Integers) then
        Result:=aData1.AsInt64=aData2.AsInt64
      else
        Result:=aData1.AsFloat=aData2.AsFloat;
    jtString : Result:=aData1.AsString=aData2.AsString;
    jtBoolean : Result:=aData1.AsBoolean=aData2.AsBoolean;
    jtArray :
      begin
      Result:=aData1.Count=aData2.Count;
      I:=0;
      While Result and (I<aData1.Count) do
        begin
        Result:=EqualData(aData1.Items[I],aData2.Items[I]);
        Inc(I);
        end;
      end;
    jtObject :
      begin
      // The order of the members does not matter.
      Obj1:=TJSONObject(aData1);
      Obj2:=TJSONObject(aData2);
      Result:=Obj1.Count=Obj2.Count;
      I:=0;
      While Result and (I<Obj1.Count) do
        begin
        J:=Obj2.IndexOfName(Obj1.Names[I]);
        Result:=(J>=0) and EqualData(Obj1.Items[I],Obj2.Items[J]);
        Inc(I);
        end;
      end;
  else
    // null
    Result:=True;
  end;
end;

function TJSONSchemaValidator.CheckConst(aJSON: TJSONData; aSchema : TJSONSchema) : Boolean;

var
  aData : TJSONData;

begin
  Result:=True;
  aData:=aSchema.Validations.constValue;
  if not assigned(aData) then exit;
  Result:=EqualData(aJSON,aData);
  if not Result then
    AddMessage(aSchema,jskConst,vmtError,Format(SErrNotEqual,[aData.AsJSON]));
end;

function TJSONSchemaValidator.CheckEnum(aJSON: TJSONData; aSchema: TJSONSchema; aList: TJSONArray): Boolean;
var
  I,aCount : Integer;

begin
  Result:=True;
  aCount:=aList.Count;
  Result:=False;
  I:=0;
  While (Not Result) and (I<aCount) do
    begin
    Result:=EqualData(aJSON,aList[i]);
    Inc(I);
    end;
  if not Result then
    AddMessage(aSchema,jskEnum,vmtError,Format(SErrNotInList,[aList.AsJSON]));
end;

function TJSONSchemaValidator.CheckKeyword(aJSON: TJSONData; aSchema: TJSONSchema; aKeyword: TJSONSchemaKeyword): Boolean;
var
  OK : Boolean;

begin
  OK:=True;
  Case aKeyword of
    jskUnknown : ;
    jskId : Info(aSchema,jskID,aSchema.Id);
    jskAnchor : Info(aSchema,jskAnchor,aSchema.Anchor);
    jskIdDraft4 : Info(aSchema,jskID,aSchema.Id);
    jskSchema : Info(aSchema,jskID,aSchema.Schema);
    jskTitle : Info(aSchema,jskTitle,aSchema.Metadata.Title);
    jskDescription : Info(aSchema,jskDescription,aSchema.MetaData.Description);
    jskType : CheckType(aJSON,aSchema);
    jskRef: Info(aSchema,jskRef,aSchema.Ref);
    jskDynamicRef : Info(aSchema,jskRef,aSchema.DynamicRef);
    jskDynamicAnchor : Info(aSchema,jskRef,aSchema.DynamicAnchor);
    jskComment : Info(aSchema,jskComment,aSchema.Comment);
    jskVocabulary : Info(aSchema,jskComment,aSchema.Vocabulary.ToString);
    jskReadOnly : Info(aSchema,jskReadOnly,BoolToStr(aSchema.MetaData.ReadOnly,'True','False'));
    jskWriteOnly : Info(aSchema,jskWriteOnly,BoolToStr(aSchema.MetaData.WriteOnly,'True','False'));
    jskExamples : Info(aSchema,jskExamples,IntToStr(aSchema.Metadata.Examples.Count));
    jskDeprecated : Info(aSchema,jskDeprecated,BoolToStr(aSchema.MetaData.Deprecated,'True','False'));
    jskConst : CheckConst(aJSON,aSchema);
    jskDefinitions,
    jskDefs : Info(aSchema,jskDefs,IntToStr(aSchema.Defs.Count));
    jskDefault : Info(aSchema,jskDefault,'Yes');
    jskMultipleOf,
    jskMaximum,
    jskExclusiveMaximum,
    jskMinimum,
    jskExclusiveMinimum : Ok:=CheckNumerical(aJSON,aSchema,aKeyWord);
    jskMaxLength,
    jskMinLength,
    jskFormat,
    jskPattern,
    jskContentEncoding,
    jskContentMediaType,
    jskContentSchema : Ok:=CheckString(aJSON,aSchema,aKeyWord);
    jskContains,
    jskUniqueItems,
    jskMaxItems,
    jskMinItems,
    jskMaxContains,
    jskMinContains,
    jskItems,
    jskAdditionalItems,
    jskPrefixItems : Ok:=CheckArray(aJSON,aSchema,aKeyWord);
    jskDependentRequired,
    jskDependentSchemas,
    jskMaxProperties,
    jskMinProperties,
    jskRequired,
    jskAdditionalProperties,
    jskPropertyNames,
    jskPatternProperties,
    jskProperties : Ok:=CheckObject(aJSON,aSchema,aKeyWord);
    jskEnum : OK:=CheckEnum(aJSON,aSchema,aSchema.Validations.Enum);
    jskAllOf,
    jskAnyOf,
    jskOneOf : OK:=CheckInList(aJSON,aSchema,aKeyword);
    jskNot : OK:=CheckNot(aJSON,aSchema.NotSchema);
    jskIf : OK:=CheckIf(aJSON,aSchema);
    jskThen,
    jskElse : ;

    jskUnevaluatedItems,
    jskUnevaluatedProperties : ; // See CheckUnevaluated
    jskRecursiveAnchor : ; // See RecursiveTarget
    jskRecursiveRef :
      // "#" is the only value the specification defines.
      if aSchema.RecursiveRef='#' then
        ValidateRef(aJSON,RecursiveTarget(aSchema));
  end;
  Result:=OK;
end;

function TJSONSchemaValidator.AddMessage(aSchema: TJSONSchema; aKeyword : TJSONSchemaKeyword; aType: TValidationMessageType; const aMessage: String; const aPath : TJSONStringType): TValidationMessage;

begin
  Result:=Messages.AddMessage(aSchema,aKeyword,aType,aMessage,aPath);
end;

function TJSONSchemaValidator.AddMessage(aSchema: TJSONSchema; aKeyword : TJSONSchemaKeyword; aType: TValidationMessageType; const aMessage: String): TValidationMessage;
begin
  Result:=AddMessage(aSchema,aKeyword, aType,aMessage,CurrentPath);
end;

function TJSONSchemaValidator.IsEvaluated(const aKey: String): Boolean;
begin
  Result:=Assigned(FEvaluated) and (FEvaluated.IndexOf(aKey)>=0);
end;

procedure TJSONSchemaValidator.MarkEvaluated(const aKey: String);
begin
  if FEvaluated=Nil then
    begin
    FEvaluated:=TStringList.Create;
    FEvaluated.CaseSensitive:=True;
    FEvaluated.Duplicates:=dupIgnore;
    FEvaluated.Sorted:=True;
    end;
  FEvaluated.Add(aKey);
end;

procedure TJSONSchemaValidator.ValidateMember(const aKey: String; aJSON: TJSONData; aSchema: TJSONSchema);
begin
  PushPath(aKey);
  DoValidateJSON(aJSON,aSchema);
  PopPath;
  MarkEvaluated(aKey);
end;

procedure TJSONSchemaValidator.CheckUnevaluated(aJSON: TJSONData; aSchema: TJSONSchema);

var
  Obj : TJSONObject absolute aJSON;
  Arr : TJSONArray absolute aJSON;
  I : Integer;

begin
  if (aJSON.JSONType=jtObject) and aSchema.HasKeywordData(jskUnevaluatedProperties) then
    for I:=0 to Obj.Count-1 do
      if not IsEvaluated(Obj.Names[I]) then
        if aSchema.UnevaluatedProperties.MatchType=smNone then
          begin
          PushPath(Obj.Names[I]);
          AddMessage(aSchema,jskUnevaluatedProperties,vmtError,Format(SErrPropertyNotAllowed,[Obj.Names[I]]));
          PopPath;
          end
        else
          ValidateMember(Obj.Names[I],Obj.Items[I],aSchema.UnevaluatedProperties);
  if (aJSON.JSONType=jtArray) and aSchema.HasKeywordData(jskUnevaluatedItems) then
    for I:=0 to Arr.Count-1 do
      if not IsEvaluated(IntToStr(I)) then
        ValidateMember(IntToStr(I),Arr[I],aSchema.UnevaluatedItems);
end;

procedure TJSONSchemaValidator.DoValidateJSON(aJSON: TJSONData; aSchema: TJSONSchema);

var
  aKeyword : TJSONSchemaKeyWord;
  lSchema : TJSONSchema;
  lOuter : TStringList;
  lOuterData : TJSONData;
  lStart : Integer;

begin
  // If no schema, any data matches
  if (aSchema=Nil) then
    exit;
  lSchema:=ResolveSchema(aSchema);
  // If no schema, cannot go further
  if (lSchema=Nil) then
    begin
    // The specification does not say what to do with a reference that cannot be
    // resolved (draft-07 core 8.3.2, 2020-12 core 9.2). Accepting every value would
    // hide the mistake, so it is an error. A referenced schema need not be fetched
    // from its URI (2020-12 core 8.2.3): supply it with OnResolveSchemaURI.
    // Reported at the end of validation, so that "not" or "anyOf" cannot hide it.
    if aSchema.Ref<>'' then
      FUnresolved.Add(aSchema.Ref)
    else
      FUnresolved.Add(aSchema.DynamicRef);
    exit;
    end;
  lOuter:=FEvaluated;
  lOuterData:=FEvaluatedData;
  FEvaluated:=Nil;
  FEvaluatedData:=aJSON;
  lStart:=Messages.Count;
  FScope.Add(aSchema);
  try
    if lSchema<>aSchema then
      ValidateRef(aJSON,lSchema);
    // Keywords next to $ref apply as well, but not before draft 2019-09.
    if not ((lSchema<>aSchema) and (FDialect=vdDraft7)) then
    case aSchema.MatchType of
      smAny : ;
      smNone : AddMessage(aSchema,jskUnknown,vmtError,SErrNoFalseMatch);
      smConstrained :
        begin
        for akeyword in TJSonSchemaKeyword do
          if aSchema.HasKeywordData(aKeyword) and not (FNoAssertions and (aKeyword in AssertionKeywords)) then
            CheckKeyword(aJSON,aSchema,aKeyword);
        CheckUnevaluated(aJSON,aSchema);
        CleanUpValidation;
        end;
    end;
  finally
    // What a successful schema evaluated counts for the caller, if both look at the same value.
    if Assigned(FEvaluated) and (lOuterData=aJSON) and (Messages.ErrorCount(lStart)=0) then
      begin
      if lOuter=Nil then
        begin
        lOuter:=FEvaluated;
        FEvaluated:=Nil;
        end
      else
        lOuter.AddStrings(FEvaluated);
      end;
    FreeAndNil(FEvaluated);
    FEvaluated:=lOuter;
    FEvaluatedData:=lOuterData;
    FScope.Delete(FScope.Count-1);
  end;
end;

function TJSONSchemaValidator.RecursiveTarget(aSchema: TJSONSchema): TJSONSchema;

  // The closest schema with an $id, or the document itself.
  function ResourceOf(S : TJSONSchema) : TJSONSchema;
  begin
    While Assigned(S.Parent) and not S.HasKeywordData(jskID) do
      S:=S.Parent;
    Result:=S;
  end;

var
  I : Integer;
  S : TJSONSchema;

begin
  Result:=ResourceOf(aSchema);
  if not Result.RecursiveAnchor then
    exit;
  // The outermost resource that has an anchor too takes over.
  For I:=0 to FScope.Count-1 do
    begin
    S:=ResourceOf(TJSONSchema(FScope[I]));
    if S.RecursiveAnchor then
      Exit(S);
    end;
end;

procedure TJSONSchemaValidator.ValidateRef(aJSON: TJSONData; aTarget: TJSONSchema);

var
  I : Integer;

begin
  I:=0;
  While I<FActiveRefs.Count do
    begin
    // Already checking this instance against this schema.
    if (FActiveRefs[I]=Pointer(aTarget)) and (FActiveRefs[I+1]=Pointer(aJSON)) then
      exit;
    Inc(I,2);
    end;
  FActiveRefs.Add(aTarget);
  FActiveRefs.Add(aJSON);
  try
    DoValidateJSON(aJSON,aTarget);
  finally
    FActiveRefs.Count:=FActiveRefs.Count-2;
  end;
end;

procedure TJSONSchemaValidator.CleanUpValidation;

begin
  FLastArr:=Nil;
  FLastContains:=Nil;
end;

constructor TJSONSchemaValidator.Create(aOwner: TComponent);
begin
  inherited Create(aOwner);
  FMessages:=CreateMessageList;
  FActiveRefs:=TFPList.Create;
  FScope:=TFPList.Create;
  FResources:=TStringList.Create;
  FResources.CaseSensitive:=True;
  FResources.Sorted:=True;
  FDynamicAnchors:=TStringList.Create;
  FDynamicAnchors.CaseSensitive:=True;
  FDynamicAnchors.Sorted:=True;
  FDocuments:=TStringList.Create;
  FUnresolved:=TStringList.Create;
  FUnresolved.CaseSensitive:=True;
  FUnresolved.Sorted:=True;
  FEpsilon:=1E-14;
  FMessageTypes:=[Low(TValidationMessageType)..High(TValidationMessageType)];
end;

destructor TJSONSchemaValidator.Destroy;
begin
  FreeAndNil(FMessages);
  FreeAndNil(FActiveRefs);
  FreeAndNil(FScope);
  FreeAndNil(FResources);
  FreeAndNil(FDynamicAnchors);
  FreeAndNil(FDocuments);
  FreeAndNil(FUnresolved);
  FreeAndNil(FEvaluated);
  inherited Destroy;
end;

function TJSONSchemaValidator.DialectOf(aSchema: TJSONSchema): TValidationDialect;

var
  URI : String;

begin
  URI:='';
  if Assigned(aSchema) then
    URI:=aSchema.Schema;
  if URI='' then
    URI:=DefaultSchema;
  // draft-04, draft-06 and draft-07
  if Pos('/draft-0',URI)>0 then
    Result:=vdDraft7
  else if Pos('/2019-09/',URI)>0 then
    Result:=vdDraft201909
  else
    Result:=vdLatest;
end;

function TJSONSchemaValidator.LacksValidationVocabulary(aSchema: TJSONSchema): Boolean;

var
  Meta : TJSONSchema;
  I : Integer;

begin
  Result:=False;
  // The published meta-schemas all have it, do not ask the caller for them.
  if (aSchema=Nil) or (aSchema.Schema='') or (Pos('json-schema.org',aSchema.Schema)>0) then
    exit;
  Meta:=Nil;
  if Assigned(OnResolveSchemaURI) then
    OnResolveSchemaURI(Self,aSchema.Schema,Meta);
  if (Meta=Nil) or (Meta.Vocabulary.Count=0) then
    exit;
  For I:=0 to Meta.Vocabulary.Count-1 do
    if Pos('/vocab/validation',Meta.Vocabulary[I].URL)>0 then
      exit;
  Result:=True;
end;

procedure TJSONSchemaValidator.Reset;
begin
  FPathCount:=0;
  SetLength(FPath,0);
  FMessages.Clear;
end;

function TJSONSchemaValidator.ValidateJSON(aJSON: TJSONData; aSchema: TJSONSchema): Boolean;

var
  I : Integer;
  lType : TValidationMessageType;

begin
  FMessages.Clear;
  FreeAndNil(FEvaluated);
  FEvaluatedData:=Nil;
  FDialect:=DialectOf(aSchema);
  FNoAssertions:=LacksValidationVocabulary(aSchema);
  // The documents may have changed since the last call.
  FResources.Clear;
  FDynamicAnchors.Clear;
  FDocuments.Clear;
  FUnresolved.Clear;
  DoValidateJSON(aJSON,aSchema);
  if IgnoreUnresolvedRefs then
    lType:=vmtWarning
  else
    lType:=vmtError;
  For I:=0 to FUnresolved.Count-1 do
    AddMessage(aSchema,jskRef,lType,Format(SErrUnresolvedRef,[FUnresolved[I]]));
  // AddMessage drops what MessageTypes excludes, the verdict must not depend on that.
  Result:=(FMessages.ErrorCount=0) and (IgnoreUnresolvedRefs or (FUnresolved.Count=0));
end;

end.

