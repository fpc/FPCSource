{
    This file is part of the Free Component Library
    Copyright (c) 2024 by Michael Van Canneyt michael@freepascal.org

    YAML data classes

    See the file COPYING.FPC, included in this distribution,
    for details about the copyright.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

 **********************************************************************}
unit fpyaml.data;

{$mode ObjFPC}{$H+}
{$modeswitch advancedrecords}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses System.SysUtils, System.Math, System.DateUtils, System.Classes, System.Contnrs, fpyaml.types;
{$ELSE}
uses SysUtils, Math, DateUtils, Classes, Contnrs, fpyaml.types;
{$ENDIF}


Type

  TYAMLMapItem = Class;

  TYAMLEnumerator = Class
    function GetCurrent: TYAMLMapItem; virtual; abstract;
    function MoveNext : Boolean; virtual; abstract;
    property Current: TYAMLMapItem read GetCurrent;
  end;

  { TYAMLComments }

  { Comments attached to a YAML node.
    Before : comment lines before the node. An empty string is a blank line.
    Inline : comment after the node, on the same line.
    After  : comment lines after the last item of a collection or document.
    The # character is optional when setting comments, the writer adds it when needed. }

  TYAMLComments = class
  private
    FAfter: TStrings;
    FBefore: TStrings;
    FInline: TYAMLString;
    FInlineColumn: Integer;
    function GetAfter: TStrings;
    function GetBefore: TStrings;
  public
    destructor Destroy; override;
    procedure Assign(aSource : TYAMLComments);
    procedure Clear;
    function IsEmpty : Boolean;
    function HasBefore : Boolean;
    function HasAfter : Boolean;
    property Before : TStrings Read GetBefore;
    property Inline : TYAMLString Read FInline Write FInline;
    // Column (1-based) of inline comment in the source. 0 if not known.
    property InlineColumn : Integer Read FInlineColumn Write FInlineColumn;
    property After : TStrings Read GetAfter;
  end;

  { TYAMLData }

  TYAMLData = class
  private
    FAnchor: TYAMLString;
    FTag: TYAMLString;
    FAliasOf: TYAMLString;
    FTagExplicit: Boolean;
    FComments : TYAMLComments;
    FSourceLine : Integer;
    FSourceColumn : Integer;
    function GetComments: TYAMLComments;
    procedure SetAnchor(const aValue: TYAMLString);
    procedure SetTag(const aValue: TYAMLString);
  Protected
    function GetItem(aIndex : Integer): TYAMLData; virtual;
    function GetItemCount: Integer; virtual;
    function GetAsBoolean: Boolean; virtual;
    function GetAsDouble: Double; virtual;
    function GetAsInt64: Int64; virtual;
    function GetAsInteger: Integer; virtual;
    function GetIsNull: Boolean; virtual;
    function GetAsString: TYAMLString; virtual;
    function GetAsDateTime: TDateTime; virtual;
    class function allowAnchor : Boolean; virtual;
    class function allowTag : Boolean; virtual;
    class function DefaultTag : TYAMLString; virtual;
  Public
    constructor Create(); virtual;
    constructor Create(const aAnchor : TYAMLString; const aTag : TYAMLString = '');
    Function Clone : TYAMLData; virtual; abstract;
    Function Equals(aData : TYAMLData; aStrict : Boolean = False) : Boolean; overload;virtual;
    Function GetEnumerator: TYAMLEnumerator; virtual; abstract;
    destructor Destroy; override;
    // True if there are comments attached to this node.
    function HasComments : Boolean;
    Property Anchor : TYAMLString Read FAnchor Write SetAnchor;
    Property Tag : TYAMLString Read FTag Write SetTag;
    // The tag was explicitly specified in the source and must be written.
    Property TagExplicit : Boolean Read FTagExplicit Write FTagExplicit;
    // When set, this node is a copy of the node with the given anchor: it was an alias (*name) in the source.
    Property AliasOf : TYAMLString Read FAliasOf Write FAliasOf;
    // Comments attached to this node. Created on first access, use HasComments to check.
    Property Comments : TYAMLComments Read GetComments;
    // Position in source (1-based), 0 if not known
    Property SourceLine : Integer Read FSourceLine Write FSourceLine;
    Property SourceColumn : Integer Read FSourceColumn Write FSourceColumn;
    Property Items[aIndex : Integer] : TYAMLData Read GetItem; default;
    Property Count : Integer Read GetItemCount;
    Property AsString : TYAMLString Read GetAsString;
    Property AsDouble : Double Read GetAsDouble;
    Property AsInteger : Integer Read GetAsInteger;
    Property AsInt64 : Int64 Read GetAsInt64;
    Property AsBoolean : Boolean Read GetAsBoolean;
    Property AsDateTime : TDateTime Read GetAsDateTime;
    Property IsNull : Boolean Read GetIsNull;
  end;
  TYAMLDataClass = Class of TYAMLData;

  { TYAMLTagData }

  TYAMLTagData = class(TYAMLData)
  private
    FData: TYAMLTag;
  type

    { TYAMLTagDataEnumerator }

    TYAMLTagDataEnumerator = Class(TYAMLEnumerator)
      FOld,
      FCurrent : TYAMLMapItem;
      Destructor Destroy; override;
      function GetCurrent: TYAMLMapItem; override;
      function MoveNext : Boolean; override;
      Constructor Create(aScalar : TYAMLTagData);
    end;
  Public
    function Clone : TYAMLData; override;
    function GetEnumerator: TYAMLEnumerator; override;
    Property Data : TYAMLTag Read FData Write FData;
  end;

  { TYAMLScalar }

  TYAMLScalar = Class(TYAMLData)
  protected
    function GetAsBoolean: Boolean; override;
    function GetAsDouble: Double; override;
    function GetAsInt64: Int64; override;
    function GetAsInteger: Integer; override;
    function GetAsString: TYAMLString; override;
    function GetIsNull: Boolean; override;
    function GetAsDateTime : TDateTime; override;
    Type
       TYAMLScalarEnumerator = Class(TYAMLEnumerator)
         FOld,
         FCurrent : TYAMLMapItem;
         Destructor Destroy; override;
         function GetCurrent: TYAMLMapItem; override;
         function MoveNext : Boolean; override;
         Constructor Create(aScalar : TYAMLScalar);
       end;
  private
    FKind: TYAMLScalarKind;
    FValue: TYAMLString;
    FSourceText: TYAMLString;
    FSourceIndent: Integer;
    FYAML11: Boolean;
    procedure SetKind(const aValue: TYAMLScalarKind);
    procedure SetValue(const aValue: TYAMLString);
  Public
    // The type that the value has as a plain scalar: by the YAML 1.2 core schema, or by YAML 1.1 if YAML11 is set.
    Function ImplicitType : TYAMLTagType;
    // The value in a notation of the core schema (true, 511), for conversion. Differs from Value only if YAML11 is set.
    Function CoreValue : TYAMLString;
    constructor Create(const aValue: TYAMLString; const aTag: TYAMLTagType = yttString; aKind: TYAMLScalarKind = yskPlain);
    Constructor Create(aValue : Integer; aStyle : TYAMLScalarKind = yskPlain);
    Constructor Create(aValue : Double; aStyle : TYAMLScalarKind = yskPlain);
    Constructor Create(aValue : Int64; aStyle : TYAMLScalarKind = yskPlain);
    Constructor Create(aValue : Boolean; aStyle : TYAMLScalarKind = yskPlain);
    Constructor CreateDateTime(aValue : TDateTime; aStyle : TYAMLScalarKind = yskPlain);
    Constructor Create(aStyle : TYAMLScalarKind = yskPlain);
    Function Clone : TYAMLData; override;
    Function GetEnumerator: TYAMLEnumerator; override;
    function Equals(aData: TYAMLData; aStrict: Boolean=False): Boolean; override;
    Property Value : TYAMLString Read FValue Write SetValue;
    Property Kind : TYAMLScalarKind Read FKind Write SetKind;
    // The scalar as it was written in the source (quoted and folded scalars only).
    // Used to write the scalar back unmodified. Cleared when Value or Kind is set.
    Property SourceText : TYAMLString Read FSourceText Write FSourceText;
    // Literal and folded scalars: indentation of the content in the source, relative to the parent block.
    // 0 if not known.
    Property SourceIndent : Integer Read FSourceIndent Write FSourceIndent;
    // Extension, not YAML 1.2: the value is a YAML 1.1 notation (yes, on, 0b101, 0777, 1_000): set by the parser
    // with option ypoYAML11Scalars. AsBoolean, AsInteger, ... and the JSON conversion then understand it,
    // and the writer writes it as it is.
    Property YAML11 : Boolean Read FYAML11 Write FYAML11;
  end;

  { TYAMLDataList }

  TYAMLDataList = class(TYAMLData)
  Private
    FList : TFPObjectList;
  Protected
    Type
       TYAMLListEnumerator = Class(TYAMLEnumerator)
         FIndex : Integer;
         FKey : TYAMLScalar;
         FList : TYAMLDataList;
         FItem : TYAMLMapItem;
         function GetCurrent: TYAMLMapItem; override;
         function MoveNext : Boolean; override;
         Constructor Create(aList : TYAMLDataList);
         destructor destroy; override;
       end;
  Protected
    function GetItem(aIndex : Integer): TYAMLData; override;
    function GetItemCount: Integer; override;
  Public
    constructor Create; override; overload;
    destructor destroy; override;
    Function Clone : TYAMLData; override;
    Function GetEnumerator: TYAMLEnumerator; override;
    Function Equals(aData : TYAMLData; aStrict : Boolean = False) : Boolean; override;
    Function Extract(aIndex : Integer): TYAMLData;
    procedure Delete(aIndex : Integer);
    Function Add(aData : TYAMLData) : TYAMLData;
    Function Add(const aData : TYAMLString) : TYAMLData;
    Function Add(aData : Integer) : TYAMLData;
    Function Add(aData : Double) : TYAMLData;
    Function Add(aData : Boolean) : TYAMLData;
    Function Add(aData : Int64) : TYAMLData;
  end;

  { TYAMLSequence }
  TYAMLSequence = Class(TYAMLDataList)
  private
    FKind: TYAMLCollectionKind;
    FSourceIndent: Integer;
  Protected
    Class Function DefaultTag: TYAMLString; override;
  Public
    constructor Create; override; overload;
    Function Clone : TYAMLData; override;
    Property Kind : TYAMLCollectionKind Read FKind Write FKind;
    // Indentation in the source, relative to the parent block collection. -1 if not known.
    Property SourceIndent : Integer Read FSourceIndent Write FSourceIndent;
  end;


  TYAMLMapItem = class
  Private
    Fkey,Fvalue : TYAMLData;
    FIsMergeKey,FMerged : Boolean;
  Public
    constructor Create(aKey,aValue : TYAMLData);
    destructor Destroy; override;
    Property Key : TYAMLData Read FKey;
    Property Value : TYAMLData Read FValue;
    // The pair is a merge key (<<: *anchor), see TYAMLMapping.ResolveMergeKeys.
    Property IsMergeKey : Boolean Read FIsMergeKey Write FIsMergeKey;
    // The pair was added by a merge key: it is not in the source of the mapping.
    Property Merged : Boolean Read FMerged Write FMerged;
  end;

  // Why TYAMLMapping.ResolveMergeKeys failed.
  TYAMLMergeError = (ymeNone,ymeDuplicate,ymeInvalidValue,ymeInvalidItem);

  { TYAMLMapping }

  TYAMLMapping = Class(TYAMLData)
  Protected
  type
      TYAMLMappingEnumerator = Class(TYAMLEnumerator)
        FIndex : Integer;
        FList : TYAMLMapping;
        function GetCurrent: TYAMLMapItem; override;
        function MoveNext : Boolean; override;
        Constructor Create(aList : TYAMLMapping);
      end;

      { TYAMLMappingKeyEnumerator }

      TYAMLMappingKeyEnumerator = Class
        FIndex : Integer;
        FList : TYAMLMApping;
        function GetCurrent: TYAMLData;
        function MoveNext : Boolean;
        Constructor Create(aList : TYAMLMapping);
        function GetEnumerator : TYAMLMappingKeyEnumerator;
        property Current : TYAMLData Read GetCurrent;
      end;
  Private
    FKind: TYAMLCollectionKind;
    FSourceIndent: Integer;
    FList : TFPObjectList;
    Function IndexOfKey(aKey : TYAMLData): Integer;
    Function IndexOfKeyValue(aKey : TYAMLData): Integer;
    function GetByKey(aKey : TYAMLData): TYAMLData;
    function GetByKeyValue(aKey : TYAMLData): TYAMLData;
    function GetKey(aIndex : Integer): TYAMLData;
    function GetMapping(aIndex : Integer): TYAMLMapItem;
    function GetIsMergeKey(aIndex : Integer): Boolean;
    function GetMerged(aIndex : Integer): Boolean;
  Protected
    function GetItem(aIndex : Integer): TYAMLData; override;
    function GetItemCount: Integer; override;
    class function DefaultTag : TYAMLString; override;
    property Mapping[aIndex : Integer] : TYAMLMapItem Read GetMapping;
  Public
    constructor Create; override;
    destructor destroy; override;
    Procedure Add(aKey,aValue : TYAMLData);
    Function Equals(aData : TYAMLData; aStrict : Boolean = False) : Boolean; override;
    Function GetEnumerator: TYAMLEnumerator; override;
    Procedure Delete(aIndex : Integer);
    Procedure Delete(aKey : TYAMLData);
    Procedure Delete(const aKey : TYAMLString);
    Function Extract(aIndex : Integer) : TYAMLData;
    Function Extract(aKey : TYAMLData) : TYAMLData;
    function Extract(const aKey : TYAMLString) : TYAMLData;
    Function Keys: TYamlMappingKeyEnumerator;
    Function Clone : TYAMLData; override;
    // True if aKey is a merge key: a plain << scalar, or one tagged tag:yaml.org,2002:merge.
    Class Function IsMergeKeyData(aKey : TYAMLData) : Boolean;
    // YAML 1.1 merge key (not part of YAML 1.2): resolve the << pair of this mapping. The pairs of the
    // mapping (or mappings, in a sequence) that it refers to are added after the << pair, unless the key is
    // already present: keys in the mapping itself win, then those of earlier mappings. The << pair stays
    // (IsMergeKey) and the added pairs are marked Merged. Returns False on error, aNode is the offending node.
    Function ResolveMergeKeys(out aNode : TYAMLData; out aError : TYAMLMergeError) : Boolean;
    // The value that a merge key of this mapping gives for aKey. Nil if there is none.
    Function MergeSource(aKey : TYAMLData) : TYAMLData;
    Property IsMergeKey[aIndex : Integer] : Boolean Read GetIsMergeKey;
    Property Merged[aIndex : Integer] : Boolean Read GetMerged;
    Function Add(const aKey : TYAMLString; aData : TYAMLData) : TYAMLData;
    Function Add(const aKey : TYAMLString; const aData : TYAMLString) : TYAMLData;
    Function Add(const aKey : TYAMLString; aData : Integer) : TYAMLData;
    Function Add(const aKey : TYAMLString; aData : Double) : TYAMLData;
    Function Add(const aKey : TYAMLString; aData : Boolean) : TYAMLData;
    Function Add(const aKey : TYAMLString; aData : Int64) : TYAMLData;
    // Find value for scalar key with given value. Nil if not found.
    Function Find(const aKey : TYAMLString) : TYAMLData;
    // Index of scalar key with given value. -1 if not found.
    Function IndexOf(const aKey : TYAMLString) : Integer;
    Property Kind : TYAMLCollectionKind Read FKind Write FKind;
    // Indentation in the source, relative to the parent block collection. -1 if not known.
    Property SourceIndent : Integer Read FSourceIndent Write FSourceIndent;
    property Key[aIndex : Integer] : TYAMLData Read GetKey;
    // Find by pointer
    property ValueByKey[aKey : TYAMLData] : TYAMLData Read GetByKey;
    // Find by value.
    property ValueByKeyValue[aKey : TYAMLData] : TYAMLData Read GetByKeyValue;
  end;

  { TYAMLGlobalDataList }

  TYAMLGlobalDataList = class(TYAMLDataList)
    class function allowAnchor : Boolean; override;
    class function allowTag : Boolean; override;
  end;

  { TYAMLDocument }

  TYAMLDocument = Class(TYAMLGlobalDataList)
  Private
    FVersion: TYAMLVersion;
    FExplicitEnd: Boolean;
    FExplicitStart: Boolean;
    FTagDirectives: TYAMLTagArray;
    FReservedDirectives: TYAMLStringArray;
  Public
    function Clone : TYAMLData; override;
    Property Version : TYAMLVersion read FVersion Write FVersion;
    // %TAG directives of the document
    Property TagDirectives : TYAMLTagArray Read FTagDirectives Write FTagDirectives;
    // Other directives of the document, without the % : 'NAME parameters'. They have no meaning in YAML 1.2.
    Property ReservedDirectives : TYAMLStringArray Read FReservedDirectives Write FReservedDirectives;
    // Document has an explicit start marker: ---
    Property ExplicitStart : Boolean Read FExplicitStart Write FExplicitStart;
    // Document has an explicit end marker: ...
    Property ExplicitEnd : Boolean Read FExplicitEnd Write FExplicitEnd;
  end;
  TYAMLDocumentArray = Array of TYAMLDocument;

  { TYAMLStream }

  TYAMLStream = class(TYAMLGlobalDataList)
  private
    function GetDocuments: TYAMLDocumentArray;
    function GetDocumentCount: Integer;
    function GetDocument(aIndex : Integer): TYAMLDocument;
  private
    FByteOrderMark: Boolean;
    FLineBreak: TYAMLString;
  Public
    function Clone : TYAMLData; override;
    // The text started with a byte order mark: the writer writes one too (always UTF-8).
    Property ByteOrderMark : Boolean Read FByteOrderMark Write FByteOrderMark;
    // Line break of the text that was parsed: #10, #13#10 or #13. The writer uses it. Empty: not known.
    Property LineBreak : TYAMLString Read FLineBreak Write FLineBreak;
    Property Documents : TYAMLDocumentArray Read GetDocuments;
    // Range-checked access to a document: raises EListError if the index is invalid.
    Property Document[aIndex : Integer] : TYAMLDocument Read GetDocument;
    Property DocumentCount : Integer Read GetDocumentCount;
  end;


var
  YAMLFormatSettings : TFormatSettings;

implementation

uses fpyaml.strings;

{ TYAMLComments }

function TYAMLComments.GetAfter: TStrings;

begin
  if FAfter=Nil then
    FAfter:=TStringList.Create;
  Result:=FAfter;
end;


function TYAMLComments.GetBefore: TStrings;

begin
  if FBefore=Nil then
    FBefore:=TStringList.Create;
  Result:=FBefore;
end;


destructor TYAMLComments.Destroy;

begin
  FreeAndNil(FBefore);
  FreeAndNil(FAfter);
  inherited Destroy;
end;


procedure TYAMLComments.Assign(aSource: TYAMLComments);

begin
  Clear;
  if aSource=Nil then
    exit;
  if aSource.HasBefore then
    Before.Assign(aSource.FBefore);
  if aSource.HasAfter then
    After.Assign(aSource.FAfter);
  FInline:=aSource.FInline;
  FInlineColumn:=aSource.FInlineColumn;
end;


procedure TYAMLComments.Clear;

begin
  FreeAndNil(FBefore);
  FreeAndNil(FAfter);
  FInline:='';
  FInlineColumn:=0;
end;


function TYAMLComments.IsEmpty: Boolean;

begin
  Result:=(FInline='') and not (HasBefore or HasAfter);
end;


function TYAMLComments.HasBefore: Boolean;

begin
  Result:=Assigned(FBefore) and (FBefore.Count>0);
end;


function TYAMLComments.HasAfter: Boolean;

begin
  Result:=Assigned(FAfter) and (FAfter.Count>0);
end;


{ TYAMLData }

function TYAMLData.GetComments: TYAMLComments;

begin
  if FComments=Nil then
    FComments:=TYAMLComments.Create;
  Result:=FComments;
end;


procedure TYAMLData.SetAnchor(const aValue: TYAMLString);

begin
  if allowAnchor then
    FAnchor:=aValue;
end;


procedure TYAMLData.SetTag(const aValue: TYAMLString);

begin
  if allowTag then
    FTag:=aValue;
end;


destructor TYAMLData.Destroy;

begin
  FreeAndNil(FComments);
  inherited Destroy;
end;


function TYAMLData.HasComments: Boolean;

begin
  Result:=Assigned(FComments) and not FComments.IsEmpty;
end;


function TYAMLData.GetAsBoolean: Boolean;

begin
  Raise EYAML.CreateFmt(SErrIsNotA,[ClassName,'boolean']);
  Result:=False; // Avoid compiler warning;
end;


function TYAMLData.GetAsDouble: Double;

begin
  Raise EYAML.CreateFmt(SErrIsNotA,[ClassName,'double']);
  Result:=0.0; // Avoid compiler warning;
end;


function TYAMLData.GetAsInt64: Int64;

begin
  Raise EYAML.CreateFmt(SErrIsNotA,[ClassName,'int64']);
  Result:=0; // Avoid compiler warning;
end;


function TYAMLData.GetAsInteger: Integer;

begin
  Raise EYAML.CreateFmt(SErrIsNotA,[ClassName,'integer']);
  Result:=0; // Avoid compiler warning;
end;


function TYAMLData.GetAsString: TYAMLString;

begin
  Raise EYAML.CreateFmt(SErrIsNotA,[ClassName,'TYAMLString']);
  Result:=''; // Avoid compiler warning;
end;


function TYAMLData.GetAsDateTime: TDateTime;

begin
  Raise EYAML.CreateFmt(SErrIsNotA,[ClassName,'TDateTime']);
  Result:=0; // Avoid compiler warning
end;


function TYAMLData.GetIsNull: Boolean;

begin
  Result:=False;
end;


function TYAMLData.GetItem(aIndex : Integer): TYAMLData;

begin
  Raise EListError.CreateFmt(SErrIndexOutOfBounds ,[aIndex]);
  Result:=Nil; // Avoid compiler warning
end;


function TYAMLData.GetItemCount: Integer;

begin
  Result:=0;
end;


class function TYAMLData.allowAnchor: Boolean;

begin
  Result:=True;
end;


class function TYAMLData.allowTag: Boolean;

begin
  Result:=True;
end;


class function TYAMLData.DefaultTag: TYAMLString;

begin
  Result:='';
end;


constructor TYAMLData.Create();

begin
  if AllowTag then
    FTag:=DefaultTag;
end;


constructor TYAMLData.Create(const aAnchor: TYAMLString; const aTag: TYAMLString);

begin
  Create;
  if allowAnchor then
    FAnchor:=aAnchor;
  if allowTag then
    FTag:=aTag;
end;


function TYAMLData.Equals(aData: TYAMLData; aStrict: Boolean): Boolean;

begin
  Result:=(aData.Anchor=Anchor) and (aData.Tag=Tag);
  if aStrict then; // Avoid compiler warning
end;

{ TYAMLTagData }

function TYAMLTagData.Clone: TYAMLData;

begin
  Result:=TYAMLTagData(Self.ClassType).Create('',Self.Tag);
  TYAMLTagData(Result).Data:=Self.Data;
end;


function TYAMLTagData.GetEnumerator: TYAMLEnumerator;

begin
  Result:=TYAMLTagDataEnumerator.Create(Self);
end;


{ TYAMLTagData.TYAMLTagDataEnumerator }

destructor TYAMLTagData.TYAMLTagDataEnumerator.Destroy;

begin
  MoveNext; // Make sure value is in old
  FOld.FValue:=nil;
  FreeAndNil(FOld);
end;


function TYAMLTagData.TYAMLTagDataEnumerator.GetCurrent: TYAMLMapItem;

begin
  Result:=FOld;
end;


function TYAMLTagData.TYAMLTagDataEnumerator.MoveNext: Boolean;

begin
  Result:=Assigned(FCurrent);
  if Result then
    begin
    FOld:=FCurrent;
    FCurrent:=Nil;
    end;
end;


constructor TYAMLTagData.TYAMLTagDataEnumerator.Create(aScalar: TYAMLTagData);

begin
  FCurrent:=TYAMLMapItem.Create(TYAMLScalar.Create('',yttCustom,yskPlain),aScalar);
end;


{ TYAMLScalar }

function TYAMLScalar.ImplicitType: TYAMLTagType;

var
  lCore : TYAMLString;

begin
  if FYAML11 then
    Result:=YAML11ScalarType(Value,lCore)
  else
    Result:=YAMLCoreScalarType(Value);
end;


function TYAMLScalar.CoreValue: TYAMLString;

begin
  if FYAML11 then
    YAML11ScalarType(Value,Result)
  else
    Result:=Value;
end;


function TYAMLScalar.GetAsBoolean: Boolean;

var
  V : TYAMLString;

begin
  V:=CoreValue;
  if not TryYAMLStrToBool(V,Result) then
    Result:=StrToBool(V);
end;


function TYAMLScalar.GetAsDouble: Double;

var
  V : TYAMLString;

begin
  V:=CoreValue;
  if not TryYAMLStrToFloat(V,Result) then
    Result:=StrToFloat(V,YAMLFormatSettings);
end;


function IsYAMLIntegerNotation(const aValue : TYAMLString) : Boolean;
// True if the text is a YAML integer (decimal, 0x or 0o), irrespective of its size.

var
  I : Integer;

begin
  Result:=False;
  if (Length(aValue)>2) and (aValue[1]='0') and (aValue[2] in ['x','o']) then
    Exit(True);
  I:=1;
  if (aValue<>'') and (aValue[1] in ['+','-']) then
    Inc(I);
  if I>Length(aValue) then
    Exit;
  Result:=True;
  While Result and (I<=Length(aValue)) do
    begin
    Result:=aValue[I] in ['0'..'9'];
    Inc(I);
    end;
end;


function TYAMLScalar.GetAsInt64: Int64;

var
  V : TYAMLString;

begin
  V:=CoreValue;
  if not TryYAMLStrToInt64(V,Result) then
    begin
    if IsYAMLIntegerNotation(V) then
      Raise EConvertError.CreateFmt(SErrIntegerOutOfRange,[Value]);
    Result:=StrToInt64(V);
    end;
end;


function TYAMLScalar.GetAsInteger: Integer;

var
  I : Int64;
  V : TYAMLString;

begin
  V:=CoreValue;
  if TryYAMLStrToInt64(V,I) then
    begin
    if (I>=Low(Integer)) and (I<=High(Integer)) then
      Result:=I
    else
      Raise EConvertError.CreateFmt(SErrIntegerOutOfRange,[Value]);
    end
  else if IsYAMLIntegerNotation(V) then
    Raise EConvertError.CreateFmt(SErrIntegerOutOfRange,[Value])
  else
    Result:=StrToInt(V);
end;


procedure TYAMLScalar.SetValue(const aValue: TYAMLString);

var
  lType : TYAMLTagType;

begin
  FValue:=aValue;
  FSourceText:='';
  // A core non-string tag that was resolved implicitly must follow the value.
  if (not TagExplicit) and (Tag<>'') then
    if (Tag=YAMLTagNames[yttInteger]) or (Tag=YAMLTagNames[yttFloat]) or (Tag=YAMLTagNames[yttBoolean])
       or (Tag=YAMLTagNames[yttNull]) or (Tag=YAMLTagNames[yttTimeStamp]) then
      begin
      lType:=ImplicitType;
      // YAMLCoreScalarType never returns a timestamp: a timestamp stays unless the value is another core type.
      if (Tag<>YAMLTagNames[lType]) and ((Tag<>YAMLTagNames[yttTimeStamp]) or (lType<>yttString)) then
        Tag:=YAMLTagNames[lType];
      end;
end;


procedure TYAMLScalar.SetKind(const aValue: TYAMLScalarKind);

begin
  if FKind=aValue then
    exit;
  FKind:=aValue;
  FSourceText:='';
end;


function TYAMLScalar.GetAsString: TYAMLString;

begin
  Result:=Value;
end;


function TYAMLScalar.GetIsNull: Boolean;

begin
  Result:=(Tag=YAMLTagNames[yttNull]);
end;


function TYAMLScalar.GetAsDateTime: TDateTime;

begin
  Result:=ISO8601ToDate(Value);
end;


constructor TYAMLScalar.Create(const aValue: TYAMLString; const aTag: TYAMLTagType; aKind: TYAMLScalarKind);

begin
  Inherited Create('',YAMLTagNames[aTag]);
  FValue:=aValue;
  FKind:=aKind;
end;


constructor TYAMLScalar.Create(aValue: Integer; aStyle: TYAMLScalarKind);

begin
  Create(IntToStr(aValue),yttInteger,aStyle);
end;


constructor TYAMLScalar.Create(aValue: Double; aStyle: TYAMLScalarKind);

begin
  if IsNan(aValue) then
    Create('.nan',yttFloat,aStyle)
  else if IsInfinite(aValue) then
    begin
    if aValue>0 then
      Create('.inf',yttFloat,aStyle)
    else
      Create('-.inf',yttFloat,aStyle);
    end
  else
    Create(FloatToStr(aValue,YAMLFormatSettings),yttFloat,aStyle);
end;


constructor TYAMLScalar.Create(aValue: Int64; aStyle: TYAMLScalarKind);

begin
  Create(IntToStr(aValue),yttInteger,aStyle);
end;


constructor TYAMLScalar.Create(aValue: Boolean; aStyle: TYAMLScalarKind);

const
  BoolStrs : Array[Boolean] of TYAMLString = ('false','true');

begin
  Create(BoolStrs[aValue],yttBoolean,aStyle);
end;


constructor TYAMLScalar.CreateDateTime(aValue: TDateTime; aStyle: TYAMLScalarKind);

begin
  Create(DateToISO8601(aValue),yttTimeStamp,AStyle)
end;


constructor TYAMLScalar.Create(aStyle: TYAMLScalarKind);

begin
  Create('',yttNull,aStyle);
end;


function TYAMLScalar.Clone: TYAMLData;

var
  aScalar : TYAMLScalar absolute result;

begin
  Result:=TYAMLDataClass(Self.ClassType).Create('',Self.Tag);
  Result.TagExplicit:=Self.TagExplicit;
  aScalar.FValue:=Self.FValue;
  aScalar.FKind:=Self.FKind;
  aScalar.FSourceText:=Self.FSourceText;
  aScalar.FSourceIndent:=Self.FSourceIndent;
  aScalar.FYAML11:=Self.FYAML11;
end;


function TYAMLScalar.GetEnumerator: TYAMLEnumerator;

begin
  Result:=TYAMLScalarEnumerator.Create(Self);
end;


function TYAMLScalar.Equals(aData: TYAMLData; aStrict: Boolean): Boolean;

begin
  if aStrict then
    Result:=inherited Equals(aData, aStrict)
  else
    Result:=True;
  Result:=Result and (aData is TYAMLScalar) and (FValue=TYAMLScalar(aData).FValue)
end;


{ TYAMLScalar.TYAMLScalarEnumerator }

destructor TYAMLScalar.TYAMLScalarEnumerator.Destroy;

begin
  MoveNext; // Make sure value is in old
  FOld.FValue:=nil;
  FreeAndNil(FOld);
end;


function TYAMLScalar.TYAMLScalarEnumerator.GetCurrent: TYAMLMapItem;

begin
  Result:=FOld;
end;


function TYAMLScalar.TYAMLScalarEnumerator.MoveNext: Boolean;

begin
  Result:=Assigned(FCurrent);
  if Result then
    begin
    FOld:=FCurrent;
    FCurrent:=Nil;
    end;
end;


constructor TYAMLScalar.TYAMLScalarEnumerator.Create(aScalar: TYAMLScalar);

begin
  FCurrent:=TYAMLMapItem.Create(TYAMLScalar.Create('',yttCustom,yskPlain),aScalar);
end;


{ TYAMLDataList }

function TYAMLDataList.GetItem(aIndex: Integer): TYAMLData;

begin
  Result:=TYAMLData(FList[aIndex]);
end;


function TYAMLDataList.GetItemCount: Integer;

begin
  Result:=FList.Count;
end;


function TYAMLDataList.Equals(aData: TYAMLData; aStrict: Boolean): Boolean;

var
  aList : TYAMLDataList absolute aData;
  I : Integer;

begin
  Result:=(aData=Self);
  if Result then exit;
  Result:=Inherited Equals(aData,aStrict);
  if not Result then exit;
  Result:=(aData.ClassType=Self.ClassType);
  if not Result then exit;
  Result:=(aList.Count=Self.Count);
  if not Result then exit;
  I:=0;
  While Result and (I<Count) do
    begin
    Result:=Items[i].Equals(aList.Items[i],aStrict);
    Inc(I);
    end;
end;

function TYAMLDataList.Extract(aIndex: Integer): TYAMLData;

begin
  Result:=TYAMLData(FList.Extract(FList[aIndex]));
end;


procedure TYAMLDataList.Delete(aIndex: Integer);

begin
  FList.Delete(aIndex);
end;


constructor TYAMLDataList.Create;

begin
  inherited Create;
  FList:=TFPObjectList.Create(True);
end;


destructor TYAMLDataList.destroy;

begin
  FreeAndNil(FList);
  Inherited;
end;


function TYAMLDataList.Clone: TYAMLData;

var
  aList : TYAMLDataList absolute Result;
  I : Integer;

begin
  Result:=TYAMLDataClass(Self.ClassType).Create('',Self.Tag);
  Result.TagExplicit:=Self.TagExplicit;
  For I:=0 to Count-1 do
    aList.Add(GetItem(I).Clone);
end;


function TYAMLDataList.GetEnumerator: TYAMLEnumerator;

begin
  Result:=TYAMLListEnumerator.Create(Self);
end;


function TYAMLDataList.Add(aData: TYAMLData): TYAMLData;

begin
  Result:=aData;
  FList.Add(Result);
end;


function TYAMLDataList.Add(const aData: TYAMLString): TYAMLData;

begin
  Result:=Add(TYamlScalar.Create(aData))
end;


function TYAMLDataList.Add(aData: Integer): TYAMLData;

begin
  Result:=Add(TYamlScalar.Create(aData))
end;


function TYAMLDataList.Add(aData: Double): TYAMLData;

begin
  Result:=Add(TYamlScalar.Create(aData))
end;


function TYAMLDataList.Add(aData: Boolean): TYAMLData;

begin
  Result:=Add(TYamlScalar.Create(aData))
end;


function TYAMLDataList.Add(aData: Int64): TYAMLData;

begin
  Result:=Add(TYamlScalar.Create(aData))
end;


{ TYAMLDataList.TYAMLListEnumerator }

function TYAMLDataList.TYAMLListEnumerator.GetCurrent: TYAMLMapItem;

begin
  FItem.FValue:=FList.Items[FIndex];
  Result:=FItem;
end;


function TYAMLDataList.TYAMLListEnumerator.MoveNext: Boolean;

begin
  Inc(FIndex);
  Result:=(FIndex<FList.Count)
end;


constructor TYAMLDataList.TYAMLListEnumerator.Create(aList: TYAMLDataList);

begin
  Findex:=-1;
  FList:=aList;
  FKey:=TYAMLScalar.Create('',yttCustom,yskPlain);
  FItem:=TYAMLMapItem.Create(FKey,Nil);
end;


destructor TYAMLDataList.TYAMLListEnumerator.destroy;

begin
  FItem.FValue:=Nil;
  FKey:=Nil;
  FreeAndNil(FItem); // will free ey
  inherited destroy;
end;

{ TYAMLSequence }

class function TYAMLSequence.DefaultTag: TYAMLString;

begin
  Result:=YAMLTagNames[yttSequence];
end;


constructor TYAMLSequence.Create;

begin
  inherited Create;
  FSourceIndent:=-1;
end;


function TYAMLSequence.Clone: TYAMLData;

begin
  Result:=inherited Clone;
  TYAMLSequence(Result).Kind:=Self.Kind;
  TYAMLSequence(Result).SourceIndent:=Self.SourceIndent;
end;


{ TYAMLMapping }

function TYAMLMapping.GetMapping(aIndex : Integer): TYAMLMapItem;

begin
  Result:=TYAMLMapItem(FList[aIndex]);
end;


function TYAMLMapping.GetIsMergeKey(aIndex : Integer): Boolean;

begin
  Result:=Mapping[aIndex].IsMergeKey;
end;


function TYAMLMapping.GetMerged(aIndex : Integer): Boolean;

begin
  Result:=Mapping[aIndex].Merged;
end;


class function TYAMLMapping.IsMergeKeyData(aKey: TYAMLData): Boolean;

begin
  Result:=(aKey is TYAMLScalar) and (TYAMLScalar(aKey).Value='<<') and
          ((aKey.Tag=YAMLMergeTag) or ((not aKey.TagExplicit) and (TYAMLScalar(aKey).Kind=yskPlain)));
end;


function TYAMLMapping.ResolveMergeKeys(out aNode: TYAMLData; out aError: TYAMLMergeError): Boolean;

var
  lMergeIdx,I,J,lPos : Integer;
  lValue : TYAMLData;
  lSources : Array of TYAMLMapping;
  lSource : TYAMLMapping;

begin
  Result:=True;
  aNode:=Nil;
  aError:=ymeNone;
  lMergeIdx:=-1;
  For I:=0 to Count-1 do
    if (not Mapping[I].Merged) and IsMergeKeyData(Key[I]) then
      begin
      if lMergeIdx<>-1 then
        begin
        aNode:=Key[I];
        aError:=ymeDuplicate;
        Exit(False);
        end;
      lMergeIdx:=I;
      end;
  if lMergeIdx=-1 then
    Exit;
  lValue:=Items[lMergeIdx];
  SetLength(lSources,0);
  if lValue is TYAMLMapping then
    begin
    SetLength(lSources,1);
    lSources[0]:=TYAMLMapping(lValue);
    end
  else if lValue is TYAMLSequence then
    begin
    SetLength(lSources,lValue.Count);
    For I:=0 to lValue.Count-1 do
      if lValue[I] is TYAMLMapping then
        lSources[I]:=TYAMLMapping(lValue[I])
      else
        begin
        aNode:=lValue[I];
        aError:=ymeInvalidItem;
        Exit(False);
        end;
    end
  else
    begin
    aNode:=lValue;
    aError:=ymeInvalidValue;
    Exit(False);
    end;
  Mapping[lMergeIdx].IsMergeKey:=True;
  lPos:=lMergeIdx+1;
  For I:=0 to Length(lSources)-1 do
    begin
    lSource:=lSources[I];
    For J:=0 to lSource.Count-1 do
      if (not lSource.IsMergeKey[J]) and (IndexOfKeyValue(lSource.Key[J])=-1) then
        begin
        FList.Insert(lPos,TYAMLMapItem.Create(lSource.Key[J].Clone,lSource.Items[J].Clone));
        Mapping[lPos].Merged:=True;
        Inc(lPos);
        end;
    end;
end;


function TYAMLMapping.MergeSource(aKey: TYAMLData): TYAMLData;

var
  I,J : Integer;
  lValue : TYAMLData;

  function Search(aMap : TYAMLMapping) : TYAMLData;
  var
    L : Integer;
  begin
    Result:=Nil;
    For L:=0 to aMap.Count-1 do
      if (not aMap.IsMergeKey[L]) and aMap.Key[L].Equals(aKey) then
        Exit(aMap.Items[L]);
  end;

begin
  Result:=Nil;
  For I:=0 to Count-1 do
    if Mapping[I].IsMergeKey then
      begin
      lValue:=Items[I];
      if lValue is TYAMLMapping then
        Result:=Search(TYAMLMapping(lValue))
      else if lValue is TYAMLSequence then
        For J:=0 to lValue.Count-1 do
          if (Result=Nil) and (lValue[J] is TYAMLMapping) then
            Result:=Search(TYAMLMapping(lValue[J]));
      Exit;
      end;
end;


function TYAMLMapping.GetKey(aIndex : Integer): TYAMLData;

begin
  Result:=Mapping[aIndex].Key;
end;


function TYAMLMapping.IndexOfKey(aKey: TYAMLData): Integer;

begin
  Result:=0;
  While (Result<Count) and (Key[Result]<>aKey) do
    Inc(Result);
  if Result>=Count then
    Result:=-1;
end;


function TYAMLMapping.IndexOfKeyValue(aKey: TYAMLData): Integer;

begin
  Result:=IndexOfKey(aKey);
  if Result<>-1 then
    Exit;
  Result:=0;
  While (Result<Count) and not Key[Result].Equals(aKey) do
    Inc(Result);
  if Result>=Count then
    Result:=-1;
end;

function TYAMLMapping.GetByKey(aKey : TYAMLData): TYAMLData;

var
  Idx : Integer;

begin
  Idx:=IndexOfKey(aKey);
  if Idx=-1 then
    Result:=Nil
  else
    Result:=Items[Idx];
end;


function TYAMLMapping.GetByKeyValue(aKey : TYAMLData): TYAMLData;

var
  I : Integer;

begin
  if aKey=nil then
    Exit(Nil);
  Result:=ValueByKey[aKey];
  if Result=Nil then
    For I:=0 to Count-1 do
      if Mapping[i].Key.Equals(aKey) then
        Exit(Mapping[i].Value);
end;


function TYAMLMapping.GetItem(aIndex: Integer): TYAMLData;

begin
  Result:=Mapping[aIndex].Value;
end;


function TYAMLMapping.GetItemCount: Integer;

begin
  Result:=FList.Count;
end;


class function TYAMLMapping.DefaultTag: TYAMLString;
begin
  Result:=YAMLTagNames[yttMap];
end;


constructor TYAMLMapping.Create;

begin
  inherited Create;
  FSourceIndent:=-1;
  FList:=TFPObjectList.Create(True);
end;


destructor TYAMLMapping.destroy;

begin
  FreeAndNil(FList);
  inherited destroy;
end;


procedure TYAMLMapping.Add(aKey, aValue: TYAMLData);

var
  lMap : TYAMLMapItem;

begin
  lMap:=TYAMLMapItem.Create(aKey,aValue);
  FList.Add(lMap);
end;


function TYAMLMapping.Equals(aData: TYAMLData; aStrict: Boolean): Boolean;

var
  aMapping : TYAMLMapping absolute aData;
  aValue : TYAMLData;
  I : Integer;

begin
  Result:=(aData=Self);
  if Result then exit;
  if aStrict then
    begin
    Result:=Inherited Equals(aData,aStrict);
    if not Result then
      exit;
    end;
  Result:=(aData.ClassType=Self.ClassType);
  if not Result then
    exit;
  Result:=(aMapping.Count=Self.Count);
  if not Result then
    exit;
  I:=0;
  While Result and (I<Count) do
    begin
    aValue:=aMapping.ValueByKeyValue[Key[i]];
    Result:=Assigned(aValue) and Items[i].Equals(aValue,aStrict);
    Inc(I);
    end;
end;


function TYAMLMapping.GetEnumerator: TYAMLEnumerator;

begin
  Result:=TYAMLMappingEnumerator.Create(Self);
end;


procedure TYAMLMapping.Delete(aIndex: Integer);

begin
  FList.Delete(aIndex);
end;


procedure TYAMLMapping.Delete(aKey: TYAMLData);

var
  Idx : Integer;

begin
  Idx:=IndexOfKeyValue(aKey);
  if (Idx<>-1) then
    FList.Delete(Idx);
end;


procedure TYAMLMapping.Delete(const aKey: TYAMLString);

var
  lKey : TYAMLScalar;

begin
  lKey:=TYAMLScalar.Create(aKey);
  try
    Delete(lKey);
  finally
    lKey.Free;
  end;
end;


function TYAMLMapping.Extract(aIndex: Integer): TYAMLData;

var
  M : TYAMLMapItem;
begin
  Result:=Nil;
  M:=Mapping[aIndex];
  M:=TYAMLMapItem(FList.Extract(M));
  if Assigned(M) then
    begin
    Result:=M.Value;
    M.Fvalue:=Nil;
    M.Free;
    end;
end;


function TYAMLMapping.Extract(aKey: TYAMLData): TYAMLData;

var
  Idx : Integer;
begin
  Idx:=IndexOfKeyValue(aKey);
  If Idx=-1 then
    Result:=Nil
  else
    Result:=Extract(Idx);
end;


function TYAMLMapping.Extract(const aKey: TYAMLString): TYAMLData;

var
  lKey : TYAMLScalar;

begin
  lKey:=TYAMLScalar.Create(aKey);
  try
    Result:=Extract(lKey);
  finally
    lKey.Free;
  end;
end;


function TYAMLMapping.Keys: TYamlMappingKeyEnumerator;

begin
  Result:=TYAMLMappingKeyEnumerator.Create(Self);
end;


function TYAMLMapping.Clone: TYAMLData;

var
  I : Integer;
  lKey,lValue : TYAMLData;
  aMap : TYAMLMapping absolute Result;

begin
  Result:=TYAMLDataClass(Self.ClassType).Create('',Self.tag);
  Result.TagExplicit:=Self.TagExplicit;
  aMap.Kind:=Self.Kind;
  aMap.SourceIndent:=Self.SourceIndent;
  For I:=0 to Count-1 do
    With Mapping[i] do
      begin
      lKey:=Key.Clone;
      lValue:=Value.Clone;
      aMap.Add(lKey,lValue);
      aMap.Mapping[aMap.Count-1].IsMergeKey:=IsMergeKey;
      aMap.Mapping[aMap.Count-1].Merged:=Merged;
      end;
end;

function TYAMLMapping.IndexOf(const aKey: TYAMLString): Integer;

var
  K : TYAMLData;

begin
  Result:=0;
  While (Result<Count) do
    begin
    K:=Key[Result];
    if (K is TYAMLScalar) and (TYAMLScalar(K).Value=aKey) then
      Exit;
    Inc(Result);
    end;
  Result:=-1;
end;


function TYAMLMapping.Find(const aKey: TYAMLString): TYAMLData;

var
  Idx : Integer;

begin
  Idx:=IndexOf(aKey);
  if Idx=-1 then
    Result:=Nil
  else
    Result:=Items[Idx];
end;


function TYAMLMapping.Add(const aKey: TYAMLString; aData: TYAMLData): TYAMLData;

begin
  Result:=aData;
  Add(TYAMLScalar.Create(aKey),Result);
end;


function TYAMLMapping.Add(const aKey: TYAMLString; const aData: TYAMLString): TYAMLData;

begin
  Result:=TYAMLScalar.Create(aData);
  Add(TYAMLScalar.Create(aKey),Result);
end;


function TYAMLMapping.Add(const aKey: TYAMLString; aData: Integer): TYAMLData;

begin
  Result:=TYAMLScalar.Create(aData);
  Add(TYAMLScalar.Create(aKey),Result);
end;


function TYAMLMapping.Add(const aKey: TYAMLString; aData: Double): TYAMLData;

begin
  Result:=TYAMLScalar.Create(aData);
  Add(TYAMLScalar.Create(aKey),Result);
end;


function TYAMLMapping.Add(const aKey: TYAMLString; aData: Boolean): TYAMLData;

begin
  Result:=TYAMLScalar.Create(aData);
  Add(TYAMLScalar.Create(aKey),Result);
end;


function TYAMLMapping.Add(const aKey: TYAMLString; aData: Int64): TYAMLData;

begin
  Result:=TYAMLScalar.Create(aData);
  Add(TYAMLScalar.Create(aKey),Result);
end;

{ TYAMLMapping.TYAMLMappingtEnumerator }

function TYAMLMapping.TYAMLMappingEnumerator.GetCurrent: TYAMLMapItem;

begin
  Result:=FList.Mapping[FIndex];
end;


function TYAMLMapping.TYAMLMappingEnumerator.MoveNext: Boolean;

begin
  Inc(FIndex);
  Result:=FIndex<FList.Count;
end;


constructor TYAMLMapping.TYAMLMappingEnumerator.Create(aList: TYAMLMapping);

begin
  FIndex:=-1;
  FList:=aList;
end;

{ TYAMLMapping.TYAMLMappingKeyEnumerator }

function TYAMLMapping.TYAMLMappingKeyEnumerator.GetCurrent: TYAMLData;

begin
  Result:=FList.Mapping[FIndex].Key;
end;


function TYAMLMapping.TYAMLMappingKeyEnumerator.MoveNext: Boolean;

begin
  Inc(FIndex);
  Result:=FIndex<FList.Count;
end;


constructor TYAMLMapping.TYAMLMappingKeyEnumerator.Create(aList: TYAMLMapping);

begin
  FIndex:=-1;
  FList:=aList;
end;


function TYAMLMapping.TYAMLMappingKeyEnumerator.GetEnumerator: TYAMLMappingKeyEnumerator;

begin
  Result:=Self;
end;


{ TYAMLGlobalDataList }

class function TYAMLGlobalDataList.allowAnchor: Boolean;

begin
  Result:=False;
end;


class function TYAMLGlobalDataList.allowTag: Boolean;

begin
  Result:=False;
end;

{ TYAMLDocument }

function TYAMLDocument.Clone: TYAMLData;

begin
  Result:=inherited Clone;
  TYAMLDocument(Result).Version:=Self.Version;
  TYAMLDocument(Result).TagDirectives:=Copy(Self.TagDirectives);
  TYAMLDocument(Result).ReservedDirectives:=Copy(Self.ReservedDirectives);
  TYAMLDocument(Result).ExplicitStart:=Self.ExplicitStart;
  TYAMLDocument(Result).ExplicitEnd:=Self.ExplicitEnd;
end;


{ TYAMLMapping.TMapItem }

constructor TYAMLMapItem.Create(aKey, aValue: TYAMLData);

begin
  FKey:=aKey;
  FValue:=aValue;
end;


destructor TYAMLMapItem.destroy;

begin
  FreeAndNil(FKey);
  FreeAndNil(FValue);
  inherited destroy;
end;


{ TYAMLStream }

function TYAMLStream.Clone: TYAMLData;

begin
  Result:=inherited Clone;
  TYAMLStream(Result).ByteOrderMark:=Self.ByteOrderMark;
  TYAMLStream(Result).LineBreak:=Self.LineBreak;
end;


function TYAMLStream.GetDocument(aIndex: Integer): TYAMLDocument;

var
  lDocs : TYAMLDocumentArray;

begin
  lDocs:=GetDocuments;
  if (aIndex<0) or (aIndex>=Length(lDocs)) then
    Raise EListError.CreateFmt(SErrIndexOutOfBounds,[aIndex]);
  Result:=lDocs[aIndex];
end;


function TYAMLStream.GetDocuments: TYAMLDocumentArray;

var
  I, lCount : Integer;

begin
  Result:=[];
  SetLength(Result,GetDocumentCount);
  lCount:=0;
  I:=0;
  While (I<Count) do
    begin
    If (Items[i] is TYAMLDocument) then
      begin
      Result[lCount]:=TYAMLDocument(Items[i]);
      inc(lCount);
      end;
    Inc(I);
    end;
end;


function TYAMLStream.GetDocumentCount: Integer;

var
  I : Integer;

begin
  Result:=0;
  for I:=0 to Count-1 do
    If Items[i] is TYAMLDocument then
      Inc(Result);
end;


initialization
  YAMLFormatSettings:=DefaultFormatSettings;
  YAMLFormatSettings.DecimalSeparator:='.';
end.

