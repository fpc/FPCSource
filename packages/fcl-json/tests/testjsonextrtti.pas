unit testjsonextrtti;

{$mode objfpc}{$H+}
{$modeswitch prefixedattributes}
{$modeswitch advancedrecords}

interface

uses
  Classes, SysUtils, DateUtils, Variants, fpcunit, testregistry, typinfo, Rtti, contnrs, fpjson, fpjsonrtti, fpjsonextrtti;

{$RTTI EXPLICIT PROPERTIES([vcPrivate,vcProtected,vcPublic,vcPublished]) FIELDS([vcPrivate,vcProtected,vcPublic,vcPublished])}

type
  TExtColor = (ecRed, ecGreen, ecBlue);
  TExtColors = set of TExtColor;
  TBigRange = 0..63;
  TBigSet = set of TBigRange;
  TPercent = 1..100;
  TShort10 = String[10];
  TIntArray = array of Integer;
  TStrArray = array of String;
  TIntMatrix = array of TIntArray;
  TRow = 0..1;
  TCol = 0..2;
  TStatic1 = array[1..4] of Integer;
  TStatic2 = array[TRow,TCol] of Word;
  TColorArray = array[TExtColor] of Byte;

  TExtPoint = record
    X, Y : Integer;
  end;

  TExtLine = record
    A, B : TExtPoint;
    Name : String;
    Tags : TStrArray;
  end;

  TPackedRec = packed record
    B : Byte;
    I : Int64;
    W : Word;
  end;

  TPointArray = array of TExtPoint;
  TStaticPoints = array[0..1] of TExtPoint;

  TAttrRec = record
    [JSONName('nm')]
    Name : String;
    [JSONExclude]
    Secret : Integer;
    Value : Integer;
  end;

  TPlainVisRec = record
  private
    FHidden : Integer;
  public
    Shown : Integer;
  end;

  [JSONMembers([jmkFields],[vcPrivate,vcPublic])]
  TVisRec = record
  private
    FHidden : Integer;
  public
    Shown : Integer;
  end;

  TExtProc = procedure;

{$PUSH}{$INTERFACES CORBA}
  ICorbaExt = interface
  end;
{$POP}

  TOldObject = object
    X : Integer;
  end;

  { TExtItem }

  TExtItem = class(TPersistent)
  private
    FName : String;
    FValue : Integer;
  published
    property Name : String read FName write FName;
    property Value : Integer read FValue write FValue;
  end;
  TItemArray = array of TExtItem;

  { TAllFields }

  [JSONMembers([jmkFields],[vcPublic])]
  TAllFields = class(TPersistent)
  public
    ShortIntV : ShortInt;
    ByteV : Byte;
    SmallIntV : SmallInt;
    WordV : Word;
    LongIntV : LongInt;
    LongWordV : LongWord;
    PercentV : TPercent;
    Int64V : Int64;
    QWordV : QWord;
    BoolV : Boolean;
    ByteBoolV : ByteBool;
    WordBoolV : WordBool;
    LongBoolV : LongBool;
    Bool16V : Boolean16;
    Bool32V : Boolean32;
    Bool64V : Boolean64;
    ColorV : TExtColor;
    ColorsV : TExtColors;
    BigSetV : TBigSet;
    AnsiCharV : AnsiChar;
    WideCharV : WideChar;
    UnicodeCharV : UnicodeChar;
    SingleV : Single;
    DoubleV : Double;
    ExtendedV : Extended;
    CompV : Comp;
    CurrencyV : Currency;
    DateTimeV : TDateTime;
    DateV : TDate;
    TimeV : TTime;
    ShortV : TShort10;
    AnsiV : AnsiString;
    UTF8V : UTF8String;
    RawV : RawByteString;
    UnicodeV : UnicodeString;
    WideV : WideString;
    VariantV : Variant;
    ItemV : TExtItem;
    ClassRefV : TPersistentClass;
    IntArrayV : TIntArray;
    StrArrayV : TStrArray;
    PointArrayV : TPointArray;
    ObjArrayV : TItemArray;
    MatrixV : TIntMatrix;
    Static1V : TStatic1;
    Static2V : TStatic2;
    ColorArrayV : TColorArray;
    StaticPointsV : TStaticPoints;
    PointV : TExtPoint;
    LineV : TExtLine;
    PackedV : TPackedRec;
    // Creates ItemV
    constructor Create;
    // Frees ItemV and the items of ObjArrayV
    destructor Destroy; override;
  end;

  { TAllProps }

  TAllProps = class(TPersistent)
  private
    FShortIntV : ShortInt;
    FByteV : Byte;
    FSmallIntV : SmallInt;
    FWordV : Word;
    FLongIntV : LongInt;
    FLongWordV : LongWord;
    FPercentV : TPercent;
    FInt64V : Int64;
    FQWordV : QWord;
    FBoolV : Boolean;
    FByteBoolV : ByteBool;
    FWordBoolV : WordBool;
    FLongBoolV : LongBool;
    FBool16V : Boolean16;
    FBool32V : Boolean32;
    FBool64V : Boolean64;
    FColorV : TExtColor;
    FColorsV : TExtColors;
    FBigSetV : TBigSet;
    FAnsiCharV : AnsiChar;
    FWideCharV : WideChar;
    FUnicodeCharV : UnicodeChar;
    FSingleV : Single;
    FDoubleV : Double;
    FExtendedV : Extended;
    FCompV : Comp;
    FCurrencyV : Currency;
    FDateTimeV : TDateTime;
    FDateV : TDate;
    FTimeV : TTime;
    FShortV : TShort10;
    FAnsiV : AnsiString;
    FUTF8V : UTF8String;
    FRawV : RawByteString;
    FUnicodeV : UnicodeString;
    FWideV : WideString;
    FVariantV : Variant;
    FItemV : TExtItem;
    FClassRefV : TPersistentClass;
    FIntArrayV : TIntArray;
    FStrArrayV : TStrArray;
    FPointArrayV : TPointArray;
    FObjArrayV : TItemArray;
    FMatrixV : TIntMatrix;
    FStatic1V : TStatic1;
    FStatic2V : TStatic2;
    FColorArrayV : TColorArray;
    FStaticPointsV : TStaticPoints;
    FPointV : TExtPoint;
    FLineV : TExtLine;
    FPackedV : TPackedRec;
    function GetLongWord: LongWord;
    procedure SetLongWord(aValue: LongWord);
  public
    // Creates ItemV
    constructor Create;
    // Frees ItemV and the items of ObjArrayV
    destructor Destroy; override;
    property ShortIntV : ShortInt read FShortIntV write FShortIntV;
    property ByteV : Byte read FByteV write FByteV;
    property SmallIntV : SmallInt read FSmallIntV write FSmallIntV;
    property WordV : Word read FWordV write FWordV;
    property LongIntV : LongInt read FLongIntV write FLongIntV;
    property LongWordV : LongWord read GetLongWord write SetLongWord;
    property PercentV : TPercent read FPercentV write FPercentV;
    property Int64V : Int64 read FInt64V write FInt64V;
    property QWordV : QWord read FQWordV write FQWordV;
    property BoolV : Boolean read FBoolV write FBoolV;
    property ByteBoolV : ByteBool read FByteBoolV write FByteBoolV;
    property WordBoolV : WordBool read FWordBoolV write FWordBoolV;
    property LongBoolV : LongBool read FLongBoolV write FLongBoolV;
    property Bool16V : Boolean16 read FBool16V write FBool16V;
    property Bool32V : Boolean32 read FBool32V write FBool32V;
    property Bool64V : Boolean64 read FBool64V write FBool64V;
    property ColorV : TExtColor read FColorV write FColorV;
    property ColorsV : TExtColors read FColorsV write FColorsV;
    property BigSetV : TBigSet read FBigSetV write FBigSetV;
    property AnsiCharV : AnsiChar read FAnsiCharV write FAnsiCharV;
    property WideCharV : WideChar read FWideCharV write FWideCharV;
    property UnicodeCharV : UnicodeChar read FUnicodeCharV write FUnicodeCharV;
    property SingleV : Single read FSingleV write FSingleV;
    property DoubleV : Double read FDoubleV write FDoubleV;
    property ExtendedV : Extended read FExtendedV write FExtendedV;
    property CompV : Comp read FCompV write FCompV;
    property CurrencyV : Currency read FCurrencyV write FCurrencyV;
    property DateTimeV : TDateTime read FDateTimeV write FDateTimeV;
    property DateV : TDate read FDateV write FDateV;
    property TimeV : TTime read FTimeV write FTimeV;
    property ShortV : TShort10 read FShortV write FShortV;
    property AnsiV : AnsiString read FAnsiV write FAnsiV;
    property UTF8V : UTF8String read FUTF8V write FUTF8V;
    property RawV : RawByteString read FRawV write FRawV;
    property UnicodeV : UnicodeString read FUnicodeV write FUnicodeV;
    property WideV : WideString read FWideV write FWideV;
    property VariantV : Variant read FVariantV write FVariantV;
    property ItemV : TExtItem read FItemV write FItemV;
    property ClassRefV : TPersistentClass read FClassRefV write FClassRefV;
    property IntArrayV : TIntArray read FIntArrayV write FIntArrayV;
    property StrArrayV : TStrArray read FStrArrayV write FStrArrayV;
    property PointArrayV : TPointArray read FPointArrayV write FPointArrayV;
    property ObjArrayV : TItemArray read FObjArrayV write FObjArrayV;
    property MatrixV : TIntMatrix read FMatrixV write FMatrixV;
    property Static1V : TStatic1 read FStatic1V write FStatic1V;
    property Static2V : TStatic2 read FStatic2V write FStatic2V;
    property ColorArrayV : TColorArray read FColorArrayV write FColorArrayV;
    property StaticPointsV : TStaticPoints read FStaticPointsV write FStaticPointsV;
    property PointV : TExtPoint read FPointV write FPointV;
    property LineV : TExtLine read FLineV write FLineV;
    property PackedV : TPackedRec read FPackedV write FPackedV;
  end;

  { TMethodRecord }

  TMethodRecord = class(TPersistent)
  private
    FLineV : TExtLine;
    function GetLine: TExtLine;
    procedure SetLine(const aValue: TExtLine);
  public
    property LineV : TExtLine read GetLine write SetLine;
  end;

  { TMethodStatic }

  TMethodStatic = class(TPersistent)
  private
    FStatic1V : TStatic1;
    function GetStatic1: TStatic1;
    procedure SetStatic1(const aValue: TStatic1);
  public
    property Static1V : TStatic1 read GetStatic1 write SetStatic1;
  end;

  { TMethodClassRef }

  TMethodClassRef = class(TPersistent)
  private
    FClassRefV : TPersistentClass;
    function GetClassRef: TPersistentClass;
    procedure SetClassRef(aValue: TPersistentClass);
  public
    property ClassRefV : TPersistentClass read GetClassRef write SetClassRef;
  end;

  { TMethodSet }

  TMethodSet = class(TPersistent)
  private
    FBigSetV : TBigSet;
    function GetBigSet: TBigSet;
    procedure SetBigSet(const aValue: TBigSet);
  public
    property BigSetV : TBigSet read GetBigSet write SetBigSet;
  end;

  { TExtChild }

  TExtChild = class(TComponent)
  private
    FNum : Integer;
  published
    property Num : Integer read FNum write FNum;
  end;

  { TExtCollItem }

  TExtCollItem = class(TCollectionItem)
  private
    FName : String;
  published
    property Name : String read FName write FName;
  end;

  { TObjHolder }

  [JSONMembers([jmkFields],[vcPublic])]
  TObjHolder = class(TComponent)
  public
    Item : TExtItem;
    Existing : TExtItem;
    Strings : TStringList;
    Coll : TCollection;
    List : TObjectList;
    Child : TExtChild;
    // Creates Existing, Strings, Coll, List and Child
    constructor Create(aOwner : TComponent); override;
    // Frees the members
    destructor Destroy; override;
  end;

  { TSkipHolder }

  [JSONMembers([jmkFields],[vcPublic])]
  TSkipHolder = class(TPersistent)
  public
    Num : Integer;
    PointerV : Pointer;
    ProcV : TExtProc;
    MethodV : TNotifyEvent;
    IntfV : IInterface;
    RawIntfV : ICorbaExt;
    ObjectV : TOldObject;
    FileV : File;
  end;

  { TSelectClass }

  TSelectClass = class(TPersistent)
  private
    class var FClassVar : Integer;
  private
    FPrivateField : Integer;
    [JSONInclude]
    FIncludedField : Integer;
    FWriteOnly : Integer;
    FIndexed : Integer;
    function GetIndexed(aIndex : Integer) : Integer;
    function GetIdx(aIndex : Integer) : Integer;
    procedure SetIdx(aIndex : Integer; aValue : Integer);
  protected
    FProtectedField : Integer;
    property ProtectedProp : Integer read FProtectedField write FProtectedField;
    [JSONInclude]
    property IncludedProp : Integer read FIncludedField write FIncludedField;
  public
    PublicField : Integer;
    property PublicProp : Integer read FPrivateField write FPrivateField;
    [JSONExclude]
    property ExcludedProp : Integer read FPrivateField write FPrivateField;
    property ReadOnlyProp : Integer read FPrivateField;
    property WriteOnlyProp : Integer write FWriteOnly;
    property Indexed[aIndex : Integer] : Integer read GetIndexed;
    class property ClassProp : Integer read FClassVar write FClassVar;
    property IndexSpec : Integer index 3 read GetIdx write SetIdx;
  published
    property PublishedProp : Integer read FProtectedField write FProtectedField;
  end;

  { TSelectChild }

  TSelectChild = class(TSelectClass)
  private
    FChildProp : Integer;
  public
    property ChildProp : Integer read FChildProp write FChildProp;
  end;

  { TFieldsClass }

  [JSONMembers([jmkFields],[vcPrivate])]
  TFieldsClass = class(TPersistent)
  private
    FA : Integer;
    FB : String;
  public
    property A : Integer read FA write FA;
  end;

  { TUpperConverter }

  TUpperConverter = class(TJSONPropertyConverter)
  public
    // Upper case value of string property aEntry
    class function StreamValue(aStreamer : TJSONStreamer; aObject : TObject; aEntry : TJSONPropertyMap) : TJSONData; override;
    // Store aData in lower case in string property aEntry
    class procedure DestreamValue(aDestreamer : TJSONDeStreamer; aObject : TObject; aEntry : TJSONPropertyMap; aData : TJSONData); override;
  end;

  { TAttrClass }

  TAttrClass = class(TPersistent)
  private
    FName : String;
    FCount : Integer;
    FWhen : TDateTime;
    FItems : TObjectList;
    FUpper : String;
  public
    // Creates Items
    constructor Create;
    // Frees Items
    destructor Destroy; override;
    [JSONName('nm')]
    property Name : String read FName write FName;
    [JSONDirection(jmdStreamOnly)]
    property Count : Integer read FCount write FCount;
    [JSONDateTimeFormat('yyyymmdd')]
    property When : TDateTime read FWhen write FWhen;
    [JSONItemClass('TExtItem')]
    property Items : TObjectList read FItems;
    [JSONConverter('TUpperConverter')]
    property Upper : String read FUpper write FUpper;
  end;

  { TDupClass }

  TDupClass = class(TPersistent)
  private
    FA : Integer;
  public
    property A : Integer read FA write FA;
    [JSONName('A')]
    property B : Integer read FA write FA;
  end;

  { TEventClass }

  TEventClass = class(TPersistent)
  private
    FProp : Integer;
  public
    [JSONInclude]
    Field : Integer;
    [JSONInclude]
    Obj : TExtItem;
    // Frees Obj
    destructor Destroy; override;
    property Prop : Integer read FProp write FProp;
  end;

  { TTestJSONExtRtti }

  TTestJSONExtRtti = class(TTestCase)
  private
    FStreamer : TJSONExtStreamer;
    FDestreamer : TJSONExtDeStreamer;
    FJSON : TJSONData;
    FEvents : TStrings;
    FHandleProperty : Boolean;
    FContinueProperty : Boolean;
    generic procedure FillValues<T>(aObj : T);
    generic procedure CheckValues<T>(aObj : T);
    generic procedure RoundTrip<T>;
    procedure CheckJSONValues(aJSON : TJSONObject);
    function Stream(aObject : TObject) : TJSONObject;
    procedure Destream(const aJSON : String; aObject : TObject);
    procedure ResetMapping;
    procedure DoGetMemberObject(Sender : TObject; aObject : TObject; aEntry : TJSONPropertyMap; aData : TJSONObject; const aName : TJSONStringType; var aValue : TObject);
    procedure DoGetObject(Sender : TObject; AObject : TObject; Info : PPropInfo; AData : TJSONObject; DataName : TJSONStringType; var AValue : TObject);
    procedure DoStreamProperty(Sender : TObject; AObject : TObject; Info : PPropInfo; var Res : TJSONData);
    procedure DoStreamMember(Sender : TObject; aObject : TObject; aEntry : TJSONPropertyMap; var aResult : TJSONData);
    procedure DoRestoreProperty(Sender : TObject; AObject : TObject; Info : PPropInfo; AValue : TJSONData; var Handled : Boolean);
    procedure DoRestoreMember(Sender : TObject; aObject : TObject; aEntry : TJSONPropertyMap; aValue : TJSONData; var aHandled : Boolean);
    procedure DoPropertyError(Sender : TObject; AObject : TObject; Info : PPropInfo; AValue : TJSONData; Error : Exception; var Continue : Boolean);
    procedure DoMemberError(Sender : TObject; aObject : TObject; aEntry : TJSONPropertyMap; aValue : TJSONData; aError : Exception; var aContinue : Boolean);
    procedure CheckInvoke;
    function StreamPointer(aStreamer : TJSONStreamer; aObject : TObject; aEntry : TJSONPropertyMap) : TJSONData;
    procedure DestreamPointer(aDestreamer : TJSONDeStreamer; aObject : TObject; aEntry : TJSONPropertyMap; aData : TJSONData);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestFieldsRoundTrip;
    procedure TestPropertiesRoundTrip;
    procedure TestFieldsJSON;
    procedure TestPropertiesJSON;
    procedure TestEnumAsInteger;
    procedure TestSetOptions;
    procedure TestDatesAsString;
    procedure TestShortStringTruncated;
    procedure TestUTF8CodePage;
    procedure TestVariantValues;
    procedure TestObjectCreated;
    procedure TestObjectFilledInPlace;
    procedure TestObjectContainers;
    procedure TestFreeReplacedObjects;
    procedure TestUnknownClassName;
    procedure TestStaticArrayLength;
    procedure TestRecordTopLevel;
    procedure TestRecordAttributes;
    procedure TestRecordVisibility;
    procedure TestSkippedKinds;
    procedure TestSkippedKindWithHandler;
    procedure TestUnknownKindMember;
    procedure TestMethodRecord;
    procedure TestMethodStaticArray;
    procedure TestMethodClassRef;
    procedure TestMethodLargeSet;
    procedure TestDefaultSelection;
    procedure TestClassMembersAttribute;
    procedure TestStreamerSelection;
    procedure TestInheritedMembers;
    procedure TestReadOnlyWriteOnly;
    procedure TestIndexSpecifier;
    procedure TestAttributes;
    procedure TestDuplicateName;
    procedure TestStreamEvents;
    procedure TestRestoreEvents;
    procedure TestRestoreHandledByProperty;
    procedure TestErrorEvents;
    procedure TestGetObjectEvents;
    procedure TestNullHandling;
    procedure TestNullClearsMembers;
    procedure TestGlobalMapClass;
    procedure TestGlobalRecordMap;
    procedure TestRegisterRecordMap;
    procedure TestRecordWithoutExtendedMap;
    procedure TestThreads;
  end;

// Unicode text with characters outside ASCII.
function ExpectedUnicode : UnicodeString;
// UTF-8 encoded text with a character outside ASCII.
function ExpectedUTF8 : UTF8String;
// New TExtItem with aName and aValue.
function NewItem(const aName : String; aValue : Integer) : TExtItem;
// Free the items of aArray.
procedure FreeItems(const aArray : TItemArray);

implementation

Const
  ThreadCount = 8;
  ThreadLoops = 200;

type

  { TExtThread }

  TExtThread = class(TThread)
  private
    FError : String;
  public
    // Round trips a TAllFields and a TExtPoint with the global mapping
    procedure Execute; override;
    // Message of the first failure, empty if none
    property Error : String read FError;
  end;

  { TRegisterThread }

  TRegisterThread = class(TThread)
  private
    FError : String;
  public
    // Replaces the maps of TAllFields and TExtPoint while the other threads stream
    procedure Execute; override;
    // Message of the first failure, empty if none
    property Error : String read FError;
  end;


function ExpectedUnicode : UnicodeString;

begin
  Result:=UnicodeString('caf')+UnicodeChar($E9)+' '+UnicodeChar($20AC);
end;


function ExpectedUTF8 : UTF8String;

begin
  Result:=UTF8Encode(UnicodeString('h')+UnicodeChar($E9)+UnicodeString('llo'));
end;


function NewItem(const aName : String; aValue : Integer) : TExtItem;

begin
  Result:=TExtItem.Create;
  Result.Name:=aName;
  Result.Value:=aValue;
end;


procedure FreeItems(const aArray : TItemArray);

Var
  I : Integer;

begin
  For I:=0 to Length(aArray)-1 do
    aArray[I].Free;
end;


{ TExtThread }

procedure TExtThread.Execute;

Var
  I : Integer;
  lStreamer : TJSONExtStreamer;
  lDestreamer : TJSONExtDeStreamer;
  lSource,lTarget : TAllFields;
  lPoint,lBack : TExtPoint;
  lJSON : TJSONObject;

begin
  lStreamer:=TJSONExtStreamer.Create(Nil);
  lDestreamer:=TJSONExtDeStreamer.Create(Nil);
  lStreamer.UseGlobalMapping:=True;
  lDestreamer.UseGlobalMapping:=True;
  lSource:=TAllFields.Create;
  try
    try
      For I:=1 to ThreadLoops do
        begin
        lSource.LongIntV:=I;
        lSource.AnsiV:='t'+IntToStr(I);
        lSource.Static2V[1,2]:=I;
        lJSON:=lStreamer.ObjectToJSON(lSource);
        lTarget:=TAllFields.Create;
        try
          lDestreamer.JSONToObject(lJSON,lTarget);
          if (lTarget.LongIntV<>I) or (lTarget.AnsiV<>'t'+IntToStr(I)) or (lTarget.Static2V[1,2]<>I) then
            begin
            FError:='Object round trip mismatch in loop '+IntToStr(I);
            Exit;
            end;
        finally
          lTarget.Free;
          lJSON.Free;
        end;
        lPoint.X:=I;
        lPoint.Y:=-I;
        lJSON:=lStreamer.specialize StreamRecord<TExtPoint>(lPoint);
        try
          lBack:=Default(TExtPoint);
          lDestreamer.specialize DestreamRecord<TExtPoint>(lJSON,lBack);
          if (lBack.X<>I) or (lBack.Y<>-I) then
            begin
            FError:='Record round trip mismatch in loop '+IntToStr(I);
            Exit;
            end;
        finally
          lJSON.Free;
        end;
        end;
    except
      On E : Exception do
        FError:=E.ClassName+': '+E.Message;
    end;
  finally
    lSource.Free;
    lDestreamer.Free;
    lStreamer.Free;
  end;
end;


{ TRegisterThread }

procedure TRegisterThread.Execute;

Var
  I : Integer;

begin
  try
    For I:=1 to ThreadLoops do
      begin
      JSONMapping.RegisterClassMap(JSONMapping.GetClassMap(TAllFields).Clone);
      JSONMapping.RegisterClassMap(JSONMapping.GetTypeMap(TypeInfo(TExtPoint)).Clone);
      if (I mod 10)=0 then
        JSONMapping.UnregisterType(TypeInfo(TExtPoint));
      end;
  except
    On E : Exception do
      FError:=E.ClassName+': '+E.Message;
  end;
end;


{ TAllFields }

constructor TAllFields.Create;

begin
  inherited Create;
  ItemV:=TExtItem.Create;
end;


destructor TAllFields.Destroy;

begin
  FreeItems(ObjArrayV);
  FreeAndNil(ItemV);
  inherited Destroy;
end;


{ TAllProps }

constructor TAllProps.Create;

begin
  inherited Create;
  FItemV:=TExtItem.Create;
end;


destructor TAllProps.Destroy;

begin
  FreeItems(FObjArrayV);
  FreeAndNil(FItemV);
  inherited Destroy;
end;


function TMethodSet.GetBigSet: TBigSet;

begin
  Result:=FBigSetV;
end;


function TMethodClassRef.GetClassRef: TPersistentClass;

begin
  Result:=FClassRefV;
end;


function TMethodRecord.GetLine: TExtLine;

begin
  Result:=FLineV;
end;


function TAllProps.GetLongWord: LongWord;

begin
  Result:=FLongWordV;
end;


function TMethodStatic.GetStatic1: TStatic1;

begin
  Result:=FStatic1V;
end;


procedure TMethodSet.SetBigSet(const aValue: TBigSet);

begin
  FBigSetV:=aValue;
end;


procedure TMethodClassRef.SetClassRef(aValue: TPersistentClass);

begin
  FClassRefV:=aValue;
end;


procedure TMethodRecord.SetLine(const aValue: TExtLine);

begin
  FLineV:=aValue;
end;


procedure TAllProps.SetLongWord(aValue: LongWord);

begin
  FLongWordV:=aValue;
end;


procedure TMethodStatic.SetStatic1(const aValue: TStatic1);

begin
  FStatic1V:=aValue;
end;


{ TObjHolder }

constructor TObjHolder.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  Existing:=NewItem('old',1);
  Strings:=TStringList.Create;
  Coll:=TCollection.Create(TExtCollItem);
  List:=TObjectList.Create(True);
  Child:=TExtChild.Create(Self);
  Child.Name:='Child';
end;


destructor TObjHolder.Destroy;

begin
  FreeAndNil(Item);
  FreeAndNil(Existing);
  FreeAndNil(Strings);
  FreeAndNil(Coll);
  FreeAndNil(List);
  inherited Destroy;
end;


{ TSelectClass }

function TSelectClass.GetIndexed(aIndex: Integer): Integer;

begin
  Result:=FIndexed+aIndex;
end;


function TSelectClass.GetIdx(aIndex: Integer): Integer;

begin
  Result:=FIndexed*aIndex;
end;


procedure TSelectClass.SetIdx(aIndex: Integer; aValue: Integer);

begin
  FIndexed:=aValue div aIndex;
end;


{ TUpperConverter }

class function TUpperConverter.StreamValue(aStreamer: TJSONStreamer; aObject: TObject; aEntry: TJSONPropertyMap): TJSONData;

begin
  Result:=TJSONString.Create(UpperCase(GetStrProp(aObject,aEntry.PropInfo)));
end;


class procedure TUpperConverter.DestreamValue(aDestreamer: TJSONDeStreamer; aObject: TObject; aEntry: TJSONPropertyMap;
  aData: TJSONData);

begin
  SetStrProp(aObject,aEntry.PropInfo,LowerCase(aData.AsString));
end;


{ TAttrClass }

constructor TAttrClass.Create;

begin
  inherited Create;
  FItems:=TObjectList.Create(True);
end;


destructor TAttrClass.Destroy;

begin
  FreeAndNil(FItems);
  inherited Destroy;
end;


{ TEventClass }

destructor TEventClass.Destroy;

begin
  FreeAndNil(Obj);
  inherited Destroy;
end;


{ TTestJSONExtRtti }

generic procedure TTestJSONExtRtti.FillValues<T>(aObj: T);

Var
  lInts : TIntArray;
  lStrs : TStrArray;
  lPoints : TPointArray;
  lItems : TItemArray;
  lMatrix : TIntMatrix;
  lS1 : TStatic1;
  lS2 : TStatic2;
  lColors : TColorArray;
  lSP : TStaticPoints;
  lPoint : TExtPoint;
  lLine : TExtLine;
  lPacked : TPackedRec;

begin
  aObj.ShortIntV:=Low(ShortInt);
  aObj.ByteV:=High(Byte);
  aObj.SmallIntV:=Low(SmallInt);
  aObj.WordV:=High(Word);
  aObj.LongIntV:=Low(LongInt);
  aObj.LongWordV:=High(LongWord);
  aObj.PercentV:=100;
  aObj.Int64V:=Low(Int64);
  aObj.QWordV:=High(QWord);
  aObj.BoolV:=True;
  aObj.ByteBoolV:=True;
  aObj.WordBoolV:=False;
  aObj.LongBoolV:=True;
  aObj.Bool16V:=True;
  aObj.Bool32V:=False;
  aObj.Bool64V:=True;
  aObj.ColorV:=ecBlue;
  aObj.ColorsV:=[ecRed,ecBlue];
  aObj.BigSetV:=[0,33,63];
  aObj.AnsiCharV:='Z';
  aObj.WideCharV:=WideChar($E9);
  aObj.UnicodeCharV:=UnicodeChar($20AC);
  aObj.SingleV:=1.5;
  aObj.DoubleV:=2.25;
  aObj.ExtendedV:=3.125;
  aObj.CompV:=123456789012;
  aObj.CurrencyV:=12.3456;
  aObj.DateTimeV:=EncodeDateTime(2024,2,29,13,45,30,0);
  aObj.DateV:=EncodeDate(2024,12,31);
  aObj.TimeV:=EncodeTime(23,59,58,0);
  aObj.ShortV:='short';
  aObj.AnsiV:='ansi';
  aObj.UTF8V:=ExpectedUTF8;
  aObj.RawV:='raw';
  aObj.UnicodeV:=ExpectedUnicode;
  aObj.WideV:=ExpectedUnicode;
  aObj.VariantV:=42;
  aObj.ItemV.Name:='item';
  aObj.ItemV.Value:=7;
  aObj.ClassRefV:=TExtItem;
  lInts:=[1,2,3];
  aObj.IntArrayV:=lInts;
  lStrs:=['a','b'];
  aObj.StrArrayV:=lStrs;
  lPoints:=[];
  SetLength(lPoints,2);
  lPoints[0].X:=1;
  lPoints[0].Y:=2;
  lPoints[1].X:=3;
  lPoints[1].Y:=4;
  aObj.PointArrayV:=lPoints;
  lItems:=[];
  SetLength(lItems,2);
  lItems[0]:=NewItem('o1',1);
  lItems[1]:=NewItem('o2',2);
  aObj.ObjArrayV:=lItems;
  lMatrix:=[];
  SetLength(lMatrix,2);
  lMatrix[0]:=[1,2];
  lMatrix[1]:=[3];
  aObj.MatrixV:=lMatrix;
  lS1[1]:=10;
  lS1[2]:=20;
  lS1[3]:=30;
  lS1[4]:=40;
  aObj.Static1V:=lS1;
  lS2[0,0]:=1;
  lS2[0,1]:=2;
  lS2[0,2]:=3;
  lS2[1,0]:=4;
  lS2[1,1]:=5;
  lS2[1,2]:=6;
  aObj.Static2V:=lS2;
  lColors[ecRed]:=7;
  lColors[ecGreen]:=8;
  lColors[ecBlue]:=9;
  aObj.ColorArrayV:=lColors;
  lSP[0].X:=5;
  lSP[0].Y:=6;
  lSP[1].X:=7;
  lSP[1].Y:=8;
  aObj.StaticPointsV:=lSP;
  lPoint.X:=11;
  lPoint.Y:=12;
  aObj.PointV:=lPoint;
  lLine.A.X:=1;
  lLine.A.Y:=1;
  lLine.B.X:=2;
  lLine.B.Y:=2;
  lLine.Name:='line';
  lLine.Tags:=['x','y'];
  aObj.LineV:=lLine;
  lPacked.B:=1;
  lPacked.I:=Low(Int64)+1;
  lPacked.W:=2;
  aObj.PackedV:=lPacked;
end;


generic procedure TTestJSONExtRtti.CheckValues<T>(aObj: T);

Var
  lS1 : TStatic1;
  lS2 : TStatic2;
  lColors : TColorArray;
  lSP : TStaticPoints;
  lLine : TExtLine;

begin
  AssertEquals('ShortInt',Low(ShortInt),aObj.ShortIntV);
  AssertEquals('Byte',High(Byte),aObj.ByteV);
  AssertEquals('SmallInt',Low(SmallInt),aObj.SmallIntV);
  AssertEquals('Word',High(Word),aObj.WordV);
  AssertEquals('LongInt',Low(LongInt),aObj.LongIntV);
  AssertEquals('LongWord',High(LongWord),aObj.LongWordV);
  AssertEquals('Subrange',100,aObj.PercentV);
  AssertEquals('Int64',Low(Int64),aObj.Int64V);
  AssertTrue('QWord',aObj.QWordV=High(QWord));
  AssertTrue('Boolean',aObj.BoolV);
  AssertTrue('ByteBool',Boolean(aObj.ByteBoolV));
  AssertFalse('WordBool',Boolean(aObj.WordBoolV));
  AssertTrue('LongBool',Boolean(aObj.LongBoolV));
  AssertTrue('Boolean16',Boolean(aObj.Bool16V));
  AssertFalse('Boolean32',Boolean(aObj.Bool32V));
  AssertTrue('Boolean64',Boolean(aObj.Bool64V));
  AssertTrue('Enumeration',aObj.ColorV=ecBlue);
  AssertTrue('Small set',aObj.ColorsV=[ecRed,ecBlue]);
  AssertTrue('Large set',aObj.BigSetV=[0,33,63]);
  AssertEquals('AnsiChar','Z',aObj.AnsiCharV);
  AssertEquals('WideChar',$E9,Ord(aObj.WideCharV));
  AssertEquals('UnicodeChar',$20AC,Ord(aObj.UnicodeCharV));
  AssertEquals('Single',1.5,aObj.SingleV,0.0001);
  AssertEquals('Double',2.25,aObj.DoubleV,0.0001);
  AssertEquals('Extended',3.125,aObj.ExtendedV,0.0001);
  AssertEquals('Comp',123456789012.0,aObj.CompV,0.5);
  AssertEquals('Currency',12.3456,aObj.CurrencyV,0.00001);
  AssertEquals('TDateTime',EncodeDateTime(2024,2,29,13,45,30,0),aObj.DateTimeV,1/86400000);
  AssertEquals('TDate',EncodeDate(2024,12,31),aObj.DateV,1/86400000);
  AssertEquals('TTime',EncodeTime(23,59,58,0),aObj.TimeV,1/86400000);
  AssertEquals('ShortString','short',aObj.ShortV);
  AssertEquals('AnsiString','ansi',aObj.AnsiV);
  AssertTrue('UTF8String',aObj.UTF8V=ExpectedUTF8);
  AssertEquals('RawByteString','raw',aObj.RawV);
  AssertTrue('UnicodeString',aObj.UnicodeV=ExpectedUnicode);
  AssertTrue('WideString',aObj.WideV=ExpectedUnicode);
  AssertEquals('Variant',42,Integer(aObj.VariantV));
  AssertEquals('Object name','item',aObj.ItemV.Name);
  AssertEquals('Object value',7,aObj.ItemV.Value);
  AssertTrue('Class reference',aObj.ClassRefV=TExtItem);
  AssertEquals('Integer array length',3,Length(aObj.IntArrayV));
  AssertEquals('Integer array element',3,aObj.IntArrayV[2]);
  AssertEquals('String array length',2,Length(aObj.StrArrayV));
  AssertEquals('String array element','b',aObj.StrArrayV[1]);
  AssertEquals('Record array length',2,Length(aObj.PointArrayV));
  AssertEquals('Record array element',4,aObj.PointArrayV[1].Y);
  AssertEquals('Object array length',2,Length(aObj.ObjArrayV));
  AssertEquals('Object array element','o2',aObj.ObjArrayV[1].Name);
  AssertEquals('Matrix rows',2,Length(aObj.MatrixV));
  AssertEquals('Matrix row length',2,Length(aObj.MatrixV[0]));
  AssertEquals('Matrix element',3,aObj.MatrixV[1][0]);
  lS1:=aObj.Static1V;
  AssertEquals('Static array first',10,lS1[1]);
  AssertEquals('Static array last',40,lS1[4]);
  lS2:=aObj.Static2V;
  AssertEquals('Two-dimensional array [0,2]',3,lS2[0,2]);
  AssertEquals('Two-dimensional array [1,0]',4,lS2[1,0]);
  AssertEquals('Two-dimensional array [1,2]',6,lS2[1,2]);
  lColors:=aObj.ColorArrayV;
  AssertEquals('Enumeration-indexed array',9,lColors[ecBlue]);
  lSP:=aObj.StaticPointsV;
  AssertEquals('Static record array',8,lSP[1].Y);
  AssertEquals('Record X',11,aObj.PointV.X);
  AssertEquals('Record Y',12,aObj.PointV.Y);
  lLine:=aObj.LineV;
  AssertEquals('Nested record',2,lLine.B.Y);
  AssertEquals('Record string','line',lLine.Name);
  AssertEquals('Record dynamic array length',2,Length(lLine.Tags));
  AssertEquals('Record dynamic array element','y',lLine.Tags[1]);
  AssertEquals('Packed record byte',1,aObj.PackedV.B);
  AssertEquals('Packed record Int64',Low(Int64)+1,aObj.PackedV.I);
  AssertEquals('Packed record word',2,aObj.PackedV.W);
end;


generic procedure TTestJSONExtRtti.RoundTrip<T>;

Var
  lSource,lTarget : T;

begin
  lSource:=T.Create;
  lTarget:=T.Create;
  try
    specialize FillValues<T>(lSource);
    FreeAndNil(FJSON);
    FJSON:=FStreamer.ObjectToJSON(lSource);
    FDestreamer.JSONToObject(TJSONObject(FJSON),lTarget);
    specialize CheckValues<T>(lTarget);
  finally
    lTarget.Free;
    lSource.Free;
  end;
end;


procedure TTestJSONExtRtti.CheckJSONValues(aJSON: TJSONObject);

begin
  AssertEquals('ShortInt',-128,aJSON.Get('ShortIntV',0));
  AssertEquals('Byte',255,aJSON.Get('ByteV',0));
  AssertEquals('SmallInt',-32768,aJSON.Get('SmallIntV',0));
  AssertEquals('Word',65535,aJSON.Get('WordV',0));
  AssertEquals('LongInt',Low(LongInt),aJSON.Get('LongIntV',0));
  AssertEquals('LongWord',4294967295,aJSON.Find('LongWordV').AsInt64);
  AssertEquals('Subrange',100,aJSON.Get('PercentV',0));
  AssertEquals('Int64',Low(Int64),aJSON.Find('Int64V').AsInt64);
  AssertTrue('QWord',aJSON.Find('QWordV').AsQWord=High(QWord));
  AssertEquals('Boolean',True,aJSON.Get('BoolV',False));
  AssertEquals('WordBool',False,aJSON.Get('WordBoolV',True));
  AssertEquals('Boolean64',True,aJSON.Get('Bool64V',False));
  AssertEquals('Enumeration','ecBlue',aJSON.Get('ColorV',''));
  AssertEquals('Small set','["ecRed", "ecBlue"]',aJSON.Find('ColorsV').AsJSON);
  AssertEquals('Large set','["0", "33", "63"]',aJSON.Find('BigSetV').AsJSON);
  AssertEquals('AnsiChar','Z',aJSON.Get('AnsiCharV',''));
  AssertTrue('WideChar',aJSON.Find('WideCharV').AsUnicodeString=UnicodeString(WideChar($E9)));
  AssertTrue('UnicodeChar',aJSON.Find('UnicodeCharV').AsUnicodeString=UnicodeString(UnicodeChar($20AC)));
  AssertEquals('Single',1.5,aJSON.Get('SingleV',0.0),0.0001);
  AssertEquals('Comp',123456789012,aJSON.Find('CompV').AsInt64);
  AssertEquals('Currency',12.3456,aJSON.Get('CurrencyV',0.0),0.00001);
  AssertEquals('TDate as number',EncodeDate(2024,12,31),aJSON.Get('DateV',0.0),0.0001);
  AssertEquals('ShortString','short',aJSON.Get('ShortV',''));
  AssertTrue('UnicodeString',aJSON.Find('UnicodeV').AsUnicodeString=ExpectedUnicode);
  AssertEquals('Variant',42,aJSON.Get('VariantV',0));
  AssertEquals('Object','item',aJSON.Objects['ItemV'].Get('Name',''));
  AssertEquals('Class reference','TExtItem',aJSON.Get('ClassRefV',''));
  AssertEquals('Integer array','[1, 2, 3]',aJSON.Find('IntArrayV').AsJSON);
  AssertEquals('Record array',3,aJSON.Arrays['PointArrayV'].Objects[1].Get('X',0));
  AssertEquals('Object array','o1',aJSON.Arrays['ObjArrayV'].Objects[0].Get('Name',''));
  AssertEquals('Matrix','[[1, 2], [3]]',aJSON.Find('MatrixV').AsJSON);
  AssertEquals('Static array flat','[10, 20, 30, 40]',aJSON.Find('Static1V').AsJSON);
  AssertEquals('Two-dimensional array nested','[[1, 2, 3], [4, 5, 6]]',aJSON.Find('Static2V').AsJSON);
  AssertEquals('Enumeration-indexed array','[7, 8, 9]',aJSON.Find('ColorArrayV').AsJSON);
  AssertEquals('Static record array',7,aJSON.Arrays['StaticPointsV'].Objects[1].Get('X',0));
  AssertEquals('Record','{ "X" : 11, "Y" : 12 }',aJSON.Find('PointV').AsJSON);
  AssertEquals('Nested record',2,aJSON.Objects['LineV'].Objects['B'].Get('X',0));
  AssertEquals('Record dynamic array','["x", "y"]',aJSON.Objects['LineV'].Find('Tags').AsJSON);
  AssertEquals('Packed record',Low(Int64)+1,aJSON.Objects['PackedV'].Find('I').AsInt64);
end;


function TTestJSONExtRtti.Stream(aObject: TObject): TJSONObject;

begin
  FreeAndNil(FJSON);
  Result:=FStreamer.ObjectToJSON(aObject);
  FJSON:=Result;
end;


procedure TTestJSONExtRtti.Destream(const aJSON: String; aObject: TObject);

begin
  FreeAndNil(FJSON);
  FJSON:=GetJSON(aJSON);
  FDestreamer.JSONToObject(TJSONObject(FJSON),aObject);
end;


procedure TTestJSONExtRtti.ResetMapping;

begin
  JSONMapping.MapClass:=TJSONClassMap;
  JSONMapping.Selection:=JSONDefaultMemberSelection;
  JSONMapping.StreamOptions:=[];
  JSONMapping.DestreamOptions:=[];
  JSONMapping.DateTimeFormat:='';
  JSONMapping.Clear;
end;


procedure TTestJSONExtRtti.DoGetMemberObject(Sender: TObject; aObject: TObject; aEntry: TJSONPropertyMap; aData: TJSONObject;
  const aName: TJSONStringType; var aValue: TObject);

begin
  FEvents.Add('GetMemberObject:'+aEntry.PropertyName);
  aValue:=TExtItem.Create;
end;


procedure TTestJSONExtRtti.DoGetObject(Sender: TObject; AObject: TObject; Info: PPropInfo; AData: TJSONObject;
  DataName: TJSONStringType; var AValue: TObject);

begin
  FEvents.Add('GetObject:'+Info^.Name);
end;


procedure TTestJSONExtRtti.DoStreamProperty(Sender: TObject; AObject: TObject; Info: PPropInfo; var Res: TJSONData);

begin
  FEvents.Add('StreamProperty:'+Info^.Name);
end;


procedure TTestJSONExtRtti.DoStreamMember(Sender: TObject; aObject: TObject; aEntry: TJSONPropertyMap; var aResult: TJSONData);

begin
  FEvents.Add('StreamMember:'+aEntry.PropertyName);
end;


procedure TTestJSONExtRtti.DoRestoreProperty(Sender: TObject; AObject: TObject; Info: PPropInfo; AValue: TJSONData;
  var Handled: Boolean);

begin
  FEvents.Add('RestoreProperty:'+Info^.Name);
  Handled:=FHandleProperty;
end;


procedure TTestJSONExtRtti.DoRestoreMember(Sender: TObject; aObject: TObject; aEntry: TJSONPropertyMap; aValue: TJSONData;
  var aHandled: Boolean);

begin
  FEvents.Add('RestoreMember:'+aEntry.PropertyName);
end;


procedure TTestJSONExtRtti.DoPropertyError(Sender: TObject; AObject: TObject; Info: PPropInfo; AValue: TJSONData;
  Error: Exception; var Continue: Boolean);

begin
  FEvents.Add('PropertyError:'+Info^.Name);
  Continue:=FContinueProperty;
end;


procedure TTestJSONExtRtti.DoMemberError(Sender: TObject; aObject: TObject; aEntry: TJSONPropertyMap; aValue: TJSONData;
  aError: Exception; var aContinue: Boolean);

begin
  FEvents.Add('MemberError:'+aEntry.PropertyName);
  aContinue:=True;
end;


function TTestJSONExtRtti.StreamPointer(aStreamer: TJSONStreamer; aObject: TObject; aEntry: TJSONPropertyMap): TJSONData;

begin
  Result:=TJSONInt64Number.Create(Int64(PtrUInt(PPointer(PByte(aObject)+aEntry.FieldOffset)^)));
end;


procedure TTestJSONExtRtti.DestreamPointer(aDestreamer: TJSONDeStreamer; aObject: TObject; aEntry: TJSONPropertyMap;
  aData: TJSONData);

begin
  PPointer(PByte(aObject)+aEntry.FieldOffset)^:=Pointer(PtrUInt(aData.AsInt64));
end;


procedure TTestJSONExtRtti.SetUp;

begin
  ResetMapping;
  FStreamer:=TJSONExtStreamer.Create(Nil);
  FDestreamer:=TJSONExtDeStreamer.Create(Nil);
  FDestreamer.OnGetMemberObject:=@DoGetMemberObject;
  FEvents:=TStringList.Create;
  FHandleProperty:=False;
  FContinueProperty:=False;
end;


procedure TTestJSONExtRtti.TearDown;

begin
  FreeAndNil(FJSON);
  FreeAndNil(FStreamer);
  FreeAndNil(FDestreamer);
  FreeAndNil(FEvents);
  ResetMapping;
end;


procedure TTestJSONExtRtti.TestFieldsRoundTrip;

begin
  specialize RoundTrip<TAllFields>;
end;


procedure TTestJSONExtRtti.TestPropertiesRoundTrip;

begin
  specialize RoundTrip<TAllProps>;
end;


procedure TTestJSONExtRtti.TestFieldsJSON;

Var
  lObj : TAllFields;

begin
  lObj:=TAllFields.Create;
  try
    specialize FillValues<TAllFields>(lObj);
    CheckJSONValues(Stream(lObj));
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestPropertiesJSON;

Var
  lObj : TAllProps;

begin
  lObj:=TAllProps.Create;
  try
    specialize FillValues<TAllProps>(lObj);
    CheckJSONValues(Stream(lObj));
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestEnumAsInteger;

Var
  lObj : TAllFields;

begin
  lObj:=TAllFields.Create;
  try
    lObj.ColorV:=ecBlue;
    FStreamer.Options:=[jsoEnumeratedAsInteger];
    AssertEquals('Enumeration as integer',2,Stream(lObj).Get('ColorV',-1));
    lObj.ColorV:=ecRed;
    FDestreamer.JSONToObject(TJSONObject(FJSON),lObj);
    AssertTrue('Integer restored as enumeration',lObj.ColorV=ecBlue);
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestSetOptions;

Var
  lObj : TAllProps;

begin
  lObj:=TAllProps.Create;
  try
    lObj.ColorsV:=[ecRed,ecBlue];
    lObj.BigSetV:=[1,40];
    FStreamer.Options:=[jsoSetAsString];
    AssertEquals('Small set as string','ecRed,ecBlue',Stream(lObj).Get('ColorsV',''));
    AssertEquals('Large set as string','1,40',TJSONObject(FJSON).Get('BigSetV',''));
    lObj.ColorsV:=[];
    lObj.BigSetV:=[];
    FDestreamer.JSONToObject(TJSONObject(FJSON),lObj);
    AssertTrue('Small set from string',lObj.ColorsV=[ecRed,ecBlue]);
    AssertTrue('Large set from string',lObj.BigSetV=[1,40]);
    FStreamer.Options:=[jsoSetEnumeratedAsInteger];
    AssertEquals('Set as integers','[0, 2]',Stream(lObj).Find('ColorsV').AsJSON);
    lObj.ColorsV:=[];
    FDestreamer.JSONToObject(TJSONObject(FJSON),lObj);
    AssertTrue('Set from integers',lObj.ColorsV=[ecRed,ecBlue]);
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestDatesAsString;

Var
  lObj : TAllFields;

begin
  lObj:=TAllFields.Create;
  try
    lObj.DateTimeV:=EncodeDateTime(2024,2,29,13,45,30,0);
    lObj.DateV:=EncodeDate(2024,12,31);
    lObj.TimeV:=EncodeTime(23,59,58,0);
    FStreamer.Options:=[jsoDateTimeAsString];
    AssertEquals('TDateTime string','2024-02-29T13:45:30',Stream(lObj).Get('DateTimeV',''));
    AssertEquals('TDate string','2024-12-31',TJSONObject(FJSON).Get('DateV',''));
    AssertEquals('TTime string','23:59:58',TJSONObject(FJSON).Get('TimeV',''));
    lObj.DateTimeV:=0;
    lObj.DateV:=0;
    lObj.TimeV:=0;
    FDestreamer.JSONToObject(TJSONObject(FJSON),lObj);
    AssertEquals('TDateTime from string',EncodeDateTime(2024,2,29,13,45,30,0),lObj.DateTimeV,1/86400000);
    AssertEquals('TDate from string',EncodeDate(2024,12,31),lObj.DateV,1/86400000);
    AssertEquals('TTime from string',EncodeTime(23,59,58,0),lObj.TimeV,1/86400000);
    FStreamer.DateTimeFormat:='yyyymmdd';
    AssertEquals('DateTimeFormat','20241231',Stream(lObj).Get('DateV',''));
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestShortStringTruncated;

Var
  lFields : TAllFields;
  lProps : TAllProps;

begin
  lFields:=TAllFields.Create;
  lProps:=TAllProps.Create;
  try
    Destream('{ "ShortV" : "abcdefghijklmnop" }',lFields);
    AssertEquals('Field truncated to 10 characters','abcdefghij',lFields.ShortV);
    Destream('{ "ShortV" : "abcdefghijklmnop" }',lProps);
    AssertEquals('Property truncated to 10 characters','abcdefghij',lProps.ShortV);
  finally
    lProps.Free;
    lFields.Free;
  end;
end;


procedure TTestJSONExtRtti.TestUTF8CodePage;

Var
  lFields : TAllFields;
  lProps : TAllProps;

begin
  lFields:=TAllFields.Create;
  lProps:=TAllProps.Create;
  try
    lFields.UTF8V:=ExpectedUTF8;
    Stream(lFields);
    lFields.UTF8V:='';
    FDestreamer.JSONToObject(TJSONObject(FJSON),lFields);
    AssertEquals('Field code page',CP_UTF8,StringCodePage(lFields.UTF8V));
    AssertTrue('Field text',lFields.UTF8V=ExpectedUTF8);
    FDestreamer.JSONToObject(TJSONObject(FJSON),lProps);
    AssertEquals('Property code page',CP_UTF8,StringCodePage(lProps.UTF8V));
    AssertTrue('Property text',lProps.UTF8V=ExpectedUTF8);
  finally
    lProps.Free;
    lFields.Free;
  end;
end;


procedure TTestJSONExtRtti.TestVariantValues;

Var
  lObj : TAllFields;

begin
  lObj:=TAllFields.Create;
  try
    Destream('{ "VariantV" : "text" }',lObj);
    AssertEquals('String variant','text',String(lObj.VariantV));
    Destream('{ "VariantV" : 1.25 }',lObj);
    AssertEquals('Float variant',1.25,Double(lObj.VariantV),0.0001);
    Destream('{ "VariantV" : null }',lObj);
    AssertTrue('Null variant',VarIsNull(lObj.VariantV));
    lObj.VariantV:='abc';
    AssertEquals('String variant streamed','abc',Stream(lObj).Get('VariantV',''));
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestObjectCreated;

Var
  lHolder : TObjHolder;

begin
  lHolder:=TObjHolder.Create(Nil);
  try
    Destream('{ "Item" : { "Name" : "new", "Value" : 3 } }',lHolder);
    AssertNotNull('Object created for nil field',lHolder.Item);
    AssertEquals('Created object filled','new',lHolder.Item.Name);
    AssertEquals('Creation event','GetMemberObject:Item',FEvents.Text.Trim);
  finally
    lHolder.Free;
  end;
end;


procedure TTestJSONExtRtti.TestObjectFilledInPlace;

Var
  lHolder : TObjHolder;
  lOld : TExtItem;

begin
  lHolder:=TObjHolder.Create(Nil);
  try
    lOld:=lHolder.Existing;
    Destream('{ "Existing" : { "Name" : "changed" } }',lHolder);
    AssertSame('Existing object kept',lOld,lHolder.Existing);
    AssertEquals('Existing object filled','changed',lHolder.Existing.Name);
    AssertEquals('Unchanged member kept',1,lHolder.Existing.Value);
    AssertEquals('No creation event',0,FEvents.Count);
  finally
    lHolder.Free;
  end;
end;


procedure TTestJSONExtRtti.TestObjectContainers;

Var
  lHolder : TObjHolder;
  lJSON : TJSONObject;

begin
  lHolder:=TObjHolder.Create(Nil);
  try
    lHolder.Strings.Add('one');
    lHolder.Strings.Add('two');
    TExtCollItem(lHolder.Coll.Add).Name:='c1';
    lHolder.List.Add(NewItem('l1',5));
    lHolder.Child.Num:=9;
    FStreamer.Options:=[jsoTStringsAsArray,jsoComponentsInline];
    lJSON:=Stream(lHolder);
    AssertEquals('TStrings','["one", "two"]',lJSON.Find('Strings').AsJSON);
    AssertEquals('TCollection','c1',lJSON.Arrays['Coll'].Objects[0].Get('Name',''));
    AssertEquals('Registered list','l1',lJSON.Arrays['List'].Objects[0].Get('Name',''));
    AssertEquals('Owned component',9,lJSON.Objects['Child'].Get('Num',0));
    Destream('{ "Strings" : ["x"], "Coll" : [{ "Name" : "c2" }, { "Name" : "c3" }], "List" : [{ "Name" : "l2" }], "Child" : { "Num" : 4 } }',lHolder);
    AssertEquals('TStrings restored','x',lHolder.Strings.Text.Trim);
    AssertEquals('TCollection restored',2,lHolder.Coll.Count);
    AssertEquals('TCollection item','c3',TExtCollItem(lHolder.Coll.Items[1]).Name);
    AssertEquals('Registered list restored','l2',TExtItem(lHolder.List[0]).Name);
    AssertEquals('Owned component restored',4,lHolder.Child.Num);
  finally
    lHolder.Free;
  end;
end;


procedure TTestJSONExtRtti.TestFreeReplacedObjects;

Var
  lObj : TAllFields;
  lItems : TItemArray;

begin
  lObj:=TAllFields.Create;
  try
    lItems:=[];
    SetLength(lItems,1);
    lItems[0]:=NewItem('old',1);
    lObj.ObjArrayV:=lItems;
    FDestreamer.Options:=[jdoFreeReplacedObjects];
    Destream('{ "ObjArrayV" : [{ "Name" : "n1" }, { "Name" : "n2" }] }',lObj);
    AssertEquals('Array replaced',2,Length(lObj.ObjArrayV));
    AssertEquals('New element','n2',lObj.ObjArrayV[1].Name);
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestUnknownClassName;

Var
  lObj : TAllFields;

begin
  lObj:=TAllFields.Create;
  try
    try
      Destream('{ "ClassRefV" : "TNoSuchClass" }',lObj);
      Fail('Unknown class name must raise an error');
    except
      On E : EJSONRTTI do
        AssertTrue('Message names the class',Pos('TNoSuchClass',E.Message)>0);
    end;
    try
      Destream('{ "ClassRefV" : "TStringList" }',lObj);
      Fail('A class outside the class reference type must raise an error');
    except
      On E : EJSONRTTI do
        AssertTrue('Message names the class',Pos('TStringList',E.Message)>0);
    end;
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestStaticArrayLength;

Var
  lObj : TAllFields;

begin
  lObj:=TAllFields.Create;
  try
    try
      Destream('{ "Static2V" : [[1, 2, 3]] }',lObj);
      Fail('Wrong number of rows must raise an error');
    except
      On E : EJSONRTTI do
        AssertTrue('Message gives the expected length',Pos('expected 2',E.Message)>0);
    end;
    try
      Destream('{ "Static1V" : [1, 2] }',lObj);
      Fail('Wrong number of elements must raise an error');
    except
      On E : EJSONRTTI do
        AssertTrue('Message gives the expected length',Pos('expected 4',E.Message)>0);
    end;
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestRecordTopLevel;

Var
  lLine,lBack : TExtLine;
  lJSON : TJSONObject;

begin
  lLine.A.X:=1;
  lLine.A.Y:=2;
  lLine.B.X:=3;
  lLine.B.Y:=4;
  lLine.Name:='top';
  lLine.Tags:=['t'];
  lJSON:=FStreamer.specialize StreamRecord<TExtLine>(lLine);
  try
    AssertEquals('Record name','top',lJSON.Get('Name',''));
    AssertEquals('Nested record',4,lJSON.Objects['B'].Get('Y',0));
    lBack:=Default(TExtLine);
    FDestreamer.specialize DestreamRecord<TExtLine>(lJSON,lBack);
    AssertEquals('Destreamed name','top',lBack.Name);
    AssertEquals('Destreamed nested record',3,lBack.B.X);
    AssertEquals('Destreamed array','t',lBack.Tags[0]);
  finally
    lJSON.Free;
  end;
end;


procedure TTestJSONExtRtti.TestRecordAttributes;

Var
  lRec,lBack : TAttrRec;
  lJSON : TJSONObject;

begin
  lRec.Name:='n';
  lRec.Secret:=99;
  lRec.Value:=5;
  lJSON:=FStreamer.specialize StreamRecord<TAttrRec>(lRec);
  try
    AssertEquals('Renamed member','n',lJSON.Get('nm',''));
    AssertNull('Excluded member',lJSON.Find('Secret'));
    AssertEquals('Member count',2,lJSON.Count);
    lBack:=Default(TAttrRec);
    FDestreamer.specialize DestreamRecord<TAttrRec>(lJSON,lBack);
    AssertEquals('Renamed member restored','n',lBack.Name);
    AssertEquals('Value restored',5,lBack.Value);
  finally
    lJSON.Free;
  end;
end;


procedure TTestJSONExtRtti.TestRecordVisibility;

Var
  lPlain : TPlainVisRec;
  lVis : TVisRec;
  lJSON : TJSONObject;

begin
  lPlain.FHidden:=1;
  lPlain.Shown:=2;
  lJSON:=FStreamer.specialize StreamRecord<TPlainVisRec>(lPlain);
  try
    AssertNull('Private field excluded by default',lJSON.Find('FHidden'));
    AssertEquals('Public field included',2,lJSON.Get('Shown',0));
  finally
    lJSON.Free;
  end;
  lVis.FHidden:=3;
  lVis.Shown:=4;
  lJSON:=FStreamer.specialize StreamRecord<TVisRec>(lVis);
  try
    AssertEquals('Private field included by JSONMembers',3,lJSON.Get('FHidden',0));
    AssertEquals('Public field included',4,lJSON.Get('Shown',0));
  finally
    lJSON.Free;
  end;
end;


procedure TTestJSONExtRtti.TestSkippedKinds;

Var
  lHolder : TSkipHolder;
  lMap : TJSONClassMap;
  lJSON : TJSONObject;

begin
  JSONMapping.MapClass:=TJSONExtClassMap;
  lMap:=JSONMapping.GetClassMap(TSkipHolder);
  AssertTrue('Pointer skipped',lMap.Find('PointerV').Direction=jmdSkip);
  AssertTrue('Procedure variable skipped',lMap.Find('ProcV').Direction=jmdSkip);
  AssertTrue('Method pointer skipped',lMap.Find('MethodV').Direction=jmdSkip);
  AssertTrue('Interface skipped',lMap.Find('IntfV').Direction=jmdSkip);
  AssertTrue('Raw interface skipped',lMap.Find('RawIntfV').Direction=jmdSkip);
  AssertTrue('Object type skipped',lMap.Find('ObjectV').Direction=jmdSkip);
  AssertTrue('File skipped',lMap.Find('FileV').Direction=jmdSkip);
  AssertTrue('Integer not skipped',lMap.Find('Num').Direction=jmdBoth);
  lHolder:=TSkipHolder.Create;
  try
    lHolder.Num:=3;
    lHolder.PointerV:=lHolder;
    lJSON:=Stream(lHolder);
    AssertEquals('Only the integer is streamed',1,lJSON.Count);
    AssertEquals('Integer value',3,lJSON.Get('Num',0));
  finally
    lHolder.Free;
  end;
end;


procedure TTestJSONExtRtti.TestSkippedKindWithHandler;

Var
  lHolder,lTarget : TSkipHolder;
  lMap : TJSONClassMap;
  lEntry : TJSONPropertyMap;

begin
  JSONMapping.MapClass:=TJSONExtClassMap;
  lMap:=JSONMapping.GetClassMap(TSkipHolder).Clone;
  lEntry:=lMap.Find('PointerV');
  lEntry.Direction:=jmdBoth;
  lEntry.OnStream:=@StreamPointer;
  lEntry.OnDestream:=@DestreamPointer;
  JSONMapping.RegisterClassMap(lMap);
  FStreamer.UseGlobalMapping:=True;
  FDestreamer.UseGlobalMapping:=True;
  lHolder:=TSkipHolder.Create;
  lTarget:=TSkipHolder.Create;
  try
    lHolder.PointerV:=lHolder;
    AssertEquals('Pointer streamed by handler',Int64(PtrUInt(Pointer(lHolder))),Stream(lHolder).Find('PointerV').AsInt64);
    FDestreamer.JSONToObject(TJSONObject(FJSON),lTarget);
    AssertTrue('Pointer restored by handler',lTarget.PointerV=Pointer(lHolder));
  finally
    lTarget.Free;
    lHolder.Free;
  end;
end;


procedure TTestJSONExtRtti.TestUnknownKindMember;

Var
  lEntry : TJSONPropertyMap;

begin
  JSONMapping.MapClass:=TJSONExtClassMap;
  lEntry:=JSONMapping.GetClassMap(TSkipHolder).Find('FileV');
  AssertNotNull('File field mapped',lEntry);
  AssertTrue('File field has kind tkUnknown',lEntry.Kind=tkUnknown);
  AssertTrue('File field skipped',lEntry.Direction=jmdSkip);
end;


// Empty procedure called to detect an invoke manager.
procedure InvokeProbe;

begin
end;


procedure TTestJSONExtRtti.CheckInvoke;

begin
  try
    Rtti.Invoke(@InvokeProbe,[],ccReg,Nil,True,False);
  except
    On ENotImplemented do
      Ignore('Members accessed through a method need an invoke manager, for example ffi.manager');
  end;
end;


procedure TTestJSONExtRtti.TestMethodRecord;

Var
  lSource,lTarget : TMethodRecord;
  lLine : TExtLine;
  lJSON : TJSONObject;

begin
  CheckInvoke;
  lSource:=TMethodRecord.Create;
  lTarget:=TMethodRecord.Create;
  try
    lLine:=Default(TExtLine);
    lLine.B.Y:=6;
    lLine.Name:='method';
    lLine.Tags:=['m'];
    lSource.LineV:=lLine;
    lJSON:=Stream(lSource);
    AssertEquals('Record through getter','method',lJSON.Objects['LineV'].Get('Name',''));
    FDestreamer.JSONToObject(lJSON,lTarget);
    AssertEquals('Record through setter','method',lTarget.LineV.Name);
    AssertEquals('Nested record through setter',6,lTarget.LineV.B.Y);
    AssertEquals('Record array through setter','m',lTarget.LineV.Tags[0]);
    FDestreamer.Options:=[jdoNullClearsProperty];
    Destream('{ "LineV" : null }',lTarget);
    AssertEquals('Record cleared through setter','',lTarget.LineV.Name);
  finally
    lTarget.Free;
    lSource.Free;
  end;
end;


procedure TTestJSONExtRtti.TestMethodStaticArray;

Var
  lSource,lTarget : TMethodStatic;
  lStatic : TStatic1;
  lJSON : TJSONObject;

begin
  CheckInvoke;
  lSource:=TMethodStatic.Create;
  lTarget:=TMethodStatic.Create;
  try
    lStatic[1]:=1;
    lStatic[2]:=2;
    lStatic[3]:=3;
    lStatic[4]:=4;
    lSource.Static1V:=lStatic;
    lJSON:=Stream(lSource);
    AssertEquals('Static array through getter','[1, 2, 3, 4]',lJSON.Find('Static1V').AsJSON);
    FDestreamer.JSONToObject(lJSON,lTarget);
    AssertEquals('Static array through setter',4,lTarget.Static1V[4]);
    FDestreamer.Options:=[jdoNullClearsProperty];
    Destream('{ "Static1V" : null }',lTarget);
    AssertEquals('Static array cleared through setter',0,lTarget.Static1V[4]);
  finally
    lTarget.Free;
    lSource.Free;
  end;
end;


procedure TTestJSONExtRtti.TestMethodClassRef;

Var
  lSource,lTarget : TMethodClassRef;
  lJSON : TJSONObject;

begin
  CheckInvoke;
  lSource:=TMethodClassRef.Create;
  lTarget:=TMethodClassRef.Create;
  try
    lSource.ClassRefV:=TExtItem;
    lJSON:=Stream(lSource);
    AssertEquals('Class reference through getter','TExtItem',lJSON.Get('ClassRefV',''));
    FDestreamer.JSONToObject(lJSON,lTarget);
    AssertTrue('Class reference through setter',lTarget.ClassRefV=TExtItem);
    FDestreamer.Options:=[jdoNullClearsProperty];
    Destream('{ "ClassRefV" : null }',lTarget);
    AssertNull('Class reference cleared through setter',lTarget.ClassRefV);
  finally
    lTarget.Free;
    lSource.Free;
  end;
end;


procedure TTestJSONExtRtti.TestMethodLargeSet;

Var
  lSource,lTarget : TMethodSet;
  lJSON : TJSONObject;

begin
  CheckInvoke;
  lSource:=TMethodSet.Create;
  lTarget:=TMethodSet.Create;
  try
    lSource.BigSetV:=[2,50];
    lJSON:=Stream(lSource);
    AssertEquals('Large set through getter','["2", "50"]',lJSON.Find('BigSetV').AsJSON);
    FDestreamer.JSONToObject(lJSON,lTarget);
    AssertTrue('Large set through setter',lTarget.BigSetV=[2,50]);
    FDestreamer.Options:=[jdoNullClearsProperty];
    Destream('{ "BigSetV" : null }',lTarget);
    AssertTrue('Large set cleared through setter',lTarget.BigSetV=[]);
  finally
    lTarget.Free;
    lSource.Free;
  end;
end;


procedure TTestJSONExtRtti.TestDefaultSelection;

Var
  lObj : TSelectClass;
  lJSON : TJSONObject;

begin
  lObj:=TSelectClass.Create;
  try
    lObj.PublicProp:=1;
    lObj.PublishedProp:=2;
    lObj.PublicField:=3;
    lObj.IncludedProp:=4;
    lJSON:=Stream(lObj);
    AssertEquals('Public property',1,lJSON.Get('PublicProp',0));
    AssertEquals('Published property',2,lJSON.Get('PublishedProp',0));
    AssertNull('Public field',lJSON.Find('PublicField'));
    AssertNull('Protected property',lJSON.Find('ProtectedProp'));
    AssertNull('Private field',lJSON.Find('FPrivateField'));
    AssertEquals('Included protected property',4,lJSON.Get('IncludedProp',0));
    AssertEquals('Included private field',4,lJSON.Get('FIncludedField',0));
    AssertNull('Excluded public property',lJSON.Find('ExcludedProp'));
    AssertNull('Indexed property',lJSON.Find('Indexed'));
    AssertNull('Class property',lJSON.Find('ClassProp'));
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestClassMembersAttribute;

Var
  lObj : TFieldsClass;
  lJSON : TJSONObject;

begin
  lObj:=TFieldsClass.Create;
  try
    lObj.FA:=1;
    lObj.FB:='b';
    lJSON:=Stream(lObj);
    AssertEquals('Private field FA',1,lJSON.Get('FA',0));
    AssertEquals('Private field FB','b',lJSON.Get('FB',''));
    AssertNull('Public property',lJSON.Find('A'));
    Destream('{ "FA" : 5, "FB" : "x" }',lObj);
    AssertEquals('Field FA restored',5,lObj.A);
    AssertEquals('Field FB restored','x',lObj.FB);
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestStreamerSelection;

Var
  lObj : TSelectClass;
  lJSON : TJSONObject;

begin
  lObj:=TSelectClass.Create;
  try
    lObj.PublicField:=3;
    lObj.ProtectedProp:=5;
    FStreamer.MemberKinds:=[jmkFields];
    FStreamer.MemberVisibilities:=[vcProtected,vcPublic];
    lJSON:=Stream(lObj);
    AssertEquals('Public field',3,lJSON.Get('PublicField',0));
    AssertEquals('Protected field',5,lJSON.Get('FProtectedField',0));
    AssertNull('Private field',lJSON.Find('FPrivateField'));
    AssertNull('Public property',lJSON.Find('PublicProp'));
    FStreamer.MemberKinds:=[jmkProperties];
    FStreamer.MemberVisibilities:=[vcProtected];
    lJSON:=Stream(lObj);
    AssertEquals('Protected property',5,lJSON.Get('ProtectedProp',0));
    AssertNull('Public property',lJSON.Find('PublicProp'));
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestInheritedMembers;

Var
  lObj : TSelectChild;
  lJSON : TJSONObject;

begin
  lObj:=TSelectChild.Create;
  try
    lObj.PublicProp:=1;
    lObj.ChildProp:=2;
    lObj.IncludedProp:=3;
    lJSON:=Stream(lObj);
    AssertEquals('Inherited property',1,lJSON.Get('PublicProp',0));
    AssertEquals('Own property',2,lJSON.Get('ChildProp',0));
    AssertEquals('Inherited included field',3,lJSON.Get('FIncludedField',0));
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestReadOnlyWriteOnly;

Var
  lObj : TSelectClass;
  lJSON : TJSONObject;

begin
  lObj:=TSelectClass.Create;
  try
    lObj.PublicProp:=7;
    lJSON:=Stream(lObj);
    AssertEquals('Read-only property streamed',7,lJSON.Get('ReadOnlyProp',0));
    AssertNull('Write-only property not streamed',lJSON.Find('WriteOnlyProp'));
    Destream('{ "ReadOnlyProp" : 1, "WriteOnlyProp" : 8 }',lObj);
    AssertEquals('Read-only property not restored',7,lObj.PublicProp);
    AssertEquals('Write-only property restored',8,lObj.FWriteOnly);
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestIndexSpecifier;

Var
  lObj : TSelectClass;

begin
  lObj:=TSelectClass.Create;
  try
    lObj.FIndexed:=2;
    AssertEquals('Indexed getter streamed',6,Stream(lObj).Get('IndexSpec',0));
    Destream('{ "IndexSpec" : 12 }',lObj);
    AssertEquals('Indexed setter used',4,lObj.FIndexed);
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestAttributes;

Var
  lObj : TAttrClass;
  lJSON : TJSONObject;

begin
  lObj:=TAttrClass.Create;
  try
    lObj.Name:='n';
    lObj.Count:=4;
    lObj.When:=EncodeDate(2025,1,2);
    lObj.Upper:='abc';
    FStreamer.Options:=[jsoDateTimeAsString];
    lJSON:=Stream(lObj);
    AssertEquals('JSONName','n',lJSON.Get('nm',''));
    AssertNull('JSONName replaces the property name',lJSON.Find('Name'));
    AssertEquals('Stream-only member streamed',4,lJSON.Get('Count',0));
    AssertEquals('JSONDateTimeFormat','20250102',lJSON.Get('When',''));
    AssertEquals('JSONConverter streams','ABC',lJSON.Get('Upper',''));
    Destream('{ "nm" : "m", "Count" : 9, "When" : "20250303", "Upper" : "XYZ", "Items" : [{ "Name" : "i1" }] }',lObj);
    AssertEquals('JSONName restored','m',lObj.Name);
    AssertEquals('Stream-only member not restored',4,lObj.Count);
    AssertEquals('JSONDateTimeFormat restored',EncodeDate(2025,3,3),lObj.When,1/86400000);
    AssertEquals('JSONConverter destreams','xyz',lObj.Upper);
    AssertEquals('JSONItemClass list item',1,lObj.Items.Count);
    AssertEquals('JSONItemClass item class',TExtItem.ClassName,lObj.Items[0].ClassName);
    AssertEquals('JSONItemClass item filled','i1',TExtItem(lObj.Items[0]).Name);
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestDuplicateName;

Var
  lObj : TDupClass;

begin
  lObj:=TDupClass.Create;
  try
    try
      Stream(lObj);
      Fail('Two members with the same JSON name must raise an error');
    except
      On E : EJSONRTTI do
        AssertTrue('Message names the duplicate',Pos('"A"',E.Message)>0);
    end;
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestStreamEvents;

Var
  lObj : TEventClass;

begin
  lObj:=TEventClass.Create;
  try
    FStreamer.OnStreamProperty:=@DoStreamProperty;
    FStreamer.OnStreamMember:=@DoStreamMember;
    Stream(lObj);
    AssertTrue('Member event for the field',FEvents.IndexOf('StreamMember:Field')>=0);
    AssertTrue('No property event for the field',FEvents.IndexOf('StreamProperty:Field')<0);
    AssertTrue('Property event for the property',FEvents.IndexOf('StreamProperty:Prop')>=0);
    AssertTrue('Member event for the property',FEvents.IndexOf('StreamMember:Prop')>=0);
    AssertTrue('Property event first',FEvents.IndexOf('StreamProperty:Prop')<FEvents.IndexOf('StreamMember:Prop'));
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestRestoreEvents;

Var
  lObj : TEventClass;

begin
  lObj:=TEventClass.Create;
  try
    FDestreamer.OnRestoreProperty:=@DoRestoreProperty;
    FDestreamer.OnRestoreMember:=@DoRestoreMember;
    Destream('{ "Field" : 1, "Prop" : 2 }',lObj);
    AssertTrue('Member event for the field',FEvents.IndexOf('RestoreMember:Field')>=0);
    AssertTrue('No property event for the field',FEvents.IndexOf('RestoreProperty:Field')<0);
    AssertTrue('Property event first',FEvents.IndexOf('RestoreProperty:Prop')<FEvents.IndexOf('RestoreMember:Prop'));
    AssertEquals('Field restored',1,lObj.Field);
    AssertEquals('Property restored',2,lObj.Prop);
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestRestoreHandledByProperty;

Var
  lObj : TEventClass;

begin
  lObj:=TEventClass.Create;
  try
    FHandleProperty:=True;
    FDestreamer.OnRestoreProperty:=@DoRestoreProperty;
    FDestreamer.OnRestoreMember:=@DoRestoreMember;
    Destream('{ "Prop" : 2 }',lObj);
    AssertTrue('Property event fired',FEvents.IndexOf('RestoreProperty:Prop')>=0);
    AssertTrue('Member event not fired once handled',FEvents.IndexOf('RestoreMember:Prop')<0);
    AssertEquals('Handled property not restored',0,lObj.Prop);
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestErrorEvents;

Var
  lObj : TEventClass;

begin
  lObj:=TEventClass.Create;
  try
    FDestreamer.OnPropertyError:=@DoPropertyError;
    FDestreamer.OnMemberError:=@DoMemberError;
    Destream('{ "Field" : "x", "Prop" : "y" }',lObj);
    AssertTrue('Member error for the field',FEvents.IndexOf('MemberError:Field')>=0);
    AssertTrue('No property error for the field',FEvents.IndexOf('PropertyError:Field')<0);
    AssertTrue('Property error first',FEvents.IndexOf('PropertyError:Prop')<FEvents.IndexOf('MemberError:Prop'));
    FEvents.Clear;
    FContinueProperty:=True;
    Destream('{ "Prop" : "y" }',lObj);
    AssertTrue('Member error not asked once the property error continues',FEvents.IndexOf('MemberError:Prop')<0);
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestGetObjectEvents;

Var
  lObj : TEventClass;

begin
  lObj:=TEventClass.Create;
  try
    FDestreamer.OnGetObject:=@DoGetObject;
    Destream('{ "Obj" : { "Name" : "o" } }',lObj);
    AssertTrue('No property event for the field',FEvents.IndexOf('GetObject:Obj')<0);
    AssertTrue('Member event for the field',FEvents.IndexOf('GetMemberObject:Obj')>=0);
    AssertEquals('Object filled','o',lObj.Obj.Name);
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestNullHandling;

Var
  lObj : TAllFields;

begin
  lObj:=TAllFields.Create;
  try
    lObj.LongIntV:=5;
    lObj.AnsiV:='keep';
    Destream('{ "LongIntV" : null, "AnsiV" : null }',lObj);
    AssertEquals('Null ignored for an integer field',5,lObj.LongIntV);
    AssertEquals('Null ignored for a string field','keep',lObj.AnsiV);
    FDestreamer.Options:=[jdoIgnoreNulls];
    Destream('{ "LongIntV" : null }',lObj);
    AssertEquals('jdoIgnoreNulls',5,lObj.LongIntV);
  finally
    lObj.Free;
  end;
end;


procedure TTestJSONExtRtti.TestNullClearsMembers;

Var
  lFields : TAllFields;
  lProps : TAllProps;

begin
  lFields:=TAllFields.Create;
  lProps:=TAllProps.Create;
  try
    specialize FillValues<TAllFields>(lFields);
    specialize FillValues<TAllProps>(lProps);
    FDestreamer.Options:=[jdoNullClearsProperty,jdoFreeReplacedObjects];
    Destream('{ "AnsiV" : null, "IntArrayV" : null, "ObjArrayV" : null, "ItemV" : null, "PointV" : null, "Static1V" : null, "LineV" : null, "VariantV" : null }',lFields);
    AssertEquals('String field cleared','',lFields.AnsiV);
    AssertEquals('Array field cleared',0,Length(lFields.IntArrayV));
    AssertEquals('Object array field cleared',0,Length(lFields.ObjArrayV));
    AssertNull('Object field freed',lFields.ItemV);
    AssertEquals('Record field cleared',0,lFields.PointV.X);
    AssertEquals('Static array field cleared',0,lFields.Static1V[4]);
    AssertEquals('Record with managed members cleared','',lFields.LineV.Name);
    AssertTrue('Variant field cleared',VarIsNull(lFields.VariantV));
    Destream('{ "AnsiV" : null, "LineV" : null, "Static1V" : null, "BigSetV" : null }',lProps);
    AssertEquals('String property cleared','',lProps.AnsiV);
    AssertEquals('Record property with methods cleared','',lProps.LineV.Name);
    AssertEquals('Static array property with methods cleared',0,lProps.Static1V[1]);
    AssertTrue('Large set property with methods cleared',lProps.BigSetV=[]);
  finally
    lProps.Free;
    lFields.Free;
  end;
end;


procedure TTestJSONExtRtti.TestGlobalMapClass;

Var
  lMap : TJSONClassMap;

begin
  AssertTrue('Default map class',JSONMapping.GetClassMap(TSelectClass).ClassType=TJSONClassMap);
  AssertNull('Default map has no public property',JSONMapping.GetClassMap(TSelectClass).Find('PublicProp'));
  JSONMapping.MapClass:=TJSONExtClassMap;
  AssertNull('Changing the map class removes automatic maps',JSONMapping.FindClassMap(TSelectClass));
  lMap:=JSONMapping.GetClassMap(TSelectClass);
  AssertTrue('Extended map class',lMap.ClassType=TJSONExtClassMap);
  AssertNotNull('Extended map has the public property',lMap.Find('PublicProp'));
  JSONMapping.Selection:=Default(TJSONMemberSelection);
  AssertNull('Changing the selection removes automatic maps',JSONMapping.FindClassMap(TSelectClass));
  AssertNull('Empty selection',JSONMapping.GetClassMap(TSelectClass).Find('PublicProp'));
  AssertNotNull('Included member kept',JSONMapping.GetClassMap(TSelectClass).Find('IncludedProp'));
end;


procedure TTestJSONExtRtti.TestGlobalRecordMap;

Var
  lMap : TJSONClassMap;

begin
  JSONMapping.MapClass:=TJSONExtClassMap;
  lMap:=JSONMapping.GetTypeMap(TypeInfo(TExtPoint));
  AssertTrue('Record map class',lMap.ClassType=TJSONExtClassMap);
  AssertNull('Record map has no instance class',lMap.InstanceClass);
  AssertEquals('Record map type name','TExtPoint',lMap.TypeName);
  AssertEquals('Record fields',2,lMap.Count);
  AssertTrue('First entry is a field',lMap.Entries[0].IsField);
  AssertSame('Registered automatically',lMap,JSONMapping.FindTypeMap(TypeInfo(TExtPoint)));
end;


procedure TTestJSONExtRtti.TestRegisterRecordMap;

Var
  lMap : TJSONClassMap;
  lPoint : TExtPoint;
  lJSON : TJSONObject;

begin
  JSONMapping.MapClass:=TJSONExtClassMap;
  lMap:=JSONMapping.CreateTypeMap(TypeInfo(TExtPoint));
  lMap.Find('X').JSONName:='px';
  JSONMapping.RegisterClassMap(lMap);
  FStreamer.UseGlobalMapping:=True;
  lPoint.X:=1;
  lPoint.Y:=2;
  lJSON:=FStreamer.specialize StreamRecord<TExtPoint>(lPoint);
  try
    AssertEquals('Registered record map used',1,lJSON.Get('px',0));
    AssertNull('Old name not used',lJSON.Find('X'));
  finally
    lJSON.Free;
  end;
  JSONMapping.UnregisterType(TypeInfo(TExtPoint));
  AssertNull('Record map removed',JSONMapping.FindTypeMap(TypeInfo(TExtPoint)));
end;


procedure TTestJSONExtRtti.TestRecordWithoutExtendedMap;

Var
  lPoint : TExtPoint;
  lStreamer : TJSONStreamer;

begin
  lPoint.X:=1;
  lPoint.Y:=2;
  FStreamer.UseGlobalMapping:=True;
  try
    FStreamer.specialize StreamRecord<TExtPoint>(lPoint).Free;
    Fail('A record with the base map class must raise an error');
  except
    On E : EJSONRTTI do
      AssertTrue('Message names the record type',Pos('TExtPoint',E.Message)>0);
  end;
  lStreamer:=TJSONStreamer.Create(Nil);
  try
    try
      lStreamer.RecordToJSON(lPoint,TypeInfo(TExtPoint)).Free;
      Fail('A record with the base streamer must raise an error');
    except
      On E : EJSONRTTI do
        AssertTrue('Message names the record type',Pos('TExtPoint',E.Message)>0);
    end;
  finally
    lStreamer.Free;
  end;
end;


procedure TTestJSONExtRtti.TestThreads;

Var
  lThreads : Array[1..ThreadCount] of TExtThread;
  lRegister : TRegisterThread;
  lErrors : TStrings;
  I : Integer;

begin
  JSONMapping.MapClass:=TJSONExtClassMap;
  lErrors:=TStringList.Create;
  try
    For I:=1 to ThreadCount do
      lThreads[I]:=TExtThread.Create(False);
    lRegister:=TRegisterThread.Create(False);
    lRegister.WaitFor;
    if lRegister.Error<>'' then
      lErrors.Add('Register thread: '+lRegister.Error);
    lRegister.Free;
    For I:=1 to ThreadCount do
      begin
      lThreads[I].WaitFor;
      if lThreads[I].Error<>'' then
        lErrors.Add('Thread '+IntToStr(I)+': '+lThreads[I].Error);
      lThreads[I].Free;
      end;
    AssertEquals('Thread errors','',lErrors.Text);
  finally
    lErrors.Free;
  end;
end;


initialization
  RegisterClass(TExtItem);
  RegisterJSONClass(TUpperConverter);
  RegisterTests([TTestJSONExtRtti]);
end.
