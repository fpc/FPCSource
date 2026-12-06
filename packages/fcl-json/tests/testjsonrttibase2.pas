unit testjsonrttibase2;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, typinfo, fpjson, fpjsonrtti;

type
  TBRow = 0..1;
  TBCol = 0..1;
  TBMatrix = array[TBRow,TBCol] of Integer;
  TBMatrices = array of TBMatrix;
  TBClassRefs = array of TPersistentClass;
  TBShort8 = String[8];

  TBPoint = record
    X, Y : Integer;
  end;
  TBPoints = array of TBPoint;

  { TBaseHolder }

  TBaseHolder = class(TPersistent)
  private
    FBig : LongWord;
    FClassRefs : TBClassRefs;
    FMatrices : TBMatrices;
    FName : String;
    FPoints : TBPoints;
    FShort : TBShort8;
    FValue : Integer;
    FWide : WideChar;
    function GetBig: LongWord;
    procedure SetBig(aValue: LongWord);
  published
    property Big : LongWord read GetBig write SetBig;
    property ClassRefs : TBClassRefs read FClassRefs write FClassRefs;
    property Matrices : TBMatrices read FMatrices write FMatrices;
    property Name : String read FName write FName;
    property Points : TBPoints read FPoints write FPoints;
    property Short : TBShort8 read FShort write FShort;
    property Value : Integer read FValue write FValue;
    property Wide : WideChar read FWide write FWide;
  end;

  { TTestJSONRttiBase2 }

  TTestJSONRttiBase2 = class(TTestCase)
  private
    FStreamer : TJSONStreamer;
    FDestreamer : TJSONDeStreamer;
    FJSON : TJSONData;
    FHolder : TBaseHolder;
    FEvents : TStrings;
    function Stream : TJSONObject;
    procedure Destream(const aJSON : String);
    procedure DoStreamProperty(Sender : TObject; AObject : TObject; Info : PPropInfo; var Res : TJSONData);
    procedure DoStreamMember(Sender : TObject; aObject : TObject; aEntry : TJSONPropertyMap; var aResult : TJSONData);
    procedure DoRestoreMember(Sender : TObject; aObject : TObject; aEntry : TJSONPropertyMap; aValue : TJSONData; var aHandled : Boolean);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestStaticArraysInDynArray;
    procedure TestClassRefsInDynArray;
    procedure TestRecordWithoutMap;
    procedure TestDuplicateJSONName;
    procedure TestStreamMemberEvent;
    procedure TestRestoreMemberEvent;
    procedure TestMapClassDropsAutoMaps;
    procedure TestLongWordProperty;
    procedure TestWideCharProperty;
    procedure TestShortStringProperty;
  end;

implementation

{ TBaseHolder }

function TBaseHolder.GetBig: LongWord;

begin
  Result:=FBig;
end;


procedure TBaseHolder.SetBig(aValue: LongWord);

begin
  FBig:=aValue;
end;


{ TTestJSONRttiBase2 }

function TTestJSONRttiBase2.Stream: TJSONObject;

begin
  FreeAndNil(FJSON);
  Result:=FStreamer.ObjectToJSON(FHolder);
  FJSON:=Result;
end;


procedure TTestJSONRttiBase2.Destream(const aJSON: String);

begin
  FreeAndNil(FJSON);
  FJSON:=GetJSON(aJSON);
  FDestreamer.JSONToObject(TJSONObject(FJSON),FHolder);
end;


procedure TTestJSONRttiBase2.DoStreamProperty(Sender: TObject; AObject: TObject; Info: PPropInfo; var Res: TJSONData);

begin
  if Info^.Name='Name' then
    FEvents.Add('StreamProperty:Name');
end;


procedure TTestJSONRttiBase2.DoStreamMember(Sender: TObject; aObject: TObject; aEntry: TJSONPropertyMap; var aResult: TJSONData);

begin
  if aEntry.PropertyName<>'Name' then
    Exit;
  FEvents.Add('StreamMember:Name');
  if TJSONStreamer(Sender).ActiveEntry=aEntry then
    FEvents.Add('ActiveEntry');
  if TJSONStreamer(Sender).ActiveInstance=Pointer(aObject) then
    FEvents.Add('ActiveInstance');
end;


procedure TTestJSONRttiBase2.DoRestoreMember(Sender: TObject; aObject: TObject; aEntry: TJSONPropertyMap; aValue: TJSONData;
  var aHandled: Boolean);

begin
  FEvents.Add('RestoreMember:'+aEntry.PropertyName);
end;


procedure TTestJSONRttiBase2.SetUp;

begin
  JSONMapping.MapClass:=TJSONClassMap;
  JSONMapping.Clear;
  FStreamer:=TJSONStreamer.Create(Nil);
  FDestreamer:=TJSONDeStreamer.Create(Nil);
  FHolder:=TBaseHolder.Create;
  FEvents:=TStringList.Create;
end;


procedure TTestJSONRttiBase2.TearDown;

begin
  FreeAndNil(FJSON);
  FreeAndNil(FHolder);
  FreeAndNil(FEvents);
  FreeAndNil(FStreamer);
  FreeAndNil(FDestreamer);
  JSONMapping.Clear;
end;


procedure TTestJSONRttiBase2.TestStaticArraysInDynArray;

Var
  lMatrices : TBMatrices;

begin
  lMatrices:=[];
  SetLength(lMatrices,1);
  lMatrices[0][0,0]:=1;
  lMatrices[0][0,1]:=2;
  lMatrices[0][1,0]:=3;
  lMatrices[0][1,1]:=4;
  FHolder.Matrices:=lMatrices;
  AssertEquals('Static arrays nested per dimension','[[[1, 2], [3, 4]]]',Stream.Find('Matrices').AsJSON);
  Destream('{ "Matrices" : [[[5, 6], [7, 8]], [[9, 10], [11, 12]]] }');
  AssertEquals('Matrix count',2,Length(FHolder.Matrices));
  AssertEquals('Element [0][1,0]',7,FHolder.Matrices[0][1,0]);
  AssertEquals('Element [1][1,1]',12,FHolder.Matrices[1][1,1]);
end;


procedure TTestJSONRttiBase2.TestClassRefsInDynArray;

Var
  lRefs : TBClassRefs;

begin
  lRefs:=[TBaseHolder,Nil];
  FHolder.ClassRefs:=lRefs;
  AssertEquals('Class names, null for Nil','["TBaseHolder", null]',Stream.Find('ClassRefs').AsJSON);
  Destream('{ "ClassRefs" : ["TBaseHolder", "TBaseHolder"] }');
  AssertEquals('Class reference count',2,Length(FHolder.ClassRefs));
  AssertTrue('Class reference restored',FHolder.ClassRefs[1]=TBaseHolder);
end;


procedure TTestJSONRttiBase2.TestRecordWithoutMap;

Var
  lPoints : TBPoints;

begin
  lPoints:=[];
  SetLength(lPoints,1);
  FHolder.Points:=lPoints;
  try
    Stream;
    Fail('A record without a record map must raise an error');
  except
    On E : EJSONRTTI do
      AssertTrue('Message names the record type',Pos('TBPoint',E.Message)>0);
  end;
end;


procedure TTestJSONRttiBase2.TestDuplicateJSONName;

Var
  lMap : TJSONClassMap;

begin
  lMap:=JSONMapping.GetClassMap(TBaseHolder).Clone;
  try
    lMap.Find('Name').JSONName:='Value';
    try
      JSONMapping.RegisterClassMap(lMap);
      Fail('Two entries with the same JSON name must raise an error');
    except
      On E : EJSONRTTI do
        AssertTrue('Message names the duplicate',Pos('"Value"',E.Message)>0);
    end;
  finally
    lMap.Free;
  end;
end;


procedure TTestJSONRttiBase2.TestStreamMemberEvent;

begin
  FStreamer.OnStreamProperty:=@DoStreamProperty;
  FStreamer.OnStreamMember:=@DoStreamMember;
  Stream;
  AssertEquals('Event order and active member','StreamProperty:Name,StreamMember:Name,ActiveEntry,ActiveInstance',FEvents.CommaText);
  AssertNull('No active entry after streaming',FStreamer.ActiveEntry);
  AssertNull('No active instance after streaming',FStreamer.ActiveInstance);
end;


procedure TTestJSONRttiBase2.TestRestoreMemberEvent;

begin
  FDestreamer.OnRestoreMember:=@DoRestoreMember;
  Destream('{ "Name" : "n", "Value" : 2 }');
  AssertEquals('Events for published properties','RestoreMember:Name,RestoreMember:Value',FEvents.CommaText);
  AssertEquals('Name restored','n',FHolder.Name);
end;


procedure TTestJSONRttiBase2.TestMapClassDropsAutoMaps;

begin
  JSONMapping.GetClassMap(TBaseHolder);
  AssertNotNull('Automatic map created',JSONMapping.FindClassMap(TBaseHolder));
  JSONMapping.MapClass:=TJSONClassMap;
  AssertNull('Setting MapClass removes automatic maps',JSONMapping.FindClassMap(TBaseHolder));
  JSONMapping.GetClassMap(TBaseHolder);
  JSONMapping.Selection:=JSONDefaultMemberSelection;
  AssertNull('Setting Selection removes automatic maps',JSONMapping.FindClassMap(TBaseHolder));
end;


procedure TTestJSONRttiBase2.TestLongWordProperty;

begin
  FHolder.Big:=High(LongWord);
  AssertEquals('LongWord above MaxInt',4294967295,Stream.Find('Big').AsInt64);
  FHolder.Big:=0;
  FDestreamer.JSONToObject(TJSONObject(FJSON),FHolder);
  AssertEquals('LongWord restored',High(LongWord),FHolder.Big);
end;


procedure TTestJSONRttiBase2.TestWideCharProperty;

begin
  FHolder.Wide:=WideChar($E9);
  Stream;
  FHolder.Wide:='a';
  FDestreamer.JSONToObject(TJSONObject(FJSON),FHolder);
  AssertEquals('WideChar outside ASCII',$E9,Ord(FHolder.Wide));
end;


procedure TTestJSONRttiBase2.TestShortStringProperty;

begin
  FHolder.Name:='kept';
  Destream('{ "Short" : "abcdefghijklmnopqrstuvwxyz" }');
  AssertEquals('ShortString truncated to its maximum length','abcdefgh',FHolder.Short);
  AssertEquals('Next field intact','kept',FHolder.Name);
end;


initialization
  RegisterClass(TBaseHolder);
  RegisterTests([TTestJSONRttiBase2]);
end.
