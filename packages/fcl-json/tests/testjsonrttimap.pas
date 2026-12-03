unit testjsonrttimap;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, typinfo, fpjson,
  dateutils, strutils, testcomps, fpjsonrtti;

type

  { TPrefixStreamer }

  TPrefixStreamer = class(TJSONStreamer)
  protected
    function ExportPropertyName(const aName : TJSONStringType) : TJSONStringType; override;
  end;

  { TMapAccessStreamer }

  TMapAccessStreamer = class(TJSONStreamer)
  public
    // Class map this instance uses for aClass
    function ClassMapOf(aClass : TClass) : TJSONClassMap;
  end;

  { TPrefixMapAccessStreamer }

  TPrefixMapAccessStreamer = class(TMapAccessStreamer)
  protected
    function ExportPropertyName(const aName : TJSONStringType) : TJSONStringType; override;
  end;

  { TCountingDeStreamer }

  TCountingDeStreamer = class(TJSONDeStreamer)
  private
    FMapCalls: Integer;
  protected
    function DoMapProperty(AObject: TObject; PropInfo: PPropInfo; JSON: TJSONObject): TJSONData; override;
  public
    // Number of DoMapProperty calls
    property MapCalls : Integer read FMapCalls;
  end;

  { TUpperCaseConverter }

  TUpperCaseConverter = class(TJSONPropertyConverter)
  public
    // Upper case value of the string property
    class function StreamValue(aStreamer : TJSONStreamer; aObject : TObject; aEntry : TJSONPropertyMap) : TJSONData; override;
    // Store the lower case JSON string in the property
    class procedure DestreamValue(aDestreamer : TJSONDeStreamer; aObject : TObject; aEntry : TJSONPropertyMap; aData : TJSONData); override;
  end;

  { TTestJSONMapBase }

  TTestJSONMapBase = class(TTestCase)
  private
    FStreamer : TJSONStreamer;
    FDestreamer : TJSONDeStreamer;
    FJSON : TJSONObject;
    FComp : TComponent;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
    function Stream(aObject : TObject) : TJSONObject;
    procedure Destream(const aJSON : String; aObject : TObject);
    property Streamer : TJSONStreamer read FStreamer;
    property Destreamer : TJSONDeStreamer read FDestreamer;
  end;

  { TTestJSONLocalMap }

  TTestJSONLocalMap = class(TTestJSONMapBase)
  private
    procedure DoChangeOptions(Sender: TObject; AObject: TObject; Info: PPropInfo; var Res: TJSONData);
  published
    procedure TestReuse;
    procedure TestOptionsChange;
    procedure TestOptionsChangeWhileStreaming;
    procedure TestDateTimeFormatChange;
    procedure TestExportPropertyNameOverride;
    procedure TestDoMapPropertyOverride;
    procedure TestGlobalMapIgnored;
    procedure TestSharedBetweenInstances;
    procedure TestSharedPerSettings;
    procedure TestOverrideUsesPrivateMap;
  end;

  { TTestJSONGlobalMap }

  TTestJSONGlobalMap = class(TTestJSONMapBase)
  private
    FUnknown : String;
    function DoStreamUpper(aStreamer : TJSONStreamer; aObject : TObject; aEntry : TJSONPropertyMap) : TJSONData;
    procedure DoDestreamReversed(aDestreamer : TJSONDeStreamer; aObject : TObject; aEntry : TJSONPropertyMap; aData : TJSONData);
    procedure DoUnknown(Sender : TObject; AObject : TObject; const AName : TJSONStringType; AValue : TJSONData; var Handled : Boolean);
    procedure ResetMapping;
    function NewMap(aClass : TClass) : TJSONClassMap;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestAutoRegister;
    procedure TestDefaultsUsed;
    procedure TestInstanceOptionsIgnored;
    procedure TestDefaultDateTimeFormat;
    procedure TestDefaultsChangeDropsAutoMaps;
    procedure TestClassSettingsPropagate;
    procedure TestOwnSettingsKept;
    procedure TestRenameStream;
    procedure TestRenameDestream;
    procedure TestSkip;
    procedure TestStreamOnly;
    procedure TestDestreamOnly;
    procedure TestPropertyOptions;
    procedure TestPropertyDateTimeFormat;
    procedure TestPropertyDestreamDateTimeFormat;
    procedure TestConverterStream;
    procedure TestConverterDestream;
    procedure TestHandlerStream;
    procedure TestHandlerDestream;
    procedure TestHandlerBeforeConverter;
    procedure TestFrozenEntry;
    procedure TestFrozenClassMap;
    procedure TestReplaceMap;
    procedure TestRegisterTwice;
    procedure TestUnregister;
    procedure TestClear;
    procedure TestFind;
    procedure TestCaseInsensitive;
    procedure TestCaseSensitive;
    procedure TestAltName;
    procedure TestExactWinsOverAlt;
    procedure TestExactWinsOverAltReversed;
    procedure TestOutOfOrderMembers;
    procedure TestUnknownEvent;
    procedure TestUnknownError;
    procedure TestSkippedMemberKnown;
    procedure TestNestedClassMap;
    procedure TestRoundTrip;
    procedure TestThreads;
  end;

implementation

Const
  ThreadCount = 8;
  ThreadLoops = 300;

type

  { TMapThread }

  TMapThread = class(TThread)
  private
    FError : String;
  public
    // Round trips TMapComponent with global mapping
    procedure Execute; override;
    // Message of the first failure, empty if none
    property Error : String read FError;
  end;


{ TMapThread }

procedure TMapThread.Execute;

Var
  I : Integer;
  lStreamer : TJSONStreamer;
  lDestreamer : TJSONDeStreamer;
  lSource,lTarget : TMapComponent;
  lJSON : TJSONObject;

begin
  lStreamer:=TJSONStreamer.Create(Nil);
  lDestreamer:=TJSONDeStreamer.Create(Nil);
  lSource:=TMapComponent.Create(Nil);
  try
    lStreamer.UseGlobalMapping:=True;
    lDestreamer.UseGlobalMapping:=True;
    For I:=1 to ThreadLoops do
      begin
      lSource.First:=TDice(I mod 6);
      lSource.Nested.AInteger:=I;
      lSource.Nested.AString:=IntToStr(I);
      lJSON:=lStreamer.ObjectToJSON(lSource);
      lTarget:=TMapComponent.Create(Nil);
      try
        lDestreamer.JSONToObject(lJSON,lTarget);
        if (lTarget.First<>lSource.First) or (lTarget.Nested.AInteger<>I) or (lTarget.Nested.AString<>IntToStr(I)) then
          begin
          FError:='Round trip mismatch in loop '+IntToStr(I)+': '+lJSON.AsJSON;
          Exit;
          end;
      finally
        lTarget.Free;
        lJSON.Free;
      end;
      end;
  except
    On E : Exception do
      FError:=E.ClassName+': '+E.Message;
  end;
  lSource.Free;
  lDestreamer.Free;
  lStreamer.Free;
end;


{ TPrefixStreamer }

function TPrefixStreamer.ExportPropertyName(const aName: TJSONStringType): TJSONStringType;

begin
  Result:='x_'+inherited ExportPropertyName(aName);
end;


{ TMapAccessStreamer }

function TMapAccessStreamer.ClassMapOf(aClass: TClass): TJSONClassMap;

begin
  Result:=GetClassMap(aClass);
end;


{ TPrefixMapAccessStreamer }

function TPrefixMapAccessStreamer.ExportPropertyName(const aName: TJSONStringType): TJSONStringType;

begin
  Result:='x_'+inherited ExportPropertyName(aName);
end;


{ TCountingDeStreamer }

function TCountingDeStreamer.DoMapProperty(AObject: TObject; PropInfo: PPropInfo; JSON: TJSONObject): TJSONData;

begin
  Inc(FMapCalls);
  if PropInfo^.Name='IntProp' then
    Result:=JSON.Find('Int')
  else
    Result:=inherited DoMapProperty(AObject,PropInfo,JSON);
end;


{ TUpperCaseConverter }

class function TUpperCaseConverter.StreamValue(aStreamer: TJSONStreamer; aObject: TObject; aEntry: TJSONPropertyMap): TJSONData;

begin
  Result:=TJSONString.Create(UpperCase(GetStrProp(aObject,aEntry.PropInfo)));
end;


class procedure TUpperCaseConverter.DestreamValue(aDestreamer: TJSONDeStreamer; aObject: TObject; aEntry: TJSONPropertyMap;
  aData: TJSONData);

begin
  SetStrProp(aObject,aEntry.PropInfo,LowerCase(aData.AsString));
end;


{ TTestJSONMapBase }

procedure TTestJSONMapBase.SetUp;

begin
  FStreamer:=TJSONStreamer.Create(Nil);
  FDestreamer:=TJSONDeStreamer.Create(Nil);
end;


procedure TTestJSONMapBase.TearDown;

begin
  FreeAndNil(FJSON);
  FreeAndNil(FComp);
  FreeAndNil(FStreamer);
  FreeAndNil(FDestreamer);
end;


function TTestJSONMapBase.Stream(aObject: TObject): TJSONObject;

begin
  FreeAndNil(FJSON);
  FJSON:=FStreamer.ObjectToJSON(aObject);
  Result:=FJSON;
end;


procedure TTestJSONMapBase.Destream(const aJSON: String; aObject: TObject);

begin
  FreeAndNil(FJSON);
  FJSON:=GetJSON(aJSON) as TJSONObject;
  FDestreamer.JSONToObject(FJSON,aObject);
end;


{ TTestJSONLocalMap }

procedure TTestJSONLocalMap.DoChangeOptions(Sender: TObject; AObject: TObject; Info: PPropInfo; var Res: TJSONData);

begin
  Streamer.Options:=[jsoLowerPropertyNames];
end;


procedure TTestJSONLocalMap.TestReuse;

Var
  lFirst : String;

begin
  FComp:=TMultipleComponent.Create(Nil);
  lFirst:=Stream(FComp).AsJSON;
  AssertEquals('Second stream gives the same JSON',lFirst,Stream(FComp).AsJSON);
end;


procedure TTestJSONLocalMap.TestOptionsChange;

begin
  FComp:=TMultipleComponent.Create(Nil);
  AssertNotNull('IntProp before option change',Stream(FComp).Find('IntProp'));
  Streamer.Options:=[jsoLowerPropertyNames];
  AssertNotNull('intprop after option change',Stream(FComp).Find('intprop'));
  AssertNull('No IntProp after option change',FJSON.Find('IntProp'));
end;


procedure TTestJSONLocalMap.TestOptionsChangeWhileStreaming;

begin
  FComp:=TMultipleComponent.Create(Nil);
  Streamer.OnStreamProperty:=@DoChangeOptions;
  AssertNotNull('Names of the running call keep the old options',Stream(FComp).Find('IntProp'));
  Streamer.OnStreamProperty:=Nil;
  AssertNotNull('Next call uses the new options',Stream(FComp).Find('intprop'));
end;


procedure TTestJSONLocalMap.TestDateTimeFormatChange;

Var
  lComp : TDateTimeComponent;

begin
  lComp:=TDateTimeComponent.Create(Nil);
  FComp:=lComp;
  lComp.DateTimeProp:=EncodeDate(2024,1,2);
  Streamer.Options:=[jsoDateTimeAsString];
  Streamer.DateTimeFormat:='yyyy';
  AssertEquals('First format','2024',Stream(FComp).Get('DateTimeProp',''));
  Streamer.DateTimeFormat:='mm';
  AssertEquals('Changed format','01',Stream(FComp).Get('DateTimeProp',''));
end;


procedure TTestJSONLocalMap.TestExportPropertyNameOverride;

begin
  FreeAndNil(FStreamer);
  FStreamer:=TPrefixStreamer.Create(Nil);
  FComp:=TMultipleComponent.Create(Nil);
  AssertNotNull('Overridden ExportPropertyName is used',Stream(FComp).Find('x_IntProp'));
end;


procedure TTestJSONLocalMap.TestDoMapPropertyOverride;

Var
  lComp : TMultipleComponent;
  lDestreamer : TCountingDeStreamer;

begin
  FreeAndNil(FDestreamer);
  lDestreamer:=TCountingDeStreamer.Create(Nil);
  FDestreamer:=lDestreamer;
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  Destream('{"Int":42,"StringProp":"abc"}',lComp);
  AssertEquals('Overridden DoMapProperty maps Int',42,lComp.IntProp);
  AssertEquals('Inherited mapping still works','abc',lComp.StringProp);
  AssertEquals('DoMapProperty called for every property',7,lDestreamer.MapCalls);
end;


procedure TTestJSONLocalMap.TestGlobalMapIgnored;

Var
  lMap : TJSONClassMap;

begin
  JSONMapping.Clear;
  try
    lMap:=JSONMapping.CreateClassMap(TMultipleComponent);
    lMap.Find('IntProp').JSONName:='int';
    JSONMapping.RegisterClassMap(lMap);
    FComp:=TMultipleComponent.Create(Nil);
    AssertNotNull('Instance without UseGlobalMapping ignores the global map',Stream(FComp).Find('IntProp'));
  finally
    JSONMapping.Clear;
  end;
end;


procedure TTestJSONLocalMap.TestSharedBetweenInstances;

Var
  lFirst,lSecond : TMapAccessStreamer;

begin
  lFirst:=TMapAccessStreamer.Create(Nil);
  lSecond:=TMapAccessStreamer.Create(Nil);
  try
    AssertSame('Instances with equal settings share the map',lFirst.ClassMapOf(TMultipleComponent),lSecond.ClassMapOf(TMultipleComponent));
    AssertTrue('Shared map is frozen',lFirst.ClassMapOf(TMultipleComponent).Frozen);
    AssertNull('Shared maps are not in the global mapping',JSONMapping.FindClassMap(TMultipleComponent));
  finally
    lFirst.Free;
    lSecond.Free;
  end;
end;


procedure TTestJSONLocalMap.TestSharedPerSettings;

Var
  lFirst,lSecond : TMapAccessStreamer;

begin
  lFirst:=TMapAccessStreamer.Create(Nil);
  lSecond:=TMapAccessStreamer.Create(Nil);
  try
    lSecond.Options:=[jsoLowerPropertyNames];
    AssertNotSame('Different options give different maps',lFirst.ClassMapOf(TMultipleComponent),lSecond.ClassMapOf(TMultipleComponent));
    lSecond.Options:=[];
    lSecond.DateTimeFormat:='yyyy';
    AssertNotSame('Different date/time formats give different maps',lFirst.ClassMapOf(TMultipleComponent),lSecond.ClassMapOf(TMultipleComponent));
  finally
    lFirst.Free;
    lSecond.Free;
  end;
end;


procedure TTestJSONLocalMap.TestOverrideUsesPrivateMap;

Var
  lFirst,lSecond : TMapAccessStreamer;

begin
  lFirst:=TPrefixMapAccessStreamer.Create(Nil);
  lSecond:=TPrefixMapAccessStreamer.Create(Nil);
  try
    AssertNotSame('Overridden ExportPropertyName gives a map per instance',lFirst.ClassMapOf(TMultipleComponent),lSecond.ClassMapOf(TMultipleComponent));
    AssertSame('Private map is reused by its instance',lFirst.ClassMapOf(TMultipleComponent),lFirst.ClassMapOf(TMultipleComponent));
    AssertEquals('Private map has the exported name','x_IntProp',lFirst.ClassMapOf(TMultipleComponent).Find('IntProp').StreamName);
  finally
    lFirst.Free;
    lSecond.Free;
  end;
end;


{ TTestJSONGlobalMap }

function TTestJSONGlobalMap.DoStreamUpper(aStreamer: TJSONStreamer; aObject: TObject; aEntry: TJSONPropertyMap): TJSONData;

begin
  Result:=TJSONString.Create('handler:'+GetStrProp(aObject,aEntry.PropInfo));
end;


procedure TTestJSONGlobalMap.DoDestreamReversed(aDestreamer: TJSONDeStreamer; aObject: TObject; aEntry: TJSONPropertyMap;
  aData: TJSONData);

begin
  SetStrProp(aObject,aEntry.PropInfo,ReverseString(aData.AsString));
end;


procedure TTestJSONGlobalMap.DoUnknown(Sender: TObject; AObject: TObject; const AName: TJSONStringType; AValue: TJSONData;
  var Handled: Boolean);

begin
  FUnknown:=FUnknown+AName+';';
  Handled:=True;
end;


procedure TTestJSONGlobalMap.ResetMapping;

begin
  JSONMapping.StreamOptions:=[];
  JSONMapping.DestreamOptions:=[];
  JSONMapping.DateTimeFormat:='';
  JSONMapping.Clear;
end;


function TTestJSONGlobalMap.NewMap(aClass: TClass): TJSONClassMap;

begin
  Result:=JSONMapping.CreateClassMap(aClass);
end;


procedure TTestJSONGlobalMap.SetUp;

begin
  inherited SetUp;
  ResetMapping;
  FUnknown:='';
  Streamer.UseGlobalMapping:=True;
  Destreamer.UseGlobalMapping:=True;
end;


procedure TTestJSONGlobalMap.TearDown;

begin
  inherited TearDown;
  ResetMapping;
end;


procedure TTestJSONGlobalMap.TestAutoRegister;

Var
  lMap : TJSONClassMap;

begin
  AssertNull('No map before streaming',JSONMapping.FindClassMap(TMultipleComponent));
  FComp:=TMultipleComponent.Create(Nil);
  Stream(FComp);
  lMap:=JSONMapping.FindClassMap(TMultipleComponent);
  AssertNotNull('Map registered by streaming',lMap);
  AssertTrue('Map is marked as created automatically',lMap.AutoCreated);
  AssertTrue('Registered map is frozen',lMap.Frozen);
  AssertSame('GetClassMap returns the registered map',lMap,JSONMapping.GetClassMap(TMultipleComponent));
end;


procedure TTestJSONGlobalMap.TestDefaultsUsed;

Var
  lComp : TMultipleComponent;

begin
  JSONMapping.StreamOptions:=[jsoEnumeratedAsInteger];
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  lComp.Dice:=three;
  AssertEquals('Global default streams enum as integer',Ord(three),Stream(FComp).Get('Dice',-1));
end;


procedure TTestJSONGlobalMap.TestInstanceOptionsIgnored;

Var
  lComp : TMultipleComponent;

begin
  Streamer.Options:=[jsoEnumeratedAsInteger,jsoLowerPropertyNames];
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  lComp.Dice:=three;
  AssertEquals('Instance options are ignored','three',Stream(FComp).Get('Dice',''));
end;


procedure TTestJSONGlobalMap.TestDefaultDateTimeFormat;

Var
  lComp : TDateTimeComponent;

begin
  JSONMapping.StreamOptions:=[jsoDateTimeAsString];
  JSONMapping.DateTimeFormat:='yyyy';
  lComp:=TDateTimeComponent.Create(Nil);
  FComp:=lComp;
  lComp.DateTimeProp:=EncodeDate(2024,1,2);
  AssertEquals('Global date/time format','2024',Stream(FComp).Get('DateTimeProp',''));
end;


procedure TTestJSONGlobalMap.TestDefaultsChangeDropsAutoMaps;

begin
  JSONMapping.GetClassMap(TEnumComponent);
  JSONMapping.RegisterClassMap(NewMap(TMultipleComponent));
  JSONMapping.StreamOptions:=[jsoLowerPropertyNames];
  AssertNull('Automatic map dropped',JSONMapping.FindClassMap(TEnumComponent));
  AssertNotNull('Registered map kept',JSONMapping.FindClassMap(TMultipleComponent));
  AssertTrue('New automatic map uses the new defaults',jsoLowerPropertyNames in JSONMapping.GetClassMap(TEnumComponent).StreamOptions);
end;


procedure TTestJSONGlobalMap.TestClassSettingsPropagate;

Var
  lMap : TJSONClassMap;

begin
  lMap:=NewMap(TMultipleComponent);
  try
    lMap.StreamOptions:=[jsoEnumeratedAsInteger];
    lMap.DateTimeFormat:='yyyy';
    AssertTrue('Entry follows class stream options',jsoEnumeratedAsInteger in lMap.Find('Dice').StreamOptions);
    AssertEquals('Entry follows class date/time format','yyyy',lMap.Find('Dice').DateTimeFormat);
  finally
    lMap.Free;
  end;
end;


procedure TTestJSONGlobalMap.TestOwnSettingsKept;

Var
  lMap : TJSONClassMap;

begin
  lMap:=NewMap(TMultipleComponent);
  try
    lMap.Find('Dice').StreamOptions:=[jsoSetAsString];
    lMap.StreamOptions:=[jsoEnumeratedAsInteger];
    AssertTrue('Own entry options kept',lMap.Find('Dice').StreamOptions=[jsoSetAsString]);
    AssertTrue('Other entries follow the class',lMap.Find('Throw').StreamOptions=[jsoEnumeratedAsInteger]);
  finally
    lMap.Free;
  end;
end;


procedure TTestJSONGlobalMap.TestRenameStream;

Var
  lMap : TJSONClassMap;

begin
  lMap:=NewMap(TMultipleComponent);
  lMap.Find('IntProp').JSONName:='int';
  JSONMapping.RegisterClassMap(lMap);
  FComp:=TMultipleComponent.Create(Nil);
  AssertNotNull('Renamed member',Stream(FComp).Find('int'));
  AssertNull('Original name absent',FJSON.Find('IntProp'));
end;


procedure TTestJSONGlobalMap.TestRenameDestream;

Var
  lMap : TJSONClassMap;
  lComp : TMultipleComponent;

begin
  lMap:=NewMap(TMultipleComponent);
  lMap.Find('IntProp').JSONName:='int';
  JSONMapping.RegisterClassMap(lMap);
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  Destream('{"int":12}',lComp);
  AssertEquals('Renamed member destreamed',12,lComp.IntProp);
  Destream('{"IntProp":13}',lComp);
  AssertEquals('Original name no longer matches',12,lComp.IntProp);
end;


procedure TTestJSONGlobalMap.TestSkip;

Var
  lMap : TJSONClassMap;
  lComp : TMultipleComponent;

begin
  lMap:=NewMap(TMultipleComponent);
  lMap.Find('IntProp').Direction:=jmdSkip;
  JSONMapping.RegisterClassMap(lMap);
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  lComp.IntProp:=5;
  AssertNull('Skipped property not streamed',Stream(FComp).Find('IntProp'));
  Destream('{"IntProp":12}',lComp);
  AssertEquals('Skipped property not destreamed',5,lComp.IntProp);
end;


procedure TTestJSONGlobalMap.TestStreamOnly;

Var
  lMap : TJSONClassMap;
  lComp : TMultipleComponent;

begin
  lMap:=NewMap(TMultipleComponent);
  lMap.Find('IntProp').Direction:=jmdStreamOnly;
  JSONMapping.RegisterClassMap(lMap);
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  lComp.IntProp:=5;
  AssertEquals('Stream-only property streamed',5,Stream(FComp).Get('IntProp',0));
  Destream('{"IntProp":12}',lComp);
  AssertEquals('Stream-only property not destreamed',5,lComp.IntProp);
end;


procedure TTestJSONGlobalMap.TestDestreamOnly;

Var
  lMap : TJSONClassMap;
  lComp : TMultipleComponent;

begin
  lMap:=NewMap(TMultipleComponent);
  lMap.Find('IntProp').Direction:=jmdDestreamOnly;
  JSONMapping.RegisterClassMap(lMap);
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  AssertNull('Destream-only property not streamed',Stream(FComp).Find('IntProp'));
  Destream('{"IntProp":12}',lComp);
  AssertEquals('Destream-only property destreamed',12,lComp.IntProp);
end;


procedure TTestJSONGlobalMap.TestPropertyOptions;

Var
  lMap : TJSONClassMap;
  lComp : TMapComponent;

begin
  lMap:=NewMap(TMapComponent);
  lMap.Find('First').StreamOptions:=[jsoEnumeratedAsInteger];
  JSONMapping.RegisterClassMap(lMap);
  lComp:=TMapComponent.Create(Nil);
  FComp:=lComp;
  lComp.First:=four;
  lComp.Second:=five;
  Stream(FComp);
  AssertEquals('First uses its own options',Ord(four),FJSON.Get('First',-1));
  AssertEquals('Second uses the class options','five',FJSON.Get('Second',''));
end;


procedure TTestJSONGlobalMap.TestPropertyDateTimeFormat;

Var
  lMap : TJSONClassMap;
  lComp : TMapComponent;

begin
  lMap:=NewMap(TMapComponent);
  lMap.Find('When').StreamOptions:=[jsoDateTimeAsString];
  lMap.Find('When').DateTimeFormat:='yyyy';
  JSONMapping.RegisterClassMap(lMap);
  lComp:=TMapComponent.Create(Nil);
  FComp:=lComp;
  lComp.When:=EncodeDate(2024,1,2);
  AssertEquals('Property date/time format','2024',Stream(FComp).Get('When',''));
end;


procedure TTestJSONGlobalMap.TestPropertyDestreamDateTimeFormat;

Var
  lMap : TJSONClassMap;
  lComp : TMapComponent;

begin
  lMap:=NewMap(TMapComponent);
  lMap.Find('When').DateTimeFormat:='yyyymmdd';
  JSONMapping.RegisterClassMap(lMap);
  lComp:=TMapComponent.Create(Nil);
  FComp:=lComp;
  Destream('{"When":"20240102"}',lComp);
  AssertEquals('Property date/time format used for reading',EncodeDate(2024,1,2),lComp.When,1e-9);
end;


procedure TTestJSONGlobalMap.TestConverterStream;

Var
  lMap : TJSONClassMap;
  lComp : TMultipleComponent;

begin
  lMap:=NewMap(TMultipleComponent);
  lMap.Find('StringProp').Converter:=TUpperCaseConverter;
  JSONMapping.RegisterClassMap(lMap);
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  lComp.StringProp:='abc';
  AssertEquals('Converter value','ABC',Stream(FComp).Get('StringProp',''));
end;


procedure TTestJSONGlobalMap.TestConverterDestream;

Var
  lMap : TJSONClassMap;
  lComp : TMultipleComponent;

begin
  lMap:=NewMap(TMultipleComponent);
  lMap.Find('StringProp').Converter:=TUpperCaseConverter;
  JSONMapping.RegisterClassMap(lMap);
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  Destream('{"StringProp":"ABC"}',lComp);
  AssertEquals('Converter stored value','abc',lComp.StringProp);
end;


procedure TTestJSONGlobalMap.TestHandlerStream;

Var
  lMap : TJSONClassMap;
  lComp : TMultipleComponent;

begin
  lMap:=NewMap(TMultipleComponent);
  lMap.Find('StringProp').OnStream:=@DoStreamUpper;
  JSONMapping.RegisterClassMap(lMap);
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  lComp.StringProp:='abc';
  AssertEquals('Handler value','handler:abc',Stream(FComp).Get('StringProp',''));
end;


procedure TTestJSONGlobalMap.TestHandlerDestream;

Var
  lMap : TJSONClassMap;
  lComp : TMultipleComponent;

begin
  lMap:=NewMap(TMultipleComponent);
  lMap.Find('StringProp').OnDestream:=@DoDestreamReversed;
  JSONMapping.RegisterClassMap(lMap);
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  Destream('{"StringProp":"abc"}',lComp);
  AssertEquals('Handler stored value','cba',lComp.StringProp);
end;


procedure TTestJSONGlobalMap.TestHandlerBeforeConverter;

Var
  lMap : TJSONClassMap;
  lComp : TMultipleComponent;

begin
  lMap:=NewMap(TMultipleComponent);
  lMap.Find('StringProp').Converter:=TUpperCaseConverter;
  lMap.Find('StringProp').OnStream:=@DoStreamUpper;
  lMap.Find('StringProp').OnDestream:=@DoDestreamReversed;
  JSONMapping.RegisterClassMap(lMap);
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  lComp.StringProp:='abc';
  AssertEquals('Stream handler used before converter','handler:abc',Stream(FComp).Get('StringProp',''));
  Destream('{"StringProp":"XYZ"}',lComp);
  AssertEquals('Destream handler used before converter','ZYX',lComp.StringProp);
end;


procedure TTestJSONGlobalMap.TestFrozenEntry;

Var
  lMap : TJSONClassMap;
  lRaised : Boolean;

begin
  lMap:=JSONMapping.GetClassMap(TMultipleComponent);
  lRaised:=False;
  try
    lMap.Find('IntProp').JSONName:='int';
  except
    On E : EJSONRTTI do
      lRaised:=True;
  end;
  AssertTrue('Changing an entry of a frozen map raises EJSONRTTI',lRaised);
  AssertEquals('Name unchanged','IntProp',lMap.Find('IntProp').JSONName);
end;


procedure TTestJSONGlobalMap.TestFrozenClassMap;

Var
  lMap : TJSONClassMap;
  lRaised : Boolean;

begin
  lMap:=JSONMapping.GetClassMap(TMultipleComponent);
  lRaised:=False;
  try
    lMap.StreamOptions:=[jsoEnumeratedAsInteger];
  except
    On E : EJSONRTTI do
      lRaised:=True;
  end;
  AssertTrue('Changing a frozen class map raises EJSONRTTI',lRaised);
end;


procedure TTestJSONGlobalMap.TestReplaceMap;

Var
  lMap,lCopy : TJSONClassMap;

begin
  lMap:=NewMap(TMultipleComponent);
  lMap.Find('IntProp').JSONName:='a';
  JSONMapping.RegisterClassMap(lMap);
  lCopy:=lMap.Clone;
  AssertFalse('Copy is not frozen',lCopy.Frozen);
  AssertEquals('Copy has the customised name','a',lCopy.Find('IntProp').JSONName);
  lCopy.Find('IntProp').JSONName:='b';
  JSONMapping.RegisterClassMap(lCopy);
  AssertSame('Copy replaces the map',lCopy,JSONMapping.FindClassMap(TMultipleComponent));
  FComp:=TMultipleComponent.Create(Nil);
  AssertNotNull('New name used',Stream(FComp).Find('b'));
  AssertNull('Old name gone',FJSON.Find('a'));
end;


procedure TTestJSONGlobalMap.TestRegisterTwice;

Var
  lMap : TJSONClassMap;
  lRaised : Boolean;

begin
  lMap:=NewMap(TMultipleComponent);
  JSONMapping.RegisterClassMap(lMap);
  lRaised:=False;
  try
    JSONMapping.RegisterClassMap(lMap);
  except
    On E : EJSONRTTI do
      lRaised:=True;
  end;
  AssertTrue('Registering the same map twice raises EJSONRTTI',lRaised);
end;


procedure TTestJSONGlobalMap.TestUnregister;

Var
  lMap : TJSONClassMap;

begin
  lMap:=NewMap(TMultipleComponent);
  lMap.Find('IntProp').JSONName:='int';
  JSONMapping.RegisterClassMap(lMap);
  JSONMapping.UnregisterClass(TMultipleComponent);
  AssertNull('Map removed',JSONMapping.FindClassMap(TMultipleComponent));
  FComp:=TMultipleComponent.Create(Nil);
  AssertNotNull('Default name after unregistering',Stream(FComp).Find('IntProp'));
end;


procedure TTestJSONGlobalMap.TestClear;

begin
  JSONMapping.GetClassMap(TEnumComponent);
  JSONMapping.RegisterClassMap(NewMap(TMultipleComponent));
  JSONMapping.Clear;
  AssertNull('Automatic map removed',JSONMapping.FindClassMap(TEnumComponent));
  AssertNull('Registered map removed',JSONMapping.FindClassMap(TMultipleComponent));
end;


procedure TTestJSONGlobalMap.TestFind;

Var
  lMap : TJSONClassMap;

begin
  lMap:=JSONMapping.GetClassMap(TMultipleComponent);
  AssertNotNull('Find is case insensitive',lMap.Find('intprop'));
  AssertEquals('Entry property name','IntProp',lMap.Find('intprop').PropertyName);
  AssertNull('Unknown property',lMap.Find('Bogus'));
  AssertEquals('Entries are sorted','CurrencyProp',lMap[0].PropertyName);
  AssertTrue('Entry kind',lMap.Find('Dice').Kind=tkEnumeration);
end;


procedure TTestJSONGlobalMap.TestCaseInsensitive;

Var
  lComp : TMultipleComponent;

begin
  JSONMapping.DestreamOptions:=[jdoCaseInsensitive];
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  Destream('{"intprop":3,"STRINGPROP":"x"}',lComp);
  AssertEquals('Integer matched case insensitive',3,lComp.IntProp);
  AssertEquals('String matched case insensitive','x',lComp.StringProp);
end;


procedure TTestJSONGlobalMap.TestCaseSensitive;

Var
  lComp : TMultipleComponent;

begin
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  lComp.IntProp:=1;
  Destream('{"intprop":3}',lComp);
  AssertEquals('Names are case sensitive by default',1,lComp.IntProp);
end;


procedure TTestJSONGlobalMap.TestAltName;

Var
  lComp : TKeywordComponent;

begin
  JSONMapping.DestreamOptions:=[jdoStripUnderscorePrefix];
  lComp:=TKeywordComponent.Create(Nil);
  FComp:=lComp;
  Destream('{"type":"t","end":7}',lComp);
  AssertEquals('type matches _type','t',lComp._type);
  AssertEquals('end matches _end',7,lComp._end);
end;


procedure TTestJSONGlobalMap.TestExactWinsOverAlt;

Var
  lComp : TKeywordComponent;

begin
  JSONMapping.DestreamOptions:=[jdoStripUnderscorePrefix];
  lComp:=TKeywordComponent.Create(Nil);
  FComp:=lComp;
  Destream('{"type":"alt","_type":"exact"}',lComp);
  AssertEquals('Exact name wins over the name without underscore','exact',lComp._type);
end;


procedure TTestJSONGlobalMap.TestExactWinsOverAltReversed;

Var
  lComp : TKeywordComponent;

begin
  JSONMapping.DestreamOptions:=[jdoStripUnderscorePrefix];
  lComp:=TKeywordComponent.Create(Nil);
  FComp:=lComp;
  Destream('{"_type":"exact","type":"alt"}',lComp);
  AssertEquals('Exact name wins regardless of member order','exact',lComp._type);
end;


procedure TTestJSONGlobalMap.TestOutOfOrderMembers;

Var
  lComp : TMultipleComponent;

begin
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  Destream('{"StringProp":"s","Throw":["one"],"IntProp":9,"Dice":"six","CurrencyProp":1.5}',lComp);
  AssertEquals('IntProp','9',IntToStr(lComp.IntProp));
  AssertEquals('StringProp','s',lComp.StringProp);
  AssertTrue('Dice',lComp.Dice=six);
  AssertTrue('Throw',lComp.Throw=[one]);
  AssertTrue('CurrencyProp',lComp.CurrencyProp=1.5);
end;


procedure TTestJSONGlobalMap.TestUnknownEvent;

Var
  lComp : TMultipleComponent;

begin
  Destreamer.OnUnknownProperty:=@DoUnknown;
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  Destream('{"IntProp":1,"Bogus":2,"Other":3}',lComp);
  AssertEquals('Unknown members reported','Bogus;Other;',FUnknown);
  AssertEquals('Known member restored',1,lComp.IntProp);
end;


procedure TTestJSONGlobalMap.TestUnknownError;

Var
  lComp : TMultipleComponent;
  lRaised : Boolean;

begin
  JSONMapping.DestreamOptions:=[jdoErrorOnUnknownProperty];
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  lRaised:=False;
  try
    Destream('{"IntProp":1,"Bogus":2}',lComp);
  except
    On E : EJSONRTTI do
      lRaised:=True;
  end;
  AssertTrue('Unknown member raises EJSONRTTI',lRaised);
end;


procedure TTestJSONGlobalMap.TestSkippedMemberKnown;

Var
  lMap : TJSONClassMap;
  lComp : TMultipleComponent;

begin
  JSONMapping.DestreamOptions:=[jdoErrorOnUnknownProperty];
  lMap:=NewMap(TMultipleComponent);
  lMap.Find('IntProp').Direction:=jmdSkip;
  JSONMapping.RegisterClassMap(lMap);
  lComp:=TMultipleComponent.Create(Nil);
  FComp:=lComp;
  Destream('{"IntProp":1}',lComp);
  AssertEquals('Member of a skipped property is not unknown',1,lComp.IntProp);
end;


procedure TTestJSONGlobalMap.TestNestedClassMap;

Var
  lMap : TJSONClassMap;
  lComp : TMapComponent;
  lNested : TJSONObject;

begin
  lMap:=NewMap(TTestPersistent1);
  lMap.StreamOptions:=[jsoLowerPropertyNames];
  JSONMapping.RegisterClassMap(lMap);
  lComp:=TMapComponent.Create(Nil);
  FComp:=lComp;
  lComp.Nested.AInteger:=4;
  Stream(FComp);
  AssertNotNull('Outer names keep the defaults',FJSON.Find('Nested'));
  lNested:=FJSON.Objects['Nested'];
  AssertEquals('Nested object uses its own class map',4,lNested.Get('ainteger',0));
end;


procedure TTestJSONGlobalMap.TestRoundTrip;

Var
  lSource,lTarget : TMapComponent;

begin
  JSONMapping.StreamOptions:=[jsoDateTimeAsString];
  lSource:=TMapComponent.Create(Nil);
  FComp:=lSource;
  lSource.First:=two;
  lSource.Second:=six;
  lSource.When:=EncodeDateTime(2024,5,6,7,8,9,0);
  lSource.Nested.AInteger:=11;
  lSource.Nested.AString:='nested';
  Stream(lSource);
  lTarget:=TMapComponent.Create(Nil);
  try
    Destreamer.JSONToObject(FJSON,lTarget);
    AssertTrue('First',lTarget.First=two);
    AssertTrue('Second',lTarget.Second=six);
    AssertEquals('When',lSource.When,lTarget.When,1e-6);
    AssertEquals('Nested integer',11,lTarget.Nested.AInteger);
    AssertEquals('Nested string','nested',lTarget.Nested.AString);
  finally
    lTarget.Free;
  end;
end;


procedure TTestJSONGlobalMap.TestThreads;

Var
  lThreads : Array[1..ThreadCount] of TMapThread;
  lMap : TJSONClassMap;
  I : Integer;
  lErrors : String;

begin
  For I:=1 to ThreadCount do
    lThreads[I]:=TMapThread.Create(False);
  For I:=1 to ThreadLoops do
    begin
    lMap:=JSONMapping.CreateClassMap(TEnumComponent);
    JSONMapping.RegisterClassMap(lMap);
    if (I mod 3)=0 then
      JSONMapping.UnregisterClass(TEnumComponent);
    if (I mod 10)=0 then
      JSONMapping.DestreamOptions:=[];
    end;
  lErrors:='';
  For I:=1 to ThreadCount do
    begin
    lThreads[I].WaitFor;
    lErrors:=lErrors+lThreads[I].Error;
    lThreads[I].Free;
    end;
  AssertEquals('No errors in threads','',lErrors);
end;


initialization
  RegisterTests([TTestJSONLocalMap,TTestJSONGlobalMap]);
end.
