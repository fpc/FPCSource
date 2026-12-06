unit testjsonrttilist;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, typinfo, fpjson, contnrs, fgl, generics.collections,
  testcomps, fpjsonrtti;

type

  { TListItem }

  TListItem = class(TPersistent)
  private
    class var FDestroyCount : Integer;
  private
    FName: String;
    FValue: Integer;
  public
    // Counts destroyed items
    destructor Destroy; override;
    // Number of items destroyed since the last reset
    class property DestroyCount : Integer read FDestroyCount write FDestroyCount;
  published
    property Name : String read FName write FName;
    property Value : Integer read FValue write FValue;
  end;

  TFPGItemList = specialize TFPGObjectList<TListItem>;
  TGenItemList = specialize TObjectList<TListItem>;

  // Descendant without its own registration
  TDerivedFPGItemList = class(TFPGItemList);

  TFPGItemListManipulator = specialize TJSONGObjectListManipulator<TFPGItemList,TListItem>;
  TGenItemListManipulator = specialize TJSONGObjectListManipulator<TGenItemList,TListItem>;

  { TCountingManipulator }

  TCountingManipulator = class(TFPGItemListManipulator)
  private
    class var FAddCount : Integer;
  public
    // Counts added items
    procedure AddItem(aList, aItem : TObject); override;
    // Number of items added since the last reset
    class property AddCount : Integer read FAddCount write FAddCount;
  end;

  { TListContainer }

  TListContainer = class(TComponent)
  private
    FDerivedList: TDerivedFPGItemList;
    FFPGList: TFPGItemList;
    FFPObjectList: TFPObjectList;
    FGenList: TGenItemList;
    FPlainList: contnrs.TObjectList;
  public
    // Creates the lists; PlainList does not own its items
    constructor Create(aOwner : TComponent); override;
    // Frees the lists
    destructor Destroy; override;
  published
    property FPObjectList : TFPObjectList read FFPObjectList;
    property FPGList : TFPGItemList read FFPGList;
    property GenList : TGenItemList read FGenList;
    property DerivedList : TDerivedFPGItemList read FDerivedList;
    property PlainList : contnrs.TObjectList read FPlainList;
  end;

  { TTestJSONLists }

  TTestJSONLists = class(TTestCase)
  private
    FStreamer : TJSONStreamer;
    FDestreamer : TJSONDeStreamer;
    FJSON : TJSONData;
    FContainer : TListContainer;
    procedure DoGetObject(Sender : TObject; AObject : TObject; Info : PPropInfo; AData : TJSONObject; DataName : TJSONStringType; var AValue : TObject);
    function NewItem(const aName : String; aValue : Integer) : TListItem;
    function StreamContainer : TJSONObject;
    procedure DestreamContainer(const aJSON : String);
    procedure ResetRegistrations;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestDefaultRegistrations;
    procedure TestStreamFPObjectList;
    procedure TestStreamFPGList;
    procedure TestStreamGenericList;
    procedure TestStreamUnregistered;
    procedure TestStreamNilItem;
    procedure TestStreamTopLevel;
    procedure TestDestreamFPGList;
    procedure TestDestreamGenericList;
    procedure TestDestreamTopLevelArray;
    procedure TestDestreamTopLevelObjectsKey;
    procedure TestDestreamNullItem;
    procedure TestDestreamInvalidItem;
    procedure TestItemClassFromRegistration;
    procedure TestItemClassFromPropertyMap;
    procedure TestPropertyMapBeforeRegistration;
    procedure TestOnGetObjectFirst;
    procedure TestNoItemClass;
    procedure TestAncestorResolution;
    procedure TestDescendantOwnManipulator;
    procedure TestReplaceRegistration;
    procedure TestUnregister;
    procedure TestFreeReplacedNotOwned;
    procedure TestOwnedItemsNotFreedTwice;
    procedure TestNullClearsList;
    procedure TestObjectListWrapper;
    procedure TestRoundTrip;
    procedure TestThreads;
  end;

implementation

Const
  ThreadCount = 4;
  ThreadLoops = 300;

type

  { TListThread }

  TListThread = class(TThread)
  private
    FError : String;
  public
    // Round trips the FPGList of a TListContainer
    procedure Execute; override;
    // Message of the first failure, empty if none
    property Error : String read FError;
  end;


{ TListThread }

procedure TListThread.Execute;

Var
  I : Integer;
  lStreamer : TJSONStreamer;
  lDestreamer : TJSONDeStreamer;
  lSource,lTarget : TListContainer;
  lItem : TListItem;
  lJSON : TJSONObject;

begin
  lStreamer:=TJSONStreamer.Create(Nil);
  lDestreamer:=TJSONDeStreamer.Create(Nil);
  lSource:=TListContainer.Create(Nil);
  try
    For I:=1 to ThreadLoops do
      begin
      lItem:=TListItem.Create;
      lItem.Value:=I;
      lSource.FPGList.Add(lItem);
      lJSON:=lStreamer.ObjectToJSON(lSource);
      lTarget:=TListContainer.Create(Nil);
      try
        lDestreamer.JSONToObject(lJSON,lTarget);
        if (lTarget.FPGList.Count<>I) or (lTarget.FPGList[I-1].Value<>I) then
          begin
          FError:='Round trip mismatch in loop '+IntToStr(I);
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


{ TListItem }

destructor TListItem.Destroy;

begin
  Inc(FDestroyCount);
  inherited Destroy;
end;


{ TCountingManipulator }

procedure TCountingManipulator.AddItem(aList, aItem: TObject);

begin
  Inc(FAddCount);
  inherited AddItem(aList,aItem);
end;


{ TListContainer }

constructor TListContainer.Create(aOwner: TComponent);

begin
  inherited Create(aOwner);
  FFPObjectList:=TFPObjectList.Create(True);
  FFPGList:=TFPGItemList.Create(True);
  FGenList:=TGenItemList.Create(True);
  FDerivedList:=TDerivedFPGItemList.Create(True);
  FPlainList:=contnrs.TObjectList.Create(False);
end;


destructor TListContainer.Destroy;

begin
  FreeAndNil(FFPObjectList);
  FreeAndNil(FFPGList);
  FreeAndNil(FGenList);
  FreeAndNil(FDerivedList);
  FreeAndNil(FPlainList);
  inherited Destroy;
end;


{ TTestJSONLists }

procedure TTestJSONLists.DoGetObject(Sender: TObject; AObject: TObject; Info: PPropInfo; AData: TJSONObject;
  DataName: TJSONStringType; var AValue: TObject);

begin
  AValue:=TListItem.Create;
  TListItem(AValue).Name:='from event';
end;


function TTestJSONLists.NewItem(const aName: String; aValue: Integer): TListItem;

begin
  Result:=TListItem.Create;
  Result.Name:=aName;
  Result.Value:=aValue;
end;


function TTestJSONLists.StreamContainer: TJSONObject;

begin
  FreeAndNil(FJSON);
  Result:=FStreamer.ObjectToJSON(FContainer);
  FJSON:=Result;
end;


procedure TTestJSONLists.DestreamContainer(const aJSON: String);

begin
  FreeAndNil(FJSON);
  FJSON:=GetJSON(aJSON);
  FDestreamer.JSONToObject(FJSON as TJSONObject,FContainer);
end;


procedure TTestJSONLists.ResetRegistrations;

begin
  JSONMapping.UnregisterListClass(TFPGItemList);
  JSONMapping.UnregisterListClass(TGenItemList);
  JSONMapping.UnregisterListClass(TDerivedFPGItemList);
  JSONMapping.RegisterListClass(contnrs.TObjectList,TJSONObjectListManipulator.Create);
  JSONMapping.RegisterListClass(TFPObjectList,TJSONFPObjectListManipulator.Create);
  JSONMapping.Clear;
end;


procedure TTestJSONLists.SetUp;

begin
  ResetRegistrations;
  JSONMapping.RegisterListClass(TFPGItemList,TFPGItemListManipulator.Create);
  JSONMapping.RegisterListClass(TGenItemList,TGenItemListManipulator.Create);
  FStreamer:=TJSONStreamer.Create(Nil);
  FDestreamer:=TJSONDeStreamer.Create(Nil);
  FContainer:=TListContainer.Create(Nil);
  TListItem.DestroyCount:=0;
  TCountingManipulator.AddCount:=0;
end;


procedure TTestJSONLists.TearDown;

begin
  FreeAndNil(FJSON);
  FreeAndNil(FContainer);
  FreeAndNil(FStreamer);
  FreeAndNil(FDestreamer);
  ResetRegistrations;
end;


procedure TTestJSONLists.TestDefaultRegistrations;

begin
  AssertNotNull('TObjectList is registered',JSONMapping.FindListDef(contnrs.TObjectList));
  AssertNotNull('TFPObjectList is registered',JSONMapping.FindListDef(TFPObjectList));
  AssertNotNull('TComponentList uses the TObjectList registration',JSONMapping.FindListDef(TComponentList));
  AssertSame('Descendant resolves to the ancestor definition',JSONMapping.FindListDef(contnrs.TObjectList),JSONMapping.FindListDef(TComponentList));
  AssertNull('TFPList is not registered',JSONMapping.FindListDef(TFPList));
  AssertNull('A plain class is no list',JSONMapping.FindListDef(TListItem));
end;


procedure TTestJSONLists.TestStreamFPObjectList;

Var
  lArray : TJSONArray;

begin
  FContainer.FPObjectList.Add(NewItem('a',1));
  FContainer.FPObjectList.Add(NewItem('b',2));
  lArray:=StreamContainer.Arrays['FPObjectList'];
  AssertEquals('Item count',2,lArray.Count);
  AssertEquals('Second item value',2,lArray.Objects[1].Get('Value',0));
end;


procedure TTestJSONLists.TestStreamFPGList;

Var
  lArray : TJSONArray;

begin
  FContainer.FPGList.Add(NewItem('a',1));
  lArray:=StreamContainer.Arrays['FPGList'];
  AssertEquals('Item count',1,lArray.Count);
  AssertEquals('Item name','a',lArray.Objects[0].Get('Name',''));
end;


procedure TTestJSONLists.TestStreamGenericList;

Var
  lArray : TJSONArray;

begin
  FContainer.GenList.Add(NewItem('g',7));
  lArray:=StreamContainer.Arrays['GenList'];
  AssertEquals('Item count',1,lArray.Count);
  AssertEquals('Item value',7,lArray.Objects[0].Get('Value',0));
end;


procedure TTestJSONLists.TestStreamUnregistered;

begin
  JSONMapping.UnregisterListClass(TGenItemList);
  FContainer.GenList.Add(NewItem('g',7));
  AssertTrue('Unregistered list is streamed as an object',StreamContainer.Types['GenList']=jtObject);
end;


procedure TTestJSONLists.TestStreamNilItem;

begin
  FContainer.FPObjectList.Add(Nil);
  AssertTrue('Nil item is streamed as null',StreamContainer.Arrays['FPObjectList'].Types[0]=jtNull);
end;


procedure TTestJSONLists.TestStreamTopLevel;

Var
  lObject : TJSONObject;

begin
  FContainer.FPGList.Add(NewItem('a',1));
  lObject:=FStreamer.ObjectToJSON(FContainer.FPGList);
  FJSON:=lObject;
  AssertEquals('Top level list is wrapped in Objects',1,lObject.Arrays['Objects'].Count);
end;


procedure TTestJSONLists.TestDestreamFPGList;

begin
  DestreamContainer('{"FPGList":[{"Name":"a","Value":1},{"Name":"b","Value":2}]}');
  AssertEquals('Item count',2,FContainer.FPGList.Count);
  AssertEquals('First item name','a',FContainer.FPGList[0].Name);
  AssertEquals('Second item value',2,FContainer.FPGList[1].Value);
end;


procedure TTestJSONLists.TestDestreamGenericList;

begin
  DestreamContainer('{"GenList":[{"Name":"g","Value":7}]}');
  AssertEquals('Item count',1,FContainer.GenList.Count);
  AssertEquals('Item value',7,FContainer.GenList[0].Value);
end;


procedure TTestJSONLists.TestDestreamTopLevelArray;

begin
  FDestreamer.JSONToObject('[{"Name":"a","Value":1}]',FContainer.FPGList);
  AssertEquals('Item count',1,FContainer.FPGList.Count);
  AssertEquals('Item name','a',FContainer.FPGList[0].Name);
end;


procedure TTestJSONLists.TestDestreamTopLevelObjectsKey;

begin
  FDestreamer.JSONToObject('{"Objects":[{"Name":"a","Value":1}]}',FContainer.FPGList);
  AssertEquals('Item count',1,FContainer.FPGList.Count);
end;


procedure TTestJSONLists.TestDestreamNullItem;

begin
  DestreamContainer('{"FPGList":[null,{"Value":3}]}');
  AssertEquals('Item count',2,FContainer.FPGList.Count);
  AssertNull('Null element adds Nil',FContainer.FPGList[0]);
  AssertEquals('Second item value',3,FContainer.FPGList[1].Value);
end;


procedure TTestJSONLists.TestDestreamInvalidItem;

Var
  lRaised : Boolean;

begin
  lRaised:=False;
  try
    DestreamContainer('{"FPGList":[12]}');
  except
    On E : EJSONRTTI do
      lRaised:=True;
  end;
  AssertTrue('Number element raises EJSONRTTI',lRaised);
end;


procedure TTestJSONLists.TestItemClassFromRegistration;

begin
  JSONMapping.RegisterListClass(contnrs.TObjectList,TJSONObjectListManipulator.Create,TIntegerComponent);
  DestreamContainer('{"PlainList":[{"IntProp":5}]}');
  AssertEquals('Item count',1,FContainer.PlainList.Count);
  AssertEquals('Item class from the registration','TIntegerComponent',FContainer.PlainList[0].ClassName);
  AssertEquals('Item value',5,TIntegerComponent(FContainer.PlainList[0]).IntProp);
  AssertSame('Component item owned by the container',FContainer,TComponent(FContainer.PlainList[0]).Owner);
end;


procedure TTestJSONLists.TestItemClassFromPropertyMap;

Var
  lMap : TJSONClassMap;

begin
  lMap:=JSONMapping.CreateClassMap(TListContainer);
  lMap.Find('PlainList').ItemClass:=TIntegerComponent;
  JSONMapping.RegisterClassMap(lMap);
  FDestreamer.UseGlobalMapping:=True;
  DestreamContainer('{"PlainList":[{"IntProp":5}]}');
  AssertEquals('Item class from the property map','TIntegerComponent',FContainer.PlainList[0].ClassName);
end;


procedure TTestJSONLists.TestPropertyMapBeforeRegistration;

Var
  lMap : TJSONClassMap;

begin
  JSONMapping.RegisterListClass(contnrs.TObjectList,TJSONObjectListManipulator.Create,TEmptyComponent);
  lMap:=JSONMapping.CreateClassMap(TListContainer);
  lMap.Find('PlainList').ItemClass:=TIntegerComponent;
  JSONMapping.RegisterClassMap(lMap);
  FDestreamer.UseGlobalMapping:=True;
  DestreamContainer('{"PlainList":[{}]}');
  AssertEquals('Property map wins over the registration','TIntegerComponent',FContainer.PlainList[0].ClassName);
end;


procedure TTestJSONLists.TestOnGetObjectFirst;

begin
  FDestreamer.OnGetObject:=@DoGetObject;
  DestreamContainer('{"FPGList":[{"Value":4}]}');
  AssertEquals('OnGetObject supplies the item','from event',FContainer.FPGList[0].Name);
  AssertEquals('Item value',4,FContainer.FPGList[0].Value);
end;


procedure TTestJSONLists.TestNoItemClass;

Var
  lRaised : Boolean;

begin
  lRaised:=False;
  try
    DestreamContainer('{"PlainList":[{}]}');
  except
    On E : EJSONRTTI do
      lRaised:=True;
  end;
  AssertTrue('List without item class raises EJSONRTTI',lRaised);
end;


procedure TTestJSONLists.TestAncestorResolution;

begin
  JSONMapping.UnregisterListClass(TFPGItemList);
  JSONMapping.RegisterListClass(TFPGItemList,TCountingManipulator.Create);
  DestreamContainer('{"DerivedList":[{"Value":1},{"Value":2}]}');
  AssertEquals('Item count',2,FContainer.DerivedList.Count);
  AssertEquals('Ancestor manipulator used',2,TCountingManipulator.AddCount);
end;


procedure TTestJSONLists.TestDescendantOwnManipulator;

begin
  JSONMapping.RegisterListClass(TDerivedFPGItemList,TCountingManipulator.Create);
  DestreamContainer('{"DerivedList":[{"Value":1}],"FPGList":[{"Value":1}]}');
  AssertEquals('Only the descendant uses its own manipulator',1,TCountingManipulator.AddCount);
  AssertTrue('Descendant definition',JSONMapping.FindListDef(TDerivedFPGItemList).Manipulator is TCountingManipulator);
  AssertFalse('Ancestor definition unchanged',JSONMapping.FindListDef(TFPGItemList).Manipulator is TCountingManipulator);
end;


procedure TTestJSONLists.TestReplaceRegistration;

Var
  lDef : TJSONListDef;

begin
  JSONMapping.FindListDef(TFPGItemList);
  lDef:=JSONMapping.RegisterListClass(TFPGItemList,TCountingManipulator.Create);
  AssertSame('New registration found',lDef,JSONMapping.FindListDef(TFPGItemList));
  DestreamContainer('{"FPGList":[{"Value":1}]}');
  AssertEquals('Replacing manipulator used',1,TCountingManipulator.AddCount);
end;


procedure TTestJSONLists.TestUnregister;

begin
  AssertNotNull('Registered before',JSONMapping.FindListDef(TFPGItemList));
  JSONMapping.UnregisterListClass(TFPGItemList);
  AssertNull('Not registered after',JSONMapping.FindListDef(TFPGItemList));
  AssertNull('Descendant no longer resolves',JSONMapping.FindListDef(TDerivedFPGItemList));
end;


procedure TTestJSONLists.TestFreeReplacedNotOwned;

Var
  lList : TFPObjectList;

begin
  lList:=FContainer.FPObjectList;
  lList.OwnsObjects:=False;
  lList.Add(NewItem('old',1));
  FDestreamer.Options:=[jdoFreeReplacedObjects];
  FDestreamer.OnGetObject:=@DoGetObject;
  DestreamContainer('{"FPObjectList":[{"Value":2}]}');
  AssertEquals('Old item freed',1,TListItem.DestroyCount);
  AssertEquals('New item',2,TListItem(lList[0]).Value);
  lList[0].Free;
end;


procedure TTestJSONLists.TestOwnedItemsNotFreedTwice;

begin
  FContainer.FPGList.Add(NewItem('old',1));
  FDestreamer.Options:=[jdoFreeReplacedObjects];
  DestreamContainer('{"FPGList":[{"Value":2}]}');
  AssertEquals('Owned old item freed once, by the list',1,TListItem.DestroyCount);
end;


procedure TTestJSONLists.TestNullClearsList;

begin
  FContainer.FPGList.Add(NewItem('old',1));
  FDestreamer.Options:=[jdoNullClearsProperty];
  DestreamContainer('{"FPGList":null}');
  AssertEquals('Null empties the list',0,FContainer.FPGList.Count);
  AssertEquals('Item freed by the list',1,TListItem.DestroyCount);
end;


procedure TTestJSONLists.TestObjectListWrapper;

Var
  lList : contnrs.TObjectList;

begin
  lList:=contnrs.TObjectList.Create(True);
  try
    FDestreamer.OnGetObject:=@DoGetObject;
    FreeAndNil(FJSON);
    FJSON:=GetJSON('[{"Value":3}]');
    FDestreamer.JSONToObjectList(FJSON,lList);
    AssertEquals('Item count',1,lList.Count);
    AssertEquals('Item value',3,TListItem(lList[0]).Value);
  finally
    lList.Free;
  end;
end;


procedure TTestJSONLists.TestRoundTrip;

Var
  lTarget : TListContainer;

begin
  FContainer.FPGList.Add(NewItem('a',1));
  FContainer.GenList.Add(NewItem('b',2));
  StreamContainer;
  lTarget:=TListContainer.Create(Nil);
  try
    FDestreamer.JSONToObject(FJSON as TJSONObject,lTarget);
    AssertEquals('FPGList name','a',lTarget.FPGList[0].Name);
    AssertEquals('GenList value',2,lTarget.GenList[0].Value);
  finally
    lTarget.Free;
  end;
end;


procedure TTestJSONLists.TestThreads;

Var
  lThreads : Array[1..ThreadCount] of TListThread;
  I : Integer;
  lErrors : String;

begin
  For I:=1 to ThreadCount do
    lThreads[I]:=TListThread.Create(False);
  For I:=1 to ThreadLoops do
    begin
    JSONMapping.RegisterListClass(TGenItemList,TGenItemListManipulator.Create);
    if (I mod 3)=0 then
      JSONMapping.UnregisterListClass(TGenItemList);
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
  RegisterTest(TTestJSONLists);
end.
