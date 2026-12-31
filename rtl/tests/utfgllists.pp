{ Unit tests for the item handling, SortRange and limits of the FGL lists and maps. }
unit utfgllists;

{$mode objfpc}{$H+}
{$modeswitch advancedrecords}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  utrtl, System.SysUtils, System.SortBase, System.FGL, System.PUnit;
{$ELSE FPC_DOTTEDUNITS}
uses
  utrtl, SysUtils, sortbase, fgl, punit;
{$ENDIF FPC_DOTTEDUNITS}

type
  TTrackedObj = class
  public
    class var LiveCount: Integer;
    constructor Create;
    destructor Destroy; override;
  end;

  TTrackedIntfObj = class(TInterfacedObject)
  public
    class var LiveCount: Integer;
    constructor Create;
    destructor Destroy; override;
  end;

  TManagedKey = record
    Tag: Integer;
    Intf: IInterface;
    class operator =(const aLeft, aRight: TManagedKey): Boolean;
    class operator <(const aLeft, aRight: TManagedKey): Boolean;
    class operator >(const aLeft, aRight: TManagedKey): Boolean;
  end;

  TByteList = specialize TFPGList<Byte>;
  TIntfList = specialize TFPGList<IInterface>;
  TObjList = specialize TFPGObjectList<TTrackedObj>;
  TIntfObjList = specialize TFPGInterfacedObjectList<IInterface>;
  TIntIntMap = specialize TFPGMap<Integer, Integer>;
  TIntIntfMap = specialize TFPGMap<Integer, IInterface>;
  TIntfIntMap = specialize TFPGMap<TManagedKey, Integer>;
  TIntObjMap = specialize TFPGMapObject<Integer, TTrackedObj>;
  TIntfObjMap = specialize TFPGMapObject<TManagedKey, TTrackedObj>;

  TCustomFPSList = class(TFPSList)
  public
    DerefCount: Integer;
  protected
    procedure Deref(Item: Pointer); override;
  end;

  TCustomByteList = class(TByteList)
  public
    DerefCount: Integer;
  protected
    procedure Deref(Item: Pointer); override;
  end;

  TCustomObjList = class(TObjList)
  public
    DerefCount: Integer;
  protected
    procedure Deref(Item: Pointer); override;
  end;

constructor TTrackedObj.Create;

begin
  inherited Create;
  Inc(LiveCount);
end;


destructor TTrackedObj.Destroy;

begin
  Dec(LiveCount);
  inherited Destroy;
end;


constructor TTrackedIntfObj.Create;

begin
  inherited Create;
  Inc(LiveCount);
end;


destructor TTrackedIntfObj.Destroy;

begin
  Dec(LiveCount);
  inherited Destroy;
end;


class operator TManagedKey.=(const aLeft, aRight: TManagedKey): Boolean;

begin
  Result := aLeft.Tag = aRight.Tag;
end;


class operator TManagedKey.<(const aLeft, aRight: TManagedKey): Boolean;

begin
  Result := aLeft.Tag < aRight.Tag;
end;


class operator TManagedKey.>(const aLeft, aRight: TManagedKey): Boolean;

begin
  Result := aLeft.Tag > aRight.Tag;
end;


procedure TCustomFPSList.Deref(Item: Pointer);

begin
  Inc(DerefCount);
  inherited Deref(Item);
end;


procedure TCustomByteList.Deref(Item: Pointer);

begin
  Inc(DerefCount);
  inherited Deref(Item);
end;


procedure TCustomObjList.Deref(Item: Pointer);

begin
  Inc(DerefCount);
  inherited Deref(Item);
end;


procedure TestSetCount;

var
  lList: TByteList;
  i: Integer;

begin
  lList := TByteList.Create;
  try
    { Grow directly via SetCount (exercises OldCapacity = 0 path) }
    lList.Count := 16;
    for i := 0 to 15 do
      AssertTrue('initial SetCount zeroed',lList[i] = 0);
    for i := 0 to 15 do
      lList[i] := Byte(i + 1);
    { Shrink then regrow within existing capacity and beyond }
    lList.Count := 4;
    lList.Count := 24;
    for i := 0 to 3 do
      AssertTrue('preserved prefix',lList[i] = Byte(i + 1));
    for i := 4 to 23 do
      AssertTrue('regrown slots zeroed',lList[i] = 0);
    lList.DeleteRange(2, 10);
    AssertTrue('DeleteRange count',lList.Count = 15);
    lList.Clear;
    AssertTrue('Clear count',lList.Count = 0);
  finally
    lList.Free;
  end;
end;


procedure TestDerefManagedList;

var
  lList: TIntfList;
  i: Integer;

begin
  TTrackedIntfObj.LiveCount := 0;
  lList := TIntfList.Create;
  try
    for i := 1 to 10 do
      lList.Add(TTrackedIntfObj.Create);
    AssertTrue('10 interfaces live',TTrackedIntfObj.LiveCount = 10);
    lList.Count := 7;
    AssertTrue('SetCount finalized 3 interfaces',TTrackedIntfObj.LiveCount = 7);
    lList.DeleteRange(1, 3);
    AssertTrue('DeleteRange finalized 3 interfaces',TTrackedIntfObj.LiveCount = 4);
    lList.Clear;
    AssertTrue('Clear finalized remaining interfaces',TTrackedIntfObj.LiveCount = 0);
    for i := 1 to 5 do
      lList.Add(TTrackedIntfObj.Create);
  finally
    lList.Free;
  end;
  AssertTrue('Free finalized interfaces',TTrackedIntfObj.LiveCount = 0);
end;


procedure TestDerefObjectList;

var
  lList: TObjList;
  lObjs: array[0..5] of TTrackedObj;
  i: Integer;

begin
  { Owning list }
  TTrackedObj.LiveCount := 0;
  lList := TObjList.Create(True);
  try
    for i := 1 to 10 do
      lList.Add(TTrackedObj.Create);
    AssertTrue('10 objects live',TTrackedObj.LiveCount = 10);
    lList.Count := 7;
    AssertTrue('SetCount freed 3 objects',TTrackedObj.LiveCount = 7);
    lList.DeleteRange(1, 3);
    AssertTrue('DeleteRange freed 3 objects',TTrackedObj.LiveCount = 4);
    lList.Clear;
    AssertTrue('Clear freed remaining objects',TTrackedObj.LiveCount = 0);
    for i := 1 to 4 do
      lList.Add(TTrackedObj.Create);
  finally
    lList.Free;
  end;
  AssertTrue('Free freed objects',TTrackedObj.LiveCount = 0);

  { Non-owning list }
  TTrackedObj.LiveCount := 0;
  lList := TObjList.Create(False);
  try
    for i := 0 to 5 do
    begin
      lObjs[i] := TTrackedObj.Create;
      lList.Add(lObjs[i]);
    end;
    lList.Count := 4;
    lList.DeleteRange(1, 2);
    lList.Clear;
    AssertTrue('non-owning list did not free objects',TTrackedObj.LiveCount = 6);
  finally
    lList.Free;
    for i := 0 to 5 do
      lObjs[i].Free;
  end;
  AssertTrue('manual free cleaned objects',TTrackedObj.LiveCount = 0);
end;


procedure TestDerefInterfacedList;

var
  lList: TIntfObjList;
  i: Integer;

begin
  TTrackedIntfObj.LiveCount := 0;
  lList := TIntfObjList.Create;
  try
    for i := 1 to 8 do
      lList.Add(TTrackedIntfObj.Create);
    lList.Count := 5;
    AssertTrue('SetCount released 3',TTrackedIntfObj.LiveCount = 5);
    lList.DeleteRange(1, 2);
    AssertTrue('DeleteRange released 2',TTrackedIntfObj.LiveCount = 3);
  finally
    lList.Free;
  end;
  AssertTrue('Free released remaining',TTrackedIntfObj.LiveCount = 0);
end;


procedure TestDerefMaps;

var
  lIntMap: TIntIntMap;
  lDataMap: TIntIntfMap;
  lKeyMap: TIntfIntMap;
  lObjMap: TIntObjMap;
  lKeyObjMap: TIntfObjMap;
  lObj: TTrackedObj;
  lKey: TManagedKey;
  i: Integer;

begin
  lIntMap := TIntIntMap.Create;
  try
    for i := 1 to 10 do
      lIntMap.Add(i, i * 2);
    lIntMap.DeleteRange(2, 4);
    AssertTrue('TIntIntMap DeleteRange',lIntMap.Count = 7);
    lIntMap.Clear;
  finally
    lIntMap.Free;
  end;

  TTrackedIntfObj.LiveCount := 0;
  lDataMap := TIntIntfMap.Create;
  try
    for i := 1 to 6 do
      lDataMap.Add(i, TTrackedIntfObj.Create);
    lDataMap.DeleteRange(1, 2);
    AssertTrue('TIntIntfMap DeleteRange',TTrackedIntfObj.LiveCount = 4);
  finally
    lDataMap.Free;
  end;
  AssertTrue('TIntIntfMap Free',TTrackedIntfObj.LiveCount = 0);

  TTrackedIntfObj.LiveCount := 0;
  lKeyMap := TIntfIntMap.Create;
  try
    for i := 1 to 6 do
    begin
      lKey.Tag := i;
      lKey.Intf := TTrackedIntfObj.Create;
      lKeyMap.Add(lKey, i);
      lKey.Intf := nil;
    end;
    AssertTrue('TIntfIntMap 6 live',TTrackedIntfObj.LiveCount = 6);
    lKeyMap.Clear;
    AssertTrue('TIntfIntMap Clear',TTrackedIntfObj.LiveCount = 0);
  finally
    lKeyMap.Free;
  end;

  TTrackedObj.LiveCount := 0;
  lObjMap := TIntObjMap.Create(True);
  try
    for i := 1 to 6 do
      lObjMap.Add(i, TTrackedObj.Create);
    lObjMap.DeleteRange(1, 2);
    AssertTrue('TIntObjMap owning DeleteRange',TTrackedObj.LiveCount = 4);
  finally
    lObjMap.Free;
  end;
  AssertTrue('TIntObjMap owning Free',TTrackedObj.LiveCount = 0);

  TTrackedObj.LiveCount := 0;
  TTrackedIntfObj.LiveCount := 0;
  lObj := TTrackedObj.Create;
  lKeyObjMap := TIntfObjMap.Create(False);
  try
    for i := 1 to 4 do
    begin
      lKey.Tag := i;
      lKey.Intf := TTrackedIntfObj.Create;
      lKeyObjMap.Add(lKey, lObj);
      lKey.Intf := nil;
    end;
    AssertTrue('TIntfObjMap 4 keys live',TTrackedIntfObj.LiveCount = 4);
    lKeyObjMap.Clear;
    AssertTrue('TIntfObjMap non-owning still finalizes managed keys',TTrackedIntfObj.LiveCount = 0);
    AssertTrue('TIntfObjMap non-owning preserves object',TTrackedObj.LiveCount = 1);
  finally
    lKeyObjMap.Free;
    lObj.Free;
  end;
end;


procedure TestCustomDerefSubclasses;

var
  lFPS: TCustomFPSList;
  lBytes: TCustomByteList;
  lObjs: TCustomObjList;
  lDummy: Byte;
  lObj: TTrackedObj;
  lKey: TManagedKey;
  i: Integer;

begin
  { Subclass of TFPSList overriding Deref(Item) }
  lFPS := TCustomFPSList.Create(SizeOf(Byte));
  try
    lDummy := 1;
    for i := 1 to 6 do
      lFPS.Add(@lDummy);
    lFPS.Count := 4;
    AssertTrue('TCustomFPSList SetCount called Deref',lFPS.DerefCount = 2);
    lFPS.DeleteRange(1, 2);
    AssertTrue('TCustomFPSList DeleteRange called Deref',lFPS.DerefCount = 4);
    lFPS.Clear;
    AssertTrue('TCustomFPSList Clear called Deref',lFPS.DerefCount = 6);
  finally
    lFPS.Free;
  end;

  { Subclass of unmanaged TFPGList<Byte> overriding Deref(Item) }
  lBytes := TCustomByteList.Create;
  try
    for i := 1 to 6 do
      lBytes.Add(Byte(i));
    lBytes.Count := 4;
    AssertTrue('TCustomByteList SetCount called Deref',lBytes.DerefCount = 2);
    lBytes.DeleteRange(1, 2);
    AssertTrue('TCustomByteList DeleteRange called Deref',lBytes.DerefCount = 4);
    lBytes.Clear;
    AssertTrue('TCustomByteList Clear called Deref',lBytes.DerefCount = 6);
  finally
    lBytes.Free;
  end;

  { Subclass of non-owning TFPGObjectList overriding Deref(Item) }
  lObj := TTrackedObj.Create;
  lObjs := TCustomObjList.Create(False);
  try
    for i := 1 to 4 do
      lObjs.Add(lObj);
    lObjs.Clear;
    AssertTrue('TCustomObjList Clear called Deref',lObjs.DerefCount = 4);
  finally
    lObjs.Free;
    lObj.Free;
  end;
end;


type
  TIntSortList = specialize TFPGList<Integer>;
  TStrSortList = specialize TFPGList<string>;

  TItem = class
    FValue: Integer;
    // Creates an item with aValue
    constructor Create(aValue: Integer);
  end;

  TItemList = specialize TFPGObjectList<TItem>;

  IValue = interface
    ['{6B1D4E1A-6C55-4C9E-9C07-2F3A1B0D9E41}']
    // Returns the value of the item
    function GetValue: Integer;
  end;

  TValue = class(TInterfacedObject, IValue)
  private
    FValue: Integer;
  public
    // Creates an item with aValue
    constructor Create(aValue: Integer);
    // Returns the value of the item
    function GetValue: Integer;
  end;

  TValueList = specialize TFPGInterfacedObjectList<IValue>;
  TIntStrMap = specialize TFPGMap<Integer, string>;

var
  gCalls: Integer;
  gCallItems: Pointer;
  gCallCount, gCallSize: SizeUInt;
  gRecorder: TSortingAlgorithm;


constructor TItem.Create(aValue: Integer);

begin
  FValue:=aValue;
end;


constructor TValue.Create(aValue: Integer);

begin
  FValue:=aValue;
end;


function TValue.GetValue: Integer;

begin
  Result:=FValue;
end;


// Orders integers ascending
function CompareInt(const aLeft, aRight: Integer): Integer;

begin
  Result:=aLeft-aRight;
end;


// Orders strings ascending
function CompareStr(const aLeft, aRight: string): Integer;

begin
  Result:=CompareText(aLeft, aRight);
end;


// Orders items by value
function CompareItem(const aLeft, aRight: TItem): Integer;

begin
  Result:=aLeft.FValue-aRight.FValue;
end;


// Orders interfaced items by value
function CompareValue(const aLeft, aRight: IValue): Integer;

begin
  Result:=aLeft.GetValue-aRight.GetValue;
end;


// Records the arguments of the sorter call and sorts with the default algorithm
procedure RecordingSorter(aItems: Pointer; aItemCount, aItemSize: SizeUInt; aComparer: TListSortComparer_Context; aContext: Pointer);

begin
  Inc(gCalls);
  gCallItems:=aItems;
  gCallCount:=aItemCount;
  gCallSize:=aItemSize;
  DefaultSortingAlgorithm^.ItemListSorter_ContextComparer(aItems, aItemCount, aItemSize, aComparer, aContext);
end;


// Returns the items of aList as a comma separated string
function IntsToStr(aList: TIntSortList): string;

var
  i: Integer;

begin
  Result:='';
  for i:=0 to aList.Count-1 do
    begin
      if i>0 then
        Result:=Result+',';
      Result:=Result+IntToStr(aList[i]);
    end;
end;


// Returns a list with 9 down to 0
function MakeDescending: TIntSortList;

var
  i: Integer;

begin
  Result:=TIntSortList.Create;
  for i:=9 downto 0 do
    Result.Add(i);
end;


// Checks that SortRange raises EListError for aStartIndex..aEndIndex and leaves the list unchanged
procedure CheckRangeError(aList: TIntSortList; aStartIndex, aEndIndex: Integer);

var
  lBefore: string;
  lRaised: Boolean;

begin
  lBefore:=IntsToStr(aList);
  lRaised:=False;
  try
    aList.SortRange(aStartIndex, aEndIndex, @CompareInt);
  except
    on EListError do
      lRaised:=True;
  end;
  AssertTrue('SortRange('+IntToStr(aStartIndex)+', '+IntToStr(aEndIndex)+') raises EListError',lRaised);
  AssertTrue('SortRange('+IntToStr(aStartIndex)+', '+IntToStr(aEndIndex)+') leaves the list unchanged',IntsToStr(aList)=lBefore);
end;


// Checks range sorting of a list of integers
procedure TestSortRangeIntegers;

var
  lList, lFull: TIntSortList;

begin
  lList:=MakeDescending;
  lList.SortRange(2, 6, @CompareInt);
  AssertTrue('SortRange(2, 6) sorts only the middle, got '+IntsToStr(lList),IntsToStr(lList)='9,8,3,4,5,6,7,2,1,0');
  lList.SortRange(0, 0, @CompareInt);
  AssertTrue('SortRange of one item changes nothing',IntsToStr(lList)='9,8,3,4,5,6,7,2,1,0');
  lList.SortRange(5, 4, @CompareInt);
  AssertTrue('SortRange of an empty range changes nothing',IntsToStr(lList)='9,8,3,4,5,6,7,2,1,0');
  lList.SortRange(7, 9, @CompareInt);
  AssertTrue('SortRange(7, 9) sorts the tail, got '+IntsToStr(lList),IntsToStr(lList)='9,8,3,4,5,6,7,0,1,2');
  lList.SortRange(0, 1, @CompareInt);
  AssertTrue('SortRange(0, 1) sorts the head, got '+IntsToStr(lList),IntsToStr(lList)='8,9,3,4,5,6,7,0,1,2');
  CheckRangeError(lList, -1, 3);
  CheckRangeError(lList, 2, 10);
  CheckRangeError(lList, -5, 20);
  lFull:=MakeDescending;
  lFull.SortRange(0, lFull.Count-1, @CompareInt);
  AssertTrue('SortRange over all items sorts the list',IntsToStr(lFull)='0,1,2,3,4,5,6,7,8,9');
  lFull.Free;
  lList.Clear;
  lList.SortRange(0, -1, @CompareInt);
  AssertTrue('SortRange(0, -1) on an empty list does nothing',lList.Count=0);
  CheckRangeError(lList, 0, 0);
  lList.Free;
end;


// Checks that the sorting algorithm overload gets the start, count and item size of the range
procedure TestSortRangeAlgorithm;

var
  lList: TIntSortList;

begin
  gRecorder:=DefaultSortingAlgorithm^;
  gRecorder.ItemListSorter_ContextComparer:=@RecordingSorter;
  lList:=MakeDescending;
  gCalls:=0;
  lList.SortRange(3, 7, @CompareInt, @gRecorder);
  AssertTrue('The sorting algorithm is called once',gCalls=1);
  AssertTrue('The sorter gets the address of the first item of the range',gCallItems=Pointer(@lList.List^[3]));
  AssertTrue('The sorter gets the number of items in the range, got '+IntToStr(gCallCount),gCallCount=5);
  AssertTrue('The sorter gets the item size, got '+IntToStr(gCallSize),gCallSize=SizeOf(Integer));
  AssertTrue('SortRange with an algorithm sorts the range, got '+IntsToStr(lList),IntsToStr(lList)='9,8,7,2,3,4,5,6,1,0');
  gCalls:=0;
  lList.SortRange(4, 3, @CompareInt, @gRecorder);
  AssertTrue('The sorting algorithm is not called for an empty range',gCalls=0);
  lList.Free;
end;


// Checks range sorting of a list of strings
procedure TestSortRangeStrings;

var
  lList: TStrSortList;

begin
  lList:=TStrSortList.Create;
  lList.Add('delta');
  lList.Add('charlie');
  lList.Add('bravo');
  lList.Add('alpha');
  lList.Add('echo');
  lList.SortRange(1, 3, @CompareStr);
  AssertTrue('String SortRange(1, 3) sorts the middle',
    (lList[0]='delta') and (lList[1]='alpha') and (lList[2]='bravo') and (lList[3]='charlie') and (lList[4]='echo'));
  lList.Free;
end;


// Checks range sorting of an object list
procedure TestSortRangeObjects;

var
  lList: TItemList;
  i: Integer;

begin
  lList:=TItemList.Create(True);
  for i:=5 downto 1 do
    lList.Add(TItem.Create(i));
  lList.SortRange(0, 2, @CompareItem);
  AssertTrue('Object SortRange(0, 2) sorts the head',
    (lList[0].FValue=3) and (lList[1].FValue=4) and (lList[2].FValue=5) and (lList[3].FValue=2) and (lList[4].FValue=1));
  lList.SortRange(2, 4, @CompareItem, DefaultSortingAlgorithm);
  AssertTrue('Object SortRange(2, 4) with an algorithm sorts the tail',(lList[2].FValue=1) and (lList[3].FValue=2) and (lList[4].FValue=5));
  lList.Free;
end;


// Checks range sorting of an interfaced object list
procedure TestSortRangeInterfaces;

var
  lList: TValueList;
  i: Integer;

begin
  lList:=TValueList.Create;
  for i:=4 downto 1 do
    lList.Add(TValue.Create(i));
  lList.SortRange(1, 3, @CompareValue);
  AssertTrue('Interfaced SortRange(1, 3) sorts the tail',
    (lList[0].GetValue=4) and (lList[1].GetValue=1) and (lList[2].GetValue=2) and (lList[3].GetValue=3));
  lList.SortRange(0, 1, @CompareValue, DefaultSortingAlgorithm);
  AssertTrue('Interfaced SortRange(0, 1) with an algorithm sorts the head',(lList[0].GetValue=1) and (lList[1].GetValue=4));
  lList.Free;
end;


// Checks range sorting of an unsorted map by key
procedure TestSortRangeMap;

var
  lMap: TIntStrMap;
  i: Integer;
  lRaised: Boolean;

begin
  lMap:=TIntStrMap.Create;
  lMap.OnKeyCompare:=@CompareInt;
  for i:=5 downto 1 do
    lMap.Add(i, 'v'+IntToStr(i));
  lMap.SortRange(1, 3);
  AssertTrue('Map SortRange(1, 3) sorts the keys of the middle',
    (lMap.Keys[0]=5) and (lMap.Keys[1]=2) and (lMap.Keys[2]=3) and (lMap.Keys[3]=4) and (lMap.Keys[4]=1));
  for i:=0 to lMap.Count-1 do
    AssertTrue('Map entry '+IntToStr(i)+' keeps its data with its key',lMap.Data[i]='v'+IntToStr(lMap.Keys[i]));
  lMap.SortRange(3, 4, DefaultSortingAlgorithm);
  AssertTrue('Map SortRange(3, 4) with an algorithm sorts the tail',(lMap.Keys[3]=1) and (lMap.Keys[4]=4));
  lRaised:=False;
  try
    lMap.SortRange(0, 5);
  except
    on EListError do
      lRaised:=True;
  end;
  AssertTrue('Map SortRange(0, 5) raises EListError',lRaised);
  lMap.Free;
end;


type
  IFoo = interface
    ['{5B3D3E0C-7F4A-4C0E-9A55-2C1D6B1E3F10}']
  end;

  TIntfDataMap = specialize TFPGMapInterfacedObjectData<Integer, IFoo>;

  TFoo = class(TInterfacedObject, IFoo)
  end;

// Checks the reference counts of two objects
procedure CheckRefs(const aMsg: string; aA, aB: TFoo; aExpectedA, aExpectedB: Integer);

begin
  AssertEquals('tw39846: first object after '+aMsg,aExpectedA,aA.RefCount);
  AssertEquals('tw39846: second object after '+aMsg,aExpectedB,aB.RefCount);
end;


procedure TestMapInterfaceData;

var
  lObjA, lObjB: TFoo;
  lA, lB: IFoo;
  lMap: TIntfDataMap;
  i: Integer;

begin
  lObjA:=TFoo.Create;
  lA:=lObjA;
  lObjB:=TFoo.Create;
  lB:=lObjB;
  lMap:=TIntfDataMap.Create;
  try
    lMap.Add(1,lA);
    CheckRefs('Add',lObjA,lObjB,2,1);
    for i:=1 to 5 do
      begin
      lMap[1]:=lB;
      lMap[1]:=lA;
      end;
    CheckRefs('replacing by key',lObjA,lObjB,2,1);
    lMap.Data[0]:=lB;
    CheckRefs('replacing by index',lObjA,lObjB,1,2);
    lMap.AddOrSetData(1,lA);
    CheckRefs('AddOrSetData',lObjA,lObjB,2,1);
    lMap.Add(2,lB);
    CheckRefs('second Add',lObjA,lObjB,2,2);
    lMap.Remove(2);
    CheckRefs('Remove',lObjA,lObjB,2,1);
    lMap.Add(2,lB);
    lMap.Clear;
    CheckRefs('Clear',lObjA,lObjB,1,1);
    lMap.Add(1,lA);
    lMap.Add(2,lB);
  finally
    lMap.Free;
  end;
  CheckRefs('Free',lObjA,lObjB,1,1);
end;


procedure TestMapUnsortedCompare;

const
  Keys: array[0..16] of Integer = (1, 2, 2, 7, 0, 12, 3, 4, 5, 3, 6, 7, 8, 9, 0, 3, 4);

var
  lMap: TIntIntMap;
  i, j: Integer;

begin
  lMap:=TIntIntMap.Create;
  try
    lMap.Sorted:=False;
    lMap.OnCompare:=@CompareInt;
    for i:=Low(Keys) to High(Keys) do
      if lMap.IndexOf(Keys[i])=-1 then
        lMap[Keys[i]]:=i;
    AssertEquals('tw9672: number of different keys',11,lMap.Count);
    for i:=Low(Keys) to High(Keys) do
      begin
      j:=Low(Keys);
      while Keys[j]<>Keys[i] do
        Inc(j);
      AssertEquals('tw9672: data of key '+IntToStr(Keys[i]),j,lMap[Keys[i]]);
      end;
  finally
    lMap.Free;
  end;
end;


procedure TestStringListDelete;

const
  Texts: array[0..4] of string = ('Loaded level "Castle Hall"', 'You pick "Sword"', 'You''re using weapon "Sword" now',
                                  'Hint: press "Escape" for game menu', 'You pick "Potion Of Life"');

var
  lList: TStrSortList;
  i: Integer;
  lText: string;

begin
  lList:=TStrSortList.Create;
  try
    for i:=0 to 3 do
      begin
      lText:=Copy(Texts[i],1,10)+Copy(Texts[i],11,MaxInt);
      lList.Add(lText);
      end;
    lList.Delete(0);
    lText:=Copy(Texts[4],1,10)+Copy(Texts[4],11,MaxInt);
    lList.Add(lText);
    lText:='';
    AssertEquals('tw20005: count',4,lList.Count);
    for i:=0 to 3 do
      AssertEquals('tw20005: item '+IntToStr(i),Texts[i+1],lList[i]);
  finally
    lList.Free;
  end;
end;


procedure TestCapacityLimit;

var
  lList: TByteList;
  lRaised: Boolean;

begin
  lRaised:=False;
  lList:=TByteList.Create;
  try
    try
      lList.Capacity:=MaxListSize+1;
    except
      on EListError do
        lRaised:=True;
    end;
    AssertTrue('tw40253: Capacity beyond MaxListSize raises EListError',lRaised);
    AssertEquals('tw40253: capacity unchanged after failed set',0,lList.Capacity);
  finally
    lList.Free;
  end;
end;


{$IFDEF CPU64}
procedure TestGrowToMax;

var
  lList: TByteList;
  lRaised: Boolean;

begin
  lRaised:=False;
  lList:=TByteList.Create;
  try
    try
      lList.Capacity:=MaxListSize-2;
    except
      on EOutOfMemory do
        IgnoreExit('Not enough memory');
    end;
    lList.Count:=MaxListSize-2;
    lList.Add(1);
    AssertEquals('tw40253: count after Add beyond MaxListSize-2',MaxListSize-1,lList.Count);
    lList.Add(2);
    AssertEquals('tw40253: count after Add up to MaxListSize',MaxListSize,lList.Count);
    AssertEquals('tw40253: capacity clamped to MaxListSize',MaxListSize,lList.Capacity);
    AssertTrue('tw40253: added items',(lList[MaxListSize-2]=1) and (lList[MaxListSize-1]=2));
    try
      lList.Add(3);
    except
      on EListError do
        lRaised:=True;
    end;
    AssertTrue('tw40253: Add beyond MaxListSize raises EListError',lRaised);
    AssertEquals('tw40253: count unchanged after failed Add',MaxListSize,lList.Count);
  finally
    lList.Free;
  end;
end;


{$ENDIF CPU64}


// Registers the tests
procedure RegisterTests;

var
  P, S: PSuite;

begin
  P:=EnsureSuite('FGL');
  AddTest('MapInterfaceData',@TestMapInterfaceData,P);
  AddTest('MapUnsortedCompare',@TestMapUnsortedCompare,P);
  AddTest('StringListDelete',@TestStringListDelete,P);
  AddTest('CapacityLimit',@TestCapacityLimit,P);
  {$IFDEF CPU64}
  AddTest('GrowToMax',@TestGrowToMax,P);
  {$ENDIF CPU64}
  S:=AddSuite('Deref',P);
  AddTest('SetCount',@TestSetCount,S);
  AddTest('ManagedList',@TestDerefManagedList,S);
  AddTest('ObjectList',@TestDerefObjectList,S);
  AddTest('InterfacedList',@TestDerefInterfacedList,S);
  AddTest('Maps',@TestDerefMaps,S);
  AddTest('CustomSubclasses',@TestCustomDerefSubclasses,S);
  S:=AddSuite('SortRange',P);
  AddTest('Integers',@TestSortRangeIntegers,S);
  AddTest('Algorithm',@TestSortRangeAlgorithm,S);
  AddTest('Strings',@TestSortRangeStrings,S);
  AddTest('Objects',@TestSortRangeObjects,S);
  AddTest('Interfaces',@TestSortRangeInterfaces,S);
  AddTest('Map',@TestSortRangeMap,S);
end;


initialization
  RegisterTests;
end.
