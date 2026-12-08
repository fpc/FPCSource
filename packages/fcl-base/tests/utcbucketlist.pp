{ Tests of TBucketList }
unit utcBucketList;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, punit, Contnrs;

// Registers the TBucketList suite
procedure RegisterTests;

implementation

type
  TMyBucketList = class(TBucketList)
  public
    // Number of buckets of the list
    property BucketCount;
  end;

  TCounter = class
  private
    FCount: Integer;
  public
    // Counts aItem
    procedure CountItems(aItem, aData: Pointer; out aContinue: Boolean);
    // Number of items counted
    property Count: Integer read FCount;
  end;

var
  List: TMyBucketList;
  Data: array[1..10] of PtrInt;


procedure TCounter.CountItems(aItem, aData: Pointer; out aContinue: Boolean);

begin
  Inc(FCount);
  aContinue:=True;
end;


{ Returns the number of items in List }
function GetCount: Integer;

var
  lCounter: TCounter;

begin
  lCounter:=TCounter.Create;
  try
    List.ForEach(@lCounter.CountItems);
    Result:=lCounter.Count;
  finally
    lCounter.Free;
  end;
end;


{ Adds the first aCount entries of Data, keyed by their address }
procedure AddPointers(aCount: Integer);

var
  i: Integer;

begin
  for i:=1 to aCount do
    List.Add(@Data[i],Pointer(Data[i]));
end;


{ Adds the first entry of Data again }
procedure AddDuplicate;

begin
  AddPointers(1);
end;


{ Creates List with 64 buckets }
function SetUp: TTestString;

var
  i: Integer;

begin
  Result:='';
  List:=TMyBucketList.Create(bl64);
  for i:=1 to 10 do
    Data[i]:=i;
end;


{ Frees List }
function TearDown: TTestString;

begin
  Result:='';
  FreeAndNil(List);
end;


function TestCreate: TTestString;

begin
  Result:='';
  AssertEquals('Bucket count',64,List.BucketCount);
  AssertEquals('Item count',0,GetCount);
end;


function TestAdd: TTestString;

begin
  Result:='';
  AssertTrue('Add returns the data pointer',List.Add(@Data[1],Pointer(Data[1]))=Pointer(Data[1]));
  AssertEquals('Item count',1,GetCount);
end;


function TestAdd2: TTestString;

begin
  Result:='';
  AddPointers(2);
  AssertEquals('Item count',2,GetCount);
end;


function TestAddDuplicate: TTestString;

begin
  Result:='';
  AddPointers(1);
  AssertException('Adding a duplicate raises',EListError,@AddDuplicate);
end;


function TestAddNilAfterClear: TTestString;

begin
  Result:='';
  List.Clear;
  List.Add(nil,nil);
  AssertEquals('Item count',1,GetCount);
  AssertTrue('Nil item exists',List.Exists(nil));
end;


function TestRemove: TTestString;

begin
  Result:='';
  AddPointers(3);
  List.Remove(@Data[3]);
  AssertFalse('Removed item no longer exists',List.Exists(@Data[3]));
  AssertTrue('Item 2 exists',List.Exists(@Data[2]));
  AssertTrue('Item 1 exists',List.Exists(@Data[1]));
end;


function TestRemoveCount: TTestString;

begin
  Result:='';
  AddPointers(3);
  List.Remove(@Data[3]);
  AssertEquals('Count after removing item 3',2,GetCount);
  List.Remove(@Data[2]);
  AssertEquals('Count after removing item 2',1,GetCount);
  List.Remove(@Data[1]);
  AssertEquals('Count after removing item 1',0,GetCount);
end;


function TestClear: TTestString;

begin
  Result:='';
  AddPointers(10);
  List.Clear;
  AssertEquals('Count after Clear',0,GetCount);
end;


procedure RegisterTests;

var
  lSuite: PSuite;

begin
  lSuite:=AddSuite('TBucketListTests', @SetUp, @TearDown, nil, True);
  AddTest('Create', @TestCreate, lSuite);
  AddTest('Add', @TestAdd, lSuite);
  AddTest('Add2', @TestAdd2, lSuite);
  AddTest('AddDuplicate', @TestAddDuplicate, lSuite);
  AddTest('AddNilAfterClear', @TestAddNilAfterClear, lSuite);
  AddTest('Remove', @TestRemove, lSuite);
  AddTest('RemoveCount', @TestRemoveCount, lSuite);
  AddTest('Clear', @TestClear, lSuite);
end;


end.
