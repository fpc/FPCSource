{ Tests of variant arrays and of the safe array routines of the varutils unit. }

unit utcVarArray;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Variants, VarUtils, fpcunit, testregistry, utcVariants;

type
  { TTestVariantArrays }

  TTestVariantArrays = class(TVariantTestCase)
  private
    procedure AssertCreated(const aMessage: string; const aBounds: array of SizeInt; aDim, aHighBound: Integer);
    procedure AssertNotCreated(const aMessage: string; const aBounds: array of SizeInt; aType: TVarType);
    procedure AssertRedim(const aMessage: string; aFirst, aLow, aHigh, aNewHigh: Integer);
    procedure CheckClearRef(const aMessage: string; aElementType: TVarType);
    procedure CheckClearLocked(const aMessage: string; aElementType: TVarType);
    procedure CheckCopyRef(aType: TVarType);
    procedure CheckRefuseCopyRef(aType: TVarType);
  published
    procedure TestElements;
    procedure TestInterfaces;
    procedure TestBooleans;
    procedure TestSinglesAndIntegers;
    procedure TestArrayOf;
    procedure TestPutGet;
    procedure TestPassByValue;
    procedure TestNested;
    procedure TestDynamicArrays;
    procedure TestElementOrder;
    procedure TestRedim;
    procedure TestRedimLowBound;
    procedure TestRedimKeepsElements;
    procedure TestEmptyDimension;
    procedure TestTooLarge;
    procedure TestEmptyBesideLarge;
    procedure TestUseEmptyBesideLarge;
    procedure TestRedimTooLarge;
    procedure TestOutOfMemory;
    procedure TestDimCount;
    procedure TestArrayRef;
    procedure TestArrayRefFreesResult;
    procedure TestClearRef;
    procedure TestClearLocked;
    procedure TestAssignToLocked;
    procedure TestCopyToLocked;
    procedure TestCopyArrayRef;
    procedure TestCopyRefElement;
    procedure TestCopyRefs;
    procedure TestSafeArrayCopy;
    procedure TestSafeArrayCopyOutOfMemory;
  end;

implementation

type
  TLongIntArray = array of LongInt;

  ITagged = interface(IInterface)
    ['{26EBC417-D394-4561-906A-202F32A919EA}']
    function GetTag: Integer;
  end;

  TTagged = class(TInterfacedObject, ITagged)
  private
    FTag: Integer;
    function GetTag: Integer;
  public
    class var FreeCount: Integer;
    constructor Create(aTag: Integer);
    destructor Destroy; override;
  end;

const
  cPattern = $5A;

var
  OldManager: TMemoryManager;
  PatternPointer: Pointer;
  FailSize: PtrUInt;
  FailedSize: PtrUInt;
  PatternFrees: Integer;
  Sink: LongInt;

constructor TTagged.Create(aTag: Integer);

begin
  inherited Create;
  FTag := aTag;
end;


destructor TTagged.Destroy;

begin
  Inc(FreeCount);
  inherited Destroy;
end;


function TTagged.GetTag: Integer;

begin
  Result := FTag;
end;


// Allocate memory, refusing a block of FailSize bytes once
function HookGetMem(aSize: PtrUInt): Pointer;

begin
  if (FailSize <> 0) and (aSize = FailSize) then
    begin
    FailSize := 0;
    FailedSize := aSize;
    raise EOutOfMemory.Create('refused by the test');
    end;
  Result := OldManager.GetMem(aSize);
end;


// Free memory, counting frees of PatternPointer
function HookFreeMem(aBlock: Pointer): PtrUInt;

begin
  Result := 0;
  if aBlock = PatternPointer then
    Inc(PatternFrees)
  else
    Result := OldManager.FreeMem(aBlock);
end;


// Free memory of a known size, counting frees of PatternPointer
function HookFreeMemSize(aBlock: Pointer; aSize: PtrUInt): PtrUInt;

begin
  Result := 0;
  if aBlock = PatternPointer then
    Inc(PatternFrees)
  else
    Result := OldManager.FreeMemSize(aBlock, aSize);
end;


// Fill the stack below the caller with cPattern
procedure DirtyStack; noinline;

var
  lBytes: array[0..4095] of Byte;
  lIndex: Integer;

begin
  FillChar(lBytes, SizeOf(lBytes), cPattern);
  for lIndex := 0 to High(lBytes) do
    Inc(Sink, lBytes[lIndex]);
end;


// Create an array of 5 interfaces with their index as tag
function CreateTagged: Variant;

var
  lIndex: Integer;

begin
  Result := VarArrayCreate([0, 4], varUnknown);
  for lIndex := 0 to 4 do
    Result[lIndex] := TTagged.Create(lIndex) as IInterface;
end;


// Return the tag of element aIndex of aArray
function TagOf(const aArray: Variant; aIndex: Integer): Integer;

begin
  Result := (IInterface(aArray[aIndex]) as ITagged).GetTag;
end;


// Return element 0 of a variant passed by value, as a string
function FirstElement(aArray: Variant): string;

begin
  Result := VarToStr(aArray[0]);
end;


procedure TTestVariantArrays.AssertCreated(const aMessage: string; const aBounds: array of SizeInt; aDim, aHighBound: Integer);

begin
  AssertEquals(aMessage, aHighBound, VarArrayHighBound(VarArrayCreate(aBounds, varByte), aDim));
end;


procedure TTestVariantArrays.AssertNotCreated(const aMessage: string; const aBounds: array of SizeInt; aType: TVarType);

var
  lRaised: TClass;

begin
  lRaised := nil;
  try
    VarArrayCreate(aBounds, aType);
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised(aMessage, EVariantArrayCreateError, lRaised);
end;


procedure TTestVariantArrays.TestElements;

var
  lArray: Variant;
  lIndex: Integer;

begin
  lArray := VarArrayCreate([0, 5], varVariant);
  for lIndex := 0 to 4 do
    lArray[lIndex] := 'TEST' + IntToStr(lIndex);
  for lIndex := 0 to 4 do
    AssertEquals('tw3681: element', 'TEST' + IntToStr(lIndex), string(lArray[lIndex]));
  AssertTrue('tw3681: element that was not set', VarIsEmpty(lArray[5]));
  VarArrayRedim(lArray, 0);
  AssertEquals('tw3681: high bound', 0, VarArrayHighBound(lArray, 1));
  AssertEquals('tw3681: element after resizing', 'TEST0', string(lArray[0]));
  VarClear(lArray);
  AssertTrue('tw3681: cleared', VarIsEmpty(lArray));
end;


procedure TTestVariantArrays.TestInterfaces;

var
  lArray: Variant;
  lIndex: Integer;

begin
  TTagged.FreeCount := 0;
  lArray := CreateTagged;
  for lIndex := 0 to 4 do
    AssertEquals('Tag of the element', lIndex, TagOf(lArray, lIndex));
  AssertEquals('Nothing freed', 0, TTagged.FreeCount);
  lArray := 0;
  AssertEquals('Elements freed with the array', 5, TTagged.FreeCount);
end;


procedure TTestVariantArrays.TestBooleans;

const
  cChanged: array[0..3] of Boolean = (True, True, False, False);

var
  lArray: Variant;
  lData: PWordBool;
  lIndex: Integer;

begin
  lArray := VarArrayCreate([0, 3], varBoolean);
  AssertEquals('Size of an element', SizeOf(WordBool), Integer(TVarData(lArray).vArray^.ElementSize));
  for lIndex := 0 to 3 do
    lArray[lIndex] := Odd(lIndex);
  for lIndex := 0 to 3 do
    AssertEquals('Element', Odd(lIndex), Boolean(lArray[lIndex]));
  lData := VarArrayLock(lArray);
  try
    for lIndex := 0 to 3 do
      AssertEquals('Element in memory', Odd(lIndex), Boolean(lData[lIndex]));
    lData[0] := True;
    lData[3] := False;
  finally
    VarArrayUnlock(lArray);
  end;
  for lIndex := 0 to 3 do
    AssertEquals('Element changed in memory', cChanged[lIndex], Boolean(lArray[lIndex]));
end;


procedure TTestVariantArrays.TestSinglesAndIntegers;

var
  lIntegers, lSingles: Variant;
  lIndex: Integer;
  lSingle: Single;

begin
  lIntegers := VarArrayCreate([1, 20], varInteger);
  lSingles := VarArrayCreate([1, 20], varSingle);
  for lIndex := 1 to 20 do
    begin
    lSingle := lIndex;
    lIntegers[lIndex] := lIndex;
    lSingles[lIndex] := lSingle;
    end;
  for lIndex := 1 to 20 do
    begin
    AssertEquals('tw8055: integer element', lIndex, Integer(lIntegers[lIndex]));
    AssertEquals('tw8055: single element', lIndex, Single(lSingles[lIndex]), 0);
    end;
end;


procedure TTestVariantArrays.TestArrayOf;

var
  lArray: Variant;

begin
  lArray := VarArrayOf([1, True, '123']);
  AssertEquals('tw9098: low bound', 0, VarArrayLowBound(lArray, 1));
  AssertEquals('tw9098: high bound', 2, VarArrayHighBound(lArray, 1));
  AssertEquals('tw9098: integer element', 1, Integer(lArray[0]));
  AssertEquals('tw9098: boolean element', True, Boolean(lArray[1]));
  AssertEquals('tw9098: string element', '123', string(lArray[2]));
  VarArrayRedim(lArray, -1);
  AssertEquals('tw9098: high bound after resizing to empty', -1, VarArrayHighBound(lArray, 1));
  lArray := VarArrayOf([]);
  AssertEquals('tw9098: type of an empty array', varArray or varVariant, VarType(lArray));
  AssertEquals('tw9098: high bound of an empty array', -1, VarArrayHighBound(lArray, 1));
end;


procedure TTestVariantArrays.TestPutGet;

var
  lArray: Variant;
  lBytes, lResult: array of Byte;

begin
  lArray := VarArrayCreate([0, 2, 0, 2], varVariant);
  AssertEquals('tw9161: dimensions', 2, VarArrayDimCount(lArray));
  VarArrayPut(lArray, 'b', [1, 1]);
  AssertEquals('tw9161: element set with VarArrayPut', 'b', string(VarArrayGet(lArray, [1, 1])));
  lArray[2, 1] := 'asdf';
  AssertEquals('tw9161: element set by index', 'asdf', string(VarArrayGet(lArray, [2, 1])));
  lBytes := [77, 88, 99];
  lArray[2, 2] := lBytes;
  lResult := VarArrayGet(lArray, [2, 2]);
  AssertEquals('tw9161: length of an array element', 3, Length(lResult));
  AssertTrue('tw9161: content of an array element', CompareByte(lBytes[0], lResult[0], 3) = 0);
  lArray := '';
  AssertEquals('tw9161: string assigned over the array', '', string(lArray));
end;


procedure TTestVariantArrays.TestPassByValue;

var
  lArray: Variant;
  lCount: Integer;

begin
  for lCount := 0 to 10 do
    begin
    lArray := VarArrayOf(['Test', 0]);
    AssertEquals('tw7803, tw7806: element in the routine', 'Test', FirstElement(lArray));
    AssertEquals('tw7803, tw7806: element after the call', 'Test', string(lArray[0]));
    end;
end;


procedure TTestVariantArrays.TestNested;

var
  lArray: OleVariant;

begin
  AssertFalse('tw3700: variant without a value', VarIsArray(lArray));
  lArray := VarArrayCreate([0, 0], varVariant);
  lArray[0] := VarArrayCreate([0, 1], varByte);
  AssertEquals('tw12151: type of the element', varArray or varByte, VarType(lArray[0]));
  AssertEquals('tw12151: high bound of the element', 1, VarArrayHighBound(lArray[0], 1));
end;


procedure TTestVariantArrays.TestDynamicArrays;

const
  cValues: array[0..3] of LongInt = (70000, -70000, 2147483647, -2147483648);

var
  lOne, lOneBack: TLongIntArray;
  lTwo, lTwoBack: array of TLongIntArray;
  lVar: Variant;
  lIndex, lInner: Integer;

begin
  SetLength(lOne, 1000);
  for lIndex := 0 to High(lOne) do
    lOne[lIndex] := lIndex;
  lVar := lOne;
  AssertEquals('testv9, tw3227a: element type', varInteger, VarType(lVar) and varTypeMask);
  lOneBack := lVar;
  AssertEquals('testv9: length', 1000, Length(lOneBack));
  for lIndex := 0 to High(lOne) do
    begin
    AssertEquals('testv9: element of the variant', lIndex, LongInt(lVar[lIndex]));
    AssertEquals('testv9: element of the array', lIndex, lOneBack[lIndex]);
    end;
  SetLength(lTwo, 10, 30);
  for lIndex := 0 to High(lTwo) do
    for lInner := 0 to High(lTwo[lIndex]) do
      lTwo[lIndex, lInner] := lIndex * lInner;
  lVar := lTwo;
  lTwoBack := lVar;
  AssertEquals('testv9: high bound 1', High(lTwoBack), VarArrayHighBound(lVar, 1));
  AssertEquals('testv9: high bound 2', High(lTwoBack[0]), VarArrayHighBound(lVar, 2));
  for lIndex := 0 to High(lTwo) do
    for lInner := 0 to High(lTwo[lIndex]) do
      begin
      AssertEquals('testv9: element of the variant in 2 dimensions', lIndex * lInner, LongInt(lVar[lIndex, lInner]));
      AssertEquals('testv9: element of the array in 2 dimensions', lIndex * lInner, lTwoBack[lIndex, lInner]);
      end;
  SetLength(lOne, Length(cValues));
  for lIndex := 0 to High(cValues) do
    lOne[lIndex] := cValues[lIndex];
  lVar := lOne;
  lOneBack := lVar;
  AssertEquals('Length with 32-bit values', Length(cValues), Length(lOneBack));
  for lIndex := 0 to High(cValues) do
    begin
    AssertEquals('32-bit element of the variant', cValues[lIndex], LongInt(lVar[lIndex]));
    AssertEquals('32-bit element of the array', cValues[lIndex], lOneBack[lIndex]);
    end;
end;


procedure TTestVariantArrays.TestElementOrder;

var
  lArray: Variant;
  l1, l2, l3, lIndex: Integer;
  lData: PSmallInt;

begin
  lArray := VarArrayCreate([1, 2, 3, 5, -1, 0], varInteger);
  for l1 := 1 to 2 do
    for l2 := 3 to 5 do
      for l3 := -1 to 0 do
        lArray[l1, l2, l3] := l1 * 100 + l2 * 10 + l3;
  for l1 := 1 to 2 do
    for l2 := 3 to 5 do
      for l3 := -1 to 0 do
        AssertEquals('Element', l1 * 100 + l2 * 10 + l3, Integer(lArray[l1, l2, l3]));
  lArray := VarArrayCreate([0, 1, 0, 2], varSmallInt);
  for l1 := 0 to 1 do
    for l2 := 0 to 2 do
      lArray[l1, l2] := l1 * 10 + l2;
  lData := VarArrayLock(lArray);
  try
    for lIndex := 0 to 5 do
      AssertEquals('Element in memory, 2 dimensions', (lIndex mod 2) * 10 + lIndex div 2, lData[lIndex]);
  finally
    VarArrayUnlock(lArray);
  end;
  lArray := VarArrayCreate([0, 1, 0, 2, 0, 3], varSmallInt);
  for l1 := 0 to 1 do
    for l2 := 0 to 2 do
      for l3 := 0 to 3 do
        lArray[l1, l2, l3] := l1 * 100 + l2 * 10 + l3;
  lData := VarArrayLock(lArray);
  try
    for lIndex := 0 to 23 do
      AssertEquals('Element in memory, 3 dimensions', (lIndex mod 2) * 100 + ((lIndex div 2) mod 3) * 10 + lIndex div 6,
        lData[lIndex]);
  finally
    VarArrayUnlock(lArray);
  end;
end;


procedure TTestVariantArrays.AssertRedim(const aMessage: string; aFirst, aLow, aHigh, aNewHigh: Integer);

var
  lArray: Variant;
  lIndex: Integer;

begin
  lArray := VarArrayCreate([aFirst, aFirst, aLow, aHigh], varInteger);
  for lIndex := aLow to aHigh do
    lArray[aFirst, lIndex] := 10 + lIndex;
  VarArrayRedim(lArray, aNewHigh);
  AssertEquals(aMessage + ': low bound 1', aFirst, VarArrayLowBound(lArray, 1));
  AssertEquals(aMessage + ': high bound 1', aFirst, VarArrayHighBound(lArray, 1));
  AssertEquals(aMessage + ': low bound 2', aLow, VarArrayLowBound(lArray, 2));
  AssertEquals(aMessage + ': high bound 2', aNewHigh, VarArrayHighBound(lArray, 2));
  if aNewHigh < aHigh then
    aHigh := aNewHigh;
  for lIndex := aLow to aHigh do
    AssertEquals(aMessage + ': element', 10 + lIndex, Integer(lArray[aFirst, lIndex]));
end;


procedure TTestVariantArrays.TestRedimLowBound;

begin
  AssertRedim('First dimension above the last one', 1, 0, 2, 3);
  AssertRedim('Last dimension above the first one', 0, 5, 7, 8);
  AssertRedim('Shrinking below the first dimension', 5, 0, 2, 1);
end;


procedure TTestVariantArrays.TestRedim;

var
  lArray: Variant;

begin
  lArray := VarArrayCreate([2, 2, 1, 1, 0, 1], varInteger);
  lArray[2, 1, 0] := 1;
  lArray[2, 1, 1] := 2;
  VarArrayRedim(lArray, 2);
  AssertEquals('Low bound 1', 2, VarArrayLowBound(lArray, 1));
  AssertEquals('Low bound 2', 1, VarArrayLowBound(lArray, 2));
  AssertEquals('Low bound 3', 0, VarArrayLowBound(lArray, 3));
  AssertEquals('High bound 3', 2, VarArrayHighBound(lArray, 3));
  AssertEquals('Element 0', 1, Integer(lArray[2, 1, 0]));
  AssertEquals('Element 1', 2, Integer(lArray[2, 1, 1]));
end;


procedure TTestVariantArrays.TestRedimKeepsElements;

var
  lArray: Variant;
  l1, l2, l3: Integer;

begin
  lArray := VarArrayCreate([0, 1, 0, 2], varInteger);
  for l1 := 0 to 1 do
    for l2 := 0 to 2 do
      lArray[l1, l2] := l1 * 10 + l2;
  VarArrayRedim(lArray, 3);
  for l1 := 0 to 1 do
    for l2 := 0 to 2 do
      AssertEquals('Element, 2 dimensions', l1 * 10 + l2, Integer(lArray[l1, l2]));
  lArray := VarArrayCreate([0, 1, 0, 1, 0, 1], varInteger);
  for l1 := 0 to 1 do
    for l2 := 0 to 1 do
      for l3 := 0 to 1 do
        lArray[l1, l2, l3] := l1 * 100 + l2 * 10 + l3;
  VarArrayRedim(lArray, 2);
  for l1 := 0 to 1 do
    for l2 := 0 to 1 do
      for l3 := 0 to 1 do
        AssertEquals('Element, 3 dimensions', l1 * 100 + l2 * 10 + l3, Integer(lArray[l1, l2, l3]));
end;


procedure TTestVariantArrays.TestEmptyDimension;

var
  lBounds: array[0..1] of TVarArrayBound;
  lArray, lCopy: Variant;

begin
  lBounds[0].LowBound := 0;
  lBounds[0].ElementCount := 1;
  lBounds[1].LowBound := 0;
  lBounds[1].ElementCount := 0;
  lArray := VarArrayCreate(@lBounds, 2, varVariant);
  lCopy := lArray;
  AssertEquals('tw26370: dimensions of the copy', 2, VarArrayDimCount(lCopy));
end;


procedure TTestVariantArrays.TestTooLarge;

begin
  AssertNotCreated('2^65 bytes', [0, 65535, 0, 65535, 0, 65535, 0, 65535, 0, 1], varByte);
  AssertCreated('Empty last dimension', [0, 65535, 0, 65535, 0, -1], 1, 65535);
  AssertNotCreated('Empty first dimension', [0, -1, 0, 65535, 0, 65535], varByte);
{$IF SizeOf(SizeInt)=4}
  AssertNotCreated('2^32 bytes', [0, 536870911], varDouble);
{$ENDIF}
end;


procedure TTestVariantArrays.TestEmptyBesideLarge;

begin
  AssertCreated('Large, empty last', [Low(LongInt), 0, 0, -1], 2, -1);
  AssertCreated('Empty first, large last', [0, -1, Low(LongInt), 0], 1, -1);
  AssertCreated('Empty first after 2^32-2^16 elements', [0, -1, 0, 65535, 0, 65534], 1, -1);
  AssertNotCreated('Empty first after 2^32+2 elements', [0, -1, 0, 1, Low(LongInt), 0], varByte);
  AssertCreated('Empty first after 2^32-1 elements', [0, -1, 0, 65534, 0, 65536], 1, -1);
  AssertCreated('2^31, empty last', [Low(LongInt), -1, 0, -1], 2, -1);
  AssertCreated('2, large, empty last', [0, 1, Low(LongInt), 0, 0, -1], 3, -1);
end;


procedure TTestVariantArrays.TestUseEmptyBesideLarge;

var
  lArray, lCopy: Variant;
  lRaised: TClass;

begin
  lArray := VarArrayCreate([0, -1, 0, 65535, 0, 0], varByte);
  VarArrayRedim(lArray, 65534);
  AssertEquals('Bound after resizing', 65534, VarArrayHighBound(lArray, 3));
  lCopy := lArray;
  AssertEquals('Bound of the copy', 65534, VarArrayHighBound(lCopy, 3));
  lRaised := nil;
  try
    VarArrayRedim(lArray, 65535);
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised('Resizing to 2^32 elements', EVariantOutOfMemoryError, lRaised);
  AssertEquals('Bound after the refused resize', 65534, VarArrayHighBound(lArray, 3));
  lArray := Unassigned;
  AssertTrue('Cleared', VarIsEmpty(lArray));
end;


procedure TTestVariantArrays.TestRedimTooLarge;

var
  lArray: Variant;
  lRaised: TClass;

begin
  lArray := VarArrayCreate([0, 1048575, 0, 1], varByte);
  lArray[1048575, 1] := 7;
  lRaised := nil;
  try
    VarArrayRedim(lArray, 268435455);
    TVarData(lArray).vType := varEmpty;
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised('Resizing to 2^48 bytes', EVariantOutOfMemoryError, lRaised);
  AssertEquals('Bound after the refused resize', 1, VarArrayHighBound(lArray, 2));
  AssertEquals('Element after the refused resize', 7, Integer(lArray[1048575, 1]));
  AssertEquals('Lock count after the refused resize', 0, Integer(TVarData(lArray).vArray^.LockCount));
  VarArrayRedim(lArray, 2);
  AssertEquals('Bound after another resize', 2, VarArrayHighBound(lArray, 2));
end;


procedure TTestVariantArrays.TestOutOfMemory;

var
  lHook: TMemoryManager;
  lArray: Variant;
  lRaised: TClass;

begin
  FillChar(PatternPointer, SizeOf(PatternPointer), cPattern);
  FailedSize := 0;
  PatternFrees := 0;
  lRaised := nil;
  GetMemoryManager(OldManager);
  lHook := OldManager;
  lHook.GetMem := @HookGetMem;
  lHook.FreeMem := @HookFreeMem;
  lHook.FreeMemSize := @HookFreeMemSize;
  SetMemoryManager(lHook);
  try
    try
      DirtyStack;
      FailSize := 2 * SizeOf(TVarArrayBound);
      lArray := VarArrayCreate([0, 3, 1, 2], varInteger);
    except
      on E: Exception do
        lRaised := E.ClassType;
    end;
  finally
    FailSize := 0;
    SetMemoryManager(OldManager);
  end;
  AssertEquals('Size of the refused block', 2 * SizeOf(TVarArrayBound), Int64(FailedSize));
  AssertRaised('Exception of the memory manager', EOutOfMemory, lRaised);
  AssertEquals('Frees of a pointer that was not set', 0, PatternFrees);
  AssertTrue('No array', VarIsEmpty(lArray));
end;


procedure TTestVariantArrays.TestDimCount;

var
  lOne, lTwo: Variant;
  lRefOne, lRefTwo, lOuter: TVarData;

begin
  lOne := VarArrayCreate([0, 3], varByte);
  lTwo := VarArrayCreate([0, 1, 5, 7], varInteger);
  MakeRef(lRefOne, VarType(lOne), @TVarData(lOne).vArray);
  MakeRef(lRefTwo, VarType(lTwo), @TVarData(lTwo).vArray);
  MakeRef(lOuter, varVariant, @lRefTwo);
  AssertEquals('1 dimension', 1, VarArrayDimCount(lOne));
  AssertEquals('2 dimensions', 2, VarArrayDimCount(lTwo));
  AssertEquals('Reference to 1 dimension', 1, VarArrayDimCount(Variant(lRefOne)));
  AssertEquals('Reference to 2 dimensions', 2, VarArrayDimCount(Variant(lRefTwo)));
  AssertEquals('Low bound of the reference', 5, VarArrayLowBound(Variant(lRefTwo), 2));
  AssertEquals('High bound of the reference', 7, VarArrayHighBound(Variant(lRefTwo), 2));
  AssertEquals('Reference to a variant with a reference', 2, VarArrayDimCount(Variant(lOuter)));
  AssertEquals('No array', 0, VarArrayDimCount(Null));
end;


procedure TTestVariantArrays.TestArrayRef;

const
  cRefType = varArray or varByRef or varInteger;

var
  lArray, lRef, lSecond: Variant;

begin
  lArray := VarArrayCreate([0, 2], varInteger);
  lRef := VarArrayRef(lArray);
  AssertEquals('Type', cRefType, TVarData(lRef).vType);
  AssertSame('Address', @TVarData(lArray).vArray, TVarData(lRef).vPointer);
  lRef[1] := 21;
  AssertEquals('Element written through the reference', 21, Integer(lArray[1]));
  lSecond := VarArrayRef(lRef);
  AssertEquals('Type of a reference to a reference', cRefType, TVarData(lSecond).vType);
  AssertSame('Address of a reference to a reference', @TVarData(lArray).vArray, TVarData(lSecond).vPointer);
  lSecond[2] := 22;
  AssertEquals('Element written through the second reference', 22, Integer(lArray[2]));
  lRef := VarArrayRef(lRef);
  AssertEquals('Type of a reference in its own place', cRefType, TVarData(lRef).vType);
  AssertSame('Address of a reference in its own place', @TVarData(lArray).vArray, TVarData(lRef).vPointer);
end;


procedure TTestVariantArrays.TestArrayRefFreesResult;

var
  lString: AnsiString;
  lArray, lResult: Variant;
  lRaised: TClass;

begin
  lArray := VarArrayCreate([0, 1], varInteger);
  lArray[1] := 7;
  lString := StringOfChar('x', 100);
  lResult := lString;
  AssertEquals('References with the string in a variant', 2, StringRefCount(lString));
  lResult := VarArrayRef(lArray);
  AssertEquals('References after VarArrayRef', 1, StringRefCount(lString));
  lResult := lString;
  lResult := VarAsError(5);
  AssertEquals('References after VarAsError', 1, StringRefCount(lString));
  AssertTrue('Error', VarIsError(lResult));
  AssertEquals('Error value', 5, TVarData(lResult).vError);
  lResult := lString;
  lResult := VarArrayGet(lArray, [1]);
  AssertEquals('References after VarArrayGet', 1, StringRefCount(lString));
  AssertEquals('Element', 7, Integer(lResult));
  lRaised := nil;
  try
    lResult := VarArrayRef(5);
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised('VarArrayRef of a number', EVariantInvalidArgError, lRaised);
end;


procedure TTestVariantArrays.CheckClearRef(const aMessage: string; aElementType: TVarType);

var
  lArray, lRef: Variant;

begin
  lArray := VarArrayCreate([0, 2], aElementType);
  lArray[1] := 42;
  MakeRef(TVarData(lRef), varArray or aElementType, @TVarData(lArray).vArray);
  VarClear(lRef);
  AssertEquals(aMessage + ': type of the cleared reference', varEmpty, TVarData(lRef).vType);
  AssertTrue(aMessage + ': the array stays', VarIsArray(lArray));
  AssertEquals(aMessage + ': bound of the array', 2, VarArrayHighBound(lArray, 1));
  if aElementType = varVariant then
    AssertTrue(aMessage + ': element is cleared', VarIsEmpty(lArray[1]))
  else
    AssertEquals(aMessage + ': element', 42, Integer(lArray[1]));
  VarClear(lArray);
  AssertEquals(aMessage + ': type of the cleared array', varEmpty, TVarData(lArray).vType);
end;


procedure TTestVariantArrays.TestClearRef;

begin
  CheckClearRef('Integer', varInteger);
  CheckClearRef('Byte', varByte);
  CheckClearRef('Variant', varVariant);
end;


procedure TTestVariantArrays.CheckClearLocked(const aMessage: string; aElementType: TVarType);

var
  lArray: Variant;
  lRaised: TClass;

begin
  lArray := VarArrayCreate([0, 2], aElementType);
  lArray[1] := 42;
  VarArrayLock(lArray);
  lRaised := nil;
  try
    VarClear(lArray);
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised(aMessage + ': VarClear of a locked array', EVariantArrayLockedError, lRaised);
  AssertTrue(aMessage + ': the locked array stays', VarIsArray(lArray));
  VarArrayUnlock(lArray);
  if aElementType = varVariant then
    AssertTrue(aMessage + ': element is cleared', VarIsEmpty(lArray[1]))
  else
    AssertEquals(aMessage + ': element', 42, Integer(lArray[1]));
  VarClear(lArray);
  AssertEquals(aMessage + ': type after unlocking and clearing', varEmpty, TVarData(lArray).vType);
end;


procedure TTestVariantArrays.TestClearLocked;

begin
  CheckClearLocked('Integer', varInteger);
  CheckClearLocked('Variant', varVariant);
end;


procedure TTestVariantArrays.TestAssignToLocked;

var
  lArray: Variant;
  lRaised: TClass;

begin
  lArray := VarArrayCreate([0, 2], varInteger);
  VarArrayLock(lArray);
  lRaised := nil;
  try
    lArray := 5;
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised('Assignment to a locked array', EVariantArrayLockedError, lRaised);
  AssertTrue('The locked array stays', VarIsArray(lArray));
  AssertEquals('Bound of the array', 2, VarArrayHighBound(lArray, 1));
  VarArrayUnlock(lArray);
  VarClear(lArray);
  AssertEquals('Type after unlocking and clearing', varEmpty, TVarData(lArray).vType);
end;


procedure TTestVariantArrays.TestCopyToLocked;

var
  lSource: Variant;
  lDest: OleVariant;
  lManager: TVariantManager;
  lOriginal: PVarArray;
  lRaised: TClass;
{$IFDEF UNIX}
  lBefore, lAfter: PtrUInt;
{$ENDIF}

begin
  lSource := VarArrayCreate([0, 2], varVariant);
  lSource[1] := 42;
  lDest := VarArrayCreate([0, 2], varInteger);
  VarArrayLock(lDest);
  lOriginal := TVarData(lDest).vArray;
  lRaised := nil;
  GetVariantManager(lManager);
{$IFDEF UNIX}
  lBefore := GetFPCHeapStatus.CurrHeapUsed;
{$ENDIF}
  try
    lManager.olevarfromvar(lDest, lSource);
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
{$IFDEF UNIX}
  lAfter := GetFPCHeapStatus.CurrHeapUsed;
  AssertEquals('Memory in use after the refused copy', Int64(lBefore), Int64(lAfter));
{$ENDIF}
  AssertRaised('Copy to a locked array', EVariantArrayLockedError, lRaised);
  AssertSame('The locked array stays', lOriginal, TVarData(lDest).vArray);
  VarArrayUnlock(lDest);
end;


procedure TTestVariantArrays.TestCopyArrayRef;

var
  lArray, lCopy: Variant;
  lRef: TVarData;

begin
  lArray := VarArrayCreate([0, 2], varInteger);
  lArray[1] := 42;
  MakeRef(lRef, varArray or varInteger, @TVarData(lArray).vArray);
  lCopy := Variant(lRef);
  AssertEquals('Type of the copy', varArray or varByRef or varInteger, TVarData(lCopy).vType);
  AssertSame('Address of the copy', @TVarData(lArray).vArray, TVarData(lCopy).vPointer);
  AssertEquals('Bound of the array', 2, VarArrayHighBound(lArray, 1));
  AssertEquals('Element of the array', 42, Integer(lArray[1]));
end;


procedure TTestVariantArrays.TestCopyRefElement;

var
  lArray, lHolder, lCopy: Variant;
  lRef: TVarData;
  lData: PVarData;

begin
  lArray := VarArrayCreate([0, 2], varInteger);
  lArray[1] := 42;
  MakeRef(lRef, varArray or varInteger, @TVarData(lArray).vArray);
  lHolder := VarArrayCreate([0, 0], varVariant);
  lHolder[0] := Variant(lRef);
  lCopy := lHolder;
  lData := VarArrayLock(lCopy);
  try
    AssertEquals('Type of the element', varArray or varByRef or varInteger, lData^.vType);
    AssertSame('Address of the element', @TVarData(lArray).vArray, lData^.vPointer);
  finally
    VarArrayUnlock(lCopy);
  end;
  AssertEquals('Element of the array referred to', 42, Integer(lArray[1]));
end;


procedure TTestVariantArrays.CheckCopyRef(aType: TVarType);

var
  lBuffer: array[0..15] of Byte;
  lRef, lDest: TVarData;
  lCopy: Variant;
  lName: string;

begin
  lName := '$' + IntToHex(aType, 4) + ' by reference';
  FillChar(lBuffer, SizeOf(lBuffer), 0);
  MakeRef(lRef, aType, @lBuffer);
  VariantInit(lDest);
  lDest.vType := varInteger;
  lDest.vInteger := 7;
  AssertEquals(lName + ': result of VariantCopy', VAR_OK, VariantCopy(lDest, lRef));
  AssertEquals(lName + ': type from VariantCopy', aType or varByRef, lDest.vType);
  AssertSame(lName + ': address from VariantCopy', @lBuffer, lDest.vPointer);
  lCopy := Variant(lRef);
  AssertEquals(lName + ': type of the copy', aType or varByRef, TVarData(lCopy).vType);
  AssertSame(lName + ': address of the copy', @lBuffer, TVarData(lCopy).vPointer);
  TVarData(lCopy).vType := varEmpty;
end;


procedure TTestVariantArrays.CheckRefuseCopyRef(aType: TVarType);

var
  lBuffer: array[0..15] of Byte;
  lRef, lDest: TVarData;
  lCopy: Variant;
  lName: string;
  lRaised: TClass;

begin
  lName := '$' + IntToHex(aType, 4) + ' by reference';
  FillChar(lBuffer, SizeOf(lBuffer), 0);
  MakeRef(lRef, aType, @lBuffer);
  VariantInit(lDest);
  lDest.vType := varInteger;
  lDest.vInteger := 7;
  AssertEquals(lName + ': result of VariantCopy', VAR_BADVARTYPE, VariantCopy(lDest, lRef));
  AssertEquals(lName + ': type of the destination', varInteger, lDest.vType);
  AssertEquals(lName + ': value of the destination', 7, lDest.vInteger);
  lRaised := nil;
  try
    lCopy := Variant(lRef);
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised(lName + ': copy', EVariantBadVarTypeError, lRaised);
  lRaised := nil;
  try
    lCopy := Variant(lRef) + 3;
  except
    on E: Exception do
      lRaised := E.ClassType;
  end;
  AssertRaised(lName + ': sum', EVariantBadVarTypeError, lRaised);
end;


procedure TTestVariantArrays.TestCopyRefs;

const
  cKnown: array[0..7] of TVarType = (varSmallInt, varInteger, varOleStr, varVariant, varDecimal, varShortInt, varQWord, $17);
  cUnknown: array[0..4] of TVarType = ($0F, $18, $200, $1000 or varInteger, $8000 or varInteger);

var
  lType: TVarType;

begin
  for lType in cKnown do
    CheckCopyRef(lType);
{$IFNDEF WINDOWS}
  CheckCopyRef(varAny);
  CheckCopyRef(varUString);
{$ENDIF}
  for lType in cUnknown do
    CheckRefuseCopyRef(lType);
end;


procedure TTestVariantArrays.TestSafeArrayCopy;

const
  cCount = 3;

  procedure CheckArray(const aMessage: string; aArray: PVarArray);

  var
    lIndex: LongInt;
    lItem: TVarData;

  begin
    for lIndex := 0 to cCount - 1 do
      begin
      VariantInit(lItem);
      AssertEquals(aMessage + ': result of reading', VAR_OK, SafeArrayGetElement(aArray, @lIndex, @lItem));
      AssertEquals(aMessage + ': type', varInteger, lItem.vType);
      AssertEquals(aMessage + ': value', 100 + lIndex, lItem.vInteger);
      VariantClear(lItem);
      end;
  end;

var
  lBounds: TVarArrayBoundArray;
  lSource, lCopy: PVarArray;
  lItem, lVar, lVarCopy: TVarData;
  lIndex: LongInt;

begin
  lBounds[0].LowBound := 0;
  lBounds[0].ElementCount := cCount;
  lSource := SafeArrayCreate(varVariant, 1, lBounds);
  AssertNotNull('Array', lSource);
  for lIndex := 0 to cCount - 1 do
    begin
    VariantInit(lItem);
    lItem.vType := varInteger;
    lItem.vInteger := 100 + lIndex;
    AssertEquals('Result of writing', VAR_OK, SafeArrayPutElement(lSource, @lIndex, @lItem));
    end;
  lCopy := nil;
  AssertEquals('Result of SafeArrayCopy', VAR_OK, SafeArrayCopy(lSource, lCopy));
  CheckArray('Copy', lCopy);
  CheckArray('Source', lSource);
  VariantInit(lVar);
  VariantInit(lVarCopy);
  lVar.vType := varVariant or varArray;
  lVar.vArray := lCopy;
  AssertEquals('Result of VariantCopy', VAR_OK, VariantCopy(lVarCopy, lVar));
  AssertNotSame('VariantCopy makes an array of its own', lCopy, lVarCopy.vArray);
  CheckArray('Copied variant', lVarCopy.vArray);
  VariantClear(lVarCopy);
  VariantClear(lVar);
  SafeArrayDestroy(lSource);
end;


procedure TTestVariantArrays.TestSafeArrayCopyOutOfMemory;

const
  cCount = 4001;

  procedure CheckRefused(const aMessage: string; aSize: PtrUInt);

  var
    lHook: TMemoryManager;
    lBounds: TVarArrayBoundArray;
    lSource, lCopy: PVarArray;
    lResult: HRESULT;

  begin
    lBounds[0].LowBound := 0;
    lBounds[0].ElementCount := cCount;
    lSource := SafeArrayCreate(varByte, 1, lBounds);
    AssertNotNull(aMessage + ': array', lSource);
    lCopy := nil;
    GetMemoryManager(OldManager);
    lHook := OldManager;
    lHook.GetMem := @HookGetMem;
    SetMemoryManager(lHook);
    try
      FailSize := aSize;
      lResult := SafeArrayCopy(lSource, lCopy);
    finally
      FailSize := 0;
      SetMemoryManager(OldManager);
    end;
{$IF not (defined(WIN32) or defined(WIN64))}
    AssertEquals(aMessage + ': result', VAR_OUTOFMEMORY, lResult);
{$ENDIF}
    if lResult = VAR_OK then
      SafeArrayDestroy(lCopy);
    AssertEquals(aMessage + ': the array is not locked', VAR_OK, SafeArrayDestroy(lSource));
  end;

begin
  CheckRefused('Elements', cCount);
  CheckRefused('Descriptor', SizeOf(TVarArray));
end;


initialization
  RegisterTest(TTestVariantArrays);
end.
