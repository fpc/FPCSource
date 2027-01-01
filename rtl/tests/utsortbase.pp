{ Unit tests for the default sorting algorithm of SortBase. }
unit utsortbase;

{$mode objfpc}{$H-}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  utrtl, System.SortBase, System.PUnit;
{$ELSE FPC_DOTTEDUNITS}
uses
  utrtl, sortbase, punit;
{$ENDIF FPC_DOTTEDUNITS}

const
  MaxCount = 64;

type
  TElements = array[0..MaxCount-1] of Integer;
  TPointers = array[0..MaxCount-1] of Pointer;

// Compares two elements
function CompareElements(aItem1, aItem2: Pointer): Integer;

begin
  Result:=Ord(PInteger(aItem1)^>PInteger(aItem2)^)-Ord(PInteger(aItem1)^<PInteger(aItem2)^);
end;


// Compares two elements, aContext is not used
function CompareElementsContext(aItem1, aItem2, aContext: Pointer): Integer;

begin
  Result:=CompareElements(aItem1,aItem2);
end;


// Exchanges two elements, aContext is not used
procedure ExchangeElements(aItem1, aItem2, aContext: Pointer);

var
  lValue: Integer;

begin
  lValue:=PInteger(aItem1)^;
  PInteger(aItem1)^:=PInteger(aItem2)^;
  PInteger(aItem2)^:=lValue;
end;


// Sorts the first aCount elements with an insertion sort
procedure ReferenceSort(var aElements: TElements; aCount: Integer);

var
  i, j, lValue: Integer;

begin
  for j:=1 to aCount-1 do
    begin
    i:=j;
    lValue:=aElements[i];
    while (i>0) and (aElements[i-1]>lValue) do
      begin
      aElements[i]:=aElements[i-1];
      Dec(i);
      end;
    aElements[i]:=lValue;
    end;
end;


// Returns the first aCount elements as text
function ElementsToStr(const aElements: TElements; aCount: Integer): TTestString;

var
  i: Integer;
  lValue: string[11];

begin
  Result:='';
  for i:=0 to aCount-1 do
    begin
    Str(aElements[i],lValue);
    Result:=Result+' '+lValue;
    end;
end;


// Fails and returns False when the first aCount elements of aActual differ from aExpected
function CheckElements(const aSorter: TTestString; const aOriginal, aExpected, aActual: TElements; aCount: Integer): Boolean;

var
  i: Integer;

begin
  Result:=True;
  for i:=0 to aCount-1 do
    if aActual[i]<>aExpected[i] then
      exit(Fail(aSorter+' of'+ElementsToStr(aOriginal,aCount)+' gives'+ElementsToStr(aActual,aCount)));
end;


// Checks that the pointers are in sorted order and that the elements did not move
function CheckPointers(const aSorter: TTestString; const aOriginal, aExpected, aElements: TElements; const aPointers: TPointers; aCount: Integer): Boolean;

var
  i: Integer;
  lActual: TElements;

begin
  Result:=CheckElements(aSorter+' moves elements, sort',aOriginal,aOriginal,aElements,aCount);
  if not Result then
    exit;
  for i:=0 to aCount-1 do
    lActual[i]:=PInteger(aPointers[i])^;
  Result:=CheckElements(aSorter,aOriginal,aExpected,lActual,aCount);
end;


// Sorts the first aCount elements with all sorters of the default algorithm. Returns False after a failure
function CheckSorters(const aOriginal: TElements; aCount: Integer): Boolean;

var
  lExpected, lElements: TElements;
  lPointers: TPointers;
  i: Integer;

begin
  Result:=False;
  lExpected:=aOriginal;
  ReferenceSort(lExpected,aCount);

  lElements:=aOriginal;
  DefaultSortingAlgorithm^.ItemListSorter_ContextComparer(@lElements[0],aCount,SizeOf(Integer),@CompareElementsContext,nil);
  if not CheckElements('ItemListSorter_ContextComparer',aOriginal,lExpected,lElements,aCount) then
    exit;

  lElements:=aOriginal;
  DefaultSortingAlgorithm^.ItemListSorter_CustomItemExchanger_ContextComparer(@lElements[0],aCount,SizeOf(Integer),
    @CompareElementsContext,@ExchangeElements,nil);
  if not CheckElements('ItemListSorter_CustomItemExchanger_ContextComparer',aOriginal,lExpected,lElements,aCount) then
    exit;

  lElements:=aOriginal;
  for i:=0 to aCount-1 do
    lPointers[i]:=@lElements[i];
  DefaultSortingAlgorithm^.PtrListSorter_ContextComparer(@lPointers[0],aCount,@CompareElementsContext,nil);
  if not CheckPointers('PtrListSorter_ContextComparer',aOriginal,lExpected,lElements,lPointers,aCount) then
    exit;

  for i:=0 to aCount-1 do
    lPointers[i]:=@lElements[i];
  DefaultSortingAlgorithm^.PtrListSorter_NoContextComparer(@lPointers[0],aCount,@CompareElements);
  Result:=CheckPointers('PtrListSorter_NoContextComparer',aOriginal,lExpected,lElements,lPointers,aCount);
end;


// Checks all arrays of aCount elements with the values 0 to aCount-1, from position aPos on. Returns False after a failure
function CheckVariations(var aElements: TElements; aPos, aCount: Integer): Boolean;

var
  i: Integer;

begin
  Result:=True;
  if aPos=aCount then
    Result:=CheckSorters(aElements,aCount)
  else
    for i:=0 to aCount-1 do
      begin
      aElements[aPos]:=i;
      if not CheckVariations(aElements,aPos+1,aCount) then
        exit(False);
      end;
end;


// Checks all permutations of the first aCount elements, from position aPos on. Returns False after a failure
function CheckPermutations(var aElements: TElements; aPos, aCount: Integer): Boolean;

var
  i: Integer;

begin
  Result:=True;
  if aPos=aCount then
    Result:=CheckSorters(aElements,aCount)
  else
    for i:=aPos to aCount-1 do
      begin
      ExchangeElements(@aElements[aPos],@aElements[i],nil);
      if not CheckPermutations(aElements,aPos+1,aCount) then
        exit(False);
      ExchangeElements(@aElements[aPos],@aElements[i],nil);
      end;
end;


procedure TestVariations;

var
  lElements: TElements;
  lCount: Integer;

begin
  lElements:=Default(TElements);
  for lCount:=1 to 6 do
    if not CheckVariations(lElements,0,lCount) then
      exit;
end;


procedure TestPermutations;

const
  Count = 7;

var
  lElements: TElements;
  i: Integer;

begin
  lElements:=Default(TElements);
  for i:=0 to Count-1 do
    lElements[i]:=i;
  CheckPermutations(lElements,0,Count);
end;


procedure TestLargerSizes;

const
  Sizes: array[0..4] of Integer = (7, 8, 16, 32, MaxCount);

var
  lElements: TElements;
  lSize, lCount, lTrial, i: Integer;

begin
  RandSeed:=12345;
  lElements:=Default(TElements);
  for lSize:=Low(Sizes) to High(Sizes) do
    begin
    lCount:=Sizes[lSize];
    for i:=0 to lCount-1 do
      lElements[i]:=i;
    if not CheckSorters(lElements,lCount) then
      exit;
    for i:=0 to lCount-1 do
      lElements[i]:=lCount-1-i;
    if not CheckSorters(lElements,lCount) then
      exit;
    for i:=0 to lCount-1 do
      lElements[i]:=5;
    if not CheckSorters(lElements,lCount) then
      exit;
    for lTrial:=1 to 100 do
      begin
      for i:=0 to lCount-1 do
        lElements[i]:=Random(lCount);
      if not CheckSorters(lElements,lCount) then
        exit;
      for i:=0 to lCount-1 do
        lElements[i]:=Random(4);
      if not CheckSorters(lElements,lCount) then
        exit;
      end;
    end;
end;


// Registers the tests
procedure RegisterTests;

var
  P: PSuite;

begin
  P:=EnsureSuite('SortBase');
  AddTest('Variations',@TestVariations,P);
  AddTest('Permutations',@TestPermutations,P);
  AddTest('LargerSizes',@TestLargerSizes,P);
end;


initialization
  RegisterTests;
end.
