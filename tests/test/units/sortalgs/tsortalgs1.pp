program tsortalgs1;

{$MODE objfpc}

uses
  sortbase, sortalgs;

const
  Max = 64;

  RelTestMin = 1;
  RelTestMax = 6;

type
  PElement = ^Integer;
  TElement = Integer;
  TArray = array [0..Max] of TElement;
  TPtrArray = array [0..Max] of PElement;

const
  Algorithms: array [0..2] of PSortingAlgorithm = (
    @HeapSort,
    @RandomizedQuickSort,
    @IntroSort
  );

procedure Fail;
begin
  Writeln('Err!');
  Halt(1);
end;

procedure CheckEqual(const Arr1, Arr2: TArray; N: Integer);
var
  I: Integer;
begin
  for I := 0 to N - 1 do
    if Arr1[I] <> Arr2[I] then
      Fail;
end;

procedure CheckPtrArrayDerefEqual(const PtrArr: TPtrArray; const Arr: TArray; N: Integer);
var
  I: Integer;
begin
  for I := 0 to N - 1 do
    if PtrArr[I]^ <> Arr[I] then
      Fail;
end;

procedure InitPtrArr(const Arr: TArray; var PtrArr: TPtrArray; N: Integer);
var
  I: Integer;
begin
  for I := 0 to N - 1 do
    PtrArr[I] := @Arr[I];
end;

procedure Sort(var Arr: TArray; N: Integer);
var
  I, J: Integer;
  tmp: TElement;
begin
  for J := 1 to N - 1 do
  begin
    I := J;
    tmp := Arr[I];
    while (I > 0) and (Arr[I - 1] > tmp) do
    begin
      Arr[I] := Arr[I - 1];
      Dec(I);
    end;
    Arr[I] := tmp;
  end;
end;

function ListSortComparer_NoContext(Item1, Item2: Pointer): Integer;
begin
  if PElement(Item1)^ > PElement(Item2)^ then
    Result := 1
  else if PElement(Item1)^ < PElement(Item2)^ then
    Result := -1
  else
    Result := 0;
end;

function ListSortComparer_Context(Item1, Item2, Context: Pointer): Integer;
begin
  if PElement(Item1)^ > PElement(Item2)^ then
    Result := 1
  else if PElement(Item1)^ < PElement(Item2)^ then
    Result := -1
  else
    Result := 0;
end;

procedure ListSortCustomItemExchanger_Context(Item1, Item2, Context: Pointer);
var
  tmp: TElement;
begin
  tmp := PElement(Item1)^;
  PElement(Item1)^ := PElement(Item2)^;
  PElement(Item2)^ := tmp;
end;

procedure TestSortWithAlg(SortingAlgorithmUnderTest: PSortingAlgorithm; const OrigArr, SortArr: TArray; N: Integer);
var
  Arr: TArray;
  PtrArr: TPtrArray;
begin
  Move(OrigArr[0], Arr[0], N * SizeOf(TElement));
  SortingAlgorithmUnderTest^.ItemListSorter_ContextComparer(@Arr[0], N, SizeOf(TElement), @ListSortComparer_Context, nil);
  CheckEqual(Arr, SortArr, N);

  Move(OrigArr[0], Arr[0], N * SizeOf(TElement));
  SortingAlgorithmUnderTest^.ItemListSorter_CustomItemExchanger_ContextComparer(@Arr[0], N, SizeOf(TElement), @ListSortComparer_Context, @ListSortCustomItemExchanger_Context, nil);
  CheckEqual(Arr, SortArr, N);

  Move(OrigArr[0], Arr[0], N * SizeOf(TElement));
  InitPtrArr(Arr, PtrArr, N);
  SortingAlgorithmUnderTest^.PtrListSorter_ContextComparer(@PtrArr, N, @ListSortComparer_Context, nil);
  CheckEqual(Arr, OrigArr, N);
  CheckPtrArrayDerefEqual(PtrArr, SortArr, N);

  Move(OrigArr[0], Arr[0], N * SizeOf(TElement));
  InitPtrArr(Arr, PtrArr, N);
  SortingAlgorithmUnderTest^.PtrListSorter_NoContextComparer(@PtrArr, N, @ListSortComparer_NoContext);
  CheckEqual(Arr, OrigArr, N);
  CheckPtrArrayDerefEqual(PtrArr, SortArr, N);
end;

procedure TestSort(const OrigArr: TArray; N: Integer);
var
  SortArr: TArray;
  A: Integer;
begin
  Move(OrigArr[0], SortArr[0], N * SizeOf(TElement));
  Sort(SortArr, N);
  for A := Low(Algorithms) to High(Algorithms) do
    TestSortWithAlg(Algorithms[A], OrigArr, SortArr, N);
end;

{ brute force tests the sorting algorithms by generating all variations with
  repetition of N elements chosen from the numbers [0..N-1]. This grows
  extremely fast (O(N**N)), so should be used for small values of N only. }
procedure TestAllVariations(N: Integer);
var
  Arr: TArray;

  procedure Gen(P: Integer);
  var
    I: Integer;
  begin
    if P = N then
    begin
      TestSort(Arr, N);
      exit;
    end;
    for I := 0 to N - 1 do
    begin
      Arr[P] := I;
      Gen(P + 1);
    end;
  end;

begin
  Gen(0);
end;

procedure TestAllPermutations(N: Integer);
var
  Arr: TArray;
  Used: array [0..Max] of Boolean;

  procedure Gen(P: Integer);
  var
    I: Integer;
  begin
    if P = N then
    begin
      TestSort(Arr, N);
      exit;
    end;
    for I := 0 to N - 1 do
      if not Used[I] then
      begin
        Used[I] := True;
        Arr[P] := I;
        Gen(P + 1);
        Used[I] := False;
      end;
  end;

begin
  FillChar(Used, SizeOf(Used), 0);
  Gen(0);
end;

procedure TestLargerSizes;
const
  Sizes: array [0..4] of Integer = (7, 8, 16, 32, 64);
var
  Arr: TArray;
  S, N, I, Trial: Integer;
begin
  RandSeed := 12345;
  for S := Low(Sizes) to High(Sizes) do
  begin
    N := Sizes[S];
    { sorted }
    for I := 0 to N - 1 do
      Arr[I] := I;
    TestSort(Arr, N);
    { reverse sorted }
    for I := 0 to N - 1 do
      Arr[I] := N - 1 - I;
    TestSort(Arr, N);
    { all equal }
    for I := 0 to N - 1 do
      Arr[I] := 5;
    TestSort(Arr, N);
    { random with and without duplicates }
    for Trial := 1 to 100 do
    begin
      for I := 0 to N - 1 do
        Arr[I] := Random(N);
      TestSort(Arr, N);
      for I := 0 to N - 1 do
        Arr[I] := Random(4);
      TestSort(Arr, N);
    end;
  end;
end;

procedure TestAllVariations;
var
  I: Integer;
begin
  for I := RelTestMin to RelTestMax do
    TestAllVariations(I);
  TestAllPermutations(7);
  TestLargerSizes;
end;

begin
  Writeln('Testing HeapSort, Randomized QuickSort, IntroSort');
  TestAllVariations;
  Writeln('Ok!');
end.
