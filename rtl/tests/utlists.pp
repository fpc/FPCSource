unit utlists;

{$mode objfpc}{$H+}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.Classes, System.SysUtils, System.Types, System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  Classes, SysUtils, Types, punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

const
  C_COUNT = 50;

// Enumerates a TFPList, a TList and empty instances of both
procedure TestEnumLists;

var
  lFPList: TFPList;
  lList: TList;
  lP: Pointer;
  i, lIndex: Integer;

begin
  lFPList:=TFPList.Create;
  lList:=TList.Create;
  try
    lIndex:=0;
    for lP in lFPList do
      Inc(lIndex);
    AssertTrue('Empty TFPList yields no element',lIndex=0);
    for lP in lList do
      Inc(lIndex);
    AssertTrue('Empty TList yields no element',lIndex=0);
    for i:=1 to C_COUNT do
      begin
        lFPList.Add(Pointer(PtrUInt(i)));
        lList.Add(Pointer(PtrUInt(i*2)));
      end;
    lIndex:=0;
    for lP in lFPList do
      begin
        AssertTrue('TFPList element '+IntToStr(lIndex),lP=lFPList[lIndex]);
        Inc(lIndex);
      end;
    AssertTrue('TFPList yields Count elements',lIndex=C_COUNT);
    lIndex:=0;
    for lP in lList do
      begin
        AssertTrue('TList element '+IntToStr(lIndex),lP=lList[lIndex]);
        Inc(lIndex);
      end;
    AssertTrue('TList yields Count elements',lIndex=C_COUNT);
  finally
    lList.Free;
    lFPList.Free;
  end;
end;


// Enumerates a TStringList
procedure TestEnumStrings;

var
  lStrings: TStringList;
  lS: string;
  i, lIndex: Integer;

begin
  lStrings:=TStringList.Create;
  try
    for i:=1 to C_COUNT do
      lStrings.Add('Item'+IntToStr(i));
    lIndex:=0;
    for lS in lStrings do
      begin
        AssertTrue('TStringList element '+IntToStr(lIndex),lS='Item'+IntToStr(lIndex+1));
        Inc(lIndex);
      end;
    AssertTrue('TStringList yields Count elements',lIndex=C_COUNT);
  finally
    lStrings.Free;
  end;
end;


// Enumerates a TCollection
procedure TestEnumCollection;

var
  lCollection: TCollection;
  lItem: TCollectionItem;
  i, lIndex: Integer;

begin
  lCollection:=TCollection.Create(TCollectionItem);
  try
    for i:=1 to C_COUNT do
      lCollection.Add;
    lIndex:=0;
    for lItem in lCollection do
      begin
        AssertTrue('TCollection element '+IntToStr(lIndex),lItem=lCollection.Items[lIndex]);
        Inc(lIndex);
      end;
    AssertTrue('TCollection yields Count elements',lIndex=C_COUNT);
  finally
    lCollection.Free;
  end;
end;


// Enumerates the owned components of a TComponent
procedure TestEnumComponent;

var
  lOwner, lComp: TComponent;
  i, lIndex: Integer;

begin
  lOwner:=TComponent.Create(nil);
  try
    for i:=1 to C_COUNT do
      TComponent.Create(lOwner);
    lIndex:=0;
    for lComp in lOwner do
      begin
        AssertTrue('TComponent element '+IntToStr(lIndex),lComp=lOwner.Components[lIndex]);
        Inc(lIndex);
      end;
    AssertTrue('TComponent yields ComponentCount elements',lIndex=C_COUNT);
  finally
    lOwner.Free;
  end;
end;


// Enumerates a TInterfaceList
procedure TestEnumInterfaceList;

var
  lIntfs: TInterfaceList;
  lIntf: IUnknown;
  i, lIndex: Integer;

begin
  lIntfs:=TInterfaceList.Create;
  try
    for i:=1 to C_COUNT do
      lIntfs.Add(TInterfacedObject.Create);
    lIndex:=0;
    for lIntf in lIntfs do
      begin
        AssertTrue('TInterfaceList element '+IntToStr(lIndex),lIntf=lIntfs[lIndex]);
        Inc(lIndex);
      end;
    lIntf:=nil;
    AssertTrue('TInterfaceList yields Count elements',lIndex=C_COUNT);
  finally
    lIntfs.Free;
  end;
end;


// Compares pointers as numbers
function PtrNumComparer(P1, P2: Pointer): Integer;

begin
  if PtrUInt(P1) > PtrUInt(P2) then
    Result := 1
  else if PtrUInt(P1) < PtrUInt(P2) then
    Result := -1
  else
    Result := 0;
end;


procedure TestListSort;

const
  NumTests = 100;
  NumItems = 20;
  MaxNum = 65535;
type
  TTestArray = array [0..NumItems - 1] of PtrUInt;
var
  Lst: TList;
  T, I, J: Integer;
  TstArr: TTestArray;
  SortedArr: TTestArray;

  procedure BubbleSort(var Arr: TTestArray);
  var
    Done: Boolean;
    I: Integer;
    tmp: PtrUInt;
  begin
    repeat
      Done := True;
      for I := Low(Arr) to High(Arr) - 1 do
        if Arr[I] > Arr[I + 1] then
        begin
          tmp := Arr[I];
          Arr[I] := Arr[I + 1];
          Arr[I + 1] := tmp;
          Done := False;
        end;
    until Done;
  end;

begin
  for T := 1 to NumTests do
  begin
    for I := Low(TstArr) to High(TstArr) do
      TstArr[I] := PtrUInt(Random(MaxNum));
    Lst := TList.Create;
    try
      for I := Low(TstArr) to High(TstArr) do
        Lst.Add(Pointer(TstArr[I]));
      Lst.Sort(@PtrNumComparer);

      SortedArr := TstArr;
      BubbleSort(SortedArr);

      for I := Low(SortedArr) to High(SortedArr) do
        if PtrUInt(Lst[I]) <> SortedArr[I] then
          FailExit('Items are not sorted');
    finally
      Lst.Free;
    end;
  end;
end;


type
  // String list that records the special characters seen while its strings are read.
  TWatchedStrings = class(TStringList)
  protected
    function Get(Index: Integer): string; override;
  public
    SeenDelimiter: Char;
    SeenQuoteChar: Char;
    SeenStrict: Boolean;
    // Exposes DoGetDelimitedText.
    function CallDoGetDelimitedText(aDelimiter, aQuoteChar: Char; aStrictDelimiter: Boolean): string;
  end;

function TWatchedStrings.Get(Index: Integer): string;

begin
  SeenDelimiter:=Delimiter;
  SeenQuoteChar:=QuoteChar;
  SeenStrict:=StrictDelimiter;
  Result:=inherited Get(Index);
end;


function TWatchedStrings.CallDoGetDelimitedText(aDelimiter, aQuoteChar: Char; aStrictDelimiter: Boolean): string;

begin
  Result:=DoGetDelimitedText(aDelimiter,aQuoteChar,aStrictDelimiter);
end;


procedure TestDelimited;

var
  lList: TWatchedStrings;

begin
  lList:=TWatchedStrings.Create;
  try
    lList.AddStrings(['a','b c','d,e','f"g','','h;i','j''k']);
    lList.Delimiter:=';';
    lList.QuoteChar:='''';
    lList.StrictDelimiter:=True;

    AssertEquals('CommaText','a,"b c","d,e","f""g",,h;i,j''k',lList.CommaText);
    AssertTrue('CommaText keeps Delimiter', lList.Delimiter=';');
    AssertTrue('CommaText keeps QuoteChar', lList.QuoteChar='''');
    AssertTrue('CommaText keeps StrictDelimiter', lList.StrictDelimiter);
    AssertTrue('Strings are read with the list''s own settings during CommaText',
      (lList.SeenDelimiter=';') and (lList.SeenQuoteChar='''') and lList.SeenStrict);

    AssertEquals('DelimitedText strict','a;b c;d,e;f"g;;''h;i'';''j''''k''',lList.DelimitedText);
    lList.StrictDelimiter:=False;
    AssertEquals('DelimitedText not strict','a;''b c'';d,e;f"g;;''h;i'';''j''''k''',lList.DelimitedText);

    AssertEquals('DoGetDelimitedText comma',lList.CommaText,lList.CallDoGetDelimitedText(',','"',False));
    AssertEquals('DoGetDelimitedText pipe','a|b c|d,e|"f""g"||h;i|j''k',lList.CallDoGetDelimitedText('|','"',True));
    AssertEquals('DoGetDelimitedText without quote char','a;b c;d,e;f"g;;h;i;j''k',lList.CallDoGetDelimitedText(';',#0,False));
    AssertTrue('DoGetDelimitedText keeps Delimiter', lList.Delimiter=';');

    lList.AlwaysQuote:=True;
    AssertEquals('CommaText AlwaysQuote','"a","b c","d,e","f""g","","h;i","j''k"',lList.CommaText);
    AssertEquals('DelimitedText AlwaysQuote','''a'';''b c'';''d,e'';''f"g'';'''';''h;i'';''j''''k''',lList.DelimitedText);
    lList.AlwaysQuote:=False;

    lList.Clear;
    lList.Add(#9'tab');
    AssertEquals('CommaText control character','"'#9'tab"',lList.CommaText);
    lList.StrictDelimiter:=True;
    AssertEquals('DelimitedText strict control character',#9'tab',lList.DelimitedText);

    lList.Clear;
    lList.Add('');
    AssertEquals('CommaText single empty string','""',lList.CommaText);
    AssertEquals('DelimitedText single empty string','''''',lList.DelimitedText);

    lList.Clear;
    AssertEquals('CommaText empty list','',lList.CommaText);
    AssertEquals('DelimitedText empty list','',lList.DelimitedText);
  finally
    lList.Free;
  end;
end;


procedure TestIndexOf;

var
  lList: TStringList;

begin
  lList:=TStringList.Create;
  try
    lList.AddStrings(['a','b','c','b','d']);
    AssertEquals('IndexOf without start',1,lList.IndexOf('b'));
    AssertEquals('IndexOf with start on TStringList',3,lList.IndexOf('b',2));
    AssertEquals('IndexOf with start past the only match',-1,lList.IndexOf('a',1));
    AssertEquals('LastIndexOf without start',3,lList.LastIndexOf('b'));
    AssertEquals('LastIndexOf with start on TStringList',1,lList.LastIndexOf('b',2));
    AssertEquals('IndexOf with a negative start counts from the end',4,lList.IndexOf('d',-1));
    lList.Sorted:=True;
    AssertEquals('IndexOf on a sorted list',3,lList.IndexOf('c'));
    AssertEquals('IndexOf with start inside the run of equal strings',2,lList.IndexOf('b',2));
    AssertEquals('IndexOf with start before the run of equal strings',1,lList.IndexOf('b',0));
    AssertEquals('IndexOf with start after the run of equal strings',-1,lList.IndexOf('b',3));
    AssertEquals('IndexOf with start of a missing string',-1,lList.IndexOf('x',0));
    AssertEquals('IndexOf with start past the end',-1,lList.IndexOf('d',5));
    AssertEquals('IndexOf with a negative start on a sorted list',4,lList.IndexOf('d',-1));
    AssertEquals('IndexOf with a start before the beginning',0,lList.IndexOf('a',-10));
    lList.Clear;
    lList.Duplicates:=dupAccept;
    lList.AddStrings(['b','a','b','c','b','a']);
    AssertEquals('IndexOf with start before three equal strings',2,lList.IndexOf('b',1));
    AssertEquals('IndexOf with start on the second of three equal strings',3,lList.IndexOf('b',3));
    AssertEquals('IndexOf with start on the last of two equal strings',1,lList.IndexOf('a',1));
    AssertEquals('IndexOf with start before a single string',5,lList.IndexOf('c',2));
  finally
    lList.Free;
  end;
end;


type
  TChangeCounter = class
  private
    FList: TStringList;
    FCount: Integer;
    procedure Change(Sender: TObject);
  public
    constructor Create;
    destructor Destroy; override;
    procedure DoTest;
  end;

procedure TChangeCounter.Change(Sender: TObject);

begin
  Inc(FCount);
end;


constructor TChangeCounter.Create;

begin
  FCount := 0;
  FList := TStringList.Create;
  FList.OwnsObjects := True;
  FList.OnChange := @Change;
end;

destructor TChangeCounter.Destroy;

begin
  FList.Free;
  inherited Destroy;
end;


procedure TChangeCounter.DoTest;

begin
  FCount := 0;
  FList.AddObject('Added',TObject.Create);
  AssertEquals('AddObject calls OnChange once',1,FCount);

  FCount := 0;
  FList.InsertObject(0, 'Inserted',TObject.Create);
  AssertEquals('InsertObject calls OnChange once',1,FCount);

  FCount := 0;
  FList.AddPair('Name','Value',TObject.Create);
  AssertEquals('AddPair calls OnChange once',1,FCount);
end;


procedure TestOnChange;

var
  lCounter: TChangeCounter;

begin
  lCounter:=TChangeCounter.Create;
  try
    lCounter.DoTest;
  finally
    lCounter.Free;
  end;
end;


procedure TestListIndexError;

var
  lList: TList;
  lRaised: Boolean;

begin
  lRaised:=False;
  lList:=TList.Create;
  try
    try
      lList[0];
    except
      on EListError do
        lRaised:=True;
    end;
  finally
    lList.Free;
  end;
  AssertTrue('tw0877: Item of an empty list raises EListError',lRaised);
end;


procedure TestCommaText;

var
  lList: TStringList;

begin
  lList:=TStringList.Create;
  try
    lList.CommaText:='"0","6","-1"';
    AssertEquals('tw1250: Count of quoted values',3,lList.Count);
    AssertEquals('tw1250: First value','0',lList[0]);
    AssertEquals('tw1250: Last value','-1',lList[2]);
    lList.CommaText:='"OK"';
    AssertEquals('tw1445: Count of single value',1,lList.Count);
    AssertEquals('tw1445: Single value','OK',lList[0]);
    lList.CommaText:='';
    AssertEquals('tw1445: Count of empty text',0,lList.Count);
    lList.Delimiter:=' ';
    lList.QuoteChar:=#0;
    lList.Add('1');
    lList.Add('2');
    AssertEquals('tw3719: DelimitedText without quote character','1 2',lList.DelimitedText);
  finally
    lList.Free;
  end;
end;


type
  TIntItem = class(TCollectionItem)
  public
    Value: Integer;
    procedure Assign(aSource: TPersistent); override;
    procedure DoChanged;
  end;

  TUpdateCollection = class(TCollection)
  public
    Updates: Integer;
    procedure Update(aItem: TCollectionItem); override;
  end;

procedure TIntItem.Assign(aSource: TPersistent);

begin
  Value:=(aSource as TIntItem).Value;
end;


procedure TIntItem.DoChanged;

begin
  Changed(False);
end;


procedure TUpdateCollection.Update(aItem: TCollectionItem);

begin
  Inc(Updates);
  inherited Update(aItem);
end;


procedure TestCollectionItems;

const
  cExpected : array[0..5] of Integer = (4,1,2,5,3,6);

var
  lSource,lDest: TCollection;
  I: Integer;

begin
  lSource:=TCollection.Create(TIntItem);
  lDest:=TCollection.Create(TIntItem);
  try
    TIntItem(lSource.Add).Value:=1;
    TIntItem(lSource.Add).Value:=2;
    TIntItem(lSource.Add).Value:=3;
    TIntItem(lSource.Insert(0)).Value:=4;
    TIntItem(lSource.Insert(3)).Value:=5;
    TIntItem(lSource.Insert(5)).Value:=6;
    AssertEquals('tw3589: Count after Insert',6,lSource.Count);
    for I:=0 to 5 do
      AssertEquals('tw3589: Item '+IntToStr(I),cExpected[I],TIntItem(lSource.Items[I]).Value);
    lDest.Assign(lSource);
    AssertEquals('tw3041: Count after Assign',6,lDest.Count);
    for I:=0 to 5 do
      AssertEquals('tw3041: Assigned item '+IntToStr(I),cExpected[I],TIntItem(lDest.Items[I]).Value);
  finally
    lDest.Free;
    lSource.Free;
  end;
end;


procedure TestCollectionUpdate;

var
  lCollection: TUpdateCollection;
  lItem: TIntItem;
  I: Integer;

begin
  lCollection:=TUpdateCollection.Create(TIntItem);
  try
    lItem:=TIntItem(lCollection.Add);
    lCollection.Updates:=0;
    lCollection.BeginUpdate;
    try
      for I:=0 to 9 do
        lItem.DoChanged;
    finally
      lCollection.EndUpdate;
    end;
    AssertEquals('tw13813: Number of updates after EndUpdate',1,lCollection.Updates);
  finally
    lCollection.Free;
  end;
end;


// Checks that the points have coordinates 1, 2, ...
procedure CheckPoints(const aPoints: array of TPoint);

var
  I: Integer;

begin
  for I:=Low(aPoints) to High(aPoints) do
    begin
    AssertEquals('tw2432: X of point '+IntToStr(I),I+1,aPoints[I].X);
    AssertEquals('tw2432: Y of point '+IntToStr(I),I+1,aPoints[I].Y);
    end;
end;


procedure TestPoint;

begin
  CheckPoints([Point(1,1),Point(2,2),Point(3,3),Point(4,4),Point(5,5)]);
end;


procedure RegisterTests;

var
  P: PSuite;

begin
  P:=EnsureSuite('Classes');
  AddTest('ListEnumerators',@TestEnumLists,P);
  AddTest('StringListEnumerator',@TestEnumStrings,P);
  AddTest('CollectionEnumerator',@TestEnumCollection,P);
  AddTest('ComponentEnumerator',@TestEnumComponent,P);
  AddTest('InterfaceListEnumerator',@TestEnumInterfaceList,P);
  AddTest('ListSort',@TestListSort,P);
  AddTest('ListIndexError',@TestListIndexError,P);
  AddTest('CommaText',@TestCommaText,P);
  AddTest('DelimitedText',@TestDelimited,P);
  AddTest('IndexOf',@TestIndexOf,P);
  AddTest('OnChange',@TestOnChange,P);
  AddTest('CollectionItems',@TestCollectionItems,P);
  AddTest('CollectionUpdate',@TestCollectionUpdate,P);
  AddTest('Point',@TestPoint,P);
end;


initialization
  RegisterTests;
end.
