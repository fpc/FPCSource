{ Tests for the keyword index that unit chmwriter writes }
unit utcchmindex;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, chmtypes, chmsitemap, chmwriter, chmreader;

type

  { TTestChmIndex }

  TTestChmIndex = class(TTestCase)
  private
    FTree, FMap: TMemoryStream;
    FHeader: TBtreeHeader;
    function Block(aNr: Integer): PByte;
    procedure CheckIndex(aCount, aDepth: Integer);
    procedure CheckIndexBlocks;
    procedure CheckListingBlocks(aCount: Integer);
    function EntrySize(aEntry: PByte; aListing: Boolean): Integer;
    function Find(const aKey: UnicodeString): Boolean;
    function KeyOf(aEntry: PByte): UnicodeString;
    procedure WriteIndex(aCount: Integer);
  protected
    procedure TearDown; override;
  published
    // One listing block, no index block.
    procedure TestOneBlock;
    // One index block above the listing blocks.
    procedure TestOneIndexLevel;
    // Index blocks on two and three levels.
    procedure TestTwoIndexLevels;
    procedure TestThreeIndexLevels;
    // Keywords that leave no room for a second one, and one that has no room.
    procedure TestLongKeywords;
  end;

implementation

const
  cBlockSize = 2048;


// Every third keyword is a "see also".
function KeyNr(aNr: Integer): String;

begin
  Result:=Format('keyword %.6d that needs some room in its block',[aNr]);
end;


procedure TTestChmIndex.TearDown;

begin
  FreeAndNil(FTree);
  FreeAndNil(FMap);
  inherited TearDown;
end;


// Write a file with aCount keywords and read its index back.
procedure TTestChmIndex.WriteIndex(aCount: Integer);

var
  lFile: TMemoryStream;
  lWriter: TChmWriter;
  lReader: TChmReader;
  lMap: TChmSiteMap;
  lItem: TChmSiteMapItem;
  I: Integer;

begin
  lReader:=nil;
  lWriter:=nil;
  lMap:=TChmSiteMap.Create(stIndex);
  lFile:=TMemoryStream.Create;
  try
    for I:=0 to aCount-1 do
      begin
      lItem:=lMap.Items.NewItem;
      lItem.AddName(KeyNr(I));
      if I mod 3=2 then
        lItem.AddSeeAlso(KeyNr(0))
      else
        lItem.AddLocal('page.htm');
      end;
    lWriter:=TChmWriter.Create(lFile,False);
    lWriter.AppendBinaryIndexFromSiteMap(lMap,False);
    lWriter.Execute;
    lFile.Position:=0;
    lReader:=TChmReader.Create(lFile,False);
    FTree:=lReader.GetObject('/$WWKeywordLinks/BTree');
    AssertNotNull('Index written',FTree);
    FMap:=lReader.GetObject('/$WWKeywordLinks/Map');
    AssertNotNull('Map written',FMap);
    FMap.Position:=2;
    FTree.Position:=0;
    FTree.ReadBuffer(FHeader,SizeOf(FHeader));
  finally
    lReader.Free;
    lWriter.Free;
    lFile.Free;
    lMap.Free;
  end;
end;


function TTestChmIndex.Block(aNr: Integer): PByte;

begin
  AssertTrue(Format('Block %d is in the file',[aNr]),(aNr>=0) and (aNr<Integer(LEtoN(FHeader.nrblock))));
  Result:=PByte(FTree.Memory)+SizeOf(TBtreeHeader)+aNr*cBlockSize;
end;


function TTestChmIndex.KeyOf(aEntry: PByte): UnicodeString;

var
  lChar: Word;

begin
  Result:='';
  lChar:=LEtoN(PWord(aEntry)^);
  while lChar<>0 do
    begin
    Result:=Result+WideChar(lChar);
    Inc(aEntry,2);
    lChar:=LEtoN(PWord(aEntry)^);
    end;
end;


function TTestChmIndex.EntrySize(aEntry: PByte; aListing: Boolean): Integer;

var
  lHead: PBtreeBlockEntry;

begin
  Result:=(Length(KeyOf(aEntry))+1)*2;
  lHead:=PBtreeBlockEntry(aEntry+Result);
  Inc(Result,SizeOf(TBtreeBlockEntry));
  if lHead^.isseealso<>0 then
    Inc(Result,(Length(KeyOf(aEntry+Result))+1)*2)
  else
    Inc(Result,LEtoN(lHead^.NrPairs)*4);
  // the number of the child, or two numbers in a listing block
  Inc(Result,4);
  if aListing then
    Inc(Result,4);
end;


// The listing blocks are a chain in the order of the keywords.
procedure TTestChmIndex.CheckListingBlocks(aCount: Integer);

var
  lNr, lPrevious, lKey, I, lPos: Integer;
  lHead: PBtreeBlockHeader;

begin
  lNr:=0;
  lPrevious:=-1;
  lKey:=0;
  repeat
    lHead:=PBtreeBlockHeader(Block(lNr));
    AssertEquals('Previous block',lPrevious,LongInt(LEtoN(lHead^.IndexOfPrevBlock)));
    AssertEquals('Map: keywords before the block',lKey,LEtoN(FMap.ReadDWord));
    AssertEquals('Map: number of the block',lNr,LEtoN(FMap.ReadDWord));
    lPos:=SizeOf(TBtreeBlockHeader);
    for I:=1 to LEtoN(lHead^.NumberOfEntries) do
      begin
      AssertEquals('Keyword',KeyNr(lKey),String(KeyOf(PByte(lHead)+lPos)));
      Inc(lPos,EntrySize(PByte(lHead)+lPos,True));
      Inc(lKey);
      end;
    AssertEquals('Free space',cBlockSize-lPos,LEtoN(lHead^.Length));
    lPrevious:=lNr;
    lNr:=LongInt(LEtoN(lHead^.IndexOfNextBlock));
  until lNr=-1;
  AssertEquals('Keywords in the chain',aCount,lKey);
  AssertEquals('Last listing block',lPrevious,LongInt(LEtoN(FHeader.lastlstblock)));
end;


// The first child of an index block is in its head and in its first entry.
procedure TTestChmIndex.CheckIndexBlocks;

var
  lNr, lPos, I: Integer;
  lHead: PBtreeIndexBlockHeader;

begin
  for lNr:=LEtoN(FHeader.lastlstblock)+1 to Integer(LEtoN(FHeader.nrblock))-1 do
    begin
    lHead:=PBtreeIndexBlockHeader(Block(lNr));
    lPos:=SizeOf(TBtreeIndexBlockHeader);
    for I:=1 to LEtoN(lHead^.NumberOfEntries) do
      begin
      Inc(lPos,EntrySize(PByte(lHead)+lPos,False));
      if I=1 then
        AssertEquals('First child',LEtoN(lHead^.IndexOfChildBlock),LEtoN(PLongWord(PByte(lHead)+lPos-4)^));
      end;
    AssertEquals('Free space of an index block',cBlockSize-lPos,LEtoN(lHead^.Length));
    end;
end;


// Go from the root to the keyword, as a viewer does.
function TTestChmIndex.Find(const aKey: UnicodeString): Boolean;

var
  lHead: PBtreeIndexBlockHeader;
  lEntry: PByte;
  lNr, lLevel, I: Integer;

begin
  lNr:=LEtoN(FHeader.indexrootblock);
  for lLevel:=LEtoN(FHeader.treedepth) downto 2 do
    begin
    lHead:=PBtreeIndexBlockHeader(Block(lNr));
    lNr:=LEtoN(lHead^.IndexOfChildBlock);
    lEntry:=PByte(lHead)+SizeOf(TBtreeIndexBlockHeader);
    for I:=1 to LEtoN(lHead^.NumberOfEntries) do
      begin
      if KeyOf(lEntry)>aKey then
        break;
      Inc(lEntry,EntrySize(lEntry,False));
      lNr:=LEtoN(PLongWord(lEntry-4)^);
      end;
    end;
  Result:=False;
  lEntry:=Block(lNr);
  I:=LEtoN(PBtreeBlockHeader(lEntry)^.NumberOfEntries);
  Inc(lEntry,SizeOf(TBtreeBlockHeader));
  while (I>0) and not Result do
    begin
    Result:=KeyOf(lEntry)=aKey;
    Inc(lEntry,EntrySize(lEntry,True));
    Dec(I);
    end;
end;


procedure TTestChmIndex.CheckIndex(aCount, aDepth: Integer);

var
  I: Integer;

begin
  WriteIndex(aCount);
  AssertEquals('Number of keywords',aCount,LEtoN(FHeader.nrkeywords));
  AssertEquals('Depth of the tree',aDepth,LEtoN(FHeader.treedepth));
  AssertEquals('Size of the file',SizeOf(TBtreeHeader)+Int64(LEtoN(FHeader.nrblock))*cBlockSize,FTree.Size);
  CheckListingBlocks(aCount);
  CheckIndexBlocks;
  for I:=0 to aCount-1 do
    AssertTrue('Found from the root: '+KeyNr(I),Find(UnicodeString(KeyNr(I))));
end;


procedure TTestChmIndex.TestOneBlock;

begin
  CheckIndex(5,1);
end;


procedure TTestChmIndex.TestOneIndexLevel;

begin
  CheckIndex(100,2);
end;


procedure TTestChmIndex.TestTwoIndexLevels;

begin
  CheckIndex(300,3);
end;


procedure TTestChmIndex.TestThreeIndexLevels;

begin
  CheckIndex(5000,4);
end;


procedure TTestChmIndex.TestLongKeywords;

  // Returns whether the writer takes these keywords.
  function Taken(aCount, aLength: Integer): Boolean;

  var
    lFile: TMemoryStream;
    lWriter: TChmWriter;
    lMap: TChmSiteMap;
    lItem: TChmSiteMapItem;
    I: Integer;

  begin
    Result:=True;
    lMap:=TChmSiteMap.Create(stIndex);
    lFile:=TMemoryStream.Create;
    lWriter:=TChmWriter.Create(lFile,False);
    try
      for I:=1 to aCount do
        begin
        lItem:=lMap.Items.NewItem;
        lItem.AddName(StringOfChar(Chr(Ord('a')+I),aLength));
        lItem.AddLocal('page.htm');
        end;
      try
        lWriter.AppendBinaryIndexFromSiteMap(lMap,False);
      except
        on E: Exception do
          Result:=False;
      end;
    finally
      lWriter.Free;
      lFile.Free;
      lMap.Free;
    end;
  end;

begin
  AssertTrue('Three keywords with 400 characters',Taken(3,400));
  AssertFalse('Two keywords with 600 characters',Taken(2,600));
  AssertTrue('One keyword with 1000 characters',Taken(1,1000));
  AssertFalse('One keyword with 1010 characters',Taken(1,1010));
end;


initialization
  RegisterTest(TTestChmIndex);
end.