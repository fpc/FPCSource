{ StringReplace and StringsReplace with every TStringReplaceAlgorithm, for 1 and 2 byte Char }
program tstrreplalg;

{$mode objfpc}{$h+}

uses
  {$ifdef unix}cwstring,{$endif} SysUtils, StrUtils;

const
  cAlgorithmNames: array[TStringReplaceAlgorithm] of string = ('sraDefault','sraManySmall','sraBoyerMoore','sraAhoCorasick');

var
  gFailed: Boolean = False;


// Reports aMessage as a failure when aCondition is false
procedure Check(aCondition: Boolean; const aMessage: string);

begin
  if not aCondition then
    begin
    Writeln('failed: ',aMessage);
    gFailed:=True;
    end;
end;


// Checks StringReplace of aOld by aNew in aSource with algorithm aAlgorithm
procedure CheckReplace(aAlgorithm: TStringReplaceAlgorithm; const aSource, aOld, aNew: string; aFlags: TReplaceFlags;
  const aExpected: string; aExpectedCount: Integer; const aMessage: string);

var
  lResult: string;
  lCount: Integer;

begin
  lResult:=StringReplace(aSource,aOld,aNew,aFlags,lCount,aAlgorithm);
  Check(lResult=aExpected,cAlgorithmNames[aAlgorithm]+' result: '+aMessage);
  Check(lCount=aExpectedCount,cAlgorithmNames[aAlgorithm]+' count: '+aMessage);
end;


// Checks that aMatches equals aExpected
procedure CheckMatches(const aMatches: SizeIntArray; const aExpected: array of SizeInt; const aMessage: string);

var
  lIdx: Integer;
  lOK: Boolean;

begin
  lOK:=Length(aMatches)=Length(aExpected);
  if lOK then
    for lIdx:=0 to High(aExpected) do
      lOK:=lOK and (aMatches[lIdx]=aExpected[lIdx]);
  Check(lOK,aMessage);
end;


// Checks StringsReplace of aOld by aNew in aSource with every algorithm
procedure CheckStrings(const aSource: AnsiString; const aOld, aNew: array of AnsiString; aFlags: TReplaceFlags;
  const aExpected, aMessage: string);

var
  lAlgorithm: TStringReplaceAlgorithm;

begin
  for lAlgorithm in TStringReplaceAlgorithm do
    Check(StringsReplace(aSource,aOld,aNew,aFlags,lAlgorithm)=aExpected,cAlgorithmNames[lAlgorithm]+' strings: '+aMessage);
end;


// Compares sraAhoCorasick with sraDefault for many patterns of the letters a, b and c in generated texts
procedure CheckGenerated;

var
  lOld, lNew: array of AnsiString;
  lSource: AnsiString;
  lFlags: TReplaceFlags;
  lRun, lIdx: Integer;

  function RandomText(aLen: Integer): AnsiString;

  var
    lPos: Integer;

  begin
    Result:='';
    SetLength(Result,aLen);
    for lPos:=1 to aLen do
      Result[lPos]:=AnsiChar(Ord('a')+Random(3)-32*Random(2));
  end;

begin
  RandSeed:=1;
  for lRun:=1 to 500 do
    begin
    SetLength(lOld,1+Random(80));
    SetLength(lNew,Length(lOld));
    for lIdx:=0 to High(lOld) do
      begin
      lOld[lIdx]:=RandomText(Random(8));
      lNew[lIdx]:='<'+AnsiString(IntToStr(lIdx))+'>';
      end;
    lSource:=RandomText(Random(300));
    lFlags:=[];
    if Odd(lRun) then
      Include(lFlags,rfIgnoreCase);
    if lRun mod 5<>0 then
      Include(lFlags,rfReplaceAll);
    Check(StringsReplace(lSource,lOld,lNew,lFlags,sraAhoCorasick)=StringsReplace(lSource,lOld,lNew,lFlags),
      'generated text '+IntToStr(lRun));
    end;
end;


var
  lAlgorithm: TStringReplaceAlgorithm;
  lRaised: Boolean;
  lMatches: SizeIntArray;
{$if sizeof(Char)=2}
  lS, lWide, lWideA: string;
{$endif}

begin
  for lAlgorithm in TStringReplaceAlgorithm do
    begin
    CheckReplace(lAlgorithm,'abcabcabc','b','XY',[rfReplaceAll],'aXYcaXYcaXYc',3,'longer replacement');
    CheckReplace(lAlgorithm,'abcabcabc','bc','',[rfReplaceAll],'aaa',3,'removal');
    CheckReplace(lAlgorithm,'abcabcabc','bc','Z',[],'aZabcabc',1,'first occurrence');
    CheckReplace(lAlgorithm,'abcABCabc','BC','-',[rfReplaceAll,rfIgnoreCase],'a-A-a-',3,'ignore case');
    CheckReplace(lAlgorithm,'hello hehehe','hehe','X',[rfReplaceAll],'hello Xhe',1,'overlapping pattern');
    CheckReplace(lAlgorithm,'aaaaa','aa','X',[rfReplaceAll],'XXa',2,'repeated pattern character');
    CheckReplace(lAlgorithm,'abc','x','y',[rfReplaceAll],'abc',0,'no match');
    CheckReplace(lAlgorithm,'xyz','xyz','',[rfReplaceAll],'',1,'whole string');
    end;

  CheckStrings('hohoho',['ho','hoh','hohoh'],['1','2','3'],[rfReplaceAll],'111','first pattern wins over a longer one');
  CheckStrings('hohoho',['hohoh','hoh','ho'],['3','2','1'],[rfReplaceAll],'3o','longest pattern first');
  CheckStrings('abcd',['bcd','abc'],['1','2'],[rfReplaceAll],'2d','first position wins over the pattern order');
  CheckStrings('abcabd',['abd','bc','c'],['1','2','3'],[rfReplaceAll],'a21','pattern inside a partial match');
  CheckStrings('xaXa',['','A'],['1','2'],[rfReplaceAll,rfIgnoreCase],'x2X2','empty pattern');
  CheckStrings('abab',['b','a'],['','long'],[],'longbab','first occurrence only');
  CheckStrings('ab',['ab','ab'],['',''],[rfReplaceAll],'','empty result');
  CheckStrings('',['a'],['b'],[rfReplaceAll],'','empty source');
  CheckStrings('abc',[],[],[rfReplaceAll],'abc','no patterns');
  CheckGenerated;
  lRaised:=False;
  try
    StringsReplace('a',['a'],['b','c'],[],sraAhoCorasick);
  except
    on E: Exception do
      lRaised:=True;
  end;
  Check(lRaised,'different number of old and new patterns');

  Check(FindMatchesBoyerMooreCaseSensitive('abcabcabc','bc',lMatches,True),'FindMatchesBoyerMooreCaseSensitive finds matches');
  CheckMatches(lMatches,[2,5,8],'FindMatchesBoyerMooreCaseSensitive positions');
  Check(FindMatchesBoyerMooreCaseInSensitive('aBCabcAbC','bc',lMatches,True),'FindMatchesBoyerMooreCaseInSensitive finds matches');
  CheckMatches(lMatches,[2,5,8],'FindMatchesBoyerMooreCaseInSensitive positions');

{$if sizeof(Char)=2}
  lS:=WideChar($0161);
  lWide:='a'+lS+'b'+lS+'a';
  lWideA:=lS+'a';
  for lAlgorithm in TStringReplaceAlgorithm do
    begin
    CheckReplace(lAlgorithm,lWide,lS,'-',[rfReplaceAll],'a-b-a',2,'non-ASCII character');
    CheckReplace(lAlgorithm,lWide,lWideA,'Q',[rfReplaceAll],'a'+lS+'bQ',1,'characters with the same low byte');
    CheckReplace(lAlgorithm,lWide,'A','Q',[rfReplaceAll,rfIgnoreCase],'Q'+lS+'b'+lS+'Q',2,'ignore case with non-ASCII characters');
    end;
  Check(FindMatchesBoyerMooreCaseSensitive(lWide,lWideA,lMatches,True),'FindMatchesBoyerMooreCaseSensitive finds a non-ASCII pattern');
  CheckMatches(lMatches,[4],'FindMatchesBoyerMooreCaseSensitive non-ASCII position');
{$endif}

  if gFailed then
    Halt(1);
  Writeln('ok');
end.
