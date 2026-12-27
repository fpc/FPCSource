unit utcstrutils;

{$mode ObjFPC}{$H+}
{$COPERATORS ON}

interface

uses
  sysutils, strutils, fpcunit, testregistry;

Type

  { TTestStrUtils }

  TTestStrUtils = class(TTestCase)
  Published
    Procedure TestNaturalCompareText;

  end;

  { TTestStrUtilsPad }

  TTestStrUtilsPad = class(TTestCase)
  Private
    procedure CheckText(const aFunction: string; aLen: Integer; const aExpected, aActual: string);
  Published
    procedure TestAddChar;
    procedure TestAddCharR;
    procedure TestPadLeft;
    procedure TestPadRight;
    procedure TestPadCenter;
    procedure TestDelSpace1;
  end;

  { TTestStrUtilsSearch }

  TTestStrUtilsSearch = class(TTestCase)
  Private
    procedure CheckPosEx(const aSub, aText: AnsiString; aStart, aExpected: Integer);
    procedure CheckIsWild(const aText, aWild: string; aIgnoreCase, aExpected: Boolean);
    procedure CheckIsWildCase(const aText, aWild: string; aExpectedIgnoreCase: Boolean);
    procedure CheckMatches(aFound: Boolean; const aMatches: SizeIntArray; const aExpected: array of SizeInt; const aMessage: string);
    procedure CheckReplace(aAlgorithm: TStringReplaceAlgorithm; const aSource, aOld, aNew: string; aFlags: TReplaceFlags;
      const aExpected: string; aExpectedCount: Integer; const aMessage: string);
    procedure CheckStrings(const aSource: AnsiString; const aOld, aNew: array of AnsiString; aFlags: TReplaceFlags;
      const aExpected, aMessage: string);
  Protected
    procedure SetUp; override;
  Published
    procedure TestPosEx;
    procedure TestIsWild;
    procedure TestBoyerMooreCaseSensitive;
    procedure TestBoyerMooreCaseInsensitive;
    procedure TestStringReplaceAlgorithms;
{$if sizeof(Char)=2}
    procedure TestStringReplaceNonAscii;
{$endif}
    procedure TestStringsReplaceAlgorithms;
    procedure TestStringsReplaceGenerated;
    procedure TestStringsReplaceCountMismatch;
  end;

  { TTestStrUtilsNumbers }

  TTestStrUtilsNumbers = class(TTestCase)
  Private
    procedure CheckDec2Numb(aValue: Integer; aLen, aBase: Byte);
    procedure CheckHex2Dec(aValue, aDigits: Integer);
    procedure CheckIntToBin(aValue: LongInt);
    procedure CheckNumb2USA(aValue: Integer);
    procedure CheckRoman(aValue: Integer);
  Protected
    procedure SetUp; override;
  Published
    procedure TestDec2Numb;
    procedure TestHex2Dec;
    procedure TestIntToBin;
    procedure TestNumb2USA;
    procedure TestIntToRoman;
    procedure TestRomanToInt;
  end;

  { TTestStrUtilsHex }

  TTestStrUtilsHex = class(TTestCase)
  Private
    procedure CheckConversion(const aBin: TBytes);
  Protected
    procedure SetUp; override;
  Published
    procedure TestBinToHexPointer;
    procedure TestBinToHexBytes;
    procedure TestBinToHexUntyped;
    procedure TestBinToHexAndBack;
  end;

implementation

const
  cDigits: array[0..35] of AnsiChar = '0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ';

{ TTestStrUtils }

type
  CaseRec = record
    a, b: string;
    expect: int8;
  end;

const
  Cases: array[0 .. 4] of CaseRec = (
      (a: '100000000000000000000'; b: '100000000000000000001'; expect: -1),
      (a: ' 10 hi';                b: '010 hi';                expect:  0),
      (a: 'score: 10';             b: 'score:010';             expect:  0),
      (a: '9';                     b: ' ';                     expect: -1),
      (a: 'A';                     b: '';                      expect: +1)
  );

procedure TTestStrUtils.TestNaturalCompareText;

var
  somethingFailed: boolean = false;

  function RandomString: string;

  const
    TextChars = 'abAB ';
    NumberChars = '012';
  var
    iComp, iSym: SizeInt;
  begin
    result := '';
    for iComp := 0 to random(5) do
      case random(2) of
        0:
          for iSym := 0 to random(3) do
            result += TextChars[1 + random(length(TextChars))];
        else
          for iSym := 0 to random(3) do
            result += NumberChars[1 + random(length(NumberChars))];
      end;
  end;
const
  NFuzzStrings = 200;

var
  cs: CaseRec;
  got, ab: integer;
  desc : string;
  fuzz: array of string;
  i, iA, iB, iC: SizeInt;
  comparisons: array[0 .. NFuzzStrings - 1, 0 .. NFuzzStrings - 1] of int8;

begin
  for cs in Cases do
  begin
    got := NaturalCompareText(cs.a, cs.b);
    Desc:=Format('a = ''%s'', b = ''%s'' ',[cs.a, cs.b]);
    AssertEquals(Desc,cs.expect,got);
  end;
  SetLength(fuzz, NFuzzStrings);
  fuzz[0] := '';
  fuzz[1] := ' ';
  for i := 2 to High(fuzz) do
    fuzz[i] := RandomString;

  for iA := 0 to High(fuzz) do
    for iB := iA to High(fuzz) do
    begin
      comparisons[iA, iB] := NaturalCompareText(fuzz[iA], fuzz[iB]);
      comparisons[iB, iA] := NaturalCompareText(fuzz[iB], fuzz[iA]);
      if -comparisons[iB, iA] <> comparisons[iA, iB] then
      begin
        Desc:=Format('Antisymmetry: a= ''%s'', b= ''%s'' ',[fuzz[iA],fuzz[iB]]);
        AssertEquals('Expect '+Desc, -comparisons[iB, iA], comparisons[iA, iB]);
      end;
    end;

  for iA := 0 to High(fuzz) do
    for iB := iA to High(fuzz) do
    begin
      ab := comparisons[iA, iB];
      for iC := 0 to High(fuzz) do
        if (comparisons[iB, iC] = ab) and (comparisons[iA, iC] <> ab) then
        begin
          Desc:=Format('Transitivity: a= ''%s'', b= ''%s'' , c= ''%s'' ',[fuzz[iA], fuzz[iB], fuzz[iC]]);
          Fail(Desc);
        end;
    end;
end;

{ TTestStrUtilsPad }

procedure TTestStrUtilsPad.CheckText(const aFunction: string; aLen: Integer; const aExpected, aActual: string);

begin
  if aExpected<>aActual then
    AssertEquals(aFunction+' to length '+IntToStr(aLen),aExpected,aActual);
end;


procedure TTestStrUtilsPad.TestAddChar;

var
  lExpected: string;
  I: Integer;

begin
  lExpected:='abcd';
  for I:=1 to 1024 do
    begin
    if I>4 then
      lExpected:='A'+lExpected;
    CheckText('AddChar',I,lExpected,AddChar('A','abcd',I));
    end;
end;


procedure TTestStrUtilsPad.TestAddCharR;

var
  lExpected: string;
  I: Integer;

begin
  lExpected:='abcd';
  for I:=1 to 1024 do
    begin
    if I>4 then
      lExpected:=lExpected+'A';
    CheckText('AddCharR',I,lExpected,AddCharR('A','abcd',I));
    end;
end;


procedure TTestStrUtilsPad.TestPadLeft;

var
  lExpected: string;
  I: Integer;

begin
  lExpected:='abcd';
  for I:=1 to 1024 do
    begin
    if I>4 then
      lExpected:=' '+lExpected;
    CheckText('PadLeft',I,lExpected,PadLeft('abcd',I));
    end;
end;


procedure TTestStrUtilsPad.TestPadRight;

var
  lExpected: string;
  I: Integer;

begin
  lExpected:='abcd';
  for I:=1 to 1024 do
    begin
    if I>4 then
      lExpected:=lExpected+' ';
    CheckText('PadRight',I,lExpected,PadRight('abcd',I));
    end;
end;


procedure TTestStrUtilsPad.TestPadCenter;

var
  lExpected: string;
  I: Integer;

begin
  lExpected:='abcd';
  for I:=1 to 1024 do
    begin
    if I>4 then
      if Odd(I) then
        lExpected:=lExpected+' '
      else
        lExpected:=' '+lExpected;
    CheckText('PadCenter',I,lExpected,PadCenter('abcd',I));
    end;
end;


procedure TTestStrUtilsPad.TestDelSpace1;

begin
  AssertEquals('no spaces','asdf',DelSpace1('asdf'));
  AssertEquals('one leading space',' asdf',DelSpace1(' asdf'));
  AssertEquals('one trailing space','asdf ',DelSpace1('asdf '));
  AssertEquals('two leading spaces',' asdf',DelSpace1('  asdf'));
  AssertEquals('two trailing spaces','asdf ',DelSpace1('asdf  '));
  AssertEquals('one space inside','as df',DelSpace1('as df'));
  AssertEquals('two spaces inside','as df',DelSpace1('as  df'));
  AssertEquals('leading space and several groups',' a s d f',DelSpace1(' a  s   d f'));
  AssertEquals('long groups',' a b c ',DelSpace1('  a        b     c   '));
end;


{ TTestStrUtilsSearch }

procedure TTestStrUtilsSearch.SetUp;

begin
  inherited SetUp;
  RandSeed:=1;
end;


procedure TTestStrUtilsSearch.CheckPosEx(const aSub, aText: AnsiString; aStart, aExpected: Integer);

var
  lPos: Integer;

begin
  lPos:=PosEx(aSub,aText,aStart);
  AssertEquals('PosEx of '+aSub+' from '+IntToStr(aStart),aExpected,lPos);
  if lPos>0 then
    AssertEquals('Text at the position of '+aSub,string(aSub),string(Copy(aText,lPos,Length(aSub))));
end;


procedure TTestStrUtilsSearch.TestPosEx;

const
  cText = 'Start'+#0#1+'BaseLevel'+#0#2+'Sublevel1'+#0#2+'Sublevel2'+#0#1+'LastOne';
  cTwice = '1234one8901one';
  cOnce = '1234one8901on';
  cPartial = '1234on234on3';

begin
  CheckPosEx('LastOne',cText,1,41);
  CheckPosEx('One',cText,1,45);
  CheckPosEx('Start',cText,1,1);
  CheckPosEx('one',cTwice,1,5);
  CheckPosEx('one',cTwice,6,12);
  CheckPosEx('one',cOnce,6,0);
  CheckPosEx('one',cOnce,0,0);
  CheckPosEx('one',cTwice,14,0);
  CheckPosEx('One',cTwice,1,0);
  CheckPosEx('one',cPartial,1,0);
end;


procedure TTestStrUtilsSearch.CheckIsWild(const aText, aWild: string; aIgnoreCase, aExpected: Boolean);

begin
  AssertEquals('IsWild('+aText+','+aWild+','+BoolToStr(aIgnoreCase,True)+')',aExpected,IsWild(aText,aWild,aIgnoreCase));
end;


// Check a pattern that does not match when the case is respected
procedure TTestStrUtilsSearch.CheckIsWildCase(const aText, aWild: string; aExpectedIgnoreCase: Boolean);

begin
  CheckIsWild(aText,aWild,True,aExpectedIgnoreCase);
  CheckIsWild(aText,aWild,False,False);
end;


procedure TTestStrUtilsSearch.TestIsWild;

begin
  CheckIsWild('abcd','abcd',True,True);
  CheckIsWildCase('abcd','AbCd',True);
  CheckIsWildCase('abcd','*bCd',True);
  CheckIsWildCase('abcd','?bCd',True);
  CheckIsWildCase('abcd','AbC*',True);
  CheckIsWildCase('abcd','AbC?',True);
  CheckIsWildCase('abcd','Ab*d',True);
  CheckIsWildCase('abcd','Ab?d',True);
  CheckIsWild('abcd','abcde',True,False);
  CheckIsWildCase('abcd','AbCde',False);
  CheckIsWildCase('abcd','*bCde',False);
  CheckIsWildCase('abcd','?bCde',False);
  CheckIsWildCase('abcd','AbC*e',False);
  CheckIsWildCase('abcd','AbC?e',False);
  CheckIsWildCase('abcd','Ab*de',False);
  CheckIsWildCase('abcd','Ab?de',False);
  CheckIsWild('abcde','abcd',True,False);
  CheckIsWildCase('abcde','AbCd',False);
  CheckIsWildCase('abcde','*bCd',False);
  CheckIsWildCase('abcde','?bCd',False);
  CheckIsWildCase('abcde','AbC*',True);
  CheckIsWildCase('abcde','AbC?',False);
  CheckIsWildCase('abcde','Ab*d',False);
  CheckIsWildCase('abcde','Ab?d',False);
  CheckIsWild('bcd','abcd',True,False);
  CheckIsWildCase('bcd','AbCd',False);
  CheckIsWildCase('bcd','*bCd',True);
  CheckIsWildCase('bcd','?bCd',False);
  CheckIsWildCase('bcd','AbC*',False);
  CheckIsWildCase('bcd','AbC?',False);
  CheckIsWildCase('bcd','Ab*d',False);
  CheckIsWildCase('bcd','Ab?d',False);
  CheckIsWild('abcd','bcd',True,False);
  CheckIsWildCase('abcd','bCd',False);
  CheckIsWildCase('abcd','*Cd',True);
  CheckIsWildCase('abcd','?Cd',False);
  CheckIsWildCase('abcd','bC*',False);
  CheckIsWildCase('abcd','bC?',False);
  CheckIsWildCase('abcd','b*d',False);
  CheckIsWildCase('abcd','b?d',False);
  CheckIsWild('abcd','*',True,True);
  CheckIsWild('abcd','*',False,True);
  CheckIsWildCase('abcd','???',False);
  CheckIsWild('abcd','????',True,True);
  CheckIsWild('abcd','????',False,True);
  CheckIsWildCase('abcd','?????',False);
  CheckIsWild('CILA','*a*b*c*d*e*',True,False);
  CheckIsWild('Nokia','*a*b*c*d*e*',True,False);
  CheckIsWild('QTVideoCodec.vca','*a*b*c*d*e*',True,False);
  CheckIsWild('Kenia','*a*b*c*d*e*',True,False);
  CheckIsWild('hfghshshwywyw ww','*a*b*c*d*e*',True,False);
  CheckIsWild('en-GB.pak','??*??.pak',True,True);
  CheckIsWild('en-GB.pak','??*??.pak',False,True);
  CheckIsWildCase('am.pak','??*??.pak',False);
  CheckIsWild('this that','*that',True,True);
end;


procedure TTestStrUtilsSearch.CheckMatches(aFound: Boolean; const aMatches: SizeIntArray; const aExpected: array of SizeInt; const aMessage: string);

var
  I: Integer;

begin
  AssertTrue(aMessage+': found',aFound);
  AssertEquals(aMessage+': number of matches',Length(aExpected),Length(aMatches));
  for I:=0 to High(aExpected) do
    AssertEquals(aMessage+': match '+IntToStr(I),Int64(aExpected[I]),Int64(aMatches[I]));
end;


procedure TTestStrUtilsSearch.TestBoyerMooreCaseSensitive;

const
  cText = 'abcabcabcabcabcabcab';

var
  lFound: Boolean;
  lMatches: SizeIntArray;
{$if sizeof(Char)=2}
  lWide: string;
{$endif}

begin
  lFound:=FindMatchesBoyerMooreCaseSensitive(cText,'abcab',lMatches,False);
  CheckMatches(lFound,lMatches,[1],'first match');
  lFound:=FindMatchesBoyerMooreCaseSensitive(cText,'abcab',lMatches,True);
  CheckMatches(lFound,lMatches,[1,4,7,10,13,16],'overlapping matches');
  lFound:=FindMatchesBoyerMooreCaseSensitive('abcabcabc','bc',lMatches,True);
  CheckMatches(lFound,lMatches,[2,5,8],'separate matches');
{$if sizeof(Char)=2}
  lWide:=WideChar($0161);
  lFound:=FindMatchesBoyerMooreCaseSensitive('a'+lWide+'b'+lWide+'a',lWide+'a',lMatches,True);
  CheckMatches(lFound,lMatches,[4],'non-ASCII pattern');
{$endif}
end;


procedure TTestStrUtilsSearch.TestBoyerMooreCaseInsensitive;

  procedure CheckFind(const aText, aPattern: string; aAll: Boolean; const aExpected: array of SizeInt; const aMessage: string);

  var
    lFound: Boolean;
    lMatches: SizeIntArray;

  begin
    lFound:=FindMatchesBoyerMooreCaseInSensitive(aText,aPattern,lMatches,aAll);
    CheckMatches(lFound,lMatches,aExpected,aMessage);
  end;

{$if sizeof(Char)=1}
const
  cSpaces = #$E3#$80#$80#$E3#$80#$80;
{$endif}

begin
  CheckFind('abcabcabcabcabcabcab','abcab',False,[1],'first match, same case');
  CheckFind('abcabcabcabcabcabcab','abcab',True,[1,4,7,10,13,16],'overlapping matches, same case');
  CheckFind('abcabcabcAbcabcAbcab','abcaB',False,[1],'first match, mixed case');
  CheckFind('abcabCabcAbcabcABcab','abcaB',True,[1,4,7,10,13,16],'overlapping matches, mixed case');
  CheckFind('aBCabcAbC','bc',True,[2,5,8],'separate matches');
  CheckFind('hello hehehe','hehe',True,[7,9],'pattern that overlaps itself');
  // issue #32770
  CheckFind('abbabbcdeabbabb','abbabb',True,[1,10],'lowercase text and pattern');
  CheckFind('ABBABBcdeABBABB','abbabb',True,[1,10],'uppercase text');
  CheckFind('abbabbcdeabbabb','abbABB',True,[1,10],'mixed case pattern');
{$if sizeof(Char)=1}
  CheckFind(cSpaces+#$E7#$A9#$BA+cSpaces,cSpaces,True,[1,10],'UTF-8 pattern');
{$endif}
end;


procedure TTestStrUtilsSearch.CheckReplace(aAlgorithm: TStringReplaceAlgorithm; const aSource, aOld, aNew: string; aFlags: TReplaceFlags;
  const aExpected: string; aExpectedCount: Integer; const aMessage: string);

var
  lName, lResult: string;
  lCount: Integer;

begin
  WriteStr(lName,aAlgorithm);
  lResult:=StringReplace(aSource,aOld,aNew,aFlags,lCount,aAlgorithm);
  AssertEquals(lName+' result: '+aMessage,aExpected,lResult);
  AssertEquals(lName+' count: '+aMessage,aExpectedCount,lCount);
end;


procedure TTestStrUtilsSearch.TestStringReplaceAlgorithms;

const
  cSpaces = #$E3#$80#$80#$E3#$80#$80;

var
  lAlgorithm: TStringReplaceAlgorithm;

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
    CheckReplace(lAlgorithm,'abbabbcdeABBABB','abbabb','',[rfReplaceAll,rfIgnoreCase],'cde',2,'removal at both ends');
    end;
  CheckReplace(sraBoyerMoore,cSpaces+#$E7#$A9#$BA+cSpaces,cSpaces,'',[rfReplaceAll,rfIgnoreCase],#$E7#$A9#$BA,2,'UTF-8 pattern');
end;


{$if sizeof(Char)=2}
procedure TTestStrUtilsSearch.TestStringReplaceNonAscii;

var
  lAlgorithm: TStringReplaceAlgorithm;
  lChar, lWide: string;

begin
  lChar:=WideChar($0161);
  lWide:='a'+lChar+'b'+lChar+'a';
  for lAlgorithm in TStringReplaceAlgorithm do
    begin
    CheckReplace(lAlgorithm,lWide,lChar,'-',[rfReplaceAll],'a-b-a',2,'non-ASCII character');
    CheckReplace(lAlgorithm,lWide,lChar+'a','Q',[rfReplaceAll],'a'+lChar+'bQ',1,'characters with the same low byte');
    CheckReplace(lAlgorithm,lWide,'A','Q',[rfReplaceAll,rfIgnoreCase],'Q'+lChar+'b'+lChar+'Q',2,'ignore case with non-ASCII characters');
    end;
end;
{$endif}


procedure TTestStrUtilsSearch.CheckStrings(const aSource: AnsiString; const aOld, aNew: array of AnsiString; aFlags: TReplaceFlags;
  const aExpected, aMessage: string);

var
  lAlgorithm: TStringReplaceAlgorithm;
  lName: string;

begin
  for lAlgorithm in TStringReplaceAlgorithm do
    begin
    WriteStr(lName,lAlgorithm);
    AssertEquals(lName+': '+aMessage,aExpected,StringsReplace(aSource,aOld,aNew,aFlags,lAlgorithm));
    end;
end;


procedure TTestStrUtilsSearch.TestStringsReplaceAlgorithms;

begin
  CheckStrings('hohoho',['ho','hoh','hohoh'],['1','2','3'],[rfReplaceAll],'111','first pattern wins over a longer one');
  CheckStrings('hohoho',['hohoh','hoh','ho'],['3','2','1'],[rfReplaceAll],'3o','longest pattern first');
  CheckStrings('abcd',['bcd','abc'],['1','2'],[rfReplaceAll],'2d','first position wins over the pattern order');
  CheckStrings('abcabd',['abd','bc','c'],['1','2','3'],[rfReplaceAll],'a21','pattern inside a partial match');
  CheckStrings('xaXa',['','A'],['1','2'],[rfReplaceAll,rfIgnoreCase],'x2X2','empty pattern');
  CheckStrings('abab',['b','a'],['','long'],[],'longbab','first occurrence only');
  CheckStrings('ab',['ab','ab'],['',''],[rfReplaceAll],'','empty result');
  CheckStrings('',['a'],['b'],[rfReplaceAll],'','empty source');
  CheckStrings('abc',[],[],[rfReplaceAll],'abc','no patterns');
end;


// Compare sraAhoCorasick with sraDefault for many patterns of the letters a, b and c
procedure TTestStrUtilsSearch.TestStringsReplaceGenerated;

  function RandomText(aLen: Integer): AnsiString;

  var
    I: Integer;

  begin
    Result:='';
    SetLength(Result,aLen);
    for I:=1 to aLen do
      Result[I]:=AnsiChar(Ord('a')+Random(3)-32*Random(2));
  end;

var
  lOld, lNew: array of AnsiString;
  lSource: AnsiString;
  lExpected, lActual: string;
  lFlags: TReplaceFlags;
  lRun, I: Integer;

begin
  for lRun:=1 to 500 do
    begin
    SetLength(lOld,1+Random(80));
    SetLength(lNew,Length(lOld));
    for I:=0 to High(lOld) do
      begin
      lOld[I]:=RandomText(Random(8));
      lNew[I]:='<'+AnsiString(IntToStr(I))+'>';
      end;
    lSource:=RandomText(Random(300));
    lFlags:=[];
    if Odd(lRun) then
      Include(lFlags,rfIgnoreCase);
    if lRun mod 5<>0 then
      Include(lFlags,rfReplaceAll);
    lExpected:=StringsReplace(lSource,lOld,lNew,lFlags);
    lActual:=StringsReplace(lSource,lOld,lNew,lFlags,sraAhoCorasick);
    AssertEquals('generated text '+IntToStr(lRun),lExpected,lActual);
    end;
end;


procedure TTestStrUtilsSearch.TestStringsReplaceCountMismatch;

var
  lAlgorithm: TStringReplaceAlgorithm;
  lName: string;
  lRaised: Boolean;

begin
  for lAlgorithm in TStringReplaceAlgorithm do
    begin
    WriteStr(lName,lAlgorithm);
    lRaised:=False;
    try
      StringsReplace('a',['a'],['b','c'],[],lAlgorithm);
    except
      on E: Exception do
        lRaised:=True;
    end;
    AssertTrue(lName+': different number of old and new patterns',lRaised);
    end;
end;


{ TTestStrUtilsNumbers }

procedure TTestStrUtilsNumbers.SetUp;

begin
  inherited SetUp;
  RandSeed:=1;
end;


procedure TTestStrUtilsNumbers.CheckDec2Numb(aValue: Integer; aLen, aBase: Byte);

var
  lExpected, lActual: string;
  I, lRest: Integer;

begin
  lExpected:=StringOfChar('0',aLen);
  lRest:=aValue;
  I:=aLen;
  while lRest>0 do
    begin
    lExpected[I]:=cDigits[lRest mod aBase];
    lRest:=lRest div aBase;
    Dec(I);
    end;
  lActual:=Dec2Numb(aValue,aLen,aBase);
  if lExpected<>lActual then
    AssertEquals(Format('Dec2Numb(%d,%d,%d)',[aValue,aLen,aBase]),lExpected,lActual);
end;


procedure TTestStrUtilsNumbers.TestDec2Numb;

var
  I, lBase, lValue: Integer;

begin
  for I:=0 to 1000 do
    for lBase:=2 to 36 do
      CheckDec2Numb(I,10,lBase);
  for I:=0 to 1000 do
    begin
    lValue:=Random(512*1024);
    for lBase:=2 to 36 do
      CheckDec2Numb(lValue,20,lBase);
    end;
end;


procedure TTestStrUtilsNumbers.CheckHex2Dec(aValue, aDigits: Integer);

var
  lHex: string;
  I, lRest: Integer;

begin
  lHex:=StringOfChar('0',aDigits);
  lRest:=aValue;
  for I:=aDigits downto 1 do
    begin
    lHex[I]:=cDigits[lRest and 15];
    lRest:=lRest shr 4;
    end;
  if Hex2Dec(lHex)<>aValue then
    AssertEquals('Hex2Dec('+lHex+')',aValue,Hex2Dec(lHex));
  if Hex2Dec('$'+lHex)<>aValue then
    AssertEquals('Hex2Dec($'+lHex+')',aValue,Hex2Dec('$'+lHex));
end;


procedure TTestStrUtilsNumbers.TestHex2Dec;

var
  I, lDigits: Integer;

begin
  for I:=0 to 15 do
    CheckHex2Dec(I,1);
  for I:=1 to 1000 do
    begin
    lDigits:=2+Random(7);
    if lDigits=8 then
      CheckHex2Dec(Random(MaxInt),lDigits)
    else
      CheckHex2Dec(Random(1 shl (4*lDigits)),lDigits);
    end;
  CheckHex2Dec(MaxInt,8);
end;


procedure TTestStrUtilsNumbers.CheckIntToBin(aValue: LongInt);

var
  lExpected, lActual: string;
  I: Integer;
  lRest: LongWord;

begin
  lExpected:=StringOfChar('0',32);
  lRest:=LongWord(aValue);
  for I:=32 downto 1 do
    begin
    lExpected[I]:=cDigits[lRest and 1];
    lRest:=lRest shr 1;
    end;
  lActual:=IntToBin(aValue,32);
  if lExpected<>lActual then
    AssertEquals('IntToBin('+IntToStr(aValue)+')',lExpected,lActual);
end;


procedure TTestStrUtilsNumbers.TestIntToBin;

var
  I: Integer;

begin
  for I:=-$8000 to $7FFF do
    CheckIntToBin(I);
  for I:=1 to 1000 do
    begin
    CheckIntToBin($7FFF+Random(MaxInt-$7FFF));
    CheckIntToBin(-$8000-Random(MaxInt-$8000));
    end;
  CheckIntToBin(MaxInt);
  CheckIntToBin(Low(LongInt));
end;


procedure TTestStrUtilsNumbers.CheckNumb2USA(aValue: Integer);

var
  lText, lExpected, lActual: string;
  I: Integer;

begin
  lText:=IntToStr(aValue);
  lExpected:=lText;
  I:=Length(lText)-2;
  while I>1 do
    begin
    Insert(',',lExpected,I);
    Dec(I,3);
    end;
  lActual:=Numb2USA(lText);
  if lExpected<>lActual then
    AssertEquals('Numb2USA('+lText+')',lExpected,lActual);
end;


procedure TTestStrUtilsNumbers.TestNumb2USA;

var
  I, lPower: Integer;

begin
  for I:=0 to 20 do
    CheckNumb2USA(Trunc(Exp(I)));
  lPower:=1;
  for I:=1 to 9 do
    begin
    CheckNumb2USA(lPower);
    lPower:=lPower*10;
    CheckNumb2USA(lPower-1);
    CheckNumb2USA(Random(lPower));
    end;
  for I:=1 to 1000 do
    CheckNumb2USA(Random(MaxInt));
end;


procedure TTestStrUtilsNumbers.CheckRoman(aValue: Integer);

const
  cUnits: array[0..9] of string = ('','I','II','III','IV','V','VI','VII','VIII','IX');
  cTens: array[0..9] of string = ('','X','XX','XXX','XL','L','LX','LXX','LXXX','XC');
  cHundreds: array[0..9] of string = ('','C','CC','CCC','CD','D','DC','DCC','DCCC','CM');

var
  lExpected, lActual: string;

begin
  lExpected:=StringOfChar('M',aValue div 1000)+cHundreds[aValue div 100 mod 10]+cTens[aValue div 10 mod 10]+cUnits[aValue mod 10];
  lActual:=IntToRoman(aValue);
  if lExpected<>lActual then
    AssertEquals('IntToRoman('+IntToStr(aValue)+')',lExpected,lActual);
end;


procedure TTestStrUtilsNumbers.TestIntToRoman;

var
  I: Integer;

begin
  for I:=1 to 2000 do
    CheckRoman(I);
  for I:=1 to 1000 do
    CheckRoman(Random(100000));
end;


procedure TTestStrUtilsNumbers.TestRomanToInt;

  procedure CheckValue(aValue: Integer);

  var
    lActual: Integer;

  begin
    lActual:=RomanToInt(IntToRoman(aValue));
    if lActual<>aValue then
      AssertEquals('RomanToInt of the numeral of '+IntToStr(aValue),aValue,lActual);
  end;

var
  I: Integer;

begin
  AssertEquals('RomanToInt of an empty string',0,RomanToInt(''));
  for I:=1 to 2000 do
    CheckValue(I);
  for I:=1 to 1000 do
    CheckValue(Random(1000000));
end;


{ TTestStrUtilsHex }

const
  cBin: array[0..10] of Byte = (0,2,3,7,8,10,11,12,13,14,15);
  cBinHex = '00020307080A0B0C0D0E0F';

procedure TTestStrUtilsHex.SetUp;

begin
  inherited SetUp;
  RandSeed:=1;
end;


procedure TTestStrUtilsHex.TestBinToHexPointer;

var
  lBin: array[0..10] of Byte;
  lHex: string;
  lHexA: AnsiString;
  lHexW: WideString;

  procedure ClearHex;

  begin
    lHex:=StringOfChar('#',Length(cBin)*2);
    lHexA:=StringOfChar(AnsiChar('#'),Length(cBin)*2);
    lHexW:=StringOfChar(WideChar('#'),Length(cBin)*2);
  end;

  procedure CheckHex(const aMessage: string);

  begin
    AssertEquals(aMessage+', Char',cBinHex,lHex);
    AssertEquals(aMessage+', AnsiChar',cBinHex,string(lHexA));
    AssertEquals(aMessage+', WideChar',cBinHex,string(lHexW));
    ClearHex;
  end;

begin
  lBin:=cBin;
  ClearHex;

  BinToHex(@lBin[0],PChar(lHex),Length(lBin));
  BinToHex(@lBin[0],PAnsiChar(lHexA),Length(lBin));
  BinToHex(@lBin[0],PWideChar(lHexW),Length(lBin));
  CheckHex('address of the first element');

  BinToHex(Pointer(@lBin[0]),PChar(lHex),Length(lBin));
  BinToHex(Pointer(@lBin[0]),PAnsiChar(lHexA),Length(lBin));
  BinToHex(Pointer(@lBin[0]),PWideChar(lHexW),Length(lBin));
  CheckHex('Pointer');

  BinToHex(@lBin,PChar(lHex),Length(lBin));
  BinToHex(@lBin,PAnsiChar(lHexA),Length(lBin));
  BinToHex(@lBin,PWideChar(lHexW),Length(lBin));
  CheckHex('address of the array');

  BinToHex(PAnsiChar(@lBin[0]),PChar(lHex),Length(lBin));
  BinToHex(PAnsiChar(@lBin[0]),PAnsiChar(lHexA),Length(lBin));
  BinToHex(PAnsiChar(@lBin),PWideChar(lHexW),Length(lBin));
  CheckHex('PAnsiChar');
end;


procedure TTestStrUtilsHex.TestBinToHexBytes;

var
  lBin, lHex: TBytes;

  procedure CheckOffsets(aBinOffset, aHexOffset, aCount: Integer; const aExpected: string);

  begin
    SetLength(lHex,Length(lBin)*2);
    FillByte(lHex[0],Length(lHex),Ord('a'));
    BinToHex(lBin,aBinOffset,lHex,aHexOffset,aCount);
    AssertEquals(Format('%d bytes from offset %d to offset %d',[aCount,aBinOffset,aHexOffset]),aExpected,string(TEncoding.ANSI.GetString(lHex)));
  end;

begin
  lBin:=TBytes.Create(1,4,5,9,10,11,12,13,14,15);
  CheckOffsets(0,0,10,'010405090A0B0C0D0E0F');
  CheckOffsets(2,0,8,'05090A0B0C0D0E0Faaaa');
  CheckOffsets(4,2,6,'aa0A0B0C0D0E0Faaaaaa');
  CheckOffsets(0,4,8,'aaaa010405090A0B0C0D');
end;


procedure TTestStrUtilsHex.TestBinToHexUntyped;

var
  lBin: array[0..10] of Byte;
  lBytes: TBytes;
  lWord: Word;
  lHexA: AnsiString;
  lHexW: WideString;

begin
  lBin:=cBin;
  SetLength(lHexA,Length(lBin)*2);
  BinToHex(lBin,PAnsiChar(lHexA),Length(lBin));
  AssertEquals('static array, AnsiChar',cBinHex,string(lHexA));
  SetLength(lHexW,Length(lBin)*2);
  BinToHex(lBin,PWideChar(lHexW),Length(lBin));
  AssertEquals('static array, WideChar',cBinHex,string(lHexW));

  lWord:=NtoBE(Word($5AC3));
  SetLength(lHexA,4);
  BinToHex(lWord,PAnsiChar(lHexA),2);
  AssertEquals('Word, AnsiChar','5AC3',string(lHexA));
  SetLength(lHexW,4);
  BinToHex(lWord,PWideChar(lHexW),2);
  AssertEquals('Word, WideChar','5AC3',string(lHexW));

  lBytes:=TBytes.Create(1,4,250);
  SetLength(lHexA,6);
  BinToHex(lBytes,PAnsiChar(lHexA),3);
  AssertEquals('TBytes, AnsiChar','0104FA',string(lHexA));
  SetLength(lHexW,6);
  BinToHex(lBytes,PWideChar(lHexW),3);
  AssertEquals('TBytes, WideChar','0104FA',string(lHexW));
  BinToHex(lBytes,PWideChar(lHexW),0);
  AssertEquals('no bytes','0104FA',string(lHexW));
end;


// Convert aBin to hexadecimal text and back
procedure TTestStrUtilsHex.CheckConversion(const aBin: TBytes);

var
  lExpected, lHex: AnsiString;
  lBin: TBytes;
  I: Integer;

begin
  SetLength(lExpected,Length(aBin)*2);
  for I:=0 to High(aBin) do
    begin
    lExpected[2*I+1]:=cDigits[aBin[I] shr 4];
    lExpected[2*I+2]:=cDigits[aBin[I] and 15];
    end;
  lHex:=StringOfChar(AnsiChar('#'),Length(lExpected)+1);
  BinToHex(PAnsiChar(@aBin[0]),PAnsiChar(lHex),Length(aBin));
  AssertEquals('BinToHex',string(lExpected+'#'),string(lHex));
  SetLength(lBin,Length(aBin)+1);
  lBin[Length(aBin)]:=$A5;
  AssertEquals('HexToBin count',Length(aBin),HexToBin(PAnsiChar(lExpected),PAnsiChar(@lBin[0]),Length(aBin)));
  if CompareByte(aBin[0],lBin[0],Length(aBin))<>0 then
    Fail('HexToBin bytes for '+string(lExpected));
  AssertEquals('byte after the output of HexToBin is unchanged',$A5,lBin[Length(aBin)]);
end;


procedure TTestStrUtilsHex.TestBinToHexAndBack;

var
  lBin: TBytes;
  I, J: Integer;

begin
  SetLength(lBin,1);
  for I:=0 to 255 do
    begin
    lBin[0]:=I;
    CheckConversion(lBin);
    end;
  for I:=1 to 1000 do
    begin
    SetLength(lBin,1+Random(1024));
    for J:=0 to High(lBin) do
      lBin[J]:=Random(256);
    CheckConversion(lBin);
    end;
end;


initialization
  RegisterTests([TTestStrUtils,TTestStrUtilsPad,TTestStrUtilsSearch,TTestStrUtilsNumbers,TTestStrUtilsHex]);
end.

