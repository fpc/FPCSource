{ Tests of StringReplace, WrapText, case conversion and compare options. }
unit utsystext;

{$mode objfpc}{$H+}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

type
  TCaseFunc = function(const aSource : AnsiString) : AnsiString;
{$IF SizeOf(SizeInt)<SizeOf(Integer)}
  TReplaceCount = Integer;
{$ELSE}
  TReplaceCount = SizeInt;
{$ENDIF}

const
  cBreakChars : TSysCharSet = [' ','-'];
  cQuotes : TSysCharSet = ['''','"'];

var
  gSeed : Cardinal = 12345;

// Checks aCondition
procedure Check(aCondition : Boolean; const aMessage : String);

begin
  AssertTrue(aMessage,aCondition);
end;


// Returns aSource with aOld replaced by aNew, built with Pos and Move
function RefReplace(const aSource, aOld, aNew: UnicodeString; aFlags: TReplaceFlags; out aCount: SizeInt): UnicodeString;

var
  lSrch, lOld: UnicodeString;
  lStart, lPos, lOutLen, lCap, lChunkLen, lNewLen, lNeed: SizeInt;

  procedure AppendChars(const aStr: UnicodeString; aIdx, aLen: SizeInt);
  begin
    if aLen<=0 then
      Exit;
    lNeed:=lOutLen+aLen;
    if lNeed>lCap then
      begin
      if lCap=0 then
        lCap:=Length(aSource)+aLen
      else
        repeat
          lCap:=lCap*2;
        until lCap>=lNeed;
      SetLength(Result,lCap);
      end;
    Move(aStr[aIdx],Result[lOutLen+1],aLen*SizeOf(UnicodeChar));
    lOutLen:=lNeed;
  end;

begin
  Result:='';
  aCount:=0;
  if aOld='' then
    Exit(aSource);
  if rfIgnoreCase in aFlags then
    begin
    lSrch:=UpperCase(aSource);
    lOld:=UpperCase(aOld);
    end
  else
    begin
    lSrch:=aSource;
    lOld:=aOld;
    end;
  lOutLen:=0;
  lCap:=0;
  lNewLen:=Length(aNew);
  lStart:=1;
  repeat
    lPos:=Pos(lOld,lSrch,lStart);
    if lPos=0 then
      Break;
    lChunkLen:=lPos-lStart;
    AppendChars(aSource,lStart,lChunkLen);
    AppendChars(aNew,1,lNewLen);
    lStart:=lPos+Length(lOld);
    Inc(aCount);
  until not (rfReplaceAll in aFlags);
  AppendChars(aSource,lStart,Length(aSource)-lStart+1);
  SetLength(Result,lOutLen);
end;


// Returns True when all characters of aSource are below #128
function IsAscii(const aSource: UnicodeString): Boolean;

var
  i: SizeInt;

begin
  Result:=True;
  for i:=1 to Length(aSource) do
    if Ord(aSource[i])>127 then
      Exit(False);
end;


// Returns a printable description of a replace call
function Describe(const aSource, aOld, aNew: UnicodeString; aFlags: TReplaceFlags): string;

begin
  if Length(aSource)>40 then
    Result:='(length '+IntToStr(Length(aSource))+')'
  else
    Result:=''''+string(aSource)+'''';
  Result:=Result+', '''+string(aOld)+''' -> '''+string(aNew)+'''';
  if rfReplaceAll in aFlags then
    Result:=Result+' [all]';
  if rfIgnoreCase in aFlags then
    Result:=Result+' [ignorecase]';
end;


// Checks the three StringReplace variants against aExpected and aExpectedCount
procedure CheckReplace(const aSource, aOld, aNew: UnicodeString; aFlags: TReplaceFlags; const aExpected: UnicodeString; aExpectedCount: SizeInt);

var
  lAS, lASaved, lAResult, lAExp, lAOld, lANew: AnsiString;
  lUS, lUSaved, lUResult: UnicodeString;
  lWS, lWSaved, lWResult, lWExp: WideString;
  lCount: TReplaceCount;
  lIntCount: Integer;

begin
  if IsAscii(aSource) and IsAscii(aOld) and IsAscii(aNew) then
    begin
    lAS:=AnsiString(aSource);
    lAOld:=AnsiString(aOld);
    lANew:=AnsiString(aNew);
    lAExp:=AnsiString(aExpected);
    lASaved:=Copy(lAS,1,Length(lAS));
    lAResult:=StringReplace(lAS,lAOld,lANew,aFlags,lCount);
    if lAResult<>lAExp then
      Fail('AnsiString result of '+Describe(aSource,aOld,aNew,aFlags)+': '''+lAResult+'''');
    if lCount<>aExpectedCount then
      Fail('AnsiString count of '+Describe(aSource,aOld,aNew,aFlags)+': '+IntToStr(lCount));
    if lAS<>lASaved then
      Fail('AnsiString source unchanged by '+Describe(aSource,aOld,aNew,aFlags));
    lAResult:=StringReplace(lAS,lAOld,lANew,aFlags,lIntCount);
    if (lAResult<>lAExp) or (lIntCount<>aExpectedCount) then
      Fail('AnsiString Integer count overload of '+Describe(aSource,aOld,aNew,aFlags));
    if StringReplace(lAS,lAOld,lANew,aFlags)<>lAExp then
      Fail('AnsiString overload without count of '+Describe(aSource,aOld,aNew,aFlags));
    end;
  lUS:=aSource;
  lUSaved:=Copy(lUS,1,Length(lUS));
  lUResult:=UnicodeStringReplace(lUS,aOld,aNew,aFlags,lCount);
  if lUResult<>aExpected then
    Fail('UnicodeString result of '+Describe(aSource,aOld,aNew,aFlags)+': '''+string(lUResult)+'''');
  if lCount<>aExpectedCount then
    Fail('UnicodeString count of '+Describe(aSource,aOld,aNew,aFlags)+': '+IntToStr(lCount));
  if lUS<>lUSaved then
    Fail('UnicodeString source unchanged by '+Describe(aSource,aOld,aNew,aFlags));
  lWS:=aSource;
  lWSaved:=Copy(lWS,1,Length(lWS));
  lWExp:=WideString(aExpected);
  lWResult:=WideStringReplace(lWS,WideString(aOld),WideString(aNew),aFlags,lCount);
  if lWResult<>lWExp then
    Fail('WideString result of '+Describe(aSource,aOld,aNew,aFlags)+': '''+string(lWResult)+'''');
  if lCount<>aExpectedCount then
    Fail('WideString count of '+Describe(aSource,aOld,aNew,aFlags)+': '+IntToStr(lCount));
  if lWS<>lWSaved then
    Fail('WideString source unchanged by '+Describe(aSource,aOld,aNew,aFlags));
end;


// Checks the three StringReplace variants against the reference implementation
procedure CheckAgainstRef(const aSource, aOld, aNew: UnicodeString; aFlags: TReplaceFlags);

var
  lExpected: UnicodeString;
  lExpectedCount: SizeInt;

begin
  lExpected:=RefReplace(aSource,aOld,aNew,aFlags,lExpectedCount);
  CheckReplace(aSource,aOld,aNew,aFlags,lExpected,lExpectedCount);
end;


{$push}{$Q-}{$R-}
// Returns a pseudo-random number in 0..aRange-1
function NextRandom(aRange: Cardinal): Cardinal;

begin
  gSeed:=gSeed*1103515245+12345;
  Result:=(gSeed shr 16) mod aRange;
end;
{$pop}


// Returns a pseudo-random string of aLength characters taken from aAlphabet
function RandomString(aLength: Integer; const aAlphabet: UnicodeString): UnicodeString;

var
  i: Integer;

begin
  SetLength(Result,aLength);
  for i:=1 to aLength do
    Result[i]:=aAlphabet[1+NextRandom(Length(aAlphabet))];
end;


procedure TestReplaceSimple;

begin
  CheckReplace('This works','works','only works',[rfReplaceAll],'This only works',1);
  CheckReplace('ababab','a','z',[rfReplaceAll],'zbzbzb',3);
  CheckReplace('abcabcabc','b','XY',[rfReplaceAll],'aXYcaXYcaXYc',3);
  CheckReplace('abcabcabc','bc','',[rfReplaceAll],'aaa',3);
  CheckReplace('abcabc','b','XY',[],'aXYcabc',1);
  CheckReplace('abcabc','b','X',[],'aXcabc',1);
  CheckReplace('abcabc','bc','',[],'aabc',1);
  CheckReplace('Hello World hello','HELLO','Bye',[rfReplaceAll,rfIgnoreCase],'Bye World Bye',2);
  CheckReplace('Hello World hello','HELLO','Bye',[rfIgnoreCase],'Bye World hello',1);
end;


procedure TestReplaceCorners;

begin
  CheckReplace('','a','b',[rfReplaceAll],'',0);
  CheckReplace('','a','',[rfReplaceAll],'',0);
  CheckReplace('','','x',[rfReplaceAll],'',0);
  CheckReplace('abc','','x',[rfReplaceAll],'abc',0);
  CheckReplace('abc','','',[],'abc',0);
  CheckReplace('ab','abc','x',[rfReplaceAll],'ab',0);
  CheckReplace('abc','x','yy',[rfReplaceAll],'abc',0);
  CheckReplace('abc','x','y',[rfReplaceAll],'abc',0);
  CheckReplace('abc','x','',[],'abc',0);
  CheckReplace('ABC','b','x',[rfReplaceAll],'ABC',0);
  CheckReplace('abc','abc','x',[rfReplaceAll],'x',1);
  CheckReplace('abc','abc','',[rfReplaceAll],'',1);
  CheckReplace('abc','abc','xyz',[rfReplaceAll],'xyz',1);
  CheckReplace('abc','abc','wxyz',[],'wxyz',1);
  CheckReplace('abcd','ab','X',[rfReplaceAll],'Xcd',1);
  CheckReplace('abcd','cd','XYZ',[rfReplaceAll],'abXYZ',1);
  CheckReplace('abcd','cd','',[],'ab',1);
  CheckReplace('aaaa','a','',[rfReplaceAll],'',4);
  CheckReplace('aaaa','a','',[],'aaa',1);
  CheckReplace('ababab','ab','x',[rfReplaceAll],'xxx',3);
  CheckReplace('aaa','aa','b',[rfReplaceAll],'ba',1);
  CheckReplace('aaaa','aa','b',[rfReplaceAll],'bb',2);
  CheckReplace('aaaaa','aa','bbb',[rfReplaceAll],'bbbbbba',2);
  CheckReplace('aaa','a','aa',[rfReplaceAll],'aaaaaa',3);
  CheckReplace('aaa','a','a',[rfReplaceAll],'aaa',3);
  CheckReplace('xax','a','xax',[rfReplaceAll],'xxaxx',1);
  CheckReplace('aBcAbC','b','-',[rfReplaceAll,rfIgnoreCase],'a-cA-C',2);
  CheckReplace('aBcAbC','B','x',[rfReplaceAll,rfIgnoreCase],'axcAxC',2);
  CheckReplace('aBcAbC','BC','',[rfReplaceAll,rfIgnoreCase],'aA',2);
  CheckReplace('a'#0'b'#0,#0,'<0>',[rfReplaceAll],'a<0>b<0>',2);
  CheckReplace('a'#0'b'#0,#0'b',#0,[rfReplaceAll],'a'#0#0,1);
  CheckReplace(#$E4#$F6#$FC#$F6,#$F6,'oe',[rfReplaceAll],#$E4'oe'#$FC'oe',2);
  CheckReplace(#$E4#$F6#$FC#$F6,#$F6,#$20AC,[],#$E4#$20AC#$FC#$F6,1);
  CheckReplace(#$D834#$DD1E'a'#$D834#$DD1E,#$D834#$DD1E,'G',[rfReplaceAll],'GaG',2);
  CheckReplace('GaG','G',#$D834#$DD1E,[rfReplaceAll],#$D834#$DD1E'a'#$D834#$DD1E,2);
end;


procedure TestReplaceMatchCounts;

var
  lCount: Integer;
  lS: UnicodeString;

begin
  for lCount:=0 to 1100 do
    begin
    lS:=StringOfChar(WideChar('a'),lCount);
    CheckReplace(lS,'a','bb',[rfReplaceAll],StringOfChar(WideChar('b'),2*lCount),lCount);
    CheckReplace(lS,'a','',[rfReplaceAll],'',lCount);
    CheckReplace(lS,'a','b',[rfReplaceAll],StringOfChar(WideChar('b'),lCount),lCount);
    CheckAgainstRef(lS+'x','a','yz',[]);
    end;
  for lCount:=0 to 400 do
    begin
    CheckAgainstRef(RandomString(lCount,'xab'),'ab','Q',[rfReplaceAll]);
    CheckAgainstRef(RandomString(lCount,'xab'),'ab','QRS',[rfReplaceAll]);
    end;
end;


procedure TestReplaceLarge;

const
  CLength = 50000;

var
  lS: UnicodeString;

begin
  lS:=StringOfChar(WideChar('a'),CLength);
  CheckAgainstRef(lS,'a','bc',[rfReplaceAll]);
  CheckAgainstRef(lS,'aa','',[rfReplaceAll]);
  CheckAgainstRef(lS,'a','bc',[]);
  CheckAgainstRef(lS+'z','z','',[rfReplaceAll]);
  lS:=RandomString(CLength,'ab');
  CheckAgainstRef(lS,'ab','x',[rfReplaceAll]);
  CheckAgainstRef(lS,'b','xyz',[rfReplaceAll]);
  CheckAgainstRef(lS,'abba','',[rfReplaceAll]);
end;


procedure TestReplaceRandom;

var
  i: Integer;
  lS, lOld, lNew: UnicodeString;

begin
  for i:=1 to 1000 do
    begin
    lS:=RandomString(NextRandom(200),'ab');
    lOld:=RandomString(1+NextRandom(3),'ab');
    lNew:=RandomString(NextRandom(5),'xy');
    CheckAgainstRef(lS,lOld,lNew,[rfReplaceAll]);
    CheckAgainstRef(lS,lOld,lNew,[]);
    lS:=RandomString(NextRandom(200),'aAbB');
    lOld:=RandomString(1+NextRandom(3),'aAbB');
    CheckAgainstRef(lS,lOld,lNew,[rfReplaceAll,rfIgnoreCase]);
    CheckAgainstRef(lS,lOld,lNew,[rfIgnoreCase]);
    end;
end;


// Returns aValue with control characters written as #nn
function Repr(const aValue: String): String;

var
  I: Integer;

begin
  Result:='';
  for I:=1 to Length(aValue) do
    if aValue[I]<' ' then
      Result:=Result+'#'+IntToStr(Ord(aValue[I]))
    else
      Result:=Result+aValue[I];
end;


// Compares WrapText(aLine,aBreakStr,aBreakChars,aMaxCol) with aExpected
procedure CheckWrap(const aName, aLine, aBreakStr: String; const aBreakChars: TSysCharSet; aMaxCol: Integer; const aExpected: String);

var
  lResult: String;

begin
  lResult:=WrapText(aLine,aBreakStr,aBreakChars,aMaxCol);
  if lResult<>aExpected then
    Fail(aName+': WrapText("'+Repr(aLine)+'","'+Repr(aBreakStr)+'",'+IntToStr(aMaxCol)+') = "'
      +Repr(lResult)+'", expected "'+Repr(aExpected)+'"');
end;


// Checks with BreakStr '|' and break characters space and hyphen
procedure CheckBar(const aName, aLine: String; aMaxCol: Integer; const aExpected: String);

begin
  CheckWrap(aName,aLine,'|',cBreakChars,aMaxCol,aExpected);
end;


// Wraps aLine as specified: cut after the last break character within aMaxCol columns, else after the
// first one beyond it; a break character in column 1, or inside quotes, is no break point;
// an existing aBreakStr ends the line without adding one
function RefWrap(const aLine, aBreakStr: String; const aBreakChars: TSysCharSet; aMaxCol: Integer): String;

var
  lStart, lPos, lCol, lLen, lLast, lCut: Integer;
  lQuote, lChar: AnsiChar;
  lExisting: Boolean;

begin
  Result:='';
  lLen:=Length(aLine);
  lStart:=1;
  while lStart<=lLen do
    begin
    lLast:=0;
    lCut:=0;
    lQuote:=#0;
    lExisting:=False;
    lPos:=lStart;
    while (lPos<=lLen) and (lCut=0) do
      begin
      lChar:=aLine[lPos];
      lCol:=lPos-lStart+1;
      if lQuote=#0 then
        begin
        if lChar in cQuotes then
          begin
          lQuote:=lChar;
          Inc(lPos);
          Continue;
          end;
        end
      else if lChar=lQuote then
        lQuote:=#0
      else
        begin
        Inc(lPos);
        Continue;
        end;
      if (aBreakStr<>'') and (Copy(aLine,lPos,Length(aBreakStr))=aBreakStr) then
        begin
        lCut:=lPos+Length(aBreakStr)-1;
        lExisting:=True;
        end
      else if (lCol>aMaxCol) and (lLast>0) then
        lCut:=lLast
      else if (lCol>1) and (lChar in aBreakChars) then
        begin
        if lCol<=aMaxCol then
          lLast:=lPos
        else
          lCut:=lPos;
        end;
      Inc(lPos);
      end;
    if lCut=0 then
      lCut:=lLen;
    Result:=Result+Copy(aLine,lStart,lCut-lStart+1);
    if (lCut<lLen) and not lExisting then
      Result:=Result+aBreakStr;
    lStart:=lCut+1;
    end;
end;


// Returns a random string of up to aMaxLen characters taken from aAlphabet
function RandomLine(const aAlphabet: String; aMaxLen: Integer): String;

var
  I, lLen: Integer;

begin
  lLen:=Random(aMaxLen+1);
  SetLength(Result,lLen);
  for I:=1 to lLen do
    Result[I]:=aAlphabet[1+Random(Length(aAlphabet))];
end;


// Returns True if aValue contains a character of aChars in positions aFrom to aTo
function HasBreakChar(const aValue: String; aFrom, aTo: Integer; const aChars: TSysCharSet): Boolean;

var
  I: Integer;

begin
  Result:=False;
  for I:=aFrom to aTo do
    if (I>=1) and (I<=Length(aValue)) and (aValue[I] in aChars) then
      Exit(True);
end;


// Checks the structure of the result for a line without quotes or '|'
procedure CheckInvariants(const aLine: String; aMaxCol: Integer);

var
  lResult, lSeg, lRest, lName: String;
  lParts: TStringArray;
  I, lLen: Integer;

begin
  lName:='invariant "'+aLine+'" '+IntToStr(aMaxCol);
  lResult:=WrapText(aLine,'|',cBreakChars,aMaxCol);
  if StringReplace(lResult,'|','',[rfReplaceAll])<>aLine then
    begin
    Fail(lName+': removing breaks does not give the input: "'+lResult+'"');
    Exit;
    end;
  if aLine='' then
    Exit;
  lParts:=lResult.Split(['|']);
  for I:=0 to High(lParts) do
    begin
    lSeg:=lParts[I];
    lLen:=Length(lSeg);
    if lLen=0 then
      begin
      Fail(lName+': empty line in "'+lResult+'"');
      Exit;
      end;
    if (lLen>1) and HasBreakChar(lSeg,2,lLen-1,cBreakChars) and (lLen>aMaxCol) then
      Fail(lName+': line "'+lSeg+'" exceeds MaxCol although it has an earlier break point, in "'+lResult+'"');
    if I<High(lParts) then
      begin
      if not (lSeg[lLen] in cBreakChars) or (lLen=1) then
        Fail(lName+': line "'+lSeg+'" does not end after a break character, in "'+lResult+'"');
      lRest:=String.Join('',Copy(lParts,I+1,Length(lParts)));
      if (lLen<=aMaxCol) and ((lLen+Length(lRest)<=aMaxCol) or HasBreakChar(lRest,1,aMaxCol-lLen,cBreakChars)) then
        Fail(lName+': line "'+lSeg+'" is not cut at the last break point within MaxCol, in "'+lResult+'"');
      end;
    end;
end;


// Fixed cases with known results
procedure TestWrapFixed;

const
  cZ = 'zzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzz';

var
  lBefore, lExpected: String;

begin
  lBefore:='This is quite a long string, at least 50 chars long, I am going to sleep '+cZ+#0+sLineBreak;
  lExpected:='This is '+sLineBreak+'quite a '+sLineBreak+'long '+sLineBreak+'string, '+sLineBreak
    +'at least '+sLineBreak+'50 chars '+sLineBreak+'long, I '+sLineBreak+'am going '+sLineBreak
    +'to sleep '+sLineBreak+cZ+#0+sLineBreak;
  if WrapText(lBefore,10)<>lExpected then
    Fail('issue 39624 example: "'+Repr(WrapText(lBefore,10))+'"');

  CheckBar('empty line','',10,'');
  CheckBar('shorter than MaxCol','aaa bbb',10,'aaa bbb');
  CheckBar('exactly MaxCol','aaaa bbbbb',10,'aaaa bbbbb');
  CheckBar('MaxCol plus one','aaaa bbbbbb',10,'aaaa |bbbbbb');
  CheckBar('break char in column MaxCol','aaaaaaaaa bbb',10,'aaaaaaaaa |bbb');
  CheckBar('break char in column MaxCol+1','aaaaaaaaaa bbb',10,'aaaaaaaaaa |bbb');
  CheckBar('break char beyond MaxCol only','aaaaaaaaaaaa bbb',10,'aaaaaaaaaaaa |bbb');
  CheckBar('last of several break chars','aa bb cc dd ee',10,'aa bb cc |dd ee');
  CheckBar('next break char beyond MaxCol','aaaa bbbbb cc',10,'aaaa |bbbbb cc');
  CheckBar('many short words','aa bb cc dd ee ff gg',5,'aa |bb |cc |dd |ee |ff gg');
  CheckBar('many short words, last cut','aa bb cc dd ee ff ggg',5,'aa |bb |cc |dd |ee |ff |ggg');
  CheckBar('hyphen','aa-bbbb cccc',10,'aa-bbbb |cccc');
  CheckBar('hyphen and space','aaaa-bbbb cccc-dddd',10,'aaaa-bbbb |cccc-dddd');

  CheckBar('single long word','aaaaaaaaaaaaaaa',10,'aaaaaaaaaaaaaaa');
  CheckBar('long word first','aaaaaaaaaaaaaaa bb',10,'aaaaaaaaaaaaaaa |bb');
  CheckBar('long word in the middle','aaaa bbbbbbbbbbbb cc',10,'aaaa |bbbbbbbbbbbb |cc');
  CheckBar('long word last','aaaa bbbbbbbbbbbbbbb',10,'aaaa |bbbbbbbbbbbbbbb');
  CheckBar('two long words','aaaaaaaaaaaa bbbbbbbbbbbb',10,'aaaaaaaaaaaa |bbbbbbbbbbbb');

  CheckBar('leading space','  bbbbbbbbbbbbbbbb cc',10,'  |bbbbbbbbbbbbbbbb |cc');
  CheckBar('single leading space',' bbbbbbbbbbbbbbbb cc',10,' bbbbbbbbbbbbbbbb |cc');
  CheckBar('double space at the cut','aaaaaaaaa  bbbbbbbbbbbbb',10,'aaaaaaaaa | bbbbbbbbbbbbb');
  CheckBar('only spaces','    ',2,'  |  ');
  CheckBar('single space',' ',1,' ');

  CheckBar('trailing space','aaaa bbbbbb ',10,'aaaa |bbbbbb ');
  CheckBar('long word with trailing space','aaaaaaaaaaaa ',10,'aaaaaaaaaaaa ');
  CheckBar('trailing space at MaxCol','aaaaaaaaa ',10,'aaaaaaaaa ');

  CheckBar('MaxCol 1','a b c',1,'a |b |c');
  CheckBar('MaxCol 1, longer words','aa bb',1,'aa |bb');
  CheckBar('MaxCol 0','aa bb cc',0,'aa |bb |cc');
  CheckBar('MaxCol 0, leading space',' aa bb',0,' aa |bb');
  CheckBar('negative MaxCol','aa bb cc',-5,'aa |bb |cc');

  CheckBar('break chars inside quotes','aa ''b c d e f'' gg',10,'aa |''b c d e f'' |gg');
  CheckBar('double quotes','aa "b c d e f" gg',10,'aa |"b c d e f" |gg');
  CheckBar('quote within MaxCol','''a b'' cc dddddd',10,'''a b'' cc |dddddd');
  CheckBar('unterminated quote','aa ''b c d e f g h',10,'aa ''b c d e f g h');
  CheckBar('other quote inside quote','aa "b '' c" dddddd eeee',10,'aa |"b '' c" |dddddd |eeee');
  CheckBar('break string inside quotes','aa ''b|c'' dd',10,'aa ''b|c'' |dd');

  CheckBar('existing break','aaaa|bbbbb ccccc',10,'aaaa|bbbbb |ccccc');
  CheckBar('existing break resets column','aaaaaaaa|bbbbbbb cc',10,'aaaaaaaa|bbbbbbb cc');
  CheckBar('existing break, then wrap','aaaaaaaa|bbbbbbbb cc',10,'aaaaaaaa|bbbbbbbb |cc');
  CheckBar('existing break in column MaxCol+1','aaaa bbbbb|cc',10,'aaaa bbbbb|cc');
  CheckBar('existing break after MaxCol','aaaa bbbbbbb|cc',10,'aaaa |bbbbbbb|cc');
  CheckBar('existing break at the end','aaaa|',10,'aaaa|');
  CheckBar('existing break at the start','|aaaa',10,'|aaaa');
  CheckBar('consecutive existing breaks','aa||bb',10,'aa||bb');
  CheckWrap('two-character break string','aaaa bbbbbb cc',#13#10,cBreakChars,10,'aaaa '#13#10'bbbbbb cc');
  CheckWrap('existing two-character break','aaaa'#13#10'bbbbbbb cc',#13#10,cBreakChars,10,'aaaa'#13#10'bbbbbbb cc');
  CheckWrap('first character of break string alone','aaaa'#13'bbbbbbbb cc',#13#10,cBreakChars,10,'aaaa'#13'bbbbbbbb '#13#10'cc');

  CheckWrap('empty break string','aaaa bbbbbb cc','',cBreakChars,10,'aaaa bbbbbb cc');
  CheckWrap('empty break string with #0','ab'#0'cd ef','',cBreakChars,3,'ab'#0'cd ef');
  CheckWrap('no break characters','aaaa bbbbbb cc','|',[],10,'aaaa bbbbbb cc');
  CheckWrap('no break characters, existing break','aaaa|bbbbbb cc','|',[],5,'aaaa|bbbbbb cc');

  if WrapText('aaaa'#9'bbbbbb cc',10)<>'aaaa'#9+sLineBreak+'bbbbbb cc' then
    Fail('default overload with tab: "'+Repr(WrapText('aaaa'#9'bbbbbb cc',10))+'"');
  if WrapText('aaaa-bbbbbb cc',10)<>'aaaa-'+sLineBreak+'bbbbbb cc' then
    Fail('default overload with hyphen: "'+Repr(WrapText('aaaa-bbbbbb cc',10))+'"');
end;


// Compares WrapText with RefWrap on random lines
procedure TestWrapReference;

const
  cAlphabet = 'aaaaab  --''"|';

var
  I, lMaxCol: Integer;
  lLine, lBreakStr: String;

begin
  RandSeed:=39624;
  for I:=1 to 20000 do
    begin
    lLine:=RandomLine(cAlphabet,40);
    lMaxCol:=Random(14)-1;
    if Odd(I) then
      lBreakStr:='|'
    else
      lBreakStr:='a|';
    CheckWrap('reference',lLine,lBreakStr,cBreakChars,lMaxCol,RefWrap(lLine,lBreakStr,cBreakChars,lMaxCol));
    end;
end;


// Checks the invariants on random lines without quotes
procedure TestWrapInvariants;

var
  I: Integer;

begin
  RandSeed:=39624;
  for I:=1 to 20000 do
    CheckInvariants(RandomLine('aaaab  -',50),1+Random(15));
end;


// Converts aSource character by character with System.UpCase(AnsiChar)
function RefUpper(const aSource: AnsiString): AnsiString;

var
  i: Integer;

begin
  Result:='';
  for i:=1 to Length(aSource) do
    Result:=Result+UpCase(aSource[i]);
end;


// Converts aSource character by character with System.LowerCase(AnsiChar)
function RefLower(const aSource: AnsiString): AnsiString;

var
  i: Integer;

begin
  Result:='';
  for i:=1 to Length(aSource) do
    Result:=Result+LowerCase(aSource[i]);
end;


// Calls System.UpCase
function SysUpper(const aSource: AnsiString): AnsiString;

begin
  Result:=System.UpCase(aSource);
end;


// Calls System.LowerCase
function SysLower(const aSource: AnsiString): AnsiString;

begin
  Result:=System.LowerCase(aSource);
end;


// Calls SysUtils.UpperCase
function SUUpper(const aSource: AnsiString): AnsiString;

begin
  Result:={$IFDEF FPC_DOTTEDUNITS}System.{$ENDIF}SysUtils.UpperCase(aSource);
end;


// Calls SysUtils.LowerCase
function SULower(const aSource: AnsiString): AnsiString;

begin
  Result:={$IFDEF FPC_DOTTEDUNITS}System.{$ENDIF}SysUtils.LowerCase(aSource);
end;


// Checks aFunc against aRef for one input
procedure CheckOne(const aName: string; aFunc, aRef: TCaseFunc; const aSource, aExpected: AnsiString);

var
  lSource, lCopy, lResult: AnsiString;

begin
  lSource:=aSource;
  UniqueString(lSource);
  lCopy:=lSource;
  UniqueString(lCopy);
  lResult:=aFunc(lSource);
  Check(lResult=aExpected,aName+'('''+aSource+''') = '''+lResult+''', expected '''+aExpected+'''');
  Check(lResult=aRef(lSource),aName+'('''+aSource+''') matches the character conversion');
  Check(lSource=lCopy,aName+'('''+aSource+''') leaves the source unchanged');
  if lResult=lSource then
    Check(Pointer(lResult)=Pointer(lSource),aName+'('''+aSource+''') shares the source when nothing changes')
  else
    Check(Pointer(lResult)<>Pointer(lSource),aName+'('''+aSource+''') returns a new string');
end;


// Runs the shared checks for one upper/lower pair
procedure CheckPair(const aName: string; aUpper, aLower: TCaseFunc);

var
  lAll, lS, lR: AnsiString;
  i: Integer;

begin
  CheckOne(aName+'.Upper',aUpper,@RefUpper,'','');
  CheckOne(aName+'.Upper',aUpper,@RefUpper,'a','A');
  CheckOne(aName+'.Upper',aUpper,@RefUpper,'A','A');
  CheckOne(aName+'.Upper',aUpper,@RefUpper,'hello world','HELLO WORLD');
  CheckOne(aName+'.Upper',aUpper,@RefUpper,'HELLO WORLD','HELLO WORLD');
  CheckOne(aName+'.Upper',aUpper,@RefUpper,'Hello World 123','HELLO WORLD 123');
  CheckOne(aName+'.Upper',aUpper,@RefUpper,'aBCDEF','ABCDEF');
  CheckOne(aName+'.Upper',aUpper,@RefUpper,'ABCDEf','ABCDEF');
  CheckOne(aName+'.Upper',aUpper,@RefUpper,'@[`{','@[`{');
  CheckOne(aName+'.Upper',aUpper,@RefUpper,'z'#0'a','Z'#0'A');
  CheckOne(aName+'.Upper',aUpper,@RefUpper,#200'x'#233,#200'X'#233);
  CheckOne(aName+'.Lower',aLower,@RefLower,'','');
  CheckOne(aName+'.Lower',aLower,@RefLower,'A','a');
  CheckOne(aName+'.Lower',aLower,@RefLower,'a','a');
  CheckOne(aName+'.Lower',aLower,@RefLower,'HELLO WORLD','hello world');
  CheckOne(aName+'.Lower',aLower,@RefLower,'hello world','hello world');
  CheckOne(aName+'.Lower',aLower,@RefLower,'Hello World 123','hello world 123');
  CheckOne(aName+'.Lower',aLower,@RefLower,'Abcdef','abcdef');
  CheckOne(aName+'.Lower',aLower,@RefLower,'abcdeF','abcdef');
  CheckOne(aName+'.Lower',aLower,@RefLower,'@[`{','@[`{');
  CheckOne(aName+'.Lower',aLower,@RefLower,'Z'#0'A','z'#0'a');
  CheckOne(aName+'.Lower',aLower,@RefLower,#200'X'#233,#200'x'#233);

  SetLength(lAll,256);
  for i:=0 to 255 do
    lAll[i+1]:=AnsiChar(i);
  Check(aUpper(lAll)=RefUpper(lAll),aName+'.Upper of all 256 characters');
  Check(aLower(lAll)=RefLower(lAll),aName+'.Lower of all 256 characters');

  lS:=StringOfChar('a',100000);
  Check(aUpper(lS)=StringOfChar('A',100000),aName+'.Upper of a long string');
  lS[100000]:='b';
  lR:=aLower(aUpper(lS));
  Check(lR=lS,aName+'.Lower of a long string');

  lS:='mixed Case';
  lS:=aUpper(lS);
  Check(lS='MIXED CASE',aName+'.Upper assigned to its own argument: '+lS);
  lS:=aLower(lS);
  Check(lS='mixed case',aName+'.Lower assigned to its own argument: '+lS);
  Check(aUpper('literal')='LITERAL',aName+'.Upper of a constant');
  Check(aUpper('LITERAL')='LITERAL',aName+'.Upper of an unchanged constant');

  lS:='abc'#233;
  SetCodePage(RawByteString(lS),1252,False);
  lR:=aUpper(lS);
  Check(StringCodePage(lR)=1252,aName+'.Upper keeps the code page of the source, got '+IntToStr(StringCodePage(lR)));
  Check((Length(lR)=4) and (Copy(lR,1,3)='ABC') and (Ord(lR[4])=233),aName+'.Upper does not convert between code pages');
  lR:=aLower(lS);
  Check(StringCodePage(lR)=1252,aName+'.Lower of an unchanged string keeps the code page, got '+IntToStr(StringCodePage(lR)));
  lS:='abc';
  SetCodePage(RawByteString(lS),CP_UTF8,False);
  Check(StringCodePage(aUpper(lS))=CP_UTF8,aName+'.Upper keeps code page UTF-8');
end;


procedure TestCase;

begin
  CheckPair('System',@SysUpper,@SysLower);
  CheckPair('SysUtils',@SUUpper,@SULower);
end;


{$IF DEFINED(WINDOWS) or (DEFINED(UNIX) and not DEFINED(DARWIN) and not DEFINED(ANDROID))}
// Formats aOptions for messages
function OptionsText(aOptions: TCompareOptions): string;

var
  lOption: TCompareOption;

begin
  Result:='';
  for lOption in aOptions do
    begin
    if Result<>'' then
      Result:=Result+',';
    WriteStr(Result,Result,lOption);
    end;
  Result:='['+Result+']';
end;


// Returns -1, 0 or 1 for the sign of aValue
function Sign(aValue: PtrInt): Integer;

begin
  if aValue<0 then
    Result:=-1
  else if aValue>0 then
    Result:=1
  else
    Result:=0;
end;


// Compares the texts in both procs. aExpected is the sign of the result, 2 for any non-zero result.
procedure CheckOptions(const aS1, aS2 : UnicodeString; aOptions : TCompareOptions; aExpected : Integer);

var
  lName : String;
  lUnicode, lWide : Integer;

begin
  lName:=String(aS1)+' and '+String(aS2)+' with '+OptionsText(aOptions);
  lUnicode:=Sign(widestringmanager.CompareUnicodeStringProc(aS1,aS2,aOptions));
  lWide:=Sign(widestringmanager.CompareWideStringProc(WideString(aS1),WideString(aS2),aOptions));
  if aExpected=2 then
    AssertTrue('Compare '+lName+' differs',lUnicode<>0)
  else
    AssertEquals('Compare '+lName,aExpected,lUnicode);
  AssertEquals('Compare WideStrings '+lName,lUnicode,lWide);
end;


procedure TestCompareOptions;

const
  cResumeAccented = UnicodeString('r'#$00E9'sum'#$00E9);
  cResumeDecomposed = UnicodeString('re'#$0301'sume'#$0301);
  cResumeUpper = UnicodeString('R'#$00C9'SUM'#$00C9);
  cHiragana = UnicodeString(#$304B#$306A);
  cKatakana = UnicodeString(#$30AB#$30CA);
  cHalfKatakana = UnicodeString(#$FF76#$FF85);
  cFullABC = UnicodeString(#$FF21#$FF22#$FF23);

begin
  CheckOptions(cResumeAccented,'resume',[],2);
  CheckOptions(cResumeAccented,'resume',[coIgnoreNonSpace],0);
  CheckOptions(cResumeAccented,'resume',[coLingIgnoreDiacritic],0);
  CheckOptions(cResumeAccented,'resume',[coIgnoreNonSpace,coLingIgnoreDiacritic],0);
  CheckOptions(cResumeDecomposed,'resume',[coIgnoreNonSpace],0);
  CheckOptions(cResumeDecomposed,cResumeAccented,[coIgnoreNonSpace],0);
  CheckOptions(cResumeUpper,'resume',[coIgnoreCase,coIgnoreNonSpace],0);
  CheckOptions(cResumeAccented,'resumf',[coIgnoreNonSpace],-1);
  CheckOptions(UnicodeString(#$00F8),'o',[coIgnoreNonSpace],0);

  CheckOptions(cHiragana,cKatakana,[],2);
  CheckOptions(cHiragana,cKatakana,[coIgnoreKanaType],0);

  CheckOptions(cFullABC,'ABC',[],2);
  CheckOptions(cFullABC,'ABC',[coIgnoreWidth],0);
  CheckOptions(cFullABC,'abc',[coIgnoreWidth,coIgnoreCase],0);
  CheckOptions(cHalfKatakana,cKatakana,[],2);
  CheckOptions(cHalfKatakana,cKatakana,[coIgnoreWidth],0);
  CheckOptions(cHalfKatakana,cHiragana,[coIgnoreWidth,coIgnoreKanaType],0);

  CheckOptions('a.b!c','abc',[],2);
  CheckOptions('a.b!c','abc',[coIgnoreSymbols],0);
  CheckOptions('a-b','ab',[coIgnoreSymbols],0);
  CheckOptions('ab.','ac',[coIgnoreSymbols],-1);

  CheckOptions('file2','file10',[],1);
  CheckOptions('file2','file10',[coDigitAsNumbers],-1);
  CheckOptions('file10','file10',[coDigitAsNumbers],0);
  CheckOptions('x9','x10',[coDigitAsNumbers],-1);
  CheckOptions('a2b10','a2b9',[coDigitAsNumbers],1);
  CheckOptions('file10a','file10b',[coDigitAsNumbers],-1);
  CheckOptions('FILE2','file10',[coDigitAsNumbers,coIgnoreCase],-1);

  CheckOptions('abc','ABC',[coIgnoreCase,coLingCasing],0);
  CheckOptions('abc','abd',[coLingCasing],-1);

{$ifdef windows}
  CheckOptions('co-op','coat',[],1);
  CheckOptions('co-op','coat',[coStringSort],-1);
{$endif windows}

  CheckOptions('abc','abd',[Low(TCompareOption)..High(TCompareOption)],-1);
  CheckOptions('','',[Low(TCompareOption)..High(TCompareOption)],0);

end;
{$ENDIF}


{$IFDEF WINDOWS}
procedure TestHebrewFinalForms;

const
  cKaf = UnicodeString(#$05DB);
  cFinalKaf = UnicodeString(#$05DA);
  cMem = UnicodeString(#$05DE);
  cFinalMem = UnicodeString(#$05DD);

begin
  AssertTrue('Issue 20339: UnicodeCompareText, kaf',UnicodeCompareText(cKaf,cFinalKaf)<>0);
  AssertTrue('Issue 20339: UnicodeCompareText, mem',UnicodeCompareText(cMem,cFinalMem)<>0);
  AssertFalse('Issue 20339: UnicodeSameText, kaf',UnicodeSameText(cKaf,cFinalKaf));
  AssertEquals('UnicodeCompareText, equal',0,UnicodeCompareText('abc','ABC'));
  AssertTrue('UnicodeSameText, equal',UnicodeSameText('abc','ABC'));
  AssertTrue('UnicodeCompareText, less',UnicodeCompareText('abc','ABD')<0);
  AssertTrue('Issue 20339: WideCompareText, kaf',WideCompareText(cKaf,cFinalKaf)<>0);
  AssertFalse('Issue 20339: WideSameText, kaf',WideSameText(cKaf,cFinalKaf));
  AssertTrue('WideCompareText, equal',WideCompareText('abc','ABC')=0);
  AssertTrue('Issue 20339: coLingIgnoreCase, kaf',widestringmanager.CompareUnicodeStringProc(cKaf,cFinalKaf,[coLingIgnoreCase])<>0);
  AssertTrue('coLingIgnoreCase, equal',widestringmanager.CompareUnicodeStringProc('abc','ABC',[coLingIgnoreCase])=0);
  AssertTrue('coIgnoreCase, equal',widestringmanager.CompareUnicodeStringProc('abc','ABC',[coIgnoreCase])=0);
  AssertTrue('No options, case differs',widestringmanager.CompareUnicodeStringProc('abc','ABC',[])<>0);
  AssertEquals('AnsiCompareText, equal',0,AnsiCompareText('abc','ABC'));
  AssertEquals('AnsiStrIComp, equal',0,AnsiStrIComp(PAnsiChar('abc'),PAnsiChar('ABC')));
  AssertEquals('AnsiStrLIComp, equal',0,AnsiStrLIComp(PAnsiChar('abcx'),PAnsiChar('ABCy'),3));
end;
{$ENDIF WINDOWS}


begin
  SysUtilsTest('StringReplaceSimple',@TestReplaceSimple);
  SysUtilsTest('StringReplaceCorners',@TestReplaceCorners);
  SysUtilsTest('StringReplaceMatchCounts',@TestReplaceMatchCounts);
  SysUtilsTest('StringReplaceLarge',@TestReplaceLarge);
  SysUtilsTest('StringReplaceRandom',@TestReplaceRandom);
  SysUtilsTest('WrapTextFixed',@TestWrapFixed);
  SysUtilsTest('WrapTextReference',@TestWrapReference);
  SysUtilsTest('WrapTextInvariants',@TestWrapInvariants);
  SysUtilsTest('UpperLowerCase',@TestCase);
{$IF DEFINED(WINDOWS) or (DEFINED(UNIX) and not DEFINED(DARWIN) and not DEFINED(ANDROID))}
  SysUtilsTest('CompareOptions',@TestCompareOptions);
{$ENDIF}
{$IFDEF WINDOWS}
  SysUtilsTest('HebrewFinalForms',@TestHebrewFinalForms);
{$ENDIF}
end.
