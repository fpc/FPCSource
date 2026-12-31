{ Tests of the string comparison, search, replace and wrap routines. }
unit utsysstr;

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
  TCompareFunc = Function(const S1,S2 : String) : Integer;
{$IF SizeOf(SizeInt)<SizeOf(Integer)}
  TReplaceCount = Integer;
{$ELSE}
  TReplaceCount = SizeInt;
{$ENDIF}

const
  LowerCaseLetters = 'abcdefghijklmnopqrstuvwxyz';
  UpperCaseLetters = 'ABCDEFGHIJKLMNOPQRSTUVWXYZ';

// Checks that aCompare compares the text after a #0
procedure CheckNullChar(const aName : String; aCompare : TCompareFunc);

begin
  AssertEquals('tw3170: '+aName+' of equal strings',0,aCompare('hello'#0'bye','hello'#0'bye'));
  AssertTrue('tw3170: '+aName+' of strings that differ after #0',aCompare('hello'#0'seeya','hello'#0'bye')>0);
  AssertTrue('tw3170: '+aName+' of a string that ends before #0',aCompare('hello','hello'#0'bye')<0);
end;


procedure TestCompareNullChar;

begin
  CheckNullChar('CompareStr',@CompareStr);
  CheckNullChar('CompareText',@CompareText);
  CheckNullChar('AnsiCompareStr',@AnsiCompareStr);
  CheckNullChar('AnsiCompareText',@AnsiCompareText);
end;


procedure TestCompareStr;

var
  lPanel,lSheet : String;

begin
  lPanel:='tvectorpanel';
  lSheet:='tvectorsheet';
  AssertTrue('tw41736: Smaller',CompareStr(lPanel,lSheet)<0);
  AssertTrue('tw41736: Bigger',CompareStr(lSheet,lPanel)>0);
  AssertEquals('tw41736: Same string',0,CompareStr(lPanel,lPanel));
  AssertEquals('tw41736: Copy of string',0,CompareStr(lPanel,Copy(lPanel,1,Length(lPanel))));
  AssertTrue('tw41736: Last character smaller',CompareStr('abcdefgh','abcdefgi')<0);
  AssertTrue('tw41736: Last character bigger',CompareStr('abcdefgi','abcdefgh')>0);
  AssertTrue('tw41736: Shorter',CompareStr('abcdef','abcdefgh')<0);
  AssertTrue('tw41736: Longer',CompareStr('abcdefgh','abcdef')>0);
  AssertTrue('tw41736: Empty and not empty',CompareStr('','a')<0);
  AssertEquals('tw41736: Both empty',0,CompareStr('',''));
end;


procedure TestCompareCase;

var
  lUpper,lLower : UnicodeString;

begin
  AssertEquals('tw3235: StrIComp, lower and upper',0,StrIComp(PAnsiChar(LowerCaseLetters),PAnsiChar(UpperCaseLetters)));
  AssertEquals('tw3235: StrIComp, upper and lower',0,StrIComp(PAnsiChar(UpperCaseLetters),PAnsiChar(LowerCaseLetters)));
  AssertEquals('tw3235: StrIComp with literals',0,StrIComp('abcdefghijklmnopqrstuvwxyz','ABCDEFGHIJKLMNOPQRSTUVWXYZ'));
  AssertEquals('tw3235: PWideChar StrIComp, lower and upper',0,StrIComp(PWideChar(LowerCaseLetters),PWideChar(UpperCaseLetters)));
  AssertEquals('tw3235: PWideChar StrIComp, upper and lower',0,StrIComp(PWideChar(UpperCaseLetters),PWideChar(LowerCaseLetters)));
  lUpper:='A';
  lLower:='a';
  AssertTrue('tw17591: UnicodeCompareStr',UnicodeCompareStr(lUpper,lLower)<>0);
  AssertEquals('tw17591: UnicodeCompareText',0,UnicodeCompareText(lUpper,lLower));
end;


// Copies aText to the open array aBuffer
procedure CopyToArray(const aText : String; var aBuffer : Array of Char);

begin
  FillChar(aBuffer,SizeOf(aBuffer),0);
  StrPCopy(aBuffer,aText);
end;


procedure TestStrCopy;

var
  lBuffer : Array[0..10] of Char;
  lWide : Array[0..49] of WideChar;
  lEnd : PWideChar;
  lText : PString;

begin
  CopyToArray('test',lBuffer);
  AssertEquals('tw3865: StrPCopy to an open array','test',String(PChar(@lBuffer[0])));
  lBuffer[0]:='A';
  StrPLCopy(lBuffer,'',0);
  AssertTrue('tw28089: StrPLCopy with length 0 writes a #0',lBuffer[0]=#0);
  lEnd:=StrECopy(PWideChar(@lWide[0]),PWideChar('abcdefg'));
  AssertTrue('tw21443: StrECopy returns the end',lEnd=PWideChar(@lWide[7]));
  AssertTrue('tw21443: StrEnd is equal to the result of StrECopy',lEnd=StrEnd(PWideChar(@lWide[0])));
  lText:=NewStr('TEST');
  AssertEquals('tw3721: NewStr','TEST',lText^);
  DisposeStr(lText);
end;


procedure TestReplaceCount;

var
  lAnsi : AnsiString;
  lUnicode : UnicodeString;
  lWide : WideString;
  lCount : TReplaceCount;
  lIntCount : Integer;

begin
  lAnsi:='abcabcabc';
  lAnsi:=StringReplace(lAnsi,AnsiString('b'),AnsiString('XY'),[rfReplaceAll],lCount);
  AssertTrue('tw41110: AnsiString, SizeInt count',(lAnsi='aXYcaXYcaXYc') and (lCount=3));
  lAnsi:='abcabcabc';
  lAnsi:=StringReplace(lAnsi,AnsiString('B'),AnsiString('x'),[rfReplaceAll,rfIgnoreCase],lIntCount);
  AssertTrue('tw41110: AnsiString, Integer count',(lAnsi='axcaxcaxc') and (lIntCount=3));
  lAnsi:='abcabc';
  lAnsi:=StringReplace(lAnsi,AnsiString('b'),AnsiString(''),[],lCount);
  AssertTrue('tw41110: AnsiString, first occurrence',(lAnsi='acabc') and (lCount=1));
  lUnicode:=StringReplace(UnicodeString('abcabc'),UnicodeString('c'),UnicodeString('Z'),[rfReplaceAll],lCount);
  AssertTrue('tw41110: UnicodeString, SizeInt count',(lUnicode='abZabZ') and (lCount=2));
  lUnicode:=StringReplace(UnicodeString('abcabc'),UnicodeString('c'),UnicodeString('Z'),[rfReplaceAll],lIntCount);
  AssertTrue('tw41110: UnicodeString, Integer count',(lUnicode='abZabZ') and (lIntCount=2));
  lUnicode:=UnicodeStringReplace('abcabc','a','',[rfReplaceAll],lCount);
  AssertTrue('tw41110: UnicodeStringReplace, SizeInt count',(lUnicode='bcbc') and (lCount=2));
  lWide:=WideStringReplace('abcabc','bc','Q',[rfReplaceAll],lCount);
  AssertTrue('tw41110: WideStringReplace, SizeInt count',(lWide='aQaQ') and (lCount=2));
  lWide:=WideStringReplace('abcabc','bc','Q',[rfReplaceAll],lIntCount);
  AssertTrue('tw41110: WideStringReplace, Integer count',(lWide='aQaQ') and (lIntCount=2));
  AssertEquals('tw41110: Size of the ByteLength result',SizeOf(SizeInt),SizeOf(ByteLength(lUnicode)));
  AssertTrue('tw41110: ByteLength',ByteLength(lUnicode)=4*SizeOf(UnicodeChar));
end;


// Wraps aLine at column 10 with | as line break
procedure CheckWrap(const aLine,aExpected : String);

begin
  AssertEquals('tw39624: '+aLine,aExpected,WrapText(aLine,'|',[' ','-'],10));
end;


procedure TestWrapText;

const
  Line1 = 'one blahblah blah bb b';
  Line2 = 'two hhhhh sss sssss wwwww';
  LongWord20 = 'zzzzzzzzzzzzzzzzzzzz';

begin
  AssertEquals('tw3479: #10 as break, short lines',Line1+#10+Line2,WrapText(Line1+#10+Line2,#10,[' '],40));
  AssertEquals('tw3479: #13#10 as break, short lines',Line1+#13#10+Line2,WrapText(Line1+#13#10+Line2,#13#10,[' '],40));
  AssertEquals('tw3479: #10 as break','one '#10'blahblah '#10'blah bb b'#10'two hhhhh '#10'sss sssss '#10'wwwww',
               WrapText(Line1+#10+Line2,#10,[' '],10));
  AssertEquals('tw3479: #13#10 as break','one '#13#10'blahblah '#13#10'blah bb b'#13#10'two hhhhh '#13#10'sss sssss '#13#10'wwwww',
               WrapText(Line1+#13#10+Line2,#13#10,[' '],10));
  AssertEquals('tw39624: Default break','This is '+sLineBreak+'quite a '+sLineBreak+'long '+sLineBreak+'string, '+sLineBreak
               +'at least '+sLineBreak+'50 chars '+sLineBreak+'long, I '+sLineBreak+'am going '+sLineBreak
               +'to sleep '+sLineBreak+LongWord20+#0+sLineBreak,
               WrapText('This is quite a long string, at least 50 chars long, I am going to sleep '+LongWord20+#0+sLineBreak,10));
  CheckWrap('aaaa bbbbb','aaaa bbbbb');
  CheckWrap('aaaa bbbbbb','aaaa |bbbbbb');
  CheckWrap('aaaa bbbbb cc','aaaa |bbbbb cc');
  CheckWrap('aaaa bbbbbbbbbbbb cc','aaaa |bbbbbbbbbbbb |cc');
  CheckWrap('aaaaaaaaaaaaaaa','aaaaaaaaaaaaaaa');
  CheckWrap('aa-bbbb cccc','aa-bbbb |cccc');
  CheckWrap('aa ''b c d e f'' gg','aa |''b c d e f'' |gg');
  CheckWrap('aaaa|bbbbb ccccc','aaaa|bbbbb |ccccc');
end;


// Checks Trim, TrimLeft and TrimRight of aText with white space around it
procedure CheckTrim(const aText : AnsiString);

const
  Space = #10#9#13'  ';

var
  lAnsi : AnsiString;
  lUnicode,lUnicodeText : UnicodeString;
  lWide,lWideText : WideString;

begin
  lAnsi:=Space+aText+Space;
  AssertTrue('AnsiString Trim',Trim(lAnsi)=aText);
  AssertTrue('AnsiString TrimLeft',TrimLeft(lAnsi)=aText+Space);
  AssertTrue('AnsiString TrimRight',TrimRight(lAnsi)=Space+aText);
  AssertTrue('AnsiString Trim, nothing to trim',Trim(aText)=aText);
  AssertTrue('AnsiString TrimLeft, nothing to trim',TrimLeft(aText)=aText);
  AssertTrue('AnsiString TrimRight, nothing to trim',TrimRight(aText)=aText);
  lUnicodeText:=UnicodeString(aText);
  lUnicode:=UnicodeString(Space)+lUnicodeText+UnicodeString(Space);
  AssertTrue('UnicodeString Trim',Trim(lUnicode)=lUnicodeText);
  AssertTrue('UnicodeString TrimLeft',TrimLeft(lUnicode)=lUnicodeText+UnicodeString(Space));
  AssertTrue('UnicodeString TrimRight',TrimRight(lUnicode)=UnicodeString(Space)+lUnicodeText);
  AssertTrue('UnicodeString Trim, nothing to trim',Trim(lUnicodeText)=lUnicodeText);
  AssertTrue('UnicodeString TrimLeft, nothing to trim',TrimLeft(lUnicodeText)=lUnicodeText);
  AssertTrue('UnicodeString TrimRight, nothing to trim',TrimRight(lUnicodeText)=lUnicodeText);
  lWideText:=WideString(aText);
  lWide:=WideString(Space)+lWideText+WideString(Space);
  AssertTrue('WideString Trim',Trim(lWide)=lWideText);
  AssertTrue('WideString TrimLeft',TrimLeft(lWide)=lWideText+WideString(Space));
  AssertTrue('WideString TrimRight',TrimRight(lWide)=WideString(Space)+lWideText);
  AssertTrue('WideString Trim, nothing to trim',Trim(lWideText)=lWideText);
  AssertTrue('WideString TrimLeft, nothing to trim',TrimLeft(lWideText)=lWideText);
  AssertTrue('WideString TrimRight, nothing to trim',TrimRight(lWideText)=lWideText);
end;


procedure TestTrim;

begin
  CheckTrim('asdfA SDF'#10#9#13'asdfASDF');
  CheckTrim('a'#10#9#13'  asdfA SDF'#10#9#13'asdfASDF'#10#9#13'  A');
end;


procedure TestAdjustLineBreaks;

const
  Breaks : Array[TTextLineBreakStyle] of String = (#10,#13#10,#13);
  Line = 'Entering the Snake Room without feeding the Frog to the Snake will cause the Snake to eat Viola.';

var
  lStyle : TTextLineBreakStyle;
  lName,lBreak : String;

begin
  for lStyle in TTextLineBreakStyle do
    begin
    WriteStr(lName,lStyle);
    lBreak:=Breaks[lStyle];
    AssertEquals(lName+', all kinds of breaks',lBreak+lBreak+Line+lBreak+'b'+lBreak+'c'+lBreak+'d'+lBreak+lBreak,
                 AdjustLineBreaks(#10#13+Line+#13#10'b'#10'c'#13'd'#13#10#10,lStyle));
    AssertEquals(lName+', 1 break',Line+lBreak+Line,AdjustLineBreaks(Line+#13+Line,lStyle));
    end;
end;


{$IFNDEF WINCE}
procedure TestAnsiStrCase;

var
  lText : Array[0..31] of AnsiChar;
  lStart : PAnsiChar;

begin
  lText:='Hello World';
  lStart:=@lText[0];
  AssertTrue('AnsiStrLower returns the text',AnsiStrLower(lStart)=lStart);
  AssertEquals('AnsiStrLower',0,StrComp(lStart,PAnsiChar('hello world')));
  AssertTrue('AnsiStrUpper returns the text',AnsiStrUpper(lStart)=lStart);
  AssertEquals('AnsiStrUpper',0,StrComp(lStart,PAnsiChar('HELLO WORLD')));
  lText[0]:=#0;
  AnsiStrLower(lStart);
  AssertTrue('AnsiStrLower of empty text',lText[0]=#0);
{$IFDEF ANDROID}
  AssertTrue('AnsiStrLower of nil',AnsiStrLower(PAnsiChar(Nil))=Nil);
  AssertTrue('AnsiStrUpper of nil',AnsiStrUpper(PAnsiChar(Nil))=Nil);
{$ENDIF}
end;
{$ENDIF WINCE}


{$IFDEF LINUX}
function setlocale(aCategory : LongInt; aLocale : PAnsiChar) : PAnsiChar; cdecl; external 'c' name 'setlocale';
{$ENDIF}

{$IF SizeOf(Char)=2}
// Checks case conversion and comparison of letters that code page 1252 does not have
procedure CheckUnicodeText;

const
  CyrLower = WideChar($0436);
  CyrUpper = WideChar($0416);
  GreekLower = WideChar($03B4);
  GreekUpper = WideChar($0394);
  Katakana = WideChar($30AB);
  Hiragana = WideChar($304B);

begin
  AssertEquals('Uppercase cyrillic',CyrUpper,AnsiUpperCase(CyrLower));
  AssertEquals('Uppercase greek',GreekUpper,AnsiUpperCase(GreekLower));
  AssertEquals('Uppercase katakana',Katakana,AnsiUpperCase(Katakana));
  AssertEquals('Lowercase cyrillic',CyrLower,AnsiLowerCase(CyrUpper));
  AssertEquals('Lowercase greek',GreekLower,AnsiLowerCase(GreekUpper));
  AssertEquals('Lowercase katakana',Katakana,AnsiLowerCase(Katakana));
  AssertTrue('AnsiSameText, cyrillic',AnsiSameText(CyrLower,CyrUpper));
  AssertTrue('AnsiSameText, greek',AnsiSameText(GreekLower,GreekUpper));
  AssertFalse('AnsiSameText, cyrillic and greek',AnsiSameText(CyrLower,GreekLower));
  AssertFalse('AnsiSameText, katakana and hiragana',AnsiSameText(Katakana,Hiragana));
  AssertTrue('AnsiCompareText, cyrillic and greek',AnsiCompareText(CyrLower,GreekLower)<>0);
  AssertTrue('AnsiCompareText, katakana and hiragana',AnsiCompareText(Katakana,Hiragana)<>0);
  AssertFalse('AnsiSameStr, cyrillic',AnsiSameStr(CyrLower,CyrUpper));
  AssertFalse('AnsiSameStr, greek',AnsiSameStr(GreekLower,GreekUpper));
  AssertFalse('AnsiSameStr, cyrillic and greek',AnsiSameStr(CyrLower,GreekLower));
  AssertFalse('AnsiSameStr, katakana and hiragana',AnsiSameStr(Katakana,Hiragana));
  AssertTrue('AnsiCompareStr, cyrillic and greek',AnsiCompareStr(CyrLower,GreekLower)<>0);
  AssertTrue('AnsiCompareStr, katakana and hiragana',AnsiCompareStr(Katakana,Hiragana)<>0);
  AssertTrue('AnsiSameStr, same katakana',AnsiSameStr(Katakana,Katakana));
  AssertEquals('AnsiCompareStr, same cyrillic',0,AnsiCompareStr(CyrLower,CyrLower));
end;
{$ENDIF}


procedure TestAnsiText;

{$IFDEF LINUX}
const
  LC_ALL = 6;

var
  lLocale : AnsiString;
{$ENDIF}

begin
{$IFDEF LINUX}
  lLocale:=setlocale(LC_ALL,Nil);
  if setlocale(LC_ALL,'C.UTF-8')=Nil then
    IgnoreExit('Locale C.UTF-8 is not available');
  try
{$ENDIF}
    AssertEquals('AnsiUpperCase','TRUE',AnsiUpperCase('True'));
    AssertEquals('AnsiLowerCase','true',AnsiLowerCase('True'));
    AssertTrue('AnsiSameText',AnsiSameText('TRUE','true'));
    AssertEquals('AnsiCompareText',0,AnsiCompareText('TRUE','true'));
    AssertFalse('AnsiSameStr',AnsiSameStr('TRUE','true'));
    AssertTrue('AnsiCompareStr',AnsiCompareStr('abc','abd')<0);
{$IF SizeOf(Char)=2}
    SetMultiByteConversionCodePage(1252);
    CheckUnicodeText;
{$ENDIF}
{$IFDEF LINUX}
  finally
    setlocale(LC_ALL,PAnsiChar(lLocale));
  end;
{$ENDIF}
end;


// Checks the number of bytes StrNextChar skips
procedure CheckNextChar(const aName : String; const aText : RawByteString; aExpected : Integer);

begin
  AssertTrue('StrNextChar, '+aName,StrNextChar(PAnsiChar(aText))-PAnsiChar(aText)=aExpected);
end;


procedure TestStrNextChar;

begin
  CheckNextChar('letter','abc',1);
  CheckNextChar('end','',0);
  AssertNull('StrNextChar, nil',StrNextChar(PAnsiChar(Nil)));
  AssertNull('AnsiLastChar, empty AnsiString',AnsiLastChar(AnsiString('')));
  AssertNull('AnsiLastChar, empty UnicodeString',AnsiLastChar(UnicodeString('')));
  AssertNull('AnsiStrLastChar, nil',AnsiStrLastChar(Nil));
  AssertNull('AnsiStrLastChar, empty text',AnsiStrLastChar(#0));
  AssertTrue('AnsiLastChar, AnsiString',AnsiLastChar(AnsiString('ab'))^='b');
  AssertTrue('AnsiLastChar, UnicodeString',AnsiLastChar(UnicodeString('ab'))^='b');
{$IFDEF UNIX}
  if DefaultSystemCodePage=CP_UTF8 then
    begin
    CheckNextChar('two bytes',#$C3#$A4'b',2);
    CheckNextChar('three bytes',#$E2#$82#$AC'b',3);
    CheckNextChar('four bytes',#$F0#$9F#$98#$80'b',4);
    CheckNextChar('invalid byte',#$A4'b',1);
    CheckNextChar('incomplete, end',#$C3,1);
    CheckNextChar('incomplete, letter',#$C3'b',1);
    end;
{$ENDIF}
end;


// Checks the number of code units StrNextChar skips
procedure CheckNextWideChar(const aName : String; const aText : Array of Word; aExpected : Integer);

var
  lText : PWideChar;

begin
  lText:=PWideChar(@aText[0]);
  AssertTrue('PWideChar StrNextChar, '+aName,StrNextChar(lText)-lText=aExpected);
end;


procedure TestStrWideChar;

const
  Text : Array[0..6] of WideChar = ('a','b','c','a','b','c',#0);

var
  lText : PWideChar;

begin
  CheckNextWideChar('letter',[Ord('a'),Ord('b'),0],1);
  CheckNextWideChar('end',[0,Ord('b'),0],0);
  CheckNextWideChar('surrogate pair',[$D83D,$DE00,Ord('x'),0],2);
  CheckNextWideChar('first half and a letter',[$D83D,Ord('a'),Ord('x'),0],1);
  CheckNextWideChar('first half at the end',[$D83D,0,Ord('x'),0],1);
  CheckNextWideChar('last pair',[$DBFF,$DFFF,Ord('x'),0],2);
  CheckNextWideChar('no pair, below',[$D7FF,$DC00,0],1);
  CheckNextWideChar('no pair, above',[$D800,$E000,0],1);
  CheckNextWideChar('second half',[$DE00,Ord('a'),Ord('x'),0],1);
  AssertNull('PWideChar StrNextChar, nil',StrNextChar(PWideChar(Nil)));
  lText:=PWideChar(@Text[0]);
  AssertTrue('AnsiStrScan',AnsiStrScan(lText,WideChar('c'))=lText+2);
  AssertTrue('AnsiStrScan, end',AnsiStrScan(lText,WideChar(#0))=lText+6);
  AssertNull('AnsiStrScan, no match',AnsiStrScan(lText,WideChar('x')));
  AssertTrue('AnsiStrRScan',AnsiStrRScan(lText,WideChar('c'))=lText+5);
  lText:=WideStrAlloc(1);
  lText^:='a';
  AssertTrue('StrBufSize of WideStrAlloc',StrBufSize(lText)=2);
  StrDispose(lText);
end;


begin
  SysUtilsTest('Trim',@TestTrim);
  SysUtilsTest('AdjustLineBreaks',@TestAdjustLineBreaks);
{$IFNDEF WINCE}
  SysUtilsTest('AnsiStrCase',@TestAnsiStrCase);
{$ENDIF}
  SysUtilsTest('AnsiText',@TestAnsiText);
  SysUtilsTest('StrNextChar',@TestStrNextChar);
  SysUtilsTest('StrWideChar',@TestStrWideChar);
  SysUtilsTest('CompareNullChar',@TestCompareNullChar);
  SysUtilsTest('CompareCompareStr',@TestCompareStr);
  SysUtilsTest('CompareCase',@TestCompareCase);
  SysUtilsTest('StrCopy',@TestStrCopy);
  SysUtilsTest('StringReplaceCount',@TestReplaceCount);
  SysUtilsTest('WrapText',@TestWrapText);
end.
