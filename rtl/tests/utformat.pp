unit utformat;
{$mode objfpc}{$h+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils;
{$ENDIF FPC_DOTTEDUNITS}

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.PUnit, utrtl, utsettings;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, utrtl, utsettings;
{$ENDIF FPC_DOTTEDUNITS}

type
  TVarRecArray = Array[0..1] of TVarRec;

function testformat : TTestString;

begin
  Result:='';
  if not AssertEquals('Test 1','>         def<', format('>%1:*s<',[0, 12,'def',-15])) then exit;
  if not AssertEquals('Test 2','>         abc< >       def<',format('>%1:*s< >%*s<', [0, 12, 'abc', 10, 'def'])) then exit;
  if not AssertEquals('Test 3','>       abc< >   def<',format('>%1:*.*s< >%*.*s<', [0, 10,10,'abc', 6,6,'def'])) then exit;
end;


// Formats aArgs with both Format and FmtStr
procedure CheckArgs(const aFmt : String; aArgs : Array of const; const aExpected : String);

var
  lResult : String;

begin
  AssertEquals('tw2046: Format with open array argument',aExpected,Format(aFmt,aArgs));
  FmtStr(lResult,aFmt,aArgs);
  AssertEquals('tw2046: FmtStr with open array argument',aExpected,lResult);
end;


procedure TestFormatArguments;

var
  lArgs : TVarRecArray;
  lSize : SizeUInt;
  lQWord : QWord;

begin
  lArgs:=Default(TVarRecArray);
  AssertEquals('tw1286: Array of TVarRec','',Format('',lArgs));
  AssertEquals('tw2046: Uppercase specifier','a number 12345',Format('a number %D',[12345]));
  CheckArgs('a number %D-%D%S',[3333,45,' test string'],'a number 3333-45 test string');
  AssertTrue('tw3697: WideFormat',WideFormat('Test %s',['string'])=WideString('Test string'));
  lSize:=1111;
  AssertEquals('tw4489: SizeUInt','pid=1111',Format('pid=%d',[lSize]));
  lQWord:=11111111;
  AssertEquals('tw4489: QWord','pid=11111111',Format('pid=%d',[lQWord]));
end;


procedure TestFormatWidth;

var
  lText : String;

begin
  lText:='Hello';
  AssertEquals('tw2214: Zero before the width is ignored','1  2  3.  4',Format('%d %02d %02d.%03d',[Int64(1),Int64(2),Int64(3),Int64(4)]));
  AssertEquals('tw7276: Integer as width','Hello',Format('%*s',[Integer(5),lText]));
  AssertEquals('tw7276: SizeInt as width','Hello',Format('%*s',[Length(lText),lText]));
  AssertEquals('tw7276: QWord as width','Hello',Format('%*s',[QWord(5),lText]));
end;


procedure TestFormatHex;

begin
  AssertEquals('tw3477: 6 digits','666666',Format('%x',[$666666]));
  AssertEquals('tw3477: 7 digits','6666666',Format('%x',[$6666666]));
  AssertEquals('tw3477: 8 digits','66666666',Format('%x',[$66666666]));
  AssertEquals('tw3477: 9 digits','666666666',Format('%x',[$666666666]));
  AssertEquals('tw3477: 10 digits','6666666666',Format('%x',[$6666666666]));
  AssertEquals('tw3478: 7 times F','FFFFFFF',Format('%x',[$FFFFFFF]));
  AssertEquals('tw3478: 8 times F','FFFFFFFF',Format('%x',[$FFFFFFFF]));
  AssertEquals('tw3478: 9 times F','FFFFFFFFF',Format('%x',[$FFFFFFFFF]));
  AssertEquals('tw3478: 7 times 9','9999999',Format('%x',[$9999999]));
  AssertEquals('tw3478: 8 times 9','99999999',Format('%x',[$99999999]));
  AssertEquals('tw3478: 9 times 9','999999999',Format('%x',[$999999999]));
end;


procedure TestFormatFloats;

const
  Texts : Array[0..1] of String = ('209.98','9.94');
  Expected : Array[0..1,0..4] of String = (
    ('210','210.0','209.98','209.980','209.9800'),
    ('10','9.9','9.94','9.940','9.9400'));

var
  lValue : Double;
  lCurrency : Currency;
  lFormat : String;
  lCode,I,J : Integer;

begin
  DefaultFormatSettings.DecimalSeparator:='.';
  lValue:=0.099991;
  AssertEquals('tw8434: 2 decimals',' 0.10',Format('%5.2f',[lValue]));
  AssertEquals('tw8434: 3 decimals',' 0.100',Format('%6.3f',[lValue]));
  AssertEquals('tw7637: Default precision of %e',{$IFDEF FPC_HAS_TYPE_EXTENDED}'1.7200000000000000E+000'{$ELSE}'1.72000000000000E+000'{$ENDIF},Format('%e',[1.72]));
  lCurrency:=12.53;
  AssertEquals('tw4215: Currency as number','12.53',Format('%n',[lCurrency]));
  for I:=0 to 1 do
    begin
    Val(Texts[I],lCurrency,lCode);
    AssertEquals('tw21449: Val of '+Texts[I],0,lCode);
    for J:=0 to 4 do
      begin
      lFormat:='%1.'+IntToStr(J)+'f';
      AssertEquals('tw21449: Currency '+Texts[I]+' as '+lFormat,Expected[I,J],Format(lFormat,[lCurrency]));
      end;
    end;
end;


// Counts two columns for every UTF-16 code unit
function DoubleWidth(const aText : UnicodeString; aMaxWidth : SizeInt; out aWidth : SizeInt) : SizeInt;

begin
  Result:=Length(aText);
  if (aMaxWidth>=0) and (Result>aMaxWidth div 2) then
    Result:=aMaxWidth div 2;
  aWidth:=2*Result;
end;


// Compares 2 UnicodeStrings
procedure CheckUnicode(const aName : String; const aExpected,aActual : UnicodeString);

begin
  AssertEquals('Display width, '+aName,aExpected,aActual);
end;


procedure TestFormatDisplayWidth;

const
  EAcute = UnicodeString(#$00E9);
  Face = UnicodeString(#$D83D#$DE00);

var
  lOld : TStringDisplayWidthFunc;
  lMixed : UnicodeString;

begin
  lMixed:='a'+Face+'b';
  CheckUnicode('pad','[    '+EAcute+']',UnicodeFormat('[%5t]',[EAcute]));
  CheckUnicode('pad surrogate pair','[  '+Face+']',UnicodeFormat('[%3t]',[Face]));
  CheckUnicode('left align','['+Face+'   ]',UnicodeFormat('[%-4t]',[Face]));
  CheckUnicode('truncate','[a'+Face+']',UnicodeFormat('[%.2t]',[lMixed]));
  CheckUnicode('truncate after surrogate pair','['+Face+']',UnicodeFormat('[%.1t]',[Face+'x']));
  CheckUnicode('pad and truncate','[   a'+Face+']',UnicodeFormat('[%5.2t]',[lMixed]));
  CheckUnicode('width as argument','[    ab]',UnicodeFormat('[%*t]',[6,'ab']));
  CheckUnicode('argument index','[yx]',UnicodeFormat('[%1:t%0:t]',['x','y']));
  CheckUnicode('longer than width','[abcde]',UnicodeFormat('[%3t]',['abcde']));
  CheckUnicode('empty','[]',UnicodeFormat('[%t]',['']));
  CheckUnicode('%s','[   '+Face+']',UnicodeFormat('[%5s]',[Face]));
  CheckUnicode('WideFormat','[  '+Face+']',WideFormat('[%3t]',[WideString(Face)]));
  lOld:=StringDisplayWidthFunc;
  try
    StringDisplayWidthFunc:=@DoubleWidth;
    CheckUnicode('pad with callback','[ ab]',UnicodeFormat('[%5t]',['ab']));
    CheckUnicode('truncate with callback','[a]',UnicodeFormat('[%.3t]',['abc']));
    CheckUnicode('%s with callback','[   ab]',UnicodeFormat('[%5s]',['ab']));
    StringDisplayWidthFunc:=Nil;
    CheckUnicode('pad without callback','[  '+Face+']',UnicodeFormat('[%3t]',[Face]));
    CheckUnicode('truncate without callback','['+Face+']',UnicodeFormat('[%.1t]',[Face+'x']));
  finally
    StringDisplayWidthFunc:=lOld;
  end;
end;


{$IF SizeOf(Char)=1}
procedure TestFormatDisplayWidthUTF8;

const
  E1 = #$C3#$A9;

var
  lRaw : RawByteString;
  lText : UTF8String;
  lOld : TStringDisplayWidthFunc;

begin
  DefaultSystemCodePage:=CP_UTF8;
  lRaw:=E1+E1;
  SetCodePage(lRaw,CP_UTF8,False);
  lText:=lRaw;
  AssertTrue('Pad',CompareStr(Format('[%4t]',[lText]),'[  '+E1+E1+']')=0);
  AssertTrue('Truncate',CompareStr(Format('[%.1t]',[lText]),'['+E1+']')=0);
  AssertTrue('Left align',CompareStr(Format('[%-3t|%2t]',[E1,lText]),'['+E1+'  |'+E1+E1+']')=0);
  AssertTrue('%s counts bytes',CompareStr(Format('[%4s]',[lText]),'['+E1+E1+']')=0);
  lOld:=StringDisplayWidthFunc;
  try
    StringDisplayWidthFunc:=Nil;
    AssertTrue('Truncate without callback',CompareStr(Format('[%.1t]',[lText]),'['+E1+']')=0);
  finally
    StringDisplayWidthFunc:=lOld;
  end;
end;
{$ENDIF}


begin
  SysutilsTest('FormatDisplayWidth',@TestFormatDisplayWidth);
{$IF SizeOf(Char)=1}
  SysutilsTest('FormatDisplayWidthUTF8',@TestFormatDisplayWidthUTF8);
{$ENDIF}
  SysutilsTest('format',@testformat);
  SysutilsTest('FormatArguments',@TestFormatArguments);
  SysutilsTest('FormatWidth',@TestFormatWidth);
  SysutilsTest('FormatHex',@TestFormatHex);
  SysutilsTest('FormatFloats',@TestFormatFloats);
end.
