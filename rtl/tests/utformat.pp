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
  System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, utrtl;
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


begin
  SysutilsTest('format',@testformat);
  SysutilsTest('Format.Arguments',@TestFormatArguments);
  SysutilsTest('Format.Width',@TestFormatWidth);
  SysutilsTest('Format.Hex',@TestFormatHex);
  SysutilsTest('Format.Floats',@TestFormatFloats);
end.
