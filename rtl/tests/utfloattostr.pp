unit utfloattostr;

{$mode objfpc}
{$h+}
{$optimization nofastmath}
interface

{ Test for FloatToStr and CurrToStr functions. }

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
  System.Math, System.PUnit, utrtl, utsettings;
{$ELSE FPC_DOTTEDUNITS}
uses
  Math, punit, utrtl, utsettings;
{$ENDIF FPC_DOTTEDUNITS}

const
  MaxCurrency : currency = 922337203685477.5807;
  MinCurrency : currency = -922337203685477.5807;

var
  ErrCount: longint;

Function CheckVal(nr,step,cycle : Integer; f: Extended) : Boolean;
var
  s,v1,v2,tn: string;
  f1: Extended;

begin
  TN:='Cycle nr '+intToStr(Nr)+' step :'+INtToStr(Step)+' cycle : '+IntToStr(Cycle)+' : ';
  Result:=True;
  s := FloatToStr(f);
  f1 := StrToFloat(s);
  if (f<>f1) and (Abs(f-f1)/Abs(f) > 6e-15) then
    begin
    Str(Abs(f-f1)/Abs(f),v1);
    Str(f,V2);
    Fail(TN+'Error (Double):'+V1+ ' Input:'+V2+' Output:'+s);
    Exit(False);
    end;
  f := Single(f);
  s := FloatToStr(Single(f));
  f1 := StrToFloat(s);
  if (f<>f1) and (Abs(f-f1)/Abs(f) > 6e-10) then
    begin
    Str(Abs(f-f1)/Abs(f),v1);
    Str(f,V2);
    Fail(TN+'Error (Single):'+V1+ ' Input:'+v2+' Output:'+s);
    Exit(False);
    end;
end;

Function Cycle(nr,step : Integer; f: Extended) : Boolean;

var
  i: Integer;
begin
  Result:=True;
  for i := 1 to 50 do
    begin
    if not CheckVal(nr,step,i,f) then exit(False);
    if not CheckVal(nr,step,i,-f) then exit(False);
    f := f/10;
    end;
end;

Function CycleInc(Nr : Integer; f, increment: Extended) : Boolean;

var
  i: Integer;
begin
  Result:=True;
  if not Cycle(NR,-1,f) then Exit(False);
  for i := 0 to 30 do
    begin
    if not Cycle(Nr,I,f+increment) then exit(False);
    if not Cycle(Nr,I,f-increment) then exit(False);
    increment := increment/10;
    end;
end;

Function CheckResult(Nr : Integer; const s, ref: string) : Boolean;
begin
  Result:=AssertEquals('Test '+IntToStr(Nr),Ref,S);
end;

Function TestFloatToStr : TTestString;

var
  e: extended;
  d: double;
  s: single;
  c: currency;
  i: Integer;
  tests: array [0..4] of Double = (123456789123456789., 1e20, 1.6e20, 5e20, 9e20);
  CS,DSep,TSep : String;

begin
  Result:='';
  DSep:=DefaultFormatSettings.DecimalSeparator;
  TSep:=DefaultFormatSettings.ThousandSeparator;
  e:=1234567890123.4;
  d:=12345.12345;
  s:=12345.12;
  c:=12345.1234;
  if not CheckResult(1,FloatToStrF(e,ffExponent,15,1), '1'+DSep+'23456789012340E+12') then exit;
  If not CheckResult(2,FloatToStrF(d,ffExponent,11,0), '1'+DSep+'2345123450E+4') then exit;
  If not CheckResult(3,FloatToStrF(s,ffExponent,8,0), '1'+DSep+'2345120E+4') then exit;
  If not CheckResult(4,FloatToStrF(s,ffExponent,8,7), '1'+DSep+'2345120E+0004') then exit;
  If not CheckResult(5,FloatToStrF(e,ffExponent,8,3), '1'+DSep+'2345679E+012') then exit;
  If not CheckResult(6,FloatToStrF(c,ffExponent,10,0), '1'+DSep+'234512340E+4') then exit;
  If not CheckResult(7,FloatToStrF(c,ffExponent,11,2), '1'+DSep+'2345123400E+04') then exit;
  If not CheckResult(8,FloatToStrF(c,ffExponent,10,4), '1'+DSep+'234512340E+0004') then exit;
  If not CheckResult(9,FloatToStrF(-12345.12345,ffExponent,11,0), '-1'+DSep+'2345123450E+4') then exit;
  If not CheckResult(10,FloatToStrF(-0.00000123,ffGeneral,15,0), '-1'+DSep+'23E-6') then exit;
  If not CheckResult(11,FloatToStrF(-12345.12345,ffGeneral,7,0), '-12345'+DSep+'12') then exit;
  If not CheckResult(12,CurrToStr(-12345.1234), '-12345'+DSep+'1234') then exit;
  If not CheckResult(13,CurrToStr(MaxCurrency), '922337203685477'+DSep+'5807') then exit;
  If not CheckResult(14,CurrToStr(MinCurrency), '-922337203685477'+DSep+'5807') then exit;
  DefaultFormatSettings.NegCurrFormat:=8;
  CS:=DefaultFormatSettings.CurrencyString;
  If not CheckResult(15,FloatToStrF(-12345.1234,ffCurrency,19,4), '-12' + TSep + '345'+DSep+'1234 ' + CS) then exit;
  If not CheckResult(16,FloatToStrF(MinCurrency,ffCurrency,19,4), '-922' + TSep + '337' + TSep + '203' + Tsep + '685' + Tsep + '477'+DSep+'5807 ' + CS) then exit;
  for i := 0 to High(tests) do
    begin
    e := tests[i];
    if not CycleInc(I*10+1,e,1e20) then exit;
    if not CycleInc(I*10+2,e,9e20) then exit;
    if not CycleInc(I*10+3,e,e) then exit;
    if not CycleInc(I*10+3,e,e/2) then exit;
    if not CycleInc(I*10+3,e,e/3) then exit;
    end;
end;

Function TestFormatFloat : TTestString;

Var
  CT : Integer;

  Function Check(aCount : Integer; AExpected,AActual : String): Boolean;

  begin
    Result:=AssertEquals('Check '+IntToStr(aCount),AExpected,AActual);
    CT:=aCount;
  end;


  function TestIt(CR : Extended; Fmt,Expected : String) : Boolean;

  begin
    Result:=Check(CT+1,Expected,FormatFloat(Fmt,CR));
  end;

begin
  Result:='';
  DefaultFormatSettings.ThousandSeparator:=',';
  DefaultFormatSettings.DecimalSeparator:='.';

  if not Check(1,'1.23',FormatFloat('#.##',1.23)) then exit;
  If not Check(3,'1.23',FormatFloat('0.##',1.23)) then exit;
  If not Check(5,'1.23',FormatFloat('#.0#',1.23)) then exit;
  If not Check(7,'1.2',FormatFloat('#.0#',1.2)) then exit;
  If not Check(9,'1.23',FormatFloat('0.0#',1.23)) then exit;
  If not Check(11,'1.23',FormatFloat('0.00',1.23)) then exit;
  If not Check(11,'001.23',FormatFloat('000.00',1.23)) then exit;
  If not Check(13,'1.20',FormatFloat('0.00',1.2)) then exit;

  If not Check(14,'1235',FormatFloat('#####',1234.567)) then exit;
  If not Check(15,'01235',FormatFloat('00000',1234.567)) then exit;
  If not Check(16,'1235',FormatFloat('0',1234.567)) then exit;
  If not Check(17,'1,235',FormatFloat('#,##0',1234.567)) then exit;
  If not Check(18,'1,235',FormatFloat(',0',1234.567)) then exit;
  // Include the decimal value
  If not Check(19,'1234.567',FormatFloat('0.####', 1234.567)) then exit;
  If not Check(20,'1234.5670',FormatFloat('0.0000', 1234.567)) then exit;
  // IsScientific format
  If not Check(22,'1.2345670E+03',FormatFloat('0.0000000E+00', 1234.567)) then exit;
  If not Check(23,'1.2345670E03',FormatFloat('0.0000000E-00', 1234.567)) then exit;
  If not Check(24,'1.234567E3',FormatFloat('#.#######E-##', 1234.567)) then exit;

  // Include freeform text
  If not Check(25,'Value = 1234.6',FormatFloat('"Value = "0.0', 1234.567)) then exit;

  // Different formatting for negative numbers
  If not Check(26,'-1234.6',FormatFloat('0.0', -1234.567)) then exit;
  If not Check(27,'1234.6 DB',FormatFloat('0.0 "CR";0.0 "DB"', -1234.567)) then exit;
  If not Check(28,'1234.6 CR',FormatFloat('0.0 "CR";0.0 "DB"',  1234.567)) then exit;

  // Different format for zero value
  If not Check(29,'0.0',FormatFloat('0.0', 0.0)) then exit;
  If not Check(30,'Nothing',FormatFloat('0.0;-0.0;"Nothing"', 0.0)) then exit;
  If not Check(-30,'Nothing',formatfloat('0.0;-0.0;"Nothing"', 0.0)) then exit;
  // Thousand separators
  // bug 30950
  If not Check(31,'449,888.06',FormatFloat('#,###,##0.00', 449888.06)) then exit;
  // Bug  29781
  If not Check(32,'2,222.00',FormatFloat('###,##0.00', 2222.0)) then exit;
  // tw10519
  if not check(33, '5.22480E+0004', FormatFloat('0.00000E+0000',52247.9532745)) then exit;
  // tw11711
  if not check(34,'-001.000',formatFloat('000.000',-1)) then exit;
  // tw13552
  DefaultFormatSettings.ThousandSeparator:=#0;
  if not Check(35,'1000.00',formatfloat('#,0.00',1000.0)) then exit;
  DefaultFormatSettings.ThousandSeparator:=',';
  // tw15308
  if not Check(36,'1.0500E+002',formatFloat('0.0000E+000', 1.05e2)) then exit;
  if not Check(37,'1.0600E+002',formatFloat('0.0000E+000', 1.06e2)) then exit;
  // tw 12385
  If not Testit(1234.567,'00000000.00','00001234.57') then exit;
  If not Testit(-1234.567,'00000000.00','-00001234.57') then exit;
  If not Testit(-1234.567,'000.00','-1234.57') then exit;
  If not Testit(-1,'000.000','-001.000') then exit;
  If not Testit(-80,'#,##0.00','-80.00') then exit;
  If not Testit(-140,'#,##0.00','-140.00') then exit;
  If not Testit(140,'#,##0.00','140.00') then exit;
  If not Testit(80,'#,##0.00','80.00') then exit;
  If not Testit(-2.45,'#,##0.00','-2.45') then exit;
  If not Testit(-1400,'#,##0.00','-1,400.00') then exit;
  If not Testit(-1400,'##,##0.00','-1,400.00') then exit;
  // tw9384
  if not TestIt(12,'#.#######E-0','1.2E1') then exit;
  // tw22290
  if not TestIt(-1,'0e','-1e') then exit;
  // tw32868
  if not AssertEquals('Check NaN','NaN',FormatFloat('0.#',NaN)) then exit;
  // tw13076
  if not TestIt(-10,'###,###,##0.00','-10.00') then exit;
end;


// Returns the default settings, with . as decimal and , as thousand separator
function PointSettings : TFormatSettings;

begin
  Result:=DefaultFormatSettings;
  Result.DecimalSeparator:='.';
  Result.ThousandSeparator:=',';
end;


procedure TestFormatCurr;

type
  TCurrCase = record
    Value : Currency;
    Fmt : String;
    Expected : String;
  end;

const
  Cases : Array[0..11] of TCurrCase = (
    (Value: 922337203685477.5807; Fmt: '0.0000'; Expected: '922337203685477.5807'),
    (Value: -922337203685477.5808; Fmt: '0.0000'; Expected: '-922337203685477.5808'),
    (Value: -922337203685477.5807; Fmt: '0.0000'; Expected: '-922337203685477.5807'),
    (Value: 922337203685477.5806; Fmt: '0.0000'; Expected: '922337203685477.5806'),
    (Value: 922337203685477.5807; Fmt: '#,##0.0000'; Expected: '922,337,203,685,477.5807'),
    (Value: -922337203685477.5808; Fmt: '#,##0.0000'; Expected: '-922,337,203,685,477.5808'),
    (Value: 922337203685477.5807; Fmt: '0.####'; Expected: '922337203685477.5807'),
    (Value: 922337203685477.5807; Fmt: '0.00'; Expected: '922337203685477.58'),
    (Value: -922337203685477.5808; Fmt: '0.000'; Expected: '-922337203685477.581'),
    (Value: 1.5; Fmt: '0.0000'; Expected: '1.5000'),
    (Value: 1.5; Fmt: '0.####'; Expected: '1.5'),
    (Value: -0.0001; Fmt: '0.0000'; Expected: '-0.0001')
  );

var
  I : Integer;

begin
  for I:=Low(Cases) to High(Cases) do
    AssertEquals('tw40939: Case '+IntToStr(I)+', format '+Cases[I].Fmt,Cases[I].Expected,FormatCurr(Cases[I].Fmt,Cases[I].Value,PointSettings));
end;


// Returns the digits in aRec up to the terminating #0
function GetDigits(const aRec : TFloatRec) : String;

var
  I : Integer;

begin
  Result:='';
  I:=Low(aRec.Digits);
  while (I<=High(aRec.Digits)) and (aRec.Digits[I]<>#0) do
    begin
    Result:=Result+Char(aRec.Digits[I]);
    Inc(I);
    end;
end;


procedure TestFloatToDecimal;

type
  TGuardedFloatRec = packed record
    Rec : TFloatRec;
    Guard : Array[0..3] of Byte;
  end;

var
  lGuarded : TGuardedFloatRec;
  lValue : Extended;
  lCurrency : Currency;

begin
  lGuarded:=Default(TGuardedFloatRec);
  FillChar(lGuarded.Guard,SizeOf(lGuarded.Guard),$AA);
  lValue:=1.5;
  FloatToDecimal(lGuarded.Rec,lValue,fvExtended,19,20);
  AssertEquals('tw40939: Byte after TFloatRec for 1.5',$AA,lGuarded.Guard[0]);
  AssertEquals('tw40939: Digits of 1.5','15',GetDigits(lGuarded.Rec));
  lValue:=2/3;
  FloatToDecimal(lGuarded.Rec,lValue,fvExtended,19,20);
  AssertEquals('tw40939: Byte after TFloatRec for 2/3',$AA,lGuarded.Guard[0]);
  lCurrency:=922337203685477.5807;
  FloatToDecimal(lGuarded.Rec,lCurrency,fvCurrency,19,4);
  AssertEquals('tw40939: Byte after TFloatRec for MaxCurrency',$AA,lGuarded.Guard[0]);
  AssertEquals('tw40939: Digits of MaxCurrency','9223372036854775807',GetDigits(lGuarded.Rec));
  AssertEquals('tw40939: Exponent of MaxCurrency',15,lGuarded.Rec.Exponent);
  lValue:=Infinity;
  FloatToDecimal(lGuarded.Rec,lValue,fvExtended,15,15);
  AssertEquals('tw14143: Exponent of Infinity',32767,lGuarded.Rec.Exponent);
  AssertFalse('tw14143: Infinity is negative',lGuarded.Rec.Negative);
  AssertEquals('tw14143: Digits of Infinity','',GetDigits(lGuarded.Rec));
  lValue:=NegInfinity;
  FloatToDecimal(lGuarded.Rec,lValue,fvExtended,15,15);
  AssertEquals('tw14143: Exponent of -Infinity',32767,lGuarded.Rec.Exponent);
  AssertTrue('tw14143: -Infinity is negative',lGuarded.Rec.Negative);
  AssertEquals('tw14143: Digits of -Infinity','',GetDigits(lGuarded.Rec));
  lValue:=NaN;
  FloatToDecimal(lGuarded.Rec,lValue,fvExtended,15,15);
  AssertEquals('tw14143: Exponent of NaN',-32768,lGuarded.Rec.Exponent);
  AssertEquals('tw14143: Digits of NaN','',GetDigits(lGuarded.Rec));
end;


// Checks the exponent and digits of aValue and -aValue for all numbers of decimals
procedure CheckDecimal(aValue : Double; aPrecision,aExponent : Integer; const aDigits : String);

const
  Decimals : Array[1..6] of Integer = (0,5,15,25,50,60);

var
  lRec : TFloatRec;
  lExtended : Extended;
  lName : String;
  I,lSign : Integer;

begin
  for I:=1 to 6 do
    for lSign:=0 to 1 do
      begin
      lExtended:=aValue*(1-2*lSign);
      FloatToDecimal(lRec,lExtended,aPrecision,Decimals[I]);
      lName:='tw7756: '+FloatToStr(lExtended)+', precision '+IntToStr(aPrecision)+', decimals '+IntToStr(Decimals[I]);
      AssertEquals(lName+': exponent',aExponent,lRec.Exponent);
      AssertEquals(lName+': digits',aDigits,GetDigits(lRec));
      AssertEquals(lName+': negative',(lSign=1) and (aValue<>0),lRec.Negative);
      end;
end;


procedure TestFloatToDecimalPrecision;

const
{$IFDEF FPC_HAS_TYPE_EXTENDED}
  Digits11 = '1099999999999999966';
  Digits55 = '5499999999999999832';
  DigitsPi = '3141592653589793116';
{$ELSE}
  Digits11 = '11';
  Digits55 = '54999999999999998';
  DigitsPi = '31415926535897931';
{$ENDIF}
  PiDecimals : Array[1..6] of Integer = (0,5,15,25,50,60);
  PiDigits : Array[0..1,1..6] of String = (
    ('3','314159','314159265358979','314159265358979','314159265358979','314159265358979'),
    ('3','314159','3141592653589793',DigitsPi,DigitsPi,DigitsPi));

var
  lRec : TFloatRec;
  lPi : Double;
  lExtended : Extended;
  lNegative : Boolean;
  lName : String;
  I,J : Integer;

begin
  CheckDecimal(1.1E256,0,257,'');
  CheckDecimal(5.5E256,0,258,'1');
  CheckDecimal(Pi,0,1,'');
  CheckDecimal(9057,0,5,'1');
  CheckDecimal(9194,0,5,'1');
  CheckDecimal(9059,0,5,'1');
  CheckDecimal(1.1E256,15,257,'11');
  CheckDecimal(5.5E256,15,257,'55');
  CheckDecimal(9057,15,4,'9057');
  CheckDecimal(9194,15,4,'9194');
  CheckDecimal(9059,15,4,'9059');
  CheckDecimal(1.1E256,50,257,Digits11);
  CheckDecimal(5.5E256,50,257,Digits55);
  CheckDecimal(9057,50,4,'9057');
  CheckDecimal(9194,50,4,'9194');
  CheckDecimal(9059,50,4,'9059');
  for I:=0 to 2 do
    begin
    CheckDecimal(1.1E-256,I*25,-255,'');
    CheckDecimal(5.5E-256,I*25,-255,'');
    CheckDecimal(0,I*25,0,'');
    end;
  lPi:=Pi;
  lExtended:=lPi;
  for I:=0 to 1 do
    for J:=1 to 6 do
      for lNegative:=False to True do
        begin
        if lNegative then
          FloatToDecimal(lRec,-lExtended,15+35*I,PiDecimals[J])
        else
          FloatToDecimal(lRec,lExtended,15+35*I,PiDecimals[J]);
        lName:='tw7756: Pi, precision '+IntToStr(15+35*I)+', decimals '+IntToStr(PiDecimals[J]);
        AssertEquals(lName+': digits',PiDigits[I,J],GetDigits(lRec));
        AssertEquals(lName+': exponent',1,lRec.Exponent);
        AssertEquals(lName+': negative',lNegative,lRec.Negative);
        end;
end;


// Checks aValue and -aValue with format ffGeneral
procedure CheckGeneral(aValue : Extended; aPrecision,aDigits : Integer; const aExpected : String);

begin
  AssertEquals('tw16188: Precision '+IntToStr(aPrecision),aExpected,FloatToStrF(aValue,ffGeneral,aPrecision,aDigits));
  AssertEquals('tw16188: Negative, precision '+IntToStr(aPrecision),'-'+aExpected,FloatToStrF(-aValue,ffGeneral,aPrecision,aDigits));
end;


procedure TestFloatToStrFGeneral;

const
  SingleResults : Array[2..8] of String = ('1','1.01','1.01','1.01','1.00999','1.00999','1.00999');

var
  lDouble : Double;
  lSingle : Single;
  I : Integer;

begin
  DefaultFormatSettings.DecimalSeparator:='.';
  lDouble:=1.0000000000001;
  for I:=1 to 13 do
    AssertEquals('tw3708: Precision '+IntToStr(I),'1',FloatToStrF(lDouble,ffGeneral,I,0));
  CheckGeneral(234.56789,4,1,'234.6');
  CheckGeneral(234.56789,5,1,'234.57');
  CheckGeneral(234.56789,6,7,'234.568');
  CheckGeneral(999.9999,4,7,'1000');
  CheckGeneral(1234.56789,4,1,'1235');
  CheckGeneral(1234.56789,5,1,'1234.6');
  CheckGeneral(1234.56789,6,1,'1234.57');
  CheckGeneral(1234.56789,7,1,'1234.568');
  lSingle:=1.00999;
  for I:=2 to 8 do
    AssertEquals('tw24131: Precision '+IntToStr(I),SingleResults[I],FloatToStrF(lSingle,ffGeneral,I,0));
  lDouble:=1e100;
  AssertEquals('tw4520: Big exponent','1E100',FloatToStr(lDouble));
end;


procedure TestFloatToStrFFixed;

var
  lValue : Real;
  lCurrency : Currency;
{$IFDEF FPC_HAS_TYPE_EXTENDED}
  lExtended : Extended;
  lText : String;
{$ENDIF}

begin
  DefaultFormatSettings.DecimalSeparator:='.';
  lCurrency:=StrToCurr('58.195');
  AssertEquals('tw11309: Currency','58.20',FloatToStrF(lCurrency,ffFixed,19,2));
  lValue:=StrToFloat('58.195');
  AssertEquals('tw11309: Real','58.20',FloatToStrF(lValue,ffFixed,19,2));
{$IFDEF FPC_HAS_TYPE_EXTENDED}
  lExtended:=999999999999999999;
  Str(lExtended:25:25,lText);
  AssertEquals('tw23196: Str','999999999999999999.0000000000000000000000000',lText);
  AssertEquals('tw23196: FloatToStrF','999999999999999999',FloatToStrF(lExtended,ffFixed,25,0));
{$ENDIF}
end;


procedure TestNaNToStr;

begin
  AssertEquals('tw19368: First FloatToStr','Nan',FloatToStr(NaN));
  AssertEquals('tw19368: Second FloatToStr','Nan',FloatToStr(NaN));
  DefaultFormatSettings.DecimalSeparator:=',';
  AssertEquals('tw27029: ffExponent of NaN','Nan',FloatToStrF(NaN,ffExponent,15,1));
  AssertTrue('tw27029: Separator with ffExponent',FloatToStrF(1.3,ffExponent,15,1)[2]=',');
end;


{$IFDEF FPC_HAS_TYPE_EXTENDED}
// Checks that aValue written with 21 significant digits reads back unchanged
procedure CheckRoundTrip(const aName : String; aValue : Extended);

var
  lText : String;
  lValue : Extended;

begin
  lText:=FloatToStrF(aValue,ffGeneral,21,0,PointSettings);
  AssertTrue('tw41189: '+aName+' reads back unchanged from '+lText,TryStrToFloat(lText,lValue,PointSettings) and (lValue=aValue));
end;


procedure TestExtendedPrecision;

var
  lSettings : TFormatSettings;
  lThird,lTwoThirds : Extended;
  lRec : TFloatRec;

begin
  lSettings:=PointSettings;
  lThird:=1;
  lThird:=lThird/3;
  lTwoThirds:=2;
  lTwoThirds:=lTwoThirds/3;
  FloatToDecimal(lRec,lThird,50,50);
  AssertTrue('tw41189: Digits end with #0',IndexByte(lRec.Digits,SizeOf(lRec.Digits),0)>=0);
  AssertEquals('tw41189: Digits','3333333333333333333',GetDigits(lRec));
  AssertEquals('tw41189: ffGeneral 21','0.333333333333333333342',FloatToStrF(lThird,ffGeneral,21,0,lSettings));
  AssertEquals('tw41189: ffGeneral 25','0.333333333333333333342',FloatToStrF(lThird,ffGeneral,25,0,lSettings));
  AssertEquals('tw41189: ffGeneral 18','0.333333333333333333',FloatToStrF(lThird,ffGeneral,18,0,lSettings));
  AssertEquals('tw41189: ffGeneral -1','0.33333333333333333',FloatToStrF(lThird,ffGeneral,-1,0,lSettings));
  AssertEquals('tw41189: ffExponent -1','3.3333333333333333E-001',FloatToStrF(lThird,ffExponent,-1,3,lSettings));
  AssertEquals('tw41189: ffExponent 21','3.33333333333333333342E-1',FloatToStrF(lThird,ffExponent,21,0,lSettings));
  AssertEquals('tw41189: FloatToStr','0.333333333333333',FloatToStr(lThird,lSettings));
  AssertEquals('tw41189: FormatFloat 1/3','0.3333333333333333333',FormatFloat('0.0000000000000000000',lThird,lSettings));
  AssertEquals('tw41189: FormatFloat 2/3','0.6666666666666666667',FormatFloat('0.###################',lTwoThirds,lSettings));
  AssertEquals('tw41189: FormatFloat 2 decimals','0.67',FormatFloat('0.00',lTwoThirds,lSettings));
  AssertEquals('tw41189: FormatFloat scientific','6.666666666666666667E-01',FormatFloat('0.000000000000000000E+00',lTwoThirds,lSettings));
  CheckRoundTrip('1/3',lThird);
  CheckRoundTrip('2/3',lTwoThirds);
  CheckRoundTrip('Pi',Pi);
  CheckRoundTrip('MaxValue',Extended.MaxValue);
  CheckRoundTrip('Epsilon',Extended.Epsilon);
end;
{$ENDIF FPC_HAS_TYPE_EXTENDED}


procedure TestDoublePrecision;

var
  lSettings : TFormatSettings;
  lDouble : Double;
  lSingle : Single;

begin
  lSettings:=PointSettings;
  lDouble:=1;
  lDouble:=lDouble/3;
  AssertEquals('tw41189: Double ffGeneral 17','0.33333333333333331',FloatToStrF(lDouble,ffGeneral,17,0,lSettings));
  AssertEquals('tw41189: Double ffGeneral 21','0.33333333333333331',FloatToStrF(lDouble,ffGeneral,21,0,lSettings));
  AssertEquals('tw41189: Double ffExponent 21','3.3333333333333331E-1',FloatToStrF(lDouble,ffExponent,21,0,lSettings));
  AssertEquals('tw41189: Double FloatToStr','0.333333333333333',FloatToStr(lDouble,lSettings));
  lSingle:=0.5;
  AssertEquals('tw41189: Single ffGeneral 21','0.5',FloatToStrF(lSingle,ffGeneral,21,0,lSettings));
end;


procedure TestFormatFloatSections;

type
  TFormatResults = record
    Format : String;
    Results : Array[0..8] of String;
  end;

const
  Values : Array[0..8] of Double = (0,0.00001234,0.123456,1.23456,1123.4567,-0.00001234,-0.123456,-1.23456,-1123.4567);
  Formats : Array[0..13] of TFormatResults = (
    (Format: '0.00'; Results: ('0.00','0.00','0.12','1.23','1123.46','-0.00','-0.12','-1.23','-1123.46')),
    (Format: '.00'; Results: ('.00','.00','.12','1.23','1123.46','-.00','-.12','-1.23','-1123.46')),
    (Format: '0.00000###'; Results: ('0.00000','0.00001234','0.123456','1.23456','1123.45670','-0.00001234','-0.123456','-1.23456','-1123.45670')),
    (Format: '000'; Results: ('000','000','000','001','1123','-000','-000','-001','-1123')),
    (Format: '0.00E+00'; Results: ('0.00E+00','1.23E-05','1.23E-01','1.23E+00','1.12E+03','-1.23E-05','-1.23E-01','-1.23E+00','-1.12E+03')),
    (Format: '0.00E-00'; Results: ('0.00E00','1.23E-05','1.23E-01','1.23E00','1.12E03','-1.23E-05','-1.23E-01','-1.23E00','-1.12E03')),
    (Format: '0.00 EUR'; Results: ('0.00 EUR','0.00 EUR','0.12 EUR','1.23 EUR','1123.46 EUR','-0.00 EUR','-0.12 EUR','-1.23 EUR','-1123.46 EUR')),
    (Format: '0.00 "EUR"'; Results: ('0.00 EUR','0.00 EUR','0.12 EUR','1.23 EUR','1123.46 EUR','-0.00 EUR','-0.12 EUR','-1.23 EUR','-1123.46 EUR')),
    (Format: '0.00"E+00"'; Results: ('0.00E+00','0.00E+00','0.12E+00','1.23E+00','1123.46E+00','-0.00E+00','-0.12E+00','-1.23E+00','-1123.46E+00')),
    (Format: '#,##0.0'; Results: ('0.0','0.0','0.1','1.2','1,123.5','-0.0','-0.1','-1.2','-1,123.5')),
    (Format: ',0.0'; Results: ('0.0','0.0','0.1','1.2','1,123.5','-0.0','-0.1','-1.2','-1,123.5')),
    (Format: '#,##0.00;(#,##0.00);zero'; Results: ('zero','0.00','0.12','1.23','1,123.46','(0.00)','(0.12)','(1.23)','(1,123.46)')),
    (Format: '#,##0.00 EUR;(#,##0.00 EUR);zero'; Results: ('zero','0.00 EUR','0.12 EUR','1.23 EUR','1,123.46 EUR','(0.00 EUR)','(0.12 EUR)','(1.23 EUR)','(1,123.46 EUR)')),
    (Format: 'EUR #,##0.00;(EUR #,##0.00);-'; Results: ('-','EUR 0.00','EUR 0.12','EUR 1.23','EUR 1,123.46','(EUR 0.00)','(EUR 0.12)','(EUR 1.23)','(EUR 1,123.46)'))
  );

var
  I,J : Integer;

begin
  DefaultFormatSettings.DecimalSeparator:='.';
  DefaultFormatSettings.ThousandSeparator:=',';
  for I:=0 to High(Formats) do
    for J:=0 to High(Values) do
      AssertEquals('Issue 37374: Format '+Formats[I].Format+', value '+IntToStr(J),Formats[I].Results[J],FormatFloat(Formats[I].Format,Values[J]));
end;


begin
  SysutilsTest('FormatFloatSections',@TestFormatFloatSections);
  SysutilsTest('testfloattostr',@TestFloatToStr);
  SysutilsTest('TestFormatFloat',@TestFormatFloat);
  SysutilsTest('FormatCurr',@TestFormatCurr);
  SysutilsTest('FloatToDecimal',@TestFloatToDecimal);
  SysutilsTest('FloatToDecimalPrecision',@TestFloatToDecimalPrecision);
  SysutilsTest('FloatToStrFGeneral',@TestFloatToStrFGeneral);
  SysutilsTest('FloatToStrFFixed',@TestFloatToStrFFixed);
  SysutilsTest('FloatToStrFNaN',@TestNaNToStr);
  SysutilsTest('FloatToStrFDouble',@TestDoublePrecision);
{$IFDEF FPC_HAS_TYPE_EXTENDED}
  SysutilsTest('FloatToStrFExtended',@TestExtendedPrecision);
{$ENDIF}
end.
