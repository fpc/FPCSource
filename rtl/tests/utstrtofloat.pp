{ Tests of the string to float and string to currency conversions. }
unit utstrtofloat;

{$mode objfpc}{$H+}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.PUnit, utrtl, utsettings;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, punit, utrtl, utsettings;
{$ENDIF FPC_DOTTEDUNITS}

// Sets the global separators
procedure SetSeparators(aDecimal,aThousand : Char);

begin
  DefaultFormatSettings.DecimalSeparator:=aDecimal;
  DefaultFormatSettings.ThousandSeparator:=aThousand;
end;


// Checks whether StrToFloat accepts aText
procedure CheckStrToFloat(const aText : String; aAccept : Boolean);

var
  lAccepted : Boolean;

begin
  lAccepted:=True;
  try
    StrToFloat(aText);
  except
    on E : EConvertError do
      lAccepted:=False;
  end;
  AssertEquals('tw9126: StrToFloat accepts '+aText,aAccept,lAccepted);
end;


procedure TestThousandSeparator;

begin
  SetSeparators(',','.');
  CheckStrToFloat('1.200',False);
  CheckStrToFloat('1,200',True);
  CheckStrToFloat('1.200,23',False);
  CheckStrToFloat('1.200.300',False);
end;


// Checks whether both forms of TextToFloat accept aText
procedure CheckTextToFloat(aDecimal,aThousand : Char; const aText : String; aAccept : Boolean);

var
  lValue : Extended;
  lName : String;

begin
  SetSeparators(aDecimal,aThousand);
  lName:='tw13307: TextToFloat, decimal "'+aDecimal+'", thousand "'+aThousand+'", accepts '+aText;
  AssertEquals(lName,aAccept,TextToFloat(PChar(aText),lValue,DefaultFormatSettings));
  if aAccept then
    AssertTrue(lName+' value',Abs(lValue-123.456)<1e-9);
  AssertEquals(lName+' as fvExtended',aAccept,TextToFloat(PChar(aText),lValue,fvExtended,DefaultFormatSettings));
  if aAccept then
    AssertTrue(lName+' as fvExtended value',Abs(lValue-123.456)<1e-9);
end;


procedure TestTextToFloat;

begin
  CheckTextToFloat('.',',','123.456',True);
  CheckTextToFloat(',','.','123.456',False);
  CheckTextToFloat(',','.','123,456',True);
  CheckTextToFloat(',',',','123.456',False);
  CheckTextToFloat(',',',','123,456',True);
  CheckTextToFloat('.','.','123.456',True);
  CheckTextToFloat('.','.','123,456',False);
end;


procedure ConvertTooBigCurrency;

begin
  StrToCurr('46198723647893247891326489732164897321649');
end;


procedure ConvertTooBigFloat;

begin
  StrToFloat('1E5000');
end;


// Checks that aText is rejected as a Double, Single, Extended and Real
procedure CheckOverflow(const aText : String; const aSettings : TFormatSettings);

var
  lDouble : Double;
  lSingle : Single;
  lExtended : Extended;
  lReal : Real;
  lText : AnsiString;

begin
  AssertFalse('tw40972: TryStrToFloat Double accepts '+aText,TryStrToFloat(aText,lDouble,aSettings));
  AssertFalse('tw40972: TryStrToFloat Single accepts '+aText,TryStrToFloat(aText,lSingle,aSettings));
  AssertFalse('tw40972: TryStrToFloat Extended accepts '+aText,TryStrToFloat(aText,lExtended,aSettings));
  AssertTrue('tw40972: StrToFloatDef returns the default for '+aText,StrToFloatDef(aText,5,aSettings)=5);
  lText:=AnsiString(aText);
  AssertFalse('tw40972: TextToFloat fvDouble accepts '+aText,TextToFloat(PAnsiChar(lText),lDouble,fvDouble,aSettings));
  AssertFalse('tw40972: TextToFloat fvSingle accepts '+aText,TextToFloat(PAnsiChar(lText),lSingle,fvSingle,aSettings));
  AssertFalse('tw40972: TextToFloat fvReal accepts '+aText,TextToFloat(PAnsiChar(lText),lReal,fvReal,aSettings));
  AssertFalse('tw40972: TextToFloat fvExtended accepts '+aText,TextToFloat(PAnsiChar(lText),lExtended,fvExtended,aSettings));
end;


procedure TestOverflow;

var
  lSettings : TFormatSettings;
  lDouble : Double;
  lSingle : Single;

begin
  AssertException('tw24197: StrToCurr of a too big value',EConvertError,@ConvertTooBigCurrency);
  SetSeparators('.',',');
  AssertException('tw40972: StrToFloat of a too big value',EConvertError,@ConvertTooBigFloat);
  AssertFalse('tw22809: TryStrToFloat accepts 9e9999',TryStrToFloat('9e9999',lDouble));
  lSettings:=DefaultFormatSettings;
  CheckOverflow('1E5000',lSettings);
  CheckOverflow('-1E5000',lSettings);
  CheckOverflow(' 1E5000 ',lSettings);
  CheckOverflow('.5E5000',lSettings);
  AssertFalse('tw40972: TryStrToFloat Double accepts 1E400',TryStrToFloat('1E400',lDouble,lSettings));
  AssertFalse('tw40972: TryStrToFloat Double accepts 1.79769313486232E308',TryStrToFloat('1.79769313486232E308',lDouble,lSettings));
  AssertFalse('tw40972: TryStrToFloat Single accepts 1E39',TryStrToFloat('1E39',lSingle,lSettings));
  lSettings.DecimalSeparator:=',';
  lSettings.ThousandSeparator:='.';
  CheckOverflow('1,5E5000',lSettings);
  AssertTrue('tw40972: TryStrToFloat Double accepts 1,5',TryStrToFloat('1,5',lDouble,lSettings) and (lDouble=1.5));
end;


procedure TestSpecialValues;

var
  lSettings : TFormatSettings;
  lDouble,lMax : Double;
  lSingle : Single;
  lExtended : Extended;

begin
  lSettings:=DefaultFormatSettings;
  lSettings.DecimalSeparator:='.';
  lSettings.ThousandSeparator:=',';
  lMax:=Double.MaxValue;
  AssertTrue('tw40972: Double MaxValue',TryStrToFloat('1.7976931348623157E308',lDouble,lSettings) and (lDouble=lMax));
  AssertTrue('tw40972: Double Inf',TryStrToFloat('Inf',lDouble,lSettings) and lDouble.IsPositiveInfinity);
  AssertTrue('tw40972: Double +Inf',TryStrToFloat('+Inf',lDouble,lSettings) and lDouble.IsPositiveInfinity);
  AssertTrue('tw40972: Double -Inf',TryStrToFloat('-Inf',lDouble,lSettings) and lDouble.IsNegativeInfinity);
  AssertTrue('tw40972: Double Nan',TryStrToFloat('Nan',lDouble,lSettings) and lDouble.IsNan);
  AssertTrue('tw40972: Extended -Inf',TryStrToFloat('-Inf',lExtended,lSettings) and lExtended.IsNegativeInfinity);
  AssertTrue('tw40972: Single Inf',TryStrToFloat('Inf',lSingle,lSettings) and lSingle.IsPositiveInfinity);
end;


begin
  SysUtilsTest('StrToFloatThousandSeparator',@TestThousandSeparator);
  SysUtilsTest('StrToFloatTextToFloat',@TestTextToFloat);
  SysUtilsTest('StrToFloatOverflow',@TestOverflow);
  SysUtilsTest('StrToFloatSpecialValues',@TestSpecialValues);
end.
