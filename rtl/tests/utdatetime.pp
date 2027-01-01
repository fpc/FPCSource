{ Tests of the date and time conversion routines. }
unit utdatetime;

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

// Sets the global date and time settings to fixed values
procedure SetFixedSettings;

begin
  DefaultFormatSettings.DateSeparator:='/';
  DefaultFormatSettings.TimeSeparator:=':';
  DefaultFormatSettings.ShortDateFormat:='d/m/y';
  DefaultFormatSettings.LongTimeFormat:='hh:nn:ss';
  DefaultFormatSettings.TimeAMString:='AM';
  DefaultFormatSettings.TimePMString:='PM';
end;


procedure TestFormatDateTime;

var
  lYearFive,lYearFour : String;
  lDate : TDateTime;

begin
  SetFixedSettings;
  AssertEquals('tw1867: Milliseconds','12:30:44.004',FormatDateTime('hh:nn:ss.zzz',EncodeTime(12,30,44,4)));
  lDate:=EncodeDate(2005,1,24)+EncodeTime(13,45,10,0);
  DateTimeToString(lYearFive,'YYYYY-MM-DD HH:MM:SS',lDate);
  DateTimeToString(lYearFour,'YYYY-MM-DD HH:NN:SS',lDate);
  AssertEquals('tw3594: 4 times Y','2005-01-24 13:45:10',lYearFour);
  AssertEquals('tw3594: 5 times Y, and MM after HH',lYearFour,lYearFive);
end;


procedure ConvertDateWithDots;

begin
  StrToDate('2.2/2');
end;


procedure ConvertDateOutOfRange;

begin
  StrToDate('33/33/33');
end;


procedure TestStrToDate;

begin
  SetFixedSettings;
  AssertTrue('tw3913: Date with 4 digit year',StrToDate('03/03/2033')=EncodeDate(2033,3,3));
  AssertException('tw3913: Date with 2 different separators',EConvertError,@ConvertDateWithDots);
  AssertException('tw3913: Date with month 33',EConvertError,@ConvertDateOutOfRange);
end;


procedure TestTimeToStr;

begin
  SetFixedSettings;
  AssertEquals('tw8187: TimeToStr of 0','00:00:00',TimeToStr(0));
  AssertEquals('tw8187: FormatDateTime of midnight','00:00:00',FormatDateTime('hh:nn:ss',StrToTime('12:00:00 AM')));
  AssertEquals('tw8187: TimeToStr of midnight','00:00:00',TimeToStr(StrToTime('12:00:00 AM')));
  AssertEquals('tw8187: TimeToStr after noon','12:35:00',TimeToStr(StrToTime('12:35:00 PM')));
end;


procedure TestTimeStamp;

var
  lDate : TDateTime;
  lStamp : TTimeStamp;

begin
  lDate:=EncodeDate(2021,3,16)+EncodeTime(14,2,15,1);
  lStamp:=MSecsToTimeStamp(TimeStampToMSecs(DateTimeToTimeStamp(lDate)));
  AssertTrue('tw38631: TimeStamp to milliseconds and back',TimeStampToDateTime(lStamp)=lDate);
end;


procedure TestGetLocalTime;

var
  lTime : TSystemTime;

begin
  FillChar(lTime,SizeOf(lTime),$FF);
  GetLocalTime(lTime);
  AssertTrue('Year',(lTime.Year>=1) and (lTime.Year<=9999));
  AssertTrue('Month',(lTime.Month>=1) and (lTime.Month<=12));
  AssertTrue('Day',(lTime.Day>=1) and (lTime.Day<=MonthDays[IsLeapYear(lTime.Year),lTime.Month]));
  AssertTrue('Hour',lTime.Hour<=23);
  AssertTrue('Minute',lTime.Minute<=59);
  AssertTrue('Second',lTime.Second<=60);
  AssertTrue('Millisecond',lTime.Millisecond<=999);
  AssertEquals('Day of week',DayOfWeek(EncodeDate(lTime.Year,lTime.Month,lTime.Day))-1,Integer(lTime.DayOfWeek));
end;


// Settings for the time parser tests
function TimeSettings : TFormatSettings;

begin
  Result:=DefaultFormatSettings;
  Result.TimeSeparator:=':';
  Result.DecimalSeparator:='.';
  Result.TimeAMString:='AM';
  Result.TimePMString:='PM';
end;


procedure TestTryStrToTime;

var
  lSettings : TFormatSettings;
  lTime : TDateTime;

begin
  lSettings:=TimeSettings;
  AssertTrue('Seconds',TryStrToTime('12:30:15',lTime,lSettings) and (lTime=EncodeTime(12,30,15,0)));
  AssertTrue('Milliseconds',TryStrToTime('12:30:15.250',lTime,lSettings) and (lTime=EncodeTime(12,30,15,250)));
  AssertTrue('PM',TryStrToTime('1:30 PM',lTime,lSettings) and (lTime=EncodeTime(13,30,0,0)));
  AssertFalse('Letter',TryStrToTime('12:3x:15',lTime,lSettings));
end;


{$IF DEFINED(WINDOWS) and (SizeOf(Char)=2)}
procedure TestFullWidthDigits;

const
  Invalid : Array[0..6] of String = (#$FF11'2:30:15','1'#$FF12':30:15',#$FF11':30:15','12:'#$FF13'0:15',
                                     '12:30:1'#$FF15,'12:30:15.'#$FF12'50','PM 1:'#$FF13'0');

var
  lSettings : TFormatSettings;
  lTime,lDefault : TDateTime;
  lError : String;
  I : Integer;

begin
  lSettings:=TimeSettings;
  SetMultiByteConversionCodePage(1252);
  for I:=0 to High(Invalid) do
    AssertFalse('Full width digit in time '+IntToStr(I),TryStrToTime(Invalid[I],lTime,lSettings));
  lSettings.TimePMString:='P'#$FF11'X';
  AssertTrue('Full width digit in PM string',TryStrToTime('1:30 P'#$FF11'X',lTime,lSettings) and (lTime=EncodeTime(13,30,0,0)));
  DefaultFormatSettings.TimeSeparator:=':';
  AssertFalse('Default settings',TryStrToTime(Invalid[0],lTime));
  AssertFalse('Time separator',TryStrToTime(Invalid[0],lTime,':'));
  lDefault:=EncodeTime(1,2,3,0);
  AssertTrue('StrToTimeDef',StrToTimeDef(Invalid[0],lDefault)=lDefault);
  lError:='';
  try
    StrToTime(Invalid[0]);
  except
    on E : EConvertError do
      lError:=E.ClassName;
  end;
  AssertEquals('StrToTime exception','EConvertError',lError);
end;
{$ENDIF}


begin
  SysUtilsTest('TryStrToTime',@TestTryStrToTime);
{$IF DEFINED(WINDOWS) and (SizeOf(Char)=2)}
  SysUtilsTest('FullWidthDigits',@TestFullWidthDigits);
{$ENDIF}
  SysUtilsTest('GetLocalTime',@TestGetLocalTime);
  SysUtilsTest('FormatDateTime',@TestFormatDateTime);
  SysUtilsTest('StrToDate',@TestStrToDate);
  SysUtilsTest('TimeToStr',@TestTimeToStr);
  SysUtilsTest('TimeStamp',@TestTimeStamp);
end.
