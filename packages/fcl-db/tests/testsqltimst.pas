{ Tests of the unit SqlTimSt; registered for every connector }
unit TestSqlTimSt;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry,
  Classes, SysUtils, Variants, SqlTimSt;

type

  { TSQLTimeStampTestCase }

  // A test with format settings of its own
  TSQLTimeStampTestCase = class(TTestCase)
  private
    FSaved: TFormatSettings;
    function Text(const aValue: TSQLTimeStamp): string;
    function Text(const aValue: TSQLTimeStampOffset): string;
    procedure SetFormats;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  end;

  { TTestSqlTimSt }

  TTestSqlTimSt = class(TSQLTimeStampTestCase)
  private
    procedure CheckNoDate(const aWhat: string; aFractions: Cardinal);
    procedure CheckInvalid(const aWhat: string; const aValue: TSQLTimeStampOffset);
    procedure CheckOffset(const aText: string; aHour, aMinute: Integer; const aUTC: string);
    procedure CheckCompare(const aWhat: string; const aLeft, aRight: Variant; aExpected: Integer);
  published
    // A time stamp from a TDateTime and back, also before 1899 and if the milliseconds round up to the next day
    procedure TestDateTime;
    // The null time stamp is the TDateTime 0
    procedure TestNull;
    procedure TestCheck;
    // TryStrToSQLTimeStamp reads a date, a time or both; a number alone is an hour
    procedure TestReadText;
    procedure TestReadInvalidText;
    procedure TestReadOffsetText;
    procedure TestReadInvalidOffsetText;
    procedure TestWriteText;
    // The offset is west of UTC if its hour or its minute is negative
    procedure TestOffsetToUTC;
    // A local time gets the offset of its own day, in summer as in winter
    procedure TestLocalTime;
    procedure TestVariant;
    procedure TestVariantFromValues;
    procedure TestVariantCompare;
    procedure TestCompare;
  end;

implementation

const
  cStamp: TSQLTimeStamp = (Year: 2024; Month: 2; Day: 29; Hour: 13; Minute: 14; Second: 15; Fractions: 167);
  cStampText = '2024-2-29 13:14:15.167';

{ TSQLTimeStampTestCase }

function TSQLTimeStampTestCase.Text(const aValue: TSQLTimeStamp): string;
begin
  with aValue do
    Result:=Format('%d-%d-%d %d:%d:%d.%d',[Year,Month,Day,Hour,Minute,Second,Fractions]);
end;

function TSQLTimeStampTestCase.Text(const aValue: TSQLTimeStampOffset): string;
begin
  with aValue do
    Result:=Format('%d-%d-%d %d:%d:%d.%d %d:%d',[Year,Month,Day,Hour,Minute,Second,Fractions,TimeZoneHour,TimeZoneMinute]);
end;

procedure TSQLTimeStampTestCase.SetFormats;
begin
  DefaultFormatSettings.DateSeparator:='/';
  DefaultFormatSettings.TimeSeparator:=':';
  DefaultFormatSettings.DecimalSeparator:='.';
  DefaultFormatSettings.ShortDateFormat:='yyyy/mm/dd';
  DefaultFormatSettings.LongTimeFormat:='hh:nn:ss';
  DefaultFormatSettings.TimeAMString:='AM';
  DefaultFormatSettings.TimePMString:='PM';
end;

procedure TSQLTimeStampTestCase.SetUp;
begin
  FSaved:=DefaultFormatSettings;
  SetFormats;
end;

procedure TSQLTimeStampTestCase.TearDown;
begin
  DefaultFormatSettings:=FSaved;
end;

{ TTestSqlTimSt }

procedure TTestSqlTimSt.TestDateTime;
var
  lDate: TDateTime;
begin
  lDate:=EncodeDate(2024,2,29)+EncodeTime(13,14,15,167);
  AssertEquals('from a TDateTime',cStampText,Text(DateTimeToSQLTimeStamp(lDate)));
  AssertEquals('to a TDateTime',lDate,SQLTimeStampToDateTime(cStamp),1E-9);
  AssertEquals('before 1899','1899-12-29 12:0:0.0',Text(DateTimeToSQLTimeStamp(-1.5)));
  AssertEquals('before 1899 and back',-1.5,SQLTimeStampToDateTime(DateTimeToSQLTimeStamp(-1.5)),1E-9);
  AssertEquals('rounded up to the next day','2024-3-1 0:0:0.0',Text(DateTimeToSQLTimeStamp(EncodeDate(2024,2,29)+0.99999999999)));
  AssertEquals('day of week',5,SQLDayOfWeek(cStamp));
  CheckNoDate('1000 milliseconds',1000);
  CheckNoDate('65536 milliseconds',65536);
end;

procedure TTestSqlTimSt.CheckNoDate(const aWhat: string; aFractions: Cardinal);
var
  lValue: TSQLTimeStamp;
begin
  lValue:=cStamp;
  lValue.Fractions:=aFractions;
  try
    SQLTimeStampToDateTime(lValue);
  except
    on E: EConvertError do
      exit;
  end;
  Fail(aWhat+' are converted');
end;

procedure TTestSqlTimSt.TestNull;
var
  lTime: TSQLTimeStamp;
begin
  AssertEquals('to a TDateTime',0.0,SQLTimeStampToDateTime(NullSQLTimeStamp),0);
  AssertEquals('text','1899/12/30',SQLTimeStampToStr('',NullSQLTimeStamp));
  lTime:=NullSQLTimeStamp;
  lTime.Hour:=12;
  AssertEquals('a time without a date',0.5,SQLTimeStampToDateTime(lTime),1E-9);
  CheckSqlTimeStamp(NullSQLTimeStamp);
  CheckSqlTimeStampOffset(NullSQLTimeStampOffset);
end;

procedure TTestSqlTimSt.CheckInvalid(const aWhat: string; const aValue: TSQLTimeStampOffset);
begin
  try
    CheckSqlTimeStampOffset(aValue);
  except
    on E: EConvertError do
      exit;
  end;
  Fail(aWhat+' is accepted');
end;

procedure TTestSqlTimSt.TestCheck;
var
  lValue: TSQLTimeStampOffset;
begin
  CheckSqlTimeStamp(cStamp);
  lValue:=UTCToOffset(cStamp);
  lValue.TimeZoneHour:=-13;
  lValue.TimeZoneMinute:=59;
  CheckSqlTimeStampOffset(lValue);
  lValue.TimeZoneHour:=14;
  CheckInvalid('an offset of 14:59',lValue);
  lValue.TimeZoneMinute:=0;
  CheckSqlTimeStampOffset(lValue);
  lValue:=UTCToOffset(cStamp);
  lValue.TimeZoneMinute:=60;
  CheckInvalid('an offset of 60 minutes',lValue);
  lValue:=UTCToOffset(cStamp);
  lValue.Year:=2023;
  CheckInvalid('29 February 2023',lValue);
  lValue:=UTCToOffset(cStamp);
  lValue.Month:=13;
  CheckInvalid('month 13',lValue);
  lValue:=UTCToOffset(cStamp);
  lValue.Year:=0;
  CheckInvalid('year 0',lValue);
  lValue:=UTCToOffset(cStamp);
  lValue.Hour:=24;
  CheckInvalid('hour 24',lValue);
  lValue:=UTCToOffset(cStamp);
  lValue.Second:=60;
  CheckInvalid('second 60',lValue);
  lValue.Hour:=23;
  lValue.Minute:=59;
  CheckInvalid('the leap second',lValue);
  lValue:=UTCToOffset(cStamp);
  lValue.Fractions:=1000;
  CheckInvalid('1000 milliseconds',lValue);
  // A time without a date
  lValue:=NullSQLTimeStampOffset;
  lValue.Hour:=13;
  CheckSqlTimeStampOffset(lValue);
  lValue.Hour:=24;
  CheckInvalid('hour 24 without a date',lValue);
end;

procedure TTestSqlTimSt.TestReadText;

  procedure CheckText(const aText, aExpected: string);
  var
    lValue: TSQLTimeStamp;
  begin
    AssertTrue(aText+' is refused',TryStrToSQLTimeStamp(aText,lValue));
    AssertEquals(aText,aExpected,Text(lValue));
  end;

begin
  CheckText('2024/02/29','2024-2-29 0:0:0.0');
  CheckText('2024/02/29 13:14','2024-2-29 13:14:0.0');
  CheckText(' 2024/02/29  13:14:15.167 ',cStampText);
  CheckText('2024/02/29 1:14:15.167 PM',cStampText);
  CheckText('2024/02/29 13','2024-2-29 13:0:0.0');
  CheckText('13:14:15','1899-12-30 13:14:15.0');
  CheckText('7','1899-12-30 7:0:0.0');
  CheckText('7pm','1899-12-30 19:0:0.0');
  AssertEquals('StrToSQLTimeStamp',cStampText,Text(StrToSQLTimeStamp('2024/02/29 13:14:15.167')));
  // The separator of the date is also the decimal separator, or that of the time
  DefaultFormatSettings.DateSeparator:='.';
  CheckText('13:14:15.167','1899-12-30 13:14:15.167');
  CheckText('2024.02.29 13:14:15.167',cStampText);
  DefaultFormatSettings.TimeSeparator:='.';
  DefaultFormatSettings.DecimalSeparator:=',';
  CheckText('2024.02.29 13.14.15,167',cStampText);
  CheckText('13.14.15,167','1899-12-30 13:14:15.167');
  CheckText('23.59.58','1899-12-30 23:59:58.0');
end;

procedure TTestSqlTimSt.TestReadInvalidText;
const
  cTexts: array[0..12] of string = ('','2024/02/30','2024/02/','2024/02/ 13:14','2024/02/29 24:00','2024/02/29 text',
    '2024/02/29T13:14','2024-02-29','24','-1','$1','text','2024/02/29 23:59:60');
var
  lValue: TSQLTimeStamp;
  lText: string;
begin
  for lText in cTexts do
    begin
    lValue:=cStamp;
    AssertFalse('"'+lText+'" is accepted',TryStrToSQLTimeStamp(lText,lValue));
    AssertEquals('value after "'+lText+'"',Text(NullSQLTimeStamp),Text(lValue));
    end;
  try
    StrToSQLTimeStamp('2024/02/30');
    Fail('StrToSQLTimeStamp');
  except
    on E: EConvertError do;
  end;
end;

procedure TTestSqlTimSt.TestReadOffsetText;

  procedure CheckText(const aText, aExpected: string);
  var
    lValue: TSQLTimeStampOffset;
  begin
    AssertTrue(aText+' is refused',TryStrToSQLTimeStampOffset(aText,lValue));
    AssertEquals(aText,aExpected,Text(lValue));
  end;

begin
  CheckText('2024/02/29 13:14:15.167 +10:30',cStampText+' 10:30');
  CheckText('2024/02/29 13:14:15.167+10:30',cStampText+' 10:30');
  CheckText(' 2024/02/29 13:14:15.167 +10:30 ',cStampText+' 10:30');
  CheckText('2024/02/29 13:14:15.167 -02:30',cStampText+' -2:30');
  // The minute has the sign if there is no hour that could have it
  CheckText('2024/02/29 13:14:15.167 -00:30',cStampText+' 0:-30');
  CheckText('2024/02/29 +00:00','2024-2-29 0:0:0.0 0:0');
  AssertEquals('StrToSQLTimeStampOffset',cStampText+' 10:30',Text(StrToSQLTimeStampOffset('2024/02/29 13:14:15.167 +10:30')));
end;

procedure TTestSqlTimSt.TestReadInvalidOffsetText;
const
  cTexts: array[0..11] of string = ('','2024/02/29 13:14:15','2024/02/29 13:14:15 +1:30','2024/02/29 13:14:15 +1030','2024/02/29 13:14:15 10:30',
    '2024/02/29 13:14:15 +14:30','2024/02/29 13:14:15 -99:00','2024/02/29 13:14:15 +10:60',
    '2024/02/29 13:14:15 +$1:30','2024/02/29 13:14:15 + 1:30','+10:30','2024/02/30 13:14:15 +10:30');
var
  lValue: TSQLTimeStampOffset;
  lText: string;
begin
  for lText in cTexts do
    begin
    lValue:=UTCToOffset(cStamp);
    AssertFalse('"'+lText+'" is accepted',TryStrToSQLTimeStampOffset(lText,lValue));
    AssertEquals('value after "'+lText+'"',Text(NullSQLTimeStampOffset),Text(lValue));
    end;
  try
    StrToSQLTimeStampOffset('2024/02/29 13:14:15');
    Fail('StrToSQLTimeStampOffset');
  except
    on E: EConvertError do;
  end;
end;

procedure TTestSqlTimSt.TestWriteText;
var
  lValue: TSQLTimeStampOffset;
begin
  AssertEquals('format','29.02.2024 13:14:15.167',SQLTimeStampToStr('dd"."mm"."yyyy hh:nn:ss.zzz',cStamp));
  AssertEquals('default format','2024/02/29 13:14:15',SQLTimeStampToStr('',cStamp));
  lValue:=DateTimeToSQLTimeStampOffset(SQLTimeStampToDateTime(cStamp),10,30);
  AssertEquals('offset','2024 +10:30',SQLTimeStampOffsetToStr('yyyy',lValue));
  AssertEquals('offset in the default format','2024/02/29 13:14:15 +10:30',SQLTimeStampOffsetToStr('',lValue));
  lValue.TimeZoneHour:=-2;
  AssertEquals('hour west of UTC','2024 -02:30',SQLTimeStampOffsetToStr('yyyy',lValue));
  lValue.TimeZoneHour:=0;
  lValue.TimeZoneMinute:=-30;
  AssertEquals('minutes west of UTC','2024 -00:30',SQLTimeStampOffsetToStr('yyyy',lValue));
end;

procedure TTestSqlTimSt.CheckOffset(const aText: string; aHour, aMinute: Integer; const aUTC: string);
var
  lValue: TSQLTimeStampOffset;
begin
  lValue:=DateTimeToSQLTimeStampOffset(SQLTimeStampToDateTime(cStamp),aHour,aMinute);
  AssertEquals(aText,aUTC,Text(OffsetToUTC(lValue)));
end;

procedure TTestSqlTimSt.TestOffsetToUTC;
begin
  CheckOffset('+10:30',10,30,'2024-2-29 2:44:15.167');
  CheckOffset('+14:00',14,0,'2024-2-28 23:14:15.167');
  CheckOffset('-02:00',-2,0,'2024-2-29 15:14:15.167');
  CheckOffset('-02:30',-2,30,'2024-2-29 15:44:15.167');
  CheckOffset('-02:30, both negative',-2,-30,'2024-2-29 15:44:15.167');
  CheckOffset('-00:30',0,-30,'2024-2-29 13:44:15.167');
  AssertEquals('UTCToOffset',cStampText+' 0:0',Text(UTCToOffset(cStamp)));
end;

procedure TTestSqlTimSt.TestLocalTime;
var
  lMonth: Integer;
  lWhat: string;
  lLocal,lUTC: TSQLTimeStamp;
  lOffset: TSQLTimeStampOffset;
begin
  for lMonth:=1 to 12 do
    begin
    lWhat:='month '+IntToStr(lMonth)+', ';
    lLocal:=cStamp;
    lLocal.Month:=lMonth;
    lLocal.Day:=15;
    lUTC:=DateTimeToSQLTimeStamp(LocalTimeToUniversal(SQLTimeStampToDateTime(lLocal)));
    AssertEquals(lWhat+'LocalToUTC',Text(lUTC),Text(LocalToUTC(lLocal)));
    AssertEquals(lWhat+'UTCToLocal',Text(lLocal),Text(UTCToLocal(lUTC)));
    lOffset:=LocalToOffset(lLocal);
    AssertEquals(lWhat+'LocalToOffset',Text(lUTC),Text(OffsetToUTC(lOffset)));
    AssertEquals(lWhat+'DateTimeToSQLTimeStampOffset',Text(lOffset),Text(DateTimeToSQLTimeStampOffset(SQLTimeStampToDateTime(lLocal))));
    AssertEquals(lWhat+'OffsetToLocal',Text(lLocal),Text(OffsetToLocal(UTCToOffset(lUTC))));
    AssertEquals(lWhat+'SQLTimeStampOffsetToDateTime',SQLTimeStampToDateTime(lLocal),SQLTimeStampOffsetToDateTime(UTCToOffset(lUTC)),1E-9);
    end;
end;

procedure TTestSqlTimSt.TestVariant;
var
  lStamp,lOffset,lCopy: Variant;
  lValue: PSQLTimeStampOffset;
begin
  lStamp:=VarSQLTimeStampCreate(cStamp);
  AssertTrue('a stamp is one',VarIsSQLTimeStamp(lStamp));
  AssertFalse('a stamp is no offset',VarIsSQLTimeStampOffset(lStamp));
  AssertEquals('type of a stamp',VarSQLTimeStamp,VarType(lStamp));
  AssertEquals('value of a stamp',cStampText,Text(VarToSQLTimeStamp(lStamp)));
  AssertEquals('text of a stamp','2024/02/29 13:14:15',string(lStamp));
  AssertEquals('date of a stamp',SQLTimeStampToDateTime(cStamp),TDateTime(lStamp),1E-9);
  lOffset:=VarSQLTimeStampOffsetCreate(DateTimeToSQLTimeStampOffset(SQLTimeStampToDateTime(cStamp),10,30));
  AssertTrue('an offset is one',VarIsSQLTimeStampOffset(lOffset));
  AssertFalse('an offset is no stamp',VarIsSQLTimeStamp(lOffset));
  AssertEquals('type of an offset',VarSQLTimeStampOffset,VarType(lOffset));
  AssertEquals('value of an offset',cStampText+' 10:30',Text(VarToSQLTimeStampOffset(lOffset)));
  AssertEquals('text of an offset','2024/02/29 13:14:15 +10:30',string(lOffset));
  AssertEquals('date of an offset',SQLTimeStampOffsetToDateTime(VarToSQLTimeStampOffset(lOffset)),TDateTime(lOffset),1E-9);
  // A copy has a value of its own
  lCopy:=lOffset;
  VarSQLTimeStampOffsetCreate(lOffset,NullSQLTimeStampOffset);
  AssertEquals('copy',cStampText+' 10:30',Text(VarToSQLTimeStampOffset(lCopy)));
  AssertEquals('changed value',Text(NullSQLTimeStampOffset),Text(VarToSQLTimeStampOffset(lOffset)));
  // A variant that held something else
  lCopy:='some text';
  VarSQLTimeStampCreate(lCopy,cStamp);
  AssertEquals('over a string',cStampText,Text(VarToSQLTimeStamp(lCopy)));
  // Created from the value it holds
  lCopy:=VarSQLTimeStampOffsetCreate(DateTimeToSQLTimeStampOffset(SQLTimeStampToDateTime(cStamp),10,30));
  VarSQLTimeStampOffsetCreate(lCopy,PSQLTimeStampOffset(TVarData(lCopy).vPointer)^);
  AssertEquals('over its own value',cStampText+' 10:30',Text(VarToSQLTimeStampOffset(lCopy)));
  lValue:=TVarData(lCopy).vPointer;
  lCopy:=VarSQLTimeStampOffsetCreate(lValue^);
  AssertEquals('from its own value',cStampText+' 10:30',Text(VarToSQLTimeStampOffset(lCopy)));
end;

procedure TTestSqlTimSt.TestVariantFromValues;
var
  lDate: TDateTime;
  lOffset: TSQLTimeStampOffset;
begin
  lDate:=SQLTimeStampToDateTime(cStamp);
  AssertEquals('Null',Text(NullSQLTimeStamp),Text(VarToSQLTimeStamp(Null)));
  AssertEquals('Unassigned',Text(NullSQLTimeStamp),Text(VarToSQLTimeStamp(Unassigned)));
  AssertEquals('date',cStampText,Text(VarToSQLTimeStamp(VarFromDateTime(lDate))));
  AssertEquals('number',cStampText,Text(VarToSQLTimeStamp(Double(lDate))));
  AssertEquals('text','2024-2-29 13:14:0.0',Text(VarToSQLTimeStamp('2024/02/29 13:14')));
  // Between the two types, a time stamp without an offset is a local time
  lOffset:=DateTimeToSQLTimeStampOffset(lDate,-12,0);
  AssertEquals('offset to stamp',Text(OffsetToLocal(lOffset)),Text(VarToSQLTimeStamp(VarSQLTimeStampOffsetCreate(lOffset))));
  AssertEquals('stamp to offset',Text(LocalToOffset(cStamp)),Text(VarToSQLTimeStampOffset(VarSQLTimeStampCreate(cStamp))));
  AssertEquals('create without a value',Text(NullSQLTimeStamp),Text(VarToSQLTimeStamp(VarSQLTimeStampCreate)));
  AssertEquals('create from a date',cStampText,Text(VarToSQLTimeStamp(VarSQLTimeStampCreate(lDate))));
  AssertEquals('create from text','2024-2-29 0:0:0.0',Text(VarToSQLTimeStamp(VarSQLTimeStampCreate('2024/02/29'))));
  AssertEquals('offset, Null',Text(NullSQLTimeStampOffset),Text(VarToSQLTimeStampOffset(Null)));
  AssertEquals('offset, date',Text(DateTimeToSQLTimeStampOffset(lDate)),Text(VarToSQLTimeStampOffset(VarFromDateTime(lDate))));
  AssertEquals('offset, text','2024-2-29 13:14:0.0 10:30',Text(VarToSQLTimeStampOffset('2024/02/29 13:14 +10:30')));
  AssertEquals('offset, create from text','2024-2-29 0:0:0.0 -2:0',Text(VarToSQLTimeStampOffset(VarSQLTimeStampOffsetCreate('2024/02/29 -02:00'))));
  try
    VarToSQLTimeStamp(5);
    Fail('a number is accepted');
  except
    on E: EVariantError do;
  end;
end;

procedure TTestSqlTimSt.CheckCompare(const aWhat: string; const aLeft, aRight: Variant; aExpected: Integer);
begin
  AssertEquals(aWhat+', =',aExpected=0,aLeft=aRight);
  AssertEquals(aWhat+', <>',aExpected<>0,aLeft<>aRight);
  AssertEquals(aWhat+', <',aExpected<0,aLeft<aRight);
  AssertEquals(aWhat+', <=',aExpected<=0,aLeft<=aRight);
  AssertEquals(aWhat+', >',aExpected>0,aLeft>aRight);
  AssertEquals(aWhat+', >=',aExpected>=0,aLeft>=aRight);
end;

procedure TTestSqlTimSt.TestVariantCompare;
var
  lTime: TSQLTimeStamp;
  lDate: TDateTime;
  lStamp,lOffset: Variant;
begin
  lDate:=SQLTimeStampToDateTime(cStamp);
  lStamp:=VarSQLTimeStampCreate(cStamp);
  CheckCompare('the same stamp',lStamp,VarSQLTimeStampCreate(cStamp),0);
  CheckCompare('a later stamp',lStamp,VarSQLTimeStampCreate(lDate+1/MSecsPerDay),-1);
  CheckCompare('an earlier stamp',lStamp,VarSQLTimeStampCreate(lDate-1),1);
  CheckCompare('a date',lStamp,VarFromDateTime(lDate+1),-1);
  CheckCompare('a date on the left',VarFromDateTime(lDate+1),lStamp,1);
  CheckCompare('a text',lStamp,'2024/02/29',1);
  // 13:14 +10:30 and 03:44 +01:00 are the same moment
  lOffset:=VarSQLTimeStampOffsetCreate(DateTimeToSQLTimeStampOffset(lDate,10,30));
  CheckCompare('the same moment',lOffset,VarSQLTimeStampOffsetCreate(DateTimeToSQLTimeStampOffset(lDate-EncodeTime(9,30,0,0),1,0)),0);
  CheckCompare('the same time in another zone',lOffset,VarSQLTimeStampOffsetCreate(DateTimeToSQLTimeStampOffset(lDate,1,0)),-1);
  // Before 1899-12-30, a TDateTime gets smaller during the day
  CheckCompare('a later time before 1899',VarSQLTimeStampCreate('1899/12/29 06:00'),VarSQLTimeStampCreate('1899/12/29 18:00'),-1);
  CheckCompare('the next day before 1899',VarSQLTimeStampCreate('1899/12/28 18:00'),VarSQLTimeStampCreate('1899/12/29 06:00'),-1);
  CheckCompare('midnight of 1899-12-30',VarSQLTimeStampCreate('1899/12/29 23:59'),VarSQLTimeStampCreate('1899/12/30'),-1);
  CheckCompare('a later moment before 1899',VarSQLTimeStampOffsetCreate('1899/12/29 06:00 +01:00'),VarSQLTimeStampOffsetCreate('1899/12/29 06:00 -01:00'),-1);
  // Values that cannot be converted to a TDateTime
  CheckCompare('the first day of year 1',VarSQLTimeStampOffsetCreate('0001/01/01 00:00 +01:00'),VarSQLTimeStampOffsetCreate('0001/01/01 00:00 +00:00'),-1);
  CheckCompare('the null time stamp',VarSQLTimeStampCreate,VarSQLTimeStampCreate('1899/12/30'),0);
  // A time without a date, with a value of the other type on either side
  lTime:=NullSQLTimeStamp;
  lTime.Hour:=12;
  CheckCompare('a time and a moment',VarSQLTimeStampCreate(lTime),VarSQLTimeStampOffsetCreate(LocalToOffset(DateTimeToSQLTimeStamp(0.5))),0);
  CheckCompare('a moment and a time',VarSQLTimeStampOffsetCreate(LocalToOffset(DateTimeToSQLTimeStamp(0.5))),VarSQLTimeStampCreate(lTime),0);
end;

procedure TTestSqlTimSt.TestCompare;
var
  lOther: TSQLTimeStamp;
begin
  AssertEquals('the same',0,CompareSQLTimeStamp(cStamp,cStamp));
  lOther:=cStamp;
  lOther.Fractions:=168;
  AssertTrue('one millisecond later',CompareSQLTimeStamp(cStamp,lOther)<0);
  AssertTrue('one millisecond earlier',CompareSQLTimeStamp(lOther,cStamp)>0);
  lOther.Month:=13;
  AssertTrue('a date that is not valid',CompareSQLTimeStamp(lOther,cStamp)<0);
  AssertEquals('the same moment',0,CompareSQLTimeStampOffset(StrToSQLTimeStampOffset('2024/02/29 00:30 +01:00'),StrToSQLTimeStampOffset('2024/02/28 23:00 -00:30')));
  AssertTrue('a later moment',CompareSQLTimeStampOffset(StrToSQLTimeStampOffset('2024/02/29 00:30 +01:00'),StrToSQLTimeStampOffset('2024/02/29 00:30 +00:30'))<0);
end;

initialization
  RegisterTest(TTestSqlTimSt);
end.
