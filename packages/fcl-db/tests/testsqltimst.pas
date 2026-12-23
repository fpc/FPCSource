{ Tests of the unit SqlTimSt; registered for every connector }
unit TestSqlTimSt;

{$mode objfpc}{$H+}

interface

uses
  fpcunit, testregistry,
  Classes, SysUtils, Variants, SqlTimSt, db, bufdataset, memds, xmldatapacketreader;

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

  { TTestSQLTimeStampFields }

  TTestSQLTimeStampFields = class(TSQLTimeStampTestCase)
  private
    // Creates an open dataset with the fields TS, OFS, ORA, S, DT, V and N, in a new record
    function NewDataset: TBufDataset;
    function OffsetStamp: TSQLTimeStampOffset;
    procedure FillStamps(aData: TDataSet);
    procedure CheckStamps(const aWhat: string; aData: TDataSet);
    procedure CheckOrder(aData: TBufDataset; const aField, aExpected: string);
    procedure CheckRefused(aField: TField);
  published
    procedure TestStampField;
    procedure TestOffsetField;
    // AsSQLTimeStamp of the other field classes that can hold a date
    procedure TestOtherFields;
    procedure TestParams;
    // Time stamps saved and loaded by a TBufDataset, and copied from one dataset to another
    procedure TestStreaming;
    procedure TestCopy;
    // Indexes and Locate on time stamp fields of a TBufDataset
    procedure TestIndex;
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

{ TTestSQLTimeStampFields }

function TTestSQLTimeStampFields.NewDataset: TBufDataset;
begin
  Result:=TBufDataset.Create(nil);
  Result.FieldDefs.Add('TS',ftTimeStamp);
  Result.FieldDefs.Add('OFS',ftTimeStampOffset);
  Result.FieldDefs.Add('ORA',ftOraTimeStamp);
  Result.FieldDefs.Add('S',ftString,40);
  Result.FieldDefs.Add('DT',ftDateTime);
  Result.FieldDefs.Add('V',ftVariant);
  Result.FieldDefs.Add('N',ftInteger);
  Result.CreateDataset;
  Result.Append;
end;

function TTestSQLTimeStampFields.OffsetStamp: TSQLTimeStampOffset;
begin
  Result:=DateTimeToSQLTimeStampOffset(SQLTimeStampToDateTime(cStamp),10,30);
end;

procedure TTestSQLTimeStampFields.CheckRefused(aField: TField);
begin
  try
    aField.AsSQLTimeStamp;
    Fail(aField.ClassName+' is read');
  except
    on E: EDatabaseError do;
  end;
  try
    aField.AsSQLTimeStamp:=cStamp;
    Fail(aField.ClassName+' is set');
  except
    on E: EDatabaseError do;
  end;
end;

procedure TTestSQLTimeStampFields.TestStampField;
var
  lData: TBufDataset;
  lField: TField;
  lName: string;
begin
  lData:=NewDataset;
  try
    for lName in ['TS','ORA'] do
      begin
      lField:=lData.FieldByName(lName);
      AssertEquals('class',TSQLTimeStampField,lField.ClassType);
      AssertEquals('data type',Ord(lData.FieldDefs.Find(lName).DataType),Ord(lField.DataType));
      AssertEquals('data size',SizeOf(TSQLTimeStamp),lField.DataSize);
      AssertTrue('null at first',lField.IsNull);
      AssertEquals('null as a time stamp',Text(NullSQLTimeStamp),Text(lField.AsSQLTimeStamp));
      AssertEquals('null as a date',0.0,lField.AsDateTime,0);
      AssertEquals('null as text','',lField.AsString);
      AssertTrue('null as a variant',VarIsNull(lField.AsVariant));
      lField.AsSQLTimeStamp:=cStamp;
      AssertEquals('time stamp',cStampText,Text(lField.AsSQLTimeStamp));
      AssertEquals('date',SQLTimeStampToDateTime(cStamp),lField.AsDateTime,1E-9);
      AssertEquals('number',SQLTimeStampToDateTime(cStamp),lField.AsFloat,1E-9);
      AssertEquals('text','2024/02/29 13:14:15',lField.AsString);
      AssertTrue('variant',VarIsSQLTimeStamp(lField.AsVariant));
      AssertEquals('value of the variant',cStampText,Text(VarToSQLTimeStamp(lField.AsVariant)));
      AssertEquals('Value of the field class',cStampText,Text((lField as TSQLTimeStampField).Value));
      (lField as TSQLTimeStampField).DisplayFormat:='yyyy"-"mm';
      AssertEquals('display text','2024-02',lField.DisplayText);
      lField.AsString:='2023/01/02 03:04';
      AssertEquals('set by text','2023-1-2 3:4:0.0',Text(lField.AsSQLTimeStamp));
      lField.AsDateTime:=SQLTimeStampToDateTime(cStamp);
      AssertEquals('set by a date',cStampText,Text(lField.AsSQLTimeStamp));
      lField.AsFloat:=1.5;
      AssertEquals('set by a number','1899-12-31 12:0:0.0',Text(lField.AsSQLTimeStamp));
      lField.AsVariant:=VarSQLTimeStampCreate(cStamp);
      AssertEquals('set by a variant',cStampText,Text(lField.AsSQLTimeStamp));
      lField.AsString:='';
      AssertTrue('null after an empty text',lField.IsNull);
      lField.AsSQLTimeStamp:=cStamp;
      lField.AsVariant:=Null;
      AssertTrue('null after a null variant',lField.IsNull);
      end;
  finally
    lData.Free;
  end;
end;

procedure TTestSQLTimeStampFields.TestOffsetField;
var
  lData: TBufDataset;
  lField: TField;
  lDate: TDateTime;
begin
  lDate:=SQLTimeStampToDateTime(cStamp);
  lData:=NewDataset;
  try
    lField:=lData.FieldByName('OFS');
    AssertEquals('class',TSQLTimeStampOffsetField,lField.ClassType);
    lField.SetFieldType(ftTimeStamp);
    AssertTrue('data type',lField.DataType=ftTimeStampOffset);
    AssertTrue('parent class',lField is TSQLTimeStampField);
    AssertEquals('data size',SizeOf(TSQLTimeStampOffset),lField.DataSize);
    AssertEquals('null as a time stamp',Text(NullSQLTimeStampOffset),Text(lField.AsSQLTimeStampOffset));
    AssertEquals('null as a date',0.0,lField.AsDateTime,0);
    AssertEquals('null as text','',lField.AsString);
    AssertTrue('null as a variant',VarIsNull(lField.AsVariant));
    lField.AsSQLTimeStampOffset:=OffsetStamp;
    AssertEquals('time stamp',cStampText+' 10:30',Text(lField.AsSQLTimeStampOffset));
    AssertEquals('time stamp without the offset',cStampText,Text(lField.AsSQLTimeStamp));
    AssertEquals('date',SQLTimeStampOffsetToDateTime(OffsetStamp),lField.AsDateTime,1E-9);
    AssertEquals('text','2024/02/29 13:14:15 +10:30',lField.AsString);
    AssertTrue('variant',VarIsSQLTimeStampOffset(lField.AsVariant));
    AssertEquals('Value of the field class',cStampText+' 10:30',Text((lField as TSQLTimeStampOffsetField).Value));
    (lField as TSQLTimeStampField).DisplayFormat:='yyyy"-"mm';
    AssertEquals('display text','2024-02 +10:30',lField.DisplayText);
    lField.AsString:='2023/01/02 03:04 -00:30';
    AssertEquals('set by text','2023-1-2 3:4:0.0 0:-30',Text(lField.AsSQLTimeStampOffset));
    lField.AsDateTime:=lDate;
    AssertEquals('set by a date',Text(DateTimeToSQLTimeStampOffset(lDate)),Text(lField.AsSQLTimeStampOffset));
    AssertEquals('date read back',lDate,lField.AsDateTime,1E-9);
    lField.AsSQLTimeStamp:=cStamp;
    AssertEquals('set without an offset',cStampText+' 0:0',Text(lField.AsSQLTimeStampOffset));
    lField.AsVariant:=VarSQLTimeStampOffsetCreate(OffsetStamp);
    AssertEquals('set by a variant',cStampText+' 10:30',Text(lField.AsSQLTimeStampOffset));
    lField.AsVariant:=Null;
    AssertTrue('null after a null variant',lField.IsNull);
  finally
    lData.Free;
  end;
end;

procedure TTestSQLTimeStampFields.TestOtherFields;
var
  lData: TBufDataset;
begin
  lData:=NewDataset;
  try
    lData.FieldByName('S').AsSQLTimeStamp:=cStamp;
    AssertEquals('text','2024/02/29 13:14:15',lData.FieldByName('S').AsString);
    AssertEquals('text read','2024-2-29 13:14:15.0',Text(lData.FieldByName('S').AsSQLTimeStamp));
    lData.FieldByName('DT').AsSQLTimeStamp:=cStamp;
    AssertEquals('date',SQLTimeStampToDateTime(cStamp),lData.FieldByName('DT').AsDateTime,1E-9);
    AssertEquals('date read',cStampText,Text(lData.FieldByName('DT').AsSQLTimeStamp));
    lData.FieldByName('V').AsSQLTimeStamp:=cStamp;
    AssertTrue('variant',VarIsSQLTimeStamp(lData.FieldByName('V').AsVariant));
    AssertEquals('variant read',cStampText,Text(lData.FieldByName('V').AsSQLTimeStamp));
    CheckRefused(lData.FieldByName('N'));
  finally
    lData.Free;
  end;
end;

procedure TTestSQLTimeStampFields.TestParams;
var
  lData: TBufDataset;
  lParams: TParams;
  lParam,lOther: TParam;
  lStamp: TSQLTimeStamp;
  lOffset: TSQLTimeStampOffset;
begin
  lParams:=TParams.Create(nil);
  lData:=NewDataset;
  try
    lParam:=TParam.Create(lParams,ptInput);
    lOther:=TParam.Create(lParams,ptInput);
    AssertEquals('null',Text(NullSQLTimeStamp),Text(lParam.AsSQLTimeStamp));
    AssertEquals('null offset',Text(NullSQLTimeStampOffset),Text(lParam.AsSQLTimeStampOffset));
    // Without an offset
    lParam.AsSQLTimeStamp:=cStamp;
    AssertTrue('data type',lParam.DataType=ftTimeStamp);
    AssertTrue('bound',lParam.Bound);
    AssertEquals('value',cStampText,Text(lParam.AsSQLTimeStamp));
    AssertEquals('date',SQLTimeStampToDateTime(cStamp),lParam.AsDateTime,1E-9);
    AssertEquals('text','2024/02/29 13:14:15',lParam.AsString);
    AssertEquals('data size',SizeOf(TSQLTimeStamp),lParam.GetDataSize);
    lParam.GetData(@lStamp);
    AssertEquals('buffer',cStampText,Text(lStamp));
    lOther.DataType:=ftTimeStamp;
    lOther.SetData(@lStamp);
    AssertEquals('value from the buffer',cStampText,Text(lOther.AsSQLTimeStamp));
    lParam.AssignToField(lData.FieldByName('TS'));
    AssertEquals('time stamp field',cStampText,Text(lData.FieldByName('TS').AsSQLTimeStamp));
    lParam.AssignToField(lData.FieldByName('DT'));
    AssertEquals('date-time field',cStampText,Text(lData.FieldByName('DT').AsSQLTimeStamp));
    lOther.AssignFromField(lData.FieldByName('TS'));
    AssertTrue('data type from the field',lOther.DataType=ftTimeStamp);
    AssertEquals('value from the field',cStampText,Text(lOther.AsSQLTimeStamp));
    lOther.Clear;
    lOther.DataType:=ftUnknown;
    lOther.Value:=VarSQLTimeStampCreate(cStamp);
    AssertTrue('data type from a variant',lOther.DataType=ftTimeStamp);
    // The type for Oracle is kept, and so is the value if the type is changed
    lOther.DataType:=ftOraTimeStamp;
    AssertEquals('value with the type for Oracle',cStampText,Text(lOther.AsSQLTimeStamp));
    lOther.SetData(@lStamp);
    AssertTrue('type for Oracle after SetData',lOther.DataType=ftOraTimeStamp);
    lData.FieldByName('ORA').AsSQLTimeStamp:=cStamp;
    lOther.DataType:=ftUnknown;
    lOther.AssignFromField(lData.FieldByName('ORA'));
    AssertTrue('type for Oracle from a field',lOther.DataType=ftOraTimeStamp);
    AssertEquals('value for Oracle from a field',cStampText,Text(lOther.AsSQLTimeStamp));
    // A text stays one, also if it is no time stamp
    lOther.AsString:='text';
    lOther.DataType:=ftTimeStamp;
    AssertEquals('text with the type of a time stamp','text',lOther.AsString);
    lOther.AsString:='2024/02/29 13:14:15.167';
    lOther.DataType:=ftOraTimeStamp;
    AssertEquals('text read as a time stamp',cStampText,Text(lOther.AsSQLTimeStamp));
    lOther.AsInteger:=7;
    lOther.DataType:=ftTimeStamp;
    AssertEquals('number with the type of a time stamp','7',lOther.AsString);
    lOther.DataType:=ftUnknown;
    lOther.AsDateTime:=SQLTimeStampToDateTime(cStamp);
    lOther.DataType:=ftTimeStamp;
    AssertEquals('value of a date',cStampText,Text(lOther.AsSQLTimeStamp));
    lOther.DataType:=ftTimeStampOffset;
    AssertEquals('value as a local time',Text(LocalToOffset(cStamp)),Text(lOther.AsSQLTimeStampOffset));
    // With an offset
    lParam.AsSQLTimeStampOffset:=OffsetStamp;
    AssertTrue('data type with an offset',lParam.DataType=ftTimeStampOffset);
    AssertEquals('value with an offset',cStampText+' 10:30',Text(lParam.AsSQLTimeStampOffset));
    AssertEquals('data size with an offset',SizeOf(TSQLTimeStampOffset),lParam.GetDataSize);
    lParam.GetData(@lOffset);
    AssertEquals('buffer with an offset',cStampText+' 10:30',Text(lOffset));
    lOther.DataType:=ftTimeStampOffset;
    lOther.SetData(@lOffset);
    AssertEquals('value with an offset from the buffer',cStampText+' 10:30',Text(lOther.AsSQLTimeStampOffset));
    lParam.AssignToField(lData.FieldByName('OFS'));
    AssertEquals('offset field',cStampText+' 10:30',Text(lData.FieldByName('OFS').AsSQLTimeStampOffset));
    lParam.AssignToField(lData.FieldByName('DT'));
    AssertEquals('date-time field from an offset',SQLTimeStampOffsetToDateTime(OffsetStamp),lData.FieldByName('DT').AsDateTime,1E-9);
    lOther.AsString:='2024/02/29 13:14:15.167 +10:30';
    lOther.DataType:=ftTimeStampOffset;
    lOther.AssignToField(lData.FieldByName('OFS'));
    AssertEquals('offset field from a text',cStampText+' 10:30',Text(lData.FieldByName('OFS').AsSQLTimeStampOffset));
    lOther.Clear;
    lOther.AssignToField(lData.FieldByName('DT'));
    AssertEquals('date-time field from a cleared offset',0.0,lData.FieldByName('DT').AsDateTime,0);
    try
      lParam.AssignToField(lData.FieldByName('N'));
      Fail('an integer field takes an offset');
    except
      on E: EDatabaseError do;
    end;
    lOther.AssignFromField(lData.FieldByName('OFS'));
    AssertTrue('data type from the offset field',lOther.DataType=ftTimeStampOffset);
    AssertEquals('value from the offset field',cStampText+' 10:30',Text(lOther.AsSQLTimeStampOffset));
    lOther.Clear;
    lOther.DataType:=ftUnknown;
    lOther.Value:=VarSQLTimeStampOffsetCreate(OffsetStamp);
    AssertTrue('data type from a variant with an offset',lOther.DataType=ftTimeStampOffset);
    // Null
    lData.FieldByName('TS').Clear;
    lOther.AssignFromField(lData.FieldByName('TS'));
    AssertTrue('null from a field',lOther.IsNull);
    lOther.AssignToField(lData.FieldByName('OFS'));
    AssertTrue('null to a field',lData.FieldByName('OFS').IsNull);
  finally
    lData.Free;
    lParams.Free;
  end;
end;

procedure TTestSQLTimeStampFields.FillStamps(aData: TDataSet);
begin
  aData.FieldByName('TS').AsSQLTimeStamp:=cStamp;
  aData.FieldByName('OFS').AsSQLTimeStampOffset:=OffsetStamp;
  aData.FieldByName('ORA').AsSQLTimeStamp:=cStamp;
  aData.Post;
  aData.Append;
  aData.FieldByName('OFS').AsString:='2024/02/29 13:14:15.167 -00:30';
  aData.Post;
end;

procedure TTestSQLTimeStampFields.CheckStamps(const aWhat: string; aData: TDataSet);
begin
  aData.First;
  AssertEquals(aWhat+', time stamp',cStampText,Text(aData.FieldByName('TS').AsSQLTimeStamp));
  AssertEquals(aWhat+', offset',cStampText+' 10:30',Text(aData.FieldByName('OFS').AsSQLTimeStampOffset));
  AssertEquals(aWhat+', Oracle time stamp',cStampText,Text(aData.FieldByName('ORA').AsSQLTimeStamp));
  aData.Next;
  AssertTrue(aWhat+', null',aData.FieldByName('TS').IsNull);
  AssertEquals(aWhat+', offset west of UTC',cStampText+' 0:-30',Text(aData.FieldByName('OFS').AsSQLTimeStampOffset));
  aData.Next;
  AssertTrue(aWhat+', two records',aData.EOF);
end;

procedure TTestSQLTimeStampFields.TestStreaming;
var
  lData,lLoaded: TBufDataset;
  lStream: TMemoryStream;
  lFormat: TDataPacketFormat;
  lWhat,lXML: string;
begin
  for lFormat in [dfBinary,dfXML] do
    begin
    WriteStr(lWhat,lFormat);
    lStream:=TMemoryStream.Create;
    lData:=NewDataset;
    lLoaded:=TBufDataset.Create(nil);
    try
      FillStamps(lData);
      // A data packet does not depend on the format settings
      DefaultFormatSettings.TimeSeparator:='.';
      DefaultFormatSettings.ShortDateFormat:='dd/mm/yyyy';
      lData.SaveToStream(lStream,lFormat);
      lStream.Position:=0;
      lLoaded.LoadFromStream(lStream,lFormat);
      AssertTrue(lWhat+', type of the time stamp',lLoaded.FieldByName('TS').DataType=ftTimeStamp);
      AssertTrue(lWhat+', type of the offset',lLoaded.FieldByName('OFS').DataType=ftTimeStampOffset);
      AssertTrue(lWhat+', type of the Oracle time stamp',lLoaded.FieldByName('ORA').DataType=ftOraTimeStamp);
      CheckStamps(lWhat,lLoaded);
      if lFormat=dfXML then
        begin
        SetString(lXML,PAnsiChar(lStream.Memory),lStream.Size);
        AssertTrue('time stamp in XML',Pos('TS="20240229T13:14:15.167"',lXML)>0);
        AssertTrue('offset in XML',Pos('OFS="20240229T13:14:15.167 +10:30"',lXML)>0);
        end;
    finally
      SetFormats;
      lLoaded.Free;
      lData.Free;
      lStream.Free;
    end;
    end;
end;

procedure TTestSQLTimeStampFields.TestCopy;
var
  lSource,lBuf: TBufDataset;
  lMem: TMemDataset;
begin
  lSource:=TBufDataset.Create(nil);
  lMem:=TMemDataset.Create(nil);
  lBuf:=TBufDataset.Create(nil);
  try
    lSource.FieldDefs.Add('TS',ftTimeStamp);
    lSource.FieldDefs.Add('OFS',ftTimeStampOffset);
    lSource.FieldDefs.Add('ORA',ftOraTimeStamp);
    lSource.CreateDataset;
    lSource.Append;
    FillStamps(lSource);
    lMem.CopyFromDataset(lSource);
    AssertTrue('type of the Oracle time stamp',lMem.FieldByName('ORA').DataType=ftOraTimeStamp);
    CheckStamps('TMemDataset',lMem);
    lBuf.CopyFromDataset(lMem);
    CheckStamps('TBufDataset',lBuf);
  finally
    lBuf.Free;
    lMem.Free;
    lSource.Free;
  end;
end;

procedure TTestSQLTimeStampFields.CheckOrder(aData: TBufDataset; const aField, aExpected: string);
var
  lOrder: string;
begin
  aData.IndexFieldNames:=aField;
  aData.First;
  lOrder:='';
  while not aData.EOF do
    begin
    lOrder:=lOrder+aData.FieldByName('N').AsString;
    aData.Next;
    end;
  AssertEquals('order by '+aField,aExpected,lOrder);
end;

procedure TTestSQLTimeStampFields.TestIndex;
const
  // In UTC: 11:00, 10:00, 12:00
  cOffsets: array[1..5] of string = ('2024/02/29 11:00 +00:00','2024/02/29 12:00 +02:00','2024/02/29 11:30 -00:30',
    '1899/12/29 18:00 +00:00','1899/12/29 06:00 +00:00');
  cStamps: array[1..5] of string = ('2024/02/29 11:00','2024/03/01','2023/12/31 23:59','1899/12/29 18:00','1899/12/29 06:00');
var
  lData: TBufDataset;
  i: Integer;
begin
  lData:=NewDataset;
  try
    lData.Cancel;
    for i:=1 to 5 do
      begin
      lData.Append;
      lData.FieldByName('N').AsInteger:=i;
      lData.FieldByName('TS').AsString:=cStamps[i];
      lData.FieldByName('OFS').AsString:=cOffsets[i];
      lData.Post;
      end;
    CheckOrder(lData,'TS','54312');
    CheckOrder(lData,'OFS','54213');
    AssertTrue('Locate a time stamp',lData.Locate('TS',VarSQLTimeStampCreate('2024/03/01'),[]));
    AssertEquals('record of the time stamp',2,lData.FieldByName('N').AsInteger);
    AssertTrue('Locate a date',lData.Locate('TS',VarFromDateTime(EncodeDate(2024,2,29)+EncodeTime(11,0,0,0)),[]));
    AssertEquals('record of the date',1,lData.FieldByName('N').AsInteger);
    AssertTrue('Locate an offset',lData.Locate('OFS',VarSQLTimeStampOffsetCreate('2024/02/29 14:00 +02:00'),[]));
    AssertEquals('record of the offset',3,lData.FieldByName('N').AsInteger);
  finally
    lData.Free;
  end;
end;

initialization
  RegisterTest(TTestSqlTimSt);
  RegisterTest(TTestSQLTimeStampFields);
end.
