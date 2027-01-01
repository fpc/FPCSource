{ Tests of the date, time and time zone routines of Unix, of the pseudo
  terminals of Unix98PTY, and of the code page names of UnixCP. }
unit utunix;

{$mode objfpc}{$H+}

interface

implementation

{$IF DEFINED(LINUX) or DEFINED(BSD) or DEFINED(AIX)}
  {$DEFINE HASTIMEZONES}
{$ENDIF}
{$IF DEFINED(LINUX) or DEFINED(FREEBSD) or DEFINED(NETBSD) or DEFINED(OPENBSD)}
  {$DEFINE HASUNIX98PTY}
{$ENDIF}

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.PUnit, utrtl, {$IFDEF HASUNIX98PTY}UnixApi.Unix98.PTY, {$ENDIF}UnixApi.Base, UnixApi.Unix, UnixApi.CP;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, punit, utrtl, {$IFDEF HASUNIX98PTY}unix98pty, {$ENDIF}BaseUnix, Unix, unixcp;
{$ENDIF FPC_DOTTEDUNITS}

{$IFDEF HASTIMEZONES}
type
  TTransition = record
    Time: Int64;
    TypeIdx: Byte;
  end;


// Returns a date and time as text
function DateTimeText(y, mo, d, h, mi, s: Word): string;

begin
  Result:=Format('%.4d-%.2d-%.2d %.2d:%.2d:%.2d',[y,mo,d,h,mi,s]);
end;


// Returns aEpoch as text in universal time
function UniversalText(aEpoch: Int64): string;

var
  y, mo, d, h, mi, s: Word;

begin
  EpochToUniversal(aEpoch,y,mo,d,h,mi,s);
  Result:=DateTimeText(y,mo,d,h,mi,s);
end;


// Returns aEpoch as text in local time
function LocalText(aEpoch: Int64): string;

var
  y, mo, d, h, mi, s: Word;

begin
  EpochToLocal(aEpoch,y,mo,d,h,mi,s);
  Result:=DateTimeText(y,mo,d,h,mi,s);
end;


Function TestEpoch : TTestString;

begin
  Result:='';
  AssertEquals('After 2038','2470-07-26 09:18:13',UniversalText(15796372693));
  AssertEquals('One second before 1970','1969-12-31 23:59:59',UniversalText(-1));
  AssertEquals('One day before 1970','1969-12-31 00:00:00',UniversalText(-86400));
  AssertEquals('Local time before 1970','1965-02-03 04:05:06',LocalText(LocalToEpoch(1965,2,3,4,5,6)));
  AssertEquals('Local time after 2038','2345-12-12 04:45:49',LocalText(LocalToEpoch(2345,12,12,4,45,49)));
end;


// Checks the offset in hours of a time in the current time zone
procedure CheckHours(aExpected: Integer; aYear, aMonth, aDay, aHour, aMinute: Word; aUTC: Boolean);

var
  lTime: Int64;
  lInfo: TTZInfo;
  lText: string;

begin
  lText:=DateTimeText(aYear,aMonth,aDay,aHour,aMinute,0);
  lInfo:=Default(TTZInfo);
  lTime:=UniversalToEpoch(aYear,aMonth,aDay,aHour,aMinute,0);
  AssertTrue(lText+' is defined',GetLocalTimezone(lTime,aUTC,lInfo));
  if not aUTC then
    Dec(lTime,lInfo.seconds);
  AssertTrue(lText+' is in the returned period',(lInfo.validsince<=lTime) and (lTime<lInfo.validuntil));
  AssertEquals('The offset at '+lText,aExpected*3600,Int64(lInfo.seconds));
end;


Function TestTimezoneVienna : TTestString;

var
  lInfo: TTZInfo;

begin
  Result:='';
  AssertTrue('Read Europe/Vienna',ReadTimezoneFile('Europe/Vienna'));
  CheckHours(1,2019,03,31,1,59,False);
  lInfo:=Default(TTZInfo);
  AssertFalse('2019-03-31 02:30 is skipped',GetLocalTimezone(UniversalToEpoch(2019,03,31,2,30,0),False,lInfo));
  CheckHours(2,2019,03,31,3,0,False);
  CheckHours(2,2019,10,27,1,59,False);
  CheckHours(1,2019,10,27,3,0,False);
  CheckHours(1,2019,03,31,0,59,True);
  CheckHours(2,2019,03,31,1,0,True);
  CheckHours(2,2019,10,27,0,59,True);
  CheckHours(1,2019,10,27,1,0,True);
end;


Function TestTimezoneMoscow : TTestString;

begin
  Result:='';
  AssertTrue('Read Europe/Moscow',ReadTimezoneFile('Europe/Moscow'));
  { daylight saving time until the last Sunday of September }
  CheckHours(3,1994,03,26,0,0,True);
  CheckHours(4,1994,03,27,0,0,True);
  CheckHours(4,1994,09,24,0,0,True);
  CheckHours(3,1994,09,25,0,0,True);
  { daylight saving time until the last Sunday of October }
  CheckHours(3,1996,03,30,0,0,True);
  CheckHours(4,1996,03,31,0,0,True);
  CheckHours(4,1996,10,26,0,0,True);
  CheckHours(3,1996,10,27,0,0,True);
  { UTC+4 all year }
  CheckHours(3,2011,03,26,0,0,True);
  CheckHours(4,2011,03,27,0,0,True);
  CheckHours(4,2011,09,01,0,0,True);
  CheckHours(4,2011,11,01,0,0,True);
  CheckHours(4,2012,06,01,0,0,True);
  { UTC+3 all year }
  CheckHours(4,2014,10,25,0,0,True);
  CheckHours(3,2014,10,26,0,0,True);
  CheckHours(3,2021,03,31,0,0,True);
end;


{ Writes a version 1 TZif file aFileName with type 0 'GMT' (UTC+0), type 1 'CET' (UTC+1)
  and the transitions aTransitions. }
procedure WriteZone(const aFileName: string; const aTransitions: array of TTransition);

const
  ZoneNames: array[0..7] of Byte = (Ord('G'),Ord('M'),Ord('T'),0,Ord('C'),Ord('E'),Ord('T'),0);
  Magic: array[0..3] of Byte = (Ord('T'),Ord('Z'),Ord('i'),Ord('f'));

var
  lBuf: TBytes;


  // Appends aValue to the buffer
  procedure AddByte(aValue: Byte);

  begin
    SetLength(lBuf,Length(lBuf)+1);
    lBuf[High(lBuf)]:=aValue;
  end;


  // Appends aValue in big-endian order to the buffer
  procedure AddLong(aValue: Longint);

  begin
    AddByte(Byte(aValue shr 24));
    AddByte(Byte(aValue shr 16));
    AddByte(Byte(aValue shr 8));
    AddByte(Byte(aValue));
  end;


var
  i: Integer;
  lHandle: THandle;

begin
  lBuf:=nil;
  for i:=0 to High(Magic) do
    AddByte(Magic[i]);
  for i:=0 to 15 do
    AddByte(0);
  AddLong(0);
  AddLong(0);
  AddLong(0);
  AddLong(Length(aTransitions));
  AddLong(2);
  AddLong(Length(ZoneNames));
  for i:=0 to High(aTransitions) do
    AddLong(Longint(aTransitions[i].Time));
  for i:=0 to High(aTransitions) do
    AddByte(aTransitions[i].TypeIdx);
  AddLong(0);
  AddByte(0);
  AddByte(0);
  AddLong(3600);
  AddByte(0);
  AddByte(4);
  for i:=0 to High(ZoneNames) do
    AddByte(ZoneNames[i]);
  lHandle:=FileCreate(aFileName);
  AssertTrue('Create '+aFileName,lHandle<>THandle(-1));
  FileWrite(lHandle,lBuf[0],Length(lBuf));
  FileClose(lHandle);
end;


// Returns a transition record
function Transition(aTime: Int64; aTypeIdx: Byte): TTransition;

begin
  Result.Time:=aTime;
  Result.TypeIdx:=aTypeIdx;
end;


// Writes a time zone file with aTransitions and reads it
procedure UseZone(const aTransitions: array of TTransition);

var
  lFile: string;

begin
  lFile:=IncludeTrailingPathDelimiter(GetTempDir(False))+'utunix-'+IntToStr(FpGetPid);
  WriteZone(lFile,aTransitions);
  AssertTrue('Read the time zone file',ReadTimezoneFile(AnsiString(lFile)));
end;


// Returns the offset in seconds that GetLocalTimezone gives for aTimer
function OffsetAt(aTimer: Int64; aIsUTC: Boolean): Int64;

var
  lInfo: TTZInfo;

begin
  lInfo:=Default(TTZInfo);
  AssertTrue('GetLocalTimezone',GetLocalTimezone(aTimer,aIsUTC,lInfo));
  Result:=lInfo.seconds;
end;


// Returns the offset in seconds that EpochToLocal applies to aEpoch
function EpochToLocalOffset(aEpoch: Int64): Int64;

var
  y, mo, d, h, mi, s: Word;

begin
  EpochToLocal(aEpoch,y,mo,d,h,mi,s);
  Result:=UniversalToEpoch(y,mo,d,h,mi,s)-aEpoch;
end;


// Sets the cached time zone info to a period that ended before aNow, named 'STALE'
procedure SetStaleTZInfo(aNow: Int64);

var
  lInfo: TTZInfo;
  lInfoEx: TTZInfoEx;

begin
  lInfo:=Default(TTZInfo);
  lInfo.seconds:=7200;
  lInfo.validsince:=aNow-100000;
  lInfo.validuntil:=aNow-100;
  lInfoEx:=Default(TTZInfoEx);
  lInfoEx.name[False]:='STALE';
  lInfoEx.name[True]:='STALE';
  SetTZInfo(lInfo,lInfoEx);
end;


Function TestTimezoneFirstTransition : TTestString;

var
  lTime: Int64;
  lInfo: TTZInfo;

begin
  Result:='';
  { UTC+0 until one hour from now, then UTC+1 }
  lTime:=fpTime+3600;
  UseZone([Transition(lTime,1)]);
  lInfo:=TZInfo;
  AssertEquals('The current offset',0,Int64(lInfo.seconds));
  AssertEquals('The cached period ends at the transition',lTime,lInfo.validuntil);
  AssertEquals('One minute before the transition',0,OffsetAt(lTime-60,True));
  AssertEquals('One minute after the transition',3600,OffsetAt(lTime+60,True));
  AssertEquals('A local time after the transition',3600,OffsetAt(lTime+3600+60,False));
  AssertEquals('EpochToLocal after the transition',3600,EpochToLocalOffset(lTime+60));
end;


Function TestTimezoneRenewal : TTestString;

var
  lNow: Int64;
  lInfo: TTZInfo;

begin
  Result:='';
  lNow:=fpTime;
  { UTC+1 from one day ago until one day from now, UTC+0 before and after }
  UseZone([Transition(lNow-86400,1),Transition(lNow+86400,0)]);
  SetStaleTZInfo(lNow);
  AssertEquals('The offset before the current period',0,OffsetAt(lNow-2*86400,True));
  AssertEquals('A lookup before the expired period keeps the cache','STALE',string(TZInfoEx.name[False]));
  AssertEquals('The offset after the current period',0,OffsetAt(lNow+2*86400,True));
  AssertEquals('A lookup after now keeps the cache','STALE',string(TZInfoEx.name[False]));
  AssertEquals('EpochToLocal of the current time',3600,EpochToLocalOffset(fpTime));
  AssertEquals('A lookup of the current time renews the cache','CET',string(TZInfoEx.name[False]));
  lInfo:=TZInfo;
  AssertEquals('The offset of the renewed cache',3600,Int64(lInfo.seconds));
  AssertEquals('The start of the renewed cache',lNow-86400,lInfo.validsince);
  AssertEquals('The end of the renewed cache',lNow+86400,lInfo.validuntil);
  SetStaleTZInfo(lNow);
  lInfo:=TZInfo;
  AssertEquals('TZInfo renews the offset of an expired period',3600,Int64(lInfo.seconds));
  AssertEquals('TZInfo renews the end of an expired period',lNow+86400,lInfo.validuntil);
  AssertEquals('TZInfo renews the names of an expired period','CET',string(TZInfoEx.name[False]));
end;


// Removes the time zone file and reads the time zone of the system again
Function TearDownTimezone : TTestString;

begin
  Result:='';
  DeleteFile(IncludeTrailingPathDelimiter(GetTempDir(False))+'utunix-'+IntToStr(FpGetPid));
  ReReadLocalTime;
end;
{$ENDIF HASTIMEZONES}


{$IFDEF HASUNIX98PTY}
Function TestOpenPTY : TTestString;

var
  lMaster, lSlave: cint;
  lName: PAnsiChar;

begin
  Result:='';
  lMaster:=fpposix_openpt(O_RDWR or O_NOCTTY);
  AssertTrue('Open the master',lMaster>=0);
  try
    AssertEquals('The access mode of the master',O_RDWR,fpFcntl(lMaster,F_GETFL) and 3);
    AssertEquals('fpgrantpt',0,fpgrantpt(lMaster));
    AssertEquals('fpunlockpt',0,fpunlockpt(lMaster));
    lName:=fpptsname(lMaster);
    AssertTrue('fpptsname returns a name',Assigned(lName));
    lSlave:=fpOpen(lName,O_RDWR or O_NOCTTY);
    AssertTrue('Open the slave',lSlave>=0);
    fpClose(lSlave);
  finally
    fpClose(lMaster);
  end;
end;
{$ENDIF}


Function TestGetCodepageByName : TTestString;

begin
  Result:='';
  AssertEquals('cp1250',1250,GetCodepageByName('cp1250'));
  AssertEquals('CP1250',1250,GetCodepageByName('CP1250'));
  AssertEquals('An unknown name',CP_NONE,GetCodepageByName('cpunknown'));
end;


var
  Suite : PSuite;

initialization
{$IFDEF HASTIMEZONES}
  Suite:=EnsureSuite('Unix');
  AddTest('Epoch',@TestEpoch,Suite);
  Suite:=AddSuite('Timezone',nil,@TearDownTimezone,Suite,True);
  AddTest('Vienna',@TestTimezoneVienna,Suite);
  AddTest('Moscow',@TestTimezoneMoscow,Suite);
  AddTest('FirstTransition',@TestTimezoneFirstTransition,Suite);
  AddTest('Renewal',@TestTimezoneRenewal,Suite);
{$ENDIF}
{$IFDEF HASUNIX98PTY}
  Suite:=EnsureSuite('Unix98PTY');
  AddTest('OpenPTY',@TestOpenPTY,Suite);
{$ENDIF}
  Suite:=EnsureSuite('UnixCP');
  AddTest('GetCodepageByName',@TestGetCodepageByName,Suite);
end.
