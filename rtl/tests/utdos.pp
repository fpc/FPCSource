{ Tests of the date, time, disk, file, path and execution routines of the Dos unit,
  and a check of the value of DosError. }
unit utdos;

{$mode objfpc}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.PUnit, utrtl;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, utrtl;
{$ENDIF FPC_DOTTEDUNITS}

// Verifies that DosError has the requested value
Function CheckDosError(Msg : String; err: Integer) : Boolean;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  TP.DOS;
{$ELSE FPC_DOTTEDUNITS}
uses
  Dos;
{$ENDIF FPC_DOTTEDUNITS}

const
  DataFile = 'DOSTEST.DAT';
  EmptyFile = 'DOSFILE';
  SubDir = 'DOSDIR';
  DataSize = 1792;
  ExecMarker = '-dosexec';
  ExecCode = 213;

Function CheckDosError(Msg : String; err: Integer) : Boolean;

 var
  x : integer;
  s :string;
 Begin
  x := DosError;
  case x of
  0 : s := '(0): No Error.';
  2 : s := '(2): File not found.';
  3 : s := '(3): Path not found.';
  5 : s := '(5): Access Denied.';
  6 : s := '(6): Invalid File Handle.';
  8 : s := '(8): Not enough memory.';
  10 : s := '(10) : Invalid Environment.';
  11 : s := '(11) : Invalid format.';
  18 : s := '(18) : No more files.';
  else
   begin
    Str (X, S);
    s := '(' + s + ') - INVALID DOSERROR';
   end
  end;
  Result:=AssertEquals(Msg+': Value of DOSError ('+S+')',Err,X);
 end;


Function TestCBreak : TTestString;

var
  B : Boolean;

begin
  Result:='';
  SetCBreak(True);
  if not CheckDosError('SetCBreak(True)',0) then exit;
  B:=False;
  GetCBreak(B);
  if not CheckDosError('GetCBreak',0) then exit;
  if not AssertTrue('GetCBreak after SetCBreak(True)',B) then exit;
{$IFDEF GO32V2}
  SetCBreak(False);
  if not CheckDosError('SetCBreak(False)',0) then exit;
  GetCBreak(B);
  if not CheckDosError('GetCBreak',0) then exit;
  AssertFalse('GetCBreak after SetCBreak(False)',B);
{$ENDIF}
end;


Function TestDosVersion : TTestString;

var
  V : Word;

begin
  Result:='';
  V:=DosVersion;
  if not CheckDosError('DosVersion',0) then exit;
{$IF DEFINED(UNIX) or DEFINED(WINDOWS) or DEFINED(GO32V2) or DEFINED(MSDOS)}
  AssertTrue('Major version',Lo(V)>0);
{$ENDIF}
end;


// Number of days since the start of the calendar
Function DayNumber(aYear,aMonth,aDay : Word) : LongInt;

var
  lYear,lMonth : LongInt;

begin
  lYear:=aYear;
  lMonth:=aMonth;
  if lMonth<3 then
    begin
    Dec(lYear);
    Inc(lMonth,12);
    end;
  Result:=365*lYear+lYear div 4-lYear div 100+lYear div 400+(153*(lMonth-3)+2) div 5+aDay;
end;


Function TestDate : TTestString;

var
  Year,Month,Day,WeekDay : Word;

begin
  Result:='';
  GetDate(Year,Month,Day,WeekDay);
  if not CheckDosError('GetDate',0) then exit;
  if not AssertTrue('Valid date',(Year>=1980) and (Month in [1..12]) and (Day in [1..31])) then exit;
  AssertEquals('Day of the week, Sunday is 0',(DayNumber(Year,Month,Day)+2) mod 7,WeekDay);
end;


Function TestTime : TTestString;

var
  Hour,Minute,Second,Sec100 : Word;

begin
  Result:='';
  GetTime(Hour,Minute,Second,Sec100);
  if not CheckDosError('GetTime',0) then exit;
  if not AssertTrue('Hour',Hour<24) then exit;
  if not AssertTrue('Minute',Minute<60) then exit;
  if not AssertTrue('Second',Second<60) then exit;
  AssertTrue('Hundredths of a second',Sec100<100);
end;


{$IFDEF GO32V2}
Function TestSetDate : TTestString;

var
  Year,Month,Day,WeekDay : Word;

  Function CheckDate(Const Msg : String; Y,M,D : Word) : Boolean;

  var
    Y1,M1,D1,W1 : Word;

  begin
    Result:=CheckDosError(Msg,0);
    GetDate(Y1,M1,D1,W1);
    Result:=Result and AssertEquals(Msg+', year',Y,Y1) and AssertEquals(Msg+', month',M,M1) and AssertEquals(Msg+', day',D,D1);
  end;

begin
  Result:='';
  GetDate(Year,Month,Day,WeekDay);
  SetDate(Year,Month,Day);
  if not CheckDate('Same date',Year,Month,Day) then exit;
  SetDate(98,Month,Day);
  if not CheckDate('Invalid year',Year,Month,Day) then exit;
  SetDate(Year,Month,255);
  if not CheckDate('Invalid day',Year,Month,Day) then exit;
  SetDate(Year,13,Day);
  if not CheckDate('Invalid month',Year,Month,Day) then exit;
  SetDate(1998,1,1);
  if not CheckDate('Other date',1998,1,1) then
    begin
    SetDate(Year,Month,Day);
    exit;
    end;
  SetDate(Year,Month,Day);
  CheckDate('Restored date',Year,Month,Day);
end;


Function TestSetTime : TTestString;

var
  Hour,Minute,Second,Sec100 : Word;
  Hour1,Minute1,Second1,Sec1001 : Word;

begin
  Result:='';
  GetTime(Hour,Minute,Second,Sec100);
  SetTime(36,Minute,Second,Sec100);
  if not CheckDosError('Invalid hour',0) then exit;
  SetTime(Hour,32000,Second,Sec100);
  if not CheckDosError('Invalid minute',0) then exit;
  SetTime(0,0,0,0);
  GetTime(Hour1,Minute1,Second1,Sec1001);
  SetTime(Hour,Minute,Second,Sec100);
  if not CheckDosError('Restored time',0) then exit;
  if not AssertEquals('Hour',0,Hour1) then exit;
  AssertEquals('Minute',0,Minute1);
end;
{$ENDIF GO32V2}


// Checks that aTime has the fields of aExpected
Function CheckPacked(Const Msg : String; aTime : LongInt; Const aExpected : DateTime) : Boolean;

var
  DT : DateTime;

begin
  FillChar(DT,SizeOf(DT),0);
  UnpackTime(aTime,DT);
  Result:=AssertEquals(Msg+', year',aExpected.Year,DT.Year)
    and AssertEquals(Msg+', month',aExpected.Month,DT.Month)
    and AssertEquals(Msg+', day',aExpected.Day,DT.Day)
    and AssertEquals(Msg+', hour',aExpected.Hour,DT.Hour)
    and AssertEquals(Msg+', minute',aExpected.Min,DT.Min)
    and AssertEquals(Msg+', second',aExpected.Sec,DT.Sec);
end;


// Returns a date and time record
Function MakeDateTime(Year,Month,Day,Hour,Min,Sec : Word) : DateTime;

begin
  Result.Year:=Year;
  Result.Month:=Month;
  Result.Day:=Day;
  Result.Hour:=Hour;
  Result.Min:=Min;
  Result.Sec:=Sec;
end;


Function TestPackTime : TTestString;

var
  DT : DateTime;
  T : LongInt;

begin
  Result:='';
  DT:=MakeDateTime(1998,1,28,0,0,0);
  PackTime(DT,T);
  if not CheckPacked('Start of a day',T,DT) then exit;
  DT:=MakeDateTime(2023,12,31,23,59,58);
  PackTime(DT,T);
  if not CheckPacked('End of a year',T,DT) then exit;
  DT.Sec:=59;
  PackTime(DT,T);
  DT.Sec:=58;
  CheckPacked('Odd second',T,DT);
end;


Function TestDisk : TTestString;

{$IFDEF UNIX}
var
  Root,Missing : Byte;
{$ENDIF}

begin
  Result:='';
{$IF DEFINED(UNIX) or DEFINED(WINDOWS)}
  if not AssertTrue('Size of the current disk',DiskSize(0)>0) then exit;
  if not AssertTrue('Free space of the current disk',(DiskFree(0)>=0) and (DiskFree(0)<=DiskSize(0))) then exit;
  if not AssertTrue('Size of disk 3',DiskSize(3)>0) then exit;
  if not AssertTrue('Free space of disk 3',(DiskFree(3)>=0) and (DiskFree(3)<=DiskSize(3))) then exit;
{$ENDIF}
{$IFDEF UNIX}
  Root:=AddDisk('/');
  if not AssertEquals('Size of an added disk',DiskSize(3),DiskSize(Root)) then exit;
  Missing:=AddDisk('/nosuchdirectory');
  if not AssertTrue('Other number for the next disk',Missing<>Root) then exit;
  if not AssertEquals('Size of a missing disk',-1,DiskSize(Missing)) then exit;
  if not AssertEquals('Free space of a missing disk',-1,DiskFree(Missing)) then exit;
  if not AssertEquals('Size of a disk that was not added',-1,DiskSize(26)) then exit;
  if not AssertEquals('Size of a disk above the last one',-1,DiskSize(255)) then exit;
  AssertEquals('Free space of a disk above the last one',-1,DiskFree(255));
{$ENDIF}
end;


Function TestExec : TTestString;

begin
  Result:='';
  SwapVectors;
  Exec(ParamStr(0),ExecMarker+' -good -day');
  SwapVectors;
  if not CheckDosError('Exec',0) then exit;
  AssertEquals('Exit code',ExecCode,DosExitCode);
end;


// Splits aDir+aName+aExt and checks the parts
Function CheckSplit(Const aDir,aName,aExt : String) : Boolean;

var
  D : DirStr;
  N : NameStr;
  E : ExtStr;
  P : String;

begin
  D:='Garbage';
  N:='Garbage';
  E:='GAR';
  P:=aDir+aName+aExt;
  FSplit(P,D,N,E);
  Result:=AssertEquals('Directory of "'+P+'"',aDir,D)
    and AssertEquals('Name of "'+P+'"',aName,N)
    and AssertEquals('Extension of "'+P+'"',aExt,E);
end;


Function TestFSplit : TTestString;

const
  Sep = DirectorySeparator;

var
  D : DirStr;
  N : NameStr;
  E : ExtStr;
  P : String;

begin
  Result:='';
  if not CheckSplit('','','') then exit;
  if not CheckSplit('','*','') then exit;
  if not CheckSplit(Sep+'usr'+Sep+'local'+Sep+'bin'+Sep,'ppc','.so') then exit;
  if not CheckSplit(Sep+'usr'+Sep+'bin.1'+Sep,'ppc','') then exit;
{$IF NOT DEFINED(GO32V2) and NOT DEFINED(MSDOS)}
  if not CheckSplit('','mtools.tar','.gz') then exit;
{$ENDIF}
  P:=ParamStr(0);
  FSplit(P,D,N,E);
  AssertEquals('Parts of ParamStr(0)',P,D+N+E);
end;


Function TestFTime : TTestString;

var
  F : File;
  T : LongInt;
  Old : DateTime;

  Function CheckSet(Const Msg : String; DT : DateTime) : Boolean;

  begin
    PackTime(DT,T);
    SetFTime(F,T);
    Result:=CheckDosError(Msg+', SetFTime',0);
    T:=0;
    GetFTime(F,T);
    Result:=Result and CheckDosError(Msg+', GetFTime',0) and CheckPacked(Msg,T,DT);
  end;

begin
  Result:='';
  Assign(F,'x');
  GetFTime(F,T);
{$IFDEF MACOS}
  if not CheckDosError('File that is not open',2) then exit;
{$ELSE}
  if not CheckDosError('File that is not open',6) then exit;
{$ENDIF}
  Assign(F,DataFile);
  Reset(F,1);
  GetFTime(F,T);
  if CheckDosError('Open file',0) then
    begin
    UnpackTime(T,Old);
    if CheckSet('Other time',MakeDateTime(1998,1,28,0,0,0)) then
      CheckSet('Restored time',Old);
    end;
  Close(F);
end;


// Checks that no file matches aMask
Function CheckNotFound(Const aMask : String; aAttr : Word; aError : Integer) : Boolean;

var
  Search : SearchRec;

begin
  FindFirst(aMask,aAttr,Search);
  Result:=CheckDosError('FindFirst with "'+aMask+'"',aError);
  FindClose(Search);
end;


// Searches aName with aMask
Function FindName(Const aMask : String; aAttr : Word; Const aName : String; out aSearch : SearchRec) : Boolean;

begin
  FindFirst(aMask,aAttr,aSearch);
  while (DosError=0) and (aSearch.Name<>aName) do
    FindNext(aSearch);
  Result:=DosError=0;
  FindClose(aSearch);
end;


Function TestFindMissing : TTestString;

begin
  Result:='';
  if not CheckNotFound('',AnyFile,3) then exit;
{$IFDEF GO32V2}
  if not CheckNotFound('',VolumeID,3) then exit;
{$ENDIF}
  if not CheckNotFound('zz.dat',AnyFile,18) then exit;
  if not CheckNotFound('zz.dat',VolumeID,18) then exit;
  if not CheckNotFound('zz.dat',Directory,18) then exit;
  CheckNotFound('zz*.dat',AnyFile,18);
end;


Function TestFindFile : TTestString;

var
  Year,Month,Day,WeekDay : Word;

  Function CheckFound(Const aMask : String; aAttr : Word) : Boolean;

  var
    Search : SearchRec;
    DT : DateTime;

  begin
    Result:=AssertTrue('File found with '+aMask,FindName(aMask,aAttr,DataFile,Search))
      and AssertEquals('Size, found with '+aMask,DataSize,Search.Size)
      and AssertEquals('Directory attribute, found with '+aMask,0,Search.Attr and Directory);
    if not Result then
      exit;
    UnpackTime(Search.Time,DT);
    Result:=AssertTrue('Date, found with '+aMask,Abs(DayNumber(Year,Month,Day)-DayNumber(DT.Year,DT.Month,DT.Day))<=1);
  end;

begin
  Result:='';
  GetDate(Year,Month,Day,WeekDay);
  if not CheckFound('*.DAT',AnyFile) then exit;
  if not CheckFound('*.DAT',Archive+Directory) then exit;
  if not CheckFound('*.D??',AnyFile) then exit;
  CheckFound(DataFile,AnyFile);
end;


Function TestFindAll : TTestString;

var
  Search : SearchRec;
  Year,Month,Day,WeekDay,Hour,Minute,Second,Sec100 : Word;
  IsDir,FoundFile,FoundDir : Boolean;

begin
  Result:='';
  FoundFile:=False;
  FoundDir:=False;
  FindFirst('*',Archive+Directory,Search);
  while DosError=0 do
    begin
    GetDate(Year,Month,Day,WeekDay);
    GetTime(Hour,Minute,Second,Sec100);
    IsDir:=(Search.Attr and Directory)<>0;
    if Search.Name=EmptyFile then
      FoundFile:=not IsDir
    else if Search.Name=SubDir then
      FoundDir:=IsDir;
    FindNext(Search);
    end;
  if not CheckDosError('End of the search',18) then exit;
  FindClose(Search);
  if not AssertTrue('File',FoundFile) then exit;
  if not AssertTrue('Directory',FoundDir) then exit;
{$IFNDEF WINCE}
  if not AssertTrue('Current directory',FindName(SubDir+DirectorySeparator+'*',Archive+Directory,'.',Search)) then exit;
  if not AssertTrue('Attribute of the current directory',(Search.Attr and Directory)<>0) then exit;
  if not AssertTrue('Parent directory',FindName(SubDir+DirectorySeparator+'*',Archive+Directory,'..',Search)) then exit;
  AssertTrue('Attribute of the parent directory',(Search.Attr and Directory)<>0);
{$ENDIF}
end;


{$IFDEF GO32V2}
Function TestWithoutLFN : TTestString;

var
  Search : SearchRec;
  D : DirStr;
  N : NameStr;
  E : ExtStr;
  OldLFN,OldPreserving,Found : Boolean;
  OldMask : String;

begin
  OldLFN:=LFNSupport;
  OldPreserving:=FileNameCasePreserving;
  OldMask:=AllFilesMask;
  LFNSupport:=False;
  FileNameCaseSensitive:=False;
  FileNameCasePreserving:=False;
  AllFilesMask:='*.*';
  try
    Result:=TestFindMissing;
    if Result='' then
      Result:=TestFindFile;
    if Result='' then
      Result:=TestFindAll;
    if not AssertTrue('Current directory with ???',FindName('???',AnyFile,'.',Search)) then exit;
    if not AssertTrue('Parent directory with ???',FindName('???',AnyFile,'..',Search)) then exit;
    Found:=False;
    FindFirst('C:\*.*',Directory+VolumeID,Search);
    while (DosError=0) and not Found do
      begin
      Found:=(Search.Attr and VolumeID)<>0;
      FindNext(Search);
      end;
    FindClose(Search);
    if not AssertTrue('Volume name',Found) then exit;
    FSplit('..',D,N,E);
    if not AssertEquals('Directory of ..','',D) then exit;
    if not AssertEquals('Name of ..','',N) then exit;
    AssertEquals('Extension of ..','..',E);
  finally
    LFNSupport:=OldLFN;
    FileNameCasePreserving:=OldPreserving;
    AllFilesMask:=OldMask;
  end;
end;
{$ENDIF GO32V2}


// Creates the files and the directory of the file tests
Function SetupFiles : TTestString;

var
  F : File;
  Data : Array[1..DataSize] of Byte;

begin
  Result:='';
{$IFDEF MACOS}
  PathTranslation:=True;
{$ENDIF}
  FillChar(Data,SizeOf(Data),1);
  Assign(F,DataFile);
  Rewrite(F,1);
  BlockWrite(F,Data,SizeOf(Data));
  Close(F);
  Assign(F,EmptyFile);
  Rewrite(F,1);
  Close(F);
  MkDir(SubDir);
end;


// Removes the files and the directory of the file tests
Function TearDownFiles : TTestString;

var
  F : File;

begin
  Result:='';
  RmDir(SubDir);
  Assign(F,DataFile);
  Erase(F);
  Assign(F,EmptyFile);
  Erase(F);
end;


Procedure RegisterTests;

var
  P : PSuite;

begin
  DosTest('CBreak',@TestCBreak);
  DosTest('DosVersion',@TestDosVersion);
  DosTest('GetDate',@TestDate);
  DosTest('GetTime',@TestTime);
{$IFDEF GO32V2}
  DosTest('SetDate',@TestSetDate);
  DosTest('SetTime',@TestSetTime);
{$ENDIF}
  DosTest('PackTime',@TestPackTime);
  DosTest('Disk',@TestDisk);
{$IFNDEF MACOS}
  DosTest('Exec',@TestExec);
{$ENDIF}
  DosTest('FSplit',@TestFSplit);
  P:=AddSuite('Files',@SetupFiles,@TearDownFiles,EnsureSuite('Dos'));
  AddTest('FTime',@TestFTime,P);
  AddTest('FindMissing',@TestFindMissing,P);
  AddTest('FindFile',@TestFindFile,P);
  AddTest('FindAll',@TestFindAll,P);
{$IFDEF GO32V2}
  AddTest('WithoutLFN',@TestWithoutLFN,P);
{$ENDIF}
end;


initialization
  if ParamStr(1)=ExecMarker then
    if (ParamCount=3) and (ParamStr(2)='-good') and (ParamStr(3)='-day') then
      Halt(ExecCode)
    else
      Halt(1);
  RegisterTests;
end.
