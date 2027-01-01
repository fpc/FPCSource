{ Helper routines for the RTL unit tests.
  Global RTL settings are saved before each test and restored after it. }
unit utrtl;

{$mode objfpc}{$H+}

interface

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.PUnit;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit;
{$ENDIF FPC_DOTTEDUNITS}

// Returns suite aName, creating it when needed
Function EnsureSuite(Const AName : ShortString) : PSuite;
// Adds a test to the SysUtils suite
Function SysUtilsTest(Const ATestName : ShortString; ARun : TTestRun) : PTest;
Function SysUtilsTest(Const ATestName : ShortString; ARun : TTestRunProc) : PTest;
// Adds a test to the Dos suite
Function DosTest(Const ATestName : ShortString; ARun : TTestRun) : PTest;
{$IFDEF UNIX}
// Adds a test that runs in a forked child process
Function AddChildTest(Const ATestName : ShortString; ARun : TTestRun; ASuite : PSuite) : PTest;
{$ENDIF UNIX}
// Value of the debug setting in punit.cfg
Function ShowDebugOutput : Boolean;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  {$IFDEF UNIX}UnixApi.Base, {$ENDIF}System.SysUtils, System.Math;
{$ELSE FPC_DOTTEDUNITS}
uses
  {$IFDEF UNIX}BaseUnix, {$ENDIF}SysUtils, Math;
{$ENDIF FPC_DOTTEDUNITS}

Type
  TRTLState = record
    DirSeparators : TSysCharSet;
    DriveSeparators : TSysCharSet;
    CaseSensitive : Boolean;
    Settings : TFormatSettings;
    Mask : TFPUExceptionMask;
    RoundMode : TFPURoundingMode;
    CurrentDir : String;
    SystemCodePage : TSystemCodePage;
    FileSystemCodePage : TSystemCodePage;
    RTLFileSystemCodePage : TSystemCodePage;
  end;

Var
  State : TRTLState;
  OldStartHandler : TTestStartHandler;
  OldCompleteHandler : TTestCompleteHandler;
  ReadDebug : Boolean;
  ShowDebug : Boolean;

// Saves the global settings
Procedure SaveState(ATest : PTest; ASuite : PSuite);

begin
  State.DirSeparators:=AllowDirectorySeparators;
  State.DriveSeparators:=AllowDriveSeparators;
  State.CaseSensitive:=FileNameCaseSensitive;
  State.Settings:=DefaultFormatSettings;
  State.Mask:=GetExceptionMask;
  State.RoundMode:=GetRoundMode;
  State.CurrentDir:=GetCurrentDir;
  State.SystemCodePage:=DefaultSystemCodePage;
  State.FileSystemCodePage:=DefaultFileSystemCodePage;
  State.RTLFileSystemCodePage:=DefaultRTLFileSystemCodePage;
  if Assigned(OldStartHandler) then
    OldStartHandler(ATest,ASuite);
end;


// Restores the global settings
Procedure RestoreState(ATest : PTest; ASuite : PSuite; Const AResult : PResultRecord);

begin
  DefaultSystemCodePage:=State.SystemCodePage;
  DefaultFileSystemCodePage:=State.FileSystemCodePage;
  DefaultRTLFileSystemCodePage:=State.RTLFileSystemCodePage;
  AllowDirectorySeparators:=State.DirSeparators;
  AllowDriveSeparators:=State.DriveSeparators;
  FileNameCaseSensitive:=State.CaseSensitive;
  DefaultFormatSettings:=State.Settings;
  ClearExceptions(False);
  SetExceptionMask(State.Mask);
  SetRoundMode(State.RoundMode);
  if GetCurrentDir<>State.CurrentDir then
    SetCurrentDir(State.CurrentDir);
  if Assigned(OldCompleteHandler) then
    OldCompleteHandler(ATest,ASuite,AResult);
end;


Function EnsureSuite(Const AName : ShortString) : PSuite;

begin
  Result:=GetSuite(AName);
  if Result=Nil then
    Result:=AddSuite(AName);
end;


// Raises an exception if a test was not added
Function CheckAdded(Const ATestName : ShortString; ATest : PTest) : PTest;

begin
  if ATest=Nil then
    Raise Exception.Create('Cannot add test '+ATestName+': '+GetTestErrorMessage);
  Result:=ATest;
end;


Function SysUtilsTest(Const ATestName : ShortString; ARun : TTestRun) : PTest;

begin
  Result:=CheckAdded(ATestName,AddTest(ATestName,ARun,EnsureSuite('SysUtils')));
end;


Function SysUtilsTest(Const ATestName : ShortString; ARun : TTestRunProc) : PTest;

begin
  Result:=CheckAdded(ATestName,AddTest(ATestName,ARun,EnsureSuite('SysUtils')));
end;


Function DosTest(Const ATestName : ShortString; ARun : TTestRun) : PTest;

begin
  Result:=CheckAdded(ATestName,AddTest(ATestName,ARun,EnsureSuite('Dos')));
end;


{$IFDEF UNIX}
const
  ChildFailed = 1;
  ChildIgnored = 2;

// Runs ARun, writes its error message to AHandle and ends the process
Procedure RunChild(ARun : TTestRun; AHandle : cint);

var
  Msg : TTestString;
  Text : UTF8String;
  ExitStatus : cint;

begin
  Msg:='';
  try
    Msg:=ARun();
  except
    on E : Exception do
      Msg:=E.ClassName+': '+E.Message;
    on E : TObject do
      Msg:=E.ToString;
  end;
  ExitStatus:=0;
  if GetCurrentResult^.TestResult=trTestIgnore then
    ExitStatus:=ChildIgnored
  else if (Msg<>'') or not (GetCurrentResult^.TestResult in [trEmpty,trOK]) then
    ExitStatus:=ChildFailed;
  if Msg='' then
    Msg:=GetCurrentResult^.TestMessage;
  Text:=UTF8Encode(Msg);
  if Text<>'' then
    FpWrite(AHandle,PAnsiChar(Text),Length(Text));
  FpExit(ExitStatus);
end;


// Runs the function in the data of the current test in a child process
Function RunTestInChild : TTestString;

var
  Pipe : TFilDes;
  PID : TPid;
  Status : cint;
  Count : TSsize;
  Buf : Array[0..255] of AnsiChar;
  Text,Part : UTF8String;

begin
  Result:='';
  AssertEquals('Create a pipe',0,FpPipe(Pipe));
  Flush(Output);
  PID:=FpFork;
  if PID=0 then
    begin
    FpClose(Pipe[0]);
    RunChild(TTestRun(GetCurrentTest^.Data),Pipe[1]);
    end;
  FpClose(Pipe[1]);
  Text:='';
  if PID>0 then
    begin
    repeat
      Count:=FpRead(Pipe[0],@Buf,SizeOf(Buf));
      if Count>0 then
        begin
        SetString(Part,PAnsiChar(@Buf),Count);
        Text:=Text+Part;
        end;
    until (Count=0) or ((Count<0) and (FpGetErrno<>ESysEINTR));
    Status:=0;
    while (FpWaitPid(PID,Status,0)<0) and (FpGetErrno=ESysEINTR) do
      ;
    end;
  FpClose(Pipe[0]);
  AssertTrue('Fork',PID>0);
  AssertTrue('The child process ends without a signal, wait status '+IntToStr(Status),WIFEXITED(Status));
  case WEXITSTATUS(Status) of
    0 : AssertPassed;
    ChildIgnored : Ignore(TTestString(Text));
  else
    if Text='' then
      Text:='The child process ends with exit status '+IntToStr(WEXITSTATUS(Status));
    Fail(TTestString(Text));
  end;
end;


Function AddChildTest(Const ATestName : ShortString; ARun : TTestRun; ASuite : PSuite) : PTest;

begin
  Result:=CheckAdded(ATestName,AddTest(ATestName,@RunTestInChild,ASuite));
  Result^.Data:=Pointer(ARun);
end;
{$ENDIF UNIX}


Function ShowDebugOutput : Boolean;

begin
  if Not ReadDebug then
    begin
    ReadDebug:=True;
    ShowDebug:=SysGetSetting('debug')='true';
    end;
  Result:=ShowDebug;
end;


initialization
  OldStartHandler:=SetTestStartHandler(@SaveState);
  OldCompleteHandler:=SetTestCompleteHandler(@RestoreState);
end.
