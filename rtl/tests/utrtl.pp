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
// Value of the debug setting in punit.cfg
Function ShowDebugOutput : Boolean;

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Math;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Math;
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
