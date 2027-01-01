{ Saves the format settings and the FPU state before each test and restores them
  after it. }
unit utsettings;

{$mode objfpc}{$H+}

interface

implementation

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.SysUtils, System.Math, System.PUnit;
{$ELSE FPC_DOTTEDUNITS}
uses
  SysUtils, Math, punit;
{$ENDIF FPC_DOTTEDUNITS}

Type
  TSettings = record
    Format : TFormatSettings;
    Mask : TFPUExceptionMask;
    RoundMode : TFPURoundingMode;
  end;

Var
  Settings : TSettings;
  OldStartHandler : TTestStartHandler;
  OldCompleteHandler : TTestCompleteHandler;

// Saves the settings
Procedure SaveSettings(ATest : PTest; ASuite : PSuite);

begin
  Settings.Format:=DefaultFormatSettings;
  Settings.Mask:=GetExceptionMask;
  Settings.RoundMode:=GetRoundMode;
  if Assigned(OldStartHandler) then
    OldStartHandler(ATest,ASuite);
end;


// Restores the settings
Procedure RestoreSettings(ATest : PTest; ASuite : PSuite; Const AResult : PResultRecord);

begin
  DefaultFormatSettings:=Settings.Format;
  ClearExceptions(False);
  SetExceptionMask(Settings.Mask);
  SetRoundMode(Settings.RoundMode);
  if Assigned(OldCompleteHandler) then
    OldCompleteHandler(ATest,ASuite,AResult);
end;


initialization
  OldStartHandler:=SetTestStartHandler(@SaveSettings);
  OldCompleteHandler:=SetTestCompleteHandler(@RestoreSettings);
end.
