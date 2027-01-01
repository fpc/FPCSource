{ %PUNIT }
{ %SKIPCPU=avr }
{ %SKIPMODEL=tiny,small,compact }
{ Runs the unit tests of FGL. }
program testfgl;

{$mode objfpc}{$H+}

{$IFDEF FPC_DOTTEDUNITS}
uses
  {$IFDEF UNIX}{$IFDEF DARWIN}IosApi.Iosxwstr{$ELSE}UnixApi.CWString{$ENDIF}, {$ENDIF}
  {$IF DEFINED(GO32V2) or DEFINED(WASI)}System.FPWideString, {$ENDIF}
  System.PUnit, utfgl, utfgllists;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, utfgl, utfgllists;
{$ENDIF FPC_DOTTEDUNITS}

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
