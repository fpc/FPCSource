{ %PUNIT }
{ %SKIPCPU=avr }
{ %SKIPMODEL=tiny,small,compact }
{ Runs the unit tests of Math. }
program testmath;

{$mode objfpc}{$H+}

{$IFDEF FPC_DOTTEDUNITS}
uses
  {$IFDEF UNIX}{$IFDEF DARWIN}IosApi.Iosxwstr{$ELSE}UnixApi.CWString{$ENDIF}, {$ENDIF}
  {$IF DEFINED(GO32V2) or DEFINED(WASI)}System.FPWideString, {$ENDIF}
  System.PUnit, utmath, utmathtab, utmathfpu, utnextafter;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, utmath, utmathtab, utmathfpu, utnextafter;
{$ENDIF FPC_DOTTEDUNITS}

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
