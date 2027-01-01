{ %PUNIT }
{ %SKIPCPU=avr }
{ %SKIPMODEL=tiny,small,compact }
{ Runs the unit tests of Character. }
program testcharacter;

{$mode objfpc}{$H+}

{$IFDEF FPC_DOTTEDUNITS}
uses
  {$IFDEF UNIX}{$IFDEF DARWIN}IosApi.Iosxwstr{$ELSE}UnixApi.CWString{$ENDIF}, {$ENDIF}
  {$IF DEFINED(GO32V2) or DEFINED(WASI)}System.FPWideString, {$ENDIF}
  System.PUnit, utcharacter;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, utcharacter;
{$ENDIF FPC_DOTTEDUNITS}

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
