{ %PUNIT }
{ %SKIPCPU=avr }
{ %SKIPMODEL=tiny,small,compact }
{ %OPT=-gh }
{ Runs the unit tests of Classes. }
program testclasses;

{$mode objfpc}{$H+}
{$IFDEF CPUWASM32}
  {$M 1048576,536870912,536870912}
{$ENDIF}

{$IFDEF FPC_DOTTEDUNITS}
uses
  {$IFDEF UNIX}
  UnixApi.CThreads, {$IFDEF DARWIN}IosApi.Iosxwstr{$ELSE}UnixApi.CWString{$ENDIF},
  {$ENDIF}
  {$IF DEFINED(GO32V2) or DEFINED(WASI)}
  System.Unicode.Unicodeducet, System.FPWideString, System.CodePages.All,
  {$ENDIF}
  System.PUnit,
{$ELSE FPC_DOTTEDUNITS}
uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  punit,
{$ENDIF FPC_DOTTEDUNITS}
  {$IF DEFINED(WIN32) or DEFINED(WIN64)}utallochwnd, {$ENDIF}
  utclasses, utlists, utbits, utstreams, utthreads;

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
