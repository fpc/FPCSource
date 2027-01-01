{ %PUNIT }
{ %SKIPCPU=avr }
{ %SKIPMODEL=tiny,small,compact }
{ %OPT=-gh }
{ Runs the unit tests of SysUtils. }
program testsysutils;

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
  cthreads, {$IFDEF DARWIN}iosxwstr{$ELSE}cwstring{$ENDIF},
  {$ENDIF}
  {$IF DEFINED(GO32V2) or DEFINED(WASI)}
  unicodeducet, fpwidestring, cpall,
  {$ENDIF}
  punit,
{$ENDIF FPC_DOTTEDUNITS}
  {$IF DEFINED(WIN32) or DEFINED(WIN64)}utsyswin, {$ENDIF}
  utsysutils, utstrtotime, utstrcmp, utastrcmp, utwstrcmp, utuplow,
  utunifile, utsysstr, utsystext, utdatetime, utstrtoint, utexcept,
  utmarshal, utstrtobool, utstrtofloat, utscanf, utrwsync, utformat, utparamstr,
  utfloattostr, utfilename, utffirst, utfile, utfexpand, utexpfncase,
  utextractquote, utexec, utbytesof, utdirex, utencoding, utencodingerr,
  utsyshelpers, utstringhelp, utstringbuild, utustringbuild;

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
