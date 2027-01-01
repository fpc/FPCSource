{ Main program for the RTL unit tests, included after the program clause.
  TEST_<unit> selects the tests of an RTL unit, TEST_ALL selects all tests. }

{$mode objfpc}{$H+}
{$IFDEF CPUWASM32}
  {$M 1048576,536870912,536870912}
{$ENDIF}

{$IFDEF FPC_DOTTEDUNITS}
uses
  {$IFDEF UNIX}
  UnixApi.CThreads,
  {$IFNDEF TEST_FPWIDESTRING}
  {$IFDEF DARWIN}IosApi.Iosxwstr{$ELSE}UnixApi.CWString{$ENDIF},
  {$ENDIF}
  {$ENDIF}
  {$IF DEFINED(GO32V2) or DEFINED(WASI)}
  System.Unicode.Unicodeducet, System.FPWideString, System.CodePages.All,
  {$ENDIF}
  System.SysUtils, System.PUnit,
{$ELSE FPC_DOTTEDUNITS}
uses
  {$IFDEF UNIX}
  cthreads,
  {$IFNDEF TEST_FPWIDESTRING}
  {$IFDEF DARWIN}iosxwstr{$ELSE}cwstring{$ENDIF},
  {$ENDIF}
  {$ENDIF}
  {$IF DEFINED(GO32V2) or DEFINED(WASI)}
  unicodeducet, fpwidestring, cpall,
  {$ENDIF}
  SysUtils, punit,
{$ENDIF FPC_DOTTEDUNITS}
{$IF DEFINED(TEST_SYSUTILS) or DEFINED(TEST_ALL)}
  {$IF DEFINED(WIN32) or DEFINED(WIN64)}utsyswin, {$ENDIF}
  utsysutils, utstrtotime, utstrcmp, utastrcmp, utwstrcmp, utuplow,
  utunifile, utsysstr, utsystext, utdatetime, utstrtoint, utexcept,
  utmarshal, utstrtobool, utstrtofloat, utscanf, utrwsync, utformat, utparamstr,
  utfloattostr, utfilename, utffirst, utfile, utfexpand, utexpfncase,
  utextractquote, utexec, utbytesof, utdirex, utencoding, utencodingerr,
  utsyshelpers, utstringhelp, utstringbuild, utustringbuild,
{$ENDIF}
{$IF DEFINED(TEST_DOS) or DEFINED(TEST_ALL)}
  utdos, utfattr, utenv, utdfexp, utfsearch, utverify,
{$ENDIF}
{$IF DEFINED(TEST_CLASSES) or DEFINED(TEST_ALL)}
  {$IF DEFINED(WIN32) or DEFINED(WIN64)}utallochwnd, {$ENDIF}
  utclasses, utlists, utbits, utstreams, utthreads,
{$ENDIF}
{$IF DEFINED(TEST_STRINGS) or DEFINED(TEST_ALL)}
  utstrcopy, utstrings1,
{$ENDIF}
{$IF DEFINED(TEST_MATH) or DEFINED(TEST_ALL)}
  utmath, utmathtab, utmathfpu, utnextafter,
{$ENDIF}
{$IF DEFINED(TEST_TYPES) or DEFINED(TEST_ALL)}
  uttypes,
{$ENDIF}
{$IF DEFINED(TEST_FGL) or DEFINED(TEST_ALL)}
  utfgl, utfgllists,
{$ENDIF}
{$IF DEFINED(TEST_CHARACTER) or DEFINED(TEST_ALL)}
  utcharacter,
{$ENDIF}
{$IF DEFINED(TEST_SORTBASE) or DEFINED(TEST_ALL)}
  utsortbase,
{$ENDIF}
{$IF (DEFINED(CPUI386) or DEFINED(CPUX86_64)) and NOT DEFINED(OS2) and NOT DEFINED(EMX) and NOT DEFINED(NETWARE)}
{$IF DEFINED(TEST_CPU) or DEFINED(TEST_ALL)}
  utcpu,
{$ENDIF}
{$ENDIF}
{$IFDEF WINDOWS}
{$IF DEFINED(TEST_WINDOWS) or DEFINED(TEST_ALL)}
  utwindows,
{$ENDIF}
{$ENDIF WINDOWS}
{$IFDEF UNIX}
{$IF DEFINED(TEST_BASEUNIX) or DEFINED(TEST_ALL)}
  utbaseunix,
{$ENDIF}
{$IF DEFINED(TEST_UNIX) or DEFINED(TEST_ALL)}
  utunix,
{$ENDIF}
{$IF DEFINED(LINUX) and (DEFINED(TEST_LINUX) or DEFINED(TEST_ALL))}
  utlinux,
{$ENDIF}
{$ENDIF UNIX}
{$IF DEFINED(TEST_GETOPTS) or DEFINED(TEST_ALL)}
  utgetopts,
{$ENDIF}
{$IFDEF TEST_EXEINFO}
  utexeinfo,
{$ENDIF}
{$IFDEF TEST_FPWIDESTRING}
  utfpwidestring,
{$ENDIF}
{$IF NOT DEFINED(GO32V2) and NOT DEFINED(MSDOS)}
{$IF DEFINED(TEST_SYSTEM) or DEFINED(TEST_ALL)}
  utcmonitor,
{$ENDIF}
{$ENDIF}
  utrtl;

begin
  SetTimeHook(@Now);
  StopOnFailure:=True;
  RunAllSysTests;
end.
