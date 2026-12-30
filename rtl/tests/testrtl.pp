{ Runs all RTL unit tests. }
program testrtl;

{$mode objfpc}{$H+}

{$IFDEF FPC_DOTTEDUNITS}
uses
  {$IFDEF UNIX}
  UnixApi.CThreads, {$IFDEF DARWIN}IosApi.Iosxwstr{$ELSE}UnixApi.CWString{$ENDIF},
  {$ENDIF}
  System.SysUtils, System.PUnit,
{$ELSE FPC_DOTTEDUNITS}
uses
  {$IFDEF UNIX}
  cthreads, {$IFDEF DARWIN}iosxwstr{$ELSE}cwstring{$ENDIF},
  {$ENDIF}
  SysUtils, punit,
{$ENDIF FPC_DOTTEDUNITS}
  utsysutils, utstrtotime, utstrcmp, utastrcmp, utwstrcmp, utuplow, utunifile,
  utstrtobool, utstrtofloat, utscanf, utrwsync, utformat, utfloattostr, utfilename,
  utffirst, utfile, utfexpand, utexpfncase, utextractquote, utexec,
  utbytesof, utdirex, utencoding, utencodingerr, utsyshelpers,
  utstringhelp, utfattr, utenv, utdfexp, utfsearch, utverify, utmath,
  utstrcopy, utstrings1, utstringbuild, utustringbuild, uttypinfo,
  utclasses, utfgl, uttypes, utattrs, utcmonitor,
  utcrtti10, utcrtti11, utcrtti12, utcrtti13, utcrtti14;

begin
  SetTimeHook(@Now);
  StopOnFailure:=True;
  RunAllSysTests;
end.
