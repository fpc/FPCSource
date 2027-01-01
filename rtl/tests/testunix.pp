{ %PUNIT }
{ %TARGET=linux,android,darwin,freebsd,netbsd,openbsd,dragonfly,solaris,aix,haiku,beos }
{ Runs the unit tests of Unix, Unix98PTY and UnixCP. }
program testunix;

{$mode objfpc}{$H+}

{$IFDEF FPC_DOTTEDUNITS}
uses
  {$IFDEF UNIX}{$IFDEF DARWIN}IosApi.Iosxwstr{$ELSE}UnixApi.CWString{$ENDIF}, {$ENDIF}
  System.PUnit, utunix;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, utunix;
{$ENDIF FPC_DOTTEDUNITS}

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
