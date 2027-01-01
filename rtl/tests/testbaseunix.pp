{ %PUNIT }
{ %TARGET=linux,android,darwin,freebsd,netbsd,openbsd,dragonfly,solaris,aix,haiku,beos }
{ Runs the unit tests of BaseUnix and UnixType. }
program testbaseunix;

{$mode objfpc}{$H+}

uses
  {$IFDEF FPC_DOTTEDUNITS}System.PUnit{$ELSE}punit{$ENDIF}, utbaseunix;

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
