{ %PUNIT }
{ %TARGET=linux }
{ Runs the unit tests of Linux. }
program testlinux;

{$mode objfpc}{$H+}

uses
  {$IFDEF FPC_DOTTEDUNITS}System.PUnit{$ELSE}punit{$ENDIF}, utlinux;

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
