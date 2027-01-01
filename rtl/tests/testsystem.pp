{ %PUNIT }
{ %SKIPCPU=avr }
{ %SKIPTARGET=go32v2,msdos }
{ Runs the unit tests of System. }
program testsystem;

{$mode objfpc}{$H+}

uses
  {$IFDEF FPC_DOTTEDUNITS}System.PUnit{$ELSE}punit{$ENDIF}, utcmonitor;

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
