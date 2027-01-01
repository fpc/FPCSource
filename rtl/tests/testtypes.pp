{ %PUNIT }
{ %SKIPCPU=avr }
{ %SKIPMODEL=tiny,small,compact }
{ Runs the unit tests of Types. }
program testtypes;

{$mode objfpc}{$H+}

uses
  {$IFDEF FPC_DOTTEDUNITS}System.PUnit{$ELSE}punit{$ENDIF}, uttypes;

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
