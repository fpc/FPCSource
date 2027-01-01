{ %PUNIT }
{ %SKIPCPU=avr }
{ %SKIPMODEL=tiny,small,compact }
{ Runs the unit tests of GetOpts. }
program testgetopts;

{$mode objfpc}{$H+}

uses
  {$IFDEF FPC_DOTTEDUNITS}System.PUnit{$ELSE}punit{$ENDIF}, utgetopts;

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
