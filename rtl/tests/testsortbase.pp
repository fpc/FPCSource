{ %PUNIT }
{ Runs the unit tests of SortBase. }
program testsortbase;

{$mode objfpc}{$H+}

uses
  {$IFDEF FPC_DOTTEDUNITS}System.PUnit{$ELSE}punit{$ENDIF}, utsortbase;

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
