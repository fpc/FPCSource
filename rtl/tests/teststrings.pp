{ %PUNIT }
{ Runs the unit tests of Strings. }
program teststrings;

{$mode objfpc}{$H+}

uses
  {$IFDEF FPC_DOTTEDUNITS}System.PUnit{$ELSE}punit{$ENDIF}, utstrcopy, utstrings1;

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
