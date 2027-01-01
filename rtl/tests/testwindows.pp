{ %PUNIT }
{ %TARGET=win32,win64,wince }
{ Runs the unit tests of Windows and Signals. }
program testwindows;

{$mode objfpc}{$H+}

uses
  {$IFDEF FPC_DOTTEDUNITS}System.PUnit{$ELSE}punit{$ENDIF}, utwindows;

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
