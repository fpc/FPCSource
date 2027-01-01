{ %PUNIT }
{ %TARGET=linux }
{ %OPT=-gw -Xg -k--build-id }
{ Runs the unit tests of ExeInfo, which need separate debug info and a build-id. }
program testexeinfo;

{$mode objfpc}{$H+}

uses
  {$IFDEF FPC_DOTTEDUNITS}System.PUnit{$ELSE}punit{$ENDIF}, utexeinfo;

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
