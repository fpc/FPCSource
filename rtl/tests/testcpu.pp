{ %PUNIT }
{ %CPU=i386,x86_64 }
{ %SKIPTARGET=os2,emx,netware }
{ Runs the unit tests of CPU. }
program testcpu;

{$mode objfpc}{$H+}

uses
  {$IFDEF FPC_DOTTEDUNITS}System.PUnit{$ELSE}punit{$ENDIF}, utcpu;

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
