{ %PUNIT }
{ %SKIPCPU=avr }
{ Runs the unit tests of Dos. }
program testdos;

{$mode objfpc}{$H+}

{$IFDEF FPC_DOTTEDUNITS}
uses
  {$IF DEFINED(GO32V2) or DEFINED(WASI)}System.FPWideString, {$ENDIF}
  System.PUnit, utdos, utfattr, utenv, utdfexp, utfsearch, utverify;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, utdos, utfattr, utenv, utdfexp, utfsearch, utverify;
{$ENDIF FPC_DOTTEDUNITS}

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
