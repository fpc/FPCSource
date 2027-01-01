{ %PUNIT }
{ %SKIPCPU=avr }
{ %SKIPTARGET=msdos }
{ %FILES=CollationTest_NON_IGNORABLE_SHORT.txt CollationTest_SHIFTED_SHORT.txt }
{ Runs the unit tests of FPWideString, with FPWideString as the widestring manager. }
program testfpwidestring;

{$mode objfpc}{$H+}

uses
  {$IFDEF FPC_DOTTEDUNITS}System.PUnit{$ELSE}punit{$ENDIF}, utfpwidestring;

begin
  StopOnFailure:=True;
  RunAllSysTests;
end.
