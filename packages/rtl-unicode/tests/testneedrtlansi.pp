{ %PUNIT }
{ %TARGET=linux }
{ NeedRTLAnsi of UTF8Utils without cwstring falls back to LC_ALL, LC_MESSAGES and LANG, issue #41586 }
program testneedrtlansi;

{$mode objfpc}{$H+}

{$IFDEF FPC_DOTTEDUNITS}
uses
  System.PUnit, UTNeedRTLAnsi;
{$ELSE FPC_DOTTEDUNITS}
uses
  punit, UTNeedRTLAnsi;
{$ENDIF FPC_DOTTEDUNITS}


Function TestEnvironment : TTestString;

begin
  Result:='';
  CheckNeedRTLAnsi('LANG with ISO-8859-1',True,['LANG=en_US.ISO-8859-1']);
  CheckNeedRTLAnsi('LANG with UTF-8',False,['LANG=en_US.UTF-8']);
  CheckNeedRTLAnsi('LC_ALL before LANG',True,['LC_ALL=de_DE.ISO-8859-15','LANG=en_US.UTF-8']);
  CheckNeedRTLAnsi('Empty environment',False,[]);
end;


var
  Suite : PSuite;

begin
  RunAsChild;
  Suite:=AddSuite('UTF8Utils');
  AddTest('NeedRTLAnsiEnvironment',@TestEnvironment,Suite);
  RunAllSysTests;
end.
