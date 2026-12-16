{ %CONFIGFILE=fpcunit-console-defaults.ini testdefaults.ini }
{ Console test runner for libtar }
program testlibtar;

{$mode objfpc}{$H+}

uses
  consoletestrunner, utclibtar;

var
  Application: TTestRunner;

begin
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  Application:=TTestRunner.Create(nil);
  Application.Initialize;
  Application.Title:='testlibtar';
  Application.Run;
  Application.Free;
end.
