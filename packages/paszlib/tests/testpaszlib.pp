{ %CONFIGFILE=fpcunit-console-defaults.ini testdefaults.ini }
{ Console test runner for paszlib }
program testpaszlib;

{$mode objfpc}{$H+}

uses
  consoletestrunner, utczstream, utczlibmemory, utczipper;

var
  Application: TTestRunner;

begin
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  Application:=TTestRunner.Create(nil);
  Application.Initialize;
  Application.Title:='testpaszlib';
  Application.Run;
  Application.Free;
end.
