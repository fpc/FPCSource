{ %CONFIGFILE=fpcunit-console-defaults.ini testdefaults.ini }
{ Console test runner for chm }
program testchm;

{$mode objfpc}{$H+}

uses
  consoletestrunner, utcpaslznonslide, utcpaslzx, utcchmindex;

var
  Application: TTestRunner;

begin
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  Application:=TTestRunner.Create(nil);
  Application.Initialize;
  Application.Title:='testchm';
  Application.Run;
  Application.Free;
end.
