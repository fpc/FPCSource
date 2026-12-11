{ %CONFIGFILE=fpcunit-console-defaults.ini testdefaults.ini }
{ Console test runner for bzip2 }
program testbzip2;

{$mode objfpc}{$H+}

uses
  consoletestrunner, utcbzip2stream;

var
  Application: TTestRunner;

begin
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  Application:=TTestRunner.Create(nil);
  Application.Initialize;
  Application.Title:='testbzip2';
  Application.Run;
  Application.Free;
end.
