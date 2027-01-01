{ %CONFIGFILE=fpcunit-console-defaults.ini testdefaults.ini }
{ %TARGET=darwin }
{ %CPU=x86_64,aarch64 }
{ Console test runner for cocoaint }
program testcocoaint;

{$mode objfpc}{$H+}

uses
  consoletestrunner, utccocoaconstants, utcobjcclasses;

var
  Application: TTestRunner;

begin
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  Application:=TTestRunner.Create(nil);
  Application.Initialize;
  Application.Title:='testcocoaint';
  Application.Run;
  Application.Free;
end.
