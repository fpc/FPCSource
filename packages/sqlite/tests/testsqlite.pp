{ %CONFIGFILE=fpcunit-console-defaults.ini testdefaults.ini }
{ Console test runner for sqlite }
program testsqlite;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  consoletestrunner, utcsqlite3dyn;

var
  Application: TTestRunner;

begin
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  Application:=TTestRunner.Create(nil);
  Application.Initialize;
  Application.Title:='testsqlite';
  Application.Run;
  Application.Free;
end.
