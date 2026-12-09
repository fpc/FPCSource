{ %CONFIGFILE=fpcunit-console-defaults.ini testdefaults.ini }
{ Console test runner for ibase }
program testibase;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF}
  consoletestrunner, utcibase60dyn;

var
  Application: TTestRunner;

begin
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  Application:=TTestRunner.Create(nil);
  Application.Initialize;
  Application.Title:='testibase';
  Application.Run;
  Application.Free;
end.
