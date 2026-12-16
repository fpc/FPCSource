{ %CONFIGFILE=fpcunit-console-defaults.ini testdefaults.ini }
{ %GRAPH }
{ %TARGET=win32,win64 }
{ Console test runner for graph }
program testgraph;

{$mode objfpc}{$H+}

uses
  consoletestrunner, utcwingraphpalette;

var
  Application: TTestRunner;

begin
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  Application:=TTestRunner.Create(nil);
  Application.Initialize;
  Application.Title:='testgraph';
  Application.Run;
  Application.Free;
end.
