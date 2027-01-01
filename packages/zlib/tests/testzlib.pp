{ %CONFIGFILE=fpcunit-console-defaults.ini testdefaults.ini }
{ %SKIPTARGET=msdos,go32v2 }
{ %NORUN }
{ %NOTE=This test requires an installed zlib1 shared library }
{ Console test runner for zlib }
program testzlib;

{$mode objfpc}{$H+}

uses
  consoletestrunner, utczlib;

var
  Application: TTestRunner;

begin
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  Application:=TTestRunner.Create(nil);
  Application.Initialize;
  Application.Title:='testzlib';
  Application.Run;
  Application.Free;
end.
