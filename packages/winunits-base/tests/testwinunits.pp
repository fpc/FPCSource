{ %CONFIGFILE=fpcunit-console-defaults.ini testdefaults.ini }
{ %TARGET=win32,win64 }
{ Console test runner for winunits-base }
program testwinunits;

{$mode objfpc}{$H+}

uses
  consoletestrunner, utcdispvariant, utctypelibimport, utctypelibidxprop, utcactivexexports, utcbcrypt, utcwmpointer, utcautointf, utcwinimports;

var
  Application: TTestRunner;

begin
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  Application:=TTestRunner.Create(nil);
  Application.Initialize;
  Application.Title:='testwinunits';
  Application.Run;
  Application.Free;
end.
