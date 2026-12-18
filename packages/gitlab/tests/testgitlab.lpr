{ Test runner of the gitlab package. }
program testgitlab;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Classes, consoletestrunner, tcgitlab;

var
  Application: TTestRunner;
begin
  DefaultRunAllTests:=True;
  DefaultFormat:=fPlain;
  Application:=TTestRunner.Create(Nil);
  Application.Initialize;
  Application.Title:='gitlab package tests';
  Application.Run;
  Application.Free;
end.
