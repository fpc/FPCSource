{
  Console runner for the sqldbpool tests.
}
program testsqldbpoolrunner;

{$mode objfpc}
{$H+}

uses
  Classes, consoletestrunner, testsqldbpool;

var
  lApp: TTestRunner;

begin
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  lApp:=TTestRunner.Create(Nil);
  try
    lApp.Initialize;
    lApp.Run;
  finally
    lApp.Free;
  end;
end.
