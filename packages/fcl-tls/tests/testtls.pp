{ %CONFIGFILE=fpcunit-console-defaults.ini testdefaults.ini }

program testtls;

{$mode objfpc}

uses
{$ifdef unix}
  cthreads, cwstring,
{$endif}
  consoletestrunner, utlsrecordlayer, utlsrfc8448, utlsserver, utlsclient, utlssignatures, utlsx509verify, utlscredentials, utlsfuzz, utlsquic, utlskeyexchange
  {$ifdef unix}, utlssockets{$endif};

var
  Application: TTestRunner;
begin
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  Application := TTestRunner.Create(nil);
  Application.Initialize;
  Application.Run;
  Application.Free;
end.
