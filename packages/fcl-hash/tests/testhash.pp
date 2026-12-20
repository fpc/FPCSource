{ %CONFIGFILE=fpcunit-console-defaults.ini testdefaults.ini }

program testhash;

{$mode objfpc}

uses
{$ifdef unix}
  cwstring,
{$endif}
  consoletestrunner, utestsha256, utestonetimepass, utestrandombytes, utestsha512, utestpem, utestecc, utestasn, utesthashutils, utesttlskdf, utestx25519, utestaes, utestchacha20poly1305, utestsha3, utestmlkem, fpECC, fphashutils, fpsha256;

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

