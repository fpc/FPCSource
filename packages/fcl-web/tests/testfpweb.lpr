program testfpweb;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}cthreads,{$ENDIF} Classes, consoletestrunner, tchttproute, tcjwt,  tccookies, tchttpprotocol, jsonparser,
  fpjwasha256, fpjwasha512, fpjwasha384, fpjwaes256, fpjwarsa, testsqldbopenapi, sqldbrestopenapi,
  tchttpserverstop, tcfpwebcsrf, tchttpclientlimits, tchttpclientheaders, tchttpclienthooks, tchttpclienttruncated, tchttpserverkeepalive, tcfpwebfile, tchttpserverbody,
  tcmultipart, tcfcgiwrite, tcfcgirecords, tcstreamingbody, tcfilemodulelisting, tcresponseheaders, tcfilemodulelocation, tccorssupport, tcrestcors, tcopenapimodule, tcopenapiclient;

type

  { TMyTestRunner }

  TMyTestRunner = class(TTestRunner)
  protected
  // override the protected methods of TTestRunner to customize its behavior
  end;

var
  Application: TMyTestRunner;

begin
  Randomize;
  DefaultFormat:=fPlain;
  DefaultRunAllTests:=True;
  Application := TMyTestRunner.Create(nil);
  Application.Initialize;
  Application.Title := 'FPCUnit Console test runner';
  Application.Run;
  Application.Free;
end.
