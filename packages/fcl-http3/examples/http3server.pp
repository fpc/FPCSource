{
  This file is part of the Free Component Library.
  Serves the files of a directory over HTTPS (TCP) and HTTP/3 (UDP) on the same port number, with Alt-Svc.
  Usage: http3server <certificate.pem> <key.pem> <directory> [port] [libssl] [libcrypto]
}
program http3server;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}cthreads,{$endif}
  SysUtils, opensslsockets, fphttpapp, fpwebfile, FpQuic.OpenSSL, Http3.Consts, Http3.Server;

type
  // Prints HTTP/3 errors.
  TErrorLogger = class
    procedure LogError(Sender: TObject; aError: QWord; const aMessage: String);
  end;

procedure TErrorLogger.LogError(Sender: TObject; aError: QWord; const aMessage: String);

begin
  WriteLn('HTTP/3 error ',aError,': ',aMessage);
end;


var
  lHandler: TFPHTTP3Handler;
  lLogger: TErrorLogger;

begin
  if ParamCount<3 then
    begin
    WriteLn('Usage: http3server <certificate.pem> <key.pem> <directory> [port] [libssl] [libcrypto]');
    Halt(1);
    end;
  if not QuicInitOpenSSL(ParamStr(5),ParamStr(6)) then
    begin
    WriteLn('OpenSSL 3.5 or later is required');
    Halt(1);
    end;
  TSimpleFileModule.BaseDir:=IncludeTrailingPathDelimiter(ExpandFileName(ParamStr(3)));
  TSimpleFileModule.IndexPageName:='index.html';
  TSimpleFileModule.RegisterDefaultRoute;
  Application.Port:=StrToIntDef(ParamStr(4),8443);
  Application.Threaded:=True;
  Application.UseSSL:=True;
  Application.CertificateData.Certificate.FileName:=ParamStr(1);
  Application.CertificateData.PrivateKey.FileName:=ParamStr(2);
  Application.Initialize;
  lLogger:=TErrorLogger.Create;
  lHandler:=TFPHTTP3Handler.Create(nil);
  try
    lHandler.WebServer:=Application.HTTPHandler.HTTPServer;
    lHandler.Port:=Application.Port;
    lHandler.OnError:=@lLogger.LogError;
    lHandler.Active:=True;
    WriteLn('Serving ',TSimpleFileModule.BaseDir,' on https://localhost:',Application.Port,
      '/ (TCP) and UDP port ',lHandler.ListenPort,' (',H3_ALPN,')');
    Application.Run;
  finally
    lHandler.Free;
    lLogger.Free;
  end;
end.
