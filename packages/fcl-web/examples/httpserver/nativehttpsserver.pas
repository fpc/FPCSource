{
    HTTPS server on the native TLS 1.3 handler of fcl-tls: no OpenSSL or GnuTLS library needed.
    Usage: nativehttpsserver [PORT]                      self-signed certificate for localhost
           nativehttpsserver CERTFILE KEYFILE [PORT]    certificate and unencrypted key from PEM or DER files
}
program nativehttpsserver;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  SysUtils, Classes, FpTls.Sockets, fphttpserver;

type

  { TNativeTLSServer }

  TNativeTLSServer = class(TFPHTTPServer)
  protected
    procedure HandleRequest(var aRequest: TFPHTTPConnectionRequest;
      var aResponse: TFPHTTPConnectionResponse); override;
  end;


procedure TNativeTLSServer.HandleRequest(var aRequest: TFPHTTPConnectionRequest;
  var aResponse: TFPHTTPConnectionResponse);

begin
  aResponse.ContentType:='text/plain';
  aResponse.Content:='Hello over native TLS 1.3, you asked for '+aRequest.URL;
end;


var
  lServer: TNativeTLSServer;
  lPortArg: Integer;

begin
  if (ParamCount>3) or (ParamStr(1)='-h') or (ParamStr(1)='--help') then
    begin
    Writeln('Usage: ',ExtractFileName(ParamStr(0)),' [PORT]');
    Writeln('       ',ExtractFileName(ParamStr(0)),' CERTFILE KEYFILE [PORT]');
    Writeln('Without a certificate, a self-signed EC P-256 certificate for localhost is generated.');
    Halt(1);
    end;
  lServer:=TNativeTLSServer.Create(nil);
  try
    lServer.UseSSL:=True;
    if ParamCount>=2 then
      begin
      lServer.CertificateData.Certificate.FileName:=ParamStr(1);
      lServer.CertificateData.PrivateKey.FileName:=ParamStr(2);
      lPortArg:=3;
      end
    else
      begin
      lServer.CertificateData.HostName:='localhost';
      lPortArg:=1;
      end;
    lServer.Port:=StrToIntDef(ParamStr(lPortArg),8443);
    lServer.ThreadMode:=tmThreadPool;
    Writeln('Listening on https://localhost:',lServer.Port,'/');
    Writeln('Test with: curl -k https://localhost:',lServer.Port,'/');
    lServer.Active:=True;
  finally
    lServer.Free;
  end;
end.
