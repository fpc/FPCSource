{
  This file is part of the Free Component Library.
  Fetches a URL with TFPHTTP3Client and prints the body;
  --h3 forces HTTP/3, otherwise Alt-Svc decides.
  Usage: http3client [--h3] [--repeat=N] [--verify] <url> [libssl] [libcrypto]
}
program http3client;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}cthreads,{$endif}
  SysUtils, opensslsockets, FpQuic.OpenSSL, Http3.Client;

type
  { THopLogger }

  THopLogger = class
    // Print the status and protocol of a redirect response.
    procedure Redirect(Sender: TObject; const aSrc: String; var aDest: String);
  end;

procedure THopLogger.Redirect(Sender: TObject; const aSrc: String; var aDest: String);

var
  lClient: TFPHTTP3Client;

begin
  lClient:=Sender as TFPHTTP3Client;
  WriteLn(StdErr,'  ',aSrc,': ',lClient.ResponseStatusCode,' over HTTP/',lClient.ServerHTTPVersion,
    ' -> ',aDest);
end;


var
  lClient: TFPHTTP3Client;
  lLogger: THopLogger;
  lURL, lSSL, lCrypto, lArg: String;
  lRepeat, I: Integer;
  lForce, lVerify: Boolean;

begin
  lForce:=False;
  lVerify:=False;
  lRepeat:=1;
  lURL:='';
  lSSL:='';
  lCrypto:='';
  for I:=1 to ParamCount do
    begin
    lArg:=ParamStr(I);
    if lArg='--h3' then
      lForce:=True
    else if lArg='--verify' then
      lVerify:=True
    else if Copy(lArg,1,9)='--repeat=' then
      lRepeat:=StrToIntDef(Copy(lArg,10,Length(lArg)),1)
    else if lURL='' then
      lURL:=lArg
    else if lSSL='' then
      lSSL:=lArg
    else
      lCrypto:=lArg;
    end;
  if lURL='' then
    begin
    WriteLn('Usage: http3client [--h3] [--repeat=N] [--verify] <url> [libssl] [libcrypto]');
    Halt(1);
    end;
  if not QuicInitOpenSSL(lSSL,lCrypto) then
    begin
    WriteLn('OpenSSL 3.5 or later is required');
    Halt(1);
    end;
  lLogger:=THopLogger.Create;
  lClient:=TFPHTTP3Client.Create(nil);
  try
    if lForce then
      lClient.Discovery:=h3dExplicitOnly;
    lClient.VerifySSLCertificate:=lVerify;
    lClient.AllowRedirect:=True;
    lClient.OnRedirect:=@lLogger.Redirect;
    lClient.IOTimeout:=30000;
    for I:=1 to lRepeat-1 do
      begin
      lClient.Get(lURL);
      WriteLn(StdErr,'Request ',I,': ',lClient.ResponseStatusCode,' over HTTP/',lClient.ServerHTTPVersion);
      end;
    Write(lClient.Get(lURL));
    WriteLn(StdErr,'Request ',lRepeat,': ',lClient.ResponseStatusCode,' over HTTP/',lClient.ServerHTTPVersion);
  finally
    lClient.Free;
    lLogger.Free;
  end;
end.
