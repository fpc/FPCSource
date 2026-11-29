{ TSSL.PeerFingerprint on a local TLS connection: SHA-256 equals the digest of the certificate DER, MD5 has
  16 bytes, the deprecated form without a name gives MD5, and an unknown digest name gives an empty result.
  Exit code is the number of failed checks. }
program tfingerprint;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}cthreads, baseunix,{$endif}
  Classes, SysUtils, ssockets, sslbase, openssl, fpopenssl, fpsha256;

const
  ServerPort = 44403;

type

  { TFingerprintServer }

  TFingerprintServer = class(TThread)
  private
    FServer: TInetServer;
    FContext: TSSLContext;
    procedure DoConnect(Sender: TObject; aData: TSocketStream);
  protected
    procedure Execute; override;
  public
    // Creates a TLS server on 127.0.0.1:aPort that uses aContext
    constructor Create(aPort: Word; aContext: TSSLContext);
    // Stops accepting and frees the server
    destructor Destroy; override;
  end;

var
  gFailures: Integer;


{ TFingerprintServer }

constructor TFingerprintServer.Create(aPort: Word; aContext: TSSLContext);

begin
  FContext:=aContext;
  FServer:=TInetServer.Create('127.0.0.1',aPort);
  FServer.ReuseAddress:=True;
  FServer.OnConnect:=@DoConnect;
  inherited Create(False);
end;


destructor TFingerprintServer.Destroy;

begin
  if not Finished then
    begin
    FServer.StopAccepting(True);
    WaitFor;
    end;
  FServer.Free;
  inherited Destroy;
end;


procedure TFingerprintServer.DoConnect(Sender: TObject; aData: TSocketStream);

var
  lSSL: TSSL;

begin
  lSSL:=TSSL.Create(FContext);
  try
    lSSL.SetFd(aData.Handle);
    if lSSL.Accept=1 then
      lSSL.Shutdown;
  finally
    lSSL.Free;
    aData.Free;
  end;
end;


procedure TFingerprintServer.Execute;

begin
  try
    FServer.StartAccepting;
  except
    on E: Exception do
      Writeln('server exception ',E.ClassName,': ',E.Message);
  end;
end;


// Records the outcome of one check
procedure Check(aOK: Boolean; const aMessage: String);

begin
  if aOK then
    Writeln('ok    ',aMessage)
  else
    begin
    Writeln('FAIL  ',aMessage);
    Inc(gFailures);
    end;
end;


// Upper case hex of the bytes in aValue
function HexOf(const aValue: String): String;

var
  I: Integer;

begin
  Result:='';
  for I:=1 to Length(aValue) do
    Result:=Result+IntToHex(Ord(aValue[I]),2);
end;


var
  lGen: TOpenSSLX509Certificate;
  lCertAndKey: TCertAndKey;
  lData: TSSLData;
  lServerCtx, lClientCtx: TSSLContext;
  lServer: TFingerprintServer;
  lSocket: TInetSocket;
  lSSL: TSSL;
  lExpected: AnsiString;
  lSHA256, lMD5, lDefault, lBogus, lEmpty: String;

begin
  {$ifdef unix}
  fpSignal(SIGPIPE,SignalHandler(SIG_IGN));
  {$endif}
  lGen:=TOpenSSLX509Certificate.Create;
  try
    lGen.HostName:='localhost';
    lCertAndKey:=lGen.CreateCertificateAndKey;
  finally
    lGen.Free;
  end;
  TSHA256.DigestHexa(lCertAndKey.Certificate,lExpected);
  lServerCtx:=TSSLContext.Create(stAny);
  lData:=TSSLData.Create;
  try
    lData.Value:=lCertAndKey.Certificate;
    lServerCtx.UseCertificate(lData);
    lData.Value:=lCertAndKey.PrivateKey;
    lServerCtx.UsePrivateKey(lData);
  finally
    lData.Free;
  end;
  lClientCtx:=TSSLContext.Create(stAny);
  lServer:=TFingerprintServer.Create(ServerPort,lServerCtx);
  try
    Sleep(200);
    lSocket:=TInetSocket.Create('127.0.0.1',ServerPort);
    try
      lSSL:=TSSL.Create(lClientCtx);
      try
        lSSL.SetFd(lSocket.Handle);
        Check(lSSL.Connect=1,'handshake');
        lSHA256:=lSSL.PeerFingerprint('SHA256');
        lMD5:=lSSL.PeerFingerprint('MD5');
        {$push}{$warn symbol_deprecated off}
        lDefault:=lSSL.PeerFingerprint;
        {$pop}
        lBogus:=lSSL.PeerFingerprint('no-such-digest');
        lEmpty:=lSSL.PeerFingerprint('');
        lSSL.Shutdown;
      finally
        lSSL.Free;
      end;
    finally
      lSocket.Free;
    end;
  finally
    lServer.Free;
    lClientCtx.Free;
    lServerCtx.Free;
  end;
  Check(HexOf(lSHA256)=UpperCase(lExpected),'SHA256 fingerprint equals the digest of the certificate DER');
  Check(Length(lMD5)=16,'MD5 fingerprint has 16 bytes (got '+IntToStr(Length(lMD5))+')');
  Check(lDefault=lMD5,'PeerFingerprint without a name gives the MD5 fingerprint');
  Check(lBogus='','unknown digest name gives an empty fingerprint');
  Check(lEmpty='','empty digest name gives an empty fingerprint');
  Writeln(gFailures,' failure(s)');
  Halt(gFailures);
end.
