{ TSSLContext.Create(stAny) sets TLS 1.2 as minimum protocol version: a server limited to TLS 1.1 is refused even
  when both sides allow every cipher (@SECLEVEL=0), a TLS 1.2 server is accepted. Exit code is the number of failed
  checks. }
program tminproto;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}cthreads, baseunix,{$endif}
  Classes, SysUtils, ssockets, sslbase, openssl, fpopenssl;

const
  ServerPort = 44407;
  SSL_CTRL_SET_MAX_PROTO_VERSION = 124;
  SSL_CTRL_GET_MIN_PROTO_VERSION = 130;

type

  { TVersionServer }

  TVersionServer = class(TThread)
  private
    FServer: TInetServer;
    FContext: TSSLContext;
    procedure DoConnect(Sender: TObject; aData: TSocketStream);
  protected
    procedure Execute; override;
  public
    // Creates a TLS server on 127.0.0.1:aPort that accepts TLS 1.0 up to aMaxVersion
    constructor Create(aPort: Word; aMaxVersion: Integer);
    // Stops accepting and frees the server and its context
    destructor Destroy; override;
  end;

var
  gFailures: Integer;


{ TVersionServer }

constructor TVersionServer.Create(aPort: Word; aMaxVersion: Integer);

var
  lGen: TOpenSSLX509Certificate;
  lCertAndKey: TCertAndKey;
  lData: TSSLData;
  lCiphers: AnsiString;

begin
  lGen:=TOpenSSLX509Certificate.Create;
  try
    lCertAndKey:=lGen.CreateCertificateAndKey;
  finally
    lGen.Free;
  end;
  FContext:=TSSLContext.Create(stAny);
  SslCtxSetMinProtoVersion(FContext.CTX,TLS1_VERSION);
  SslCTXCtrl(FContext.CTX,SSL_CTRL_SET_MAX_PROTO_VERSION,aMaxVersion,nil);
  lCiphers:='DEFAULT@SECLEVEL=0';
  FContext.SetCipherList(lCiphers);
  lData:=TSSLData.Create;
  try
    lData.Value:=lCertAndKey.Certificate;
    FContext.UseCertificate(lData);
    lData.Value:=lCertAndKey.PrivateKey;
    FContext.UsePrivateKey(lData);
  finally
    lData.Free;
  end;
  FServer:=TInetServer.Create('127.0.0.1',aPort);
  FServer.ReuseAddress:=True;
  FServer.OnConnect:=@DoConnect;
  inherited Create(False);
end;


destructor TVersionServer.Destroy;

begin
  if not Finished then
    begin
    FServer.StopAccepting(True);
    WaitFor;
    end;
  FServer.Free;
  FContext.Free;
  inherited Destroy;
end;


procedure TVersionServer.DoConnect(Sender: TObject; aData: TSocketStream);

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


procedure TVersionServer.Execute;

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


// Minimum protocol version of a new context for aType
function MinVersion(aType: TSSLType): Integer;

var
  lCtx: TSSLContext;

begin
  lCtx:=TSSLContext.Create(aType);
  try
    Result:=SslCTXCtrl(lCtx.CTX,SSL_CTRL_GET_MIN_PROTO_VERSION,0,nil);
  finally
    lCtx.Free;
  end;
end;


// Connects with an stAny client allowing every cipher to a server limited to aMaxVersion; the negotiated version or ''
function ConnectTo(aMaxVersion: Integer): String;

var
  lServer: TVersionServer;
  lClientCtx: TSSLContext;
  lSocket: TInetSocket;
  lSSL: TSSL;
  lCiphers: AnsiString;

begin
  Result:='';
  lClientCtx:=TSSLContext.Create(stAny);
  lCiphers:='DEFAULT@SECLEVEL=0';
  lClientCtx.SetCipherList(lCiphers);
  lServer:=TVersionServer.Create(ServerPort,aMaxVersion);
  try
    Sleep(200);
    lSocket:=TInetSocket.Create('127.0.0.1',ServerPort);
    try
      lSSL:=TSSL.Create(lClientCtx);
      try
        lSSL.SetFd(lSocket.Handle);
        if lSSL.Connect=1 then
          begin
          Result:=lSSL.Version;
          lSSL.Shutdown;
          end;
      finally
        lSSL.Free;
      end;
    finally
      lSocket.Free;
    end;
  finally
    lServer.Free;
    lClientCtx.Free;
  end;
  ErrClearError;
end;


var
  lVersion: String;

begin
  {$ifdef unix}
  fpSignal(SIGPIPE,SignalHandler(SIG_IGN));
  {$endif}
  if not InitSSLInterface then
    begin
    Writeln('OpenSSL not available');
    Halt(1);
    end;
  Check(MinVersion(stAny)=TLS1_2_VERSION,'stAny has minimum TLS 1.2 (got $'+IntToHex(MinVersion(stAny),4)+')');
  Check(MinVersion(stTLSv1_3)=TLS1_3_VERSION,'stTLSv1_3 has minimum TLS 1.3');
  lVersion:=ConnectTo(TLS1_1_VERSION);
  Check(lVersion='','stAny client refuses a TLS 1.1 server (got "'+lVersion+'")');
  lVersion:=ConnectTo(TLS1_2_VERSION);
  Check(lVersion='TLSv1.2','stAny client connects to a TLS 1.2 server (got "'+lVersion+'")');
  Writeln(gFailures,' failure(s)');
  Halt(gFailures);
end.
