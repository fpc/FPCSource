{ Self-signed certificate of TSSLSocketHandler.CreateSelfSignedCertificate: generated once per process for the
  same generator settings, also by a server that creates a handler per connection, and generated anew for other
  settings. Exit code is the number of failed checks. }
program tcertcache;

{$mode objfpc}{$H+}

uses
  {$ifdef unix}cthreads, baseunix,{$endif}
  Classes, SysUtils, ssockets, sslbase, sslsockets, openssl, opensslsockets;

const
  ServerPort = 44404;
  Connections = 5;

type

  { TPerConnectionServer }

  TPerConnectionServer = class(TThread)
  private
    FServer: TInetServer;
    procedure DoCreateHandler(Sender: TObject; out aHandler: TSocketHandler);
    procedure DoConnect(Sender: TObject; aData: TSocketStream);
  protected
    procedure Execute; override;
  public
    // Creates a TLS server on 127.0.0.1:aPort that creates a handler without certificate data per connection
    constructor Create(aPort: Word);
    // Stops accepting and frees the server
    destructor Destroy; override;
  end;

var
  gFailures: Integer;


{ TPerConnectionServer }

constructor TPerConnectionServer.Create(aPort: Word);

begin
  FServer:=TInetServer.Create('127.0.0.1',aPort,TOpenSSLSocketHandler.Create);
  FServer.ReuseAddress:=True;
  FServer.OnCreateClientSocketHandler:=@DoCreateHandler;
  FServer.OnConnect:=@DoConnect;
  inherited Create(False);
end;


destructor TPerConnectionServer.Destroy;

begin
  if not Finished then
    begin
    FServer.StopAccepting(True);
    WaitFor;
    end;
  FServer.Free;
  inherited Destroy;
end;


procedure TPerConnectionServer.DoCreateHandler(Sender: TObject; out aHandler: TSocketHandler);

begin
  aHandler:=TOpenSSLSocketHandler.Create;
end;


procedure TPerConnectionServer.DoConnect(Sender: TObject; aData: TSocketStream);

begin
  aData.Free;
end;


procedure TPerConnectionServer.Execute;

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


// True when aA and aB have the same bytes
function SameBytes(const aA, aB: TBytes): Boolean;

begin
  Result:=(Length(aA)=Length(aB)) and ((Length(aA)=0) or CompareMem(@aA[0],@aB[0],Length(aA)));
end;


// Certificate of a new handler after CreateSelfSignedCertificate with host name aHost
function GeneratedCertificate(const aHost: String): TBytes;

var
  lHandler: TOpenSSLSocketHandler;

begin
  lHandler:=TOpenSSLSocketHandler.Create;
  try
    lHandler.CertGenerator.HostName:=aHost;
    Check(lHandler.CreateSelfSignedCertificate,'certificate generated for '+aHost);
    Result:=lHandler.CertificateData.Certificate.Value;
  finally
    lHandler.Free;
  end;
end;


// Subject of the certificate a handler generates when only CertificateData.HostName is aHost
function SubjectFromCertificateData(const aHost: String): String;

var
  lHandler: TOpenSSLSocketHandler;
  lDER: TBytes;
  lBio: PBIO;
  lCert: PX509;
  lName: AnsiString;

begin
  Result:='';
  lHandler:=TOpenSSLSocketHandler.Create;
  try
    lHandler.CertificateData.HostName:=aHost;
    Check(lHandler.CreateSelfSignedCertificate,'certificate generated from CertificateData.HostName');
    lDER:=lHandler.CertificateData.Certificate.Value;
  finally
    lHandler.Free;
  end;
  lBio:=BioNew(BioSMem);
  BioWrite(lBio,lDER,Length(lDER));
  lCert:=d2iX509bio(lBio,nil);
  BioFreeAll(lBio);
  if lCert=nil then
    Exit;
  lName:=StringOfChar(#0,256);
  Result:=X509NameOneline(X509GetSubjectName(lCert),lName,Length(lName));
  X509Free(lCert);
end;


// SHA256 fingerprint of the server certificate seen by a new client connection
function ServerFingerprint: String;

var
  lHandler: TOpenSSLSocketHandler;
  lSocket: TInetSocket;

begin
  Result:='';
  lHandler:=TOpenSSLSocketHandler.Create;
  lSocket:=TInetSocket.Create('127.0.0.1',ServerPort,lHandler);
  try
    lSocket.Connect;
    Result:=lHandler.SSL.PeerFingerprint('SHA256');
  finally
    lSocket.Free;
  end;
end;


var
  lFirst, lSecond, lOther: TBytes;
  lStart, lFirstTime, lSecondTime: QWord;
  lServer: TPerConnectionServer;
  lPrints: array[1..Connections] of String;
  I: Integer;
  lSame: Boolean;
  lSubject: String;

begin
  {$ifdef unix}
  fpSignal(SIGPIPE,SignalHandler(SIG_IGN));
  {$endif}
  lStart:=GetTickCount64;
  lFirst:=GeneratedCertificate('cache.test');
  lFirstTime:=GetTickCount64-lStart;
  lStart:=GetTickCount64;
  lSecond:=GeneratedCertificate('cache.test');
  lSecondTime:=GetTickCount64-lStart;
  lOther:=GeneratedCertificate('other.test');
  Check(SameBytes(lFirst,lSecond),'same settings give the same certificate ('+IntToStr(lFirstTime)+' ms, then '
        +IntToStr(lSecondTime)+' ms)');
  Check(not SameBytes(lFirst,lOther),'another host name gives another certificate');
  lSubject:=SubjectFromCertificateData('data.test');
  Check(Pos('CN=data.test',lSubject)>0,'CertificateData.HostName reaches the generator ('+lSubject+')');
  lServer:=TPerConnectionServer.Create(ServerPort);
  try
    Sleep(200);
    for I:=1 to Connections do
      lPrints[I]:=ServerFingerprint;
  finally
    lServer.Free;
  end;
  lSame:=lPrints[1]<>'';
  for I:=2 to Connections do
    lSame:=lSame and (lPrints[I]=lPrints[1]);
  Check(lSame,'server with a handler per connection sends the same certificate on '+IntToStr(Connections)
        +' connections');
  Writeln(gFailures,' failure(s)');
  Halt(gFailures);
end.
