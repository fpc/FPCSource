{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    TTLSSocketHandler: server over a Unix socket pair with the test client, client over TCP with a server thread.
}
unit utlssockets;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, BaseUnix, Unix, Sockets, ssockets, sslbase, sslsockets, fphashutils,
  fppem, FpTls.Consts, FpTls.Server, FpTls.X509, FpTls.Sockets, utlstestclient, utlscredentials;

type
  // Accepts a TLS connection on Handler, then answers one request with 'pong:' and the request.
  TAcceptThread = class(TThread)
  private
    FStream: TSocketStream;
    FHandler: TTLSSocketHandler;
    FAccepted: Boolean;
    FError: String;
    FALPN: String;
    FRequest: String;
    FUpdateKeys: Boolean;
    FKeysUpdated: Boolean;
  protected
    procedure Execute; override;
  public
    // Thread serving aStream with its handler aHandler; started by the caller.
    constructor Create(aStream: TSocketStream; aHandler: TTLSSocketHandler);
    // True when Accept succeeded.
    property Accepted: Boolean read FAccepted;
    // LastSSLErrorString after a failed Accept.
    property Error: String read FError;
    // Application protocol selected by the handshake.
    property ALPN: String read FALPN;
    // Request received from the client.
    property Request: String read FRequest;
    // Call UpdateKeys(True) after reading the request, before answering.
    property UpdateKeys: Boolean read FUpdateKeys write FUpdateKeys;
    // Result of that UpdateKeys call.
    property KeysUpdated: Boolean read FKeysUpdated;
  end;

  { TTestTLSSocketHandler }

  TTestTLSSocketHandler = class(TTestCase)
  private
    FPeer: cint;
    FStream: TSocketStream;
    FHandler: TTLSSocketHandler;
    FThread: TAcceptThread;
    FClient: TTestTLSClient;
    procedure StartServer;
    procedure Pump(aUntilClosed: Boolean);
    procedure SendRaw(const aData: TBytes);
    procedure FinishServer;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestRequestResponse;
    procedure TestSelfSignedCertificate;
    procedure TestALPN;
    procedure TestRSACertificateFile;
    procedure TestGarbage;
    procedure TestTLS12Rejected;
    procedure TestConnectPeerCloses;
    procedure TestUpdateKeys;
  end;

  // Accepts one TCP connection on a listening socket and serves it like TAcceptThread.
  TServeThread = class(TThread)
  private
    FListen: cint;
    FCertificate: TBytes;
    FKey: TBytes;
    FALPN: String;
    FAccepted: Boolean;
    FError: String;
    FRequest: String;
  protected
    procedure Execute; override;
  public
    // Thread accepting on aListen with the certificate aCertificate and key aKey; started by the caller.
    constructor Create(aListen: cint; const aCertificate, aKey: TBytes; const aALPN: String);
    // True when Accept succeeded.
    property Accepted: Boolean read FAccepted;
    // LastSSLErrorString after a failed Accept.
    property Error: String read FError;
    // Request received from the client.
    property Request: String read FRequest;
  end;

  { TTestTLSSocketClient }

  TTestTLSSocketClient = class(TTestCase)
  private
    FListen: cint;
    FPort: Word;
    FCertificate: TBytes;
    FKey: TBytes;
    FThread: TServeThread;
    FHandler: TTLSSocketHandler;
    FSocket: TInetSocket;
    FAllow: Boolean;
    FEventChain: Integer;
    procedure MakeCertificate(const aHost: String);
    procedure StartServer(const aALPN: String = '');
    function TryConnect(const aHost: String): String;
    procedure ConnectOK(const aHost: String = 'localhost');
    procedure ConnectFails(const aHost, aMessage: String);
    function Exchange(const aRequest: String): String;
    procedure DoVerify(Sender: TObject; var Allow: Boolean);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestVerifiedConnection;
    procedure TestVerifiedIPAddress;
    procedure TestUnknownCA;
    procedure TestHostMismatch;
    procedure TestNoVerification;
    procedure TestTrustedCertificateFile;
    procedure TestTrustedCertsDir;
    procedure TestOnVerifyCertificate;
    procedure TestALPN;
    procedure TestTLS12Refused;
    procedure TestSystemTrustStore;
  end;

implementation

const
  PumpTimeoutMs = 10000;


// aData as a single-byte string.
function BytesText(const aData: TBytes): AnsiString;

begin
  Result:='';
  SetLength(Result,Length(aData));
  if Length(aData)>0 then
    Move(aData[0],Result[1],Length(aData));
end;


{ TAcceptThread }

constructor TAcceptThread.Create(aStream: TSocketStream; aHandler: TTLSSocketHandler);

begin
  FStream:=aStream;
  FHandler:=aHandler;
  inherited Create(True);
end;


procedure TAcceptThread.Execute;

var
  lBuffer: array[0..255] of AnsiChar;
  lCount: Integer;
  lAnswer: AnsiString;

begin
  FAccepted:=FHandler.Accept;
  if not FAccepted then
    begin
    FError:=FHandler.LastSSLErrorString;
    Exit;
    end;
  FALPN:=FHandler.GetSelectedALPNProtocol;
  lCount:=FStream.Read(lBuffer,SizeOf(lBuffer));
  if lCount>0 then
    SetString(FRequest,lBuffer,lCount);
  if FUpdateKeys then
    FKeysUpdated:=FHandler.UpdateKeys(True);
  lAnswer:='pong:'+FRequest;
  FStream.WriteBuffer(lAnswer[1],Length(lAnswer));
  FHandler.Shutdown(False);
end;


{ TTestTLSSocketHandler }

procedure TTestTLSSocketHandler.SetUp;

var
  lPair: array[0..1] of cint;

begin
  AssertEquals('socketpair',0,fpSocketPair(AF_UNIX,SOCK_STREAM,0,@lPair[0]));
  FPeer:=lPair[1];
  FHandler:=TTLSSocketHandler.Create;
  FStream:=TSocketStream.Create(lPair[0],FHandler);
  FClient:=TTestTLSClient.Create;
end;


procedure TTestTLSSocketHandler.TearDown;

begin
  if Assigned(FThread) then
    begin
    fpShutdown(FPeer,SHUT_RDWR);
    FThread.WaitFor;
    FreeAndNil(FThread);
    end;
  FreeAndNil(FStream);
  FreeAndNil(FClient);
  fpClose(FPeer);
end;


procedure TTestTLSSocketHandler.StartServer;

begin
  FThread:=TAcceptThread.Create(FStream,FHandler);
  FThread.Start;
end;


procedure TTestTLSSocketHandler.SendRaw(const aData: TBytes);

var
  lPos, lCount: Integer;

begin
  lPos:=0;
  while lPos<Length(aData) do
    begin
    lCount:=fpSend(FPeer,@aData[lPos],Length(aData)-lPos,0);
    AssertTrue('send to the server',lCount>0);
    Inc(lPos,lCount);
    end;
end;


procedure TTestTLSSocketHandler.Pump(aUntilClosed: Boolean);

var
  lPoll: TPollFd;
  lBuffer: TBytes;
  lCount: Integer;
  lDeadline: QWord;

begin
  lBuffer:=nil;
  SetLength(lBuffer,32768);
  lDeadline:=GetTickCount64+PumpTimeoutMs;
  repeat
    SendRaw(FClient.TakeOutput);
    if aUntilClosed and (FClient.ServerAlert>=0) then
      Exit;
    if not aUntilClosed and FClient.Connected then
      begin
      SendRaw(FClient.TakeOutput);
      Exit;
      end;
    lPoll.fd:=FPeer;
    lPoll.events:=POLLIN;
    lPoll.revents:=0;
    if fpPoll(@lPoll,1,100)>0 then
      begin
      lCount:=fpRecv(FPeer,@lBuffer[0],Length(lBuffer),0);
      if lCount<=0 then
        Exit;
      FClient.Feed(Copy(lBuffer,0,lCount));
      end;
  until GetTickCount64>lDeadline;
  Fail('Timeout talking to the server');
end;


procedure TTestTLSSocketHandler.FinishServer;

begin
  FThread.WaitFor;
end;


procedure TTestTLSSocketHandler.TestRequestResponse;

var
  lCert: TBytes;

begin
  FHandler.CertificateData.Certificate.Value:=TextBytes(ECCert);
  FHandler.CertificateData.PrivateKey.Value:=TextBytes(ECKeySEC1);
  StartServer;
  FClient.Start;
  Pump(False);
  AssertTrue('Handshake completed',FClient.Connected);
  lCert:=PemToDER(ECCert,'-----BEGIN CERTIFICATE-----','-----END CERTIFICATE-----');
  AssertEquals('Configured certificate sent',LowerCase(BytesToHexStr(lCert)),
    LowerCase(BytesToHexStr(FClient.Certificates[0])));
  FClient.SendAppData(TextBytes('ping'));
  Pump(True);
  FinishServer;
  AssertEquals('Server accepted ('+FThread.Error+')',True,FThread.Accepted);
  AssertEquals('Request','ping',FThread.Request);
  AssertEquals('Response','pong:ping',BytesText(FClient.TakeAppData));
  AssertEquals('close_notify received',TLSAlertCloseNotify,FClient.ServerAlert);
end;


procedure TTestTLSSocketHandler.TestSelfSignedCertificate;

begin
  FHandler.CertificateData.HostName:='tls.example';
  StartServer;
  FClient.Start;
  Pump(False);
  FClient.SendAppData(TextBytes('x'));
  Pump(True);
  FinishServer;
  AssertTrue('Accepted with a generated certificate ('+FThread.Error+')',FThread.Accepted);
  AssertTrue('Generated certificate names the host',
    Pos(LowerCase(BytesToHexStr(TextBytes('tls.example'))),LowerCase(BytesToHexStr(FClient.Certificates[0])))>0);
  AssertFalse('Generated certificate stored in CertificateData',FHandler.CertificateData.Certificate.Empty);
end;


procedure TTestTLSSocketHandler.TestALPN;

begin
  FHandler.CertificateData.Certificate.Value:=TextBytes(ECCert);
  FHandler.CertificateData.PrivateKey.Value:=TextBytes(ECKeyPKCS8);
  FHandler.CertificateData.ALPNProtocols:='h2, http/1.1';
  FClient.ALPNProtocols:=['http/1.1'];
  StartServer;
  FClient.Start;
  Pump(False);
  FClient.SendAppData(TextBytes('x'));
  Pump(True);
  FinishServer;
  AssertEquals('Client saw the selection','http/1.1',FClient.ServerALPN);
  AssertEquals('Handler reports the selection','http/1.1',FThread.ALPN);
end;


procedure TTestTLSSocketHandler.TestRSACertificateFile;

var
  lFile: String;
  lList: TStringList;

begin
  lFile:=GetTempFileName(GetTempDir,'tlsrsa');
  lList:=TStringList.Create;
  try
    lList.Text:=RSAKeyPKCS1+#10+RSACert;
    lList.SaveToFile(lFile);
    FHandler.CertificateData.Certificate.FileName:=lFile;
    StartServer;
    FClient.Start;
    Pump(False);
    FClient.SendAppData(TextBytes('rsa'));
    Pump(True);
    FinishServer;
  finally
    lList.Free;
    DeleteFile(lFile);
  end;
  AssertTrue('Accepted with a combined PEM file ('+FThread.Error+')',FThread.Accepted);
  AssertEquals('RSA-PSS signature',TLSSigRsaPssRsaeSha256,FClient.VerifyScheme);
end;


procedure TTestTLSSocketHandler.TestGarbage;

var
  lAlert: array[0..6] of Byte;

begin
  FHandler.CertificateData.Certificate.Value:=TextBytes(ECCert);
  FHandler.CertificateData.PrivateKey.Value:=TextBytes(ECKeySEC1);
  StartServer;
  SendRaw(TextBytes('GET / HTTP/1.1'#13#10#13#10));
  FinishServer;
  AssertFalse('Accept failed',FThread.Accepted);
  AssertTrue('Error message set',FThread.Error<>'');
  AssertEquals('Alert received',7,fpRecv(FPeer,@lAlert[0],SizeOf(lAlert),0));
  AssertEquals('Fatal unexpected_message alert record','1503030002020a',LowerCase(BytesToHexStr(BytesFromVar(@lAlert,7))));
end;


procedure TTestTLSSocketHandler.TestTLS12Rejected;

begin
  FHandler.SSLType:=stTLSv1_2;
  StartServer;
  FinishServer;
  AssertFalse('Accept refused',FThread.Accepted);
  AssertTrue('Error names TLS 1.3',Pos('TLS 1.3',FThread.Error)>0);
end;


procedure TTestTLSSocketHandler.TestConnectPeerCloses;

var
  lHeader: array[0..0] of Byte;

begin
  fpShutdown(FPeer,SHUT_WR);
  AssertFalse('Connect fails',FHandler.Connect);
  AssertTrue('Error names the close ('+FHandler.LastSSLErrorString+')',
    Pos('closed',FHandler.LastSSLErrorString)>0);
  AssertFalse('Not active',FHandler.SSLActive);
  AssertEquals('ClientHello sent',1,fpRecv(FPeer,@lHeader[0],1,0));
  AssertEquals('Handshake record',$16,lHeader[0]);
end;


procedure TTestTLSSocketHandler.TestUpdateKeys;

begin
  AssertFalse('UpdateKeys without a connection',FHandler.UpdateKeys);
  FHandler.CertificateData.Certificate.Value:=TextBytes(ECCert);
  FHandler.CertificateData.PrivateKey.Value:=TextBytes(ECKeySEC1);
  FThread:=TAcceptThread.Create(FStream,FHandler);
  FThread.UpdateKeys:=True;
  FThread.Start;
  FClient.Start;
  Pump(False);
  AssertTrue('Handshake completed',FClient.Connected);
  FClient.SendAppData(TextBytes('ping'));
  Pump(True);
  FinishServer;
  AssertTrue('UpdateKeys succeeded ('+FHandler.LastSSLErrorString+')',FThread.KeysUpdated);
  AssertEquals('KeyUpdate received',1,FClient.KeyUpdatesReceived);
  AssertEquals('Response under the new key','pong:ping',BytesText(FClient.TakeAppData));
  AssertEquals('close_notify received',TLSAlertCloseNotify,FClient.ServerAlert);
end;


{ TServeThread }

constructor TServeThread.Create(aListen: cint; const aCertificate, aKey: TBytes; const aALPN: String);

begin
  FListen:=aListen;
  FCertificate:=aCertificate;
  FKey:=aKey;
  FALPN:=aALPN;
  inherited Create(True);
end;


procedure TServeThread.Execute;

var
  lFD: cint;
  lHandler: TTLSSocketHandler;
  lStream: TSocketStream;
  lBuffer: array[0..255] of AnsiChar;
  lCount: Integer;
  lAnswer: AnsiString;

begin
  lFD:=fpAccept(FListen,nil,nil);
  if lFD<0 then
    Exit;
  lHandler:=TTLSSocketHandler.Create;
  lHandler.CertificateData.Certificate.Value:=FCertificate;
  lHandler.CertificateData.PrivateKey.Value:=FKey;
  lHandler.CertificateData.ALPNProtocols:=FALPN;
  lStream:=TSocketStream.Create(lFD,lHandler);
  try
    lStream.IOTimeout:=PumpTimeoutMs;
    FAccepted:=lHandler.Accept;
    if not FAccepted then
      begin
      FError:=lHandler.LastSSLErrorString;
      Exit;
      end;
    lCount:=lStream.Read(lBuffer,SizeOf(lBuffer));
    if lCount>0 then
      SetString(FRequest,lBuffer,lCount);
    lAnswer:='pong:'+FRequest;
    lStream.WriteBuffer(lAnswer[1],Length(lAnswer));
    lHandler.Shutdown(False);
  finally
    lStream.Free;
  end;
end;


{ TTestTLSSocketClient }

procedure TTestTLSSocketClient.SetUp;

var
  lAddr: TInetSockAddr;
  lLen: TSockLen;

begin
  FListen:=fpSocket(AF_INET,SOCK_STREAM,0);
  AssertTrue('socket',FListen>=0);
  lAddr:=Default(TInetSockAddr);
  lAddr.sin_family:=AF_INET;
  lAddr.sin_addr:=StrToNetAddr('127.0.0.1');
  AssertEquals('bind',0,fpBind(FListen,@lAddr,SizeOf(lAddr)));
  AssertEquals('listen',0,fpListen(FListen,1));
  lLen:=SizeOf(lAddr);
  AssertEquals('getsockname',0,fpGetSockName(FListen,@lAddr,@lLen));
  FPort:=NToHs(lAddr.sin_port);
  FHandler:=TTLSSocketHandler.Create;
  FHandler.VerifyPeerCert:=True;
  MakeCertificate('localhost');
  FAllow:=True;
  FEventChain:=-1;
end;


procedure TTestTLSSocketClient.MakeCertificate(const aHost: String);

var
  lGenerator: TTLSX509Certificate;
  lPair: TCertAndKey;

begin
  lGenerator:=TTLSX509Certificate.Create;
  try
    lGenerator.HostName:=aHost;
    lGenerator.Version:=3;
    lPair:=lGenerator.CreateCertificateAndKey;
  finally
    lGenerator.Free;
  end;
  FCertificate:=lPair.Certificate;
  FKey:=lPair.PrivateKey;
  FHandler.CertificateData.CertCA.Value:=FCertificate;
end;


procedure TTestTLSSocketClient.TearDown;

begin
  if FSocket<>nil then
    FreeAndNil(FSocket)
  else
    FreeAndNil(FHandler);
  if Assigned(FThread) then
    begin
    fpShutdown(FListen,SHUT_RDWR);
    FThread.WaitFor;
    FreeAndNil(FThread);
    end;
  fpClose(FListen);
end;


procedure TTestTLSSocketClient.StartServer(const aALPN: String);

begin
  FThread:=TServeThread.Create(FListen,FCertificate,FKey,aALPN);
  FThread.Start;
end;


function TTestTLSSocketClient.TryConnect(const aHost: String): String;

begin
  FSocket:=TInetSocket.Create(aHost,FPort,FHandler);
  FSocket.IOTimeout:=PumpTimeoutMs;
  try
    FSocket.Connect;
    Result:='';
  except
    on E: ESocketError do
      Result:=E.Message;
  end;
end;


procedure TTestTLSSocketClient.ConnectOK(const aHost: String);

begin
  AssertEquals('Connected to '+aHost,'',TryConnect(aHost));
  AssertTrue('TLS active',FHandler.SSLActive);
end;


procedure TTestTLSSocketClient.ConnectFails(const aHost, aMessage: String);

var
  lError: String;

begin
  lError:=TryConnect(aHost);
  AssertTrue('Connect fails with "'+aMessage+'": "'+lError+'"',Pos(aMessage,lError)>0);
  AssertFalse('TLS not active',FHandler.SSLActive);
  FThread.WaitFor;
  AssertFalse('Server handshake failed',FThread.Accepted);
end;


function TTestTLSSocketClient.Exchange(const aRequest: String): String;

var
  lBuffer: array[0..255] of AnsiChar;
  lCount: Integer;
  lPart: AnsiString;

begin
  FSocket.WriteBuffer(aRequest[1],Length(aRequest));
  Result:='';
  repeat
    lCount:=FSocket.Read(lBuffer,SizeOf(lBuffer));
    if lCount>0 then
      begin
      SetString(lPart,lBuffer,lCount);
      Result:=Result+lPart;
      end;
  until lCount<=0;
end;


procedure TTestTLSSocketClient.DoVerify(Sender: TObject; var Allow: Boolean);

begin
  FEventChain:=Length((Sender as TTLSSocketHandler).PeerCertificates);
  Allow:=FAllow;
end;


procedure TTestTLSSocketClient.TestVerifiedConnection;

begin
  FHandler.OnVerifyCertificate:=@DoVerify;
  StartServer;
  ConnectOK;
  AssertEquals('OnVerifyCertificate saw the chain',1,FEventChain);
  AssertEquals('Server certificate',1,Length(FHandler.PeerCertificates));
  AssertEquals('Response','pong:ping',Exchange('ping'));
  FThread.WaitFor;
  AssertTrue('Server accepted ('+FThread.Error+')',FThread.Accepted);
  AssertEquals('Request','ping',FThread.Request);
end;


procedure TTestTLSSocketClient.TestVerifiedIPAddress;

begin
  StartServer;
  ConnectOK('127.0.0.1');
  AssertEquals('Response','pong:ip',Exchange('ip'));
end;


procedure TTestTLSSocketClient.TestUnknownCA;

begin
  FHandler.CertificateData.CertCA.Value:=TextBytes(ECCert);
  StartServer;
  ConnectFails('localhost','No trusted certification path');
end;


procedure TTestTLSSocketClient.TestHostMismatch;

begin
  MakeCertificate('other.example');
  StartServer;
  ConnectFails('localhost','does not match host localhost');
end;


procedure TTestTLSSocketClient.TestNoVerification;

begin
  FHandler.VerifyPeerCert:=False;
  FHandler.CertificateData.CertCA.Value:=nil;
  StartServer;
  ConnectOK('127.0.0.1');
  AssertEquals('Response','pong:x',Exchange('x'));
end;


procedure TTestTLSSocketClient.TestTrustedCertificateFile;

var
  lFile: String;
  lStream: TFileStream;

begin
  lFile:=GetTempFileName(GetTempDir,'tlsca');
  lStream:=TFileStream.Create(lFile,fmCreate);
  try
    lStream.WriteBuffer(FCertificate[0],Length(FCertificate));
  finally
    lStream.Free;
  end;
  try
    FHandler.CertificateData.CertCA.Value:=nil;
    FHandler.CertificateData.TrustedCertificate.FileName:=lFile;
    StartServer;
    ConnectOK;
    AssertEquals('Response','pong:file',Exchange('file'));
  finally
    DeleteFile(lFile);
  end;
end;


procedure TTestTLSSocketClient.TestTrustedCertsDir;

var
  lDir: String;
  lStream: TFileStream;

begin
  lDir:=IncludeTrailingPathDelimiter(GetTempDir)+'tlscadir'+IntToStr(GetProcessID)+PathDelim;
  AssertTrue('Create the directory',ForceDirectories(lDir));
  lStream:=TFileStream.Create(lDir+'server.crt',fmCreate);
  try
    lStream.WriteBuffer(FCertificate[0],Length(FCertificate));
  finally
    lStream.Free;
  end;
  try
    FHandler.CertificateData.CertCA.Value:=nil;
    FHandler.CertificateData.TrustedCertsDir:=lDir;
    StartServer;
    ConnectOK;
    AssertEquals('Response','pong:dir',Exchange('dir'));
  finally
    DeleteFile(lDir+'server.crt');
    RemoveDir(lDir);
  end;
end;


procedure TTestTLSSocketClient.TestOnVerifyCertificate;

begin
  FHandler.OnVerifyCertificate:=@DoVerify;
  FAllow:=False;
  StartServer;
  ConnectFails('localhost','rejected by OnVerifyCertificate');
  AssertEquals('Event saw the chain',1,FEventChain);
end;


procedure TTestTLSSocketClient.TestALPN;

begin
  FHandler.CertificateData.ALPNProtocols:='http/1.1';
  StartServer('h2,http/1.1');
  ConnectOK;
  AssertEquals('Selected protocol','http/1.1',FHandler.GetSelectedALPNProtocol);
end;


procedure TTestTLSSocketClient.TestTLS12Refused;

begin
  FHandler.SSLType:=stTLSv1_2;
  StartServer;
  ConnectFails('localhost','TLS 1.3');
end;


procedure TTestTLSSocketClient.TestSystemTrustStore;

begin
  FHandler.CertificateData.CertCA.Value:=nil;
  StartServer;
  ConnectFails('localhost','No trusted certification path');
end;


initialization
  RegisterTest(TTestTLSSocketHandler);
  RegisterTest(TTestTLSSocketClient);
end.
