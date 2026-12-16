{
  This file is part of the Free Component Library.
  Tests for the QUIC TLS sessions of the OpenSSL and GnuTLS backends: in-memory handshakes between a client and a
  server session. See the file COPYING.FPC, included in this distribution, for details about the copyright.
}
unit utquictls;

{$mode objfpc}{$H+}
{$INTERFACES CORBA}

interface

uses
  SysUtils, Classes, fpcunit, testregistry, FpQuic.Consts, FpQuic.Buffers, FpQuic.TransportParams, FpQuic.TLS,
  FpQuic.GnuTLS, utquichelpers;

type
  TTLSPeer = class;

  // Records the TLS output of one side and forwards handshake data to the other side.
  TTLSPeer = class(TObject, IQuicTLSEvents)
  public
    TLSObject: TQuicTLSSession;
    TLS: IQuicTLS;
    Context: TQuicTLSContext;
    Peer: TTLSPeer;
    Pending: array of record
      Level: TQuicEncryptionLevel;
      Data: TBytes;
    end;
    WriteSecrets: array[TQuicEncryptionLevel] of TBytes;
    ReadSecrets: array[TQuicEncryptionLevel] of TBytes;
    Suite: TQuicCipherSuite;
    PeerParams: TBytes;
    Alert: Integer;
    AppDataReceived: Integer;
    EarlyWriteSecret: TBytes;
    EarlyReadSecret: TBytes;
    Ticket: TBytes;
    OwnsContext: Boolean;
    // Name of the event that raises an exception: send, secret, params, alert, early or ticket.
    FailOn: String;
    procedure CheckFail(const aEvent: String);
    constructor Create(aBackend: TQuicTLSBackend; aIsServer: Boolean; const aConfig: TQuicTLSConfig);
    constructor CreateShared(aContext: TQuicTLSContext);
    destructor Destroy; override;
    procedure TLSSendCrypto(aLevel: TQuicEncryptionLevel; const aData: TBytes);
    procedure TLSSecret(aLevel: TQuicEncryptionLevel; aWrite: Boolean; aSuite: TQuicCipherSuite; const aSecret: TBytes);
    procedure TLSPeerTransportParams(const aParams: TBytes);
    procedure TLSAlert(aAlert: Byte);
    procedure TLSEarlySecret(aWrite: Boolean; aSuite: TQuicCipherSuite; const aSecret: TBytes);
    procedure TLSSessionTicket(const aTicket: TBytes);
    function Flush: Boolean;
  end;

  // TLS session tests run for each pairing of client and server backend.
  TTestQuicTLS = class(TTestCase)
  protected
    FClient, FServer: TTLSPeer;
    // Backend of the client session.
    function ClientBackend: TQuicTLSBackend; virtual; abstract;
    // Backend of the server session.
    function ServerBackend: TQuicTLSBackend; virtual; abstract;
    function ServerConfig: TQuicTLSConfig;
    function ClientConfig: TQuicTLSConfig;
    procedure Handshake(const aClient, aServer: TQuicTLSConfig);
    procedure Exchange(const aClientParams, aServerParams: TBytes);
    function FirstTicket(aServerContext: TQuicTLSContext; const aClient: TQuicTLSConfig): TBytes;
    function FailingHandshake(const aClient, aServer: TQuicTLSConfig; aServerFails: Boolean;
      const aEvent: String): String;
    procedure ExpectConfigError(const aConfig: TQuicTLSConfig; const aMessage: String);
    procedure TearDown; override;
  published
    procedure TestResumptionWithEarlyData;
    procedure TestEarlyDataRejectedForLowerLimits;
    procedure TestEarlySecretException;
    procedure TestReplayedEarlyData;
    procedure TestResumptionWithoutEarlyData;
    procedure TestInvalidTickets;
    procedure TestCertificateData;
    procedure TestBadCertificateData;
    procedure TestHandshake;
    procedure TestCipherSuites;
    procedure TestKeyLog;
    procedure TestVerifiedHandshake;
    procedure TestVerifiedByCAPath;
    procedure TestWrongServerName;
    procedure TestDefaultTrustStore;
    procedure TestAlpnMismatch;
    procedure TestBadCertificateFile;
    procedure TestEventExceptions;
    procedure TestKeyLogError;
    procedure TestVerifyNeedsServerName;
    procedure TestMissingCAFile;
    procedure TestInvalidCipherSuites;
    procedure TestUnsupportedCipherSuite;
  end;

  // OpenSSL client and server.
  TTestQuicOpenSSLTLS = class(TTestQuicTLS)
  protected
    function ClientBackend: TQuicTLSBackend; override;
    function ServerBackend: TQuicTLSBackend; override;
  end;

  // GnuTLS client and server.
  TTestQuicGnuTLSTLS = class(TTestQuicTLS)
  protected
    function ClientBackend: TQuicTLSBackend; override;
    function ServerBackend: TQuicTLSBackend; override;
  published
    procedure TestExpiredEarlyTicket;
    procedure TestReplayKeys;
    procedure TestMissingTransportParams;
    procedure TestInvalidPostHandshakeData;
  end;

  // GnuTLS client and OpenSSL server.
  TTestQuicGnuTLSClientTLS = class(TTestQuicTLS)
  protected
    function ClientBackend: TQuicTLSBackend; override;
    function ServerBackend: TQuicTLSBackend; override;
  end;

  // OpenSSL client and GnuTLS server.
  TTestQuicGnuTLSServerTLS = class(TTestQuicTLS)
  protected
    function ClientBackend: TQuicTLSBackend; override;
    function ServerBackend: TQuicTLSBackend; override;
  end;

implementation

{ TTLSPeer }

constructor TTLSPeer.Create(aBackend: TQuicTLSBackend; aIsServer: Boolean; const aConfig: TQuicTLSConfig);

begin
  CreateShared(aBackend.CreateContext(aIsServer,aConfig));
  OwnsContext:=True;
end;


constructor TTLSPeer.CreateShared(aContext: TQuicTLSContext);

begin
  Alert:=-1;
  Context:=aContext;
  TLSObject:=Context.CreateSession;
  TLS:=TLSObject;
end;


destructor TTLSPeer.Destroy;

begin
  TLSObject.Free;
  if OwnsContext then
    Context.Free;
  inherited Destroy;
end;


procedure TTLSPeer.CheckFail(const aEvent: String);

begin
  if FailOn=aEvent then
    raise Exception.Create('Event '+aEvent+' failed');
end;


procedure TTLSPeer.TLSEarlySecret(aWrite: Boolean; aSuite: TQuicCipherSuite; const aSecret: TBytes);

begin
  CheckFail('early');
  if aWrite then
    EarlyWriteSecret:=aSecret
  else
    EarlyReadSecret:=aSecret;
end;


procedure TTLSPeer.TLSSessionTicket(const aTicket: TBytes);

begin
  CheckFail('ticket');
  Ticket:=aTicket;
end;


procedure TTLSPeer.TLSSendCrypto(aLevel: TQuicEncryptionLevel; const aData: TBytes);

begin
  CheckFail('send');
  SetLength(Pending,Length(Pending)+1);
  Pending[High(Pending)].Level:=aLevel;
  Pending[High(Pending)].Data:=aData;
end;


procedure TTLSPeer.TLSSecret(aLevel: TQuicEncryptionLevel; aWrite: Boolean; aSuite: TQuicCipherSuite;
  const aSecret: TBytes);

begin
  CheckFail('secret');
  Suite:=aSuite;
  if aWrite then
    WriteSecrets[aLevel]:=aSecret
  else
    ReadSecrets[aLevel]:=aSecret;
end;


procedure TTLSPeer.TLSPeerTransportParams(const aParams: TBytes);

begin
  CheckFail('params');
  PeerParams:=aParams;
end;


procedure TTLSPeer.TLSAlert(aAlert: Byte);

begin
  CheckFail('alert');
  Alert:=aAlert;
end;


function TTLSPeer.Flush: Boolean;

var
  lLevel: TQuicEncryptionLevel;
  lData: TBytes;

begin
  Result:=Length(Pending)>0;
  while Length(Pending)>0 do
    begin
    lLevel:=Pending[0].Level;
    lData:=Pending[0].Data;
    Delete(Pending,0,1);
    if Peer.TLS.IsComplete and (lLevel=qelApplication) then
      Inc(Peer.AppDataReceived);
    Peer.TLS.ProvideData(lLevel,lData);
    end;
end;


{ TTestQuicTLS }

function TTestQuicTLS.ServerConfig: TQuicTLSConfig;

begin
  Result:=Default(TQuicTLSConfig);
  Result.Alpn:=['h3','hq-interop'];
  Result.CertificateFile:=TestDataDir+'server.crt';
  Result.PrivateKeyFile:=TestDataDir+'server.key';
end;


function TTestQuicTLS.ClientConfig: TQuicTLSConfig;

begin
  Result:=Default(TQuicTLSConfig);
  Result.Alpn:=['hq-interop'];
  Result.ServerName:='localhost';
end;


procedure TTestQuicTLS.Handshake(const aClient, aServer: TQuicTLSConfig);

var
  lRounds: Integer;

begin
  FClient:=TTLSPeer.Create(ClientBackend,False,aClient);
  FServer:=TTLSPeer.Create(ServerBackend,True,aServer);
  FClient.Peer:=FServer;
  FServer.Peer:=FClient;
  FServer.TLS.Start(FServer,QuicHexToBytes('0401aa'));
  FClient.TLS.Start(FClient,QuicHexToBytes('0402bbbb'));
  lRounds:=0;
  while (FClient.Flush or FServer.Flush) and (lRounds<20) do
    Inc(lRounds);
end;


// Encoded server transport parameters with the given connection data limit.
function ServerParamBytes(aMaxData: QWord): TBytes;

var
  lParams: TQuicTransportParams;

begin
  lParams:=QuicDefaultTransportParams;
  lParams.InitialMaxData:=aMaxData;
  lParams.InitialMaxStreamsBidi:=10;
  Result:=QuicEncodeTransportParams(lParams);
end;


procedure TTestQuicTLS.Exchange(const aClientParams, aServerParams: TBytes);

var
  lRounds: Integer;

begin
  FClient.Peer:=FServer;
  FServer.Peer:=FClient;
  FServer.TLS.Start(FServer,aServerParams);
  FClient.TLS.Start(FClient,aClientParams);
  lRounds:=0;
  while (FClient.Flush or FServer.Flush) and (lRounds<20) do
    Inc(lRounds);
end;


function TTestQuicTLS.FirstTicket(aServerContext: TQuicTLSContext; const aClient: TQuicTLSConfig): TBytes;

begin
  FClient:=TTLSPeer.Create(ClientBackend,False,aClient);
  FServer:=TTLSPeer.CreateShared(aServerContext);
  Exchange(QuicHexToBytes('0402bbbb'),ServerParamBytes(1000));
  AssertTrue('Full handshake complete',FClient.TLS.IsComplete);
  AssertFalse('No early data on a full handshake',FClient.TLS.EarlyDataAccepted);
  AssertEquals('No early secret on a full handshake',0,Length(FClient.EarlyWriteSecret));
  Result:=FClient.Ticket;
  AssertTrue('Ticket received',Length(Result)>0);
  TearDown;
end;


procedure TTestQuicTLS.TestResumptionWithEarlyData;

var
  lServer, lClient: TQuicTLSConfig;
  lContext: TQuicTLSContext;
  lTicket, lParams: TBytes;

begin
  lServer:=ServerConfig;
  lServer.EnableEarlyData:=True;
  lClient:=ClientConfig;
  lClient.EnableEarlyData:=True;
  lContext:=ServerBackend.CreateContext(True,lServer);
  try
    lTicket:=FirstTicket(lContext,lClient);
    FClient:=TTLSPeer.Create(ClientBackend,False,lClient);
    FServer:=TTLSPeer.CreateShared(lContext);
    AssertTrue('0-RTT possible',FClient.TLS.Resume(lTicket,lParams));
    AssertEquals('Remembered server parameters',QuicBytesToHex(ServerParamBytes(1000)),QuicBytesToHex(lParams));
    Exchange(QuicHexToBytes('0402bbbb'),ServerParamBytes(1000));
    AssertTrue('Resumed handshake complete',FServer.TLS.IsComplete);
    AssertTrue('Client early secret',Length(FClient.EarlyWriteSecret)>0);
    AssertTrue('Server accepted early data',FServer.TLS.EarlyDataAccepted);
    AssertTrue('Client sees early data accepted',FClient.TLS.EarlyDataAccepted);
    AssertTrue('Early secrets match',QuicBytesEqual(FClient.EarlyWriteSecret,FServer.EarlyReadSecret));
  finally
    TearDown;
    lContext.Free;
  end;
end;


procedure TTestQuicTLS.TestEarlyDataRejectedForLowerLimits;

var
  lServer, lClient: TQuicTLSConfig;
  lContext: TQuicTLSContext;
  lTicket, lParams: TBytes;

begin
  lServer:=ServerConfig;
  lServer.EnableEarlyData:=True;
  lClient:=ClientConfig;
  lClient.EnableEarlyData:=True;
  lContext:=ServerBackend.CreateContext(True,lServer);
  try
    lTicket:=FirstTicket(lContext,lClient);
    FClient:=TTLSPeer.Create(ClientBackend,False,lClient);
    FServer:=TTLSPeer.CreateShared(lContext);
    AssertTrue('0-RTT attempted',FClient.TLS.Resume(lTicket,lParams));
    Exchange(QuicHexToBytes('0402bbbb'),ServerParamBytes(500));
    AssertTrue('Handshake complete',FClient.TLS.IsComplete);
    AssertFalse('Client sees early data rejected',FClient.TLS.EarlyDataAccepted);
    AssertEquals('Server has no early secret',0,Length(FServer.EarlyReadSecret));
  finally
    TearDown;
    lContext.Free;
  end;
end;


procedure TTestQuicTLS.TestResumptionWithoutEarlyData;

var
  lClient: TQuicTLSConfig;
  lContext: TQuicTLSContext;
  lTicket, lParams: TBytes;

begin
  lClient:=ClientConfig;
  lContext:=ServerBackend.CreateContext(True,ServerConfig);
  try
    lTicket:=FirstTicket(lContext,lClient);
    FClient:=TTLSPeer.Create(ClientBackend,False,lClient);
    FServer:=TTLSPeer.CreateShared(lContext);
    AssertFalse('No 0-RTT without EnableEarlyData',FClient.TLS.Resume(lTicket,lParams));
    AssertEquals('No parameters',0,Length(lParams));
    Exchange(QuicHexToBytes('0402bbbb'),ServerParamBytes(1000));
    AssertTrue('Resumed handshake complete',FClient.TLS.IsComplete);
  finally
    TearDown;
    lContext.Free;
  end;
end;


procedure TTestQuicTLS.TestInvalidTickets;

var
  lParams: TBytes;

begin
  FClient:=TTLSPeer.Create(ClientBackend,False,ClientConfig);
  AssertFalse('Truncated ticket',FClient.TLS.Resume(QuicHexToBytes('0501'),lParams));
  AssertFalse('Invalid session',FClient.TLS.Resume(QuicHexToBytes('030102030000'),lParams));
end;


procedure TTestQuicTLS.TestCertificateData;

var
  lServer: TQuicTLSConfig;
  lCert: TBytes;

begin
  lServer:=ServerConfig;
  lCert:=FileBytes(TestDataDir+'server.crt');
  lServer.CertificateData:=Concat(lCert,lCert);
  lServer.PrivateKeyData:=FileBytes(TestDataDir+'server.key');
  lServer.CertificateFile:='';
  lServer.PrivateKeyFile:='';
  Handshake(ClientConfig,lServer);
  AssertTrue('Handshake with in-memory certificate',FClient.TLS.IsComplete);
end;


procedure TTestQuicTLS.TestBadCertificateData;

var
  lServer: TQuicTLSConfig;

begin
  lServer:=ServerConfig;
  lServer.CertificateData:=QuicHexToBytes('2d2d2d');
  lServer.PrivateKeyData:=FileBytes(TestDataDir+'server.key');
  try
    ServerBackend.CreateContext(True,lServer).Free;
    Fail('Invalid certificate data must fail');
  except
    on E: EQuicTLS do
      AssertTrue('Message',Pos('certificate',E.Message)>0);
  end;
end;


procedure TTestQuicTLS.TearDown;

begin
  FreeAndNil(FClient);
  FreeAndNil(FServer);
end;


procedure TTestQuicTLS.TestHandshake;

var
  lLevel: TQuicEncryptionLevel;

begin
  Handshake(ClientConfig,ServerConfig);
  AssertTrue('Client complete',FClient.TLS.IsComplete);
  AssertTrue('Server complete',FServer.TLS.IsComplete);
  AssertEquals('No client alert',-1,FClient.Alert);
  AssertEquals('No server alert',-1,FServer.Alert);
  AssertEquals('Client ALPN','hq-interop',FClient.TLS.NegotiatedAlpn);
  AssertEquals('Server ALPN','hq-interop',FServer.TLS.NegotiatedAlpn);
  AssertEquals('Server saw client params','0402bbbb',QuicBytesToHex(FServer.PeerParams));
  AssertEquals('Client saw server params','0401aa',QuicBytesToHex(FClient.PeerParams));
  for lLevel:=qelHandshake to qelApplication do
    begin
    AssertTrue('Client write secret',Length(FClient.WriteSecrets[lLevel])>0);
    AssertTrue('Client write = server read',QuicBytesEqual(FClient.WriteSecrets[lLevel],FServer.ReadSecrets[lLevel]));
    AssertTrue('Server write = client read',QuicBytesEqual(FServer.WriteSecrets[lLevel],FClient.ReadSecrets[lLevel]));
    end;
  AssertTrue('Session tickets delivered after completion',FClient.AppDataReceived>0);
end;


procedure TTestQuicTLS.TestCipherSuites;

const
  Names: array[TQuicCipherSuite] of AnsiString = ('TLS_AES_128_GCM_SHA256','TLS_AES_256_GCM_SHA384',
    'TLS_CHACHA20_POLY1305_SHA256');
  SecretLengths: array[TQuicCipherSuite] of Integer = (32,48,32);

var
  lSuite: TQuicCipherSuite;
  lClient: TQuicTLSConfig;

begin
  for lSuite:=Low(TQuicCipherSuite) to High(TQuicCipherSuite) do
    begin
    lClient:=ClientConfig;
    lClient.CipherSuites:=Names[lSuite];
    Handshake(lClient,ServerConfig);
    AssertTrue('Complete '+Names[lSuite],FClient.TLS.IsComplete);
    AssertTrue('Suite '+Names[lSuite],FClient.Suite=lSuite);
    AssertEquals('Secret length',SecretLengths[lSuite],Length(FClient.WriteSecrets[qelApplication]));
    TearDown;
    end;
end;


procedure TTestQuicTLS.TestKeyLog;

var
  lClient: TQuicTLSConfig;
  lFileName: String;
  lLines: TStringList;

begin
  lFileName:=GetTempFileName;
  DeleteFile(lFileName);
  lClient:=ClientConfig;
  lClient.KeyLogFile:=lFileName;
  Handshake(lClient,ServerConfig);
  AssertTrue('Complete',FClient.TLS.IsComplete);
  lLines:=TStringList.Create;
  try
    lLines.LoadFromFile(lFileName);
    AssertEquals('One line per secret',5,lLines.Count);
    AssertTrue('Server handshake secret logged',Pos('SERVER_HANDSHAKE_TRAFFIC_SECRET ',lLines.Text)>0);
    AssertTrue('Client application secret logged',Pos('CLIENT_TRAFFIC_SECRET_0 ',lLines.Text)>0);
  finally
    lLines.Free;
    DeleteFile(lFileName);
  end;
end;


procedure TTestQuicTLS.TestVerifiedHandshake;

var
  lClient: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.VerifyPeer:=True;
  lClient.CAFile:=TestDataDir+'server.crt';
  Handshake(lClient,ServerConfig);
  AssertTrue('Verified handshake complete',FClient.TLS.IsComplete);
end;


procedure TTestQuicTLS.TestVerifiedByCAPath;

var
  lClient: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.VerifyPeer:=True;
  lClient.CAPath:=TestDataDir+'capath';
  Handshake(lClient,ServerConfig);
  AssertTrue('Handshake verified with a hashed CA directory',FClient.TLS.IsComplete);
end;


procedure TTestQuicTLS.TestWrongServerName;

var
  lClient: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.VerifyPeer:=True;
  lClient.CAFile:=TestDataDir+'server.crt';
  lClient.ServerName:='example.org';
  Handshake(lClient,ServerConfig);
  AssertFalse('Not complete',FClient.TLS.IsComplete);
  AssertTrue('Client sent an alert',FClient.Alert>0);
end;


procedure TTestQuicTLS.TestDefaultTrustStore;

var
  lClient: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.VerifyPeer:=True;
  Handshake(lClient,ServerConfig);
  AssertFalse('Self-signed certificate rejected',FClient.TLS.IsComplete);
  AssertTrue('Client sent an alert',FClient.Alert>0);
end;


procedure TTestQuicTLS.TestAlpnMismatch;

var
  lClient: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.Alpn:=['other'];
  Handshake(lClient,ServerConfig);
  AssertEquals('no_application_protocol alert',120,FServer.Alert);
  AssertFalse('Server not complete',FServer.TLS.IsComplete);
end;


procedure TTestQuicTLS.TestBadCertificateFile;

var
  lServer: TQuicTLSConfig;

begin
  lServer:=ServerConfig;
  lServer.CertificateFile:=TestDataDir+'missing.crt';
  try
    ServerBackend.CreateContext(True,lServer).Free;
    Fail('Missing certificate must fail');
  except
    on E: EQuicTLS do
      AssertTrue('Message',Pos('certificate',E.Message)>0);
  end;
end;


function TTestQuicTLS.FailingHandshake(const aClient, aServer: TQuicTLSConfig; aServerFails: Boolean;
  const aEvent: String): String;

begin
  FClient:=TTLSPeer.Create(ClientBackend,False,aClient);
  FServer:=TTLSPeer.Create(ServerBackend,True,aServer);
  if aServerFails then
    FServer.FailOn:=aEvent
  else
    FClient.FailOn:=aEvent;
  Result:='';
  try
    Exchange(QuicHexToBytes('0402bbbb'),QuicHexToBytes('0401aa'));
  except
    on E: Exception do
      Result:=E.Message;
  end;
  TearDown;
end;


procedure TTestQuicTLS.ExpectConfigError(const aConfig: TQuicTLSConfig; const aMessage: String);

begin
  try
    ClientBackend.CreateContext(False,aConfig).Free;
    Fail('Context creation must fail: '+aMessage);
  except
    on E: EQuicTLS do
      AssertEquals('Message',aMessage,E.Message);
  end;
end;


procedure TTestQuicTLS.TestEventExceptions;

const
  ClientEvents: array[0..3] of String = ('send','secret','params','ticket');

var
  lEvent: String;
  lClient: TQuicTLSConfig;

begin
  for lEvent in ClientEvents do
    AssertEquals('Client '+lEvent,'Event '+lEvent+' failed',FailingHandshake(ClientConfig,ServerConfig,False,lEvent));
  lClient:=ClientConfig;
  lClient.Alpn:=['other'];
  AssertEquals('Server alert','Event alert failed',FailingHandshake(lClient,ServerConfig,True,'alert'));
end;


procedure TTestQuicTLS.TestEarlySecretException;

var
  lServer, lClient: TQuicTLSConfig;
  lContext: TQuicTLSContext;
  lTicket, lParams: TBytes;

begin
  lServer:=ServerConfig;
  lServer.EnableEarlyData:=True;
  lClient:=ClientConfig;
  lClient.EnableEarlyData:=True;
  lContext:=ServerBackend.CreateContext(True,lServer);
  try
    lTicket:=FirstTicket(lContext,lClient);
    FClient:=TTLSPeer.Create(ClientBackend,False,lClient);
    FServer:=TTLSPeer.CreateShared(lContext);
    FClient.FailOn:='early';
    AssertTrue('0-RTT possible',FClient.TLS.Resume(lTicket,lParams));
    try
      Exchange(QuicHexToBytes('0402bbbb'),ServerParamBytes(1000));
      Fail('The early secret event must fail');
    except
      on E: Exception do
        AssertEquals('Message','Event early failed',E.Message);
    end;
  finally
    TearDown;
    lContext.Free;
  end;
end;


procedure TTestQuicTLS.TestReplayedEarlyData;

var
  lServer, lClient: TQuicTLSConfig;
  lContext: TQuicTLSContext;
  lTicket, lParams, lHello: TBytes;
  lReplay: TTLSPeer;
  lIndex: Integer;

begin
  lServer:=ServerConfig;
  lServer.EnableEarlyData:=True;
  lClient:=ClientConfig;
  lClient.EnableEarlyData:=True;
  lContext:=ServerBackend.CreateContext(True,lServer);
  lReplay:=nil;
  try
    lTicket:=FirstTicket(lContext,lClient);
    FClient:=TTLSPeer.Create(ClientBackend,False,lClient);
    FServer:=TTLSPeer.CreateShared(lContext);
    lReplay:=TTLSPeer.CreateShared(lContext);
    AssertTrue('0-RTT possible',FClient.TLS.Resume(lTicket,lParams));
    FClient.TLS.Start(FClient,QuicHexToBytes('0402bbbb'));
    lHello:=nil;
    for lIndex:=0 to High(FClient.Pending) do
      lHello:=Concat(lHello,FClient.Pending[lIndex].Data);
    FServer.TLS.Start(FServer,ServerParamBytes(1000));
    FServer.TLS.ProvideData(qelInitial,lHello);
    AssertTrue('First server accepts 0-RTT',Length(FServer.EarlyReadSecret)>0);
    lReplay.TLS.Start(lReplay,ServerParamBytes(1000));
    lReplay.TLS.ProvideData(qelInitial,lHello);
    AssertEquals('Replayed 0-RTT refused',0,Length(lReplay.EarlyReadSecret));
  finally
    lReplay.Free;
    TearDown;
    lContext.Free;
  end;
end;


procedure TTestQuicTLS.TestKeyLogError;

var
  lClient: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.KeyLogFile:=TestDataDir+'missing-directory'+PathDelim+'keys.log';
  try
    Handshake(lClient,ServerConfig);
    Fail('Writing the key log must fail');
  except
    on E: EFCreateError do
      AssertFalse('Not complete',FClient.TLS.IsComplete);
  end;
end;


procedure TTestQuicTLS.TestVerifyNeedsServerName;

var
  lClient: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.VerifyPeer:=True;
  lClient.ServerName:='';
  ExpectConfigError(lClient,'VerifyPeer needs a ServerName');
end;


procedure TTestQuicTLS.TestMissingCAFile;

var
  lClient: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.VerifyPeer:=True;
  lClient.CAFile:=TestDataDir+'missing.crt';
  ExpectConfigError(lClient,'Cannot load the CA certificates');
end;


procedure TTestQuicTLS.TestInvalidCipherSuites;

var
  lClient: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.CipherSuites:='TLS_BOGUS';
  ExpectConfigError(lClient,'Invalid cipher suites');
end;


procedure TTestQuicTLS.TestUnsupportedCipherSuite;

var
  lClient, lServer: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.CipherSuites:='TLS_AES_128_CCM_SHA256';
  lServer:=ServerConfig;
  lServer.CipherSuites:='TLS_AES_128_CCM_SHA256';
  AssertTrue('CCM refused',Pos('is not supported by QUIC',FailingHandshake(lClient,lServer,False,''))>0);
end;


{ TTestQuicOpenSSLTLS }

function TTestQuicOpenSSLTLS.ClientBackend: TQuicTLSBackend;

begin
  Result:=OpenSSLBackend;
end;


function TTestQuicOpenSSLTLS.ServerBackend: TQuicTLSBackend;

begin
  Result:=OpenSSLBackend;
end;


{ TTestQuicGnuTLSTLS }

function TTestQuicGnuTLSTLS.ClientBackend: TQuicTLSBackend;

begin
  Result:=GnuTLSBackend;
end;


function TTestQuicGnuTLSTLS.ServerBackend: TQuicTLSBackend;

begin
  Result:=GnuTLSBackend;
end;


procedure TTestQuicGnuTLSTLS.TestExpiredEarlyTicket;

var
  lServer, lClient: TQuicTLSConfig;
  lContext: TQuicTLSContext;
  lReader: TQuicReader;
  lWriter: TQuicWriter;
  lTicket, lParams: TBytes;

begin
  lServer:=ServerConfig;
  lServer.EnableEarlyData:=True;
  lClient:=ClientConfig;
  lClient.EnableEarlyData:=True;
  lContext:=ServerBackend.CreateContext(True,lServer);
  try
    lTicket:=FirstTicket(lContext,lClient);
    lReader.InitBytes(lTicket);
    lWriter.Init;
    lWriter.WriteVarBytes(lReader.ReadVarBytes);
    lWriter.WriteVarBytes(lReader.ReadVarBytes);
    lWriter.WriteVarInt(1);
    FClient:=TTLSPeer.Create(ClientBackend,False,lClient);
    FServer:=TTLSPeer.CreateShared(lContext);
    AssertFalse('No 0-RTT after the end of the 0-RTT period',FClient.TLS.Resume(lWriter.ToBytes,lParams));
    AssertEquals('No remembered parameters',0,Length(lParams));
    Exchange(QuicHexToBytes('0402bbbb'),ServerParamBytes(1000));
    AssertTrue('Resumed handshake complete',FClient.TLS.IsComplete);
    AssertFalse('No early data on the server',FServer.TLS.EarlyDataAccepted);
    AssertEquals('No early secret',0,Length(FClient.EarlyWriteSecret));
  finally
    TearDown;
    lContext.Free;
  end;
end;


procedure TTestQuicGnuTLSTLS.TestReplayKeys;

var
  lContext: TQuicGnuTLSContext;

begin
  lContext:=ServerBackend.CreateContext(True,ServerConfig) as TQuicGnuTLSContext;
  try
    AssertTrue('New key',lContext.AddReplayKey('a',1));
    AssertTrue('Expired key forgotten',lContext.AddReplayKey('a',1));
    AssertTrue('Other key',lContext.AddReplayKey('b',High(Int32)));
    AssertFalse('Known key',lContext.AddReplayKey('b',High(Int32)));
  finally
    lContext.Free;
  end;
end;


procedure TTestQuicGnuTLSTLS.TestMissingTransportParams;

begin
  FClient:=TTLSPeer.Create(ClientBackend,False,ClientConfig);
  FServer:=TTLSPeer.Create(ServerBackend,True,ServerConfig);
  Exchange(nil,QuicHexToBytes('0401aa'));
  AssertEquals('missing_extension alert',109,FServer.Alert);
  AssertFalse('Server not complete',FServer.TLS.IsComplete);
end;


procedure TTestQuicGnuTLSTLS.TestInvalidPostHandshakeData;

begin
  Handshake(ClientConfig,ServerConfig);
  AssertTrue('Complete',FClient.TLS.IsComplete);
  FClient.TLS.ProvideData(qelApplication,QuicHexToBytes('ff000001aa'));
  AssertTrue('Client sent an alert',FClient.Alert>0);
end;


{ TTestQuicGnuTLSClientTLS }

function TTestQuicGnuTLSClientTLS.ClientBackend: TQuicTLSBackend;

begin
  Result:=GnuTLSBackend;
end;


function TTestQuicGnuTLSClientTLS.ServerBackend: TQuicTLSBackend;

begin
  Result:=OpenSSLBackend;
end;


{ TTestQuicGnuTLSServerTLS }

function TTestQuicGnuTLSServerTLS.ClientBackend: TQuicTLSBackend;

begin
  Result:=OpenSSLBackend;
end;


function TTestQuicGnuTLSServerTLS.ServerBackend: TQuicTLSBackend;

begin
  Result:=GnuTLSBackend;
end;


initialization
  RegisterTest(TTestQuicOpenSSLTLS);
  RegisterTest(TTestQuicGnuTLSTLS);
  RegisterTest(TTestQuicGnuTLSClientTLS);
  RegisterTest(TTestQuicGnuTLSServerTLS);
end.
