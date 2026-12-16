{
  This file is part of the Free Component Library.
  Tests for the native QUIC TLS backend: ciphers, and in-memory handshakes against itself, OpenSSL and GnuTLS.
  See the file COPYING.FPC, included in this distribution, for details about the copyright.
}
unit utquicnative;

{$mode objfpc}{$H+}

interface

uses
  SysUtils, Classes, fpcunit, testregistry, FpTls.Types, FpTls.Client, FpTls.Server, FpQuic.Consts, FpQuic.Buffers,
  FpQuic.Crypto, FpQuic.TLS, FpQuic.Native, utquichelpers, utquictls;

type
  // Native backend tests.
  TTestQuicNative = class(TTestCase)
  private
    FClient, FServer: TTLSPeer;
    function ServerConfig: TQuicTLSConfig;
    function ClientConfig: TQuicTLSConfig;
    procedure Exchange;
    procedure Handshake(aClientBackend, aServerBackend: TQuicTLSBackend; const aClient, aServer: TQuicTLSConfig);
    procedure CheckHandshake(const aName: String);
    function NativeServerContext(const aConfig: TQuicTLSConfig): TQuicNativeContext;
    function FailingHandshake(const aClient, aServer: TQuicTLSConfig; aServerFails: Boolean;
      const aEvent: String): String;
    procedure ExpectConfigError(aIsServer: Boolean; const aConfig: TQuicTLSConfig; const aMessage: String);
    function NativeClientHello: TBytes;
    function ServerAlertFor(const aHello: TBytes; aLevel: TQuicEncryptionLevel): Integer;
  protected
    procedure TearDown; override;
  published
    procedure TestHeaderProtectionVectors;
    procedure TestCiphersMatchOpenSSL;
    procedure TestRetryIntegrityTag;
    procedure TestHandshake;
    procedure TestOpenSSLServer;
    procedure TestOpenSSLClient;
    procedure TestGnuTLSServer;
    procedure TestGnuTLSClient;
    procedure TestCipherSuites;
    procedure TestHelloRetryRequest;
    procedure TestOpenSSLClientHelloRetry;
    procedure TestClientHello;
    procedure TestMissingTransportParams;
    procedure TestSessionIDRejected;
    procedure TestWrongLevel;
    procedure TestKeyUpdateRejected;
    procedure TestAlpnMismatch;
    procedure TestOpenSSLAlpnMismatch;
    procedure TestMissingAlpn;
    procedure TestVerifiedHandshake;
    procedure TestVerifiedByCAPath;
    procedure TestWrongServerName;
    procedure TestDefaultTrustStore;
    procedure TestKeyLog;
    procedure TestKeyLogError;
    procedure TestEventExceptions;
    procedure TestConfigErrors;
    procedure TestCertificateData;
    procedure TestNoResumption;
  end;

implementation

const
  ClientParams = '0402bbbb';
  ServerParams = '0401aa';


{ TTestQuicNative }

function TTestQuicNative.ServerConfig: TQuicTLSConfig;

begin
  Result:=Default(TQuicTLSConfig);
  Result.Alpn:=['h3','hq-interop'];
  Result.CertificateFile:=TestDataDir+'server.crt';
  Result.PrivateKeyFile:=TestDataDir+'server.key';
end;


function TTestQuicNative.ClientConfig: TQuicTLSConfig;

begin
  Result:=Default(TQuicTLSConfig);
  Result.Alpn:=['hq-interop'];
  Result.ServerName:='localhost';
end;


procedure TTestQuicNative.TearDown;

begin
  FreeAndNil(FClient);
  FreeAndNil(FServer);
end;


procedure TTestQuicNative.Exchange;

var
  lRounds: Integer;

begin
  FClient.Peer:=FServer;
  FServer.Peer:=FClient;
  FServer.TLS.Start(FServer,QuicHexToBytes(ServerParams));
  FClient.TLS.Start(FClient,QuicHexToBytes(ClientParams));
  lRounds:=0;
  while (FClient.Flush or FServer.Flush) and (lRounds<20) do
    Inc(lRounds);
end;


procedure TTestQuicNative.Handshake(aClientBackend, aServerBackend: TQuicTLSBackend; const aClient,
  aServer: TQuicTLSConfig);

begin
  FClient:=TTLSPeer.Create(aClientBackend,False,aClient);
  FServer:=TTLSPeer.Create(aServerBackend,True,aServer);
  Exchange;
end;


procedure TTestQuicNative.CheckHandshake(const aName: String);

var
  lLevel: TQuicEncryptionLevel;

begin
  AssertTrue(aName+': client complete',FClient.TLS.IsComplete);
  AssertTrue(aName+': server complete',FServer.TLS.IsComplete);
  AssertEquals(aName+': no client alert',-1,FClient.Alert);
  AssertEquals(aName+': no server alert',-1,FServer.Alert);
  AssertEquals(aName+': client ALPN','hq-interop',FClient.TLS.NegotiatedAlpn);
  AssertEquals(aName+': server ALPN','hq-interop',FServer.TLS.NegotiatedAlpn);
  AssertEquals(aName+': server saw client params',ClientParams,QuicBytesToHex(FServer.PeerParams));
  AssertEquals(aName+': client saw server params',ServerParams,QuicBytesToHex(FClient.PeerParams));
  AssertTrue(aName+': same suite',FClient.Suite=FServer.Suite);
  AssertEquals(aName+': no Initial secret from TLS',0,Length(FClient.WriteSecrets[qelInitial]));
  for lLevel:=qelHandshake to qelApplication do
    begin
    AssertTrue(aName+': client write secret',Length(FClient.WriteSecrets[lLevel])>0);
    AssertTrue(aName+': client write = server read',QuicBytesEqual(FClient.WriteSecrets[lLevel],
      FServer.ReadSecrets[lLevel]));
    AssertTrue(aName+': server write = client read',QuicBytesEqual(FServer.WriteSecrets[lLevel],
      FClient.ReadSecrets[lLevel]));
    end;
end;


function TTestQuicNative.NativeServerContext(const aConfig: TQuicTLSConfig): TQuicNativeContext;

begin
  Result:=NativeBackend.CreateContext(True,aConfig) as TQuicNativeContext;
end;


function TTestQuicNative.FailingHandshake(const aClient, aServer: TQuicTLSConfig; aServerFails: Boolean;
  const aEvent: String): String;

begin
  FClient:=TTLSPeer.Create(NativeBackend,False,aClient);
  FServer:=TTLSPeer.Create(NativeBackend,True,aServer);
  if aServerFails then
    FServer.FailOn:=aEvent
  else
    FClient.FailOn:=aEvent;
  Result:='';
  try
    Exchange;
  except
    on E: Exception do
      Result:=E.Message;
  end;
  TearDown;
end;


procedure TTestQuicNative.ExpectConfigError(aIsServer: Boolean; const aConfig: TQuicTLSConfig;
  const aMessage: String);

begin
  try
    NativeBackend.CreateContext(aIsServer,aConfig).Free;
    Fail('Context creation must fail: '+aMessage);
  except
    on E: EQuicTLS do
      AssertTrue('Message "'+E.Message+'" contains "'+aMessage+'"',Pos(aMessage,E.Message)>0);
  end;
end;


function TTestQuicNative.NativeClientHello: TBytes;

var
  lIndex: Integer;

begin
  FClient:=TTLSPeer.Create(NativeBackend,False,ClientConfig);
  FClient.TLS.Start(FClient,QuicHexToBytes(ClientParams));
  Result:=nil;
  for lIndex:=0 to High(FClient.Pending) do
    Result:=Concat(Result,FClient.Pending[lIndex].Data);
end;


function TTestQuicNative.ServerAlertFor(const aHello: TBytes; aLevel: TQuicEncryptionLevel): Integer;

begin
  FServer:=TTLSPeer.Create(NativeBackend,True,ServerConfig);
  FServer.TLS.Start(FServer,QuicHexToBytes(ServerParams));
  FServer.TLS.ProvideData(aLevel,aHello);
  AssertFalse('Server not complete',FServer.TLS.IsComplete);
  AssertEquals('No handshake data sent',0,Length(FServer.Pending));
  Result:=FServer.Alert;
end;


procedure TTestQuicNative.TestHeaderProtectionVectors;

var
  lHP: TQuicHeaderProtection;
  lSample: TBytes;
  lMask: TQuicHPMask;

begin
  lHP:=NativeBackend.CipherFactory.CreateHeaderProtection(qcsAes128Gcm,
    QuicHexToBytes('9f50449e04a0e810283a1e9933adedd2'));
  try
    lSample:=QuicHexToBytes('d1b1c98dd7689fb8ec11d242b123dc9b');
    lHP.Mask(@lSample[0],lMask);
    AssertEquals('RFC 9001 A.2 mask','437b9aec36',QuicBytesToHex(QuicBytesOf(@lMask[0],5)));
  finally
    lHP.Free;
  end;
  lHP:=NativeBackend.CipherFactory.CreateHeaderProtection(qcsChaCha20Poly1305,
    QuicHexToBytes('25a282b9e82f06f21f488917a4fc8f1b73573685608597d0efcb076b0ab7a7a4'));
  try
    lSample:=QuicHexToBytes('5e5cd55c41f69080575d7999c25a5bfb');
    lHP.Mask(@lSample[0],lMask);
    AssertEquals('RFC 9001 A.5 mask','aefefe7d03',QuicBytesToHex(QuicBytesOf(@lMask[0],5)));
  finally
    lHP.Free;
  end;
  try
    NativeBackend.CipherFactory.CreateAead(qcsAes256Gcm,QuicHexToBytes('00112233'));
    Fail('A short key must fail');
  except
    on E: EQuicTLS do
      AssertTrue('Key length message',Pos('Key of 4 bytes',E.Message)>0);
  end;
end;


procedure TTestQuicNative.TestCiphersMatchOpenSSL;

const
  Lengths: array[0..4] of Integer = (0, 1, 15, 16, 1200);

var
  lSuite: TQuicCipherSuite;
  lNative, lOpenSSL: IQuicCipherFactory;
  lNativeAead, lOpenSSLAead: TQuicAead;
  lNativeHP, lOpenSSLHP: TQuicHeaderProtection;
  lKey, lAD, lPlain, lSealed, lExpected, lOpened, lSample: TBytes;
  lNonce: TQuicNonce;
  lMask, lExpectedMask: TQuicHPMask;
  lLength: Integer;

begin
  lNative:=NativeBackend.CipherFactory;
  lOpenSSL:=OpenSSLBackend.CipherFactory;
  for lSuite:=Low(TQuicCipherSuite) to High(TQuicCipherSuite) do
    begin
    lKey:=QuicRandomBytes(QuicSuiteKeyLength(lSuite));
    lNativeAead:=lNative.CreateAead(lSuite,lKey);
    lOpenSSLAead:=lOpenSSL.CreateAead(lSuite,lKey);
    lNativeHP:=lNative.CreateHeaderProtection(lSuite,lKey);
    lOpenSSLHP:=lOpenSSL.CreateHeaderProtection(lSuite,lKey);
    try
      for lLength in Lengths do
        begin
        Move(QuicRandomBytes(12)[0],lNonce[0],12);
        lAD:=QuicRandomBytes(20);
        lPlain:=QuicRandomBytes(lLength);
        lSealed:=nil;
        SetLength(lSealed,lLength+QUIC_AEAD_TAG_LENGTH);
        lExpected:=nil;
        SetLength(lExpected,lLength+QUIC_AEAD_TAG_LENGTH);
        lNativeAead.Seal(lNonce,PByte(lAD),Length(lAD),PByte(lPlain),lLength,PByte(lSealed));
        lOpenSSLAead.Seal(lNonce,PByte(lAD),Length(lAD),PByte(lPlain),lLength,PByte(lExpected));
        AssertEquals('Same ciphertext, suite '+IntToStr(Ord(lSuite))+', length '+IntToStr(lLength),
          QuicBytesToHex(lExpected),QuicBytesToHex(lSealed));
        lOpened:=nil;
        SetLength(lOpened,lLength);
        AssertTrue('Native opens the OpenSSL ciphertext',lNativeAead.Open(lNonce,PByte(lAD),Length(lAD),
          PByte(lExpected),Length(lExpected),PByte(lOpened)));
        AssertTrue('Plaintext restored',QuicBytesEqual(lPlain,lOpened));
        lExpected[Length(lExpected)-1]:=lExpected[Length(lExpected)-1] xor 1;
        AssertFalse('Modified tag refused',lNativeAead.Open(lNonce,PByte(lAD),Length(lAD),PByte(lExpected),
          Length(lExpected),PByte(lOpened)));
        lSample:=QuicRandomBytes(QUIC_HP_SAMPLE_LENGTH);
        lNativeHP.Mask(PByte(lSample),lMask);
        lOpenSSLHP.Mask(PByte(lSample),lExpectedMask);
        AssertEquals('Same mask, suite '+IntToStr(Ord(lSuite)),QuicBytesToHex(QuicBytesOf(@lExpectedMask[0],5)),
          QuicBytesToHex(QuicBytesOf(@lMask[0],5)));
        end;
    finally
      lNativeAead.Free;
      lOpenSSLAead.Free;
      lNativeHP.Free;
      lOpenSSLHP.Free;
    end;
    end;
end;


procedure TTestQuicNative.TestRetryIntegrityTag;

var
  lCid, lRetry: TBytes;

begin
  lCid:=QuicHexToBytes('8394c8f03e515708');
  lRetry:=QuicHexToBytes('ff000000010008f067a5502a4262b5746f6b656e');
  AssertEquals('Retry tag of RFC 9001 A.4','04a265ba2eff4d829058fb3f0f2496ba',
    QuicBytesToHex(QuicRetryIntegrityTag(NativeBackend.CipherFactory,lCid,lRetry)));
end;


procedure TTestQuicNative.TestHandshake;

begin
  Handshake(NativeBackend,NativeBackend,ClientConfig,ServerConfig);
  CheckHandshake('Native');
  AssertTrue('ChaCha20-Poly1305 preferred',FClient.Suite=qcsChaCha20Poly1305);
  AssertEquals('No ticket from the native server',0,Length(FClient.Ticket));
end;


procedure TTestQuicNative.TestOpenSSLServer;

begin
  Handshake(NativeBackend,OpenSSLBackend,ClientConfig,ServerConfig);
  CheckHandshake('OpenSSL server');
  AssertTrue('Session tickets received after the handshake',FClient.AppDataReceived>0);
  AssertEquals('Tickets ignored without an alert',-1,FClient.Alert);
end;


procedure TTestQuicNative.TestOpenSSLClient;

begin
  Handshake(OpenSSLBackend,NativeBackend,ClientConfig,ServerConfig);
  CheckHandshake('OpenSSL client');
end;


procedure TTestQuicNative.TestGnuTLSServer;

begin
  Handshake(NativeBackend,GnuTLSBackend,ClientConfig,ServerConfig);
  CheckHandshake('GnuTLS server');
end;


procedure TTestQuicNative.TestGnuTLSClient;

begin
  Handshake(GnuTLSBackend,NativeBackend,ClientConfig,ServerConfig);
  CheckHandshake('GnuTLS client');
end;


procedure TTestQuicNative.TestCipherSuites;

const
  Names: array[TQuicCipherSuite] of AnsiString = ('TLS_AES_128_GCM_SHA256','TLS_AES_256_GCM_SHA384',
    'TLS_CHACHA20_POLY1305_SHA256');
  SecretLengths: array[TQuicCipherSuite] of Integer = (32,48,32);

var
  lSuite: TQuicCipherSuite;
  lClient, lServer: TQuicTLSConfig;

begin
  for lSuite:=Low(TQuicCipherSuite) to High(TQuicCipherSuite) do
    begin
    lClient:=ClientConfig;
    lClient.CipherSuites:=Names[lSuite];
    Handshake(NativeBackend,NativeBackend,lClient,ServerConfig);
    CheckHandshake('Native '+Names[lSuite]);
    AssertTrue('Suite '+Names[lSuite],FClient.Suite=lSuite);
    AssertEquals('Secret length',SecretLengths[lSuite],Length(FClient.WriteSecrets[qelApplication]));
    TearDown;
    Handshake(NativeBackend,OpenSSLBackend,lClient,ServerConfig);
    CheckHandshake('OpenSSL server '+Names[lSuite]);
    AssertTrue('OpenSSL server suite '+Names[lSuite],FServer.Suite=lSuite);
    TearDown;
    lServer:=ServerConfig;
    lServer.CipherSuites:=Names[lSuite];
    Handshake(OpenSSLBackend,NativeBackend,ClientConfig,lServer);
    CheckHandshake('OpenSSL client '+Names[lSuite]);
    AssertTrue('Native server suite '+Names[lSuite],FClient.Suite=lSuite);
    TearDown;
    end;
end;


procedure TTestQuicNative.TestHelloRetryRequest;

var
  lContext: TQuicNativeContext;
  lClient: TTLSClientConnection;
  lServer: TTLSServerConnection;

begin
  lContext:=NativeServerContext(ServerConfig);
  lContext.ServerConfig.Groups:=[tgSecp384r1];
  FServer:=TTLSPeer.CreateShared(lContext);
  FServer.OwnsContext:=True;
  FClient:=TTLSPeer.Create(NativeBackend,False,ClientConfig);
  Exchange;
  CheckHandshake('HelloRetryRequest');
  lClient:=(FClient.TLSObject as TQuicNativeTLS).Connection as TTLSClientConnection;
  lServer:=(FServer.TLSObject as TQuicNativeTLS).Connection as TTLSServerConnection;
  AssertTrue('Client saw the HelloRetryRequest',lClient.HelloRetry);
  AssertTrue('P-384 on the client',lClient.Group=tgSecp384r1);
  AssertTrue('P-384 on the server',lServer.Group=tgSecp384r1);
end;


procedure TTestQuicNative.TestOpenSSLClientHelloRetry;

var
  lContext: TQuicNativeContext;

begin
  lContext:=NativeServerContext(ServerConfig);
  lContext.ServerConfig.Groups:=[tgSecp384r1];
  FServer:=TTLSPeer.CreateShared(lContext);
  FServer.OwnsContext:=True;
  FClient:=TTLSPeer.Create(OpenSSLBackend,False,ClientConfig);
  Exchange;
  CheckHandshake('OpenSSL client after a HelloRetryRequest');
  AssertTrue('P-384 on the server',((FServer.TLSObject as TQuicNativeTLS).Connection).Group=tgSecp384r1);
end;


procedure TTestQuicNative.TestClientHello;

var
  lHello: TTLSClientHello;
  lBytes: TBytes;

begin
  lBytes:=NativeClientHello;
  lHello:=TLSParseClientHello(lBytes);
  AssertEquals('One Initial chunk',1,Length(FClient.Pending));
  AssertTrue('ClientHello at Initial',FClient.Pending[0].Level=qelInitial);
  AssertEquals('No legacy session ID',0,Length(lHello.SessionID));
  AssertTrue('Transport parameters sent',lHello.HasQuicParams);
  AssertEquals('Transport parameters',ClientParams,QuicBytesToHex(lHello.QuicParams));
  AssertTrue('ALPN sent',lHello.HasALPN);
  AssertEquals('Server name','localhost',lHello.ServerName);
  AssertEquals('Two key shares',2,Length(lHello.KeyShares));
  AssertEquals('X25519MLKEM768 share first',$11EC,lHello.KeyShares[0].Group);
  AssertEquals('X25519MLKEM768 share size',1216,Length(lHello.KeyShares[0].Key));
  AssertEquals('x25519 share second',$001D,lHello.KeyShares[1].Group);
  AssertTrue('ClientHello longer than one datagram',Length(lBytes)>1200);
end;


procedure TTestQuicNative.TestMissingTransportParams;

var
  lConfig: TTLSClientConfig;
  lConnection: TTLSClientConnection;
  lRecord: TBytes;

begin
  lConfig:=TTLSClientConfig.Create;
  lConnection:=TTLSClientConnection.Create(lConfig,'localhost');
  try
    lConfig.VerifyPeer:=False;
    lConfig.CompatibilityMode:=False;
    lConfig.ALPNProtocols:=['hq-interop'];
    lConnection.Start;
    lRecord:=lConnection.TakeOutput;
  finally
    lConnection.Free;
    lConfig.Free;
  end;
  AssertEquals('missing_extension alert',109,ServerAlertFor(Copy(lRecord,5,Length(lRecord)-5),qelInitial));
end;


procedure TTestQuicNative.TestSessionIDRejected;

var
  lHello, lModified: TBytes;
  lLength: Integer;

begin
  lHello:=NativeClientHello;
  lModified:=nil;
  SetLength(lModified,Length(lHello)+32);
  FillChar(lModified[0],Length(lModified),0);
  Move(lHello[0],lModified[0],38);
  lModified[38]:=32;
  Move(lHello[39],lModified[71],Length(lHello)-39);
  lLength:=Length(lModified)-4;
  lModified[1]:=Byte(lLength shr 16);
  lModified[2]:=Byte(lLength shr 8);
  lModified[3]:=Byte(lLength);
  AssertEquals('Parsed session ID',32,Length(TLSParseClientHello(lModified).SessionID));
  AssertEquals('illegal_parameter alert',47,ServerAlertFor(lModified,qelInitial));
end;


procedure TTestQuicNative.TestWrongLevel;

begin
  AssertEquals('unexpected_message alert',10,ServerAlertFor(NativeClientHello,qelHandshake));
end;


procedure TTestQuicNative.TestKeyUpdateRejected;

begin
  Handshake(NativeBackend,NativeBackend,ClientConfig,ServerConfig);
  CheckHandshake('Before KeyUpdate');
  FClient.TLS.ProvideData(qelApplication,QuicHexToBytes('1800000100'));
  AssertEquals('unexpected_message alert',10,FClient.Alert);
end;


procedure TTestQuicNative.TestAlpnMismatch;

var
  lClient: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.Alpn:=['other'];
  Handshake(NativeBackend,NativeBackend,lClient,ServerConfig);
  AssertEquals('no_application_protocol alert',120,FServer.Alert);
  AssertFalse('Server not complete',FServer.TLS.IsComplete);
  AssertFalse('Client not complete',FClient.TLS.IsComplete);
end;


procedure TTestQuicNative.TestOpenSSLAlpnMismatch;

var
  lClient: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.Alpn:=['other'];
  Handshake(NativeBackend,OpenSSLBackend,lClient,ServerConfig);
  AssertEquals('no_application_protocol alert',120,FServer.Alert);
  AssertFalse('Client not complete',FClient.TLS.IsComplete);
end;


procedure TTestQuicNative.TestMissingAlpn;

var
  lClient: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.Alpn:=nil;
  Handshake(NativeBackend,NativeBackend,lClient,ServerConfig);
  AssertEquals('no_application_protocol alert',120,FServer.Alert);
  AssertFalse('Server not complete',FServer.TLS.IsComplete);
end;


procedure TTestQuicNative.TestVerifiedHandshake;

var
  lClient: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.VerifyPeer:=True;
  lClient.CAFile:=TestDataDir+'server.crt';
  Handshake(NativeBackend,NativeBackend,lClient,ServerConfig);
  CheckHandshake('Verified');
  TearDown;
  Handshake(NativeBackend,OpenSSLBackend,lClient,ServerConfig);
  CheckHandshake('Verified against OpenSSL');
end;


procedure TTestQuicNative.TestVerifiedByCAPath;

var
  lClient: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.VerifyPeer:=True;
  lClient.CAPath:=TestDataDir+'capath';
  Handshake(NativeBackend,NativeBackend,lClient,ServerConfig);
  CheckHandshake('Verified with a CA directory');
end;


procedure TTestQuicNative.TestWrongServerName;

var
  lClient: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.VerifyPeer:=True;
  lClient.CAFile:=TestDataDir+'server.crt';
  lClient.ServerName:='example.org';
  Handshake(NativeBackend,NativeBackend,lClient,ServerConfig);
  AssertFalse('Not complete',FClient.TLS.IsComplete);
  AssertEquals('bad_certificate alert',42,FClient.Alert);
end;


procedure TTestQuicNative.TestDefaultTrustStore;

var
  lClient: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.VerifyPeer:=True;
  Handshake(NativeBackend,NativeBackend,lClient,ServerConfig);
  AssertFalse('Self-signed certificate rejected',FClient.TLS.IsComplete);
  AssertTrue('Client sent an alert',FClient.Alert>0);
end;


procedure TTestQuicNative.TestKeyLog;

const
  Labels: array[0..3] of String = ('CLIENT_HANDSHAKE_TRAFFIC_SECRET','SERVER_HANDSHAKE_TRAFFIC_SECRET',
    'CLIENT_TRAFFIC_SECRET_0','SERVER_TRAFFIC_SECRET_0');

var
  lClient: TQuicTLSConfig;
  lFileName, lLabel: String;
  lLines, lFields: TStringList;
  lIndex: Integer;

begin
  lFileName:=GetTempFileName;
  DeleteFile(lFileName);
  lClient:=ClientConfig;
  lClient.KeyLogFile:=lFileName;
  Handshake(NativeBackend,NativeBackend,lClient,ServerConfig);
  CheckHandshake('Key log');
  lLines:=TStringList.Create;
  lFields:=TStringList.Create;
  try
    lLines.LoadFromFile(lFileName);
    AssertEquals('One line per secret',4,lLines.Count);
    for lLabel in Labels do
      begin
      lIndex:=0;
      while (lIndex<lLines.Count) and (Pos(lLabel+' ',lLines[lIndex])<>1) do
        Inc(lIndex);
      AssertTrue(lLabel+' logged',lIndex<lLines.Count);
      lFields.Delimiter:=' ';
      lFields.DelimitedText:=lLines[lIndex];
      AssertEquals(lLabel+' fields',3,lFields.Count);
      AssertEquals(lLabel+' client random',64,Length(lFields[1]));
      AssertEquals(lLabel+' secret',64,Length(lFields[2]));
      end;
  finally
    lFields.Free;
    lLines.Free;
    DeleteFile(lFileName);
  end;
end;


procedure TTestQuicNative.TestKeyLogError;

var
  lClient: TQuicTLSConfig;

begin
  lClient:=ClientConfig;
  lClient.KeyLogFile:=TestDataDir+'missing-directory'+PathDelim+'keys.log';
  try
    Handshake(NativeBackend,NativeBackend,lClient,ServerConfig);
    Fail('Writing the key log must fail');
  except
    on E: EFCreateError do
      AssertFalse('Not complete',FClient.TLS.IsComplete);
  end;
end;


procedure TTestQuicNative.TestEventExceptions;

const
  ClientEvents: array[0..2] of String = ('send','secret','params');

var
  lEvent: String;
  lClient: TQuicTLSConfig;

begin
  for lEvent in ClientEvents do
    AssertEquals('Client '+lEvent,'Event '+lEvent+' failed',FailingHandshake(ClientConfig,ServerConfig,False,lEvent));
  AssertEquals('Server send','Event send failed',FailingHandshake(ClientConfig,ServerConfig,True,'send'));
  lClient:=ClientConfig;
  lClient.Alpn:=['other'];
  AssertEquals('Server alert','Event alert failed',FailingHandshake(lClient,ServerConfig,True,'alert'));
end;


procedure TTestQuicNative.TestConfigErrors;

var
  lConfig: TQuicTLSConfig;

begin
  lConfig:=ServerConfig;
  lConfig.CertificateData:=QuicHexToBytes('2d2d2d');
  ExpectConfigError(True,lConfig,'Cannot load the certificate');
  lConfig:=ServerConfig;
  lConfig.CertificateFile:=TestDataDir+'missing.crt';
  ExpectConfigError(True,lConfig,'Cannot load the certificate');
  lConfig:=ServerConfig;
  lConfig.PrivateKeyFile:=TestDataDir+'missing.key';
  ExpectConfigError(True,lConfig,'Cannot load the private key');
  lConfig:=ServerConfig;
  lConfig.Alpn:=['h3',''];
  ExpectConfigError(True,lConfig,'Invalid application protocol name');
  lConfig:=ClientConfig;
  lConfig.CipherSuites:='TLS_AES_128_GCM_SHA256:TLS_BOGUS';
  ExpectConfigError(False,lConfig,'Invalid cipher suites');
  lConfig:=ClientConfig;
  lConfig.VerifyPeer:=True;
  lConfig.CAFile:=TestDataDir+'missing.crt';
  ExpectConfigError(False,lConfig,'Cannot load the CA certificates');
  lConfig:=ClientConfig;
  lConfig.VerifyPeer:=True;
  lConfig.ServerName:='';
  ExpectConfigError(False,lConfig,'VerifyPeer needs a ServerName');
end;


procedure TTestQuicNative.TestCertificateData;

var
  lServer: TQuicTLSConfig;

begin
  lServer:=ServerConfig;
  lServer.CertificateData:=FileBytes(TestDataDir+'server.crt');
  lServer.PrivateKeyData:=FileBytes(TestDataDir+'server.key');
  lServer.CertificateFile:='';
  lServer.PrivateKeyFile:='';
  Handshake(NativeBackend,NativeBackend,ClientConfig,lServer);
  CheckHandshake('In-memory certificate');
end;


procedure TTestQuicNative.TestNoResumption;

var
  lParams: TBytes;

begin
  FClient:=TTLSPeer.Create(NativeBackend,False,ClientConfig);
  lParams:=QuicHexToBytes('00');
  AssertFalse('No resumption',FClient.TLS.Resume(QuicHexToBytes('0501'),lParams));
  AssertEquals('No remembered parameters',0,Length(lParams));
  FServer:=TTLSPeer.Create(NativeBackend,True,ServerConfig);
  Exchange;
  CheckHandshake('After Resume');
  AssertFalse('No early data on the client',FClient.TLS.EarlyDataAccepted);
  AssertFalse('No early data on the server',FServer.TLS.EarlyDataAccepted);
end;


initialization
  RegisterTest(TTestQuicNative);
end.
