{
    This file is part of the Free Component Library.
    Copyright (c) 2026 by the Free Pascal development team

    TLS 1.3 client handshakes against TTLSServerConnection, and client checks of malformed server messages.
}
unit utlsclient;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, FpTls.Consts, FpTls.Types, FpTls.Buffers, FpTls.RecordLayer,
  FpTls.Connection, FpTls.Server, FpTls.Client, FpTls.Credentials, FpTls.Signatures, utlstestclient,
  utlscredentials;

type
  // Verifier that records its arguments and raises an alert when Alert is not negative.
  TTestVerifier = class(TTLSCertificateVerifier)
  private
    FCalls: Integer;
    FHostName: String;
    FChain: TTLSCertificateChain;
    FAlert: Integer;
  public
    // Verifier that accepts every chain.
    constructor Create;
    // Record the arguments; raise Alert when it is not negative.
    procedure VerifyChain(const aChain: TTLSCertificateChain; const aHostName: String); override;
    // Number of VerifyChain calls.
    property Calls: Integer read FCalls;
    // Host name of the last call.
    property HostName: String read FHostName;
    // Chain of the last call.
    property Chain: TTLSCertificateChain read FChain;
    // Alert raised by VerifyChain, -1 to accept.
    property Alert: Integer read FAlert write FAlert;
  end;

  { TTestTLSClientConnection }

  TTestTLSClientConnection = class(TTestCase)
  private
    FCredentials: TTLSKeyCredentials;
    FServerConfig: TTLSServerConfig;
    FServer: TTLSServerConnection;
    FClientConfig: TTLSClientConfig;
    FClient: TTLSClientConnection;
    FVerifier: TTestVerifier;
    procedure LoadCredentials(const aCert, aKey: AnsiString);
    procedure CreatePair(const aServerName: String = 'server.example');
    procedure Exchange;
    procedure Connect;
    procedure CheckConnected;
    procedure CheckData;
    procedure ExpectClientAlert(aAlert: Byte; const aMessage: String);
    procedure FeedServerHello(const aServerHello: TBytes);
    function BuildServerHello(aSuite: Word; aWithVersion: Boolean; const aEcho: TBytes; aGroup: Word;
      const aShare: TBytes; const aExtra: TBytes = nil): TBytes;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestHandshakeP256;
    procedure TestHandshakeP384;
    procedure TestHandshakeRSA;
    procedure TestEachSuite;
    procedure TestEachKeyShareGroup;
    procedure TestHelloRetryP256;
    procedure TestHelloRetryP384;
    procedure TestHybridPreferred;
    procedure TestHelloRetryHybrid;
    procedure TestServerWithoutHybrid;
    procedure TestHelloRetryWithoutCompatibilityMode;
    procedure TestCompatibilityModeOff;
    procedure TestALPN;
    procedure TestALPNNotOffered;
    procedure TestServerName;
    procedure TestNoServerNameForIPAddress;
    procedure TestSendServerNameOff;
    procedure TestVerifierCalled;
    procedure TestVerifierRejects;
    procedure TestVerifierRequired;
    procedure TestRSAKeyTooSmall;
    procedure TestWrongServerKey;
    procedure TestKeyLog;
    procedure TestKeyUpdateFromServer;
    procedure TestUpdateKeys;
    procedure TestCloseNotify;
    procedure TestLargeData;
    procedure TestByteByByte;
    procedure TestStartTwice;
    procedure TestServerHelloTLS12;
    procedure TestServerHelloUnofferedSuite;
    procedure TestServerHelloSessionIDMismatch;
    procedure TestServerHelloUnofferedGroup;
    procedure TestServerHelloUnsolicitedExtension;
    procedure TestServerHelloBadVersion;
    procedure TestServerHelloBadKeyShare;
    procedure TestServerHelloHybridShareSize;
    procedure TestServerHelloHybridZeroX25519;
    procedure TestSecondHelloRetry;
    procedure TestHelloRetryForSharedGroup;
    procedure TestPlainHandshakeAfterKeys;
    procedure TestApplicationDataBeforeServerHello;
  end;

implementation

uses
  fphashutils, fpx25519;

const
  HelloRetryRandomHex = 'CF21AD74E59A6111BE1D8C021E65B891C2A211167ABB8C5E079E09E2C8A8339C';


{ TTestVerifier }

constructor TTestVerifier.Create;

begin
  inherited Create;
  FAlert:=-1;
end;


procedure TTestVerifier.VerifyChain(const aChain: TTLSCertificateChain; const aHostName: String);

begin
  Inc(FCalls);
  FHostName:=aHostName;
  FChain:=aChain;
  if FAlert>=0 then
    raise ETLSError.CreateAlert(FAlert,'Test verifier rejects the chain');
end;


{ TTestTLSClientConnection }

procedure TTestTLSClientConnection.SetUp;

begin
  FServerConfig:=TTLSServerConfig.Create;
  FClientConfig:=TTLSClientConfig.Create;
  FVerifier:=TTestVerifier.Create;
  FClientConfig.Verifier:=FVerifier;
  LoadCredentials(ECCert,ECKeyPKCS8);
end;


procedure TTestTLSClientConnection.TearDown;

begin
  FreeAndNil(FClient);
  FreeAndNil(FServer);
  FreeAndNil(FClientConfig);
  FreeAndNil(FServerConfig);
  FreeAndNil(FCredentials);
  FreeAndNil(FVerifier);
end;


procedure TTestTLSClientConnection.LoadCredentials(const aCert, aKey: AnsiString);

begin
  FreeAndNil(FCredentials);
  FCredentials:=TTLSKeyCredentials.Create;
  FCredentials.LoadCertificates(TextBytes(aCert));
  FCredentials.LoadPrivateKey(TextBytes(aKey));
  FCredentials.Validate;
  FServerConfig.Credentials:=FCredentials;
end;


procedure TTestTLSClientConnection.CreatePair(const aServerName: String);

begin
  FreeAndNil(FClient);
  FreeAndNil(FServer);
  FServer:=TTLSServerConnection.Create(FServerConfig);
  FClient:=TTLSClientConnection.Create(FClientConfig,aServerName);
end;


procedure TTestTLSClientConnection.Exchange;

var
  lToServer, lToClient: TBytes;

begin
  repeat
    lToServer:=FClient.TakeOutput;
    if Length(lToServer)>0 then
      FServer.Feed(lToServer);
    lToClient:=FServer.TakeOutput;
    if Length(lToClient)>0 then
      FClient.Feed(lToClient);
  until (Length(lToServer)=0) and (Length(lToClient)=0);
end;


procedure TTestTLSClientConnection.Connect;

begin
  CreatePair;
  FClient.Start;
  Exchange;
  CheckConnected;
end;


procedure TTestTLSClientConnection.CheckConnected;

begin
  AssertEquals('Client error','',FClient.ErrorMessage);
  AssertEquals('Server error','',FServer.ErrorMessage);
  AssertTrue('Client connected',FClient.State=tcsConnected);
  AssertTrue('Server connected',FServer.State=tcsConnected);
  AssertTrue('Client stage done',FClient.Stage=tclDone);
  AssertTrue('Same cipher suite',FClient.CipherSuite=FServer.CipherSuite);
  AssertTrue('Same group',FClient.Group=FServer.Group);
  AssertEquals('Same signature scheme',FServer.SignatureScheme,FClient.SignatureScheme);
end;


procedure TTestTLSClientConnection.CheckData;

var
  lBuffer: array[0..63] of Byte;
  lCount: SizeInt;

begin
  FClient.WriteApplicationData(TextBytes('ping'));
  Exchange;
  lCount:=FServer.ReadApplicationData(@lBuffer[0],SizeOf(lBuffer));
  AssertEquals('Server received 4 bytes',4,lCount);
  AssertTrue('Server received ping',CompareMem(@lBuffer[0],PAnsiChar('ping'),4));
  FServer.WriteApplicationData(TextBytes('pong!'));
  Exchange;
  lCount:=FClient.ReadApplicationData(@lBuffer[0],SizeOf(lBuffer));
  AssertEquals('Client received 5 bytes',5,lCount);
  AssertTrue('Client received pong!',CompareMem(@lBuffer[0],PAnsiChar('pong!'),5));
end;


procedure TTestTLSClientConnection.ExpectClientAlert(aAlert: Byte; const aMessage: String);

begin
  AssertTrue(aMessage+': client failed',FClient.State=tcsFailed);
  AssertEquals(aMessage+': alert sent ('+FClient.ErrorMessage+')',TLSAlertName(aAlert),TLSAlertName(FClient.AlertSent));
end;


function TTestTLSClientConnection.BuildServerHello(aSuite: Word; aWithVersion: Boolean; const aEcho: TBytes;
  aGroup: Word; const aShare: TBytes; const aExtra: TBytes): TBytes;

var
  W: TTLSWriter;
  lBody, lVector, lExts, lExt: SizeInt;
  lRandom: TBytes;

begin
  lRandom:=nil;
  SetLength(lRandom,32);
  FillChar(lRandom[0],32,$11);
  W.Init;
  W.AddU8(TLSHandshakeServerHello);
  lBody:=W.BeginVector(3);
  W.AddU16(TLSVersion12);
  W.AddBytes(lRandom);
  lVector:=W.BeginVector(1);
  W.AddBytes(aEcho);
  W.EndVector(lVector,1);
  W.AddU16(aSuite);
  W.AddU8(0);
  lExts:=W.BeginVector(2);
  if aWithVersion then
    begin
    W.AddU16(TLSExtSupportedVersions);
    W.AddU16(2);
    W.AddU16(TLSVersion13);
    end;
  if aGroup<>0 then
    begin
    W.AddU16(TLSExtKeyShare);
    lExt:=W.BeginVector(2);
    W.AddU16(aGroup);
    lVector:=W.BeginVector(2);
    W.AddBytes(aShare);
    W.EndVector(lVector,2);
    W.EndVector(lExt,2);
    end;
  W.AddBytes(aExtra);
  W.EndVector(lExts,2);
  W.EndVector(lBody,3);
  Result:=W.Data;
end;


procedure TTestTLSClientConnection.FeedServerHello(const aServerHello: TBytes);

var
  lQueue: TTLSByteQueue;

begin
  lQueue:=TTLSByteQueue.Create;
  try
    TLSWritePlainRecord(TLSContentHandshake,PByte(aServerHello),Length(aServerHello),lQueue);
    FClient.Feed(lQueue.TakeAll);
  finally
    lQueue.Free;
  end;
end;


// Session ID of the ClientHello in aRecords, the first output of a client.
function ClientSessionID(const aRecords: TBytes): TBytes;

begin
  Result:=Copy(aRecords,5+4+2+32+1,aRecords[5+4+2+32]);
end;


// x25519 public key of a fixed private key.
function FixedX25519Share: TBytes;

var
  lPrivate, lPublic: TX25519Key;

begin
  FillChar(lPrivate,SizeOf(lPrivate),$42);
  TX25519.PublicKey(lPrivate,lPublic);
  Result:=TX25519.KeyToBytes(lPublic);
end;


procedure TTestTLSClientConnection.TestHandshakeP256;

begin
  Connect;
  AssertTrue('ChaCha20-Poly1305 preferred',FClient.CipherSuite=tcsChaCha20Poly1305SHA256);
  AssertTrue('X25519MLKEM768 by default',FClient.Group=tgX25519MLKEM768);
  AssertEquals('ecdsa_secp256r1_sha256',TLSSigEcdsaSecp256r1Sha256,FClient.SignatureScheme);
  AssertFalse('No HelloRetryRequest',FClient.HelloRetry);
  AssertEquals('One certificate',1,Length(FClient.PeerCertificates));
  CheckData;
end;


procedure TTestTLSClientConnection.TestHandshakeP384;

begin
  LoadCredentials(P384Cert,P384KeyPKCS8);
  Connect;
  AssertEquals('ecdsa_secp384r1_sha384',TLSSigEcdsaSecp384r1Sha384,FClient.SignatureScheme);
  CheckData;
end;


procedure TTestTLSClientConnection.TestHandshakeRSA;

begin
  LoadCredentials(RSACert,RSAKeyPKCS8);
  Connect;
  AssertEquals('rsa_pss_rsae_sha256',TLSSigRsaPssRsaeSha256,FClient.SignatureScheme);
  CheckData;
end;


procedure TTestTLSClientConnection.TestEachSuite;

var
  S: TTLSCipherSuite;

begin
  for S in TTLSCipherSuite do
    begin
    FClientConfig.CipherSuites:=[S];
    Connect;
    AssertTrue('Suite '+IntToStr(Ord(S)),FClient.CipherSuite=S);
    CheckData;
    end;
end;


procedure TTestTLSClientConnection.TestEachKeyShareGroup;

var
  G: TTLSGroup;

begin
  for G in TTLSGroup do
    begin
    FClientConfig.KeyShareGroups:=[G];
    Connect;
    AssertTrue('Group '+IntToStr(Ord(G)),FClient.Group=G);
    AssertFalse('No HelloRetryRequest for group '+IntToStr(Ord(G)),FClient.HelloRetry);
    CheckData;
    end;
end;


procedure TTestTLSClientConnection.TestHelloRetryP256;

begin
  FServerConfig.Groups:=[tgSecp256r1];
  Connect;
  AssertTrue('HelloRetryRequest',FClient.HelloRetry);
  AssertTrue('secp256r1',FClient.Group=tgSecp256r1);
  CheckData;
end;


procedure TTestTLSClientConnection.TestHelloRetryP384;

begin
  FServerConfig.Groups:=[tgSecp384r1];
  FClientConfig.CipherSuites:=[tcsAES256GCMSHA384];
  Connect;
  AssertTrue('HelloRetryRequest',FClient.HelloRetry);
  AssertTrue('secp384r1',FClient.Group=tgSecp384r1);
  AssertTrue('AES-256-GCM',FClient.CipherSuite=tcsAES256GCMSHA384);
  CheckData;
end;


procedure TTestTLSClientConnection.TestHybridPreferred;

begin
  FClientConfig.KeyShareGroups:=[tgX25519,tgX25519MLKEM768];
  Connect;
  AssertTrue('Server selects X25519MLKEM768 from two shares',FClient.Group=tgX25519MLKEM768);
  AssertTrue('Server group X25519MLKEM768',FServer.Group=tgX25519MLKEM768);
  AssertFalse('No HelloRetryRequest with both shares',FClient.HelloRetry);
  CheckData;
end;


procedure TTestTLSClientConnection.TestHelloRetryHybrid;

begin
  FClientConfig.KeyShareGroups:=[tgSecp256r1];
  FServerConfig.Groups:=[tgX25519MLKEM768];
  Connect;
  AssertTrue('HelloRetryRequest for X25519MLKEM768',FClient.HelloRetry);
  AssertTrue('X25519MLKEM768 after the retry',FClient.Group=tgX25519MLKEM768);
  CheckData;
end;


procedure TTestTLSClientConnection.TestServerWithoutHybrid;

begin
  FServerConfig.Groups:=[tgX25519,tgSecp256r1,tgSecp384r1];
  Connect;
  AssertTrue('x25519 share used by a server without X25519MLKEM768',FClient.Group=tgX25519);
  AssertFalse('No HelloRetryRequest without X25519MLKEM768',FClient.HelloRetry);
  CheckData;
end;


procedure TTestTLSClientConnection.TestHelloRetryWithoutCompatibilityMode;

begin
  FServerConfig.Groups:=[tgSecp256r1];
  FClientConfig.CompatibilityMode:=False;
  Connect;
  AssertTrue('HelloRetryRequest',FClient.HelloRetry);
  CheckData;
end;


procedure TTestTLSClientConnection.TestCompatibilityModeOff;

var
  lHello: TBytes;

begin
  FClientConfig.CompatibilityMode:=False;
  CreatePair;
  FClient.Start;
  lHello:=FClient.TakeOutput;
  AssertEquals('Empty session ID',0,Length(ClientSessionID(lHello)));
  FServer.Feed(lHello);
  Exchange;
  CheckConnected;
  CheckData;
end;


procedure TTestTLSClientConnection.TestALPN;

begin
  FClientConfig.ALPNProtocols:=['h2','http/1.1'];
  FServerConfig.ALPNProtocols:=['http/1.1'];
  Connect;
  AssertEquals('Client protocol','http/1.1',FClient.ALPNProtocol);
  AssertEquals('Server protocol','http/1.1',FServer.ALPNProtocol);
end;


procedure TTestTLSClientConnection.TestALPNNotOffered;

begin
  FServerConfig.ALPNProtocols:=['http/1.1'];
  Connect;
  AssertEquals('No client protocol','',FClient.ALPNProtocol);
end;


procedure TTestTLSClientConnection.TestServerName;

begin
  Connect;
  AssertEquals('Server received the name','server.example',FServer.ServerName);
end;


procedure TTestTLSClientConnection.TestNoServerNameForIPAddress;

begin
  CreatePair('127.0.0.1');
  FClient.Start;
  Exchange;
  CheckConnected;
  AssertEquals('No server_name for an IPv4 address','',FServer.ServerName);
  AssertEquals('Verifier gets the address','127.0.0.1',FVerifier.HostName);
  AssertTrue('IPv6 literal',TLSIsIPAddress('::1'));
  AssertFalse('Host name',TLSIsIPAddress('host1.example'));
end;


procedure TTestTLSClientConnection.TestSendServerNameOff;

begin
  FClientConfig.SendServerName:=False;
  Connect;
  AssertEquals('No server_name sent','',FServer.ServerName);
  AssertEquals('Verifier gets the name','server.example',FVerifier.HostName);
end;


procedure TTestTLSClientConnection.TestVerifierCalled;

begin
  Connect;
  AssertEquals('Verifier called once',1,FVerifier.Calls);
  AssertEquals('Host name','server.example',FVerifier.HostName);
  AssertEquals('Chain length',1,Length(FVerifier.Chain));
  AssertTrue('Server certificate',TLSSameBytes(FCredentials.CertificateChain[0],FVerifier.Chain[0]));
end;


procedure TTestTLSClientConnection.TestVerifierRejects;

begin
  FVerifier.Alert:=TLSAlertUnknownCA;
  CreatePair;
  FClient.Start;
  Exchange;
  ExpectClientAlert(TLSAlertUnknownCA,'Untrusted chain');
  AssertEquals('Server received the alert',TLSAlertUnknownCA,FServer.PeerAlert);
end;


procedure TTestTLSClientConnection.TestVerifierRequired;

begin
  FClientConfig.Verifier:=nil;
  CreatePair;
  try
    FClient.Start;
    Fail('Start without a verifier must fail');
  except
    on E: ETLSError do
      AssertTrue('Message names the verifier',Pos('verifier',E.Message)>0);
  end;
  FClientConfig.VerifyPeer:=False;
  Connect;
end;


procedure TTestTLSClientConnection.TestRSAKeyTooSmall;

begin
  LoadCredentials(RSACert,RSAKeyPKCS8);
  FClientConfig.MinRSABits:=3072;
  CreatePair;
  FClient.Start;
  Exchange;
  ExpectClientAlert(TLSAlertInsufficientSecurity,'RSA-2048 below 3072 bits');
end;


procedure TTestTLSClientConnection.TestWrongServerKey;

var
  lWrong: TTestECDSACredentials;

begin
  lWrong:=TTestECDSACredentials.Create(FCredentials.CertificateChain);
  try
    FServerConfig.Credentials:=lWrong;
    CreatePair;
    FClient.Start;
    Exchange;
    ExpectClientAlert(TLSAlertDecryptError,'Signature by another key');
  finally
    FServerConfig.Credentials:=FCredentials;
    FreeAndNil(FServer);
    lWrong.Free;
  end;
end;


type
  // Collects key log labels.
  TKeyLogCollector = class
  private
    FLabels: TStringList;
    FRandoms: TStringList;
  public
    // Empty collector.
    constructor Create;
    // Release the lists.
    destructor Destroy; override;
    // TTLSKeyLogEvent handler.
    procedure Log(Sender: TObject; const aLabel: String; const aClientRandom, aSecret: TBytes);
    // Label=secret lines.
    property Labels: TStringList read FLabels;
    // Client random of each line.
    property Randoms: TStringList read FRandoms;
  end;


constructor TKeyLogCollector.Create;

begin
  FLabels:=TStringList.Create;
  FRandoms:=TStringList.Create;
end;


destructor TKeyLogCollector.Destroy;

begin
  FLabels.Free;
  FRandoms.Free;
  inherited Destroy;
end;


procedure TKeyLogCollector.Log(Sender: TObject; const aLabel: String; const aClientRandom, aSecret: TBytes);

begin
  FLabels.Add(aLabel+'='+BytesToHexStr(aSecret));
  FRandoms.Add(BytesToHexStr(aClientRandom));
end;


procedure TTestTLSClientConnection.TestKeyLog;

var
  lClientLog, lServerLog: TKeyLogCollector;

begin
  lClientLog:=TKeyLogCollector.Create;
  lServerLog:=TKeyLogCollector.Create;
  try
    CreatePair;
    FClient.OnKeyLog:=@lClientLog.Log;
    FServer.OnKeyLog:=@lServerLog.Log;
    FClient.Start;
    Exchange;
    CheckConnected;
    AssertEquals('Four client secrets',4,lClientLog.Labels.Count);
    AssertEquals('Same secrets as the server',lServerLog.Labels.Text,lClientLog.Labels.Text);
    AssertEquals('Same client random',lServerLog.Randoms.Text,lClientLog.Randoms.Text);
  finally
    FClient.OnKeyLog:=nil;
    FServer.OnKeyLog:=nil;
    lClientLog.Free;
    lServerLog.Free;
  end;
end;


procedure TTestTLSClientConnection.TestKeyUpdateFromServer;

begin
  Connect;
  FServer.UpdateKeys(True);
  Exchange;
  AssertTrue('Client still connected',FClient.State=tcsConnected);
  AssertTrue('Server still connected',FServer.State=tcsConnected);
  CheckData;
end;


procedure TTestTLSClientConnection.TestUpdateKeys;

begin
  Connect;
  FClient.UpdateKeys(True);
  Exchange;
  CheckData;
  FClient.KeyUpdateLimit:=2;
  CheckData;
  CheckData;
  AssertTrue('Client still connected',FClient.State=tcsConnected);
end;


procedure TTestTLSClientConnection.TestCloseNotify;

begin
  Connect;
  FClient.Close;
  Exchange;
  AssertTrue('Server saw close_notify',FServer.PeerClosed);
  FServer.Close;
  Exchange;
  AssertTrue('Client saw close_notify',FClient.PeerClosed);
  AssertTrue('Client closed',FClient.State=tcsClosed);
end;


procedure TTestTLSClientConnection.TestLargeData;

var
  lData, lReceived: TBytes;
  I: Integer;
  lCount: SizeInt;

begin
  Connect;
  lData:=nil;
  SetLength(lData,100000);
  for I:=0 to Length(lData)-1 do
    lData[I]:=Byte(I*7);
  FServer.WriteApplicationData(lData);
  Exchange;
  lReceived:=nil;
  SetLength(lReceived,Length(lData));
  lCount:=FClient.ReadApplicationData(PByte(lReceived),Length(lReceived));
  AssertEquals('All bytes received',Length(lData),lCount);
  AssertTrue('Same bytes',TLSSameBytes(lData,lReceived));
end;


procedure TTestTLSClientConnection.TestByteByByte;

var
  lData: TBytes;
  I: Integer;

begin
  CreatePair;
  FClient.Start;
  repeat
    FServer.Feed(FClient.TakeOutput);
    lData:=FServer.TakeOutput;
    for I:=0 to Length(lData)-1 do
      FClient.Feed(@lData[I],1);
  until (FClient.OutputPending=0) and (FServer.OutputPending=0);
  CheckConnected;
  CheckData;
end;


procedure TTestTLSClientConnection.TestStartTwice;

begin
  CreatePair;
  FClient.Start;
  try
    FClient.Start;
    Fail('Second Start must fail');
  except
    on E: ETLSError do
      ;
  end;
end;


procedure TTestTLSClientConnection.TestServerHelloTLS12;

begin
  CreatePair;
  FClient.Start;
  FeedServerHello(BuildServerHello(TLS_AES_128_GCM_SHA256,False,ClientSessionID(FClient.TakeOutput),0,nil));
  ExpectClientAlert(TLSAlertProtocolVersion,'ServerHello without supported_versions');
end;


procedure TTestTLSClientConnection.TestServerHelloUnofferedSuite;

begin
  FClientConfig.CipherSuites:=[tcsAES128GCMSHA256];
  CreatePair;
  FClient.Start;
  FeedServerHello(BuildServerHello(TLS_AES_256_GCM_SHA384,True,ClientSessionID(FClient.TakeOutput),
    TLSGroupX25519,FixedX25519Share));
  ExpectClientAlert(TLSAlertIllegalParameter,'Cipher suite not offered');
end;


procedure TTestTLSClientConnection.TestServerHelloSessionIDMismatch;

begin
  CreatePair;
  FClient.Start;
  FClient.TakeOutput;
  FeedServerHello(BuildServerHello(TLS_AES_128_GCM_SHA256,True,nil,TLSGroupX25519,FixedX25519Share));
  ExpectClientAlert(TLSAlertIllegalParameter,'Session ID not echoed');
end;


procedure TTestTLSClientConnection.TestServerHelloUnofferedGroup;

var
  lShare: TBytes;

begin
  CreatePair;
  FClient.Start;
  lShare:=nil;
  SetLength(lShare,65);
  FeedServerHello(BuildServerHello(TLS_AES_128_GCM_SHA256,True,ClientSessionID(FClient.TakeOutput),
    TLSGroupSecp256r1,lShare));
  ExpectClientAlert(TLSAlertIllegalParameter,'Key share for a group without client share');
end;


procedure TTestTLSClientConnection.TestServerHelloUnsolicitedExtension;

begin
  CreatePair;
  FClient.Start;
  FeedServerHello(BuildServerHello(TLS_AES_128_GCM_SHA256,True,ClientSessionID(FClient.TakeOutput),
    TLSGroupX25519,FixedX25519Share,TBytes.Create(0,TLSExtPreSharedKey,0,2,0,0)));
  ExpectClientAlert(TLSAlertUnsupportedExtension,'pre_shared_key not offered');
end;


procedure TTestTLSClientConnection.TestServerHelloBadVersion;

var
  lHello: TBytes;
  I: Integer;

begin
  CreatePair;
  FClient.Start;
  lHello:=BuildServerHello(TLS_AES_128_GCM_SHA256,True,ClientSessionID(FClient.TakeOutput),TLSGroupX25519,
    FixedX25519Share);
  for I:=0 to Length(lHello)-6 do
    if (lHello[I]=0) and (lHello[I+1]=TLSExtSupportedVersions) and (lHello[I+4]=3) and (lHello[I+5]=4) then
      lHello[I+5]:=3;
  FeedServerHello(lHello);
  ExpectClientAlert(TLSAlertIllegalParameter,'supported_versions selects TLS 1.2');
end;


procedure TTestTLSClientConnection.TestServerHelloBadKeyShare;

var
  lShare: TBytes;

begin
  CreatePair;
  FClient.Start;
  lShare:=nil;
  SetLength(lShare,32);
  FeedServerHello(BuildServerHello(TLS_AES_128_GCM_SHA256,True,ClientSessionID(FClient.TakeOutput),
    TLSGroupX25519,lShare));
  ExpectClientAlert(TLSAlertIllegalParameter,'All-zero x25519 share');
end;


procedure TTestTLSClientConnection.TestServerHelloHybridShareSize;

var
  lShare: TBytes;

begin
  CreatePair;
  FClient.Start;
  lShare:=nil;
  SetLength(lShare,1119);
  FeedServerHello(BuildServerHello(TLS_AES_128_GCM_SHA256,True,ClientSessionID(FClient.TakeOutput),
    TLSGroupX25519MLKEM768,lShare));
  ExpectClientAlert(TLSAlertIllegalParameter,'X25519MLKEM768 server share of 1119 bytes');
end;


procedure TTestTLSClientConnection.TestServerHelloHybridZeroX25519;

var
  lShare: TBytes;

begin
  CreatePair;
  FClient.Start;
  lShare:=nil;
  SetLength(lShare,1120);
  FillChar(lShare[0],1088,$5A);
  FeedServerHello(BuildServerHello(TLS_AES_128_GCM_SHA256,True,ClientSessionID(FClient.TakeOutput),
    TLSGroupX25519MLKEM768,lShare));
  ExpectClientAlert(TLSAlertIllegalParameter,'X25519MLKEM768 server share with an all-zero x25519 part');
end;


// HelloRetryRequest selecting aGroup, echoing aEcho.
function BuildRetry(const aEcho: TBytes; aGroup: Word): TBytes;

var
  W: TTLSWriter;
  lBody, lVector, lExts: SizeInt;

begin
  W.Init;
  W.AddU8(TLSHandshakeServerHello);
  lBody:=W.BeginVector(3);
  W.AddU16(TLSVersion12);
  W.AddBytes(HexStrToBytes(HelloRetryRandomHex));
  lVector:=W.BeginVector(1);
  W.AddBytes(aEcho);
  W.EndVector(lVector,1);
  W.AddU16(TLS_AES_128_GCM_SHA256);
  W.AddU8(0);
  lExts:=W.BeginVector(2);
  W.AddU16(TLSExtSupportedVersions);
  W.AddU16(2);
  W.AddU16(TLSVersion13);
  W.AddU16(TLSExtKeyShare);
  W.AddU16(2);
  W.AddU16(aGroup);
  W.EndVector(lExts,2);
  W.EndVector(lBody,3);
  Result:=W.Data;
end;


procedure TTestTLSClientConnection.TestSecondHelloRetry;

var
  lEcho: TBytes;

begin
  CreatePair;
  FClient.Start;
  lEcho:=ClientSessionID(FClient.TakeOutput);
  FeedServerHello(BuildRetry(lEcho,TLSGroupSecp256r1));
  AssertTrue('First HelloRetryRequest accepted',FClient.State=tcsHandshake);
  AssertTrue('Second ClientHello sent',FClient.OutputPending>0);
  FeedServerHello(BuildRetry(lEcho,TLSGroupSecp384r1));
  ExpectClientAlert(TLSAlertUnexpectedMessage,'Second HelloRetryRequest');
end;


procedure TTestTLSClientConnection.TestHelloRetryForSharedGroup;

begin
  CreatePair;
  FClient.Start;
  FeedServerHello(BuildRetry(ClientSessionID(FClient.TakeOutput),TLSGroupX25519));
  ExpectClientAlert(TLSAlertIllegalParameter,'HelloRetryRequest for the group of the key share');
end;


procedure TTestTLSClientConnection.TestPlainHandshakeAfterKeys;

var
  lFlight, lRecord: TBytes;

begin
  CreatePair;
  FClient.Start;
  FServer.Feed(FClient.TakeOutput);
  lFlight:=FServer.TakeOutput;
  lRecord:=Copy(lFlight,0,5+(Integer(lFlight[3]) shl 8)+lFlight[4]);
  FClient.Feed(lRecord);
  AssertTrue('ServerHello accepted',FClient.Stage=tclWaitEncryptedExtensions);
  FClient.Feed(lRecord);
  ExpectClientAlert(TLSAlertUnexpectedMessage,'Unprotected handshake record after the ServerHello');
end;


procedure TTestTLSClientConnection.TestApplicationDataBeforeServerHello;

begin
  CreatePair;
  FClient.Start;
  FClient.Feed(TBytes.Create(TLSContentApplicationData,3,3,0,1,0));
  ExpectClientAlert(TLSAlertUnexpectedMessage,'application_data before keys');
end;


initialization
  RegisterTests([TTestTLSClientConnection]);
end.
